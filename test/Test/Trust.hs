{-# LANGUAGE TupleSections #-}

-- | Tests of trust: the classification of a closure and the scan of what
-- it fetches.
module Test.Trust
  ( testTrust,
    testTrustFetch,
    testTrustScanIO,
    testTrustTarIO,
  )
where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Archive.Tar.Entry as TarEntry
import qualified Codec.Compression.GZip as GZip
import qualified Codec.Compression.Zstd.Lazy as ZstdL
import Control.Exception (bracket_)
import Control.Monad (unless, when)
import Control.Monad.State.Strict (State, modify', runState)
import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word16, Word32, Word8)
import Nix.Builder (BuildStop (..))
import qualified Nix.Cli.Args as Cli
import Nix.Compression.Stream (Compression (..), decodingFailure, withWholeDecompressed)
import qualified Nix.DependencyGraph as DepGraph
import Nix.Derivation (Derivation (..), DerivationOutput (..), Platform (..))
import Nix.Hash (sha256Digest)
import qualified Nix.Hash as Hash
import Nix.Json (Json (..))
import Nix.Realise (ClosureOutcome (..))
import Nix.Store.Path (StorePath, defaultStoreDir, storePathHashLen, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import qualified Nix.Trust as Trust
import qualified Nix.Trust.Fetch as Fetch
import Nix.Trust.Scan (scanFetched)
import Numeric (showOct)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import qualified System.Directory as Dir
import System.FilePath (takeDirectory, (</>))
import Test.Archive (Magic (..))
import qualified Test.Archive as Archive
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, bytesText, forceRemoveIfExists, runTest, runTestM, symlinksAvailable, tarDir, tarFile, trustPe)
import qualified Test.QuickCheck as QC
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- Tests: Push (pure narinfo construction + closure computation)
-- ---------------------------------------------------------------------------

-- | Zstd compression level for test archives (zstd's own default).
testZstdCompressionLevel :: Int
testZstdCompressionLevel = 3

-- | A zstd-compressed tar archive of these entries.
zstdArchive :: [TarEntry.Entry] -> BL.ByteString
zstdArchive = ZstdL.compress testZstdCompressionLevel . Tar.write

-- ---------------------------------------------------------------------------
-- Tests: trust
-- ---------------------------------------------------------------------------

-- | A store path whose hash repeats one nix-base32 letter.
trustPath :: Char -> Text -> StorePath
trustPath letter = StorePath (T.replicate storePathHashLen (T.singleton letter))

-- | A store path as a builder or an argument names it.
trustText :: StorePath -> BS.ByteString
trustText = TE.encodeUtf8 . storePathToText defaultStoreDir

-- | A hash a fixed-output test derivation states, one of its own for each
-- output name.
trustHashOf :: StorePath -> Text
trustHashOf output = Hash.bytesToHexText (sha256Digest (TE.encodeUtf8 (spName output)))

-- | A derivation with one output, fixed to a hash when one is given, built
-- by this builder from these derivations and sources.
trustDrv :: StorePath -> Maybe Text -> BS.ByteString -> [StorePath] -> [StorePath] -> Derivation
trustDrv output fixedHash builder inputs sources =
  Derivation
    { drvOutputs = [DerivationOutput "out" output (maybe "" (const "sha256") fixedHash) (fromMaybe "" fixedHash)],
      drvInputDrvs = Map.fromList [(input, ["out"]) | input <- inputs],
      drvInputSrcs = sources,
      drvPlatform = X86_64_Windows,
      drvBuilder = builder,
      drvArgs = [],
      drvEnv = Map.empty
    }

-- | A graph of these derivations, each under its @.drv@ path.
trustGraph :: [(StorePath, Derivation)] -> DepGraph.DepGraph
trustGraph nodes = DepGraph.DepGraph (Map.fromList [(path, DepGraph.DepNode path drv (Map.map Set.fromList (drvInputDrvs drv))) | (path, drv) <- nodes])

-- | A little-endian field of two bytes, and one of four.
trustLe16 :: Word16 -> BS.ByteString
trustLe16 value = BS.pack [fromIntegral value, fromIntegral (value `shiftR` 8)]

trustLe32 :: Word32 -> BS.ByteString
trustLe32 value = BS.pack [fromIntegral (value `shiftR` bits) | bits <- [0, 8, 16, 24]]

-- | An ELF header through its type, 64-bit, in the byte order its
-- encoding byte names (1 little-endian, 2 big-endian), with this type.
trustElf :: Word8 -> Word16 -> BS.ByteString
trustElf encoding elfType = BS.pack [0x7F, 0x45, 0x4C, 0x46, 2, encoding, 1] <> BS.replicate 9 0 <> ordered (trustLe16 elfType)
  where
    ordered = if encoding == 2 then BS.reverse else id

-- | A COFF object for a machine, laid out as a compiler lays one out: the
-- file header, naming one section and one symbol and no optional header,
-- the section header, and the symbol table right after it.
trustCoff :: Word16 -> BS.ByteString
trustCoff machine =
  trustLe16 machine
    <> trustLe16 1
    <> trustLe32 0
    <> trustLe32 60
    <> trustLe32 1
    <> trustLe16 0
    <> trustLe16 0
    <> ".text"
    <> BS.replicate 35 0
    <> BS.replicate 18 0

-- | A COFF object in the bigobj form for x86-64, as LLVM writes one for an
-- object of more sections than the plain form counts: the header with
-- its class identifier, one section header, and one 20-byte symbol.
trustBigObj :: BS.ByteString
trustBigObj =
  BS.pack [0, 0, 0xFF, 0xFF]
    <> trustLe16 2
    <> trustLe16 0x8664
    <> trustLe32 0
    <> BS.pack [0xC7, 0xA1, 0xBA, 0xD1, 0xEE, 0xBA, 0xA9, 0x4B, 0xAF, 0x20, 0xFA, 0xF6, 0x6A, 0xA4, 0xDC, 0xB8]
    <> BS.concat (replicate 4 (trustLe32 0))
    <> trustLe32 1
    <> trustLe32 96
    <> trustLe32 1
    <> ".text"
    <> BS.replicate 35 0
    <> BS.replicate 20 0

-- | An ar archive of one member, a COFF object, with the member header
-- the format gives every member.
trustAr :: BS.ByteString
trustAr = "!<arch>\n" <> field 16 "crt2.o/" <> field 12 "0" <> field 6 "0" <> field 6 "0" <> field 8 "644" <> field 10 (BS8.pack (show (BS.length object))) <> "`\n" <> object
  where
    object = trustCoff 0x8664
    field width text = text <> BS.replicate (width - BS.length text) 0x20

-- | 'trustPe' as @pkg/tool.exe@ in a ustar archive, compressed with xz, by
-- Python's lzma module: the suite has no xz compressor.
trustXzArchive :: BS.ByteString
trustXzArchive =
  fromMaybe BS.empty . Hash.hexToBytes $
    "fd377a585a000004e6d6b446020021011c00000010cf58cce007ff004b5d00381ac9159cbbcdf1065aadd096d83e844fa103a52c8bdef734e90ff4360d9ce437ad74279b938ad2a38e3ee7c2d25136f5b6f3ca8685a1de9669221704ebfe730166fada2b7057674ea6730000ac8e93cf09c3d66d0001678010000000320c5b37b1c467fb020000000004595a"

-- | The same archive compressed with bzip2, by Python's bz2 module.
trustBzip2Archive :: BS.ByteString
trustBzip2Archive =
  fromMaybe BS.empty . Hash.hexToBytes $
    "425a683931415926535944dfe55f000036df88cc804001f78042024410628cde400000880820005441400d3401a6807a9ed504a28c868032000043177caa0f6bd410b38ba723a5ae510505db5b18231443389085e9364876c2828444a5ba2b71e2a94e3e01833ccff17724538509044dfe55f0"

-- | What the header scanner makes of strict bytes.
headerOf :: BS.ByteString -> Maybe Trust.CodeKind
headerOf bytes = fst <$> Trust.codeRead (Trust.readChunk Trust.startReading bytes)

-- | Bytes for a file: text, or one kind of prebuilt code, with more after it
-- or cut short.
genFileBytes :: QC.Gen BS.ByteString
genFileBytes = do
  start <- QC.elements ["", "text\n", trustPe, farPe, trustElf 1 3, trustCoff 0x8664, trustBigObj, trustAr]
  more <- QC.chooseInt (0, 1200)
  kept <- QC.frequency [(3, pure maxBound), (1, QC.chooseInt (0, BS.length start))]
  pure (BS.take kept (start <> BS.replicate more 0x20))
  where
    farPe = "MZ" <> BS.replicate 0x3A 0 <> trustLe32 0x140 <> BS.replicate 0x100 0 <> "PE\0\0"

-- | Bytes cut into chunks, none of them empty.
genChunksOf :: BS.ByteString -> QC.Gen [BS.ByteString]
genChunksOf bytes
  | BS.null bytes = pure []
  | otherwise = do
      size <- QC.chooseInt (1, min 100 (BS.length bytes))
      let (chunk, rest) = BS.splitAt size bytes
      (chunk :) <$> genChunksOf rest

-- | Each fixed-output input of a report by output name, with its class.
trustClasses :: Trust.TrustReport -> [(Text, Trust.InputClass)]
trustClasses report = [(spName (Trust.inputOutput input), Trust.inputClass input) | input <- Trust.trInputs report]

-- | The fixed-output inputs a report says a build runs as builders.
trustRunAsBuilders :: Trust.TrustReport -> [StorePath]
trustRunAsBuilders report = [Trust.inputDrvPath input | input <- Trust.trInputs report, Trust.inputClass input == Trust.RunAsBuilder]

-- | What a scan found: this prebuilt code and nothing unread.
codeOnly :: [Trust.FoundCode] -> Trust.ContentFacts
codeOnly code = Trust.ContentFacts code []

-- | A member of a JSON object, or 'Nothing' for a missing member or a
-- value that is not an object.
jsonMember :: Text -> Json -> Maybe Json
jsonMember name value = case value of
  JsonObject members -> Map.lookup name members
  _ -> Nothing

-- | A @prebuiltCode@ entry of the JSON form, for a member of a fetched
-- archive: its kind's key, its member, its digest and the outputs it is
-- the bytes of.
codeJson :: Text -> Text -> Text -> [StorePath] -> Json
codeJson kind member digest copies =
  JsonObject
    ( Map.fromList
        [ ("kind", JsonString kind),
          ("file", JsonNull),
          ("member", JsonString member),
          ("sha256", JsonString digest),
          ("sameBytesAs", JsonArray (map (JsonString . storePathToText defaultStoreDir) copies))
        ]
    )

-- | How the JSON form names each class, which a reader of it keys on.
classJson :: Trust.InputClass -> Text
classJson inputClassValue = case inputClassValue of
  Trust.RunAsBuilder -> "runAsBuilder"
  Trust.HoldsPrebuiltCode -> "holdsPrebuiltCode"
  Trust.NotFullyRead -> "notFullyRead"
  Trust.HoldsNoPrebuiltCode -> "holdsNoPrebuiltCode"

-- | A file of prebuilt code of these bytes, at this place.
codeOf :: Trust.CodeKind -> Trust.CodePlace -> BS.ByteString -> Trust.FoundCode
codeOf kind place bytes = Trust.FoundCode kind place (Hash.sha256Hex bytes)

-- | A file of prebuilt code that a hand-built report's facts name, its
-- bytes its place's text, so that no two places and no fixed-output
-- hash share them.
codeAt :: Trust.CodeKind -> Trust.CodePlace -> Trust.FoundCode
codeAt kind place = codeOf kind place (TE.encodeUtf8 (T.pack (show place)))

-- | One file of prebuilt code of these bytes a scan found, and nothing
-- unread.
oneCodeOf :: Trust.CodeKind -> Trust.CodePlace -> BS.ByteString -> Trust.ContentFacts
oneCodeOf kind place bytes = codeOnly [codeOf kind place bytes]

-- | One file of prebuilt code a hand-built report's facts name, and
-- nothing unread.
oneCode :: Trust.CodeKind -> Trust.CodePlace -> Trust.ContentFacts
oneCode kind place = codeOnly [codeAt kind place]

-- | A scan that read everything and found no prebuilt code.
noCode :: Trust.ContentFacts
noCode = Trust.ContentFacts [] []

-- ---------------------------------------------------------------------------
-- Tests: making the inputs valid and reading them
-- ---------------------------------------------------------------------------

-- | What a store in a test was asked, in order.
data Asked
  = AskedFetch !StorePath
  | AskedSubstitute !StorePath
  | AskedHeld !StorePath
  | AskedScan !StorePath
  deriving (Eq, Show)

-- | A store over a state that records each call, whose fetches,
-- substitutions and held checks answer as the functions given say, and
-- whose scan of a path finds a fact that names it.
scriptedStore ::
  (StorePath -> Either BuildStop ()) ->
  (StorePath -> Either Text ClosureOutcome) ->
  (StorePath -> Either Text Bool) ->
  Fetch.FixedOutputStore (State [Asked])
scriptedStore fetch substitute held =
  Fetch.FixedOutputStore
    { Fetch.fosFetch = \node -> asking (AskedFetch (DepGraph.dnDrvPath node)) (fetch (DepGraph.dnDrvPath node)),
      Fetch.fosSubstitute = \output -> asking (AskedSubstitute output) (substitute output),
      Fetch.fosHeld = \output -> asking (AskedHeld output) (held output),
      Fetch.fosScan = \output -> factsOf output <$ modify' (<> [AskedScan output])
    }
  where
    asking :: Asked -> a -> State [Asked] a
    asking call answer = answer <$ modify' (<> [call])

-- | The facts a scripted scan finds in a path.
factsOf :: StorePath -> Trust.ContentFacts
factsOf output = Trust.ContentFacts [] [Trust.UnreadFile (Just (spName output)) "scripted"]

-- | A fixed-output input, by the letters of its @.drv@ path and its
-- output's, and the builder that makes it.
fixedInput :: Char -> Char -> BS.ByteString -> (DepGraph.DepNode, StorePath)
fixedInput drvLetter outLetter builder =
  (DepGraph.DepNode drvPath (trustDrv output (Just (trustHashOf output)) builder [] []) Map.empty, output)
  where
    drvPath = trustPath drvLetter "input.drv"
    output = trustPath outLetter "input"

-- | An input a builtin fetches, and one that is only substituted.
fetchInput, substituteInput :: Char -> Char -> (DepGraph.DepNode, StorePath)
fetchInput drvLetter outLetter = fixedInput drvLetter outLetter "builtin:fetchurl"
substituteInput drvLetter outLetter = fixedInput drvLetter outLetter "/bin/sh"

-- | The derivation path of an input.
drvOf :: (DepGraph.DepNode, StorePath) -> StorePath
drvOf = DepGraph.dnDrvPath . fst

-- | Run 'Fetch.fetchAndScan' over a scripted store, and answer its result
-- and what the store was asked.
scripted :: Fetch.FixedOutputStore (State [Asked]) -> [(DepGraph.DepNode, StorePath)] -> (Either BuildStop (Map.Map StorePath Trust.ContentFacts), [Asked])
scripted store inputs = runState (Fetch.fetchAndScan store inputs) []

-- | The order inputs are made valid and read in, and the words and status a
-- failure stops it with, over a store that records what it is asked.
testTrustFetch :: IO [Bool]
testTrustFetch = do
  putStrLn "trust/fetch"
  let substituteA = substituteInput 'a' 'b'
      fetchA = fetchInput 'c' 'd'
      substituteB = substituteInput 'e' 'f'
      fetchB = fetchInput 'g' 'h'
      substituteC = substituteInput 'i' 'j'
      mixed = [substituteA, fetchA, substituteB, fetchB]
      outputOf = snd
      always answer = const (Right answer)
      substituted = always ClosureComplete
      holds = always True
      substitutionFailed output = "a substitute for '" <> storePathToText defaultStoreDir output <> "' or a path it references failed"
  sequence
    [ runTest "fetchAndScan fetches every builtin fetch, then substitutes the other inputs, then reads each one the store holds, in order" $
        let heldExceptB output = Right (output /= outputOf substituteB)
            (result, asked) = scripted (scriptedStore (const (Right ())) substituted heldExceptB) mixed
         in assertEqual
              "asked"
              [ AskedFetch (drvOf fetchA),
                AskedFetch (drvOf fetchB),
                AskedSubstitute (outputOf substituteA),
                AskedSubstitute (outputOf substituteB),
                AskedHeld (outputOf substituteA),
                AskedScan (outputOf substituteA),
                AskedHeld (outputOf fetchA),
                AskedScan (outputOf fetchA),
                AskedHeld (outputOf substituteB),
                AskedHeld (outputOf fetchB),
                AskedScan (outputOf fetchB)
              ]
              asked
              `andThen` assertEqual "read" (Right (Map.fromList [(output, factsOf output) | output <- map outputOf [substituteA, fetchA, fetchB]])) result,
      runTest "a failed fetch stops it with the words and status of its build, a failed substitute of the input or of a path it references, a cache that cannot be asked, and a store that cannot be asked with their words and status 1, and nothing after is asked" $
        let failingFetch path = if path == drvOf fetchB then Left (BuildStop "the fetch failed" 102) else Right ()
            substituteAs outcome output = Right (if output == outputOf substituteB then outcome else ClosureComplete)
            unaskable output = if output == outputOf substituteB then Left "the store cannot be asked" else Right ClosureComplete
            heldFails output = if output == outputOf fetchA then Left "the store cannot say" else Right True
            run fetch substitute held = scripted (scriptedStore fetch substitute held) mixed
            (fetchResult, fetchAsked) = run failingFetch substituted holds
            (failedResult, failedAsked) = run (const (Right ())) (substituteAs ClosureFailed) holds
            (referenceResult, referenceAsked) = run (const (Right ())) (substituteAs ClosureReferenceFailed) holds
            (queryResult, queryAsked) = run (const (Right ())) (substituteAs (ClosureQueryFailed "the cache cannot be asked")) holds
            (storeResult, storeAsked) = run (const (Right ())) unaskable holds
            (heldResult, heldAsked) = run (const (Right ())) substituted heldFails
            fetches = [AskedFetch (drvOf fetchA), AskedFetch (drvOf fetchB)]
            substitutes = [AskedSubstitute (outputOf substituteA), AskedSubstitute (outputOf substituteB)]
         in assertEqual "a fetch" (Left (BuildStop "the fetch failed" 102), fetches) (fetchResult, fetchAsked)
              `andThen` assertEqual "a substitute" (Left (BuildStop (substitutionFailed (outputOf substituteB)) 1), fetches <> substitutes) (failedResult, failedAsked)
              `andThen` assertEqual "a reference's substitute" (Left (BuildStop (substitutionFailed (outputOf substituteB)) 1), fetches <> substitutes) (referenceResult, referenceAsked)
              `andThen` assertEqual "a cache" (Left (BuildStop "the cache cannot be asked" 1), fetches <> substitutes) (queryResult, queryAsked)
              `andThen` assertEqual "a store asked to substitute" (Left (BuildStop "the store cannot be asked" 1), fetches <> substitutes) (storeResult, storeAsked)
              `andThen` assertEqual "a store asked what it holds" (Left (BuildStop "the store cannot say" 1), fetches <> substitutes <> [AskedHeld (outputOf substituteA), AskedScan (outputOf substituteA), AskedHeld (outputOf fetchA)]) (heldResult, heldAsked),
      runTest "an input no cache offers, or whose references none offers, is left unread and the rest go on" $
        let inputs = [substituteA, substituteB, fetchA, substituteC]
            outcomes output
              | output == outputOf substituteA = Right ClosureUnavailable
              | output == outputOf substituteB = Right ClosureIncomplete
              | otherwise = Right ClosureComplete
            heldAfter output = Right (output `elem` map outputOf [fetchA, substituteC])
            (result, asked) = scripted (scriptedStore (const (Right ())) outcomes heldAfter) inputs
         in assertEqual "asked" [AskedFetch (drvOf fetchA), AskedSubstitute (outputOf substituteA), AskedSubstitute (outputOf substituteB), AskedSubstitute (outputOf substituteC)] (take 4 asked)
              `andThen` assertEqual "read" (Right (Map.fromList [(output, factsOf output) | output <- map outputOf [fetchA, substituteC]])) result
              `andThen` assertEqual "scans" [AskedScan (outputOf fetchA), AskedScan (outputOf substituteC)] [call | call@(AskedScan _) <- asked],
      runTestM "whatever the inputs and whichever the store holds, every fetch is asked before every substitution and each substitution before every read, and what is read is what is held" $ do
        let letters = zip ['a', 'c' .. 'y'] ['b', 'd' .. 'z']
            inputsOf kinds = [if builtin then fetchInput drvLetter outLetter else substituteInput drvLetter outLetter | ((drvLetter, outLetter), (builtin, _)) <- zip letters kinds]
            property kinds =
              let inputs = inputsOf kinds
                  heldOutputs = [output | ((_, output), (_, isHeld)) <- zip inputs kinds, isHeld]
                  (result, asked) = scripted (scriptedStore (const (Right ())) substituted (\output -> Right (output `elem` heldOutputs))) inputs
                  phase call = case call of
                    AskedFetch _ -> 0 :: Int
                    AskedSubstitute _ -> 1
                    AskedHeld _ -> 2
                    AskedScan _ -> 2
               in QC.conjoin
                    [ QC.counterexample "phases in order" (map phase asked QC.=== sort (map phase asked)),
                      QC.counterexample "read what is held" (fmap Map.keysSet result QC.=== Right (Set.fromList heldOutputs)),
                      QC.counterexample "one question for each input" (length [() | AskedHeld _ <- asked] QC.=== length inputs)
                    ]
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} (QC.forAll (QC.resize 12 (QC.listOf QC.arbitrary)) property)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
    ]

-- | The header scanner over byte strings, the parser's trust command, and
-- the classification over hand built graphs.  In them hex0's builder is
-- the flat seed it fetches, hex0 is pinned to the seed's hash, and a
-- source archive holds a copy of that seed.  As in a stdenv made of binary
-- packages, hello's builder is bash in prebuilt packages builtin:unpack
-- makes one tree of, and prebuilt packages hold its toolchain.
testTrust :: IO [Bool]
testTrust = do
  putStrLn "trust"
  let seed = trustPath 'a' "hex0-seed.exe.drv"
      seedOut = trustPath 'b' "hex0-seed.exe"
      hex0 = trustPath 'c' "hex0.exe.drv"
      hex0Out = trustPath 'd' "hex0.exe"
      hex1 = trustPath 'f' "hex1.exe.drv"
      hex1Out = trustPath 'g' "hex1.exe"
      stage0Archive = trustPath 'h' "stage0-pe32-a81c837.tar.gz.drv"
      stage0ArchiveOut = trustPath 'i' "stage0-pe32-a81c837.tar.gz"
      stage0Tree = trustPath 'j' "stage0-pe32-a81c837.drv"
      stage0TreeOut = trustPath 'k' "stage0-pe32-a81c837"
      bash = trustPath 'l' "bash.tar.zst.drv"
      bashOut = trustPath 'm' "bash.tar.zst"
      runtime = trustPath 'n' "runtime.tar.zst.drv"
      runtimeOut = trustPath 'p' "runtime.tar.zst"
      tools = trustPath 'q' "tools.drv"
      toolsOut = trustPath 'r' "tools"
      gcc = trustPath 's' "gcc.tar.zst.drv"
      gccOut = trustPath 'v' "gcc.tar.zst"
      crt = trustPath 'w' "crt.tar.zst.drv"
      crtOut = trustPath 'x' "crt.tar.zst"
      toolchain = trustPath 'y' "toolchain.drv"
      toolchainOut = trustPath 'z' "toolchain"
      helloSrc = trustPath '0' "hello-2.12.3.tar.gz.drv"
      helloSrcOut = trustPath '1' "hello-2.12.3.tar.gz"
      hello = trustPath '2' "hello.drv"
      helloOut = trustPath '3' "hello"
      setup = trustPath '4' "setup.sh"
      greeting = trustPath '5' "greeting.drv"
      greetingOut = trustPath '6' "greeting"
      root = trustPath '7' "closure.drv"
      rootOut = trustPath '8' "closure"
      fetched output = trustDrv output (Just (trustHashOf output)) "builtin:fetchurl" [] []
      unpacked output inputs = trustDrv output Nothing "builtin:unpack" inputs []
      hex0Drv = trustDrv hex0Out (Just (trustHashOf seedOut)) (trustText seedOut) [seed, stage0Archive] []
      bashExe = trustText toolsOut <> "/bin/bash.exe"
      graph =
        trustGraph
          [ (seed, fetched seedOut),
            (hex0, hex0Drv),
            (hex1, trustDrv hex1Out Nothing (trustText hex0Out) [hex0, stage0Tree] []),
            (stage0Archive, fetched stage0ArchiveOut),
            (stage0Tree, unpacked stage0TreeOut [stage0Archive]),
            (bash, fetched bashOut),
            (runtime, fetched runtimeOut),
            (tools, unpacked toolsOut [bash, runtime]),
            (gcc, fetched gccOut),
            (crt, fetched crtOut),
            (toolchain, unpacked toolchainOut [gcc, crt]),
            (helloSrc, fetched helloSrcOut),
            (hello, trustDrv helloOut Nothing bashExe [tools, toolchain, helloSrc] [setup]),
            (greeting, trustDrv greetingOut Nothing "/bin/sh" [] []),
            (root, trustDrv rootOut Nothing "/bin/sh" [hello, hex1, greeting] [])
          ]
      facts =
        Map.fromList
          [ (seedOut, oneCode Trust.PeImage Trust.FetchedFile),
            (stage0ArchiveOut, oneCode Trust.PeImage (Trust.ArchiveMember "stage0-pe32-a81c8374592e8e897c0863d31c6480ea69669009/bootstrap-seeds/PE32/i386/hex0-seed.exe")),
            (bashOut, oneCode Trust.PeImage (Trust.ArchiveMember "bin/bash.exe")),
            (runtimeOut, oneCode Trust.PeImage (Trust.ArchiveMember "bin/runtime.dll")),
            (gccOut, Trust.ContentFacts [codeAt Trust.PeImage (Trust.ArchiveMember "bin/gcc.exe")] [Trust.UnreadFile Nothing "tar archive stops reading: truncated"]),
            (helloSrcOut, noCode)
          ]
      report = Trust.trustReport facts graph [root]
      builtOut = trustPath '9' "tool"
      built = trustPath 'a' "tool.drv"
      user = trustPath 'b' "user.drv"
      foreignBuilder = trustText (trustPath 'c' "foreign") <> "/bin/sh"
      nonUtf8Builder = trustText builtOut <> "/bin/\xFF"
      provenanceOf drvPath = [(Trust.inputProvenance input, Trust.inputSameHash input) | input <- Trust.trInputs report, Trust.inputDrvPath input == drvPath]
      shell = trustPath 'f' "shell.drv"
      script = trustPath 'g' "script.drv"
      small =
        trustGraph
          [ (seed, fetched seedOut),
            (hex0, hex0Drv),
            (hex1, trustDrv hex1Out Nothing (trustText hex0Out) [hex0] []),
            (stage0Archive, fetched stage0ArchiveOut),
            (helloSrc, fetched helloSrcOut),
            (bash, fetched bashOut),
            (tools, unpacked toolsOut [bash]),
            (shell, trustDrv greetingOut Nothing bashExe [tools] []),
            (script, trustDrv helloOut Nothing (trustText setup) [] [setup]),
            (root, trustDrv rootOut Nothing "/bin/sh" [hex1, helloSrc, shell, script] [setup])
          ]
      smallFacts =
        Map.fromList
          [ (seedOut, oneCode Trust.PeImage Trust.FetchedFile),
            (stage0ArchiveOut, codeOnly [seedCopy, codeAt Trust.ArArchive (Trust.ArchiveMember "stage0-pe32/lib/libc.a")]),
            (helloSrcOut, Trust.ContentFacts [] [Trust.UnreadFile Nothing "gzip stream error: truncated"]),
            (bashOut, oneCode Trust.PeImage (Trust.ArchiveMember "bin/bash.exe"))
          ]
      path = storePathToText defaultStoreDir
      -- stage0-pe32's archive holds a copy of the seed, by its bytes.
      seedCopy = Trust.FoundCode Trust.PeImage (Trust.ArchiveMember "stage0-pe32/bootstrap-seeds/PE32/i386/hex0-seed.exe") (trustHashOf seedOut)
      smallReport = Trust.trustReport smallFacts small [root]
      smallJson = Trust.trustReportJson smallReport
      -- A member of an input of the small report's JSON form.
      inputField name out = jsonMember "fixedOutputInputs" smallJson >>= jsonMember (path out) >>= jsonMember name
  sequence
    [ runTest "a Portable Executable is an MZ header whose e_lfanew points at a PE signature" $
        assertEqual "PE" (Just Trust.PeImage) (headerOf trustPe),
      runTest "an MZ header without a PE signature where e_lfanew points is not prebuilt code" $
        assertEqual "MZ alone" Nothing (headerOf ("MZ" <> BS.replicate 0x3A 0 <> BS.pack [0x40, 0, 0, 0] <> "NE\0\0"))
          `andThen` assertEqual "e_lfanew past the end" Nothing (headerOf ("MZ" <> BS.replicate 0x3A 0 <> BS.pack [0xFF, 0, 0, 0] <> "PE\0\0"))
          `andThen` assertEqual "no e_lfanew" Nothing (headerOf "MZ"),
      runTest "an ELF file is an object, an image or neither by its type, in either byte order" $
        assertEqual
          "kinds"
          (map Just [Trust.ElfObject, Trust.ElfImage, Trust.ElfImage, Trust.ElfObject, Trust.ElfImage, Trust.ElfOther, Trust.ElfOther])
          (map headerOf [trustElf 1 1, trustElf 1 2, trustElf 1 3, trustElf 2 1, trustElf 2 3, trustElf 1 4, BS.pack [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1]]),
      runTest "Mach-O files of each width and order, and the universal form, are prebuilt code" $
        assertEqual
          "formats"
          (map Just [Trust.MachO, Trust.MachO, Trust.MachO, Trust.MachO, Trust.MachOUniversal, Trust.MachOUniversal])
          ( map
              (headerOf . BS.pack)
              [ [0xFE, 0xED, 0xFA, 0xCE],
                [0xCE, 0xFA, 0xED, 0xFE],
                [0xFE, 0xED, 0xFA, 0xCF],
                [0xCF, 0xFA, 0xED, 0xFE],
                [0xCA, 0xFE, 0xBA, 0xBE, 0, 0, 0, 2],
                [0xCA, 0xFE, 0xBA, 0xBF, 0, 0, 0, 1]
              ]
          ),
      runTest "a Java class file, which shares the universal magic, is not prebuilt code" $
        assertEqual "class" Nothing (headerOf (BS.pack [0xCA, 0xFE, 0xBA, 0xBE, 0, 0, 0, 0x34])),
      runTest "a COFF object is one for each machine, in the plain form and the bigobj one" $
        assertEqual "plain" (replicate 4 (Just Trust.CoffObject)) (map (headerOf . trustCoff) [0x014C, 0x8664, 0xAA64, 0x01C4])
          `andThen` assertEqual "bigobj" (Just Trust.CoffObject) (headerOf trustBigObj),
      runTest "a COFF header whose tables do not fit, or that has an optional header, is not an object" $
        assertEqual "symbol table cut" Nothing (headerOf (BS.take 70 (trustCoff 0x8664)))
          `andThen` assertEqual "too many sections" Nothing (headerOf (trustLe16 0x8664 <> trustLe16 0xFFFF <> BS.drop 4 (trustCoff 0x8664)))
          `andThen` assertEqual "optional header" Nothing (headerOf (BS.take 16 (trustCoff 0x8664) <> trustLe16 0xE0 <> BS.drop 18 (trustCoff 0x8664)))
          `andThen` assertEqual "unknown machine" Nothing (headerOf (trustLe16 0x0200 <> BS.drop 2 (trustCoff 0x8664)))
          `andThen` assertEqual "bigobj cut" Nothing (headerOf (BS.take 100 trustBigObj))
          `andThen` assertEqual "bigobj class" Nothing (headerOf (BS.take 12 trustBigObj <> BS.replicate 16 0 <> BS.drop 28 trustBigObj)),
      runTest "text that starts with i386's machine bytes is not a COFF object" $
        assertEqual "text" Nothing (headerOf "L\x01 is how an i386 object's header starts, but this is text\n"),
      runTest "an ar archive is prebuilt code by its magic, members unread" $
        assertEqual "ar" (Just Trust.ArArchive) (headerOf trustAr)
          `andThen` assertEqual "magic alone" (Just Trust.ArArchive) (headerOf "!<arch>\n")
          `andThen` assertEqual "no newline" Nothing (headerOf "!<arch> is how an ar archive starts"),
      runTest "a script is not prebuilt code, whatever its #! line runs" $
        assertEqual "script" Nothing (headerOf "#!/nix/store/hash-bash/bin/bash\necho hello\n")
          `andThen` assertEqual "empty" Nothing (headerOf ""),
      runTest "trust takes a target, -A, --json and its layout, and refuses the flags only build takes" $
        assertEqual "target" (Right (Cli.CmdTrust (Cli.TargetExpr "1") (Just "a.b") Cli.TrustLines Cli.IndentedOnTerminal)) (Cli.optCommand <$> Cli.parseArgs ["trust", "--expr", "1", "-A", "a.b"])
          `andThen` assertEqual "json" (Right (Cli.CmdTrust (Cli.TargetExpr "1") Nothing Cli.TrustJson Cli.IndentedOnTerminal)) (Cli.optCommand <$> Cli.parseArgs ["trust", "--json", "--expr", "1"])
          `andThen` assertEqual "pretty" (Right (Cli.CmdTrust (Cli.TargetExpr "1") Nothing Cli.TrustJson Cli.Indented)) (Cli.optCommand <$> Cli.parseArgs ["trust", "--no-pretty", "--expr", "1", "--json", "--pretty"])
          `andThen` assertEqual "no-pretty" (Right (Cli.CmdTrust (Cli.TargetExpr "1") Nothing Cli.TrustJson Cli.Compact)) (Cli.optCommand <$> Cli.parseArgs ["trust", "--pretty", "--json", "--no-pretty", "--expr", "1"])
          `andThen` assertEqual "check" (Left "unknown trust flag: --check") (Cli.optCommand <$> Cli.parseArgs ["trust", "--check", "--expr", "1"])
          `andThen` assertEqual "out-link" (Left "unknown trust flag: -o") (Cli.optCommand <$> Cli.parseArgs ["trust", "-o", "result", "--expr", "1"])
          `andThen` assertEqual "no-out-link" (Left "unknown trust flag: --no-out-link") (Cli.optCommand <$> Cli.parseArgs ["trust", "--no-out-link", "--expr", "1"])
          `andThen` assertEqual "exec-wrapper" (Left "unknown trust flag: --exec-wrapper") (Cli.optCommand <$> Cli.parseArgs ["trust", "--exec-wrapper", "x86_64-windows=wine", "--expr", "1"]),
      runTest "every fixed-output derivation of the closure is an input, one with inputs of its own included" $
        assertEqual
          "inputs"
          (sort [seed, hex0, stage0Archive, bash, runtime, gcc, crt, helloSrc])
          (sort (map (DepGraph.dnDrvPath . fst) (Trust.fixedOutputInputs graph [root]))),
      runTest "each fixed-output input lands in the class its facts give it" $
        assertEqual
          "classes"
          [ ("bash.tar.zst", Trust.RunAsBuilder),
            ("crt.tar.zst", Trust.NotFullyRead),
            ("gcc.tar.zst", Trust.HoldsPrebuiltCode),
            ("hello-2.12.3.tar.gz", Trust.HoldsNoPrebuiltCode),
            ("hex0-seed.exe", Trust.RunAsBuilder),
            ("hex0.exe", Trust.RunAsBuilder),
            ("runtime.tar.zst", Trust.RunAsBuilder),
            ("stage0-pe32-a81c837.tar.gz", Trust.HoldsPrebuiltCode)
          ]
          (trustClasses report),
      runTest "a flat seed that is a builder runs as one, and so does a fixed output built from it" $
        assertEqual
          "builders"
          [(seed, Map.singleton (trustText seedOut) 1, Map.empty), (hex0, Map.singleton (trustText hex0Out) 1, Map.empty)]
          [(Trust.inputDrvPath input, Trust.inputBuilders input, Trust.inputTreeBuilders input) | input <- Trust.trInputs report, Trust.inputDrvPath input `elem` [seed, hex0]],
      runTest "a fixed output the closure builds names its builder, and two pinned to one hash name each other" $
        assertEqual "seed" [(Trust.FetchedBy "builtin:fetchurl", [hex0Out])] (provenanceOf seed)
          `andThen` assertEqual "hex0" [(Trust.BuiltBy (trustText seedOut), [seedOut])] (provenanceOf hex0)
          `andThen` assertEqual "archive" [(Trust.FetchedBy "builtin:fetchurl", [])] (provenanceOf stage0Archive),
      runTest "packages builtin:unpack makes the builder's tree of run as builders, as part of the tree" $
        assertEqual
          "builders"
          [(Map.empty, Map.singleton bashExe 1), (Map.empty, Map.singleton bashExe 1)]
          [(Trust.inputBuilders input, Trust.inputTreeBuilders input) | input <- Trust.trInputs report, Trust.inputDrvPath input `elem` [bash, runtime]],
      runTest "a host program, the builtins and the input sources are counted" $
        assertEqual "outside" (Map.singleton "/bin/sh" 2) (Trust.trOutsideBuilders report)
          `andThen` assertEqual "builtins" (Map.fromList [("builtin:fetchurl", 7), ("builtin:unpack", 3)]) (Trust.trBuiltinBuilders report)
          `andThen` assertEqual "source builders" Map.empty (Trust.trSourceBuilders report)
          `andThen` assertEqual "sources" (Set.singleton setup) (Trust.trSources report),
      runTest "a builder a program in the closure made runs nothing as a fixed-output input" $
        let made =
              trustGraph
                [ (seed, fetched seedOut),
                  (built, trustDrv builtOut Nothing "/bin/sh" [seed] []),
                  (user, trustDrv rootOut Nothing (trustText builtOut <> "/bin/tool") [built] [])
                ]
         in assertEqual "run as builders" [] (trustRunAsBuilders (Trust.trustReport Map.empty made [user]))
              `andThen` assertEqual "outside" (Map.singleton "/bin/sh" 1) (Trust.trOutsideBuilders (Trust.trustReport Map.empty made [user])),
      runTest "a builder whose path in its store path is not UTF-8 is still in that store path" $
        let made =
              trustGraph
                [ (built, trustDrv builtOut (Just (trustHashOf builtOut)) "builtin:fetchurl" [] []),
                  (user, trustDrv rootOut Nothing nonUtf8Builder [built] [])
                ]
         in assertEqual "run as builders" [built] (trustRunAsBuilders (Trust.trustReport Map.empty made [user])),
      runTest "a builder in a store path the closure does not provide is outside it, and one in its sources is a source builder" $
        let foreignGraph = trustGraph [(user, trustDrv rootOut Nothing foreignBuilder [] [])]
            sourceReport = Trust.trustReport Map.empty (trustGraph [(user, trustDrv rootOut Nothing (trustText setup) [] [setup])]) [user]
         in assertEqual "foreign" (Map.singleton foreignBuilder 1) (Trust.trOutsideBuilders (Trust.trustReport Map.empty foreignGraph [user]))
              `andThen` assertEqual "source outside" Map.empty (Trust.trOutsideBuilders sourceReport)
              `andThen` assertEqual "source builder" (Map.singleton (trustText setup) 1) (Trust.trSourceBuilders sourceReport),
      runTest "only a fixed-output derivation a builtin fetches with no input is fetched by trust" $
        assertEqual
          "fetched"
          [True, False, False, False]
          (map Trust.fetchedByBuiltin [fetched seedOut, hex0Drv, unpacked stage0TreeOut [stage0Archive], trustDrv seedOut (Just (trustHashOf seedOut)) "builtin:fetchurl" [] [setup]]),
      runTest "the report lists the opaque inputs first, each with how it came to be, then the counts, then what it does not say" $
        assertEqual
          "lines"
          [ "Fixed-output inputs run as builders: 3",
            "  " <> path bashOut,
            "    fetched by builtin:fetchurl",
            "    in the tree of the builder of 1 derivation: " <> bytesText bashExe,
            "    PE image: bin/bash.exe",
            "  " <> path seedOut,
            "    fetched by builtin:fetchurl",
            "    same hash as " <> path hex0Out,
            "    builder of 1 derivation: " <> path seedOut,
            "    PE image: the fetched file",
            "  " <> path hex0Out,
            "    built in the closure by " <> path seedOut <> ", its bytes pinned by its hash",
            "    same hash as " <> path seedOut,
            "    builder of 1 derivation: " <> path hex0Out,
            "    not read: the store does not hold it",
            "Fixed-output inputs holding prebuilt code: 1",
            "  " <> path stage0ArchiveOut,
            "    fetched by builtin:fetchurl",
            "    PE image: stage0-pe32/bootstrap-seeds/PE32/i386/hex0-seed.exe, the bytes of " <> path seedOut <> " and " <> path hex0Out,
            "    ar archive: stage0-pe32/lib/libc.a",
            "Fixed-output inputs not fully read: 1",
            "  " <> path helloSrcOut,
            "    fetched by builtin:fetchurl",
            "    not read: gzip stream error: truncated",
            "Fixed-output inputs holding no prebuilt code: 0",
            "Builders outside the closure: 1",
            "  /bin/sh, for 1 derivation",
            "Builders in input sources: 1",
            "  " <> path setup <> ", for 1 derivation",
            "Builtin builders: 2",
            "  builtin:fetchurl, for 4 derivations",
            "  builtin:unpack, for 1 derivation",
            "Input sources: 1",
            "This reports what the closure relies on, not whether any of it is safe."
          ]
          (Trust.renderTrustReport smallReport),
      runTest "the JSON form gives each input's class, how it comes to be and what its scan found, the seed's copy as the seed, and the builders and sources" $
        assertEqual "version" (Just (JsonInt Trust.trustReportJsonVersion)) (jsonMember "version" smallJson)
          `andThen` assertEqual
            "seed"
            (Just (JsonString "runAsBuilder"), Just (JsonString "builtin:fetchurl"), Just (JsonArray [JsonString (path hex0Out)]), Just (JsonObject (Map.singleton (path seedOut) (JsonInt 1))))
            (inputField "class" seedOut, inputField "fetchedBy" seedOut, inputField "sameHash" seedOut, inputField "builderOf" seedOut)
          `andThen` assertEqual
            "hex0"
            (Just (JsonString (path seedOut)), Nothing, Just (JsonBool False), Just (JsonArray []))
            (inputField "builtBy" hex0Out, inputField "fetchedBy" hex0Out, inputField "inStore" hex0Out, inputField "prebuiltCode" hex0Out)
          `andThen` assertEqual
            "archive"
            ( Just (JsonString "holdsPrebuiltCode"),
              Just
                ( JsonArray
                    [ codeJson "peImage" "stage0-pe32/bootstrap-seeds/PE32/i386/hex0-seed.exe" (trustHashOf seedOut) [seedOut, hex0Out],
                      codeJson "arArchive" "stage0-pe32/lib/libc.a" (Trust.fcSha256 (codeAt Trust.ArArchive (Trust.ArchiveMember "stage0-pe32/lib/libc.a"))) []
                    ]
                )
            )
            (inputField "class" stage0ArchiveOut, inputField "prebuiltCode" stage0ArchiveOut)
          `andThen` assertEqual
            "unread"
            (Just (JsonArray [JsonObject (Map.fromList [("file", JsonNull), ("reason", JsonString "gzip stream error: truncated")])]))
            (inputField "notRead" helloSrcOut)
          `andThen` assertEqual
            "builders and sources"
            ( Just (JsonObject (Map.singleton "/bin/sh" (JsonInt 1))),
              Just (JsonObject (Map.singleton (path setup) (JsonInt 1))),
              Just (JsonObject (Map.fromList [("builtin:fetchurl", JsonInt 4), ("builtin:unpack", JsonInt 1)])),
              Just (JsonArray [JsonString (path setup)])
            )
            (jsonMember "buildersOutsideClosure" smallJson, jsonMember "buildersInInputSources" smallJson, jsonMember "builtinBuilders" smallJson, jsonMember "inputSources" smallJson),
      runTestM "the JSON form names every fixed-output input once, under its output, in the class the lines give it" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genTrustCase $ \(nodes, _, rootPath, caseFacts) ->
              QC.within 2000000 $
                let caseReport = Trust.trustReport caseFacts (trustGraph nodes) [rootPath]
                    named = case jsonMember "fixedOutputInputs" (Trust.trustReportJson caseReport) of
                      Just (JsonObject inputs) -> Map.map (jsonMember "class") inputs
                      _ -> Map.empty
                 in named QC.=== Map.fromList [(path (Trust.inputOutput input), Just (JsonString (classJson (Trust.inputClass input)))) | input <- Trust.trInputs caseReport]
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTestM "every fixed-output derivation of a closure is in the report once, in one class, cycles and all" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genTrustCase $ \(nodes, fixedHere, rootPath, caseFacts) ->
              QC.within 2000000 $
                let caseGraph = trustGraph nodes
                    caseReport = Trust.trustReport caseFacts caseGraph [rootPath]
                    expected = sort (Set.toList (Set.intersection fixedHere (trustReachable caseGraph rootPath)))
                    counts = [readMaybe (T.unpack (T.takeWhileEnd isDigit line)) | line <- Trust.renderTrustReport caseReport, "Fixed-output inputs" `T.isPrefixOf` line]
                 in sort (map Trust.inputDrvPath (Trust.trInputs caseReport)) QC.=== expected
                      QC..&&. sum (catMaybes counts) QC.=== length expected
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTestM "what runs as a builder is read from the graph alone, whatever the scans found" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genTrustCase $ \(nodes, _, rootPath, caseFacts) ->
              QC.within 2000000 $
                let caseGraph = trustGraph nodes
                 in trustRunAsBuilders (Trust.trustReport caseFacts caseGraph [rootPath]) QC.=== trustRunAsBuilders (Trust.trustReport Map.empty caseGraph [rootPath])
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
    ]

-- | The derivations a root reaches in a graph, itself included.
trustReachable :: DepGraph.DepGraph -> StorePath -> Set.Set StorePath
trustReachable (DepGraph.DepGraph graph) root = go Set.empty [root]
  where
    go seen [] = seen
    go seen (path : rest)
      | Set.member path seen = go seen rest
      | otherwise = case Map.lookup path graph of
          Nothing -> go seen rest
          Just node -> go (Set.insert path seen) (Map.keys (DepGraph.dnDeps node) ++ rest)

-- | What kind of output a generated derivation has.
data TrustOutputKind = FixedKind | FloatingKind | ImpureKind | InputAddressedKind
  deriving (Show, Enum, Bounded)

-- | Up to a dozen derivations, each with a fixed, floating, impure or
-- input-addressed output, built by a host program, a builtin, something
-- inside another's output or an input source, each depending on any of
-- them, itself and cycles included; which of them are fixed-output, as
-- generated; a root among them; and facts for some of their outputs.
genTrustCase :: QC.Gen ([(StorePath, Derivation)], Set.Set StorePath, StorePath, Map.Map StorePath Trust.ContentFacts)
genTrustCase = do
  count <- QC.chooseInt (1, length letters)
  let ids = take count letters
      drvPathOf letter = trustPath letter "node.drv"
      outOf letter = trustPath letter "node"
      source = trustPath 'z' "source"
      outputFor letter kind = case kind of
        FixedKind -> DerivationOutput "out" (outOf letter) "sha256" (trustHashOf (outOf letter))
        FloatingKind -> DerivationOutput "out" (outOf letter) "r:sha256" ""
        ImpureKind -> DerivationOutput "out" (outOf letter) "r:sha256" "impure"
        InputAddressedKind -> DerivationOutput "out" (outOf letter) "" ""
      builderFor =
        QC.oneof
          [ pure "/bin/sh",
            pure "builtin:fetchurl",
            pure "builtin:unpack",
            pure (trustText source),
            (\letter sub -> trustText (outOf letter) <> sub) <$> QC.elements ids <*> QC.elements ["", "/bin/tool"]
          ]
      nodeFor letter = do
        kind <- QC.elements [minBound .. maxBound]
        builder <- builderFor
        inputs <- QC.sublistOf ids
        sources <- QC.elements [[], [source]]
        pure ((drvPathOf letter, (trustDrv (outOf letter) Nothing builder (map drvPathOf inputs) sources) {drvOutputs = [outputFor letter kind]}), kind)
      factFor = do
        code <- QC.sublistOf [codeAt Trust.PeImage Trust.FetchedFile, codeAt Trust.ElfImage (Trust.TreeFile "bin/tool")]
        unread <- QC.sublistOf [Trust.UnreadFile Nothing "unreadable"]
        pure (Trust.ContentFacts code unread)
  generated <- traverse nodeFor ids
  root <- QC.elements ids
  scanned <- QC.sublistOf ids
  facts <- traverse (\letter -> (,) (outOf letter) <$> factFor) scanned
  pure
    ( map fst generated,
      Set.fromList [path | ((path, _), FixedKind) <- generated],
      drvPathOf root,
      Map.fromList facts
    )
  where
    letters = "abcdfghijklm"

-- | 'Nix.Trust.Scan.scanFetched' over files and trees written here: a
-- fetched file, a tar archive in each compression it opens, a package of
-- object code, a tree, and the limits of the scan.  Names are chosen
-- against the format each file has, since the bytes decide.
testTrustScanIO :: IO [Bool]
testTrustScanIO = do
  putStrLn "trust/scan"
  tmpBase <- getTemporaryDirectory
  canLink <- symlinksAvailable
  let root = tmpBase </> "nova-nix-test-trust-scan"
      at = (root </>)
      member = Trust.ArchiveMember
      archive = Tar.write [tarDir "pkg", tarFile "pkg/bin/tool.exe" (BL.fromStrict trustPe), tarFile "pkg/bin/run.sh" "#!/bin/sh\necho hi\n", tarFile "pkg/README" "readme\n"]
      elf = trustElf 1 3
      machO = BS.pack [0xCF, 0xFA, 0xED, 0xFE, 7, 0, 0, 1]
      nested = GZip.compress (Tar.write [tarFile "inner/x.exe" (BL.fromStrict trustPe)])
      zstdTar = BL.toStrict (zstdArchive [tarFile "usr/bin/tool" (BL.fromStrict elf)])
      objectCode =
        zstdArchive
          [ tarFile "include/stdio.h" "int printf(const char *, ...);\n",
            tarFile "lib/crt2.o" (BL.fromStrict (trustCoff 0x8664)),
            tarFile "lib/libmingw32.a" (BL.fromStrict trustAr)
          ]
      skippable = BS.pack [0x50, 0x2A, 0x4D, 0x18, 4, 0, 0, 0] <> "pzst"
      write name bytes = createDirectoryIfMissing True (takeDirectory (at name)) >> BS.writeFile (at name) bytes
      crtOut = trustPath 'x' "crt.tar.zst"
      crtDrv = trustPath 'w' "crt.tar.zst.drv"
      crtGraph = trustGraph [(crtDrv, trustDrv crtOut (Just (trustHashOf crtOut)) "builtin:fetchurl" [] [])]
  bracket_
    ( do
        forceRemoveIfExists root
        write "seed.txt" trustPe
        write "script.exe" "#!/bin/sh\necho hi\n"
        write "source.exe" (BL.toStrict (GZip.compress archive))
        write "package.tar.gz" zstdTar
        write "skippable.tar.zst" (skippable <> zstdTar)
        write "package.tar.xz" trustXzArchive
        write "package.tar.bz2" trustBzip2Archive
        write "plain.tar" (BL.toStrict archive)
        write "crt.tar.zst" (BL.toStrict objectCode)
        write "library.txt" trustAr
        write "nested.tar.gz" (BL.toStrict (GZip.compress (Tar.write [tarFile "outer/inner.tar.gz" nested])))
        write "corrupt.tar.gz" (BS.pack [0x1F, 0x8B, 0x08] <> "not a deflate stream")
        write "notes.bz2" "BZh is how a bzip2 stream starts\n"
        write "tools.tar" "PK\x03\x04 a zip archive's local file header\n"
        write ("tree" </> "bin" </> "tool") machO
        write ("tree" </> "src" </> "main.c") "int main(void) { return 0; }\n"
        write ("tree" </> "tests" </> "broken.xz") (BS.take 12 trustXzArchive)
        write ("tree" </> "vendor" </> "blob") (BL.toStrict nested)
        write ("outside" </> "tool.exe") trustPe
        createDirectoryIfMissing True (at "linked")
        when canLink (Dir.createFileLink (at ("outside" </> "tool.exe")) (at ("linked" </> "tool.exe")))
    )
    (forceRemoveIfExists root)
    $ do
      results <- traverse (scanFetched . at) ["seed.txt", "script.exe", "source.exe", "package.tar.gz", "skippable.tar.zst", "package.tar.xz", "package.tar.bz2", "plain.tar", "crt.tar.zst", "library.txt", "nested.tar.gz", "corrupt.tar.gz", "notes.bz2", "tools.tar", "tree", "linked"]
      case results of
        [seedFacts, scriptFacts, sourceFacts, zstdFacts, skippableFacts, xzFacts, bzip2Facts, plainFacts, crtFacts, libraryFacts, nestedFacts, corruptFacts, notesFacts, zipFacts, treeFacts, linkedFacts] ->
          sequence
            [ runTest "a fetched file that is a Portable Executable is one, whatever its name" $
                assertEqual "seed" (oneCodeOf Trust.PeImage Trust.FetchedFile trustPe) seedFacts,
              runTest "a script holds no prebuilt code, whatever its name" $
                assertEqual "script" noCode scriptFacts,
              runTest "a gzip tar archive is opened, and only its prebuilt code is reported" $
                assertEqual "source" (oneCodeOf Trust.PeImage (member "pkg/bin/tool.exe") trustPe) sourceFacts,
              runTest "a zstd tar archive is opened, whatever its name, and so is one a skippable frame starts" $
                assertEqual "zstd" (oneCodeOf Trust.ElfImage (member "usr/bin/tool") elf) zstdFacts
                  `andThen` assertEqual "skippable" (oneCodeOf Trust.ElfImage (member "usr/bin/tool") elf) skippableFacts,
              runTest "xz and bzip2 tar archives are opened" $
                assertEqual "xz" (oneCodeOf Trust.PeImage (member "pkg/tool.exe") trustPe) xzFacts
                  `andThen` assertEqual "bzip2" (oneCodeOf Trust.PeImage (member "pkg/tool.exe") trustPe) bzip2Facts,
              runTest "an uncompressed tar archive is opened" $
                assertEqual "plain" (oneCodeOf Trust.PeImage (member "pkg/bin/tool.exe") trustPe) plainFacts,
              runTest "a package of an object and a static library holds prebuilt code, both named" $
                assertEqual "crt" (codeOnly [codeOf Trust.CoffObject (member "lib/crt2.o") (trustCoff 0x8664), codeOf Trust.ArArchive (member "lib/libmingw32.a") trustAr]) crtFacts
                  `andThen` assertEqual
                    "class"
                    [Trust.HoldsPrebuiltCode]
                    (map Trust.inputClass (Trust.trInputs (Trust.trustReport (Map.singleton crtOut crtFacts) crtGraph [crtDrv]))),
              runTest "a fetched ar archive is one file of prebuilt code, whatever its name" $
                assertEqual "library" (oneCodeOf Trust.ArArchive Trust.FetchedFile trustAr) libraryFacts,
              runTest "an archive inside an archive is not opened" $
                assertEqual "nested" noCode nestedFacts,
              runTest "a stream that does not decode is not read, with why" $
                case corruptFacts of
                  Trust.ContentFacts [] [Trust.UnreadFile Nothing reason] | "gzip stream error: " `T.isPrefixOf` reason -> Pass
                  other -> Fail (T.pack (show other)),
              runTest "text that starts as a bzip2 magic does, without its block size, is read as it is" $
                assertEqual "notes" noCode notesFacts,
              runTest "an archive in a format the scan does not open is not read, whatever its name" $
                assertEqual "zip" (Trust.ContentFacts [] [Trust.UnreadFile Nothing "a zip archive, which the scan does not open"]) zipFacts,
              runTest "each file of a tree is read in name order, an archive in it is opened, and one that does not decode is not read" $
                case treeFacts of
                  Trust.ContentFacts code [Trust.UnreadFile (Just "tests/broken.xz") reason]
                    | "xz stream error: " `T.isPrefixOf` reason ->
                        assertEqual "code" [codeOf Trust.MachO (Trust.TreeFile "bin/tool") machO, codeOf Trust.PeImage (Trust.TreeArchiveMember "vendor/blob" "inner/x.exe") trustPe] code
                  other -> Fail (T.pack (show other)),
              runTest "a symbolic link in a tree is not followed" $
                if canLink then assertEqual "linked" noCode linkedFacts else Pass
            ]
        _ -> sequence [runTest "trust scan results" (Fail "one result per fixture expected")]

-- ---------------------------------------------------------------------------
-- Tests: trust over tar archives and compressed files
-- ---------------------------------------------------------------------------

-- | The size of the blocks a tar archive is made of.
tarBlock :: Int
tarBlock = 512

-- | A tar archive of these files, without its end marker.
tarOf :: Magic -> [(BS.ByteString, BS.ByteString)] -> BS.ByteString
tarOf magic files = BS.concat [Archive.member magic '0' name "" bytes | (name, bytes) <- files]

-- | Where each of these files ends in 'tarOf', its padding included.
tarEnds :: [(BS.ByteString, BS.ByteString)] -> [Int]
tarEnds files = drop 1 (scanl (+) 0 [BS.length (tarOf MagicUstar [named]) | named <- files])

-- | The prebuilt code among these files, as a scan of their archive names
-- it.
tarCode :: [(BS.ByteString, BS.ByteString)] -> [Trust.FoundCode]
tarCode files = [codeOf kind (Trust.ArchiveMember (TE.decodeUtf8 name)) bytes | (name, bytes) <- files, Just kind <- [headerOf bytes]]

-- | Up to four files for an archive.
genTarFiles :: QC.Gen [(BS.ByteString, BS.ByteString)]
genTarFiles = do
  count <- QC.chooseInt (1, 4)
  traverse (\index -> (,) ("pkg/file" <> BS8.pack (show index)) <$> genFileBytes) [1 .. count]

-- | A header with other bytes in the field that starts at an offset, which is
-- before the checksum's.
withField :: Int -> BS.ByteString -> BS.ByteString -> BS.ByteString
withField offset field header = Archive.withChecksum (BS.take 148 changed <> BS.replicate 8 0x20 <> BS.drop 156 changed)
  where
    changed = BS.take offset header <> field <> BS.drop (offset + BS.length field) header

-- | A header with other bytes in its size field.
withSizeField :: BS.ByteString -> BS.ByteString -> BS.ByteString
withSizeField = withField 124

-- | The octal digits of a header's checksum, and the number that octal digits
-- are.
checksumDigits :: BS.ByteString -> BS.ByteString
checksumDigits = BS.take 6 . BS.drop 148

octalValue :: BS.ByteString -> Int
octalValue = BS.foldl' (\value digit -> value * 8 + fromIntegral digit - 0x30) 0

-- | A source of these bytes in one chunk.
chunksOnce :: BS.ByteString -> IO (IO BS.ByteString)
chunksOnce bytes = do
  held <- newIORef bytes
  pure (atomicModifyIORef' held (BS.empty,))

-- | 'Nix.Trust.Scan.scanFetched' over tar archives and compressed files, each
-- of which holds a Portable Executable that is either found or reported to be
-- where the scan does not see it.
testTrustTarIO :: IO [Bool]
testTrustTarIO = do
  putStrLn "trust/tar"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-trust-tar"
      fetched = root </> "fetched"
      scanOf bytes = BS.writeFile fetched bytes >> scanFetched fetched
      scansTo name bytes expected = runTestM name (assertEqual "facts" expected <$> scanOf bytes)
      -- The code found, and one reason for not reading all, by its start.
      notWhole name bytes code start = runTestM name $ do
        facts <- scanOf bytes
        pure $ case Trust.cfUnread facts of
          [Trust.UnreadFile Nothing reason] | start `T.isPrefixOf` reason -> assertEqual "code" code (Trust.cfCode facts)
          _ -> Fail (T.pack (show facts))
      -- Each file not read to its end, for a reason that starts so.
      allNotWhole files = do
        facts <- traverse (scanOf . snd) files
        pure $
          if and (zipWith (\(start, _) scanned -> [start] == [T.take (T.length start) (Trust.ufReason unread) | unread <- Trust.cfUnread scanned]) files facts)
            then Pass
            else Fail (T.pack (show facts))
      plain = tarOf MagicUstar
      member = Archive.member MagicUstar
      ending = Archive.endMark
      note = ("pkg/notes", "text\n")
      tool = ("pkg/tool.exe", trustPe)
      stray = ("pkg/stray", trustPe)
      found = tarCode [tool]
      archive = plain [note, tool] <> ending
      paxHeader records = member 'x' "pkg/PaxHeaders/next" "" (Archive.paxBytes records)
      longName = Archive.member MagicGnu 'L' "././@LongLink" "" (BS.replicate 120 0x6E <> "\0")
      gzipped = BL.toStrict . GZip.compress . BL.fromStrict
      zstdOf = BL.toStrict . ZstdL.compress testZstdCompressionLevel . BL.fromStrict
      disputed name = Trust.UnreadFile Nothing ("the headers of its member " <> name <> " are not written plainly, so other tar programs may read it differently")
      -- An executable as a member of its own, which a scan reports only when
      -- it reads the member's header as one.
      evil = plain [stray]
      afterEnd = Trust.UnreadFile Nothing "other bytes follow the end of the tar archive"
      stops = "tar archive stops reading: "
      elf = trustElf 1 3
      elfHeader = Archive.withChecksum (elf <> BS.replicate (148 - BS.length elf) 0 <> BS.replicate 8 0x20 <> BS.replicate (tarBlock - 156) 0)
      peHeader = Archive.member MagicUstar '0' trustPe "" trustAr <> ending
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root)
    (forceRemoveIfExists root)
    $ sequence
      [ runTestM "what a file is does not depend on the chunks it is read in" $
          Archive.property $
            QC.forAll genFileBytes $ \bytes ->
              QC.forAll (genChunksOf bytes) $ \chunks ->
                Trust.codeRead (foldl' Trust.readChunk Trust.startReading chunks) QC.=== fmap (,Hash.sha256Hex bytes) (headerOf bytes),
        -- Members and their sizes.
        scansTo
          "a link, a directory and a name that ends in a slash have no bytes, whatever size their headers state"
          (BS.concat [Archive.headerBlock MagicUstar flag name (2 * tarBlock) link <> plain [(target, trustPe)] | (flag, name, link, target) <- [('1', "pkg/hard", "pkg/a", "pkg/a"), ('2', "pkg/soft", "pkg/b", "pkg/b"), ('5', "pkg/sub", "", "pkg/c"), ('0', "pkg/slash/", "", "pkg/d")]] <> ending)
          (Trust.ContentFacts (tarCode [("pkg/" <> name, trustPe) | name <- ["a", "b", "c", "d"]]) (map disputed ["pkg/hard", "pkg/soft", "pkg/sub", "pkg/slash/"])),
        runTestM "headers that have a program skip a block where this reader finds none to skip are reported" $ do
          -- The block is the header of a file that holds the executable.
          let hidden = Archive.headerBlock MagicUstar '0' "pkg/junk" (BS.length evil) "" <> evil
              sized magic flag name = Archive.headerBlock magic flag name tarBlock (if flag `elem` ("12" :: String) then "pkg/notes" else "")
              empty = Archive.headerBlock MagicUstar '0' "pkg/m" 0 ""
              sizeRecord = Archive.paxBytes [("size", "512")]
              longKey = Archive.paxBytes [(BS.replicate 600 0x6B, "v")]
              paxOf = member 'x' "PaxHeaders/m" ""
              hiding =
                [ -- A size that libarchive takes no body for.
                  sized MagicUstar '5' "pkg/m",
                  sized MagicUstar '2' "pkg/m",
                  sized MagicNone '1' "pkg/m",
                  sized MagicUstar '1' "pkg/m",
                  sized MagicGnu '1' "pkg/m",
                  -- A size field that is not a plain number.
                  withSizeField "00000000900\0" (sized MagicUstar '0' "pkg/m"),
                  withSizeField "\0\&0000001000" (sized MagicUstar '0' "pkg/m"),
                  withSizeField "00000001900\0" (sized MagicUstar '5' "pkg/m"),
                  -- A size in a pax body that libarchive gives up on before it.
                  paxOf (longKey <> sizeRecord) <> empty,
                  paxOf ("4 =\n" <> sizeRecord) <> empty,
                  member 'g' "pax_global_header" "" (longKey <> sizeRecord) <> empty,
                  paxOf (longKey <> Archive.paxBytes [("GNU.sparse.major", "1"), ("GNU.sparse.minor", "0"), ("GNU.sparse.realsize", "512")]) <> empty,
                  -- A size that a pax body gives in another way.
                  paxHeader [("size", "0")] <> sized MagicUstar '0' "pkg/m",
                  paxHeader [("size", "+512")] <> empty,
                  paxHeader [("size", "512"), ("size", "0")] <> empty,
                  paxHeader [(" size", "512")] <> empty,
                  paxHeader [("comment", "c\n12 size=512")] <> empty,
                  withFilling "13 comment=c\n" sizeRecord <> empty,
                  paxOf "012 a=bcdef\n" <> empty,
                  -- A type of its own, which a program may take for a name.
                  member 'N' "pkg/m" "" ""
                ]
              withFilling body filling = Archive.headerBlock MagicUstar 'x' "PaxHeaders/m" (BS.length body) "" <> BS.take tarBlock (body <> filling <> BS.replicate tarBlock 0)
          facts <- traverse (\hider -> scanOf (plain [note] <> hider <> hidden <> ending)) hiding
          pure (allFailures [assertEqual (T.pack (show index)) (Trust.ContentFacts [] [disputed "pkg/m"]) scanned | (index, scanned) <- zip [0 :: Int ..] facts]),
        runTestM "headers that have a program take a file's contents for members are reported" $ do
          let filled = named MagicUstar '0'
              named magic flag name = Archive.headerBlock magic flag name (BS.length evil) ""
              long name = Archive.member MagicGnu 'L' "././@LongLink" "" (name <> "\0")
              label = Archive.member MagicGnu 'V' "label" "" ""
              sizeOf = BS8.pack (show (BS.length evil))
              cut = BS.replicate 99 0x6E <> "/"
              checksummed field header = BS.take 148 header <> BS.take 8 (field <> BS.replicate 8 0) <> BS.drop 156 header
              hiding =
                [ -- A name that is a directory's.
                  ("pkg/d/", long "pkg/d/" <> long "pkg/d/" <> named MagicGnu '\0' "pkg/d/"),
                  ("pkg/d/", label <> label <> named MagicGnu '\0' "pkg/d/"),
                  ("pkg/d/", member 'x' "PaxHeaders/m" "" "x\n" <> named MagicUstar '\0' "pkg/d/"),
                  ("pkg/m", paxHeader [("path", "pkg/d/")] <> long "pkg/m" <> filled "pkg/f"),
                  ("pkg/m", long "pkg/m" <> filled "pkg/d/"),
                  ("pkg/m", paxHeader [("path", "pkg/m")] <> filled "pkg/d/"),
                  ("pkg/m", long "pkg/m" <> named MagicGnu '\0' cut),
                  -- A name or a link target that is missing, or not one name.
                  ("", filled ""),
                  ("pkg/m", Archive.headerBlock MagicUstar '0' "pkg/m" (BS.length evil) "pkg/notes"),
                  ("pkg/m", paxHeader [("path", "")] <> filled "pkg/m"),
                  ("pkg/m", paxHeader [("path", "pkg/m\0/")] <> filled "pkg/f"),
                  ("pkg/m", long "pkg/m\0/" <> filled "pkg/f"),
                  -- A header that a program may refuse.
                  ("pkg/m", withField 108 "zz" (filled "pkg/m")),
                  ("pkg/m", withField 136 (BS.cons 0x80 (BS.replicate 11 0x10)) (filled "pkg/m")),
                  ("pkg/m", withField 257 "us-ar\0\0\0" (filled "pkg/m")),
                  ("pkg/m", withField 500 "tar\0" (filled "pkg/m")),
                  ("pkg/m", let header = filled "pkg/m" in checksummed ("00" <> checksumDigits header) header),
                  ("pkg/m", let header = filled "pkg/m" in checksummed (BS.drop 1 (checksumDigits header) <> " 7 ") header),
                  -- A byte above 0x7F counts 256 less in a signed sum.
                  ("pkg/\xFFFD", let header = filled "pkg/\xFF" in checksummed (BS8.pack (showOct (octalValue (checksumDigits header) - 256) "\0")) header),
                  -- What a program gives another header than libarchive does.
                  ("pkg/m", paxHeader [("size", sizeOf)] <> member 'g' "pax_global_header" "" (Archive.paxBytes [("comment", "c")]) <> filled "pkg/m"),
                  ("pkg/m", long "pkg/m" <> label <> named MagicGnu '0' cut),
                  ("pkg/7", named MagicUstar '7' "pkg/7")
                ]
          facts <- traverse (\(_, hider) -> scanOf (plain [note] <> hider <> evil <> ending)) hiding
          pure (allFailures [assertEqual name (Trust.ContentFacts [] [disputed name]) scanned | ((name, _), scanned) <- zip hiding facts]),
        scansTo
          "headers that no member follows are reported"
          (plain [tool] <> member 'g' "pax_global_header" "" (Archive.paxBytes [(BS.replicate 600 0x6B, "v")]) <> ending)
          (Trust.ContentFacts found [disputed "pax_global_header"]),
        runTestM "a header before a member's own that a program may take for a directory is reported" $ do
          let comment = Archive.paxBytes [("comment", "c")]
          own <- scanOf (member 'x' "PaxHeaders/" "" comment <> plain [tool] <> ending)
          given <- scanOf (Archive.member MagicGnu 'L' "././@LongLink" "" "pkg/d/\0" <> member 'x' "PaxHeaders/d" "" comment <> plain [("pkg/d/", "")] <> ending)
          pure $
            assertEqual "its own name" (Trust.ContentFacts found [disputed "pkg/tool.exe"]) own
              `andThen` assertEqual "a name before it" (Trust.ContentFacts [] [disputed "pkg/d/"]) given,
        runTestM "headers as tar programs write them are not reported, a name cut off at a slash and a size in base 256 among them" $ do
          let cut = BS.replicate 99 0x6E <> "/"
              cutOff = cut <> "tool.exe"
              size = BS.length trustPe
              contents = BS.drop tarBlock (plain [tool])
              written =
                [ Archive.member MagicGnu 'V' "label" "" "" <> Archive.member MagicGnu 'L' "././@LongLink" "" (cutOff <> "\0") <> Archive.headerBlock MagicGnu '0' cut size "" <> contents,
                  Archive.longLink cutOff <> Archive.member MagicGnu 'L' "././@LongLink" "" (cutOff <> "2\0") <> Archive.headerBlock MagicGnu '2' cut 0 cut,
                  member 'g' "pax_global_header" "" (Archive.paxBytes [("comment", "c")]) <> member 'x' cut "" (Archive.paxBytes [("path", cutOff), ("size", BS8.pack (show size))]) <> Archive.headerBlock MagicUstar '0' cut size "" <> contents,
                  plain [("pkg/sub/", "")] <> withSizeField (BS.pack [0x80, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, fromIntegral size]) (Archive.headerBlock MagicGnu '0' "pkg/tool.exe" size "") <> contents
                ]
          facts <- traverse (scanOf . (<> ending)) written
          pure (assertEqual "facts" [codeOnly (tarCode [(name, trustPe) | name <- names]) | names <- [[cutOff], [], [cutOff], ["pkg/tool.exe"]]] facts),
        scansTo
          "the bytes a pax hard link carries are not read"
          (plain [note] <> paxHeader [("mtime", "1700000000.5")] <> member '1' "pkg/hard" "pkg/notes" trustPe <> plain [tool] <> ending)
          (Trust.ContentFacts found [disputed "pkg/hard"]),
        scansTo
          "the size a pax header gives is the member's, and is reported when the member's header gives another"
          (paxHeader [("size", BS8.pack (show (BS.length trustPe)))] <> Archive.headerBlock MagicUstar '0' "pkg/tool.exe" 0 "" <> BS.drop tarBlock (plain [tool]) <> ending)
          (Trust.ContentFacts found [disputed "pkg/tool.exe"]),
        scansTo
          "a size ends at the first digit that is not octal, and is reported"
          (plain [note] <> withSizeField "00000001900\0" (Archive.headerBlock MagicUstar '0' "pkg/byte" 0 "") <> BS.replicate tarBlock 0x20 <> plain [tool] <> ending)
          (Trust.ContentFacts found [disputed "pkg/byte"]),
        notWhole
          "a negative size stops the archive"
          (plain [tool] <> withSizeField (BS.replicate 12 0xFF) (Archive.headerBlock MagicGnu '0' "pkg/stray" 0 "") <> plain [stray] <> ending)
          found
          "tar archive stops reading at pkg/stray: Tar entry has negative file size",
        notWhole
          "a size that no archive holds stops it"
          (plain [tool] <> withSizeField (BS.pack [0x80, 0, 0, 0, 0x7F] <> BS.replicate 7 0xFF) (Archive.headerBlock MagicGnu '0' "pkg/stray" 0 "") <> plain [stray] <> ending)
          found
          "tar archive stops reading at pkg/stray: Tar entry size overflow",
        scansTo
          "a member of a type that is no link, directory or device is a file, and is reported, since other programs may have no body for it"
          (BS.concat [member flag ("pkg/" <> BS8.singleton flag) "" trustPe | flag <- "7INZ"] <> ending)
          (Trust.ContentFacts (tarCode [("pkg/" <> BS8.singleton flag, trustPe) | flag <- "7INZ"]) [disputed ("pkg/" <> T.singleton flag) | flag <- "7INZ"]),
        scansTo
          "the bytes of a member that is no file are reported"
          (Archive.member MagicGnu 'V' "label" "" trustPe <> plain [note] <> member 'A' "pkg/acl" "" trustPe <> plain [("pkg/more", "text\n")] <> Archive.member MagicGnu 'D' "pkg/dump/" "" trustPe <> Archive.member MagicGnu 'M' "pkg/rest" "" trustPe <> Archive.longLink "pkg/notes" <> Archive.member MagicGnu '0' "pkg/made-a-link" "" trustPe <> plain [tool] <> ending)
          (Trust.ContentFacts found (map disputed ["pkg/notes", "pkg/more", "pkg/dump/", "pkg/rest", "pkg/made-a-link"])),
        notWhole
          "a sparse file stops the archive, and what is before it is found"
          (plain [tool] <> Archive.member MagicGnu 'S' "pkg/disk.img" "" trustPe <> plain [stray] <> ending)
          found
          "tar archive stops reading at pkg/disk.img: sparse",
        notWhole
          "a member that a pax header says is sparse stops the archive, whatever its type"
          (plain [tool] <> paxHeader [("GNU.sparse.major", "1"), ("path", "pkg/disk.img")] <> member '5' "pkg/sub" "" "" <> plain [stray] <> ending)
          found
          "tar archive stops reading at pkg/disk.img: sparse",
        -- The end of an archive.
        scansTo "an archive with no end marker is read to its end" (plain [note, tool]) (codeOnly found),
        scansTo "an archive with half its end marker is read to its end" (plain [note, tool] <> BS.take tarBlock ending) (codeOnly found),
        scansTo "zeros after the end marker are passed over" (archive <> BS.replicate 9000 0) (codeOnly found),
        scansTo "an archive after an archive is not read" (archive <> plain [stray] <> ending) (Trust.ContentFacts found [afterEnd]),
        scansTo "an archive after half an end marker is not read" (plain [tool] <> BS.take tarBlock ending <> plain [stray] <> ending) (Trust.ContentFacts found [afterEnd]),
        scansTo "bytes far after the end marker are not read" (archive <> BS.replicate 200000 0 <> "more") (Trust.ContentFacts found [afterEnd]),
        notWhole "an archive that ends after a long name is not whole" (plain [tool] <> longName) found ("tar archive stops reading at " <> T.replicate 120 "n" <> ": Damaged tar archive (end-of-archive"),
        notWhole "an archive that ends after a pax header is not whole" (plain [tool] <> paxHeader [("path", "pkg/next")]) found "tar archive stops reading at pkg/next: Damaged tar archive (end-of-archive",
        notWhole "a damaged header stops the archive" (plain [tool] <> "X" <> BS.drop 1 (plain [stray]) <> ending) found (stops <> "Damaged tar archive (bad header checksum)"),
        scansTo
          "an archive whose first header is damaged is not read, by its magic"
          ("X" <> BS.drop 1 archive)
          (Trust.ContentFacts [] [Trust.UnreadFile Nothing (stops <> "its first header is damaged")]),
        scansTo
          "a v7 archive whose first header has a number that is not octal is not read, by its checksum"
          (withField 100 "0000799\0" (Archive.headerBlock MagicNone '0' "pkg/notes" 0 "") <> plain [tool] <> ending)
          (Trust.ContentFacts [] [Trust.UnreadFile Nothing (stops <> "its first header is damaged")]),
        runTestM "a v7 archive whose first header states its checksum in another way is not read, by its checksum" $ do
          let header = Archive.headerBlock MagicNone '0' "pkg/notes" 0 ""
              digits = checksumDigits header
              (high, low) = octalValue digits `divMod` 256
              spellings =
                [ BS.pack [0x80, 0, 0, 0, 0, 0, fromIntegral high, fromIntegral low],
                  digits <> "\0z",
                  digits <> " z",
                  "\n" <> BS.drop 1 digits <> " 7",
                  "\t" <> digits <> "\0",
                  "\n" <> digits <> "\0",
                  "0o" <> digits
                ]
          facts <- traverse (\field -> scanOf (BS.take 148 header <> field <> BS.drop 156 header <> plain [tool] <> ending)) spellings
          pure (assertEqual "facts" [Trust.ContentFacts [] [Trust.UnreadFile Nothing (stops <> "its first header is damaged")] | _ <- spellings] facts),
        -- What a file is taken for.
        runTestM "a file in each format the scan knows by its magic alone is not read" $ do
          let known = [("a xar archive", "xar!\0\x1C"), ("a cpio archive", "070701"), ("a cpio archive", "070702"), ("a cpio archive", "070707"), ("an lzop stream", BS.pack [0x89, 0x4C, 0x5A, 0x4F, 0x00, 0x0D, 0x0A, 0x1A, 0x0A])]
          facts <- traverse (scanOf . (<> trustPe) . snd) known
          pure (assertEqual "facts" [Trust.ContentFacts [] [Trust.UnreadFile Nothing (format <> ", which the scan does not open")] | (format, _) <- known] facts),
        scansTo "a file of a header's length with no checksum is no archive" (BS.replicate tarBlock 0x20) noCode,
        scansTo "a file shorter than a header is no archive, though its bytes sum to its checksum" (BS.take 300 (Archive.headerBlock MagicNone '0' "pkg/notes" 0 "")) noCode,
        scansTo "an executable that passes for a header is an executable" elfHeader (oneCodeOf Trust.ElfImage Trust.FetchedFile elfHeader),
        scansTo
          "an executable that is a tar archive too is both"
          peHeader
          (codeOnly [codeOf Trust.PeImage Trust.FetchedFile peHeader, codeOf Trust.ArArchive (Trust.ArchiveMember "MZ") trustAr]),
        scansTo
          "a member longer than what is read at once is read, and so is the one after it"
          (plain [("pkg/large", trustPe <> BS.replicate 200000 0x20), tool] <> ending)
          (codeOnly (tarCode [("pkg/large", trustPe <> BS.replicate 200000 0x20), tool])),
        -- Compressed files.
        scansTo
          "a file compressed more than once is decompressed as often"
          (zstdOf (gzipped (gzipped trustXzArchive)))
          (codeOnly found),
        scansTo "a file compressed 24 times over is read" (iterateTimes 24 gzipped archive) (codeOnly found),
        scansTo
          "a file compressed 25 times over is not"
          (iterateTimes 25 gzipped archive)
          (Trust.ContentFacts [] [Trust.UnreadFile Nothing "a file compressed more than 24 times over, which the scan does not open"]),
        scansTo
          "zeros after a gzip or a bzip2 stream are passed over"
          (gzipped (trustBzip2Archive <> BS.replicate 1000 0) <> BS.replicate 1000 0)
          (codeOnly found),
        scansTo "gzip streams one after another are one" (gzipped (BS.take 700 archive) <> gzipped (BS.drop 700 archive)) (codeOnly found),
        scansTo "bzip2 streams one after another are one, here an archive after an archive" (trustBzip2Archive <> trustBzip2Archive) (Trust.ContentFacts found [afterEnd]),
        notWhole "bytes after a gzip stream are not read, and what is in it is found" (gzipped archive <> archive) found "gzip stream error: other bytes",
        notWhole "bytes after a bzip2 stream are not read, and what is in it is found" (trustBzip2Archive <> archive) found "bzip2 stream error: other bytes",
        notWhole "a bzip2 stream that is cut short is not whole" (BS.dropEnd 1 trustBzip2Archive) found "bzip2 stream error: ",
        runTestM "a compressed file that is cut short, or that goes on after its xz or zstd stream, is not whole" $
          allNotWhole
            [ ("gzip stream error: ", BS.dropEnd 1 (gzipped trustPe)),
              ("zstd stream error: ", BS.dropEnd 1 (zstdOf trustPe)),
              ("zstd stream error: ", BS.dropEnd 1 (zstdOf archive)),
              ("zstd stream error: ", zstdOf archive <> archive),
              ("xz stream error: ", BS.dropEnd 1 trustXzArchive),
              ("xz stream error: ", trustXzArchive <> archive)
            ],
        runTestM "a stream that decompresses to its bound is whole, and one that decompresses to more is not" $ do
          let streams = [(Gzip, gzipped archive, archive), (Bzip2, trustBzip2Archive, plain [tool] <> ending), (Xz, trustXzArchive, plain [tool] <> ending), (Zstd, zstdOf archive, archive)]
              bounded less = traverse (\(compression, bytes, whole) -> decompressedWithin (fromIntegral (BS.length whole - less)) compression bytes) streams
          exact <- bounded 0
          over <- bounded 1
          pure $
            assertEqual "exact" (Right () <$ streams) exact
              `andThen` assertEqual "over" [Left ("compressed stream decompresses to more than " <> T.pack (show (BS.length whole - 1)) <> " bytes") | (_, _, whole) <- streams] over,
        -- Any archive.
        runTestM "an archive has the same findings with each magic and with none" $
          Archive.property $
            QC.forAll genTarFiles $ \files -> QC.ioProperty $ do
              facts <- traverse (\magic -> scanOf (tarOf magic files <> ending)) [MagicNone, MagicUstar, MagicGnu]
              pure (facts QC.=== replicate 3 (codeOnly (tarCode files))),
        runTestM "an archive cut anywhere is read to its end only where no member lacks a byte" $
          Archive.property $
            QC.forAll genTarFiles $ \files ->
              let whole = plain files <> ending
                  ends = tarEnds files
                  isWhole cut = cut `elem` ends || cut >= BS.length whole - tarBlock
               in QC.forAll (QC.oneof [QC.elements ends, QC.chooseInt (tarBlock, BS.length whole)]) $ \cut ->
                    QC.ioProperty $ do
                      facts <- scanOf (BS.take cut whole)
                      let complete = tarCode (take (length (takeWhile (<= cut) ends)) files)
                      pure $
                        if isWhole cut
                          then facts QC.=== codeOnly complete
                          else QC.counterexample (show facts) (length (Trust.cfUnread facts) == 1 && complete `isPrefixOf` Trust.cfCode facts)
      ]
  where
    -- A stream decompressed to its end, or why it is not, given the most
    -- bytes it may give.
    decompressedWithin most compression bytes = do
      source <- chunksOnce bytes
      decodingFailure (withWholeDecompressed most compression source drained)
    drained source = source >>= \chunk -> unless (BS.null chunk) (drained source)
    iterateTimes :: Int -> (a -> a) -> a -> a
    iterateTimes count step start = foldl' (\value _ -> step value) start [1 .. count]
