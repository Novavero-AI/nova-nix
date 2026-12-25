{-# LANGUAGE LambdaCase #-}

-- | Tests of substitution from binary caches.
module Test.Substituter
  ( testSubstituter,
    testSubstituterRetry,
    testStatedContentAddress,
    testVerifySigs,
    testNarInfoValidation,
  )
where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (ErrorCall (..), SomeAsyncException (..), SomeException, asyncExceptionToException, bracket, bracket_, fromException, throwIO, toException, try)
import Control.Monad (void, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.Functor ((<&>))
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import GHC.IO.Encoding (getFileSystemEncoding, mkTextEncoding, setFileSystemEncoding)
import GHC.IO.Exception (IOErrorType (InvalidArgument), IOException (IOError))
import HttpFixture (Reply (..), cacheInfoRequest, cacheInfoStating, httpResponse, httpResponseWith, withBinaryCache, withHttpServer, withRefusingPort)
import qualified Network.HTTP.Client as HTTP
import Nix.Builder (BuildConfig (..), BuildResult (..), buildWithDeps, defaultBuildConfig, substituteOffered)
import Nix.CacheDirectory (CacheInfo (..), CacheOpenFailure (..), MassQuery (..))
import Nix.Config (NixConfig (..), defaultNixConfigFor)
import Nix.Daemon.Protocol (ContentAddress, ContentAddressMethod (..), contentAddressFromParts, parseContentAddress, parseSignature, renderContentAddress)
import Nix.Derivation (Derivation (..), DerivationOutput (..), currentPlatform)
import Nix.Environment (argumentBytes)
import Nix.Hash (FileIngestionMethod (..), makeSourcePath, moduloHashFinalize, moduloHashInit, moduloHashUpdate, rawHashWithAlgo)
import Nix.Host (Host (..))
import Nix.Http (AttemptFailure (..), RetryEffects (..), TransferPolicy (..), defaultTransferPolicy, exceptionMessage, ioRetryEffects, maxErrorBody, noRetryHint)
import Nix.Http.Manager (connectionsPerHost)
import Nix.Logger (Level (..))
import qualified Nix.Realise as Realise
import Nix.Store (ArchiveEnd (..), SignatureRequirement (..), Store (..), caseHackDiskNames, closeStore, isValid, narParseRefusal, newNarUnpackSink, onDiskNameKey, openStore, releasePathLock, sinkNarStream, tryAcquirePathLock, unpackNarEntry, writeDrv)
import Nix.Store.CaseSensitive (CaseSensitivity (..), probeCaseSensitivity, trySetCaseSensitiveDir, volumeCaseHack)
import Nix.Store.DB (PathInfo (..), PathRegistration (..), Ultimate (..), queryPathInfo)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Metadata (executablePermissions, readOnlyPermissions)
import Nix.Store.Path (StoreDir (..), defaultStoreDir, storePathToFilePath, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import qualified Nix.Substituter as Subst
import qualified NovaCache.Base32 as Nix32
import qualified NovaCache.Base64 as B64
import qualified NovaCache.Hash as CHash
import qualified NovaCache.NAR as NAR
import qualified NovaCache.NarInfo as NarInfo
import qualified NovaCache.Signing as Signing
import qualified NovaCache.Zstd as CZstd
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getPermissions, getTemporaryDirectory, removeDirectoryRecursive)
import qualified System.Directory as Dir
import System.FilePath ((</>))
import qualified System.Info as SI
import System.Timeout (timeout)
import Test.Harness (TestResult (..), andThen, assertEqual, assertLeft, canonicalAs, chunkReader, failedText, forceRemoveIfExists, narInfoRequest, offeredSubstitute, offeredThenFetched, posixOnlyEntries, quotedAsCxx, runTest, runTestM, sigTestKeyText, sigTestSecretKeyFile, sigTestWrongKeyText, signedTestNarInfo, testLogger, textLogger, walkWatchdogMicros)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Tests: Substituter (Phase 3, Batch 6)
-- ---------------------------------------------------------------------------

-- | Drain a chunk source to its byte count - the shape of a streaming
-- consumer, for tests that only care whether the pipeline fails.
drainChunkSource :: IO BS.ByteString -> IO (Either Subst.AttemptFailure Int)
drainChunkSource pull = go 0
  where
    go n = do
      chunk <- pull
      if BS.null chunk
        then pure (Right n)
        else let total = n + BS.length chunk in total `seq` go total

-- | The error GHC's open raised on Windows for a file Defender had
-- blocked, as nova-cache's walk carries it.
invalidArgument :: IOException
invalidArgument = IOError Nothing InvalidArgument "openBinaryFile" "Invalid argument" Nothing Nothing

testSubstituter :: IO [Bool]
testSubstituter = do
  putStrLn "substituter"
  -- Every tree this group materializes under the temp directory keys
  -- sibling names the way a store on that volume would.
  tmpSensitivity <- tempCaseSensitivity
  sequence
    [ -- What a substitution's catch-all reports of a walk failure, as
      -- when antivirus blocks a file nova-nix just unpacked: the file,
      -- the access and the cause, not nova-cache's record.
      runTest "a walk failure caught during substitution reads as its message" $
        assertEqual
          "message"
          "C:\\nix\\store\\x-applets\\bin\\bzcat.exe: reading file: invalid argument (Invalid argument)"
          (exceptionMessage (toException (NAR.NarWalkError NAR.WalkReadFile "C:\\nix\\store\\x-applets\\bin\\bzcat.exe" invalidArgument))),
      -- A refusal raised in its own words, as the store's database raises
      -- one for a row that does not read back.
      runTest "a user error caught by a catch-all reads as its message alone" $
        assertEqual "message" "signature is corrupt" (exceptionMessage (toException (userError "signature is corrupt"))),
      -- readBodyCapped: the client-side body cap (mirror of the server's
      -- readBodyLimited).  A body reader is just IO ByteString yielding
      -- chunks then empty.
      runTestM "readBodyCapped concatenates under the cap" $ do
        reader <- chunkReader ["abc", "def", "g"]
        body <- Subst.readBodyCapped 10 reader
        pure (assertEqual "under cap" (Just "abcdefg") body),
      runTestM "readBodyCapped allows exactly the cap" $ do
        reader <- chunkReader ["abcde", "fghij"]
        body <- Subst.readBodyCapped 10 reader
        pure (assertEqual "at cap" (Just "abcdefghij") body),
      runTestM "readBodyCapped aborts past the cap" $ do
        reader <- chunkReader ["abcdef", "ghijkl"]
        body <- Subst.readBodyCapped 10 reader
        pure (assertEqual "over cap" Nothing body),
      -- decompressorFor decides support from the narinfo's declared
      -- values alone, so unsupported compression rejects before any
      -- NAR download; xz resolves a bounded decompressor.
      runTest "decompressorFor xz resolves" $
        case Subst.decompressorFor 1024 "xz" of
          Right _ -> Pass
          Left err -> Fail ("xz rejected: " <> err),
      runTestM "decompressorFor none is identity" $
        case Subst.decompressorFor 5 "none" of
          Right decompress -> assertEqual "identity" (Right "bytes") <$> decompress "bytes"
          Left err -> pure (Fail ("expected none to be supported, got: " <> err)),
      -- verifyNarSize: the declared NarSize is a claim that flows into
      -- the store DB, so it must equal the downloaded byte count.
      runTest "verifyNarSize accepts matching size" $
        assertEqual
          "narsize-match"
          (Right ())
          (Subst.verifyNarSize ((sampleNarInfo sampleNarHash) {NarInfo.niNarSize = toInteger (BS.length sampleNarBytes)}) sampleNarBytes),
      runTest "verifyNarSize rejects mismatched size" $
        case Subst.verifyNarSize ((sampleNarInfo sampleNarHash) {NarInfo.niNarSize = toInteger (BS.length sampleNarBytes) + 1}) sampleNarBytes of
          Left err | "size mismatch" `T.isInfixOf` err -> Pass
          other -> Fail ("expected size mismatch, got: " <> T.pack (show other)),
      -- decompressNar: "none" passes through
      runTestM "decompressNar none" $
        let input = "fake nar data"
         in assertEqual "decompress-none" (Right input) <$> Subst.decompressNar (toInteger (BS.length input)) "none" input,
      -- decompressNar: an empty Compression field means bzip2 upstream
      -- (the field's historical default), never identity, so the empty
      -- spelling must decode a real bzip2 body exactly as the named
      -- one does.
      runTestM "decompressNar empty means bzip2" $
        case B64.decode bzip2FixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            out <- Subst.decompressNar xzFixtureSize "" compressed
            pure $ case out of
              Right decoded -> assertEqual "empty-is-bzip2" xzFixturePayload decoded
              Left err -> Fail ("empty Compression failed to decode as bzip2: " <> err),
      -- decompressNar: bzip2 decodes under the same declared-NarSize
      -- bound as the other codecs; the fixture comes from the bzip2
      -- CLI, so the decoder is checked against the format's own
      -- reference encoder rather than its own library.
      runTestM "decompressNar bzip2 bounded roundtrip" $
        case B64.decode bzip2FixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            out <- Subst.decompressNar xzFixtureSize "bzip2" compressed
            pure $ case out of
              Right decoded -> assertEqual "bzip2-roundtrip" xzFixturePayload decoded
              Left err -> Fail ("bzip2 roundtrip failed: " <> err),
      runTestM "decompressNar bzip2 over-bound rejects" $
        case B64.decode bzip2FixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            out <- Subst.decompressNar (xzFixtureSize - 1) "bzip2" compressed
            pure $ case out of
              Left err | "NarSize" `T.isInfixOf` err -> Pass
              other -> Fail ("expected over-bound rejection, got: " <> T.pack (show other)),
      -- decompressNar: xz decodes under the declared-NarSize bound
      -- (the fixture is a real 112-byte xz stream of 1792 payload
      -- bytes, embedded base64 to keep the source ASCII).
      runTestM "decompressNar xz bounded roundtrip" $
        case B64.decode xzFixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            out <- Subst.decompressNar xzFixtureSize "xz" compressed
            pure $ case out of
              Right decoded -> assertEqual "xz-roundtrip" xzFixturePayload decoded
              Left err -> Fail ("xz roundtrip failed: " <> err),
      -- The output bound is exact: one byte under the real size must
      -- refuse, naming the declared NarSize.
      runTestM "decompressNar xz over-bound rejects" $
        case B64.decode xzFixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            out <- Subst.decompressNar (xzFixtureSize - 1) "xz" compressed
            pure $ case out of
              Left err | "NarSize" `T.isInfixOf` err -> Pass
              other -> Fail ("expected over-bound rejection, got: " <> T.pack (show other)),
      -- decompressNar: bytes that are not an xz stream are an error,
      -- never silently passed through
      runTestM "decompressNar xz garbage rejects" $ do
        out <- Subst.decompressNar 64 "xz" "not an xz stream"
        pure $ case out of
          Left _ -> Pass
          Right _ -> Fail "garbage decoded as xz",
      -- decompressNar: zstd decodes under the same declared-NarSize
      -- bound; the fixture compresses with the sublibrary's own
      -- encoder, the same pairing the push path ships.
      runTestM "decompressNar zstd bounded roundtrip" $ do
        out <- Subst.decompressNar xzFixtureSize "zstd" zstdFixtureCompressed
        pure $ case out of
          Right decoded -> assertEqual "zstd-roundtrip" xzFixturePayload decoded
          Left err -> Fail ("zstd roundtrip failed: " <> err),
      runTestM "decompressNar zstd over-bound rejects" $ do
        out <- Subst.decompressNar (xzFixtureSize - 1) "zstd" zstdFixtureCompressed
        pure $ case out of
          Left err | "NarSize" `T.isInfixOf` err -> Pass
          other -> Fail ("expected over-bound rejection, got: " <> T.pack (show other)),
      -- decompressNar: unknown compression
      runTestM "decompressNar unknown" $ do
        out <- Subst.decompressNar 4 "brotli" "data"
        pure $ case out of
          Left _ -> Pass
          Right _ -> Fail "expected error for unknown",
      -- parseReferences: narinfo references are wire-format basenames
      runTest "parseReferences basenames" $
        let refs = ["aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-hello", "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-dep-2.0"]
            expected =
              [ StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "hello",
                StorePath "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" "dep-2.0"
              ]
         in assertEqual "parse-refs" (Right expected) (Subst.parseReferences refs),
      -- parseReferences: a malformed token is a loud error, never dropped
      runTest "parseReferences malformed rejected" $
        assertEqual "rejected" (Left "'not-a-store-path' is too short to be a valid store path basename") (Subst.parseReferences ["not-a-store-path"]),
      -- parseDeriver: basename becomes the DB's full path text
      runTest "parseDeriver basename" $
        let sp = StorePath "cccccccccccccccccccccccccccccccc" "hello.drv"
            expected = Just (T.pack (storePathToFilePath defaultStoreDir sp))
         in assertEqual "parse-deriver" (Right expected) (Subst.parseDeriver defaultStoreDir (Just "cccccccccccccccccccccccccccccccc-hello.drv")),
      -- parseDeriver: upstream's unknown-deriver sentinel means no deriver
      runTest "parseDeriver unknown sentinel" $
        assertEqual "parse-deriver-unknown" (Right Nothing) (Subst.parseDeriver defaultStoreDir (Just "unknown-deriver")),
      -- parseDeriver: absent stays absent, malformed is an error
      runTest "parseDeriver absent and malformed" $
        assertEqual
          "absent, malformed"
          (Right Nothing, Left "'bogus' is too short to be a valid store path basename")
          (Subst.parseDeriver defaultStoreDir Nothing, Subst.parseDeriver defaultStoreDir (Just "bogus")),
      -- Recorded production narinfos from cache.nixos.org (paths this
      -- codebase did not produce): the parse -> validate -> signature
      -- pipeline against real cache data, the production ed25519
      -- signature verified offline with the shipped public key.
      runTest "recorded cache.nixos.org narinfo verifies end to end" $
        case NarInfo.parseNarInfo recordedHelloNarInfo of
          Left err -> Fail ("parse failed: " <> T.pack err)
          Right ni ->
            case Subst.validateNarInfoFields "x.narinfo" ni >> signedUnder defaultCacheKeys ni of
              Left err -> Fail ("validate/verify failed: " <> err)
              Right () -> assertEqual "compression" "xz" (NarInfo.niCompression ni),
      -- References of a path built by Hydra, including the self
      -- reference, and its Deriver - both produced by upstream Nix.
      runTest "recorded narinfo references and deriver parse" $
        case NarInfo.parseNarInfo recordedHelloNarInfo of
          Left err -> Fail ("parse failed: " <> T.pack err)
          Right ni ->
            case (Subst.parseReferences (NarInfo.niReferences ni), Subst.parseDeriver defaultStoreDir (NarInfo.niDeriver ni)) of
              (Right refs, Right (Just _)) ->
                assertEqual
                  "reference hashes"
                  ["dska0s3gxxd8azbsn85pwm6xcqhivldw", "jppkr0h8aap5z7m4xy4vg5yrwlly9h2v"]
                  (map spHash refs)
              other -> Fail ("references/deriver did not parse: " <> T.pack (show other)),
      -- The empty References line ("References: " with a trailing
      -- space) production caches emit for leaf paths.
      runTest "recorded no-reference narinfo verifies" $
        case NarInfo.parseNarInfo recordedHelloDocNarInfo of
          Left err -> Fail ("parse failed: " <> T.pack err)
          Right ni ->
            case Subst.validateNarInfoFields "x.narinfo" ni >> signedUnder defaultCacheKeys ni >> Subst.parseReferences (NarInfo.niReferences ni) of
              Right [] -> Pass
              other -> Fail ("expected verified empty references, got: " <> T.pack (show other)),
      -- The fingerprint covers NarSize: altering the signed claim must
      -- break the production signature.
      runTest "tampered recorded narinfo fails signature" $
        case NarInfo.parseNarInfo recordedHelloNarInfo of
          Left err -> Fail ("parse failed: " <> T.pack err)
          Right ni ->
            case signedUnder defaultCacheKeys (ni {NarInfo.niNarSize = NarInfo.niNarSize ni + 1}) of
              Left _ -> Pass
              Right () -> Fail "signature verified over an altered NarSize",
      -- Streaming pipeline: the chunk-fed download materializes,
      -- hashes, and verifies without ever holding the NAR.  The tree
      -- carries the interesting shapes: nesting, an executable, a
      -- symlink, and a sibling pair colliding on folding filesystems -
      -- the digest equality proves the materialized tree re-serialises
      -- to its NAR on every platform strategy.
      -- Every length word, tag, and padding run must survive splitting
      -- across Await boundaries, so the whole materialization runs at
      -- several chunk sizes including single-byte feeds.
      runTestM "streaming unpack materializes and verifies across chunk sizes" $ do
        tmpBase <- getTemporaryDirectory
        let tmpDir = tmpBase </> "nova-nix-test-stream-unpack"
            chunkSizes = [1, 7, 8, 11] :: [Int]
            runAt n = do
              let dest = tmpDir </> ("out-" <> show n)
              source <- chunkReader (streamChunks n streamTestNar)
              result <- Subst.consumeNarStream tmpSensitivity dest (streamTestNarInfo streamTestNar) streamTestDigest source
              onDisk <- ExecBit.serialiseFromPath (volumeCaseHack tmpSensitivity) dest
              pure $ case result of
                Left err ->
                  Just ("chunk size " <> T.pack (show n) <> ": " <> Subst.attemptFailureMessage err)
                Right narByteCount
                  | narByteCount == BS.length streamTestNar
                      && CHash.hashBytes (NAR.serialise onDisk) == streamTestDigest ->
                      Nothing
                  | otherwise ->
                      Just ("chunk size " <> T.pack (show n) <> ": streamed tree diverges from its NAR")
        forceRemoveIfExists tmpDir
        createDirectoryIfMissing True tmpDir
        outcomes <- mapM runAt chunkSizes
        forceRemoveIfExists tmpDir
        pure $ case catMaybes outcomes of
          [] -> Pass
          (msg : _) -> Fail msg,
      -- A truncated stream is a loud parse failure, never a short
      -- tree - and it retries: truncation and a torn transfer
      -- parse-fail the same way.
      runTestM "streaming unpack refuses a truncated stream as transient" $ do
        tmpBase <- getTemporaryDirectory
        let tmpDir = tmpBase </> "nova-nix-test-stream-trunc"
        forceRemoveIfExists tmpDir
        createDirectoryIfMissing True tmpDir
        source <- chunkReader (streamChunks 7 (BS.take (BS.length streamTestNar - 10) streamTestNar))
        result <- Subst.consumeNarStream tmpSensitivity (tmpDir </> "out") (streamTestNarInfo streamTestNar) streamTestDigest source
        forceRemoveIfExists tmpDir
        pure $ case result of
          Left (Subst.TransientFailure _ _) -> Pass
          Left (Subst.FatalFailure err) -> Fail ("truncation classified fatal: " <> err)
          Right _ -> Fail "truncated NAR stream was accepted",
      -- A digest mismatch reports before the tree is trusted, and it
      -- is fatal: the size matched, so the transfer completed.
      runTestM "streaming unpack refuses a digest mismatch as fatal" $ do
        tmpBase <- getTemporaryDirectory
        let tmpDir = tmpBase </> "nova-nix-test-stream-digest"
        forceRemoveIfExists tmpDir
        createDirectoryIfMissing True tmpDir
        source <- chunkReader (streamChunks 7 streamTestNar)
        result <- Subst.consumeNarStream tmpSensitivity (tmpDir </> "out") (streamTestNarInfo streamTestNar) (CHash.hashBytes "not the nar") source
        forceRemoveIfExists tmpDir
        pure $ case result of
          Left (Subst.FatalFailure err) | "hash mismatch" `T.isInfixOf` err -> Pass
          Left other -> Fail ("expected fatal hash mismatch, got: " <> Subst.attemptFailureMessage other)
          Right _ -> Fail "digest mismatch was accepted",
      -- The parser refuses what upstream's refuses past the grammar, so a
      -- cache's archive holding a name, a target or a nesting past the
      -- format's limits does not unpack, digest and size notwithstanding.
      -- The attempt fails with the parser's words, and for a target that
      -- is empty or holds NUL with upstream's, as a failure no retry can
      -- change, since the archive is the same however it arrives.
      runTestM "streaming unpack refuses an archive past upstream's NAR limits" $ do
        tmpBase <- getTemporaryDirectory
        let tmpDir = tmpBase </> "nova-nix-test-stream-limits"
            file = NAR.NarRegular False "x"
            nested depth = foldr (\_ inner -> NAR.NarDirectory [("d", inner)]) file [1 .. depth :: Int]
            parseFailed = TransientFailure noRetryHint . ("NAR stream parse failed: " <>)
            invalidTarget = FatalFailure "bad archive: NAR contains invalid symlink target"
            refused (entry, refusal) = do
              forceRemoveIfExists tmpDir
              createDirectoryIfMissing True tmpDir
              let nar = NAR.serialise entry
              source <- chunkReader (streamChunks 7 nar)
              result <- Subst.consumeNarStream tmpSensitivity (tmpDir </> "out") (streamTestNarInfo nar) (CHash.hashBytes nar) source
              pure $ case result of
                Left failure -> assertEqual "refusal" refusal failure
                Right _ -> Fail ("an archive past the limits was accepted: " <> Subst.attemptFailureMessage refusal)
        results <-
          traverse
            refused
            [ (NAR.NarDirectory [(BS.replicate 256 0x61, file)], parseFailed "entry name: declared length 256 exceeds the 255-byte limit"),
              (NAR.NarSymlink (BS.replicate 4096 0x61), parseFailed "symlink target: declared length 4096 exceeds the 4095-byte limit"),
              (NAR.NarSymlink "", invalidTarget),
              (NAR.NarSymlink "a\NULb", invalidTarget),
              (nested 64, parseFailed "NAR directory nesting exceeds the maximum depth of 64: \"d\"")
            ]
        forceRemoveIfExists tmpDir
        pure (foldr andThen Pass results),
      -- Streamed to its root node's close, the archive's digest and size
      -- are of the archive alone, whatever follows it and wherever the
      -- chunks fall, since the input after that close is left unread.
      runTestM "a NAR streamed to its root's close is hashed and counted alone, whatever follows it" $ do
        tmpBase <- getTemporaryDirectory
        let tmpDir = tmpBase </> "nova-nix-test-stream-root-close"
            expected = Right (CHash.hashBytes streamTestNar, BS.length streamTestNar)
            genTrailing = BS.pack <$> QC.listOf QC.arbitrary
            streamedWith (trailing, chunkLen) = QC.ioProperty $ do
              forceRemoveIfExists tmpDir
              createDirectoryIfMissing True tmpDir
              sink <- newNarUnpackSink tmpSensitivity (tmpDir </> "out")
              source <- chunkReader (streamChunks chunkLen (streamTestNar <> trailing))
              streamed <- sinkNarStream AtRootClose sink source
              pure (streamed QC.=== expected)
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll ((,) <$> genTrailing <*> QC.choose (1, BS.length streamTestNar)) streamedWith
        forceRemoveIfExists tmpDir
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      -- Upstream's import of a substituted NAR stops reading at the root
      -- node's close and holds NarHash and NarSize to the bytes read to
      -- there, so a cache's NAR followed by bytes the archive does not
      -- hold substitutes as the archive alone.
      runTestM "a cache's NAR followed by extra bytes substitutes as the archive, under its NarHash and NarSize" $ do
        tmpBase <- getTemporaryDirectory
        let sp = StorePath (T.replicate 32 "g") "trailing"
            contents = "the archive\n"
            nar = NAR.serialise (NAR.NarRegular False contents)
            root = tmpBase </> "nova-nix-test-subst-trailing"
        case signedTestNarInfo sp [] "nar/trailing.nar" nar of
          Left err -> pure (Fail (T.pack err))
          Right (publicKey, narInfo) -> do
            let served = Map.fromList [(narInfoRequest sp, TE.encodeUtf8 narInfo), ("/nar/trailing.nar", nar <> "bytes after the archive")]
                route target _ = Send (maybe (httpResponse "404 Not Found" "") (httpResponse "200 OK") (Map.lookup target served))
            withBinaryCache route $ \base _ ->
              bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
                bracket (openStore testLogger (StoreDir root)) closeStore $ \store -> do
                  result <- offeredThenFetched defaultTransferPolicy (ioRetryEffects testLogger) store [Subst.CacheConfig base [publicKey] [] Subst.RequireSigs] sp
                  case result of
                    Subst.SubstArrived reg -> do
                      onDisk <- BS.readFile (storePathToFilePath (stDir store) sp)
                      pure
                        ( assertEqual
                            "NarHash, NarSize and the file"
                            (CHash.formatNixHash (CHash.hashBytes nar), BS.length nar, contents)
                            (prNarHash reg, prNarSize reg, onDisk)
                        )
                    other -> pure (Fail ("expected the archive substituted, got: " <> T.pack (show other))),
      -- Upstream holds an imported NAR's hash before its size and words
      -- each refusal as a mismatch importing the path, the hash in SRI
      -- form, and the streamed and the whole pipelines hold it the same.
      runTestM "a NAR's hash and then its size are held to its narinfo in upstream's words, by both pipelines" $ do
        tmpBase <- getTemporaryDirectory
        let tmpDir = tmpBase </> "nova-nix-test-stream-claim-words"
            honest = streamTestNarInfo streamTestNar
            path = NarInfo.niStorePath honest
            sri bytes = "sha256-" <> B64.encode (case CHash.hashBytes bytes of CHash.NixHash raw -> raw)
            lyingHash info = info {NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes "not the nar")}
            lyingSize info = info {NarInfo.niNarSize = NarInfo.niNarSize info + 1}
            hashRefusal = "hash mismatch importing path '" <> path <> "';\n  specified: " <> sri "not the nar" <> "\n  got:       " <> sri streamTestNar
            sizeRefusal =
              "size mismatch importing path '"
                <> path
                <> "';\n  specified: "
                <> T.pack (show (BS.length streamTestNar + 1))
                <> "\n  got:       "
                <> T.pack (show (BS.length streamTestNar))
            heldBoth (label, info, declared, refusal) = do
              forceRemoveIfExists tmpDir
              createDirectoryIfMissing True tmpDir
              source <- chunkReader (streamChunks 7 streamTestNar)
              streamed <- Subst.consumeNarStream tmpSensitivity (tmpDir </> "out") info declared source
              pure
                ( assertEqual (label <> ", streamed") (Left refusal) (either (Left . Subst.attemptFailureMessage) Right streamed)
                    `andThen` assertEqual (label <> ", whole") (Left refusal) (void (Subst.verifyNar info streamTestNar))
                )
        results <-
          traverse
            heldBoth
            [ ("a wrong hash", lyingHash honest, CHash.hashBytes "not the nar", hashRefusal),
              ("a wrong size", lyingSize honest, streamTestDigest, sizeRefusal),
              ("both wrong, the hash first", lyingHash (lyingSize honest), CHash.hashBytes "not the nar", hashRefusal)
            ]
        forceRemoveIfExists tmpDir
        pure (foldr andThen Pass results),
      -- A narinfo lying about NarSize in either direction is refused
      -- at NarDone - the grammar completed, so the mismatch is the
      -- narinfo misdeclaring, and fatal.
      runTestM "streaming unpack refuses an overdeclared NarSize" $ do
        tmpBase <- getTemporaryDirectory
        let tmpDir = tmpBase </> "nova-nix-test-stream-oversize"
            lying = (streamTestNarInfo streamTestNar) {NarInfo.niNarSize = toInteger (BS.length streamTestNar) + 1}
        forceRemoveIfExists tmpDir
        createDirectoryIfMissing True tmpDir
        source <- chunkReader (streamChunks 7 streamTestNar)
        result <- Subst.consumeNarStream tmpSensitivity (tmpDir </> "out") lying streamTestDigest source
        forceRemoveIfExists tmpDir
        pure $ case result of
          Left (Subst.FatalFailure err) | "size mismatch" `T.isInfixOf` err -> Pass
          Left other -> Fail ("expected fatal size mismatch, got: " <> Subst.attemptFailureMessage other)
          Right _ -> Fail "overdeclared NarSize was accepted",
      runTestM "streaming unpack refuses an underdeclared NarSize" $ do
        tmpBase <- getTemporaryDirectory
        let tmpDir = tmpBase </> "nova-nix-test-stream-undersize"
            lying = (streamTestNarInfo streamTestNar) {NarInfo.niNarSize = toInteger (BS.length streamTestNar) - 1}
        forceRemoveIfExists tmpDir
        createDirectoryIfMissing True tmpDir
        source <- chunkReader (streamChunks 7 streamTestNar)
        result <- Subst.consumeNarStream tmpSensitivity (tmpDir </> "out") lying streamTestDigest source
        forceRemoveIfExists tmpDir
        pure $ case result of
          Left (Subst.FatalFailure err) | "size mismatch" `T.isInfixOf` err -> Pass
          Left other -> Fail ("expected fatal size mismatch, got: " <> Subst.attemptFailureMessage other)
          Right _ -> Fail "underdeclared NarSize was accepted",
      -- cappedBodySource: the streaming mirror of readBodyCapped -
      -- a body past the key-trusted declared size aborts mid-stream.
      runTestM "cappedBodySource aborts past the cap" $ do
        reader <- chunkReader ["abcdef", "ghijkl"]
        source <- Subst.cappedBodySource 10 reader
        firstChunk <- source
        overCap <- try source :: IO (Either SomeException BS.ByteString)
        pure $ case (firstChunk, overCap) of
          ("abcdef", Left _) -> Pass
          other -> Fail ("expected abort past the cap, got: " <> T.pack (show other)),
      -- withDecompressedSource: xz chunks decompress under the
      -- declared bound; the support decision mirrors decompressorFor.
      runTestM "withDecompressedSource xz chunked roundtrip" $
        case B64.decode xzFixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            source <- chunkReader (streamChunks 7 compressed)
            result <- Subst.withDecompressedSource xzFixtureSize "xz" source $ \pull ->
              let go acc = do
                    chunk <- pull
                    if BS.null chunk
                      then pure (Right (BS.concat (reverse acc)))
                      else go (chunk : acc)
               in go []
            pure $ case result of
              Right out | out == xzFixturePayload -> Pass
              other -> Fail ("xz source roundtrip diverged: " <> T.pack (show (fmap BS.length other))),
      runTestM "withDecompressedSource zstd chunked roundtrip" $ do
        source <- chunkReader (streamChunks 7 zstdFixtureCompressed)
        result <- Subst.withDecompressedSource xzFixtureSize "zstd" source $ \pull ->
          let go acc = do
                chunk <- pull
                if BS.null chunk
                  then pure (Right (BS.concat (reverse acc)))
                  else go (chunk : acc)
           in go []
        pure $ case result of
          Right out | out == xzFixturePayload -> Pass
          other -> Fail ("zstd source roundtrip diverged: " <> T.pack (show (fmap BS.length other))),
      runTestM "withDecompressedSource xz single-byte chunks" $
        case B64.decode xzFixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            source <- chunkReader (streamChunks 1 compressed)
            result <- Subst.withDecompressedSource xzFixtureSize "xz" source $ \pull ->
              let go acc = do
                    chunk <- pull
                    if BS.null chunk
                      then pure (Right (BS.concat (reverse acc)))
                      else go (chunk : acc)
               in go []
            pure $ case result of
              Right out | out == xzFixturePayload -> Pass
              other -> Fail ("xz 1-byte roundtrip diverged: " <> T.pack (show (fmap BS.length other))),
      -- The LIVE pipeline's defenses, not the strict oracle's: hostile
      -- compressed input through withDecompressedSource must land in
      -- the Left channel with the right retry class, never escape as
      -- an exception.
      runTestM "withDecompressedSource xz over-bound is fatal" $
        case B64.decode xzFixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            source <- chunkReader (streamChunks 7 compressed)
            result <- Subst.withDecompressedSource (xzFixtureSize - 1) "xz" source drainChunkSource
            pure $ case result of
              Left (Subst.FatalFailure err) | "NarSize" `T.isInfixOf` err -> Pass
              other -> Fail ("expected fatal over-bound, got: " <> T.pack (show (void other))),
      runTestM "withDecompressedSource xz garbage is transient" $ do
        source <- chunkReader ["not an xz stream"]
        result <- Subst.withDecompressedSource 64 "xz" source drainChunkSource
        pure $ case result of
          Left (Subst.TransientFailure _ _) -> Pass
          other -> Fail ("expected transient stream error, got: " <> T.pack (show (void other))),
      runTestM "withDecompressedSource xz truncated is transient" $
        case B64.decode xzFixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            source <- chunkReader (streamChunks 7 (BS.take 40 compressed))
            result <- Subst.withDecompressedSource xzFixtureSize "xz" source drainChunkSource
            pure $ case result of
              Left (Subst.TransientFailure _ _) -> Pass
              other -> Fail ("expected transient truncation, got: " <> T.pack (show (void other))),
      -- The failure contract of the post-download pipeline: every
      -- failing materialization removes the tree it wrote, and a
      -- clean one registers the verified metadata.
      runTestM "materialize registers a verified tree" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-materialize-ok"
        forceRemoveIfExists tmpStore
        createDirectoryIfMissing True tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let sp = StorePath sampleHash "stream"
            destPath = storePathToFilePath (StoreDir tmpStore) sp
        source <- chunkReader (streamChunks 7 streamTestNar)
        result <- Subst.materializeNarFromSource store sp (streamTestNarInfo streamTestNar) streamTestDigest [] Nothing Set.empty source
        survived <- doesDirectoryExist destPath
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          Left err -> Fail ("materialize failed: " <> Subst.attemptFailureMessage err)
          Right reg
            | not survived -> Fail "verified tree missing after materialize"
            | prNarSize reg /= BS.length streamTestNar -> Fail "registration NarSize diverges"
            | prNarHash reg /= CHash.formatNixHash streamTestDigest -> Fail "registration NarHash diverges"
            | otherwise -> Pass,
      -- A substituted path keeps the signatures its narinfo carries and
      -- the content address its tree was held to, as upstream registers
      -- the path info it copies; a Sig line that does not parse is left
      -- out.
      runTestM "materialize registers the signatures read from the narinfo and the content address it checked" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-materialize-trust"
            (address, made) = case streamTestDigest of
              CHash.NixHash digest -> ("fixed:r:sha256:" <> Nix32.encode digest, makeSourcePath "stream" digest Set.empty)
            signature = "cache.example.org-1:AQI="
            narInfo = (streamTestNarInfo streamTestNar) {NarInfo.niSigs = [signature], NarInfo.niCA = Just address}
        case (made, parseSignature (TE.encodeUtf8 signature)) of
          (Left err, _) -> pure (Fail ("the address makes no path: " <> T.pack (show err)))
          (_, Left err) -> pure (Fail ("the signature does not read: " <> err))
          (Right sp, Right parsed) -> do
            forceRemoveIfExists tmpStore
            createDirectoryIfMissing True tmpStore
            store <- openStore testLogger (StoreDir tmpStore)
            source <- chunkReader (streamChunks 7 streamTestNar)
            result <- Subst.materializeNarFromSource store sp narInfo streamTestDigest [] Nothing (Set.singleton parsed) source
            closeStore store
            forceRemoveIfExists tmpStore
            let expected = (NotUltimate, Set.singleton parsed, either (const Nothing) Just (parseContentAddress address))
            pure $ case result of
              Left err -> Fail ("materialize failed: " <> Subst.attemptFailureMessage err)
              Right reg -> assertEqual "trust" expected (prUltimate reg, prSignatures reg, prContentAddress reg),
      runTestM "materialize removes the tree on a digest mismatch" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-materialize-digest"
        forceRemoveIfExists tmpStore
        createDirectoryIfMissing True tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let sp = StorePath sampleHash "stream"
            destPath = storePathToFilePath (StoreDir tmpStore) sp
        source <- chunkReader (streamChunks 7 streamTestNar)
        result <- Subst.materializeNarFromSource store sp (streamTestNarInfo streamTestNar) (CHash.hashBytes "not the nar") [] Nothing Set.empty source
        survived <- doesDirectoryExist destPath
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          Right _ -> Fail "digest mismatch was accepted"
          Left (Subst.TransientFailure _ err) -> Fail ("mismatch classified transient: " <> err)
          Left (Subst.FatalFailure err)
            | not ("hash mismatch" `T.isInfixOf` err) -> Fail ("unexpected failure: " <> err)
            | survived -> Fail "tree survived a digest mismatch"
            | otherwise -> Pass,
      runTestM "materialize removes the tree on a truncated stream" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-materialize-trunc"
        forceRemoveIfExists tmpStore
        createDirectoryIfMissing True tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let sp = StorePath sampleHash "stream"
            destPath = storePathToFilePath (StoreDir tmpStore) sp
        source <- chunkReader (streamChunks 7 (BS.take (BS.length streamTestNar - 10) streamTestNar))
        result <- Subst.materializeNarFromSource store sp (streamTestNarInfo streamTestNar) streamTestDigest [] Nothing Set.empty source
        survived <- doesDirectoryExist destPath
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          Right _ -> Fail "truncated stream was accepted"
          Left (Subst.FatalFailure err) -> Fail ("truncation classified fatal: " <> err)
          Left (Subst.TransientFailure _ _)
            | survived -> Fail "tree survived a truncated stream"
            | otherwise -> Pass,
      -- The download cap is the ceiling of the narinfo's NarSize, which
      -- a signature covers, so the FileSize, which none does, moves it
      -- in neither direction: one smaller than the body, as a narinfo
      -- records after its cache compressed the NAR again, and one
      -- inflated past the ceiling.
      runTest "downloadCapFor ignores FileSize" $
        let base = streamTestNarInfo streamTestNar
            narSize = NarInfo.niNarSize base
            ceilingCap = Subst.compressedBodyCeiling narSize
            capFor fileSize = Subst.downloadCapFor base {NarInfo.niFileSize = fileSize}
         in assertEqual
              "caps"
              (replicate 3 (Right (fromInteger ceilingCap)))
              (map capFor [Nothing, Just (narSize - 1), Just (ceilingCap * 1000)]),
      runTest "compressedBodyCeiling floors small and scales large" $
        let smallCeiling = Subst.compressedBodyCeiling 10
            largeSize = 64 * 1024 * 1024
            largeCeiling = Subst.compressedBodyCeiling largeSize
         in if smallCeiling == 10 + 64 * 1024 && largeCeiling == largeSize + largeSize `div` 64
              then Pass
              else Fail ("unexpected ceilings: " <> T.pack (show (smallCeiling, largeCeiling))),
      -- The zstd mirror of the xz hostile trio: over-bound output is
      -- deterministic, while a corrupt frame and a frame cut off
      -- mid-way both retry - the codec judges end of input by
      -- libzstd's own frame-boundary signal, so truncation refuses
      -- here instead of yielding a short output.
      runTestM "withDecompressedSource zstd over-bound is fatal" $ do
        source <- chunkReader (streamChunks 7 zstdFixtureCompressed)
        result <- Subst.withDecompressedSource (xzFixtureSize - 1) "zstd" source drainChunkSource
        pure $ case result of
          Left (Subst.FatalFailure err) | "NarSize" `T.isInfixOf` err -> Pass
          other -> Fail ("expected fatal over-bound, got: " <> T.pack (show (void other))),
      runTestM "withDecompressedSource zstd garbage is transient" $ do
        source <- chunkReader ["not a zstd frame"]
        result <- Subst.withDecompressedSource 64 "zstd" source drainChunkSource
        pure $ case result of
          Left (Subst.TransientFailure _ _) -> Pass
          other -> Fail ("expected transient stream error, got: " <> T.pack (show (void other))),
      runTestM "withDecompressedSource zstd truncated is transient" $ do
        source <- chunkReader (streamChunks 7 (BS.take (BS.length zstdFixtureCompressed - 8) zstdFixtureCompressed))
        result <- Subst.withDecompressedSource xzFixtureSize "zstd" source drainChunkSource
        pure $ case result of
          Left (Subst.TransientFailure _ _) -> Pass
          other -> Fail ("expected transient truncation, got: " <> T.pack (show (void other))),
      -- The codec refuses a truncated frame, and the whole pipeline
      -- must carry that refusal into the Left channel as retryable
      -- rather than let a short NAR reach the store.
      runTestM "zstd truncated body fails the pipeline as transient" $ do
        tmpBase <- getTemporaryDirectory
        let tmpDir = tmpBase </> "nova-nix-test-zstd-trunc"
            compressedNar = CZstd.compress CZstd.defaultCompressionLevel streamTestNar
        forceRemoveIfExists tmpDir
        createDirectoryIfMissing True tmpDir
        source <- chunkReader (streamChunks 7 (BS.take (BS.length compressedNar - 8) compressedNar))
        result <-
          Subst.withDecompressedSource (toInteger (BS.length streamTestNar)) "zstd" source $
            Subst.consumeNarStream tmpSensitivity (tmpDir </> "out") ((streamTestNarInfo streamTestNar) {NarInfo.niCompression = "zstd"}) streamTestDigest
        forceRemoveIfExists tmpDir
        pure $ case result of
          Left (Subst.TransientFailure _ _) -> Pass
          Left (Subst.FatalFailure err) -> Fail ("zstd truncation classified fatal: " <> err)
          Right _ -> Fail "truncated zstd body was accepted",
      -- The bzip2 mirror of the xz hostile trio, over a fixture the
      -- bzip2 CLI produced: over-bound output is deterministic, while
      -- garbage and a truncated stream retry.
      runTestM "withDecompressedSource bzip2 chunked roundtrip" $
        case B64.decode bzip2FixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            source <- chunkReader (streamChunks 7 compressed)
            result <- Subst.withDecompressedSource xzFixtureSize "bzip2" source $ \pull ->
              let go acc = do
                    chunk <- pull
                    if BS.null chunk
                      then pure (Right (BS.concat (reverse acc)))
                      else go (chunk : acc)
               in go []
            pure $ case result of
              Right out | out == xzFixturePayload -> Pass
              other -> Fail ("bzip2 source roundtrip diverged: " <> T.pack (show (fmap BS.length other))),
      runTestM "withDecompressedSource bzip2 over-bound is fatal" $
        case B64.decode bzip2FixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            source <- chunkReader (streamChunks 7 compressed)
            result <- Subst.withDecompressedSource (xzFixtureSize - 1) "bzip2" source drainChunkSource
            pure $ case result of
              Left (Subst.FatalFailure err) | "NarSize" `T.isInfixOf` err -> Pass
              other -> Fail ("expected fatal over-bound, got: " <> T.pack (show (void other))),
      runTestM "withDecompressedSource bzip2 garbage is transient" $ do
        source <- chunkReader ["not a bzip2 stream"]
        result <- Subst.withDecompressedSource 64 "bzip2" source drainChunkSource
        pure $ case result of
          Left (Subst.TransientFailure _ _) -> Pass
          other -> Fail ("expected transient stream error, got: " <> T.pack (show (void other))),
      runTestM "withDecompressedSource bzip2 truncated is transient" $
        case B64.decode bzip2FixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            source <- chunkReader (streamChunks 7 (BS.take (BS.length compressed - 8) compressed))
            result <- Subst.withDecompressedSource xzFixtureSize "bzip2" source drainChunkSource
            pure $ case result of
              Left (Subst.TransientFailure _ _) -> Pass
              other -> Fail ("expected transient truncation, got: " <> T.pack (show (void other))),
      -- A bzip2-compressed NAR through the whole post-download
      -- pipeline: the format the historical caches serve decompresses,
      -- hashes, parses, and materializes in one bounded pass.
      runTestM "bzip2 NAR streams through the pipeline" $
        case B64.decode bzip2NarFixtureB64 of
          Left err -> pure (Fail ("fixture base64 does not decode: " <> T.pack err))
          Right compressed -> do
            tmpBase <- getTemporaryDirectory
            let tmpDir = tmpBase </> "nova-nix-test-bzip2-pipeline"
                destPath = tmpDir </> "out"
            forceRemoveIfExists tmpDir
            createDirectoryIfMissing True tmpDir
            source <- chunkReader (streamChunks 7 compressed)
            result <-
              Subst.withDecompressedSource (toInteger (BS.length bzip2NarFixture)) "bzip2" source $
                Subst.consumeNarStream
                  tmpSensitivity
                  destPath
                  ((streamTestNarInfo bzip2NarFixture) {NarInfo.niCompression = "bzip2"})
                  (CHash.hashBytes bzip2NarFixture)
            materialized <- Dir.doesFileExist (destPath </> "greeting")
            forceRemoveIfExists tmpDir
            pure $ case result of
              Left err -> Fail ("bzip2 pipeline failed: " <> Subst.attemptFailureMessage err)
              Right narBytes
                | narBytes /= BS.length bzip2NarFixture -> Fail "bzip2 pipeline counted the wrong NAR size"
                | not materialized -> Fail "bzip2 pipeline left no tree at the destination"
                | otherwise -> Pass,
      runTest "streaming compression support matches the strict set" $
        case (Subst.streamingDecompressionSupported "xz", Subst.streamingDecompressionSupported "zstd", Subst.streamingDecompressionSupported "bzip2", Subst.streamingDecompressionSupported "brotli") of
          (Right (), Right (), Right (), Left _) -> Pass
          other -> Fail ("unexpected support set: " <> T.pack (show other)),
      -- The support set is encoded twice - the strict decompressor and
      -- the streaming decision - so their agreement is pinned across
      -- the codecs either could plausibly grow, not left to comments.
      runTest "strict and streaming support sets agree" $
        let agrees compression =
              case (Subst.decompressorFor 1 compression, Subst.streamingDecompressionSupported compression) of
                (Right _, Right ()) -> True
                (Left _, Left _) -> True
                _ -> False
         in if all agrees ["none", "", "xz", "zstd", "bzip2", "brotli"]
              then Pass
              else Fail "strict and streaming compression support drifted",
      -- The strict path is the streaming path's differential oracle:
      -- the same NAR materialized by both must produce the same tree.
      runTestM "strict and streaming unpack agree" $ do
        tmpBase <- getTemporaryDirectory
        let tmpDir = tmpBase </> "nova-nix-test-stream-oracle"
        forceRemoveIfExists tmpDir
        createDirectoryIfMissing True tmpDir
        strictOutcome <- case NAR.deserialise streamTestNar of
          Left err -> pure (Left (narParseRefusal "" err))
          Right entry -> unpackNarEntry tmpSensitivity (tmpDir </> "strict") entry
        source <- chunkReader (streamChunks 11 streamTestNar)
        streamOutcome <- Subst.consumeNarStream tmpSensitivity (tmpDir </> "streamed") (streamTestNarInfo streamTestNar) streamTestDigest source
        strictTree <- NAR.serialiseFromPath (tmpDir </> "strict")
        streamedTree <- NAR.serialiseFromPath (tmpDir </> "streamed")
        forceRemoveIfExists tmpDir
        pure $ case (strictOutcome, streamOutcome) of
          (Right (), Right _)
            | NAR.serialise strictTree == NAR.serialise streamedTree -> Pass
            | otherwise -> Fail "strict and streaming trees diverge"
          other -> Fail ("oracle setup failed: " <> T.pack (show other)),
      -- With no cache there is nothing to offer, so nothing is fetched.
      runTestM "a path asked of no cache is not offered, and nothing is fetched" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-subst"
        createDirectoryIfMissing True tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        result <- offeredThenFetched defaultTransferPolicy (ioRetryEffects testLogger) store [] (StorePath "test" "hello")
        closeStore store
        removeDirectoryRecursive tmpStore
        pure (assertEqual "no-caches" Subst.SubstNotFound result),
      -- verifyNarHash: matching NAR hash accepted (HIGH#2 integrity gate);
      -- the returned digest is the declared hash, decoded.
      runTest "verifyNarHash accepts matching hash" $
        case Subst.verifyNarHash (sampleNarInfo sampleNarHash) sampleNarBytes of
          Right declared
            | CHash.formatNixHash declared == sampleNarHash -> Pass
            | otherwise -> Fail "returned digest does not match the declared hash"
          Left err -> Fail ("expected acceptance, got: " <> err),
      -- verifyNarHash: mismatched NAR hash rejected
      runTest "verifyNarHash rejects mismatched hash" $
        case Subst.verifyNarHash (sampleNarInfo wrongNarHash) sampleNarBytes of
          Left _ -> Pass
          Right _ -> Fail "expected mismatch rejection",
      -- verifyNarHash: malformed NAR hash rejected
      runTest "verifyNarHash rejects malformed hash" $
        case Subst.verifyNarHash (sampleNarInfo "not-a-hash") sampleNarBytes of
          Left _ -> Pass
          Right _ -> Fail "expected malformed-hash rejection",
      -- verifyNar: the only constructor of VerifiedNar carries the bytes
      -- unchanged and the declared digest decoded, so the unpack sink
      -- and the registration read both from the witness.
      runTest "verifyNar carries the bytes and the declared digest" $
        case Subst.verifyNar (sampleNarInfo sampleNarHash) sampleNarBytes of
          Right verified
            | Subst.verifiedNarBytes verified /= sampleNarBytes -> Fail "verified bytes differ from the input"
            | CHash.formatNixHash (Subst.verifiedNarDigest verified) /= sampleNarHash -> Fail "carried digest is not the declared hash"
            | otherwise -> Pass
          Left err -> Fail ("expected acceptance, got: " <> err),
      -- verifyNar: either claim failing yields no witness at all.
      runTest "verifyNar rejects a hash or size mismatch" $
        let wrongHash = Subst.verifyNar (sampleNarInfo wrongNarHash) sampleNarBytes
            wrongSize = Subst.verifyNar ((sampleNarInfo sampleNarHash) {NarInfo.niNarSize = toInteger (BS.length sampleNarBytes) + 1}) sampleNarBytes
         in case (wrongHash, wrongSize) of
              (Left _, Left _) -> Pass
              other -> Fail ("expected both rejections, got: " <> T.pack (show other)),
      -- narInfoMatchesPath: identity match accepted
      runTest "narInfoMatchesPath accepts matching identity" $
        if Subst.narInfoMatchesPath (StorePath sampleHash "hello") (sampleNarInfo sampleNarHash)
          then Pass
          else Fail "expected identity match",
      -- narInfoMatchesPath: identity mismatch rejected
      runTest "narInfoMatchesPath rejects mismatched identity" $
        if Subst.narInfoMatchesPath (StorePath (T.replicate 32 "b") "hello") (sampleNarInfo sampleNarHash)
          then Fail "expected identity mismatch"
          else Pass,
      -- Upstream holds the narinfo's name to the requested path's too, not
      -- its hash alone.
      runTest "narInfoMatchesPath rejects a narinfo naming another name under the same hash" $
        if Subst.narInfoMatchesPath (StorePath sampleHash "goodbye") (sampleNarInfo sampleNarHash)
          then Fail "a narinfo for another name was taken for the requested path"
          else Pass,
      -- catchSync, which a fetch and a query wrap each attempt in: a
      -- synchronous exception becomes the handler's value, and so a failed
      -- substitute the realisation passes to the next cache.
      runTestM "catchSync folds a synchronous exception into the handler's value" $ do
        result <- Subst.catchSync (throwIO (ErrorCall "disk full")) (pure . Subst.SubstError . T.pack . show) :: IO (Subst.SubstResult ())
        pure $ case result of
          Subst.SubstError err
            | "disk full" `T.isInfixOf` err -> Pass
          other -> Fail ("expected SubstError from sync exception, got " <> T.pack (show other)),
      -- catchSync: an asynchronous exception passes through untouched -
      -- cancellation must abort substitution, never be spent as a failed
      -- substitute and from there a local build.
      runTestM "catchSync passes an asynchronous exception through" $ do
        outcome <- try (Subst.catchSync (throwIO (asyncExceptionToException (ErrorCall "cancelled"))) (pure . Subst.SubstError . T.pack . show))
        pure $ case (outcome :: Either SomeException (Subst.SubstResult ())) of
          Left escaped -> case fromException escaped of
            Just (SomeAsyncException _) -> Pass
            Nothing -> Fail ("wrong exception escaped: " <> T.pack (show escaped))
          Right result -> Fail ("async exception folded into " <> T.pack (show result)),
      -- clearStaleDestination: removes a read-only leftover tree (the
      -- crash-between-unpack-and-register wedge)
      runTestM "clearStaleDestination removes read-only leftovers" $ do
        tmpBase <- getTemporaryDirectory
        let staleRoot = tmpBase </> "nova-nix-test-stale-dest"
            staleFile = staleRoot </> "bin" </> "tool"
        createDirectoryIfMissing True (staleRoot </> "bin")
        writeFile staleFile "leftover"
        perms <- getPermissions staleFile
        Dir.setPermissions staleFile (Dir.setOwnerWritable False perms)
        Subst.clearStaleDestination testLogger staleRoot
        gone <- Dir.doesPathExist staleRoot
        pure (if gone then Fail "stale tree survived" else Pass),
      -- clearStaleDestination: a missing destination is a no-op
      runTestM "clearStaleDestination missing path no-op" $ do
        tmpBase <- getTemporaryDirectory
        outcome <- try (Subst.clearStaleDestination testLogger (tmpBase </> "nova-nix-test-no-such-dir"))
        pure $ case (outcome :: Either SomeException ()) of
          Right () -> Pass
          Left e -> Fail ("threw: " <> T.pack (show e)),
      -- unpackNarEntry: what the archive grammar refuses (traversal
      -- shapes, a NUL) is refused on every host before anything is
      -- written
      runTestM "unpackNarEntry rejects unsafe entry names" $ do
        tmpBase <- getTemporaryDirectory
        let dest = tmpBase </> "nova-nix-test-unpack-unsafe"
            evil name = NAR.NarDirectory [(name, NAR.NarRegular False "x")]
            -- Cleared before each: the root is created exclusively, so
            -- a leftover from the previous name would refuse for a
            -- different reason than the one under test.
            unpackFresh name = do
              Subst.clearStaleDestination testLogger dest
              unpackNarEntry tmpSensitivity dest (evil name)
        results <- mapM unpackFresh ["..", ".", "", "a/b", "a\NULb"]
        Subst.clearStaleDestination testLogger dest
        pure $
          if all (\case Left err -> "NAR directory entry name" `T.isInfixOf` err; Right () -> False) results
            then Pass
            else Fail ("accepted an unsafe name: " <> T.pack (show results)),
      -- Names upstream's restore writes on POSIX as it finds them
      -- (posixOnlyTree, compared against nix-store --restore 2.33.2)
      -- materialize byte for byte through both unpack paths there, and
      -- the tree re-serialises to the NAR it came from.  Windows refuses
      -- the first such name before writing any entry.
      runTestM "names upstream restores on POSIX materialize as their bytes" $ do
        tmpBase <- getTemporaryDirectory
        let refusal = "NAR directory entry name 'COM1' is a Windows device name"
        outcomes <- unpackedBothWays tmpSensitivity (tmpBase </> "nova-nix-test-unpack-posix-names") posixOnlyTree
        pure $
          if SI.os == "mingw32"
            then assertEqual "Windows refusals (strict, streamed)" (Left refusal, Left refusal) outcomes
            else assertEqual "trees read back (strict, streamed)" (Right posixOnlyTree, Right posixOnlyTree) outcomes,
      -- The same tree substituted into a temp store: the strict pipeline
      -- unpacks and seals it, then re-serialises the store path from disk
      -- against the narinfo's hash before it registers anything, so a
      -- success means the path's bytes reproduce the NAR.  Windows
      -- refuses it before writing.
      runTestM "a store path holding names upstream restores on POSIX substitutes" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-unpack-posix-store"
            sp = StorePath (T.replicate 32 "c") "posix-names"
            rawNar = NAR.serialise posixOnlyTree
            info = (streamTestNarInfo rawNar) {NarInfo.niStorePath = storePathToText defaultStoreDir sp}
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        result <- Subst.unpackAndVerify store sp info rawNar pure
        onDisk <- case result of
          Subst.SubstArrived _ -> Right <$> NAR.serialiseFromPath (storePathToFilePath (stDir store) sp)
          other -> pure (Left (T.pack (show other)))
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case onDisk of
          Left shown
            | SI.os == "mingw32" && "is a Windows device name" `T.isInfixOf` shown -> Pass
          _ -> assertEqual "store path read back" (Right posixOnlyTree) onDisk,
      -- A name and a link target with no UTF-8 reading.  Linux holds
      -- both as bytes, as upstream restores them; a macOS volume cannot
      -- hold the name (APFS refuses it, HFS+ rewrites it) but keeps the
      -- target's bytes; Windows holds neither.
      runTestM "bytes with no UTF-8 reading materialize where the host holds them" $ do
        tmpBase <- getTemporaryDirectory
        let dest = tmpBase </> "nova-nix-test-unpack-raw-bytes"
            nameTree = NAR.NarDirectory [("caf\xE9", NAR.NarDirectory [("\xFF", NAR.NarRegular True "x")])]
            targetTree = NAR.NarDirectory [("link", NAR.NarSymlink "caf\xE9")]
            nameRefusal reason = "NAR directory entry name \"caf\\233\" is not valid UTF-8, " <> reason
            targetRefusal = "NAR symlink target \"caf\\233\" is not valid UTF-8, so it has no UTF-16 form for Windows"
            both outcome = (outcome, outcome)
        named <- unpackedBothWays tmpSensitivity dest nameTree
        targeted <- unpackedBothWays tmpSensitivity dest targetTree
        pure $ case SI.os of
          "mingw32" ->
            assertEqual
              "Windows refusals"
              (both (Left (nameRefusal "so it has no UTF-16 form for Windows")), both (Left targetRefusal))
              (named, targeted)
          "darwin" ->
            assertEqual
              "macOS refuses the name and keeps the target"
              (both (Left (nameRefusal "which a macOS filesystem cannot hold")), both (Right targetTree))
              (named, targeted)
          _ ->
            assertEqual
              "Linux keeps both"
              (both (Right nameTree), both (Right targetTree))
              (named, targeted),
      -- The bytes reach the filesystem without passing through the
      -- locale's codec: under an ASCII file-system encoding (a C locale)
      -- or a Latin-1 one a UTF-8 name still lands as its UTF-8 bytes.
      -- Spelled through 'FilePath', the first cannot encode the name and
      -- the second writes other bytes.
      runTestM "names land as their bytes whatever the file-system encoding" $ do
        tmpBase <- getTemporaryDirectory
        let dest = tmpBase </> "nova-nix-test-unpack-codec"
            tree =
              NAR.NarDirectory
                [ ("caf\xC3\xA9", NAR.NarRegular False "e"),
                  ("link", NAR.NarSymlink "\xE2\x9C\x93"),
                  ("\xE2\x9C\x93", NAR.NarRegular False "check")
                ]
            under encodingName = do
              encoding <- mkTextEncoding encodingName
              bracket getFileSystemEncoding setFileSystemEncoding $ \_ -> do
                setFileSystemEncoding encoding
                unpackedBothWays tmpSensitivity dest tree
        if SI.os == "mingw32"
          then Pass <$ putStrLn "  SKIP  a Windows path is UTF-16 and no locale codec spells it"
          else do
            outcomes <- mapM under ["ASCII//ROUNDTRIP", "ISO-8859-1//ROUNDTRIP"]
            pure (assertEqual "trees read back under ASCII and Latin-1 (strict, streamed)" (replicate 2 (Right tree, Right tree)) outcomes),
      -- unpackNarEntry: a NAR symlink materializes as a REAL link or fails
      -- loudly - never as a regular file holding the target text, which
      -- would silently diverge from the NAR hash
      runTestM "unpackNarEntry symlink is real or loud" $ do
        tmpBase <- getTemporaryDirectory
        let dest = tmpBase </> "nova-nix-test-unpack-symlink"
            tree =
              NAR.NarDirectory
                [ ("real", NAR.NarRegular False "contents"),
                  ("link", NAR.NarSymlink "real")
                ]
        Subst.clearStaleDestination testLogger dest
        result <- unpackNarEntry tmpSensitivity dest tree
        outcome <- case result of
          Right () -> do
            isLink <- Dir.pathIsSymbolicLink (dest </> "link")
            pure (if isLink then Pass else Fail "symlink materialized as a non-link")
          Left _ -> do
            leftBehind <- Dir.doesFileExist (dest </> "link")
            pure (if leftBehind then Fail "failed loudly but left a regular file behind" else Pass)
        Subst.clearStaleDestination testLogger dest
        pure outcome,
      -- unpackNarEntry: a directory-target symlink that sorts BEFORE its
      -- target still gets the directory link flavor (second-pass typing)
      runTestM "unpackNarEntry types forward dir symlink" $ do
        tmpBase <- getTemporaryDirectory
        let dest = tmpBase </> "nova-nix-test-unpack-dirlink"
            tree =
              NAR.NarDirectory
                [ ("alink", NAR.NarSymlink "zdir"),
                  ("zdir", NAR.NarDirectory [("f", NAR.NarRegular False "x")])
                ]
        Subst.clearStaleDestination testLogger dest
        result <- unpackNarEntry tmpSensitivity dest tree
        outcome <- case result of
          Left _ -> pure Pass -- symlinks unavailable here; the loud failure is the contract
          Right () -> do
            throughLink <- doesDirectoryExist (dest </> "alink")
            pure (if throughLink then Pass else Fail "dir symlink not traversable (wrong flavor)")
        Subst.clearStaleDestination testLogger dest
        pure outcome,
      -- Folding sibling names MATERIALIZE on every platform: true names
      -- via the NTFS per-directory flag on Windows and on any volume the
      -- probe reports sensitive (Linux, case-sensitive APFS), upstream's
      -- case-hack renaming on a folding volume.  The platform serialiser
      -- reverses whichever branch ran, so the tree re-serialises to its
      -- original NAR either way.
      runTestM "folding sibling names materialize and round-trip" $ do
        tmpBase <- getTemporaryDirectory
        let dest = tmpBase </> "nova-nix-test-unpack-fold"
            tree =
              NAR.NarDirectory
                [ ("Foo", NAR.NarRegular False "upper"),
                  ("foo", NAR.NarRegular False "lower")
                ]
        Subst.clearStaleDestination testLogger dest
        result <- unpackNarEntry tmpSensitivity dest tree
        outcome <- case result of
          Left err -> pure (Fail ("unpack failed: " <> err))
          Right () -> do
            onDisk <- NAR.serialiseFromPath dest
            if onDisk /= tree
              then pure (Fail "materialized tree does not re-serialise to its NAR")
              else
                if SI.os == "mingw32" || tmpSensitivity == CaseSensitive
                  then do
                    -- True names, not the hack: both spellings hold
                    -- distinct contents.
                    upper <- BS.readFile (dest </> "Foo")
                    lower <- BS.readFile (dest </> "foo")
                    pure (assertEqual "true names" ("upper", "lower") (upper, lower))
                  else do
                    -- The hack: the later variant carries the suffix.
                    lower <- BS.readFile (dest </> "foo~nix~case~hack~1")
                    pure (assertEqual "case-hacked name" "lower" lower)
        Subst.clearStaleDestination testLogger dest
        pure outcome,
      -- Every unpack creates exclusively, its root included, as
      -- upstream's restore does: a destination that already holds an
      -- entry is refused with upstream's wording and left as it was,
      -- not truncated or written into.  Callers clear a stale
      -- destination first.  Any volume answers this, so it is the
      -- exclusive create's check on every platform, Windows' CREATE_NEW
      -- included.
      runTestM "unpack refuses a destination that already exists" $ do
        tmpBase <- getTemporaryDirectory
        let dest = tmpBase </> "nova-nix-test-unpack-taken"
            fileTree = NAR.NarRegular False "new"
            dirTree = NAR.NarDirectory [("f", NAR.NarRegular False "new")]
            fileRefusal = "creating file '" <> quotedAsCxx dest <> "': File exists"
            dirOverFile = "creating directory '" <> T.pack dest <> "': File exists"
            dirOverDir = "path '" <> T.pack dest <> "' already exists"
            streamInto tree = do
              let raw = NAR.serialise tree
              source <- chunkReader [raw]
              outcome <- Subst.consumeNarStream tmpSensitivity dest (streamTestNarInfo raw) (CHash.hashBytes raw) source
              pure (either (Left . Subst.attemptFailureMessage) (const (Right ())) outcome)
            strictAndStreamed tree = (,) <$> unpackNarEntry tmpSensitivity dest tree <*> streamInto tree
        Subst.clearStaleDestination testLogger dest
        BS.writeFile dest "old"
        fileOnFile <- strictAndStreamed fileTree
        dirOnFile <- strictAndStreamed dirTree
        keptFile <- BS.readFile dest
        Subst.clearStaleDestination testLogger dest
        createDirectoryIfMissing True dest
        dirOnDir <- strictAndStreamed dirTree
        wroteInto <- Dir.doesPathExist (dest </> "f")
        Subst.clearStaleDestination testLogger dest
        let verdict
              | keptFile /= "old" = Fail "the existing file was written over"
              | wroteInto = Fail "the existing directory was written into"
              | otherwise =
                  assertEqual
                    "refusals, strict and streamed (a file over a file, a directory over a file, a directory over a directory)"
                    ((Left fileRefusal, Left fileRefusal), (Left dirOverFile, Left dirOverFile), (Left dirOverDir, Left dirOverDir))
                    (fileOnFile, dirOnFile, dirOnDir)
        pure verdict,
      -- std::quoted escapes a double quote and a backslash inside the
      -- path, so a name holding both pins upstream's exact text.  A
      -- Windows name can hold neither.
      runTestM "the file refusal quotes its path as std::quoted does" $ do
        tmpBase <- getTemporaryDirectory
        let plain = tmpBase </> "nova-nix-test-unpack-q"
            dest = plain <> "\"b\\s"
            expected = "creating file '\"" <> T.pack plain <> "\\\"b\\\\s\"': File exists"
            tree = NAR.NarRegular False "new"
            raw = NAR.serialise tree
        if SI.os == "mingw32"
          then Pass <$ putStrLn "  SKIP  a Windows name cannot hold a double quote"
          else do
            Subst.clearStaleDestination testLogger dest
            BS.writeFile dest "old"
            strict <- unpackNarEntry tmpSensitivity dest tree
            source <- chunkReader [raw]
            streamed <- Subst.consumeNarStream tmpSensitivity dest (streamTestNarInfo raw) (CHash.hashBytes raw) source
            Subst.clearStaleDestination testLogger dest
            pure (assertEqual "refusals (strict, streamed)" (Left expected, Left expected) (strict, either (Left . Subst.attemptFailureMessage) (const (Right ())) streamed)),
      -- The exclusive create reaches as far as base's own open on
      -- Windows, where a raw CreateFileW stops at MAX_PATH (260
      -- characters) unless the path is spelled in the file namespace.
      -- Every component here is short; only the whole path is long.
      runTestM "unpack writes a file whose path is past MAX_PATH" $ do
        tmpBase <- getTemporaryDirectory
        let dest = tmpBase </> "nova-nix-test-unpack-long"
            component = replicate 60 'd'
            depth = 5 :: Int
            nest inner = NAR.NarDirectory [(TE.encodeUtf8 (T.pack component), inner)]
            tree = foldr (const nest) (NAR.NarDirectory [("leaf", NAR.NarRegular False "deep")]) [1 .. depth]
            leafPath = foldl' (</>) dest (replicate depth component) </> "leaf"
            raw = NAR.serialise tree
            readLeaf = either (pure . Left) (const (Right <$> BS.readFile leafPath))
        Subst.clearStaleDestination testLogger dest
        strict <- unpackNarEntry tmpSensitivity dest tree >>= readLeaf
        Subst.clearStaleDestination testLogger dest
        source <- chunkReader [raw]
        streamed <-
          Subst.consumeNarStream tmpSensitivity dest (streamTestNarInfo raw) (CHash.hashBytes raw) source
            >>= readLeaf . either (Left . Subst.attemptFailureMessage) (const (Right ()))
        Subst.clearStaleDestination testLogger dest
        pure $
          if length leafPath <= 260
            then Fail "the fixture path is not past MAX_PATH"
            else assertEqual "leaf contents (strict, streamed)" (Right "deep", Right "deep") (strict, streamed),
      -- The pure case-hack naming is a function of the probed
      -- sensitivity, not of the platform: on a folding volume later
      -- case variants gain the reversible suffix with a per-name
      -- counter, on a sensitive one every name keeps its spelling.
      runTest "caseHackDiskNames renames later case variants on a folding volume" $
        assertEqual
          "hack naming"
          [("Foo", "Foo"), ("foo", "foo~nix~case~hack~1"), ("fOO", "fOO~nix~case~hack~2"), ("bar", "bar")]
          (caseHackDiskNames CaseInsensitive ["Foo", "foo", "fOO", "bar"]),
      runTest "caseHackDiskNames keeps every name on a sensitive volume" $
        assertEqual
          "identity naming"
          [("Foo", "Foo"), ("foo", "foo"), ("fOO", "fOO"), ("bar", "bar")]
          (caseHackDiskNames CaseSensitive ["Foo", "foo", "fOO", "bar"]),
      -- The key behind both: case variants share it exactly on a
      -- folding volume.
      runTest "onDiskNameKey folds case only on a folding volume" $
        if onDiskNameKey CaseSensitive "Makefile" /= onDiskNameKey CaseSensitive "makefile"
          && onDiskNameKey CaseInsensitive "Makefile" == onDiskNameKey CaseInsensitive "makefile"
          then Pass
          else Fail "the key does not follow the probed sensitivity",
      -- A name with no UTF-8 reading has no characters to fold, so it
      -- keys as its bytes even on a folding volume.
      runTest "onDiskNameKey keys a name with no UTF-8 reading as its bytes" $
        assertEqual
          "keys of a Latin-1 and a UTF-8 spelling"
          ("caf\xE9", "CAF\xC3\x89")
          (onDiskNameKey CaseInsensitive "caf\xE9", onDiskNameKey CaseInsensitive "caf\xC3\xA9"),
      -- The probe against the filesystem's own answer: two sibling
      -- names differing only by case are two entries on a sensitive
      -- volume and one on a folding one.
      runTestM "probeCaseSensitivity agrees with the filesystem" $ do
        tmpBase <- getTemporaryDirectory
        let dir = tmpBase </> "nova-nix-test-case-probe"
        Subst.clearStaleDestination testLogger dir
        createDirectoryIfMissing True dir
        BS.writeFile (dir </> "Probe") "upper"
        BS.writeFile (dir </> "probe") "lower"
        entries <- Dir.listDirectory dir
        probed <- probeCaseSensitivity dir
        Subst.clearStaleDestination testLogger dir
        let observed = if length entries == 2 then CaseSensitive else CaseInsensitive
        pure (assertEqual "probe against the filesystem" observed probed),
      -- Where the volume's serialiser strips the suffix (a folding
      -- volume), an incoming name carrying it must reject (it could
      -- not round-trip); on a volume that keeps names apart such a
      -- name is legitimate and materializes verbatim.
      runTestM "incoming case-hack suffix names reject where the serialiser strips" $ do
        tmpBase <- getTemporaryDirectory
        let dest = tmpBase </> "nova-nix-test-unpack-suffix"
            tree = NAR.NarDirectory [("x~nix~case~hack~1", NAR.NarRegular False "v")]
        Subst.clearStaleDestination testLogger dest
        result <- unpackNarEntry tmpSensitivity dest tree
        outcome <- case (tmpSensitivity, result) of
          (CaseInsensitive, Left _) -> pure Pass
          (CaseInsensitive, Right ()) -> pure (Fail "suffix-bearing name accepted where the serialiser strips")
          (CaseSensitive, Right ()) -> do
            kept <- BS.readFile (dest </> "x~nix~case~hack~1")
            pure (assertEqual "verbatim where names stay apart" "v" kept)
          (CaseSensitive, Left err) -> pure (Fail ("a volume keeping names apart rejected a legitimate name: " <> err))
        Subst.clearStaleDestination testLogger dest
        pure outcome,
      -- The capability probe itself: NTFS grants the per-directory flag
      -- (CI runners and the dev box run NTFS temp dirs); other
      -- platforms report unsupported.
      runTestM "trySetCaseSensitiveDir reflects platform support" $ do
        tmpBase <- getTemporaryDirectory
        let dir = tmpBase </> "nova-nix-test-csdir"
        Subst.clearStaleDestination testLogger dir
        createDirectoryIfMissing True dir
        flagged <- trySetCaseSensitiveDir dir
        Subst.clearStaleDestination testLogger dir
        pure (assertEqual "flag support" (SI.os == "mingw32") flagged),
      -- unpackAndVerify re-serialises the materialized tree and checks it
      -- against the declared hash before returning a registration: a
      -- faithful round-trip passes, and the registration carries the
      -- declared hash.
      runTestM "unpackAndVerify accepts a tree that reproduces its hash" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-unpack-verify"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let sp = StorePath (T.replicate 32 "b") "roundtrip"
            tree =
              NAR.NarDirectory
                [ ("data.txt", NAR.NarRegular False "verified bytes"),
                  ("sub", NAR.NarDirectory [("inner", NAR.NarRegular False "nested")])
                ]
            rawNar = NAR.serialise tree
            narHash = CHash.formatNixHash (CHash.hashBytes rawNar)
            info =
              NarInfo.NarInfo
                { NarInfo.niStorePath = storePathToText defaultStoreDir sp,
                  NarInfo.niUrl = "nar/roundtrip.nar",
                  NarInfo.niCompression = "none",
                  NarInfo.niFileHash = Nothing,
                  NarInfo.niFileSize = Nothing,
                  NarInfo.niNarHash = narHash,
                  NarInfo.niNarSize = fromIntegral (BS.length rawNar),
                  NarInfo.niReferences = [],
                  NarInfo.niDeriver = Nothing,
                  NarInfo.niSigs = [],
                  NarInfo.niCA = Nothing
                }
        result <- Subst.unpackAndVerify store sp info rawNar pure
        onDisk <- BS.readFile (storePathToFilePath (stDir store) sp </> "data.txt")
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          Subst.SubstArrived reg ->
            if prNarHash reg == narHash && onDisk == "verified bytes"
              then Pass
              else Fail "registration or on-disk bytes diverge from the declared hash"
          other -> Fail ("unpackAndVerify failed: " <> T.pack (show other)),
      runTestM "a substituted tree takes upstream's modes and the store's time" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-unpack-canonical"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let sp = StorePath (T.replicate 32 "t") "canonical"
            dest = storePathToFilePath (stDir store) sp
            rawNar =
              NAR.serialise
                ( NAR.NarDirectory
                    [ ("data", NAR.NarRegular False "data"),
                      ("run", NAR.NarRegular True "#!/bin/sh\n")
                    ]
                )
            info =
              NarInfo.NarInfo
                { NarInfo.niStorePath = storePathToText defaultStoreDir sp,
                  NarInfo.niUrl = "nar/canonical.nar",
                  NarInfo.niCompression = "none",
                  NarInfo.niFileHash = Nothing,
                  NarInfo.niFileSize = Nothing,
                  NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes rawNar),
                  NarInfo.niNarSize = fromIntegral (BS.length rawNar),
                  NarInfo.niReferences = [],
                  NarInfo.niDeriver = Nothing,
                  NarInfo.niSigs = [],
                  NarInfo.niCA = Nothing
                }
        result <- Subst.unpackAndVerify store sp info rawNar pure
        outcome <- case result of
          Subst.SubstArrived _ ->
            foldr andThen Pass
              <$> traverse
                (uncurry canonicalAs)
                [(executablePermissions, dest), (readOnlyPermissions, dest </> "data"), (executablePermissions, dest </> "run")]
          other -> pure (Fail ("unpackAndVerify failed: " <> T.pack (show other)))
        closeStore store
        forceRemoveIfExists tmpStore
        pure outcome,
      -- The verify-fails branch of the strict pipeline: bytes that do
      -- not match the narinfo's NarHash or NarSize never reach
      -- the unpack sink, so nothing is written at the store path and
      -- the lock is free afterwards.
      runTestM "unpackAndVerify writes nothing for a NAR that fails verification" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-unpack-unverified"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let sp = StorePath (T.replicate 32 "f") "unverified"
            rawNar = NAR.serialise (NAR.NarDirectory [("data.txt", NAR.NarRegular False "untrusted bytes")])
            consistent =
              NarInfo.NarInfo
                { NarInfo.niStorePath = storePathToText defaultStoreDir sp,
                  NarInfo.niUrl = "nar/unverified.nar",
                  NarInfo.niCompression = "none",
                  NarInfo.niFileHash = Nothing,
                  NarInfo.niFileSize = Nothing,
                  NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes rawNar),
                  NarInfo.niNarSize = toInteger (BS.length rawNar),
                  NarInfo.niReferences = [],
                  NarInfo.niDeriver = Nothing,
                  NarInfo.niSigs = [],
                  NarInfo.niCA = Nothing
                }
            wrongHash = consistent {NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes "not the nar")}
            wrongSize = consistent {NarInfo.niNarSize = toInteger (BS.length rawNar) + 1}
            destPath = storePathToFilePath (stDir store) sp
        hashResult <- Subst.unpackAndVerify store sp wrongHash rawNar pure
        sizeResult <- Subst.unpackAndVerify store sp wrongSize rawNar pure
        written <- Dir.doesPathExist destPath
        reLock <- tryAcquirePathLock (StoreDir tmpStore) sp
        mapM_ releasePathLock reLock
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case (hashResult, sizeResult, reLock) of
          (Subst.SubstError hashErr, Subst.SubstError sizeErr, Just _)
            | written -> Fail "an unverified NAR reached the store path"
            | not ("hash mismatch importing path" `T.isPrefixOf` hashErr) -> Fail ("wrong hash error: " <> hashErr)
            | not ("size mismatch importing path" `T.isPrefixOf` sizeErr) -> Fail ("wrong size error: " <> sizeErr)
            | otherwise -> Pass
          (_, _, Nothing) -> Fail "lock still held after a refused NAR"
          other -> Fail ("expected two SubstError results, got: " <> T.pack (show other)),
      -- Upstream refuses to register a path whose stated content address
      -- does not make it, in the strict pipeline as in the streaming one,
      -- and the tree it wrote goes.
      runTestM "unpackAndVerify refuses a content address that makes another path, warning at the error level, and leaves nothing" $ do
        tmpBase <- getTemporaryDirectory
        logged <- newIORef []
        let tmpStore = tmpBase </> "nova-nix-test-unpack-misaddressed"
            recording = textLogger (\level message -> atomicModifyIORef' logged (\seen -> (seen ++ [(level, message)], ()))) (const (pure ()))
            sp = StorePath (T.replicate 32 "f") "misaddressed"
            spelled = storePathToText defaultStoreDir sp
            rawNar = NAR.serialise (NAR.NarDirectory [("data.txt", NAR.NarRegular False "claims too much")])
            narInfo = strictNarInfo sp rawNar (Just ("fixed:r:sha256:" <> Nix32.encode (fromMaybe BS.empty (rawHashWithAlgo "sha256" rawNar))))
        forceRemoveIfExists tmpStore
        store <- openStore recording (StoreDir tmpStore)
        result <- Subst.unpackAndVerify store sp narInfo rawNar pure
        written <- Dir.doesPathExist (storePathToFilePath (stDir store) sp)
        closeStore store
        forceRemoveIfExists tmpStore
        said <- readIORef logged
        pure $
          assertEqual
            "refused"
            ( Subst.SubstError ("cannot add path '" <> spelled <> "' to the Nix store because it claims to be content-addressed but isn't"),
              [(LevelError, "warning: path '" <> spelled <> "' claims to be content-addressed but isn't")],
              False
            )
            (result, said, written),
      runTestM "unpackAndVerify registers the content address that makes the path" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-unpack-addressed"
            rawNar = NAR.serialise (NAR.NarDirectory [("data.txt", NAR.NarRegular False "claims what it is")])
            digest = fromMaybe BS.empty (rawHashWithAlgo "sha256" rawNar)
            address = "fixed:r:sha256:" <> Nix32.encode digest
        case makeSourcePath "addressed" digest Set.empty of
          Left err -> pure (Fail (T.pack (show err)))
          Right sp -> do
            forceRemoveIfExists tmpStore
            store <- openStore testLogger (StoreDir tmpStore)
            result <- Subst.unpackAndVerify store sp (strictNarInfo sp rawNar (Just address)) rawNar pure
            written <- Dir.doesPathExist (storePathToFilePath (stDir store) sp)
            judged <- case result of
              Subst.SubstArrived reg ->
                pure (assertEqual "registration" (either (const Nothing) Just (parseContentAddress address), True) (prContentAddress reg, written))
              other -> pure (Fail ("expected a verified path, got: " <> T.pack (show other)))
            closeStore store
            forceRemoveIfExists tmpStore
            pure judged
    ]
  where
    -- The narinfo of a NAR's path, uncompressed, stating a content
    -- address or none.
    strictNarInfo sp rawNar address =
      NarInfo.NarInfo
        { NarInfo.niStorePath = storePathToText defaultStoreDir sp,
          NarInfo.niUrl = "nar/strict.nar",
          NarInfo.niCompression = "none",
          NarInfo.niFileHash = Nothing,
          NarInfo.niFileSize = Nothing,
          NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes rawNar),
          NarInfo.niNarSize = toInteger (BS.length rawNar),
          NarInfo.niReferences = [],
          NarInfo.niDeriver = Nothing,
          NarInfo.niSigs = [],
          NarInfo.niCA = address
        }
    -- A tree unpacked into a fresh destination through the strict and
    -- the streaming path, each read back from disk, or the unpack's
    -- refusal.  The read-back tree carries every name and link target
    -- as the bytes on disk, so equal trees serialise to the same NAR.
    unpackedBothWays sensitivity dest tree = do
      let raw = NAR.serialise tree
          streamed = do
            source <- chunkReader [raw]
            outcome <- Subst.consumeNarStream sensitivity dest (streamTestNarInfo raw) (CHash.hashBytes raw) source
            pure (either (Left . Subst.attemptFailureMessage) (const (Right ())) outcome)
          readBack unpack = do
            Subst.clearStaleDestination testLogger dest
            result <- unpack
            onDisk <- either (pure . Left) (const (Right <$> NAR.serialiseFromPath dest)) result
            Subst.clearStaleDestination testLogger dest
            pure onDisk
      strict <- readBack (unpackNarEntry sensitivity dest tree)
      viaStream <- readBack streamed
      pure (strict, viaStream)
    sampleNarBytes = "nova-nix nar sample bytes" :: BS.ByteString
    sampleNarHash = CHash.formatNixHash (CHash.hashBytes sampleNarBytes)
    wrongNarHash = CHash.formatNixHash (CHash.hashBytes ("different bytes" :: BS.ByteString))
    sampleHash = T.replicate 32 "a"
    sampleNarInfo narHash =
      NarInfo.NarInfo
        { NarInfo.niStorePath = "/nix/store/" <> sampleHash <> "-hello",
          NarInfo.niUrl = "nar/sample.nar",
          NarInfo.niCompression = "none",
          NarInfo.niFileHash = Just sampleNarHash,
          NarInfo.niFileSize = Just 0,
          NarInfo.niNarHash = narHash,
          NarInfo.niNarSize = fromIntegral (BS.length sampleNarBytes),
          NarInfo.niReferences = [],
          NarInfo.niDeriver = Nothing,
          NarInfo.niSigs = [],
          NarInfo.niCA = Nothing
        }
    -- A real xz stream: "nova-nix xz fixture payload\n" 64 times
    -- (1792 bytes) compressed with xz -9 to 112 bytes, embedded as
    -- base64 so the test source stays ASCII.
    xzFixturePayload = BS.concat (replicate 64 "nova-nix xz fixture payload\n")
    xzFixtureSize = toInteger (BS.length xzFixturePayload)
    xzFixtureB64 =
      "/Td6WFoAAATm1rRGAgAhARwAAAAQz1jM4Ab/AC1dADcbyzKSinKbUBue2bMHcUt1zJQMzAec5W6XwPbK3dKJtL3q9K3rfg1KQ/ZOAAAAAAAWUPRD8XwohgABSYAOAAAA2Eg7urHEZ/sCAAAAAARZWg==" :: Text
    -- cache.nixos.org narinfos recorded 2026-08-20 (nixos-25.05
    -- channel), verbatim: GNU hello (references including itself,
    -- deriver, production signature) and a doc output whose References
    -- line is empty.
    recordedHelloNarInfo =
      T.unlines
        [ "StorePath: /nix/store/jppkr0h8aap5z7m4xy4vg5yrwlly9h2v-hello-2.12.1",
          "URL: nar/1m1sbal63vqhlvbcxzdj8yr6fhhld7dsyhxbxwip54dgvg56rjnc.nar.xz",
          "Compression: xz",
          "FileHash: sha256:1m1sbal63vqhlvbcxzdj8yr6fhhld7dsyhxbxwip54dgvg56rjnc",
          "FileSize: 52056",
          "NarHash: sha256:0s8wi24d3bc4zxyxq3hffj102zi7cjp3wqnpj6nhqrwgjsgqff81",
          "NarSize: 249480",
          "References: dska0s3gxxd8azbsn85pwm6xcqhivldw-glibc-2.40-66 jppkr0h8aap5z7m4xy4vg5yrwlly9h2v-hello-2.12.1",
          "Deriver: a9y211d3lq3yf2mpfvb72f0qvsl0wi3s-hello-2.12.1.drv",
          "Sig: cache.nixos.org-1:xV9xUvtPGHTSo6eeFWYYhaNFiH8MYSXKZzmxe0cf+acdDkIYxFPLC/MNc1CjlbsVoaUwGhcigUdr9eW2+W1UAw=="
        ]
    recordedHelloDocNarInfo =
      T.unlines
        [ "StorePath: /nix/store/4xrqj3kcd89bsg5crbpnx1ppg7nxw9xp-hello-1.0.0.2-doc",
          "URL: nar/1r86zzj3g8jhzyvi17vchsj3frrqk5l329viq2i24iish53x922l.nar.xz",
          "Compression: xz",
          "FileHash: sha256:1r86zzj3g8jhzyvi17vchsj3frrqk5l329viq2i24iish53x922l",
          "FileSize: 892",
          "NarHash: sha256:0amizmj17fgj5sz1gvr743kncrzwvq747lml3zhd374f14hzgd7a",
          "NarSize: 2072",
          "References: ",
          "Deriver: 5knzybx32a3iq53jjw6xd6fn4awn2l3h-hello-1.0.0.2.drv",
          "Sig: cache.nixos.org-1:jUFHex7R7zPonZZqjVy/OOTguUZZE/sityC0zvu3sb35Az8zBTROeFhUC/J/UFx8Ui8UflA7uHyLJm5Z+Ca6Bw=="
        ]
    -- A NAR with the shapes streaming unpack must materialize:
    -- nesting, an executable, a symlink, a zero-byte file, an empty
    -- directory, and a sibling pair that collides on folding
    -- filesystems.  Entries in NAR name order.
    -- Both survive a round trip through disk on every platform.  The
    -- executable bit does on Windows because the store keeps it in an
    -- alternate data stream; the nested symlink target does because
    -- nova-cache 0.11.1.1 normalises a Windows reparse point's separators
    -- back to the POSIX spelling at the NAR boundary.
    streamTestLinkTarget = "bin/tool"
    streamTestNar =
      NAR.serialise
        ( NAR.NarDirectory
            [ ("Makefile", NAR.NarRegular False "all:\n"),
              ("bin", NAR.NarDirectory [("tool", NAR.NarRegular True "#!/bin/sh\n")]),
              ("empty", NAR.NarRegular False ""),
              ("emptydir", NAR.NarDirectory []),
              ("link", NAR.NarSymlink streamTestLinkTarget),
              ("makefile", NAR.NarRegular False "lower\n")
            ]
        )
    streamTestDigest = CHash.hashBytes streamTestNar
    streamTestNarInfo rawNar =
      NarInfo.NarInfo
        { NarInfo.niStorePath = "/nix/store/" <> sampleHash <> "-stream",
          NarInfo.niUrl = "nar/stream.nar",
          NarInfo.niCompression = "none",
          NarInfo.niFileHash = Nothing,
          NarInfo.niFileSize = Nothing,
          NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes rawNar),
          NarInfo.niNarSize = fromIntegral (BS.length rawNar),
          NarInfo.niReferences = [],
          NarInfo.niDeriver = Nothing,
          NarInfo.niSigs = [],
          NarInfo.niCA = Nothing
        }
    streamChunks chunkLen bytes
      | BS.null bytes = []
      | otherwise = BS.take chunkLen bytes : streamChunks chunkLen (BS.drop chunkLen bytes)
    -- The xz fixture's payload, compressed by nova-cache:zstandard's
    -- own encoder - the exact pairing the push path ships.
    zstdFixtureCompressed = CZstd.compress CZstd.defaultCompressionLevel xzFixturePayload
    -- The same payload compressed by the bzip2 CLI (bzip2 -9),
    -- embedded base64 so the test source stays ASCII.  The reference
    -- encoder is deliberately the format's own tool and not the
    -- decoder's library: nova-cache:bzip2 decodes only, so a
    -- self-produced fixture could not catch the two disagreeing.
    bzip2FixtureB64 =
      "QlpoOTFBWSZTWTop7coAAf/RgAAQQAInJddwIACQKZMTIMjAqqBkDaJtTgCQKgZA5AyBAFwNwMAeAYAgCQLgXA+AoBUCQIAkCAJAUAgCgH4u5IpwoSB0U9uU" :: Text
    -- A NAR every platform materializes identically (no executable
    -- bit, no separator-bearing symlink target), and the bzip2 CLI's
    -- compression of exactly these bytes.
    bzip2NarFixture =
      NAR.serialise
        (NAR.NarDirectory [("greeting", NAR.NarRegular False "nova-nix bzip2 fixture\n")])
    bzip2NarFixtureB64 =
      "QlpoOTFBWSZTWa3VDM4AAFJ5gG7yAIBAYjAAP+ffcCAAlIaTJM1PUnqD1DJpoHo01BkkA9I0AAAAtARwcfWQAq1WLMjpmBpVKUAJM6EA8IDQEABOzcRgdDpvigJ6ZZa760fpxZtj+ts6GDiuqt/B6UuthWIrabWmZTkFlI46C8MmbMoVmMYwEYRUCYQW/F3JFOFCQrdUMzg=" :: Text

-- ---------------------------------------------------------------------------
-- Tests: Push (pure narinfo construction + closure computation)
-- ---------------------------------------------------------------------------

-- | A substituted tree is held to the content address its narinfo
-- states, as upstream's store holds a path it adds: hashed as the
-- address's method reads it, its NAR or the bytes of the one file a flat
-- or text address names, modulo the path's hash part, and refused in
-- upstream's words when that differs.
testStatedContentAddress :: IO [Bool]
testStatedContentAddress = do
  putStrLn "substituter/stated-content-address"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-stated-ca"
      dir = StoreDir root
      hashPart = T.replicate 32 "c"
      sp = StorePath hashPart "addressed"
      dest = storePathToFilePath dir sp
      digestOf algo bytes = fromMaybe BS.empty (rawHashWithAlgo algo bytes)
      spelled prefix algo digest = prefix <> algo <> ":" <> Nix32.encode digest
      directory = NAR.NarDirectory [("f", NAR.NarRegular False "contents")]
      holdingHashPart = "before " <> TE.encodeUtf8 hashPart <> " after"
      -- Each tree checked against each address, the tree written fresh.
      checked tree address = do
        forceRemoveIfExists root
        createDirectoryIfMissing True root
        sensitivity <- probeCaseSensitivity root
        written <- unpackNarEntry sensitivity dest tree
        result <- either (pure . Left . ("unpack: " <>)) (const (Subst.checkStatedAddress (volumeCaseHack sensitivity) dir sp dest address)) written
        forceRemoveIfExists root
        pure result
      holds label tree address = runTestM label $ assertEqual label (Right (either (const Nothing) Just (parseContentAddress address))) <$> checked tree (Just address)
      mismatch label tree address = runTestM label $ do
        result <- checked tree (Just address)
        pure $ case result of
          Left err
            | ("ca hash mismatch importing path '" <> storePathToText dir sp <> "';\n  specified: ") `T.isPrefixOf` err -> Pass
          other -> Fail ("expected upstream's mismatch, got: " <> T.pack (show other))
      chunkings :: [Int] -> BS.ByteString -> [BS.ByteString]
      chunkings sizes bytes = case sizes of
        _ | BS.null bytes -> []
        size : rest -> BS.take size bytes : chunkings (rest <> [size]) (BS.drop size bytes)
        [] -> [bytes]
      moduloDigest modulus chunks = (\start -> moduloHashFinalize (foldl' moduloHashUpdate start chunks)) <$> moduloHashInit "sha256" modulus
  sequence
    [ runTestM "a narinfo with no content address holds the tree to its NarHash alone" $
        assertEqual "none" (Right Nothing) <$> checked directory Nothing,
      holds "a tree whose NAR has the recursive address stated is held" directory (spelled "fixed:r:" "sha256" (digestOf "sha256" (NAR.serialise directory))),
      holds "an address in another algorithm is read in that one" directory (spelled "fixed:r:" "sha1" (digestOf "sha1" (NAR.serialise directory))),
      mismatch "a tree whose NAR has another digest is refused in upstream's words" directory (spelled "fixed:r:" "sha256" (digestOf "sha256" "something else")),
      holds "a flat address is of the file's bytes" (NAR.NarRegular False "contents") (spelled "fixed:" "sha256" (digestOf "sha256" "contents")),
      holds "a text address is of the file's bytes" (NAR.NarRegular False "contents") (spelled "text:" "sha256" (digestOf "sha256" "contents")),
      runTestM "a flat address names a regular file, and a directory is refused" $ do
        result <- checked directory (Just (spelled "fixed:" "sha256" (digestOf "sha256" "contents")))
        pure (either (const Pass) (const (Fail "a directory was held to a flat address")) result),
      -- Each occurrence of the hash part is hashed as zeros, and its
      -- offset follows the bytes as |OFFSET.
      holds
        "the tree is hashed modulo the path's hash part"
        (NAR.NarRegular False holdingHashPart)
        (spelled "fixed:" "sha256" (digestOf "sha256" ("before " <> BS.replicate 32 0 <> " after" <> "|7"))),
      mismatch "the hash part is not hashed as itself" (NAR.NarRegular False holdingHashPart) (spelled "fixed:" "sha256" (digestOf "sha256" holdingHashPart)),
      runTest "a stream without the hash part hashes as it is" $
        assertEqual "plain" (Just (digestOf "sha256" "abc def")) (moduloDigest "xyz" ["abc ", "def"]),
      runTestM "a digest modulo a hash part is the same however the stream is split" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll ((,) <$> QC.listOf (QC.elements "abc") <*> QC.listOf1 (QC.choose (1, 5))) $ \(text, sizes) ->
              let bytes = TE.encodeUtf8 (T.pack text)
               in moduloDigest "abc" (chunkings sizes bytes) QC.=== moduloDigest "abc" [bytes]
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
    ]

-- | The case sensitivity of the suite's temp directory, so a test
-- materializing a NAR there keys sibling names the way a store on that
-- volume would.
tempCaseSensitivity :: IO CaseSensitivity
tempCaseSensitivity = getTemporaryDirectory >>= probeCaseSensitivity

-- ---------------------------------------------------------------------------
-- Tests: NAR and hash known-answer vectors
-- ---------------------------------------------------------------------------

-- | An offer with the URL of the cache whose substitute it carries, the
-- part of a substitute a test can compare.
offerCache :: Realise.Offer Subst.Substitute -> Realise.Offer Text
offerCache offer = case offer of
  Realise.Offered substitute references -> Realise.Offered (Subst.ccUrl (Subst.substituteCache substitute)) references
  Realise.NotOffered -> Realise.NotOffered
  Realise.QueryFailed failure -> Realise.QueryFailed failure

-- | What substituting one path came to: what the store logged, how the
-- fetch ended, whether the path is valid after, whether its tree is on
-- disk, and the content address the store records for it, if it
-- records the path.
data Substituted = Substituted
  { subLogged :: [(Level, Text)],
    subOutcome :: Realise.FetchOutcome,
    subValid :: Bool,
    subOnDisk :: Bool,
    subRecorded :: Maybe (Maybe ContentAddress)
  }
  deriving (Eq, Show)

-- | The substituter's narinfo and NAR requests under the transfer
-- layer's retry policy, against a loopback cache.  The policy's effects
-- are recorded rather than slept, so each case states the requests the
-- cache saw and the backoff the policy chose.
testSubstituterRetry :: IO [Bool]
testSubstituterRetry = do
  putStrLn "substituter/retry"
  case signedNarInfo of
    Left err -> (: []) <$> runTest "substituter retry setup" (Fail (T.pack err))
    Right (publicKey, narInfoText) ->
      let narInfoOk = Send (httpResponse "200 OK" (TE.encodeUtf8 narInfoText))
          narOk = Send (httpResponse "200 OK" nar)
          unavailable = Send (httpResponse "503 Service Unavailable" "")
          unsignedNarInfo = Send (httpResponse "200 OK" (TE.encodeUtf8 (NarInfo.renderNarInfo unsigned)))
          -- The signed narinfo with a Sig line that does not read.
          unreadableSigNarInfo = Send (httpResponse "200 OK" (TE.encodeUtf8 narInfoText <> "Sig: nosig\n"))
          trustingCache base = Subst.CacheConfig base [publicKey] [] Subst.RequireSigs
          -- A cache whose settings take a narinfo unsigned.
          lenientCache base = (trustingCache base) {Subst.ccRequireSigs = Subst.AcceptUnsigned}
          -- A cache serving the fixture's path, whose nix-cache-info is
          -- the reply given, whatever it is asked.
          statingCacheInfo infoReply path earlier
            | path == cacheInfoRequest = infoReply
            | otherwise = route (const narInfoOk) (const narOk) path earlier
          -- The reply of a cache whose nix-cache-info is these bytes.
          cacheInfoIs = Send . httpResponse "200 OK"
          -- What the queries 'asked' makes, given a logger and the retry
          -- effects, give: the offers, the warnings they gave the logger,
          -- and how long their retries slept.  Retries are not logged, so
          -- the warnings are the queries' own.
          recordingQueries asked = do
            logged <- newIORef []
            slept <- newIORef []
            let recording = textLogger (\level message -> atomicModifyIORef' logged (\seen -> (seen ++ [(level, message)], ()))) (const (pure ()))
                effects = RetryEffects {reSleepMs = \ms -> atomicModifyIORef' slept (\seen -> (seen ++ [ms], ())), reDraw = pure . snd, reNow = getCurrentTime, reWarn = const (pure ())}
            offers <- asked recording effects
            (,,) (map offerCache offers) <$> readIORef logged <*> readIORef slept
          -- A run's queries for the fixture's paths, in one run of their own.
          queriedLogging fallback caches paths = recordingQueries $ \recording effects ->
            Subst.runQueries Subst.OpeningsPerRun (traverse (Subst.queryReferencesWith recording defaultTransferPolicy effects fallback caches) paths)
          -- One run for each path, all in the opening scope given.
          queriedInRuns scope fallback caches paths = recordingQueries $ \recording effects ->
            traverse (Subst.runQueries scope . Subst.queryReferencesWith recording defaultTransferPolicy effects fallback caches) paths
          -- 'queriedLogging', the queries made side by side.
          queriedTogether fallback caches paths = recordingQueries $ \recording effects ->
            Subst.runQueries Subst.OpeningsPerRun (map snd <$> Subst.queryEach (Subst.queryReferencesWith recording defaultTransferPolicy effects fallback caches) paths)
          -- More paths than are asked about at once, none of them the
          -- fixture's.
          manyPaths = [StorePath (T.justifyRight 32 '0' (T.pack (show number))) "absent" | number <- [1 .. 4 * connectionsPerHost]]
          -- 'queriedLogging' as a mass query asks.
          massQueried fallback caches paths = recordingQueries $ \recording effects ->
            Subst.runQueries Subst.OpeningsPerRun (traverse (Subst.queryMassQueryWith recording defaultTransferPolicy effects fallback caches) paths)
          forbidding = Map.singleton "allowSubstitutes" ""
          -- Realise a derivation whose one output is the fixture's path,
          -- from the caches given, under the adjusted config, in a store
          -- kept under the temporary directory rather than at /nix/store.
          -- Returns the result and whether the output is the substitute's
          -- tree or the builder's file.
          realiseFrom label = realiseWithEnv label Map.empty
          -- 'realiseFrom' for a derivation with more in its environment.
          realiseWithEnv label extraEnv caches adjust = do
            tmpBase <- getTemporaryDirectory
            let root = tmpBase </> ("nova-nix-test-subst-fallback-" ++ label)
                storeDir = StoreDir (root </> "store")
                drvSP = StorePath (T.replicate 32 "d") "retry.drv"
                (builder, builderArgs)
                  | SI.os == "mingw32" = ("cmd.exe", ["/c", "echo built>%out%"])
                  | otherwise = ("/bin/sh", ["-c", "echo built > $out"])
                drv =
                  Derivation
                    { drvOutputs = [DerivationOutput "out" sp "" ""],
                      drvInputDrvs = Map.empty,
                      drvInputSrcs = [],
                      drvPlatform = currentPlatform,
                      drvBuilder = builder,
                      drvArgs = builderArgs,
                      drvEnv = Map.insert "name" "retry" extraEnv
                    }
                config =
                  adjust
                    (defaultBuildConfig storeDir)
                      { bcCaches = caches,
                        bcTransferPolicy = defaultTransferPolicy {tpDelayMs = 1, tpRateLimitedDelayMs = 1}
                      }
                outPath = storePathToFilePath storeDir sp
            bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
              bracket (openStore testLogger storeDir) closeStore $ \store -> do
                writeDrv store drv drvSP
                result <- buildWithDeps config store drv drvSP
                substituted <- Dir.doesFileExist (outPath </> "data")
                built <- Dir.doesFileExist outPath
                pure (result, substituted, built)
          substitute label narInfoReply narReply =
            withBinaryCache (route narInfoReply narReply) $ \base requests -> do
              tmpBase <- getTemporaryDirectory
              sleeps <- newIORef []
              warnings <- newIORef []
              let root = tmpBase </> ("nova-nix-test-subst-retry-" ++ label)
                  cache = Subst.CacheConfig base [publicKey] [] Subst.RequireSigs
                  effects =
                    RetryEffects
                      { reSleepMs = \ms -> atomicModifyIORef' sleeps (\seen -> (seen ++ [ms], ())),
                        reDraw = pure . snd,
                        reNow = getCurrentTime,
                        reWarn = \msg -> atomicModifyIORef' warnings (\seen -> (seen ++ [msg], ()))
                      }
              bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
                bracket (openStore testLogger (StoreDir root)) closeStore $ \store -> do
                  result <- offeredThenFetched defaultTransferPolicy effects store [cache] sp
                  outcome <- case result of
                    Subst.SubstArrived _ -> Right <$> BS.readFile (storePathToFilePath (stDir store) sp </> "data")
                    other -> pure (Left other)
                  (,,,,) base outcome <$> requests <*> readIORef sleeps <*> readIORef warnings
       in sequence $
            [ runTestM "a reference query believes a signed narinfo for the path" $
                withBinaryCache (route (const narInfoOk) (const narOk)) $ \base _ ->
                  assertEqual "references" (Realise.Offered base [])
                    <$> queryOffer Realise.NoFallback [trustingCache base] sp,
              runTestM "an HTTP cache configured with trailing slashes is asked, and named, without them" $
                withBinaryCache (route (const narInfoOk) (const narOk)) $ \base requests -> do
                  offer <- queryOffer Realise.NoFallback [trustingCache (base <> "//")] sp
                  seen <- requests
                  pure (assertEqual "offer and requests" (Realise.Offered base [], [narInfoPath]) (offer, seen)),
              runTestM "a reference query passes over a narinfo no trusted key signed, with upstream's warning" $
                withBinaryCache (route (const unsignedNarInfo) (const narOk)) $ \base _ -> do
                  logged <- newIORef []
                  let recording = textLogger (\level message -> atomicModifyIORef' logged (\seen -> (seen ++ [(level, message)], ()))) (const (pure ()))
                  offer <- Subst.runQueries Subst.OpeningsPerRun (Subst.queryReferencesWith recording defaultTransferPolicy quietRetry Realise.NoFallback [trustingCache base] sp)
                  said <- readIORef logged
                  pure $
                    assertEqual "references" Realise.NotOffered (offerCache offer)
                      `andThen` assertEqual
                        "warned"
                        [(LevelWarn, "warning: ignoring substitute for '" <> storePathToText defaultStoreDir sp <> "' from '" <> base <> "', as it's not signed by any of the keys in 'trusted-public-keys'")]
                        said,
              runTestM "under require-sigs off a reference query believes an unsigned narinfo" $
                withBinaryCache (route (const unsignedNarInfo) (const narOk)) $ \base _ ->
                  assertEqual "references" (Realise.Offered base [])
                    <$> queryOffer Realise.NoFallback [(trustingCache base) {Subst.ccRequireSigs = Subst.AcceptUnsigned}] sp,
              -- Upstream's query of a narinfo for another path throws that
              -- the path is not valid, which its goal passes over as a
              -- cache without the path, saying nothing.
              runTestM "a reference query passes over a narinfo for another path without a word" $
                withBinaryCache (\_ _ -> narInfoOk) $ \base _ -> do
                  logged <- newIORef []
                  let recording = textLogger (\level message -> atomicModifyIORef' logged (\seen -> (seen ++ [(level, message)], ()))) (const (pure ()))
                  offer <- Subst.runQueries Subst.OpeningsPerRun (Subst.queryReferencesWith recording defaultTransferPolicy quietRetry Realise.NoFallback [trustingCache base] (StorePath (T.replicate 32 "c") "retry"))
                  said <- readIORef logged
                  pure (assertEqual "not offered, nothing said" (Realise.NotOffered, []) (offerCache offer, said)),
              -- Upstream refuses to register a path whose stated content
              -- address does not make it, whether or not anything vouched
              -- for its narinfo.
              runTestM "under require-sigs off a narinfo whose content address makes another path is refused at registration, in upstream's words" $
                substitutedAs "misaddressed-unsigned" lenientCache sp (renderedNarInfo (statingAddress (narAddressIn "sha256"))) $ \_ result ->
                  assertEqual
                    "refused, nothing registered"
                    (Substituted [(LevelError, claimWarning sp), (LevelError, "error: " <> claimRefusal sp)] undelivered False False Nothing)
                    result,
              runTestM "under require-sigs off a narinfo whose content address makes no path is refused at registration, in upstream's words" $
                substitutedAs "no-path-unsigned" lenientCache sp (renderedNarInfo (referencing (statingAddress (narAddressIn "sha1")))) $ \_ result ->
                  assertEqual
                    "refused, nothing registered"
                    (Substituted [(LevelError, "error: " <> T.replace "\n" "\n       " fixedRefusal)] undelivered False False Nothing)
                    result,
              runTestM "a signed narinfo whose content address makes another path is warned of at the query and again at registration, then refused" $
                case signedNarInfoFor (statingAddress (narAddressIn "sha256")) of
                  Left err -> pure (Fail (T.pack err))
                  Right (_, signedText) ->
                    substitutedAs "misaddressed-signed" trustingCache sp (TE.encodeUtf8 signedText) $ \_ result ->
                      assertEqual
                        "refused, nothing registered"
                        (Substituted [(LevelError, claimWarning sp), (LevelError, claimWarning sp), (LevelError, "error: " <> claimRefusal sp)] undelivered False False Nothing)
                        result,
              runTestM "an unsigned narinfo whose content address makes its path is substituted and registered with that address, though signatures are required" $
                case addressedPath of
                  Left err -> pure (Fail (T.pack (show err)))
                  Right target ->
                    let addressed = (statingAddress (narAddressIn "sha256")) {NarInfo.niStorePath = storePathToText defaultStoreDir target}
                     in substitutedAs "addressed-unsigned" trustingCache target (renderedNarInfo addressed) $ \_ result ->
                          assertEqual
                            "registered"
                            (Substituted [] Realise.Fetched True True (Just (either (const Nothing) Just (parseContentAddress (narAddressIn "sha256")))))
                            result,
              -- Upstream decides trust outside the try that makes a failed
              -- narinfo query its cache's, so these end the query under
              -- every fallback, in their own words, which name no cache, and
              -- the caches after are not asked.
              runTestM "a narinfo whose content address makes no path ends a reference query whatever the fallback" $
                withBinaryCache (route (const (Send (httpResponse "200 OK" (renderedNarInfo (referencing (statingAddress (narAddressIn "sha1"))))))) (const narOk)) $ \failing _ ->
                  withBinaryCache (route (const narInfoOk) (const narOk)) $ \working workingRequests -> do
                    offers <- traverse (\fallback -> queryOffer fallback [trustingCache failing, trustingCache working] sp) [Realise.NoFallback, Realise.BuildFromSource]
                    seen <- workingRequests
                    pure (assertEqual "stopped" (replicate 2 (Realise.QueryFailed fixedRefusal), []) (offers, seen)),
              runTestM "a secret key file that holds no key ends a reference query whatever the fallback" $ do
                tmpBase <- getTemporaryDirectory
                let root = tmpBase </> "nova-nix-test-subst-corrupt-key"
                    keyFile = root </> "corrupt-key"
                bracket_ (forceRemoveIfExists root >> createDirectoryIfMissing True root >> BS.writeFile keyFile "not a key\n") (forceRemoveIfExists root) $
                  argumentBytes keyFile >>= \case
                    Nothing -> pure (Fail "the key file's path has no spelling as bytes")
                    Just file ->
                      withBinaryCache (route (const narInfoOk) (const narOk)) $ \failing _ ->
                        withBinaryCache (route (const narInfoOk) (const narOk)) $ \working workingRequests -> do
                          offers <- traverse (\fallback -> queryOffer fallback [(trustingCache failing) {Subst.ccSecretKeyFiles = [file]}, trustingCache working] sp) [Realise.NoFallback, Realise.BuildFromSource]
                          seen <- workingRequests
                          pure (assertEqual "stopped" (replicate 2 (Realise.QueryFailed (keyTraceReport "" "key is corrupt")), []) (offers, seen)),
              runTestM "a trusted public key that does not read ends a reference query whatever the fallback" $
                withBinaryCache (route (const narInfoOk) (const narOk)) $ \failing _ ->
                  withBinaryCache (route (const narInfoOk) (const narOk)) $ \working workingRequests -> do
                    offers <- traverse (\fallback -> queryOffer fallback [(trustingCache failing) {Subst.ccPublicKeys = ["not-a-key"]}, trustingCache working] sp) [Realise.NoFallback, Realise.BuildFromSource]
                    seen <- workingRequests
                    pure (assertEqual "stopped" (replicate 2 (Realise.QueryFailed (keyTraceReport " with raw value 'not-a-key'" "key is corrupt")), []) (offers, seen)),
              -- Upstream's parser refuses a narinfo it cannot read as the
              -- file being corrupt, naming the file.
              runTestM "a narinfo that does not parse ends a query as its file being corrupt, named as upstream names it" $
                withBinaryCache (route (const (Send (httpResponse "200 OK" "not a narinfo\n"))) (const narOk)) $ \base _ -> do
                  offer <- queryOffer Realise.NoFallback [trustingCache base] sp
                  pure $ case offer of
                    Realise.QueryFailed err
                      | ("NAR info file '" <> hash <> ".narinfo' is corrupt: ") `T.isPrefixOf` err -> Pass
                    other -> Fail ("expected the narinfo's file named as corrupt, got: " <> T.pack (show other)),
              runTestM "a narinfo past its ceiling ends a query, naming its file" $
                withBinaryCache (route (const (Send (httpResponse "200 OK" (BS.replicate (Subst.maxNarInfoBody + 1) 0x61)))) (const narOk)) $ \base _ ->
                  assertEqual "refused" (Realise.QueryFailed ("NAR info file '" <> hash <> ".narinfo' exceeds " <> T.pack (show Subst.maxNarInfoBody) <> " bytes"))
                    <$> queryOffer Realise.NoFallback [trustingCache base] sp,
              -- Upstream's parser reads a narinfo's store path as its store
              -- reads a full path, and each reference as a store path's base
              -- name, and refuses one that does not read in the words of
              -- that refusal alone, which name no file.
              runTestM "a narinfo whose store path does not read ends a query in upstream's words for the path" $ do
                let servingPath path = Send (httpResponse "200 OK" (TE.encodeUtf8 (NarInfo.renderNarInfo unsigned {NarInfo.niStorePath = path})))
                    queried path = withBinaryCache (route (const (servingPath path)) (const narOk)) $ \base _ -> queryOffer Realise.NoFallback [lenientCache base] sp
                tooShort <- queried "/nix/store/zzz"
                elsewhere <- queried ("/srv/store/" <> hash <> "-retry")
                pure $
                  assertEqual "too short" (Realise.QueryFailed "'zzz' is too short to be a valid store path basename") tooShort
                    `andThen` assertEqual "not in the store" (Realise.QueryFailed ("path \"/srv/store/" <> hash <> "-retry\" is not in the Nix store")) elsewhere,
              runTestM "a narinfo with a reference that does not read ends a query in upstream's words for the reference" $
                withBinaryCache (route (const (Send (httpResponse "200 OK" (TE.encodeUtf8 (NarInfo.renderNarInfo unsigned {NarInfo.niReferences = ["../escape"]}))))) (const narOk)) $ \base _ ->
                  assertEqual "refused" (Realise.QueryFailed "'../escape' is too short to be a valid store path basename")
                    <$> queryOffer Realise.NoFallback [lenientCache base] sp,
              -- Upstream's local binary cache store reads a narinfo whole: a
              -- file it cannot open is refused with its path and the reason,
              -- and a directory, which a Unix host opens, as the read of it
              -- that fails.
              runTestM "a file:// cache whose narinfo is a directory, or cannot be opened, ends a query in upstream's words" $
                if SI.os == "mingw32"
                  then pure Pass
                  else do
                    tmpBase <- getTemporaryDirectory
                    let root = tmpBase </> "nova-nix-test-subst-file-narinfo"
                        narInfoFile = root </> T.unpack (hash <> ".narinfo")
                        queried = queryOffer Realise.NoFallback [lenientCache ("file://" <> T.pack root)] sp
                    bracket_ (forceRemoveIfExists root >> createDirectoryIfMissing True root) (forceRemoveIfExists root) $ do
                      createDirectoryIfMissing True narInfoFile
                      directory <- queried
                      removeDirectoryRecursive narInfoFile
                      BS.writeFile narInfoFile (TE.encodeUtf8 (NarInfo.renderNarInfo unsigned))
                      bracket_ (Dir.setPermissions narInfoFile Dir.emptyPermissions) (Dir.setPermissions narInfoFile (Dir.setOwnerReadable True (Dir.setOwnerWritable True Dir.emptyPermissions))) $ do
                        -- Root reads the file whatever its mode, so there the
                        -- refusal is not tried.
                        readable <- try (BS.readFile narInfoFile) :: IO (Either IOException BS.ByteString)
                        denied <- either (const (Just <$> queried)) (const (pure Nothing)) readable
                        pure $
                          assertEqual "directory" (Realise.QueryFailed "read of 65536 bytes: Is a directory") directory
                            `andThen` maybe Pass (assertEqual "denied" (Realise.QueryFailed ("opening file \"" <> T.pack narInfoFile <> "\": Permission denied"))) denied,
              -- Linux opens a process's memory as a file whose read at its
              -- start fails, as nothing is mapped at address 0.
              runTestM "on Linux a file:// cache whose narinfo's read fails ends a query with upstream's failed read" $
                if SI.os /= "linux"
                  then pure Pass
                  else do
                    tmpBase <- getTemporaryDirectory
                    let root = tmpBase </> "nova-nix-test-subst-file-narinfo-read"
                    bracket_ (forceRemoveIfExists root >> createDirectoryIfMissing True root) (forceRemoveIfExists root) $ do
                      Dir.createFileLink "/proc/self/mem" (root </> T.unpack (hash <> ".narinfo"))
                      assertEqual "refused" (Realise.QueryFailed "read of 65536 bytes: Input/output error")
                        <$> queryOffer Realise.NoFallback [lenientCache ("file://" <> T.pack root)] sp,
              -- Upstream's narinfo parser refuses a Sig line that does not
              -- read as a signature (NarInfo::NarInfo in nar-info.cc at
              -- 2.36.0), which fails the query of that cache, as any failed
              -- query does.
              runTestM "a narinfo with a Sig line that does not read is a failed query: the next cache is asked, and alone it ends the query" $
                withBinaryCache (route (const unreadableSigNarInfo) (const narOk)) $ \failing _ ->
                  withBinaryCache (route (const narInfoOk) (const narOk)) $ \working _ -> do
                    offers <- traverse (\fallback -> queryOffer fallback [trustingCache failing, trustingCache working] sp) [Realise.NoFallback, Realise.BuildFromSource]
                    alone <- queryOffer Realise.NoFallback [trustingCache failing] sp
                    pure $
                      assertEqual "offered by the next" (replicate 2 (Realise.Offered working [])) offers
                        `andThen` assertEqual "alone" (Realise.QueryFailed "signature is corrupt") alone,
              runTestM "under fallback a narinfo whose content address makes no path stops the build instead of building" $
                withBinaryCache (route (const (Send (httpResponse "200 OK" (renderedNarInfo (referencing (statingAddress (narAddressIn "sha1"))))))) (const narOk)) $ \base _ -> do
                  (result, substituted, built) <- realiseFrom "no-path-fallback" [trustingCache base] (\config -> config {bcFallback = Realise.BuildFromSource})
                  pure (assertEqual "stopped" (failedText fixedRefusal 1, False, False) (result, substituted, built)),
              -- Upstream logs a failed narinfo query as it asks its next
              -- substituter, and throws only the failure of the last one it
              -- asks, unless fallback is set (PathSubstitutionGoal::init in
              -- build/substitution-goal.cc at 2.34.9 and 2.36.0).
              runTestM "with fallback off a reference query reports a failing cache and asks the next, which offers the path" $
                withBinaryCache (route (const unavailable) (const narOk)) $ \failing _ ->
                  withBinaryCache (route (const narInfoOk) (const narOk)) $ \working _ -> do
                    logged <- newIORef []
                    let recording = textLogger (\level message -> atomicModifyIORef' logged (\seen -> (seen ++ [(level, message)], ()))) (const (pure ()))
                    offer <- Subst.runQueries Subst.OpeningsPerRun (Subst.queryReferencesWith recording defaultTransferPolicy quietRetry Realise.NoFallback [trustingCache failing, trustingCache working] sp)
                    said <- readIORef logged
                    pure $
                      assertEqual "offered by the next" (Realise.Offered working []) (offerCache offer)
                        `andThen` assertEqual "reported" [(LevelError, "error: " <> unavailableFailure failing)] said,
              runTestM "with fallback off the failure of the last cache asked ends a reference query, and one before a cache that lacks the path does not" $
                withBinaryCache (route (const unavailable) (const narOk)) $ \failing _ ->
                  withBinaryCache (\_ _ -> Send (httpResponse "404 Not Found" "")) $ \lacking _ -> do
                    failingLast <- queryOffer Realise.NoFallback [trustingCache lacking, trustingCache failing] sp
                    failingFirst <- queryOffer Realise.NoFallback [trustingCache failing, trustingCache lacking] sp
                    pure $
                      assertEqual "last" (Realise.QueryFailed (unavailableFailure failing)) failingLast
                        `andThen` assertEqual "first" Realise.NotOffered failingFirst,
              runTestM "a reference query stops at the first cache that offers the path" $
                withBinaryCache (route (const narInfoOk) (const narOk)) $ \first _ ->
                  withBinaryCache (route (const narInfoOk) (const narOk)) $ \later laterRequests -> do
                    offer <- queryOffer Realise.NoFallback [trustingCache first, trustingCache later] sp
                    seen <- laterRequests
                    pure (assertEqual "offered by the first" (Realise.Offered first [], []) (offer, seen)),
              runTestM "a reference query that no cache answers offers nothing, asking each cache once" $
                withBinaryCache (\_ _ -> Send (httpResponse "404 Not Found" "")) $ \first firstRequests ->
                  withBinaryCache (\_ _ -> Send (httpResponse "404 Not Found" "")) $ \later laterRequests -> do
                    offer <- queryOffer Realise.NoFallback [trustingCache first, trustingCache later] sp
                    seen <- (,) <$> firstRequests <*> laterRequests
                    pure (assertEqual "not offered" (Realise.NotOffered, ([narInfoPath], [narInfoPath])) (offer, seen)),
              runTestM "under fallback a reference query falls through a failing cache to the next" $
                withBinaryCache (route (const unavailable) (const narOk)) $ \failing _ ->
                  withBinaryCache (route (const narInfoOk) (const narOk)) $ \working _ ->
                    assertEqual "references" (Realise.Offered working [])
                      <$> queryOffer Realise.BuildFromSource [trustingCache failing, trustingCache working] sp,
              -- The whole realisation, against upstream's outcomes: a cache
              -- that fails, with none after it, stops the build unless
              -- fallback is on, and one that lacks the path or offers an
              -- untrusted narinfo does not.
              -- The .drv is named under the logical store directory, as
              -- upstream's printStorePath names it, though the store's files
              -- are kept elsewhere.
              runTestM "a NAR that fails after its retries stops the build and names --fallback" $
                withBinaryCache (route (const narInfoOk) (const unavailable)) $ \base _ -> do
                  (result, substituted, built) <- realiseFrom "nar-down" [trustingCache base] id
                  pure
                    ( assertEqual
                        "stopped"
                        ( failedText
                            ( "some substitutes for the outputs of derivation '/nix/store/"
                                <> T.replicate 32 "d"
                                <> "-retry.drv' failed (usually happens due to networking issues); try '--fallback' to build derivation from source"
                            )
                            1,
                          False,
                          False
                        )
                        (result, substituted, built)
                    ),
              runTestM "under fallback a NAR that fails builds from source instead" $
                withBinaryCache (route (const narInfoOk) (const unavailable)) $ \base _ -> do
                  (result, substituted, built) <- realiseFrom "nar-down-fallback" [trustingCache base] (\config -> config {bcFallback = Realise.BuildFromSource})
                  pure (assertEqual "built" (BuildSuccess sp, False, True) (result, substituted, built)),
              -- 'bcSubstitutes' reaches the decision: the cache serves the
              -- output whole, and is asked for nothing.
              runTestM "a derivation that forbids substitutes builds beside a cache that serves its output" $
                withBinaryCache (route (const narInfoOk) (const narOk)) $ \base requests -> do
                  (result, substituted, built) <- realiseWithEnv "forbidden" forbidding [trustingCache base] id
                  seen <- requests
                  pure (assertEqual "built" (BuildSuccess sp, False, True, []) (result, substituted, built, seen)),
              runTestM "under always-allow-substitutes the same derivation is substituted" $
                withBinaryCache (route (const narInfoOk) (const narOk)) $ \base _ -> do
                  (result, substituted, built) <-
                    realiseWithEnv "forbidden-always" forbidding [trustingCache base] (\config -> config {bcSubstitutes = Realise.AlwaysAllowSubstitutes})
                  pure (assertEqual "substituted" (BuildSuccess sp, True, False) (result, substituted, built)),
              runTestM "a narinfo the cache lacks builds, with no flag" $
                withBinaryCache (\_ _ -> Send (httpResponse "404 Not Found" "")) $ \base requests -> do
                  (result, substituted, built) <- realiseFrom "narinfo-404" [trustingCache base] id
                  seen <- requests
                  pure (assertEqual "built" (BuildSuccess sp, False, True, [narInfoPath]) (result, substituted, built, seen)),
              runTestM "a narinfo that fails after its retries stops the build with the failure" $
                withBinaryCache (route (const unavailable) (const narOk)) $ \base requests -> do
                  (result, substituted, built) <- realiseFrom "narinfo-down" [trustingCache base] id
                  seen <- requests
                  pure
                    ( assertEqual
                        "stopped"
                        (failedText ("unable to download '" <> base <> "/" <> hash <> ".narinfo': HTTP error 503") 1, False, False, replicate 5 narInfoPath)
                        (result, substituted, built, seen)
                    ),
              runTestM "under fallback a narinfo that fails builds from source instead" $
                withBinaryCache (route (const unavailable) (const narOk)) $ \base _ -> do
                  (result, substituted, built) <- realiseFrom "narinfo-down-fallback" [trustingCache base] (\config -> config {bcFallback = Realise.BuildFromSource})
                  pure (assertEqual "built" (BuildSuccess sp, False, True) (result, substituted, built)),
              runTestM "an unsigned narinfo is passed over for the next cache" $
                withBinaryCache (route (const unsignedNarInfo) (const narOk)) $ \untrusted untrustedRequests ->
                  withBinaryCache (route (const narInfoOk) (const narOk)) $ \trusted _ -> do
                    (result, substituted, built) <- realiseFrom "unsigned-then-signed" [trustingCache untrusted, trustingCache trusted] id
                    seen <- untrustedRequests
                    pure (assertEqual "substituted" (BuildSuccess sp, True, False, False) (result, substituted, built, narPath `elem` seen)),
              runTestM "a narinfo with a Sig line that does not read in the first cache is passed over, and the path substitutes from the second" $
                withBinaryCache (route (const unreadableSigNarInfo) (const narOk)) $ \unreadable unreadableRequests ->
                  withBinaryCache (route (const narInfoOk) (const narOk)) $ \trusted _ -> do
                    (result, substituted, built) <- realiseFrom "unreadable-sig-then-signed" [trustingCache unreadable, trustingCache trusted] id
                    seen <- unreadableRequests
                    pure (assertEqual "substituted" (BuildSuccess sp, True, False, False) (result, substituted, built, narPath `elem` seen)),
              runTestM "an unsigned narinfo alone builds, with no flag" $
                withBinaryCache (route (const unsignedNarInfo) (const narOk)) $ \base requests -> do
                  (result, substituted, built) <- realiseFrom "unsigned" [trustingCache base] id
                  seen <- requests
                  pure (assertEqual "built" (BuildSuccess sp, False, True, False) (result, substituted, built, narPath `elem` seen)),
              runTestM "a narinfo that fails once with a 503 is fetched on the retry" $ do
                (base, outcome, seen, sleeps, warnings) <-
                  substitute "narinfo-503" (\earlier -> if earlier == 0 then unavailable else narInfoOk) (const narOk)
                pure
                  ( assertEqual
                      "substituted after one retry"
                      (Right payload, [narInfoPath, narInfoPath, narPath], [5000], ["unable to download '" <> base <> "/" <> hash <> ".narinfo': HTTP error 503; retrying in 5000 ms (attempt 1/5)"])
                      (outcome, seen, sleeps, warnings)
                  ),
              -- A 503 asks for a slower pace, so each wait is drawn up to the
              -- rate-limited delay, doubled for each retry.
              runTestM "a narinfo that keeps failing spends upstream's five attempts and doubling delay" $ do
                (_, outcome, seen, sleeps, _) <- substitute "narinfo-down" (const unavailable) (const narOk)
                pure $ case outcome of
                  Left (Subst.SubstError _) -> assertEqual "attempts" (replicate 5 narInfoPath, [5000, 10000, 20000, 40000]) (seen, sleeps)
                  other -> Fail ("expected a substitution error, got: " <> T.pack (show other)),
              runTestM "a NAR download answering 501 stops after one request and names the NAR's URL" $ do
                (base, outcome, seen, sleeps, _) <-
                  substitute "nar-501" (const narInfoOk) (const (Send (httpResponse "501 Not Implemented" "")))
                pure $ case outcome of
                  Left (Subst.SubstError err)
                    | ("unable to download '" <> base <> "/") `T.isPrefixOf` err && "HTTP error 501" `T.isInfixOf` err -> assertEqual "one request" ([narInfoPath, narPath], []) (seen, sleeps)
                  other -> Fail ("expected an HTTP 501 substitution error, got: " <> T.pack (show other)),
              -- A failed answer's headers and body reach the retry: a 503's
              -- Retry-After is the floor of a wait drawn up to it and the
              -- rate-limited delay together, and a 400 carrying an S3 error
              -- code a retry can outlive is retried at the plain delay.
              runTestM "a narinfo that answers 503 with a Retry-After waits for it and the rate-limited delay" $ do
                (base, outcome, seen, sleeps, warnings) <-
                  substitute "narinfo-retry-after" (\earlier -> if earlier == 0 then Send (httpResponseWith "503 Service Unavailable" [("Retry-After", "7")] "") else narInfoOk) (const narOk)
                pure
                  ( assertEqual
                      "substituted after one retry"
                      (Right payload, [narInfoPath, narInfoPath, narPath], [12000], ["unable to download '" <> base <> "/" <> hash <> ".narinfo': HTTP error 503; retrying in 12000 ms (attempt 1/5)"])
                      (outcome, seen, sleeps, warnings)
                  ),
              runTestM "a narinfo that answers 400 with an S3 SlowDown document is retried" $ do
                let slowDown = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<Error><Code>SlowDown</Code><Message>Please reduce your request rate.</Message></Error>"
                (_, outcome, seen, sleeps, _) <-
                  substitute "narinfo-slowdown" (\earlier -> if earlier == 0 then Send (httpResponse "400 Bad Request" slowDown) else narInfoOk) (const narOk)
                pure (assertEqual "substituted after one retry" (Right payload, [narInfoPath, narInfoPath, narPath], [100]) (outcome, seen, sleeps)),
              -- An error body is read only as far as maxErrorBody, so an S3
              -- code past it is not seen, and the 400 is the client error
              -- its status says.
              runTestM "an S3 error document past the error body's cap is not read, and the status alone decides" $ do
                let slowDown = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<Error><Code>SlowDown</Code></Error>"
                    padded = BS.replicate (maxErrorBody + 1) 0x20 <> slowDown
                (_, _, seen, sleeps, _) <-
                  substitute "narinfo-error-cap" (const (Send (httpResponse "400 Bad Request" padded))) (const narOk)
                pure (assertEqual "one request, no retry" ([narInfoPath], []) (seen, sleeps)),
              -- A failed answer whose body is cut short is classified by
              -- its status and what of its body arrived, as upstream's
              -- error sink holds that and its classification passes over
              -- a partial file: a 404 is the narinfo's absence, and an S3
              -- code that arrived is read.
              runTestM "a narinfo that answers 404 with a body cut short is absent, with no retry" $ do
                let cut = "HTTP/1.1 404 Not Found\r\nContent-Length: 64\r\nConnection: close\r\n\r\nnot fou"
                (_, outcome, seen, sleeps, warnings) <- substitute "narinfo-404-cut" (const (Send cut)) (const narOk)
                pure (assertEqual "absent after one request" (Left Subst.SubstNotFound, [narInfoPath], [], []) (outcome, seen, sleeps, warnings)),
              -- A body that cannot be decoded fails the transfer whatever
              -- the status, as upstream decides CURLE_BAD_CONTENT_ENCODING
              -- by its curl code before the status: a 404 so answered is
              -- not the narinfo's absence.
              runTestM "a narinfo that answers 404 with a gzip body that cannot be decoded fails, with no retry" $ do
                let undecodable = "HTTP/1.1 404 Not Found\r\nContent-Encoding: gzip\r\nContent-Length: 8\r\nConnection: close\r\n\r\nnot gzip"
                (_, outcome, seen, sleeps, warnings) <- substitute "narinfo-404-undecodable" (const (Send undecodable)) (const narOk)
                pure $ case outcome of
                  Left (Subst.SubstError _) -> assertEqual "one request, no retry" ([narInfoPath], [], []) (seen, sleeps, warnings)
                  other -> Fail ("expected a substitution error, got: " <> T.pack (show other)),
              runTestM "an S3 error code in a body cut short is read" $ do
                let slowDown = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<Error><Code>SlowDown</Code>"
                    cut = "HTTP/1.1 400 Bad Request\r\nContent-Length: " <> TE.encodeUtf8 (T.pack (show (BS.length slowDown + 64))) <> "\r\nConnection: close\r\n\r\n" <> slowDown
                (base, outcome, seen, sleeps, warnings) <-
                  substitute "narinfo-slowdown-cut" (\earlier -> if earlier == 0 then Send cut else narInfoOk) (const narOk)
                pure
                  ( assertEqual
                      "substituted after one retry"
                      (Right payload, [narInfoPath, narInfoPath, narPath], [100], ["unable to download '" <> base <> "/" <> hash <> ".narinfo': HTTP error 400\n\nresponse body:\n\n" <> TE.decodeUtf8 slowDown <> "; retrying in 100 ms (attempt 1/5)"])
                      (outcome, seen, sleeps, warnings)
                  ),
              -- Upstream refuses a body whose content encoding cannot be
              -- decoded (CURLE_BAD_CONTENT_ENCODING) without a retry.
              runTestM "a NAR whose content encoding cannot be decoded stops after one request" $ do
                (_, outcome, seen, sleeps, _) <-
                  substitute "nar-bad-encoding" (const narInfoOk) (const (Send (httpResponseWith "200 OK" [("Content-Encoding", "gzip")] "not gzip at all")))
                pure $ case outcome of
                  Left (Subst.SubstError _) -> assertEqual "one request" ([narInfoPath, narPath], []) (seen, sleeps)
                  other -> Fail ("expected a substitution error, got: " <> T.pack (show other)),
              -- One attempt follows the client's redirect limit, then stops.
              runTestM "a NAR redirect loop stops after one attempt" $ do
                (_, outcome, seen, sleeps, _) <-
                  substitute "nar-redirect" (const narInfoOk) (const (Send "HTTP/1.1 302 Found\r\nLocation: /nar/retry.nar\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"))
                pure $ case outcome of
                  Left (Subst.SubstError err)
                    | "too many redirects" `T.isInfixOf` err ->
                        assertEqual "one attempt" (narInfoPath : replicate (HTTP.redirectCount HTTP.defaultRequest + 1) narPath, []) (seen, sleeps)
                  other -> Fail ("expected a redirect-loop substitution error, got: " <> T.pack (show other)),
              runTestM "a torn NAR transfer is retried from its first byte" $ do
                let torn = "HTTP/1.1 200 OK\r\nContent-Length: " <> TE.encodeUtf8 (T.pack (show (BS.length nar))) <> "\r\nConnection: close\r\n\r\n" <> BS.take 10 nar
                (base, outcome, seen, sleeps, warnings) <-
                  substitute "nar-torn" (const narInfoOk) (\earlier -> if earlier == 0 then Send torn else narOk)
                let warnedTorn = case warnings of
                      [warning] -> ("unable to download '" <> base <> "/nar/retry.nar': ResponseBodyTooShort") `T.isPrefixOf` warning
                      _ -> False
                pure $
                  if warnedTorn
                    then assertEqual "substituted after one retry" (Right payload, [narInfoPath, narPath, narPath], [100]) (outcome, seen, sleeps)
                    else Fail ("unexpected warnings: " <> T.pack (show warnings)),
              -- A cache that names a NAR by its NarHash, as cache.nixos.org
              -- names its zstd NARs, serves one file for every path with
              -- that NAR, and an upload that compresses the NAR again
              -- replaces it, so an earlier narinfo's FileSize and FileHash
              -- describe bytes the cache no longer serves.  The signed
              -- NarHash and NarSize still describe the NAR in the file.
              runTestM "a NAR longer than its narinfo's FileSize, under a FileHash of other bytes, is substituted" $
                case signedNarInfoFor staleFileFields of
                  Left err -> pure (Fail (T.pack err))
                  Right (_, staleText) -> do
                    (_, outcome, seen, sleeps, _) <-
                      substitute "stale-file-fields" (const (Send (httpResponse "200 OK" (TE.encodeUtf8 staleText)))) (const narOk)
                    pure (assertEqual "substituted" (Right payload, [narInfoPath, narPath], []) (outcome, seen, sleeps)),
              -- The signed NarSize bounds the body.  This body is the start
              -- of a NAR whose one file runs past the ceiling, so the parser
              -- is still reading when the cap stops the transfer, and a body
              -- past its signed ceiling is never asked for again.
              runTestM "a NAR body one byte past its signed ceiling fails after one request" $ do
                let ceilingBytes = Subst.compressedBodyCeiling (NarInfo.niNarSize unsigned)
                    pastCeiling = BS.take (fromInteger ceilingBytes + 1) (NAR.serialise (NAR.NarRegular False (BS.replicate (fromInteger ceilingBytes) 0x78)))
                (_, outcome, seen, sleeps, _) <-
                  substitute "past-ceiling" (const narInfoOk) (const (Send (httpResponse "200 OK" pastCeiling)))
                pure $
                  assertEqual "body" (fromInteger ceilingBytes + 1) (BS.length pastCeiling)
                    `andThen` assertEqual
                      "stopped"
                      (Left (Subst.SubstError ("NAR body exceeds its download ceiling (" <> T.pack (show ceilingBytes) <> " bytes)")), [narInfoPath, narPath], [])
                      (outcome, seen, sleeps),
              -- Upstream refuses a symlink target that is empty or holds NUL
              -- as a bad archive, and a cache would serve the same bytes
              -- again, so the NAR is asked for once.  The narinfo describes
              -- the archive served, as a cache's own would.
              runTestM "a NAR holding a symlink whose target is empty or holds NUL fails after one request, in upstream's words" $
                let refusedTarget (label, target) =
                      let linked = NAR.serialise (NAR.NarDirectory [("data", NAR.NarRegular False payload), ("link", NAR.NarSymlink target)])
                          described = unsigned {NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes linked), NarInfo.niNarSize = fromIntegral (BS.length linked)}
                       in case signedNarInfoFor described of
                            Left err -> pure (Fail (T.pack err))
                            Right (_, linkedText) -> do
                              (_, outcome, seen, sleeps, _) <-
                                substitute label (const (Send (httpResponse "200 OK" (TE.encodeUtf8 linkedText)))) (const (Send (httpResponse "200 OK" linked)))
                              pure (assertEqual "stopped" (Left (Subst.SubstError "bad archive: NAR contains invalid symlink target"), [narInfoPath, narPath], []) (outcome, seen, sleeps))
                 in foldr andThen Pass <$> traverse refusedTarget [("empty-link", ""), ("nul-link", "a\NULb")]
            ]
              -- Upstream's NotFound and Forbidden: a binary cache store
              -- reads both as the file not being in that cache.  It reads
              -- Unauthorized as a failure, which is never retried.
              ++ [ runTestM ("a narinfo answered " <> status <> " is a miss, not retried") $ do
                     (_, outcome, seen, sleeps, _) <-
                       substitute ("narinfo-" ++ statusCode status) (const (Send (httpResponse (TE.encodeUtf8 status) ""))) (const narOk)
                     pure (assertEqual "miss" (Left Subst.SubstNotFound, [narInfoPath], []) (outcome, seen, sleeps))
                 | status <- notInCache
                 ]
              -- A NAR the narinfo named and the cache no longer holds is
              -- upstream's SubstituteGone: one request, never retried, and
              -- a miss rather than a failed substitute.
              ++ [ runTestM ("a NAR answered " <> status <> " is a miss after one request") $ do
                     (_, outcome, seen, sleeps, _) <-
                       substitute ("nar-" ++ statusCode status) (const narInfoOk) (const (Send (httpResponse (TE.encodeUtf8 status) "")))
                     pure (assertEqual "gone" (Left Subst.SubstNotFound, [narInfoPath, narPath], []) (outcome, seen, sleeps))
                 | status <- notInCache
                 ]
              ++ [ runTestM ("a narinfo answered " <> status <> " fails the query after one request, not retried") $ do
                     (base, outcome, seen, sleeps, _) <-
                       substitute ("narinfo-" ++ statusCode status) (const (Send (httpResponse (TE.encodeUtf8 status) ""))) (const narOk)
                     pure
                       ( assertEqual
                           "failure"
                           (Left (Subst.SubstError ("unable to download '" <> base <> "/" <> hash <> ".narinfo': HTTP error " <> T.take 3 status)), [narInfoPath], [])
                           (outcome, seen, sleeps)
                       )
                 | status <- unauthorized
                 ]
              ++ [ runTestM ("a NAR answered " <> status <> " fails the substitute after one request, not retried") $ do
                     (base, outcome, seen, sleeps, _) <-
                       substitute ("nar-" ++ statusCode status) (const narInfoOk) (const (Send (httpResponse (TE.encodeUtf8 status) "")))
                     pure
                       ( assertEqual
                           "failure"
                           (Left (Subst.SubstError ("unable to download '" <> base <> "/nar/retry.nar': HTTP error " <> T.take 3 status)), [narInfoPath, narPath], [])
                           (outcome, seen, sleeps)
                       )
                 | status <- unauthorized
                 ]
              -- Upstream opens an HTTP cache by fetching its nix-cache-info,
              -- and drops, with a warning, one it cannot open.
              ++ [ runTestM "HTTP caches are asked in the order of the Priority each states" $
                     withHttpServer (statingCacheInfo (cacheInfoIs (cacheInfoStating 50))) $ \later laterRequests _ ->
                       withHttpServer (statingCacheInfo (cacheInfoIs (cacheInfoStating 40))) $ \sooner soonerRequests _ -> do
                         (offers, warnings, sleeps) <- queriedLogging Realise.NoFallback [trustingCache later, trustingCache sooner] [sp]
                         laterSeen <- laterRequests
                         soonerSeen <- soonerRequests
                         pure
                           ( assertEqual
                               "offers, warnings, delays, and the requests each cache saw"
                               ([Realise.Offered sooner []], [], [], [cacheInfoRequest], [cacheInfoRequest, narInfoPath])
                               (offers, warnings, sleeps, laterSeen, soonerSeen)
                           ),
                   runTestM "a cache that states no Priority is asked at 0, before one that states 40" $
                     withHttpServer (statingCacheInfo (cacheInfoIs "StoreDir: /nix/store\n")) $ \unstated _ _ ->
                       withHttpServer (statingCacheInfo (cacheInfoIs (cacheInfoStating 40))) $ \stated _ _ -> do
                         (offers, _, _) <- queriedLogging Realise.NoFallback [trustingCache stated, trustingCache unstated] [sp]
                         pure (assertEqual "offers" [Realise.Offered unstated []] offers),
                   runTestM "a cache is opened once in a run, however many paths are asked of it, and its trailing slashes are dropped" $
                     withHttpServer (\path _ -> if path == cacheInfoRequest then cacheInfoIs (cacheInfoStating 40) else Send (httpResponse "404 Not Found" "")) $ \base requests _ -> do
                       (offers, warnings, _) <- queriedLogging Realise.NoFallback [trustingCache (base <> "//")] [sp, anotherPath]
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings and requests"
                             ([Realise.NotOffered, Realise.NotOffered], [], [cacheInfoRequest, narInfoPath, narInfoRequest anotherPath])
                             (offers, warnings, seen)
                         ),
                   -- Each query waits until that many have begun, and fails
                   -- where they never do.
                   runTestM "as many queries are made at once as connections to a host are kept" $ do
                     begun <- newIORef 0
                     enough <- newEmptyMVar
                     let query _ = liftIO $ do
                           count <- atomicModifyIORef' begun (\earlier -> (earlier + 1, earlier + 1))
                           when (count == connectionsPerHost) (putMVar enough ())
                           maybe (Realise.QueryFailed "too few queries at once") (const Realise.NotOffered) <$> timeout walkWatchdogMicros (readMVar enough)
                     answers <- Subst.runQueries Subst.OpeningsPerRun (Subst.queryEach query manyPaths)
                     pure (assertEqual "answers" [(path, Realise.NotOffered :: Realise.Offer Text) | path <- manyPaths] answers),
                   runTestM "queries made side by side open a cache once, and leave what it said to those after them" $
                     withHttpServer (\path _ -> if path == cacheInfoRequest then cacheInfoIs (cacheInfoStating 40) else Send (httpResponse "404 Not Found" "")) $ \base requests _ -> do
                       (offers, warnings, _) <- recordingQueries $ \recording effects -> do
                         let ask = Subst.queryEach (Subst.queryReferencesWith recording defaultTransferPolicy effects Realise.NoFallback [trustingCache base]) manyPaths
                         Subst.runQueries Subst.OpeningsPerRun (map snd <$> (ask *> ask))
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings and requests"
                             (map (const Realise.NotOffered) manyPaths, [], sort (cacheInfoRequest : map narInfoRequest manyPaths))
                             (offers, warnings, sort seen)
                         ),
                   runTestM "queries made side by side spend the attempts of a cache that cannot be opened, and warn of it, once" $
                     withHttpServer (statingCacheInfo unavailable) $ \base requests _ -> do
                       (offers, warnings, _) <- queriedTogether Realise.NoFallback [trustingCache base] manyPaths
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings and requests"
                             (map (const Realise.NotOffered) manyPaths, [(LevelWarn, "warning: unable to download '" <> base <> "/nix-cache-info': HTTP error 503")], replicate 5 cacheInfoRequest)
                             (offers, warnings, seen)
                         ),
                   runTestM "a cache whose queries fail is asked about no more paths than are asked about at once, and the first path's failure is the first" $
                     withBinaryCache (\_ _ -> Send (httpResponse "501 Not Implemented" "")) $ \base requests -> do
                       (offers, _, _) <- queriedTogether Realise.NoFallback [trustingCache base] manyPaths
                       seen <- requests
                       pure
                         ( assertEqual
                             "the first answer, and whether the cache was asked about too many"
                             ([Realise.QueryFailed ("unable to download '" <> base <> "/" <> spHash path <> ".narinfo': HTTP error 501") | path <- take 1 manyPaths], False)
                             (take 1 offers, length seen > connectionsPerHost)
                         ),
                   runTestM "a nix-cache-info that fails once with a 503 is fetched on the retry, and the cache is opened" $
                     withHttpServer (\path earlier -> if path == cacheInfoRequest && earlier == 0 then unavailable else statingCacheInfo (cacheInfoIs (cacheInfoStating 40)) path earlier) $ \base requests _ -> do
                       (offers, warnings, sleeps) <- queriedLogging Realise.NoFallback [trustingCache base] [sp]
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings, delays and requests"
                             ([Realise.Offered base []], [], [5000], [cacheInfoRequest, cacheInfoRequest, narInfoPath])
                             (offers, warnings, sleeps, seen)
                         ),
                   runTestM "a nix-cache-info that keeps failing spends upstream's five attempts, and the cache is passed over with the failure" $
                     withHttpServer (statingCacheInfo unavailable) $ \base requests _ -> do
                       (offers, warnings, sleeps) <- queriedLogging Realise.NoFallback [trustingCache base] [sp, anotherPath]
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings, delays and requests"
                             ([Realise.NotOffered, Realise.NotOffered], [(LevelWarn, "warning: unable to download '" <> base <> "/nix-cache-info': HTTP error 503")], [5000, 10000, 20000, 40000], replicate 5 cacheInfoRequest)
                             (offers, warnings, sleeps, seen)
                         ),
                   -- Nothing answers at the port, so each attempt is refused.
                   runTestM "a cache that cannot be reached is passed over for the run after one warning, whatever the fallback" $
                     withRefusingPort $ \base -> do
                       results <- traverse (\fallback -> queriedLogging fallback [trustingCache base] [sp, anotherPath]) [Realise.NoFallback, Realise.BuildFromSource]
                       let warnedOnce warnings = case warnings of
                             [(LevelWarn, message)] -> ("warning: unable to download '" <> base <> "/nix-cache-info': ") `T.isPrefixOf` message
                             _ -> False
                       pure
                         ( assertEqual
                             "offers and delays"
                             (replicate 2 ([Realise.NotOffered, Realise.NotOffered], [100, 200, 400, 800]))
                             [(offers, sleeps) | (offers, _, sleeps) <- results]
                             `andThen` assertEqual "one warning each" [True, True] [warnedOnce warnings | (_, warnings, _) <- results]
                         ),
                   runTestM "a build beside a cache that cannot be reached builds locally, with no flag" $
                     withRefusingPort $ \base -> do
                       (result, substituted, built) <- realiseFrom "unreachable" [trustingCache base] id
                       pure (assertEqual "built" (BuildSuccess sp, False, True) (result, substituted, built)),
                   -- Upstream opens its substituters once in a process, so the
                   -- runs of one scope spend a cache's attempts, and warn of
                   -- it, once, where each run alone spends and warns again.
                   runTestM "the runs of one opening scope open a cache that cannot be opened once, its attempts and its warning spent once" $
                     withHttpServer (statingCacheInfo unavailable) $ \base requests _ -> do
                       openings <- Subst.newCacheOpenings
                       (offers, warnings, sleeps) <- queriedInRuns (Subst.OpeningsShared openings) Realise.NoFallback [trustingCache base] [sp, anotherPath, sp]
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings, delays and requests"
                             (replicate 3 Realise.NotOffered, [(LevelWarn, "warning: unable to download '" <> base <> "/nix-cache-info': HTTP error 503")], [5000, 10000, 20000, 40000], replicate 5 cacheInfoRequest)
                             (offers, warnings, sleeps, seen)
                         ),
                   runTestM "runs that each open the caches themselves spend a cache's attempts and warn of it in each" $
                     withHttpServer (statingCacheInfo unavailable) $ \base requests _ -> do
                       (offers, warnings, sleeps) <- queriedInRuns Subst.OpeningsPerRun Realise.NoFallback [trustingCache base] [sp, anotherPath, sp]
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings, delays and requests"
                             (replicate 3 Realise.NotOffered, replicate 3 (LevelWarn, "warning: unable to download '" <> base <> "/nix-cache-info': HTTP error 503"), concat (replicate 3 [5000, 10000, 20000, 40000]), replicate 15 cacheInfoRequest)
                             (offers, warnings, sleeps, seen)
                         ),
                   runTestM "a cache opened in a scope is found by the later runs, which ask it without fetching its nix-cache-info again" $
                     withHttpServer (\path earlier -> if path == narInfoRequest anotherPath then Send (httpResponse "404 Not Found" "") else statingCacheInfo (cacheInfoIs (cacheInfoStating 40)) path earlier) $ \base requests _ -> do
                       openings <- Subst.newCacheOpenings
                       (offers, warnings, _) <- queriedInRuns (Subst.OpeningsShared openings) Realise.NoFallback [trustingCache base] [sp, anotherPath]
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings and requests"
                             ([Realise.Offered base [], Realise.NotOffered], [], [cacheInfoRequest, narInfoPath, narInfoRequest anotherPath])
                             (offers, warnings, seen)
                         ),
                   runTestM "a Priority that does not read is not remembered by a scope, and the next run reads the cache again" $
                     withHttpServer (statingCacheInfo (cacheInfoIs "StoreDir: /nix/store\nPriority: high\n")) $ \base requests _ -> do
                       openings <- Subst.newCacheOpenings
                       (offers, _, _) <- queriedInRuns (Subst.OpeningsShared openings) Realise.NoFallback [trustingCache base] [sp, sp]
                       seen <- requests
                       let refusal = "binary cache '" <> base <> "' gives the Priority 'high' in its nix-cache-info, which is not a 32-bit integer"
                       pure (assertEqual "offers and requests" (replicate 2 (Realise.QueryFailed refusal), replicate 2 cacheInfoRequest) (offers, seen)),
                   -- Upstream's querySubstitutablePaths skips a substituter
                   -- that does not state WantMassQuery: 1.
                   runTestM "a mass query asks only the caches that state WantMassQuery 1, where a build's query asks each" $
                     withHttpServer (statingCacheInfo (cacheInfoIs "StoreDir: /nix/store\nPriority: 30\n")) $ \unwanted unwantedRequests _ ->
                       withHttpServer (statingCacheInfo (cacheInfoIs (cacheInfoStating 40))) $ \wanted wantedRequests _ -> do
                         let caches = [trustingCache unwanted, trustingCache wanted]
                         (massOffers, massWarnings, _) <- massQueried Realise.NoFallback caches [sp]
                         unwantedAfterMass <- unwantedRequests
                         wantedAfterMass <- wantedRequests
                         (buildOffers, _, _) <- queriedLogging Realise.NoFallback caches [sp]
                         unwantedAfterBuild <- unwantedRequests
                         pure
                           ( assertEqual
                               "a mass query: offers, warnings, and the requests each cache saw"
                               ([Realise.Offered wanted []], [], [cacheInfoRequest], [cacheInfoRequest, narInfoPath])
                               (massOffers, massWarnings, unwantedAfterMass, wantedAfterMass)
                               `andThen` assertEqual
                                 "a build's query"
                                 ([Realise.Offered unwanted []], [cacheInfoRequest, cacheInfoRequest, narInfoPath])
                                 (buildOffers, unwantedAfterBuild)
                           ),
                   runTestM "a mass query opens every cache, and warns of one it passes over, though it asks only those that want it" $
                     withHttpServer (statingCacheInfo (cacheInfoIs "StoreDir: /gnu/store\nWantMassQuery: 1\n")) $ \elsewhere elsewhereRequests _ ->
                       withHttpServer (statingCacheInfo (cacheInfoIs "StoreDir: /nix/store\n")) $ \unwanted unwantedRequests _ -> do
                         (offers, warnings, _) <- massQueried Realise.NoFallback [trustingCache elsewhere, trustingCache unwanted] [sp]
                         elsewhereSeen <- elsewhereRequests
                         unwantedSeen <- unwantedRequests
                         pure
                           ( assertEqual
                               "offers, warnings, and the requests each cache saw"
                               ([Realise.NotOffered], [(LevelWarn, "warning: binary cache '" <> elsewhere <> "' is for Nix stores with prefix '/gnu/store', not '/nix/store'")], [cacheInfoRequest], [cacheInfoRequest])
                               (offers, warnings, elsewhereSeen, unwantedSeen)
                           ),
                   -- Upstream reads a query in a store URL as the store's
                   -- settings, and nova-nix does not read them.
                   runTestM "an HTTP cache URL with a query is passed over with a warning, and nothing is requested" $
                     withHttpServer (statingCacheInfo (cacheInfoIs (cacheInfoStating 40))) $ \base requests _ -> do
                       let suffixes = ["?priority=10", "/?priority=10", "/sub?priority=10#cache"]
                           refused suffix = "warning: an HTTP cache URL with a query is not read here; name the cache without it, and state its priority in its nix-cache-info: " <> base <> suffix
                       results <- traverse (\suffix -> queriedLogging Realise.NoFallback [trustingCache (base <> suffix)] [sp]) suffixes
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings and requests"
                             ([([Realise.NotOffered], [(LevelWarn, refused suffix)], []) | suffix <- suffixes], [])
                             (results, seen)
                         ),
                   -- Upstream's store reference drops a fragment, so the
                   -- cache is the one the URL names without it, and a ? in
                   -- the fragment starts no query.
                   runTestM "an HTTP cache URL with a fragment is the cache without it, whatever the fragment holds" $
                     withHttpServer (statingCacheInfo (cacheInfoIs (cacheInfoStating 40))) $ \base requests _ -> do
                       let suffixes = ["#cache", "/#cache", "#a?b=c"]
                       results <- traverse (\suffix -> queriedLogging Realise.NoFallback [trustingCache (base <> suffix)] [sp]) suffixes
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings and requests"
                             (replicate (length suffixes) ([Realise.Offered base []], [], []), concat (replicate (length suffixes) [cacheInfoRequest, narInfoPath]))
                             (results, seen)
                         ),
                   runTestM "a cache whose nix-cache-info names another store directory is passed over for the run after upstream's warning, given once" $
                     withHttpServer (statingCacheInfo (cacheInfoIs "StoreDir: /gnu/store\nPriority: 10\n")) $ \base requests _ -> do
                       (offers, warnings, sleeps) <- queriedLogging Realise.NoFallback [trustingCache base] [sp, anotherPath]
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings, delays and requests"
                             ([Realise.NotOffered, Realise.NotOffered], [(LevelWarn, "warning: binary cache '" <> base <> "' is for Nix stores with prefix '/gnu/store', not '/nix/store'")], [], [cacheInfoRequest])
                             (offers, warnings, sleeps, seen)
                         ),
                   runTestM "a Priority that is not a 32-bit integer fails the query whatever the fallback" $
                     withHttpServer (statingCacheInfo (cacheInfoIs "StoreDir: /nix/store\nPriority: high\n")) $ \base _ _ -> do
                       results <- traverse (\fallback -> queriedLogging fallback [trustingCache base] [sp]) [Realise.NoFallback, Realise.BuildFromSource]
                       let refusal = "binary cache '" <> base <> "' gives the Priority 'high' in its nix-cache-info, which is not a 32-bit integer"
                       pure (assertEqual "offers and warnings" (replicate 2 ([Realise.QueryFailed refusal], [])) [(offers, warnings) | (offers, warnings, _) <- results]),
                   runTestM "a nix-cache-info past the size a narinfo may have is passed over, not retried" $
                     withHttpServer (statingCacheInfo (cacheInfoIs (BS.replicate (Subst.maxNarInfoBody + 1) 0x78))) $ \base requests _ -> do
                       (offers, warnings, sleeps) <- queriedLogging Realise.NoFallback [trustingCache base] [sp]
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings, delays and requests"
                             ([Realise.NotOffered], [(LevelWarn, "warning: nix-cache-info body of '" <> base <> "' exceeds " <> T.pack (show Subst.maxNarInfoBody) <> " bytes")], [], [cacheInfoRequest])
                             (offers, warnings, sleeps, seen)
                         ),
                   runTest "a cache's nix-cache-info is read as a directory's is, and the reason a cache is passed over is told" $
                     let url = "https://cache.example.org"
                      in assertEqual "read" (Right (CacheInfo (Just 40) WantsMassQuery)) (Subst.readHttpCacheInfo url (Right (Just (cacheInfoStating 40))))
                           `andThen` assertEqual "absent" (Left (CacheUnopenable "'https://cache.example.org' does not appear to be a binary cache")) (Subst.readHttpCacheInfo url (Right Nothing))
                           `andThen` assertEqual "failed" (Left (CacheUnopenable "unable to download 'https://cache.example.org/nix-cache-info': HTTP error 503")) (Subst.readHttpCacheInfo url (Left (TransientFailure noRetryHint "unable to download 'https://cache.example.org/nix-cache-info': HTTP error 503")))
                 ]
              -- Upstream's HTTP store reads a nix-cache-info that is not there
              -- as 404 or 410 alone, and fails on a refusal, which it does
              -- not retry.
              ++ [ runTestM ("a cache whose nix-cache-info is answered " <> status <> " is passed over after upstream's warning, not retried") $
                     withHttpServer (statingCacheInfo (Send (httpResponse (TE.encodeUtf8 status) ""))) $ \base requests _ -> do
                       (offers, warnings, sleeps) <- queriedLogging Realise.NoFallback [trustingCache base] [sp]
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings, delays and requests"
                             ([Realise.NotOffered], [(LevelWarn, "warning: '" <> base <> "' does not appear to be a binary cache")], [], [cacheInfoRequest])
                             (offers, warnings, sleeps, seen)
                         )
                 | status <- ["404 Not Found", "410 Gone"]
                 ]
              ++ [ runTestM ("a cache whose nix-cache-info is answered " <> status <> " is passed over with the refusal, not retried") $
                     withHttpServer (statingCacheInfo (Send (httpResponse (TE.encodeUtf8 status) ""))) $ \base requests _ -> do
                       (offers, warnings, sleeps) <- queriedLogging Realise.NoFallback [trustingCache base] [sp]
                       seen <- requests
                       pure
                         ( assertEqual
                             "offers, warnings, delays and requests"
                             ([Realise.NotOffered], [(LevelWarn, "warning: unable to download '" <> base <> "/nix-cache-info': HTTP error " <> T.take 3 status)], [], [cacheInfoRequest])
                             (offers, warnings, sleeps, seen)
                         )
                 | status <- ["401 Unauthorized", "403 Forbidden", "407 Proxy Authentication Required"]
                 ]
  where
    notInCache, unauthorized :: [Text]
    notInCache = ["404 Not Found", "410 Gone", "403 Forbidden"]
    unauthorized = ["401 Unauthorized", "407 Proxy Authentication Required"]
    statusCode = T.unpack . T.take 3
    quietRetry = RetryEffects {reSleepMs = const (pure ()), reDraw = pure . fst, reNow = getCurrentTime, reWarn = const (pure ())}
    queryOffer fallback caches path =
      offerCache <$> Subst.runQueries Subst.OpeningsPerRun (Subst.queryReferencesWith testLogger defaultTransferPolicy quietRetry fallback caches path)
    -- What a narinfo query to a cache that keeps answering 503 fails with.
    unavailableFailure base = "unable to download '" <> base <> "/" <> hash <> ".narinfo': HTTP error 503"
    hash = T.replicate 32 "b"
    sp = StorePath hash "retry"
    anotherPath = StorePath (T.replicate 32 "c") "retry"
    narInfoPath = "/" <> TE.encodeUtf8 hash <> ".narinfo"
    narPath = "/nar/retry.nar"
    payload = "retried payload\n"
    nar = NAR.serialise (NAR.NarDirectory [("data", NAR.NarRegular False payload)])
    unsigned =
      NarInfo.NarInfo
        { NarInfo.niStorePath = "/nix/store/" <> hash <> "-retry",
          NarInfo.niUrl = "nar/retry.nar",
          NarInfo.niCompression = "none",
          NarInfo.niFileHash = Nothing,
          NarInfo.niFileSize = Nothing,
          NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes nar),
          NarInfo.niNarSize = fromIntegral (BS.length nar),
          NarInfo.niReferences = [],
          NarInfo.niDeriver = Nothing,
          NarInfo.niSigs = [],
          NarInfo.niCA = Nothing
        }
    -- The file fields another compression of the NAR gives: a FileSize
    -- 139 bytes short of the body served, and a FileHash of other bytes.
    staleFileFields =
      unsigned
        { NarInfo.niFileSize = Just (NarInfo.niNarSize unsigned - 139),
          NarInfo.niFileHash = Just (CHash.formatNixHash (CHash.hashBytes "another compression of the NAR"))
        }
    signedNarInfo = signedNarInfoFor unsigned
    -- The fixture's digest in an algorithm, and the recursive content
    -- address that digest of its NAR spells.
    narDigestIn algo = fromMaybe BS.empty (rawHashWithAlgo algo nar)
    narAddressIn algo = "fixed:r:" <> algo <> ":" <> Nix32.encode (narDigestIn algo)
    -- The path that address makes, as upstream makes a path from a NAR's
    -- SHA-256: a source path of the fixture's name.
    addressedPath = makeSourcePath "retry" (narDigestIn "sha256") Set.empty
    -- The fixture's narinfo stating an address, and one that also names a
    -- reference, which no fixed address but a NAR's SHA-256 may.
    statingAddress address = unsigned {NarInfo.niCA = Just address}
    referencing narInfo = narInfo {NarInfo.niReferences = [T.replicate 32 "d" <> "-dep"]}
    renderedNarInfo = TE.encodeUtf8 . NarInfo.renderNarInfo
    -- Upstream's words for a path whose address says it is what it is not.
    claimWarning target = "warning: path '" <> storePathToText defaultStoreDir target <> "' claims to be content-addressed but isn't"
    claimRefusal target = "cannot add path '" <> storePathToText defaultStoreDir target <> "' to the Nix store because it claims to be content-addressed but isn't"
    -- Upstream's refusal of a fixed address stated with references.
    fixedRefusal = "fixed output derivation 'retry' is not allowed to refer to other store paths.\nYou may need to use the 'unsafeDiscardReferences' derivation attribute, see the manual for more details."
    -- What a failed fetch of the fixture's path reports.
    undelivered = Realise.NotFetched Realise.DeliveryFailed
    -- Substitute a path as a build does, in a store of its own, from a
    -- cache serving the narinfo given for it and the fixture's NAR, and
    -- judge what came of it.
    substitutedAs label cache target narInfoBytes judge =
      withBinaryCache (routeAt target (const (Send (httpResponse "200 OK" narInfoBytes))) (const (Send (httpResponse "200 OK" nar)))) $ \base _ -> do
        tmpBase <- getTemporaryDirectory
        logged <- newIORef []
        let root = tmpBase </> ("nova-nix-test-subst-registered-" ++ label)
            storeDir = StoreDir root
            recording = textLogger (\level message -> atomicModifyIORef' logged (\seen -> (seen ++ [(level, message)], ()))) (const (pure ()))
            caches = [cache base]
            config = (defaultBuildConfig storeDir) {bcCaches = caches}
        bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
          bracket (openStore recording storeDir) closeStore $ \store -> do
            offer <- Subst.runQueries Subst.OpeningsPerRun (Subst.queryReferencesWith recording defaultTransferPolicy quietRetry Realise.NoFallback caches target)
            case offeredSubstitute offer of
              Nothing -> pure (Fail ("not offered: " <> T.pack (show (offerCache offer))))
              Just substitute -> do
                outcome <- substituteOffered config store substitute
                valid <- isValid store target
                onDisk <- Dir.doesPathExist (storePathToFilePath storeDir target)
                recorded <- queryPathInfo (stDB store) target
                said <- readIORef logged
                pure (judge base (Substituted said outcome valid onDisk (piContentAddress <$> recorded)))
    -- A narinfo signed by 'sigTestKeyText' and rendered, with the public
    -- key that verifies it.
    signedNarInfoFor info = do
      secretKey <- Signing.parseSecretKey sigTestKeyText
      publicKey <- Signing.toPublicKey secretKey
      sig <- Signing.sign secretKey info
      pure (Signing.renderPublicKey publicKey, NarInfo.renderNarInfo info {NarInfo.niSigs = [sig]})
    route = routeAt sp
    -- What a cache answers for one path's narinfo and the fixture's NAR.
    routeAt target narInfoReply narReply path earlier
      | path == "/" <> TE.encodeUtf8 (spHash target) <> ".narinfo" = narInfoReply earlier
      | path == narPath = narReply earlier
      | otherwise = Send (httpResponse "500 Internal Server Error" "unexpected request")

-- ---------------------------------------------------------------------------
-- Tests: store-path name validation at write sinks
-- ---------------------------------------------------------------------------

-- | 'posixOnlyEntries' as one directory.
posixOnlyTree :: NAR.NarEntry
posixOnlyTree = NAR.NarDirectory posixOnlyEntries

-- ---------------------------------------------------------------------------
-- Tests: substituter signature verification (the --trusted-key trust gate)
-- ---------------------------------------------------------------------------

-- | Minimal narinfo for signing tests; the fingerprint covers StorePath,
-- NarHash, NarSize, and References.
sigTestNarInfo :: NarInfo.NarInfo
sigTestNarInfo =
  NarInfo.NarInfo
    { NarInfo.niStorePath = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-hello-1.0",
      NarInfo.niUrl = "nar/aaaa.nar",
      NarInfo.niCompression = "none",
      NarInfo.niFileHash = Just ("sha256:" <> T.replicate 52 "0"),
      NarInfo.niFileSize = Just 1,
      NarInfo.niNarHash = "sha256:" <> T.replicate 52 "0",
      NarInfo.niNarSize = 1,
      NarInfo.niReferences = [],
      NarInfo.niDeriver = Nothing,
      NarInfo.niSigs = [],
      NarInfo.niCA = Nothing
    }

-- | A substituter cache trusting the given public key text.
sigTestCache :: Text -> Subst.CacheConfig
sigTestCache publicKeyText =
  Subst.CacheConfig
    { Subst.ccUrl = "http://localhost/test-cache",
      Subst.ccPublicKeys = [publicKeyText],
      Subst.ccSecretKeyFiles = [],
      Subst.ccRequireSigs = Subst.RequireSigs
    }

-- | The keys a Linux or macOS host trusts by default, as 'defaultNixConfigFor' gives them.
defaultCacheKeys :: Either String [Signing.PublicKey]
defaultCacheKeys = traverse Signing.parsePublicKey defaultKeyTexts

-- | The keys a Linux or macOS host trusts by default, as the settings spell them.
defaultKeyTexts :: [Text]
defaultKeyTexts = ncTrustedPublicKeys (defaultNixConfigFor PosixHost)

-- | Whether one of the keys given signed a narinfo, or why not.
signedUnder :: Either String [Signing.PublicKey] -> NarInfo.NarInfo -> Either Text ()
signedUnder keys narInfo = case keys of
  Left err -> Left (T.pack err)
  Right parsed
    | Subst.verifySigs parsed narInfo -> Right ()
    | otherwise -> Left "no trusted key signed the narinfo"

-- | Upstream's report of a key it cannot decode, below its @error:@ lead:
-- the trace it adds, with what it shows of the key, then the reason.
keyTraceReport :: Text -> Text -> Text
keyTraceReport shown reason = "\n" <> T.singleton '\x2026' <> " while decoding key named ''" <> shown <> "\n\nerror: " <> reason

-- | The keys a cache's settings have its narinfos judged under, read as
-- the substituter reads them, or why they do not read.
keysOf :: Subst.CacheConfig -> IO (Either Text [Signing.PublicKey])
keysOf cache =
  Subst.cacheRequirement cache <&> \case
    Left err -> Left err
    Right (RequireSignature keys) -> Right keys
    Right SignaturesNotRequired -> Left "no signature is required"

-- | Derive (trusted cache, signature by the trusted key, signature by an
-- impostor key with the same name).  Left on any setup failure.
sigTestSetup :: Either String (Subst.CacheConfig, Text, Text)
sigTestSetup = do
  secretKey <- Signing.parseSecretKey sigTestKeyText
  impostorKey <- Signing.parseSecretKey sigTestWrongKeyText
  publicKey <- Signing.toPublicKey secretKey
  let publicKeyText = Signing.renderPublicKey publicKey
  validSig <- Signing.sign secretKey sigTestNarInfo
  impostorSig <- Signing.sign impostorKey sigTestNarInfo
  pure (sigTestCache publicKeyText, validSig, impostorSig)

-- | The trust gate behind @--trusted-key@: unsigned narinfos,
-- wrong-key signatures, and malformed trusted keys must all be
-- rejected; a valid signature must be accepted.  The keys trusted are
-- read as the substituter reads them: @trusted-public-keys@, then the
-- public key of the secret key in each of @secret-key-files@, a file
-- that cannot be read passed over, and the first key of a name kept.
testVerifySigs :: IO [Bool]
testVerifySigs = do
  putStrLn "substituter/verify-sigs"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-verify-sigs"
      keyFile = root </> "secret-key"
      corruptFile = root </> "corrupt-key"
      shortFile = root </> "short-key"
      missingFile = root </> "missing-key"
      spelled path = argumentBytes path >>= maybe (ioError (userError ("'" <> path <> "' has no spelling as bytes"))) pure
  case (sigTestSetup, sigTestSecretKeyFile) of
    (Left err, _) -> (: []) <$> runTest "verifySigs test setup" (Fail (T.pack err))
    (_, Left err) -> (: []) <$> runTest "verifySigs test setup" (Fail (T.pack err))
    (Right (cache, validSig, impostorSig), Right secretKeyFile) -> do
      forceRemoveIfExists root
      createDirectoryIfMissing True root
      BS.writeFile keyFile secretKeyFile
      BS.writeFile corruptFile "not a key\n"
      BS.writeFile shortFile ("test-key-1:" <> TE.encodeUtf8 (B64.encode (BS.replicate 32 1)) <> "\n")
      trusted <- keysOf cache
      let signedWith sigs = sigTestNarInfo {NarInfo.niSigs = sigs}
          verifying expected sigs = either (Fail . ("the trusted keys: " <>)) (\keys -> assertEqual "verified" expected (Subst.verifySigs keys (signedWith sigs)))
          noKeys = cache {Subst.ccPublicKeys = []}
      results <-
        sequence
          [ runTest "valid signature accepted" (verifying True [validSig] trusted),
            runTest "unsigned narinfo rejected" (verifying False [] trusted),
            runTest "same-name signature from a different key rejected" (verifying False [impostorSig] trusted),
            runTest "valid signature among invalid ones accepted" (verifying True [impostorSig, validSig] trusted),
            runTest "signature under a different key name rejected" (verifying False ["other-key:" <> T.drop (T.length "test-key-1:") validSig] trusted),
            runTestM "malformed trusted public key rejected" $
              assertLeft "bad pubkey" <$> keysOf (sigTestCache "not-a-key"),
            -- The flat trusted-key set: a signature valid under ANY of
            -- several trusted keys is accepted, even when the matching key
            -- is not first.
            runTestM "a signature valid under any of several trusted keys is accepted" $
              verifying True [validSig] <$> keysOf cache {Subst.ccPublicKeys = defaultKeyTexts ++ Subst.ccPublicKeys cache},
            runTestM "a signature matching none of several trusted keys is rejected" $
              verifying False [validSig] <$> keysOf cache {Subst.ccPublicKeys = ["cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY=", "other.cache-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="]},
            -- A malformed key anywhere in the set is an error, not a
            -- silently skipped key: a typo must not quietly narrow the
            -- trusted set to the keys that happened to parse.
            runTestM "a malformed key among valid ones is an error, not skipped" $
              assertLeft "typo not skipped" <$> keysOf cache {Subst.ccPublicKeys = "not-a-key" : Subst.ccPublicKeys cache},
            runTestM "the public key of a secret key in secret-key-files is trusted, and a file that cannot be read is passed over" $ do
              files <- traverse spelled [missingFile, keyFile]
              verifying True [validSig] <$> keysOf noKeys {Subst.ccSecretKeyFiles = files},
            runTestM "a secret key file that holds no secret key refuses the keys in upstream's words" $ do
              corrupt <- spelled corruptFile >>= \file -> keysOf noKeys {Subst.ccSecretKeyFiles = [file]}
              short <- spelled shortFile >>= \file -> keysOf noKeys {Subst.ccSecretKeyFiles = [file]}
              pure (assertEqual "corrupt, short" (Left (keyTraceReport "" "key is corrupt"), Left "secret key is not valid") (corrupt, short)),
            -- Upstream keeps one key a name, the first, so a secret key
            -- named as a trusted key is not trusted.
            runTestM "of keys that share a name, only the first is trusted" $ do
              file <- spelled keyFile
              verifying False [validSig] <$> keysOf noKeys {Subst.ccPublicKeys = [Signing.renderPublicKey (Signing.PublicKey "test-key-1" (BS.replicate 32 7))], Subst.ccSecretKeyFiles = [file]},
            runTestM "under require-sigs off no key is read, and a narinfo is taken unsigned" $ do
              required <- Subst.cacheRequirement cache {Subst.ccPublicKeys = ["not-a-key"], Subst.ccRequireSigs = Subst.AcceptUnsigned}
              pure $ case required of
                Right SignaturesNotRequired -> Pass
                Right (RequireSignature _) -> Fail "signatures are required"
                Left err -> Fail ("the keys were read: " <> err)
          ]
      forceRemoveIfExists root
      pure results

-- | Narinfo field validation gates the pipeline ahead of the signed
-- fingerprint: a malformed field must fail as a parse error before its
-- text can reach the fingerprint or anything downstream.
testNarInfoValidation :: IO [Bool]
testNarInfoValidation = do
  putStrLn "substituter/narinfo-field-validation"
  sequence
    [ runTest "well-formed narinfo passes" $
        assertEqual "valid" (Right sigTestNarInfo) (Subst.validateNarInfoFields "x.narinfo" sigTestNarInfo),
      runTest "malformed StorePath rejected" $
        assertEqual "bad store path" (Left "'zzz' is too short to be a valid store path basename") (Subst.validateNarInfoFields "x.narinfo" sigTestNarInfo {NarInfo.niStorePath = "/nix/store/zzz"}),
      -- Upstream's store reads a full path made canonical, with no link
      -- followed, and prints the path it read as the canonical one.
      runTest "a StorePath spelled with empty, . or .. components is read as the canonical path" $
        assertEqual
          "read"
          (Right sigTestNarInfo)
          (Subst.validateNarInfoFields "x.narinfo" sigTestNarInfo {NarInfo.niStorePath = "/nix//store/./x/../aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-hello-1.0/"}),
      -- Upstream's parser reads a derivation's path as any other.
      runTest "derivation StorePath read as any other" $
        let drvInfo = sigTestNarInfo {NarInfo.niStorePath = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-hello-1.0.drv"}
         in assertEqual "drv path" (Right drvInfo) (Subst.validateNarInfoFields "x.narinfo" drvInfo),
      runTest "malformed reference rejected" $
        assertEqual "bad reference" (Left "'../escape' is too short to be a valid store path basename") (Subst.validateNarInfoFields "x.narinfo" sigTestNarInfo {NarInfo.niReferences = ["../escape"]}),
      runTest "a malformed Deriver is rejected, and the unknown-deriver sentinel read as none" $
        let unknownDeriver = sigTestNarInfo {NarInfo.niDeriver = Just "unknown-deriver"}
         in assertEqual "bad deriver" (Left "'bogus' is too short to be a valid store path basename") (Subst.validateNarInfoFields "x.narinfo" sigTestNarInfo {NarInfo.niDeriver = Just "bogus"})
              `andThen` assertEqual "unknown deriver" (Right unknownDeriver) (Subst.validateNarInfoFields "x.narinfo" unknownDeriver),
      -- Upstream's parser stops at the first field it refuses, and a
      -- narinfo laid out as upstream lays one out has its store path
      -- first.
      runTest "of several fields that do not read, the store path is the one refused" $
        assertEqual
          "refused"
          (Left "'zzz' is too short to be a valid store path basename")
          (Subst.validateNarInfoFields "x.narinfo" sigTestNarInfo {NarInfo.niStorePath = "/nix/store/zzz", NarInfo.niNarHash = "sha256:nope", NarInfo.niReferences = ["../escape"]}),
      runTest "malformed NarHash rejected" $
        assertLeft "bad narhash" (Subst.validateNarInfoFields "x.narinfo" sigTestNarInfo {NarInfo.niNarHash = "sha256:nope"}),
      runTest "negative NarSize rejected" $
        assertLeft "negative narsize" (Subst.validateNarInfoFields "x.narinfo" sigTestNarInfo {NarInfo.niNarSize = -1}),
      -- Upstream refuses a narinfo its parser cannot read as the file
      -- being corrupt, naming the file.
      runTest "a narinfo whose hash or size does not read is refused as its file being corrupt, named as the file given" $
        let corrupt narInfo = case Subst.validateNarInfoFields "x.narinfo" narInfo of
              Left err
                | "NAR info file 'x.narinfo' is corrupt: " `T.isPrefixOf` err -> Pass
                | otherwise -> Fail ("expected the file named as corrupt, got: " <> err)
              Right _ -> Fail "expected a refusal"
         in corrupt sigTestNarInfo {NarInfo.niNarSize = -1} `andThen` corrupt sigTestNarInfo {NarInfo.niNarHash = "sha256:nope"},
      -- Upstream's parser reads each Sig line as a signature and refuses
      -- the narinfo on the first that does not read, whatever the others
      -- (NarInfo::NarInfo in nar-info.cc at 2.36.0).
      runTestM "a Sig line that does not read as a signature refuses the narinfo in upstream's words, a signed one beside it or not" $
        withJudge $ \judge _ validSig ->
          pure $
            assertEqual
              "refusals"
              (replicate 3 (Left "signature is corrupt"))
              (map (\sigs -> Subst.validateNarInfoFields "x.narinfo" sigTestNarInfo {NarInfo.niSigs = sigs}) [["nosig"], [validSig, "k:"], ["k:=AAAA"]])
              `andThen` assertEqual "judged" ([], Subst.NarInfoFailed "signature is corrupt") (judge sigTestPath sigTestNarInfo {NarInfo.niSigs = [validSig, ":AAAA"]}),
      -- Upstream signs and verifies the fingerprint of the path it read,
      -- spelled as it prints it.
      runTestM "a signed narinfo whose StorePath is spelled otherwise is verified over the canonical path" $
        withJudge $ \judge _ validSig ->
          pure $
            assertEqual
              "usable"
              ([], Subst.NarInfoUsable sigTestNarInfo {NarInfo.niSigs = [validSig]})
              (judge sigTestPath sigTestNarInfo {NarInfo.niStorePath = "/nix/./store//aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-hello-1.0", NarInfo.niSigs = [validSig]}),
      runTestM "field validation reports ahead of signature verification" $
        withJudge $ \judge _ validSig ->
          pure $
            assertEqual
              "judged"
              ([], Subst.NarInfoFailed "'zzz' is too short to be a valid store path basename")
              (judge sigTestPath sigTestNarInfo {NarInfo.niStorePath = "/nix/store/zzz", NarInfo.niSigs = [validSig]}),
      -- Upstream skips a substitute for another path and one no trusted
      -- key signed, and its trust check fails on a trusted key it cannot
      -- parse.
      runTestM "a narinfo for another path or unsigned is passed over, and a malformed key fails" $
        withJudge $ \judge _ validSig -> do
          malformed <- Subst.cacheRequirement (sigTestCache "not-a-key")
          let signed = sigTestNarInfo {NarInfo.niSigs = [validSig]}
              malformedKey = case Subst.judgeNarInfo malformed sigTestPath signed of
                ([], Subst.NarInfoTrustFailed err) | err == keyTraceReport " with raw value 'not-a-key'" "key is corrupt" -> Pass
                other -> Fail ("expected a failed trust check, got: " <> T.pack (show other))
          pure $
            assertEqual "usable" ([], Subst.NarInfoUsable signed) (judge sigTestPath signed)
              `andThen` assertEqual "unsigned" ([], Subst.NarInfoUnsigned) (judge sigTestPath sigTestNarInfo)
              `andThen` assertEqual
                "another path"
                ([], Subst.NarInfoPassedOver)
                (judge (StorePath (T.replicate 32 "c") "hello-1.0") signed)
              `andThen` malformedKey,
      -- Upstream counts a path whose content address makes it as signed,
      -- and warns at its error level of one whose address makes another
      -- path, which then needs a signature.
      runTestM "a narinfo whose content address makes its path is taken unsigned, and one whose address makes another path needs a signature" $
        withJudge $ \judge _ validSig -> pure $ case addressedNarInfo of
          Left err -> Fail err
          Right (addressedPath, addressed) ->
            let misaddressed = addressed {NarInfo.niStorePath = NarInfo.niStorePath sigTestNarInfo}
                warned = ["warning: path '" <> NarInfo.niStorePath sigTestNarInfo <> "' claims to be content-addressed but isn't"]
             in assertEqual "addressed" ([], Subst.NarInfoUsable addressed) (judge addressedPath addressed)
                  `andThen` assertEqual "misaddressed, unsigned" (warned, Subst.NarInfoUnsigned) (judge sigTestPath misaddressed)
                  `andThen` assertEqual "misaddressed, signed" (warned, Subst.NarInfoUsable misaddressed {NarInfo.niSigs = [validSig]}) (judge sigTestPath misaddressed {NarInfo.niSigs = [validSig]}),
      runTestM "a fixed content address stated with references fails the trust check in upstream's words" $
        withJudge $ \judge _ _ ->
          let flat = sigTestNarInfo {NarInfo.niReferences = [T.replicate 32 "d" <> "-dep"], NarInfo.niCA = Just ("fixed:sha256:" <> T.replicate 52 "0")}
           in pure
                ( assertEqual
                    "refused"
                    ([], Subst.NarInfoTrustFailed "fixed output derivation 'hello-1.0' is not allowed to refer to other store paths.\nYou may need to use the 'unsafeDiscardReferences' derivation attribute, see the manual for more details.")
                    (judge sigTestPath flat)
                ),
      runTest "under require-sigs off an unsigned narinfo is usable" $
        assertEqual "usable" ([], Subst.NarInfoUsable sigTestNarInfo) (Subst.judgeNarInfo (Right SignaturesNotRequired) sigTestPath sigTestNarInfo)
    ]
  where
    -- The judgement under 'sigTestSetup''s cache, the cache, and a
    -- signature its key makes.
    withJudge check = case sigTestSetup of
      Left err -> pure (Fail (T.pack err))
      Right (cache, validSig, _) -> do
        required <- Subst.cacheRequirement cache
        check (Subst.judgeNarInfo required) cache validSig
    -- 'sigTestNarInfo' named by the path a NAR's SHA-256 address makes,
    -- with that address.
    addressedNarInfo = do
      let digest = BS.replicate 32 5
      addressedPath <- either (Left . T.pack . show) Right (makeSourcePath "hello-1.0" digest Set.empty)
      address <- maybe (Left "no address") Right (contentAddressFromParts (FixedMethod NarIngestion) "sha256" digest)
      pure (addressedPath, sigTestNarInfo {NarInfo.niStorePath = storePathToText defaultStoreDir addressedPath, NarInfo.niCA = Just (renderContentAddress address)})
    sigTestPath = StorePath (T.replicate 32 "a") "hello-1.0"
