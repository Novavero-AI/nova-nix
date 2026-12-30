{-# LANGUAGE ScopedTypeVariables #-}

-- | Tests of @nova-nix bundle@: what is read of a Windows program and what is
-- put back in it, which file goes where, and the folder that is written.  The
-- programs are made here, by a linker of a few lines, so that every field that
-- a case turns on is set where the case is.
module Test.Bundle
  ( testBundleImage,
    testBundlePlan,
    testBundleFolder,
    testBundleCLI,
  )
where

import Control.Exception (IOException, bracket_, try)
import Control.Monad (when)
import DaemonLink (isolatedStoreEnvironment)
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (toUpper)
import Data.Foldable (traverse_)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Bundle (bundleOutput, defaultFolder, freeFolder)
import Nix.Bundle.Image (ImageKind (..), imageFirstUseImports, imageImports, imageKind, imageStartImports, readImage, revert)
import Nix.Bundle.Plan (Clash (..), Facts (..), Place, Role (..), StoreFile (..), inStore, needsOf, planBundle, storeFilePath)
import qualified Nix.Cli.Args as Cli
import Nix.Host (Host (..), currentHost)
import Nix.Store.Ops (Derivers (..), StoreQueries (..))
import Nix.Store.Path (StoreDir (..), storePathToFilePath, windowsStoreDir)
import Nix.Store.Path.Internal (StorePath (..))
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FilePath (addTrailingPathSeparator, takeDirectory, (</>))
import System.IO.Error (isAlreadyExistsError)
import qualified System.Process as Proc
import Test.Harness (TestResult (..), andThen, assertEqual, assertLeft, forceRemoveIfExists, hostToolsAttrs, nixQuotedPath, quickly, runTest, runTestM, symlinksAvailable, testLogger, withTestShell)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- A linker
-- ---------------------------------------------------------------------------

-- | The formats of an image.  A 32-bit one gives the address of a name that is
-- used later from the image's start, as a 64-bit one does, or in memory.
data Format = Bits32 | Bits32InMemory | Bits64
  deriving (Eq, Show)

-- | Whether an image has the section that tells where its slots are.
data Slots = WithSlots | WithoutSlots
  deriving (Eq, Show)

-- | Whether an image has a checksum.
data Checksum = Checksum | NoChecksum
  deriving (Eq, Show)

-- | Whether an image has a certificate.
data Certificate = Certificate | NoCertificate
  deriving (Eq, Show)

-- | A DLL that an image asks for: the name that it was linked by, and what
-- the slot holds.
data Asked = Asked !ByteString !ByteString
  deriving (Eq, Show)

-- | An image to make.
data Linked = Linked
  { linkedFormat :: !Format,
    linkedKind :: !ImageKind,
    linkedSlots :: !Slots,
    linkedChecksum :: !Checksum,
    linkedCertificate :: !Certificate,
    linkedAtStart :: ![Asked],
    linkedAtFirstUse :: ![Asked]
  }
  deriving (Eq, Show)

-- | A 64-bit program with slots that asks for these DLLs when it starts.
program :: [Asked] -> Linked
program asked = Linked Bits64 Program WithSlots Checksum NoCertificate asked []

-- | A DLL like 'program'.
library :: [Asked] -> Linked
library asked = (program asked) {linkedKind = Library}

-- | A DLL that is asked for by its name.
byName :: ByteString -> Asked
byName name = Asked name name

-- | The image with the linker's name in each slot.
asLinked :: Linked -> Linked
asLinked linked = linked {linkedAtStart = map named (linkedAtStart linked), linkedAtFirstUse = map named (linkedAtFirstUse linked)}
  where
    named (Asked name _) = byName name

-- | The bytes that a slot has, as GNU ld makes them.
slotBytes :: Int
slotBytes = 300

-- | Where the pieces of a made image are in the file.
signatureAt, optionalAt, importsAt :: Int
signatureAt = 0x80
optionalAt = signatureAt + 24
importsAt = 0x400

-- | The addresses of the two sections.
importsAddress, slotsAddress :: Int
importsAddress = 0x1000
slotsAddress = 0x100000

-- | The address that a 32-bit image is linked for.
baseAddress :: Int
baseAddress = 0x400000

-- | The bytes of an image.
image :: Linked -> ByteString
image linked = case linkedChecksum linked of
  NoChecksum -> unsummed
  Checksum -> withParts [(optionalAt + 64, le 4 (peChecksum unsummed))] unsummed
  where
    asked = linkedAtStart linked <> linkedAtFirstUse linked
    startCount = length (linkedAtStart linked)
    firstUseCount = length (linkedAtFirstUse linked)
    (magic, directoriesAt, base) = case linkedFormat linked of
      Bits64 -> (0x20b, optionalAt + 112, [])
      _ -> (0x10b, optionalAt + 96, [(optionalAt + 28, le 4 baseAddress)])
    optionalSize = directoriesAt - optionalAt + 16 * 8
    firstUseTable = 20 * (startCount + 1)
    namesFrom = firstUseTable + 32 * (firstUseCount + 1)
    nameAddress index = importsAddress + namesFrom + slotBytes * index
    startEntry index = padded 20 [(12, le 4 (nameAddress index)), (16, le 4 importsAddress)]
    -- An attribute that is not set says that the address is one in memory.
    firstUseEntry index = case linkedFormat linked of
      Bits32InMemory -> padded 32 [(4, le 4 (baseAddress + nameAddress index))]
      _ -> padded 32 [(0, le 4 1), (4, le 4 (nameAddress index))]
    imports =
      BS.concat
        ( map startEntry [0 .. startCount - 1]
            <> [BS.replicate 20 0]
            <> map firstUseEntry [startCount .. startCount + firstUseCount - 1]
            <> [BS.replicate 32 0]
            <> [padded slotBytes [(0, held)] | Asked _ held <- asked]
        )
    entryAddress index
      | index < startCount = importsAddress + 20 * index
      | otherwise = importsAddress + firstUseTable + 32 * (index - startCount)
    slots =
      BS.concat
        ( [le 4 3, le 4 slotBytes, le 4 startCount, le 4 firstUseCount]
            <> [le 4 (nameAddress index) <> le 4 (entryAddress index) | index <- [0 .. startCount + firstUseCount - 1]]
            <> [name <> "\0" | Asked name _ <- asked]
        )
    slotsAt = importsAt + BS.length imports
    section name address from bytes = padded 40 [(0, name), (8, le 4 (BS.length bytes)), (12, le 4 address), (16, le 4 (BS.length bytes)), (20, le 4 from)]
    sections = section ".idata" importsAddress importsAt imports : [section ".dllpath" slotsAddress slotsAt slots | linkedSlots linked == WithSlots]
    unsummed =
      padded
        (slotsAt + BS.length slots)
        ( [ (0, "MZ"),
            (0x3c, le 4 signatureAt),
            (signatureAt, "PE\0\0"),
            (signatureAt + 6, le 2 (length sections)),
            (signatureAt + 20, le 2 optionalSize),
            (signatureAt + 22, le 2 (if linkedKind linked == Library then 0x2002 else 0x0002)),
            (optionalAt, le 2 magic),
            (directoriesAt - 4, le 4 16),
            (directoriesAt + 8, le 4 importsAddress),
            (directoriesAt + 8 * 4 + 4, le 4 (if linkedCertificate linked == Certificate then 8 else 0)),
            (directoriesAt + 8 * 13, le 4 (importsAddress + firstUseTable)),
            (optionalAt + optionalSize, BS.concat sections),
            (importsAt, imports),
            (slotsAt, slots)
          ]
            <> base
        )

-- | This many bytes, zero but for the parts at their offsets.
padded :: Int -> [(Int, ByteString)] -> ByteString
padded size parts = withParts parts (BS.replicate size 0)

-- | The bytes with each part over what is at its offset.
withParts :: [(Int, ByteString)] -> ByteString -> ByteString
withParts parts bytes = foldl' put bytes parts
  where
    put whole (offset, part) = BS.take offset whole <> part <> BS.drop (offset + BS.length part) whole

-- | A number in this many bytes, the lowest first.
le :: Int -> Int -> ByteString
le width value = BS.pack [fromIntegral ((value `shiftR` (8 * index)) .&. 0xff) | index <- [0 .. width - 1]]

-- | The checksum of an image whose own is zero, by its definition: the sum of
-- the 16-bit words, with what does not fit in one added back until all does,
-- and the size.
peChecksum :: ByteString -> Int
peChecksum bytes = until (<= 0xffff) (\total -> (total .&. 0xffff) + (total `shiftR` 16)) (sum (zipWith (*) (cycle [1, 256]) (map fromIntegral (BS.unpack bytes)))) + BS.length bytes

-- ---------------------------------------------------------------------------
-- Images
-- ---------------------------------------------------------------------------

-- | A store path with this letter for each of its hash's.
storePath :: Char -> Text -> StorePath
storePath letter = StorePath (T.replicate 32 (T.singleton letter))

-- | A DLL that is asked for by a path in the Windows store.
byPath :: ByteString -> ByteString -> Asked
byPath package name = Asked name ("C:\\nix\\store\\aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-" <> package <> "\\bin\\" <> name)

inWindowsStore :: ByteString -> Bool
inWindowsStore = isJust . inStore windowsStoreDir

genLinked :: QC.Gen Linked
genLinked =
  Linked
    <$> QC.elements [Bits32, Bits32InMemory, Bits64]
    <*> QC.elements [Program, Library]
    <*> pure WithSlots
    <*> QC.elements [Checksum, NoChecksum]
    <*> pure NoCertificate
    <*> genAsked
    <*> genAsked
  where
    genAsked = QC.choose (0, 3) >>= (`QC.vectorOf` QC.oneof [byName <$> genName, inOtherLetters <$> QC.elements [id, BC.map toUpper] <*> (byPath <$> QC.elements ["one", "other-1.0"] <*> genName)])
    -- A path names the DLL as its file is named, which the linker's name for it
    -- need not match in case.
    inOtherLetters respelled (Asked name held) = Asked (respelled name) held
    genName = (<> ".dll") . BC.pack <$> QC.resize 12 (QC.listOf1 (QC.elements (['a' .. 'z'] <> ['A' .. 'Z'] <> "0123456789_-.")))

-- | What a reader makes of some bytes, all of it computed.
readWhole :: ByteString -> Int
readWhole bytes = either T.length (maybe 0 (sum . map BS.length . imageImports)) (readImage bytes) + either T.length BS.length (revert inWindowsStore bytes)

testBundleImage :: IO [Bool]
testBundleImage = do
  putStrLn "bundle/image"
  sequence
    [ runTestM "each DLL that an image asks for is read, those of its start apart from those of their first use" $
        quickly . QC.forAll genLinked $ \linked ->
          fmap (fmap (\found -> (imageKind found, imageStartImports found, imageFirstUseImports found))) (readImage (image linked))
            QC.=== Right (Just (linkedKind linked, [held | Asked _ held <- linkedAtStart linked], [held | Asked _ held <- linkedAtFirstUse linked])),
      runTestM "an image with its names put back is the one the linker made" $
        quickly . QC.forAll genLinked $ \linked ->
          revert inWindowsStore (image linked) QC.=== Right (image (asLinked linked)),
      runTestM "an image that is cut short or changed is read or refused" $
        quickly . QC.forAll ((,,,) <$> genLinked <*> QC.choose (0, 5000) <*> QC.choose (0, 5000) <*> QC.arbitrary) $ \(linked, size, place, byte) ->
          let whole = image linked
              changed = withParts [(place `mod` BS.length whole, BS.singleton byte)] whole
           in readWhole (BS.take size whole) + readWhole changed >= 0,
      runTest "a file that is no image stays as it is" $
        allUnchanged ["", "MZ", "MZ and text that says C:\\nix\\store", BS.replicate 100 0],
      runTest "an image that names no DLL by a path stays as it is, signed or without slots" $
        allUnchanged
          [ image (program [byName "KERNEL32.dll"]) {linkedCertificate = Certificate},
            image (program [byName "KERNEL32.dll"]) {linkedSlots = WithoutSlots}
          ],
      runTest "a signed image with a path in the store is refused" $
        refusedFor "is signed" (image (program [sdl]) {linkedCertificate = Certificate}),
      runTest "a path in the store with no slot is refused by its name" $
        refusedFor "imports C:\\nix\\store\\aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-SDL3\\bin\\SDL3.dll and has no slot" (image (program [sdl]) {linkedSlots = WithoutSlots}),
      runTest "a slot that holds another DLL than its section says is refused" $
        refusedFor "does not match its imports at SDL3.dll" (image (program [Asked "SDL3.dll" "C:\\nix\\store\\aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-SDL2\\bin\\SDL2.dll"])),
      runTest "a slot with something after its name is refused" $
        refusedFor "does not match its imports at SDL3.dll" (image (program [Asked "SDL3.dll" "SDL3.dll\0left over"])),
      runTest "a section of another version is refused" $
        let made = image (program [sdl])
            (before, after) = BS.breakSubstring (BS.concat [le 4 3, le 4 slotBytes]) made
         in refusedFor "version 4" (before <> le 4 4 <> BS.drop 4 after),
      runTest "a slot that another begins in is refused, with a path in the store in one of them or in both" $
        refusedFor "has slots that overlap" (overlapping 1 sdl)
          `andThen` refusedFor "has slots that overlap" (overlapping 4 (Asked "SDL3.dll" ("\\\\?\\" <> sdlPath)))
    ]
  where
    sdl@(Asked _ sdlPath) = byPath "SDL3" "SDL3.dll"
    -- A program with this DLL, and with a second slot that begins this many
    -- bytes after the first.
    overlapping apart asked =
      let made = image (program [asked, Asked "SDL3.dll" ""])
          slotsAt = BS.length (fst (BS.breakSubstring (BS.concat [le 4 3, le 4 slotBytes]) made))
          firstSlot = importsAddress + 20 * 3 + 32
          second = le 4 (firstSlot + apart)
       in withParts [(importsAt + 20 + 12, second), (slotsAt + 16 + 8, second)] made
    allUnchanged = foldr (andThen . (\bytes -> assertEqual "bytes" (Right bytes) (revert inWindowsStore bytes))) Pass
    refusedFor reason bytes = case revert inWindowsStore bytes of
      Left refusal | reason `T.isInfixOf` refusal -> Pass
      outcome -> Fail (T.pack (show (BS.length <$> outcome)))

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

-- | The output that is bundled.
app :: StorePath
app = storePath 'a' "app"

appFile :: Place -> StoreFile
appFile = StoreFile app

-- | The DLL of the package with this letter.
dll :: Char -> FilePath -> StoreFile
dll letter name = StoreFile (storePath letter "library") ("bin" :| [name])

-- | A file that nothing else has the contents of, and that loads what it needs
-- with it.
runs :: ImageKind -> StoreFile -> [StoreFile] -> (StoreFile, Facts)
runs kind file needs = runsLater kind file needs []

-- | A file like that of 'runs', which loads the last of these files when it
-- first uses them.
runsLater :: ImageKind -> StoreFile -> [StoreFile] -> [StoreFile] -> (StoreFile, Facts)
runsLater kind file atStart atFirstUse = (file, Facts (T.pack (show file)) (Runs kind atStart atFirstUse))

-- | Files that need each other in any way: the facts, and the files of the
-- output among them.
genNeeds :: QC.Gen ([(StoreFile, Facts)], Set StoreFile)
genNeeds = do
  libraries <- traverse needing [(Library, file) | file <- shared]
  own <- traverse needing ([(Program, file) | file <- programs] <> [(Library, appFile ("bin" :| ["plugins", "plugin.dll"]))])
  pure (libraries <> own, Set.fromList (map fst own))
  where
    shared = [dll letter (letter : ".dll") | letter <- "bcdfg"]
    programs = [appFile ("bin" :| ["one.exe"]), appFile ("bin" :| ["two.exe"]), appFile ("libexec" :| ["three.exe"])]
    needing (kind, file) = runsLater kind file <$> QC.sublistOf shared <*> (take 1 <$> QC.shuffle shared)

-- | The files that these need, directly or through another, by going over all
-- of them until nothing is added.
closureOf :: (Facts -> [StoreFile]) -> [(StoreFile, Facts)] -> Set StoreFile -> Set StoreFile
closureOf needs facts files
  | grown == files = files
  | otherwise = closureOf needs facts grown
  where
    grown = files <> Set.fromList (concat [needs known | (file, known) <- facts, file `Set.member` files])

testBundlePlan :: IO [Bool]
testBundlePlan = do
  putStrLn "bundle/plan"
  sequence
    [ runTestM "a plan does not depend on the order in which files name what they need" $
        quickly . QC.forAll genNeeds $ \(facts, own) ->
          QC.forAll (traverse (\(file, known) -> (,) file <$> shuffled known) facts) $ \others ->
            planBundle (Map.fromList others) own QC.=== planBundle (Map.fromList facts) own,
      runTestM "a plan has the output's files in their places, beside each program what it and the plugin need, and beside the plugin what it needs that some program does not load at its start" $
        quickly . QC.forAll genNeeds $ \(facts, own) ->
          let ownOf kind = [(file, needsOf known) | (file, known) <- facts, file `Set.member` own, Runs found _ _ <- [factsRole known], found == kind]
              allNeeds = closureOf needsOf facts . Set.fromList
              loadsAtStart needed (file, _) = needed `Set.member` closureOf atStart facts (Set.singleton file)
              expected =
                [(filePlace file, file) | file <- Set.toList own]
                  <> [(filePlace file `beside` needed, needed) | (file, needs) <- ownOf Program, needed <- Set.toList (allNeeds (needs <> concatMap snd (ownOf Library)))]
                  <> [(filePlace file `beside` needed, needed) | (file, needs) <- ownOf Library, needed <- Set.toList (allNeeds needs), not (all (loadsAtStart needed) (ownOf Program))]
           in fmap Set.fromList (planBundle (Map.fromList facts) own) QC.=== Right (Set.fromList expected),
      runTest "two different DLLs of one name in one folder are refused, both named" $
        assertEqual
          "plan"
          (Left (Clash ("bin" :| ["gfx.dll"]) (dll 'b' "gfx.dll") (dll 'c' "gfx.dll")))
          (planned [runs Program appProgram [dll 'b' "gfx.dll", dll 'c' "gfx.dll"], runs Library (dll 'b' "gfx.dll") [], runs Library (dll 'c' "gfx.dll") []]),
      runTest "two DLLs of one name with the same contents are one" $
        assertEqual
          "plan"
          (Right [("bin" :| ["app.exe"], appProgram), ("bin" :| ["gfx.dll"], dll 'b' "gfx.dll")])
          (planned [runs Program appProgram [dll 'b' "gfx.dll", dll 'c' "GFX.dll"], (dll 'b' "gfx.dll", Facts "same" (Runs Library [] [])), (dll 'c' "GFX.dll", Facts "same" (Runs Library [] []))]),
      runTest "a DLL whose name another file has in other letters is refused" $
        assertEqual
          "plan"
          (Left (Clash ("bin" :| ["gfx.dll"]) (appFile ("bin" :| ["GFX.DLL"])) (dll 'b' "gfx.dll")))
          (planned [runs Program appProgram [dll 'b' "gfx.dll"], runs Library (appFile ("bin" :| ["GFX.DLL"])) [], runs Library (dll 'b' "gfx.dll") []]),
      runTest "a DLL of the output that a program asks for by its path has what it needs beside the program alone" $
        let core = appFile ("lib" :| ["core.dll"])
         in assertEqual
              "plan"
              (Right [("bin" :| ["app.exe"], appProgram), ("bin" :| ["core.dll"], core), ("bin" :| ["gfx.dll"], dll 'b' "gfx.dll"), ("lib" :| ["core.dll"], core)])
              (planned [runs Program appProgram [core], runs Library core [dll 'b' "gfx.dll"], runs Library (dll 'b' "gfx.dll") []]),
      runTest "a DLL that every program loads at its start, itself or through another DLL, is not copied beside a plugin that needs it" $
        assertEqual
          "beside the plugin"
          (Right ["plugin.dll"])
          (besidePlugin [runs Program appProgram [dll 'b' "gfx.dll"], runs Program otherProgram [dll 'c' "codec.dll"], runs Library (dll 'c' "codec.dll") [dll 'b' "gfx.dll"]]),
      runTest "a DLL that one of two programs does not load is copied beside a plugin that needs it" $
        assertEqual
          "beside the plugin"
          (Right ["gfx.dll", "plugin.dll"])
          (besidePlugin [runs Program appProgram [dll 'b' "gfx.dll"], runs Program otherProgram []]),
      runTest "a DLL that a program loads when it first uses it is copied beside a plugin that needs it" $
        assertEqual
          "beside the plugin"
          (Right ["gfx.dll", "plugin.dll"])
          (besidePlugin [runsLater Program appProgram [] [dll 'b' "gfx.dll"]]),
      runTest "an output without a program has what its DLL needs beside the DLL" $
        assertEqual
          "plan"
          (Right [("lib" :| ["app.dll"], appFile ("lib" :| ["app.dll"])), ("lib" :| ["gfx.dll"], dll 'b' "gfx.dll")])
          (planned [runs Library (appFile ("lib" :| ["app.dll"])) [dll 'b' "gfx.dll"], runs Library (dll 'b' "gfx.dll") []]),
      runTest "a path in the store is found with the store's folder in any case of its letters and with either separator" $
        assertEqual
          "found"
          (replicate 4 (Just (dll 'b' "gfx.dll")))
          ( map
              (inStore windowsStoreDir)
              [ "C:\\nix\\store\\" <> package <> "\\bin\\gfx.dll",
                "c:/Nix/STORE/" <> package <> "/bin/gfx.dll",
                "C:\\nix\\store\\" <> package <> "\\bin\\\\gfx.dll",
                "\\\\?\\C:\\nix\\store\\" <> package <> "\\bin\\gfx.dll"
              ]
          ),
      runTest "a name, another path and a path out of its package are not in the store" $
        assertEqual
          "found"
          []
          ( mapMaybe
              (inStore windowsStoreDir)
              [ "gfx.dll",
                "C:\\Windows\\System32\\gfx.dll",
                "C:\\nix\\store\\gfx.dll",
                "C:\\nix\\store\\" <> package,
                "C:\\nix\\store\\" <> BC.map toUpper package <> "\\bin\\gfx.dll",
                "C:\\nix\\store\\" <> package <> "\\..\\gfx.dll",
                "C:\\nix\\store\\" <> package <> "\\D:\\gfx.dll"
              ]
          )
    ]
  where
    appProgram = appFile ("bin" :| ["app.exe"])
    otherProgram = appFile ("bin" :| ["other.exe"])
    -- What a plan has in the folder of a plugin that needs gfx.dll, given the
    -- programs of the output and what they need.
    besidePlugin others = (\plan -> [NE.last place | (place, _) <- plan, NE.head place == "plugins"]) <$> planned (runs Library (appFile ("plugins" :| ["plugin.dll"])) [dll 'b' "gfx.dll"] : runs Library (dll 'b' "gfx.dll") [] : others)
    atStart known = case factsRole known of
      Plain -> []
      Runs _ needs _ -> needs
    -- The plan of an output that holds every file here of its own.
    planned facts = planBundle (Map.fromList facts) (Set.fromList [file | (file, _) <- facts, filePackage file == app])
    package = BC.replicate 32 'b' <> "-library"
    beside place file = NE.prependList (NE.init place) (NE.last (filePlace file) :| [])
    shuffled known = case factsRole known of
      Plain -> pure known
      Runs kind needs later -> (\order laterOrder -> known {factsRole = Runs kind order laterOrder}) <$> QC.shuffle needs <*> QC.shuffle later

-- ---------------------------------------------------------------------------
-- Folders
-- ---------------------------------------------------------------------------

-- | Every file below a folder, by its path from there.
filesUnder :: FilePath -> IO [FilePath]
filesUnder folder = sort . concat <$> (traverse below =<< Dir.listDirectory folder)
  where
    below name = do
      isFolder <- Dir.doesDirectoryExist (folder </> name)
      if isFolder then map (name </>) <$> filesUnder (folder </> name) else pure [name]

-- | Bundles of packages in a store of files that are written here.  A store
-- path is a folder with a name, so this runs on every system.
testBundleFolder :: IO [Bool]
testBundleFolder = do
  putStrLn "bundle/folder"
  canLink <- symlinksAvailable
  tmpBase <- Dir.getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-bundle"
      storeDir = StoreDir (root </> "store")
      gfx = storePath 'b' "gfx-1.0"
      codec = storePath 'c' "codec-2.0"
      broken = storePath 'd' "broken"
      plugin = storePath 'f' "plugin-3.0"
      clashing = storePath 'g' "clashing"
      gfxDll = StoreFile gfx ("bin" :| ["gfx.dll"])
      codecDll = StoreFile codec ("bin" :| ["codec.dll"])
      asksFor name file = Asked name (BC.pack (storeFilePath storeDir file))
      held = BC.pack . storePathToFilePath storeDir
      appImage = program [byName "KERNEL32.dll", asksFor "gfx.dll" gfxDll, driver]
      bundledApp = program [byName "KERNEL32.dll", byName "gfx.dll", driver]
      driver = Asked "driver.dll" "C:\\driver\\driver.dll"
      gfxImage = library [asksFor "codec.dll" codecDll]
      codecImage = library [byName "KERNEL32.dll"]
      packageFiles =
        [ (appFile ("bin" :| ["app.exe"]), image appImage),
          (appFile ("share" :| ["data.txt"]), "read from " <> held codec),
          (appFile ("share" :| ["more.txt"]), "and from " <> held codec),
          (appFile ("share" :| ["wide.txt"]), BC.intersperse '\0' (held gfx)),
          (appFile ("share" :| ["licenses", "app", "LICENSE"]), "app's"),
          (appFile ("nix-support" :| ["runtime-dlls"]), BC.pack (storeFilePath storeDir (StoreFile plugin ("bin" :| ["plugin.dll"]))) <> "\n"),
          (StoreFile plugin ("share" :| ["licenses", "plugin", "LICENSE"]), "plugin's"),
          (gfxDll, image gfxImage),
          (StoreFile gfx ("include" :| ["gfx.h"]), "int gfx(void);"),
          (StoreFile gfx ("share" :| ["licenses", "gfx", "LICENSE"]), "gfx's"),
          (codecDll, image codecImage),
          (StoreFile codec ("share" :| ["licenses", "codec", "COPYING"]), "codec's"),
          (StoreFile broken ("bin" :| ["broken.exe"]), image (program [asksFor "none.dll" (StoreFile gfx ("bin" :| ["none.dll"]))])),
          (StoreFile clashing ("bin" :| ["app.exe"]), image appImage),
          (StoreFile clashing ("bin" :| ["gfx.dll", "readme.txt"]), "a file in a folder with a DLL's name")
        ]
      references = Map.fromList [(app, Set.fromList [app, gfx, codec]), (gfx, Set.fromList [codec])]
      queries =
        StoreQueries
          { sqValidPaths = pure,
            sqReferences = \path -> pure (Right (Map.findWithDefault Set.empty path references)),
            sqValidDerivers = \_ -> pure (Right DeriversUnknown)
          }
      bundle = bundleOutput testLogger storeDir queries
      write (file, contents) = do
        let path = storeFilePath storeDir file
        Dir.createDirectoryIfMissing True (takeDirectory path)
        BS.writeFile path contents
      linkedProgram = "bin" </> "linked.exe"
      expected =
        [ ("bin" </> "app.exe", image bundledApp),
          ("bin" </> "gfx.dll", image (asLinked gfxImage)),
          ("bin" </> "codec.dll", image codecImage),
          ("share" </> "data.txt", "read from " <> held codec),
          ("share" </> "more.txt", "and from " <> held codec),
          ("share" </> "wide.txt", BC.intersperse '\0' (held gfx)),
          ("share" </> "licenses" </> "app" </> "LICENSE", "app's"),
          ("share" </> "licenses" </> "gfx" </> "LICENSE", "gfx's"),
          ("share" </> "licenses" </> "codec" </> "COPYING", "codec's"),
          ("share" </> "licenses" </> "plugin" </> "LICENSE", "plugin's")
        ]
          <> [(linkedProgram, image bundledApp) | canLink]
      asksOutside path = T.pack path <> " asks for a DLL by the path C:\\driver\\driver.dll, which may not be there on another PC"
      holds files storePathHeld = T.pack files <> " the store path " <> T.pack (storePathToFilePath storeDir storePathHeld) <> "; if a program reads it, the program may not run on another PC"
  bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $ do
    traverse_ write packageFiles
    when canLink (Dir.createFileLink "app.exe" (storePathToFilePath storeDir app </> linkedProgram))
    sequence
      [ runTestM "a bundle has the output's files, each DLL it needs beside the program, and their license files" $ do
          -- Under a folder that is not there yet, and named as a shell
          -- completes a folder's name.
          let folder = root </> "new" </> "bundle"
          outcome <- bundle app (addTrailingPathSeparator folder)
          written <- filesUnder folder >>= traverse (\path -> (,) path <$> BS.readFile (folder </> path))
          pure $
            assertEqual "files" (sort expected) written
              `andThen` assertEqual
                "notes"
                ( Right
                    ( map (asksOutside . (folder </>)) (("bin" </> "app.exe") : [linkedProgram | canLink])
                        <> [ holds (folder </> "share" </> "wide.txt" <> " holds") gfx,
                             holds (folder </> "share" </> "data.txt" <> " and 1 other file hold") codec
                           ]
                    )
                )
                outcome,
        runTestM "a DLL that is not there is refused, with what needs it, and no folder is made" $ do
          let folder = root </> "refused"
          outcome <- bundle broken folder
          made <- Dir.doesPathExist folder
          pure $
            assertEqual "made" False made
              `andThen` assertEqual
                "refusal"
                (Left (T.pack (storeFilePath storeDir (StoreFile broken ("bin" :| ["broken.exe"]))) <> " needs " <> T.pack (storeFilePath storeDir (StoreFile gfx ("bin" :| ["none.dll"]))) <> ", which is not there"))
                outcome,
        runTestM "a folder that is there is refused and keeps its files" $ do
          let folder = root </> "taken"
          Dir.createDirectory folder
          BS.writeFile (folder </> "mine.txt") "mine"
          before <- freeFolder folder
          outcome <- try (bundle app folder)
          kept <- filesUnder folder
          pure $
            assertLeft "before" before
              `andThen` assertEqual "kept" ["mine.txt"] kept
              `andThen` case outcome of
                Left (failure :: IOException) | isAlreadyExistsError failure -> Pass
                other -> Fail (T.pack (show other)),
        -- The DLL goes where the output has a folder of its name, so writing
        -- fails after the program and the DLL are there.
        runTestM "a bundle that cannot be written whole leaves no folder" $ do
          let folder = root </> "partial"
          outcome <- try (bundle clashing folder)
          made <- Dir.doesPathExist folder
          pure $
            assertEqual "made" False made
              `andThen` case outcome of
                Left (_ :: IOException) -> Pass
                Right other -> Fail (T.pack (show other)),
        runTestM "a folder that is not there is free, and an empty name is refused" $ do
          free <- freeFolder (root </> "nothing")
          empty <- freeFolder ""
          pure (assertEqual "free" (Right ()) free `andThen` assertLeft "empty" empty)
      ]

-- ---------------------------------------------------------------------------
-- The command
-- ---------------------------------------------------------------------------

-- | @nova-nix bundle@ through the real CLI, which works on Windows only.
testBundleCLI :: IO [Bool]
testBundleCLI = withTestShell $ \shell -> do
  putStrLn "cli/bundle"
  projectDir <- Dir.getCurrentDirectory
  tmpBase <- Dir.getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-bundle"
      store = ["--store", root </> "store"]
      parsed = fmap Cli.optCommand . Cli.parseArgs
      gfxImage = library [byName "KERNEL32.dll"]
      expression =
        T.unpack
          ( "derivation { name = \"app\"; system = builtins.currentSystem; "
              <> hostToolsAttrs
              <> "builder = "
              <> nixQuotedPath (T.unpack shell)
              <> "; program = ./app.exe; args = [ \"-c\" \"mkdir $out $out/bin; cat \\\"$program\\\" > $out/bin/app.exe\" ]; }"
          )
  environment <- isolatedStoreEnvironment root
  -- cabal finds the project from the directory it runs in, so the project is
  -- named.
  let run args = Proc.readCreateProcessWithExitCode ((Proc.proc "cabal" (["run", "-v0", "--project-dir", projectDir, "exe:nova-nix", "--"] <> args)) {Proc.env = Just environment, Proc.cwd = Just root}) ""
      written = lines . filter (/= '\r')
  parses <-
    runTest "bundle takes build's targets, and a folder for what it makes" $
      assertEqual "no target" (Right (Cli.CmdBundle (Cli.FromSource (Cli.TargetFile ".") Nothing) Nothing)) (parsed ["bundle"])
        `andThen` assertEqual "a package and a folder" (Right (Cli.CmdBundle (Cli.FromSource (Cli.TargetFile "f.nix") (Just (Cli.AttributeFlag "app"))) (Just "out"))) (parsed ["bundle", "f.nix", "-A", "app", "-o", "out"])
        `andThen` assertEqual "the last folder wins" (Right (Cli.CmdBundle (Cli.FromSource (Cli.TargetExpr "1") Nothing) (Just "b"))) (parsed ["bundle", "-o", "a", "--expr", "1", "--out-dir", "b"])
        `andThen` assertEqual "no link" (Left "unknown bundle flag: --no-out-link") (parsed ["bundle", "--no-out-link"])
  ran <- bracket_ (forceRemoveIfExists root >> Dir.createDirectoryIfMissing True (root </> "gfx" </> "bin")) (forceRemoveIfExists root) $ case currentHost of
    PosixHost -> do
      refused <- run ["bundle", "--expr", "1"]
      pure
        <$> runTest
          "bundle says that it works on Windows only"
          (assertEqual "run" (ExitFailure 1, "", "error: nova-nix bundle makes a folder of Windows programs, and works on Windows only\n") refused)
    WindowsHost -> do
      BS.writeFile (root </> "gfx" </> "bin" </> "gfx.dll") (image gfxImage)
      added@(_, addedLines, _) <- run (["store", "add"] <> store <> [root </> "gfx"])
      let appImage = program [Asked "gfx.dll" (BC.pack (concat (written addedLines) </> "bin" </> "gfx.dll"))]
          bundling = run (["bundle", "--expr", expression] <> store)
      BS.writeFile (root </> "app.exe") (image appImage)
      made@(code, printed, _) <- bundling
      files <- if code == ExitSuccess then filesUnder (root </> defaultFolder) >>= traverse (\path -> (,) path <$> BS.readFile (root </> defaultFolder </> path)) else pure []
      again@(againCode, _, againSaid) <- bundling
      sequence
        [ runTest "bundle makes the folder ./result-bundle from what it builds, with the DLL from the store beside the program" $
            if code == ExitSuccess && written printed == [defaultFolder] && files == [("bin" </> "app.exe", image (asLinked appImage)), ("bin" </> "gfx.dll", image gfxImage)]
              then Pass
              else Fail (T.pack (show (added, made, map fst files))),
          runTest "bundle refuses a folder that is there already" $
            if againCode == ExitFailure 1 && written againSaid == ["error: result-bundle is there already, and a bundle goes into a new folder"]
              then Pass
              else Fail (T.pack (show again))
        ]
  pure (parses : ran)
