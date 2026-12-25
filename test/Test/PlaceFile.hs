-- | Files placed at their store paths ("Nix.Store.Tree"'s 'placeFile', and
-- the derivations "Nix.Store" writes through it): by several evaluations at
-- the same moment, over whatever is at the path, and watched while they are
-- written.
module Test.PlaceFile
  ( testPlaceFileIO,
    testPlaceFileTogether,

    -- * Shared with the tests of trees
    writers,
    privateNames,
  )
where

import Control.Concurrent.Async (Async, poll, wait, withAsync)
import Control.Exception (bracket, bracket_, catch, throwIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Either (lefts)
import Data.Foldable (for_, traverse_)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (for)
import DirDacl (withFileHeldToDelete)
import Nix.Derivation (Derivation (..), toATerm)
import Nix.Hash (FileIngestionMethod (..), makeFixedOutputPath, makeTextPath, sha256Algo, sha256Digest)
import Nix.Store (Store (..), canonicalizeMetadata, closeStore, isValid, openStore, registrationFor, writeDrvAterm, writeDrvClosure, writeEvalClosure)
import Nix.Store.DB (PathInfo (..), PathRegistration (..), queryPathInfo)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Metadata (readOnlyPermissions)
import Nix.Store.Optimise (fileNames)
import Nix.Store.Path (StoreDir (..), StoreWriteMode (..), defaultStoreDir, storePathToFilePath, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Store.Tree (placeFile, removeTree)
import qualified System.Directory as Dir
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError)
import Test.Harness (TestResult (..), andThen, assertEqual, canonicalAs, forceRemoveIfExists, runTestM, runTogether, simpleTestDrv, symlinksAvailable, testLogger)
import qualified Test.QuickCheck as QC

-- | How many evaluations write at once, each with a store handle and a
-- thread of its own.
writers :: Int
writers = 4

-- | How many times the evaluations write the same texts, and the same
-- closures, together.
textRounds, closureRounds :: Int
textRounds = 90
closureRounds = 15

-- | The size of each of those texts in bytes, about a derivation's.
textBytes :: Int
textBytes = 6000

-- | How many derivations a closure has.
closureSize :: Int
closureSize = 6

-- | How many files are watched while they are written, and the size of each
-- in bytes, which takes the system long enough to write that a file written
-- at its path is seen before it is whole.
watchedFiles, watchedBytes :: Int
watchedFiles = 8
watchedBytes = 8 * 1024 * 1024

testPlaceFileIO :: IO [Bool]
testPlaceFileIO = do
  putStrLn "store/place-file"
  canLink <- symlinksAvailable
  sequence
    [ runTestM "what an evaluation wrote is registered while another process holds each file for the right to delete it" $
        inRoot registerWhileHeld,
      runTestM "a placed file holds its bytes with canonical metadata whatever was at its path, and placing it again keeps that file" $
        inRoot (`replaceAnything` canLink)
    ]

-- | Files placed in parallel, on as many capabilities as 'writers'.
testPlaceFileTogether :: IO [Bool]
testPlaceFileTogether = do
  putStrLn "store/place-file-together"
  sequence
    [ runTestM "evaluations that write the same derivation at the same moment all succeed, whatever is at its path, and leave the one right file" $
        inRoot writeSameTexts,
      runTestM "evaluations that write and register the same closure at the same moment all succeed, and each path is registered with the NAR hash and size of its file" $
        inRoot writeSameClosures,
      runTestM "a file is at its path only whole and with its final metadata" $
        inRoot watchFiles
    ]

-- | Run an action with an empty directory, which is removed after it.
inRoot :: (FilePath -> IO a) -> IO a
inRoot action = do
  tmpBase <- Dir.getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-place-file"
  bracket_ (forceRemoveIfExists root *> Dir.createDirectoryIfMissing True root) (forceRemoveIfExists root) (action root)

-- | Write one text through every store at once, over and over, each time at a
-- path of its own that holds nothing, other bytes or a directory.
writeSameTexts :: FilePath -> IO TestResult
writeSameTexts root = withStores root $ \stores -> do
  let sd = StoreDir root
      texts = [(n, StorePath (T.replicate 32 "f") ("text-" <> shown n <> ".drv")) | n <- [1 .. textRounds]]
      bytesOf n = "text " <> BS8.pack (show n) <> BS8.replicate textBytes 'x'
      befores = cycle [Nothing, Just (FileBefore PlainFile "half", Sealed), Just (DirectoryBefore ["entry"], Sealed)]
  outcomes <- for (zip texts befores) $ \((n, sp), before) -> do
    traverse_ (uncurry (arrange root (storePathToFilePath sd sp))) before
    runTogether [writeDrvAterm store sp (bytesOf n) | store <- stores]
  written <- for texts $ \(n, sp) -> holds (bytesOf n) (storePathToFilePath sd sp)
  pure (assertEqual "the writes that failed" [] (lefts (concat outcomes)) `andThen` foldr andThen Pass written)

-- | Write and register one closure through every store at once, over and
-- over, each time a closure of its own.
writeSameClosures :: FilePath -> IO TestResult
writeSameClosures root = withStores root $ \stores -> do
  let sd = StoreDir root
      closures = map closureOf [1 .. closureRounds]
  outcomes <- for closures $ \closure -> runTogether [writeDrvClosure store closure | store <- stores]
  written <- for (concat closures) $ \(sp, _, aterm) -> do
    held <- holds aterm (storePathToFilePath sd sp)
    registered <- for (take 1 stores) $ \store -> do
      info <- queryPathInfo (stDB store) sp
      onDisk <- registrationFor store sp Nothing []
      pure (assertEqual (spName sp <> ": NAR hash and size") (Just (prNarHash onDisk, prNarSize onDisk)) ((\row -> (piNarHash row, piNarSize row)) <$> info))
    pure (foldr andThen held registered)
  left <- privateNames root
  pure $
    assertEqual "the writes that failed" [] (lefts (concat outcomes))
      `andThen` foldr andThen Pass written
      `andThen` assertEqual "private names left in the store" [] left

-- | Register a closure, a text and a fetched file while each of their files
-- is held as a process that has just moved it to its path holds it.
registerWhileHeld :: FilePath -> IO TestResult
registerWhileHeld root = bracket (openStore testLogger (StoreDir root)) closeStore $ \store ->
  case (,) <$> makeTextPath "held-text" digest [] <*> makeFixedOutputPath "held-file" sha256Algo FlatIngestion digest of
    Left _ -> pure (Fail "a name makes no store path")
    Right (text, fetched) -> do
      let closure = closureOf 1
          written = [sp | (sp, _, _) <- closure] <> [text, fetched]
          pathOf = storePathToFilePath (StoreDir root)
          modes = [(text, WriteText), (fetched, WriteFlat)]
          storeWrites = Map.fromList [(storePathToText defaultStoreDir sp, ([], mode)) | (sp, mode) <- modes]
      for_ closure $ \(sp, _, aterm) -> writeDrvAterm store sp aterm
      for_ modes $ \(sp, _) -> placeFile testLogger (pathOf sp) contents
      foldr (withFileHeldToDelete . pathOf) (writeEvalClosure store storeWrites closure) written
      registered <- traverse (isValid store) written
      pure (assertEqual "each path is registered" (map (const True) written) registered)
  where
    contents = "written by an evaluation"
    digest = sha256Digest contents

-- | A closure of derivations, each but the first with the one before it as
-- its input, which no closure of another number shares a path with.
closureOf :: Int -> [(StorePath, Derivation, BS.ByteString)]
closureOf n = zipWith member paths (Nothing : map Just paths)
  where
    paths = [StorePath (T.replicate 32 "c") ("closure-" <> shown n <> "-" <> shown place <> ".drv") | place <- [1 .. closureSize]]
    member sp input =
      let drv = simpleTestDrv {drvInputDrvs = maybe Map.empty (`Map.singleton` ["out"]) input}
       in (sp, drv, toATerm drv)

-- | Place files one after another, and look at the path of each until it is
-- placed: whatever is there is canonical, which a file is given last.
watchFiles :: FilePath -> IO TestResult
watchFiles root = do
  let bytes = BS8.replicate watchedBytes 'x'
  watched <- for [1 .. watchedFiles] $ \n -> do
    let path = root </> ("watched-" <> show n)
    withAsync (placeFile testLogger path bytes) (watch path)
  pure (foldr andThen Pass watched)
  where
    watch :: FilePath -> Async () -> IO TestResult
    watch path placing = do
      ended <- poll placing
      seen <- canonicalAs readOnlyPermissions path `catch` absent
      case (seen, ended) of
        (Fail _, _) -> seen <$ wait placing
        (Pass, Nothing) -> watch path placing
        (Pass, Just _) -> wait placing *> canonicalAs readOnlyPermissions path
    absent failure
      | isDoesNotExistError failure = pure Pass
      | otherwise = throwIO failure

-- | Place files over what may be at a path, and each again over itself.
replaceAnything :: FilePath -> Bool -> IO TestResult
replaceAnything root canLink = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
    QC.forAll genBytes $ \bytes ->
      QC.forAll (genBefore canLink bytes) $ \before -> QC.ioProperty $ do
        let path = root </> "placed"
        traverse_ (uncurry (arrange root path)) before
        placeFile testLogger path bytes
        first <- holds bytes path
        (placed, _) <- fileNames path
        placeFile testLogger path bytes
        second <- holds bytes path
        (again, _) <- fileNames path
        left <- privateNames root
        removeTree path
        pure . asProperty $
          first
            `andThen` second
            `andThen` assertEqual "the file that is kept" placed again
            `andThen` assertEqual "private names left" [] left
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | What a test puts at a path before it places a file there.
data Before
  = FileBefore !Marked !BS.ByteString
  | -- | A directory with files of these names.
    DirectoryBefore ![FilePath]
  | -- | A link to a file with these bytes.
    LinkBefore !BS.ByteString
  deriving (Show)

-- | Whether a file is marked executable.
data Marked = PlainFile | ExecutableFile
  deriving (Show)

-- | Whether what is put at a path is given canonical metadata.
data Finish = Unsealed | Sealed
  deriving (Show)

-- | Put what is given at the path.  What a link leads to is beside it.
arrange :: FilePath -> FilePath -> Before -> Finish -> IO ()
arrange root path before finish = do
  case before of
    FileBefore marked bytes -> do
      BS.writeFile path bytes
      case marked of
        PlainFile -> pure ()
        ExecutableFile -> ExecBit.markExecutable path
    DirectoryBefore names -> do
      Dir.createDirectory path
      for_ names $ \name -> BS.writeFile (path </> name) "entry"
    LinkBefore bytes -> do
      let target = root </> "linked-to"
      BS.writeFile target bytes
      Dir.createFileLink target path
  case finish of
    Unsealed -> pure ()
    Sealed -> canonicalizeMetadata path

genBytes :: QC.Gen BS.ByteString
genBytes = BS8.pack <$> QC.listOf (QC.choose ('a', 'z'))

-- | Nothing, or something a file of the bytes given is placed over: the
-- bytes themselves, the start of them, other bytes, a directory, or a link
-- where the host can make one.
genBefore :: Bool -> BS.ByteString -> QC.Gen (Maybe (Before, Finish))
genBefore canLink bytes = QC.frequency [(1, pure Nothing), (9, Just <$> ((,) <$> before <*> QC.elements [Unsealed, Sealed]))]
  where
    before = QC.oneof ([file, DirectoryBefore <$> QC.sublistOf ["one", "two"]] <> [pure (LinkBefore bytes) | canLink])
    file = FileBefore <$> QC.elements [PlainFile, ExecutableFile] <*> QC.oneof [pure bytes, (`BS.take` bytes) <$> QC.choose (0, BS.length bytes), genBytes]

-- | Whether the path holds a file of the bytes, with canonical metadata and
-- not executable, and is no link.
holds :: BS.ByteString -> FilePath -> IO TestResult
holds bytes path = do
  linked <- Dir.pathIsSymbolicLink path
  contents <- BS.readFile path
  executable <- ExecBit.isExecutable path
  sealed <- canonicalAs readOnlyPermissions path
  pure $
    assertEqual (T.pack path <> ": a link, executable, as many bytes") (False, False, BS.length bytes) (linked, executable, BS.length contents)
      `andThen` assertEqual (T.pack path <> ": the bytes are right") True (contents == bytes)
      `andThen` sealed

-- | The names in a directory that a file has before it is placed.
privateNames :: FilePath -> IO [FilePath]
privateNames directory = filter ("tmp-" `isPrefixOf`) <$> Dir.listDirectory directory

-- | Run an action with as many handles of the store as evaluations write at
-- once, opened one after another.
withStores :: FilePath -> ([Store] -> IO a) -> IO a
withStores root = bracket (traverse (const (openStore testLogger (StoreDir root))) [1 .. writers]) (traverse_ closeStore)

shown :: Int -> Text
shown = T.pack . show

asProperty :: TestResult -> QC.Property
asProperty result = case result of
  Pass -> QC.property True
  Fail reason -> QC.counterexample (T.unpack reason) False
