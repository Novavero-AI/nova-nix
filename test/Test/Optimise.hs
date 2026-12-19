-- | Tests of the store's optimisation: the links directory, the walk that
-- links a path's files, the optimisation of what the store adds, and the
-- collection's removal of the links no path uses.
module Test.Optimise
  ( testOptimisePure,
    testOptimiseIO,
  )
where

import Control.Exception (bracket)
import Control.Monad (forM_)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Store
  ( AutoOptimise (..),
    GcResults (..),
    PathInfo (..),
    Store (..),
    StoreDir (..),
    addToStore,
    canonicalizeMetadata,
    closeStore,
    collectGarbage,
    gcRootsDir,
    isValid,
    linksDirName,
    openStore,
    queryPathInfo,
    registerPaths,
    registrationFor,
    storePathBasename,
    storePathToFilePath,
    volumeCaseHack,
  )
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Optimise (FileIdentity, OptimiseStats (..), fileNames, inAppBundle, linkName, linksDirectory, optimiseStore, optimiseSummaryLine, renderSize)
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Store.TreeWalk (freesBytes)
import NovaCache.Hash (NixHash, formatNixHash)
import qualified System.Directory as Dir
import System.FilePath (takeDirectory, (</>))
import qualified System.Info as SI
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, runTest, runTestM, symlinksAvailable, textLogger)

-- | What needs no store.
testOptimisePure :: IO [Bool]
testOptimisePure = do
  putStrLn "store/optimise (pure)"
  sequence
    [ runTest "a size is rendered as upstream renders one" $
        assertEqual
          "sizes"
          ["0.0 KiB", "0.0 KiB", "0.1 KiB", "0.2 KiB", "1.0 KiB", "1.0 KiB", "2.0 KiB", "1024.0 KiB", "1024.0 MiB", "1.0 GiB", "-4.0 KiB"]
          (map renderSize [0, 6, 100, 256, 1024, 1025, 2048, 1048576, 1073741824, 1025 * 1048576, -4096]),
      runTest "the summary of an optimisation is upstream's line" $
        assertEqual "summary" "0.0 KiB freed by hard-linking 1 files" (optimiseSummaryLine (OptimiseStats 1 6))
          `andThen` assertEqual "nothing" "0.0 KiB freed by hard-linking 0 files" (optimiseSummaryLine mempty),
      runTest "a path inside an application bundle's Contents is one upstream does not link on macOS" $
        assertEqual
          "bundled"
          [True, True, False, False, False, False]
          ( map
              inAppBundle
              [ "/nix/store/x-a/Applications/Foo.app/Contents/Info.plist",
                "/nix/store/x-a/Foo.app/Contents/Resources",
                "/nix/store/x-a/Foo.app/Contents",
                "/nix/store/x-a/Foo.app/Contents/",
                "/nix/store/x-a/Foo.app/ContentsX/y",
                "/nix/store/x-a/Foo.app/Contents/a\nb"
              ]
          ),
      runTest "a removal frees a file with one or two names, and not one with more" $
        assertEqual "frees" [True, True, False] (map freesBytes [1 :: Integer, 2, 3])
    ]

-- | What runs over a store in a scratch directory.
testOptimiseIO :: IO [Bool]
testOptimiseIO = do
  putStrLn "store/optimise"
  canLink <- symlinksAvailable
  sequence
    [ runTestM "store optimise links two paths' identical files to one file named for its NAR hash in .links" $
        inStore $ \store -> do
          let one = lettered 'a' "one"
              two = lettered 'b' "two"
          plant store one [("f", "hello\n", Plain)]
          plant store two [("f", "hello\n", Plain)]
          hash <- fileHash store (inPath store one "f")
          let entry = linksDirectory (stDir store) </> linkName hash
          (stats, said) <- logged store optimiseStore
          names <- traverse fileNames [inPath store one "f", inPath store two "f", entry]
          listed <- Dir.listDirectory (linksDirectory (stDir store))
          pure $
            assertEqual "stats" (OptimiseStats 1 6) stats
              `andThen` assertEqual "one file" True (oneFile names)
              `andThen` assertEqual "three names" [3, 3, 3] (map snd names)
              `andThen` assertEqual "the links directory" [linkName hash] listed
              `andThen` assertEqual "said" ["0.0 KiB freed by hard-linking 1 files"] said,
      runTestM "an optimised path keeps its NAR hash" $
        inStore $ \store -> do
          let one = lettered 'a' "one"
              two = lettered 'b' "two"
          plant store one [("f", "same bytes\n", Plain), ("g", "other bytes\n", Plain)]
          plant store two [("f", "same bytes\n", Plain), ("h", "other bytes\n", Plain)]
          before <- traverse (pathHash store) [one, two]
          (stats, _) <- logged store optimiseStore
          after <- traverse (pathHash store) [one, two]
          recorded <- traverse (fmap (fmap piNarHash) . queryPathInfo (stDB store)) [one, two]
          pure $
            assertEqual "stats" (OptimiseStats 2 23) stats
              `andThen` assertEqual "hashes" before after
              `andThen` assertEqual "recorded" (map Just before) recorded,
      runTestM "an executable file and a plain one with the same bytes are not linked" $
        inStore $ \store -> do
          let one = lettered 'a' "plain"
              two = lettered 'b' "executable"
          plant store one [("f", "#!/bin/sh\n", Plain)]
          plant store two [("f", "#!/bin/sh\n", Executable)]
          (stats, _) <- logged store optimiseStore
          names <- traverse fileNames [inPath store one "f", inPath store two "f"]
          listed <- Dir.listDirectory (linksDirectory (stDir store))
          pure $
            assertEqual "stats" (OptimiseStats 0 0) stats
              `andThen` assertEqual "two files" False (oneFile names)
              `andThen` assertEqual "an entry for each" 2 (length listed),
      runTestM "a file its owner may write is passed over with upstream's warning" $
        inStore $ \store -> do
          let one = lettered 'a' "canonical"
              two = lettered 'b' "writable"
              writable = inPath store two "f"
          plant store one [("f", "bytes\n", Plain)]
          plant store two [("f", "bytes\n", Plain)]
          permissions <- Dir.getPermissions writable
          Dir.setPermissions writable (Dir.setOwnerWritable True permissions)
          (stats, said) <- logged store optimiseStore
          names <- traverse fileNames [inPath store one "f", writable]
          pure $
            assertEqual "stats" (OptimiseStats 0 0) stats
              `andThen` assertEqual "two files" False (oneFile names)
              `andThen` assertEqual "said" ["warning: skipping suspicious writable file '\"" <> T.pack writable <> "\"'", "0.0 KiB freed by hard-linking 0 files"] said,
      runTestM "a second optimisation links nothing more" $
        inStore $ \store -> do
          forM_ [lettered 'a' "one", lettered 'b' "two", lettered 'c' "three"] $ \path -> plant store path [("f", "shared\n", Plain)]
          (first, _) <- logged store optimiseStore
          (second, said) <- logged store optimiseStore
          pure $
            assertEqual "first" (OptimiseStats 2 14) first
              `andThen` assertEqual "second" (OptimiseStats 0 0) second
              `andThen` assertEqual "said" ["0.0 KiB freed by hard-linking 0 files"] said,
      runTestM "a symlink is linked on Linux alone" $
        if not canLink
          then Pass <$ putStrLn "  SKIP  this system makes no symlinks for this process"
          else inStore $ \store -> do
            let one = lettered 'a' "one"
                two = lettered 'b' "two"
            forM_ [one, two] $ \path -> plant store path [("l", "target", Link)]
            (stats, _) <- logged store optimiseStore
            names <- traverse fileNames [inPath store one "l", inPath store two "l"]
            let linked = SI.os == "linux"
            pure $
              assertEqual "stats" (if linked then OptimiseStats 1 6 else OptimiseStats 0 0) stats
                `andThen` assertEqual "one link" linked (oneFile names),
      runTestM "on macOS nothing inside an application bundle's Contents is linked" $
        inStore $ \store -> do
          let one = lettered 'a' "one"
              two = lettered 'b' "two"
              bundled = "Foo.app/Contents/Info.plist"
          forM_ [one, two] $ \path -> plant store path [(bundled, "plist\n", Plain)]
          (stats, _) <- logged store optimiseStore
          names <- traverse fileNames [inPath store one bundled, inPath store two bundled]
          let linked = SI.os /= "darwin"
          pure $
            assertEqual "stats" (if linked then OptimiseStats 1 6 else OptimiseStats 0 0) stats
              `andThen` assertEqual "linked" linked (oneFile names),
      runTestM "with auto-optimise-store a path is optimised as it is added, and without it is not" $
        inStore $ \store -> do
          let added = [lettered 'a' "auto-one", lettered 'b' "auto-two", lettered 'c' "plain-one", lettered 'd' "plain-two"]
          scratch <- (</> "nn-optimise-outputs") <$> Dir.getTemporaryDirectory
          forceRemoveIfExists scratch
          Dir.createDirectoryIfMissing True scratch
          forM_ (zip [OptimisesAdded, OptimisesAdded, LeavesAdded, LeavesAdded] added) $ \(choice, path) -> do
            let output = scratch </> T.unpack (spName path)
            Dir.createDirectoryIfMissing True output
            BS.writeFile (output </> "f") "added\n"
            addToStore store {stAutoOptimise = choice} output path Nothing []
          names <- traverse (\path -> fileNames (inPath store path "f")) added
          forceRemoveIfExists scratch
          pure $ case names of
            [autoOne, autoTwo, plainOne, plainTwo] ->
              assertEqual "added with it, one file" True (oneFile [autoOne, autoTwo])
                `andThen` assertEqual "added without it, a file of its own" [False, False] [oneFile [plainOne, autoOne], oneFile [plainTwo, autoOne]]
            other -> Fail ("four paths, not " <> T.pack (show (length other))),
      runTestM "a collection keeps a link a path uses, removes one no path uses with upstream's lines, and counts a file with two names as freed" $
        inStore $ \store -> do
          let one = lettered 'a' "one"
              two = lettered 'b' "two"
              rootOf path = gcRootsDir (stDir store) </> T.unpack (storePathBasename path)
          plant store one [("f", "hello\n", Plain)]
          plant store two [("f", "hello\n", Plain)]
          _ <- logged store optimiseStore
          Dir.createDirectoryIfMissing True (gcRootsDir (stDir store))
          BS.writeFile (rootOf two) ""
          (first, firstSaid) <- logged store (`collectGarbage` Set.empty)
          keptLinks <- Dir.listDirectory (linksDirectory (stDir store))
          Dir.removeFile (rootOf two)
          (second, secondSaid) <- logged store (`collectGarbage` Set.empty)
          leftLinks <- Dir.listDirectory (linksDirectory (stDir store))
          linksThere <- Dir.doesDirectoryExist (linksDirectory (stDir store))
          valid <- traverse (isValid store) [one, two]
          pure $
            assertEqual "first collection, a file with three names" (Right (GcResults [storePathToFilePath (stDir store) one] 0)) first
              `andThen` assertEqual "the link the second path uses is kept" 1 (length keptLinks)
              `andThen` assertEqual "second collection, a file with two names" (Right (GcResults [storePathToFilePath (stDir store) two] 6)) second
              `andThen` assertEqual "the link no path uses is removed" [] leftLinks
              `andThen` assertEqual "the links directory stays" True linksThere
              `andThen` assertEqual "neither valid" [False, False] valid
              `andThen` linkLines firstSaid
              `andThen` linkLines secondSaid
    ]
  where
    -- The collection's last two lines are upstream's lines for the links.
    linkLines said = case reverse said of
      saving : deleting : _
        | deleting == "deleting unused links...",
          "note: hard linking is currently saving " `T.isPrefixOf` saving ->
            Pass
      _ -> Fail ("no links lines: " <> T.pack (show said))

-- | Whether the names read are all of one file.
oneFile :: [(FileIdentity, Integer)] -> Bool
oneFile names = case names of
  (identity, _) : rest -> all ((== identity) . fst) rest
  [] -> False

-- | What a file of a planted path is.
data Kind = Plain | Executable | Link

-- | A store path of the letter and name given.
lettered :: Char -> Text -> StorePath
lettered letter = StorePath (T.replicate 32 (T.singleton letter))

-- | Where a file of a path is.
inPath :: Store -> StorePath -> FilePath -> FilePath
inPath store path name = storePathToFilePath (stDir store) path </> name

-- | Make a path of the files given, made canonical and registered with its
-- NAR hash, as a write makes one, and nothing of it optimised.  A link's
-- bytes are its target.
plant :: Store -> StorePath -> [(FilePath, BS.ByteString, Kind)] -> IO ()
plant store path files = do
  let tree = storePathToFilePath (stDir store) path
  Dir.createDirectoryIfMissing True tree
  forM_ files $ \(name, bytes, kind) -> do
    let file = tree </> name
    Dir.createDirectoryIfMissing True (takeDirectory file)
    case kind of
      Plain -> BS.writeFile file bytes
      Executable -> BS.writeFile file bytes *> ExecBit.markExecutable file
      Link -> Dir.createFileLink (BS8.unpack bytes) file
  canonicalizeMetadata tree
  registration <- registrationFor store path Nothing []
  registerPaths (stDB store) [registration]

-- | The NAR hash of a file or a tree.
fileHash :: Store -> FilePath -> IO NixHash
fileHash store = ExecBit.narHashOfPath (volumeCaseHack (stCaseSensitivity store))

-- | The NAR hash of a path as its registration spells one.
pathHash :: Store -> StorePath -> IO Text
pathHash store path = formatNixHash <$> fileHash store (storePathToFilePath (stDir store) path)

-- | Run an action over a fresh store in a scratch directory, which must
-- have made its links directory as it opened.
inStore :: (Store -> IO TestResult) -> IO TestResult
inStore action = do
  base <- Dir.getTemporaryDirectory
  let root = base </> "nn-optimise-store"
  forceRemoveIfExists root
  Dir.createDirectoryIfMissing True root
  result <- bracket (openStore quiet (StoreDir root)) closeStore $ \store -> do
    made <- Dir.doesDirectoryExist (unStoreDir (stDir store) </> linksDirName)
    if made then action store else pure (Fail "the store has no links directory")
  forceRemoveIfExists root
  pure result
  where
    quiet = textLogger (\_ _ -> pure ()) (\_ -> pure ())

-- | Run an action with the store's messages recorded, warnings with their
-- prefix.
logged :: Store -> (Store -> IO a) -> IO (a, [Text])
logged store act = do
  recorded <- newIORef []
  let recording = textLogger (\_ message -> modifyIORef' recorded (message :)) (\_ -> pure ())
  result <- act store {stLogger = recording}
  said <- reverse <$> readIORef recorded
  pure (result, said)
