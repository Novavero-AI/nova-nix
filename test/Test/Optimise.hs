-- | Tests of the store's optimisation: the links directory, the walk that
-- links a path's files, the optimisation of what the store adds, and the
-- collection's removal of the links no path uses.
module Test.Optimise
  ( testOptimisePure,
    testOptimiseIO,
  )
where

import Control.Exception (bracket, finally)
import Control.Monad (forM_, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Database.SQLite.Simple as SQL
import Nix.Logger (Logger)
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
import Nix.Store.DB (dbFileName, metaDirName)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Metadata (nodeModificationTime, storeModificationTime)
import Nix.Store.Optimise (FileIdentity, OptimiseStats (..), fileNames, inAppBundle, linkName, linksDirectory, optimisePath, optimiseStore, optimiseSummaryLine)
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Store.Tree (removeTree)
import Nix.Store.TreeWalk (freesBytes)
import NovaCache.Hash (NixHash, formatNixHash)
import qualified System.Directory as Dir
import System.FilePath (takeDirectory, takeFileName, (</>))
import qualified System.Info as SI
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, runTest, runTestM, symlinksAvailable, textLogger)

-- | What needs no store.
testOptimisePure :: IO [Bool]
testOptimisePure = do
  putStrLn "store/optimise (pure)"
  sequence
    [ runTest "the summary of an optimisation is upstream's line" $
        assertEqual "summary" "0.0 KiB freed by hard-linking 1 files" (optimiseSummaryLine (OptimiseStats 1 6))
          `andThen` assertEqual "nothing" "0.0 KiB freed by hard-linking 0 files" (optimiseSummaryLine mempty)
          `andThen` assertEqual "a size in its unit" "1.5 KiB freed by hard-linking 3 files" (optimiseSummaryLine (OptimiseStats 3 1536)),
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
      runTest "a removal frees a file with one or two names, and no other number" $
        assertEqual "frees" [False, True, True, False] (map freesBytes [0 :: Integer, 1, 2, 3])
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
            assertEqual "stats" (Right (OptimiseStats 1 6)) stats
              `andThen` assertEqual "one file" True (oneFile names)
              `andThen` assertEqual "three names" [3, 3, 3] (map snd names)
              `andThen` assertEqual "the links directory" [linkName hash] listed
              `andThen` assertEqual "said" ["0.0 KiB freed by hard-linking 1 files"] said,
      runTestM "an optimised path keeps its NAR hash" $
        inStore $ \store -> do
          let one = lettered 'a' "one"
              two = lettered 'b' "two"
          plant store one [("f", "same bytes\n", Plain), ("g", "other bytes\n", Plain), ("x", "#!/bin/sh\n", Executable)]
          plant store two [("f", "same bytes\n", Plain), ("h", "other bytes\n", Plain), ("x", "#!/bin/sh\n", Plain)]
          before <- traverse (pathHash store) [one, two]
          (stats, said) <- logged store optimiseStore
          after <- traverse (pathHash store) [one, two]
          recorded <- traverse (fmap (fmap piNarHash) . queryPathInfo (stDB store)) [one, two]
          pure $
            assertEqual "stats" (Right (OptimiseStats 2 23)) stats
              `andThen` assertEqual "hashes" before after
              `andThen` assertEqual "recorded" (map Just before) recorded
              `andThen` assertEqual "said" ["0.0 KiB freed by hard-linking 2 files"] said,
      runTestM "an executable file and a plain one with the same bytes are not linked" $
        inStore $ \store -> do
          let one = lettered 'a' "plain"
              two = lettered 'b' "executable"
          plant store one [("f", "#!/bin/sh\n", Plain)]
          plant store two [("f", "#!/bin/sh\n", Executable)]
          let files = [inPath store one "f", inPath store two "f"]
          flagsBefore <- traverse ExecBit.isExecutable files
          fileHashes <- traverse (fileHash store) files
          pathsBefore <- traverse (pathHash store) [one, two]
          (stats, said) <- logged store optimiseStore
          flagsAfter <- traverse ExecBit.isExecutable files
          pathsAfter <- traverse (pathHash store) [one, two]
          names <- traverse fileNames files
          listed <- Dir.listDirectory (linksDirectory (stDir store))
          pure $
            assertEqual "flags as planted" [False, True] flagsBefore
              `andThen` assertEqual "two contents" False (case fileHashes of [plain, executable] -> plain == executable; _ -> True)
              `andThen` assertEqual "stats" (Right (OptimiseStats 0 0)) stats
              `andThen` assertEqual "flags kept" flagsBefore flagsAfter
              `andThen` assertEqual "hashes kept" pathsBefore pathsAfter
              `andThen` assertEqual "two files" False (oneFile names)
              `andThen` assertEqual "an entry for each" 2 (length listed)
              `andThen` assertEqual "said" ["0.0 KiB freed by hard-linking 0 files"] said,
      runTestM "an entry of another size than its file is removed as corrupted with upstream's warnings, and the file takes its name" $
        inStore $ \store -> do
          let one = lettered 'a' "one"
              file = inPath store one "f"
          plant store one [("f", "hello\n", Plain)]
          hash <- fileHash store file
          let entry = linksDirectory (stDir store) </> linkName hash
          -- Bytes of another length under the name of the file's content.
          BS.writeFile entry "other bytes\n"
          before <- pathHash store one
          (stats, said) <- logged store optimiseStore
          after <- pathHash store one
          names <- traverse fileNames [file, entry]
          pure $
            assertEqual "stats" (Right (OptimiseStats 0 0)) stats
              `andThen` assertEqual "hash kept" before after
              `andThen` assertEqual "the file is the entry now" True (oneFile names)
              `andThen` assertEqual
                "said"
                [ "warning: removing corrupted link \"" <> T.pack entry <> "\"",
                  "warning: There may be more corrupted paths.\nYou should run `nix-store --verify --check-contents --repair` to fix them all",
                  "0.0 KiB freed by hard-linking 0 files"
                ]
                said,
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
            assertEqual "stats" (Right (OptimiseStats 0 0)) stats
              `andThen` assertEqual "two files" False (oneFile names)
              `andThen` assertEqual "said" ["warning: skipping suspicious writable file '\"" <> T.pack writable <> "\"'", "0.0 KiB freed by hard-linking 0 files"] said,
      runTestM "a second optimisation links nothing more" $
        inStore $ \store -> do
          forM_ [lettered 'a' "one", lettered 'b' "two", lettered 'c' "three"] $ \path -> plant store path [("f", "shared\n", Plain)]
          (first, _) <- logged store optimiseStore
          (second, said) <- logged store optimiseStore
          pure $
            assertEqual "first" (Right (OptimiseStats 2 14)) first
              `andThen` assertEqual "second" (Right (OptimiseStats 0 0)) second
              `andThen` assertEqual "said" ["0.0 KiB freed by hard-linking 0 files"] said,
      -- A row names its path under the directory the store was opened at
      -- when it was registered: here, for one path, a directory the store
      -- has moved from, which is not there, and, where links can be made,
      -- for a path that is one file, another spelling of the store's
      -- directory through a link to the directory it is in.
      runTestM "a path whose row spells another directory is optimised where the store keeps it, and the store's directory is left as it is" $
        inStore $ \store -> do
          let one = lettered 'a' "one"
              moved = lettered 'b' "moved"
              aliased = lettered 'c' "aliased"
              storeDir = unStoreDir (stDir store)
              -- A link beside the store's directory to the directory both
              -- are in.
              alias = takeDirectory storeDir </> "nn-optimise-alias"
          plant store one [("f", "hello\n", Plain)]
          plant store moved [("f", "hello\n", Plain)]
          plantFile store aliased "hello\n"
          respell store moved ("/elsewhere" </> "store")
          Dir.removePathForcibly alias
          withAlias <-
            if canLink
              then True <$ Dir.createDirectoryLink (takeDirectory storeDir) alias
              else pure False
          (stats, said) <-
            (when withAlias (respell store aliased (alias </> takeFileName storeDir)) *> logged store optimiseStore)
              `finally` when withAlias (Dir.removeDirectoryLink alias)
          names <- traverse fileNames [inPath store one "f", inPath store moved "f", storePathToFilePath (stDir store) aliased]
          storeWritable <- Dir.writable <$> Dir.getPermissions storeDir
          storeTime <- nodeModificationTime storeDir
          pure $
            assertEqual "stats" (Right (OptimiseStats 2 12)) stats
              `andThen` assertEqual "one file" True (oneFile names)
              `andThen` assertEqual "the store's directory writable, and not at the store's time" (True, True) (storeWritable, storeTime /= storeModificationTime)
              `andThen` assertEqual "said" ["0.0 KiB freed by hard-linking 2 files"] said,
      -- Two names of one file in a directory, whose content the links
      -- directory holds as another file, are each linked: the first one's
      -- link puts the file among those linked, and its other name is then
      -- its last in the store.
      runTestM "two names of one file in a directory are each linked to the content's entry" $
        inStore $ \store -> do
          let one = lettered 'a' "one"
              two = lettered 'b' "two"
          plant store two [("a", "hello\n", Plain), ("b", "hello\n", Plain)]
          _ <- optimisePath store (storePathToFilePath (stDir store) two)
          hash <- fileHash store (inPath store two "a")
          let entry = linksDirectory (stDir store) </> linkName hash
          removeTree entry
          plant store one [("f", "hello\n", Plain)]
          _ <- optimisePath store (storePathToFilePath (stDir store) one)
          paired <- traverse fileNames [inPath store two "a", inPath store two "b"]
          (stats, _) <- logged store optimiseStore
          names <- traverse fileNames [inPath store one "f", inPath store two "a", inPath store two "b", entry]
          pure $
            assertEqual "two names of one file, before" (True, [2, 2]) (oneFile paired, map snd paired)
              `andThen` assertEqual "stats" (Right (OptimiseStats 2 12)) stats
              `andThen` assertEqual "one file" True (oneFile names),
      -- A store in a directory upstream's local store keeps one in, with
      -- upstream's database beside it, holding two paths of this store's
      -- own written before that database was there.
      runTestM "a store upstream Nix's database also manages is refused before anything is read, and nothing in it is linked" $ do
        base <- Dir.getTemporaryDirectory
        let root = base </> "nn-optimise-upstream"
            storeDir = root </> "nix" </> "store"
            database = root </> "nix" </> "var" </> "nix" </> "db" </> "db.sqlite"
            one = lettered 'a' "one"
            two = lettered 'b' "two"
        forceRemoveIfExists root
        Dir.createDirectoryIfMissing True storeDir
        result <- bracket (openStore quiet (StoreDir storeDir)) closeStore $ \store -> do
          plant store one [("f", "hello\n", Plain)]
          plant store two [("f", "hello\n", Plain)]
          Dir.createDirectoryIfMissing True (takeDirectory database)
          BS.writeFile database ""
          (outcome, said) <- logged store optimiseStore
          names <- traverse fileNames [inPath store one "f", inPath store two "f"]
          listed <- Dir.listDirectory (linksDirectory (stDir store))
          pure $ case outcome of
            Left refusal ->
              assertEqual
                "the refusal"
                (True, True, True)
                ( "upstream Nix's database '" `T.isPrefixOf` refusal,
                  "' also manages the store '" `T.isInfixOf` refusal,
                  "': the paths it registers have no row in this store's database, so nova-nix would optimise none of those paths, which upstream's nix-store --optimise optimises" `T.isSuffixOf` refusal
                )
                `andThen` assertEqual "said" [] said
                `andThen` assertEqual "two files" False (oneFile names)
                `andThen` assertEqual "the links directory" [] listed
            Right stats -> Fail ("optimised: " <> T.pack (show stats))
        forceRemoveIfExists root
        pure result,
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
              assertEqual "stats" (Right (if linked then OptimiseStats 1 6 else OptimiseStats 0 0)) stats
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
            assertEqual "stats" (Right (if linked then OptimiseStats 1 6 else OptimiseStats 0 0)) stats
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
              `andThen` linkLines secondSaid,
      -- A file's names are counted just before each is removed, as
      -- upstream's deletion counts them, so a path holding three names of
      -- one file counts its bytes once: the first two removals find four
      -- names and three, and count nothing, and the last finds its own and
      -- the link's.
      runTestM "a collection counts the bytes of a file a path holds three names of once, at its last name but the link" $
        inStore $ \store -> do
          let one = lettered 'a' "one"
          plant store one [("f", "hello\n", Plain), ("g", "hello\n", Plain), ("h", "hello\n", Plain)]
          (stats, _) <- logged store optimiseStore
          names <- traverse (fileNames . inPath store one) ["f", "g", "h"]
          (collected, _) <- logged store (`collectGarbage` Set.empty)
          leftLinks <- Dir.listDirectory (linksDirectory (stDir store))
          pure $
            assertEqual "stats" (Right (OptimiseStats 2 12)) stats
              `andThen` assertEqual "four names" [4, 4, 4] (map snd names)
              `andThen` assertEqual "collected" (Right (GcResults [storePathToFilePath (stDir store) one] 6)) collected
              `andThen` assertEqual "the link no path uses is removed" [] leftLinks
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
  sealed store path

-- | Make a path that is one file of the bytes given, as 'plant' makes one.
plantFile :: Store -> StorePath -> BS.ByteString -> IO ()
plantFile store path bytes = do
  BS.writeFile (storePathToFilePath (stDir store) path) bytes
  sealed store path

-- | Make a path's tree canonical and register it with its NAR hash.
sealed :: Store -> StorePath -> IO ()
sealed store path = do
  canonicalizeMetadata (storePathToFilePath (stDir store) path)
  registration <- registrationFor store path Nothing []
  registerPaths (stDB store) [registration]

-- | Spell a path's row under the directory given instead of the store's,
-- as the row of a path registered before the store moved, or at another
-- spelling of its directory, spells it.
respell :: Store -> StorePath -> FilePath -> IO ()
respell store path directory =
  bracket (SQL.open (unStoreDir (stDir store) </> metaDirName </> dbFileName)) SQL.close $ \conn -> do
    SQL.execute
      conn
      "UPDATE ValidPaths SET path = ? WHERE path = ?"
      (T.pack (directory </> T.unpack (storePathBasename path)), T.pack (storePathToFilePath (stDir store) path))
    changed <- SQL.changes conn
    when (changed /= 1) (ioError (userError ("no row of " <> T.unpack (storePathBasename path) <> " to spell again")))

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

-- | A logger that says nothing.
quiet :: Logger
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
