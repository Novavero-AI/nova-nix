{-# LANGUAGE LambdaCase #-}

-- | Trees that evaluations place at their store paths ("Nix.Store"'s
-- 'placeTree', which a copied folder and a fetched archive go through, and
-- 'Nix.Store.adoptTree', which a remembered fetch does): by several evaluations
-- at the same moment, while another one that holds the path's lock places the
-- same tree, over what is wrong at the path, at a path that is valid, and by an
-- unpacking that fails.
module Test.PlaceTree
  ( testPlaceTreeIO,
    testPlaceTreeTogether,
  )
where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Compression.GZip as GZip
import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Exception (IOException, bracket, bracket_, throwIO, try)
import Control.Monad (void, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Either (lefts, rights)
import Data.Foldable (for_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Traversable (for)
import Nix.Builder (BuildConfig (..), defaultBuildConfig)
import Nix.Derivation (toATerm)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.IO (EvalIO, EvalState (..), SessionStore (..), newEvalStateWith, runEvalIO)
import Nix.Eval.Policy (EvalPolicy (..), unrestrictedPolicy)
import Nix.Eval.RealiseContext (PendingOrigin (..))
import Nix.Eval.Types (MonadEval (adoptStorePath, copyPathToStore, fetchArchiveToStore, resolveSearchPathEntry, throwEvalError))
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Fetch.Input (tarballUrl)
import Nix.Fetch.Url (runChecked)
import Nix.Logger (Logger)
import Nix.Store (AutoOptimise (..), Store (..), acquirePathLock, canonicalizeMetadata, closeStore, isValid, materializeEvalStoreWrites, moveNarUnpack, moveOutput, openStore, placeTree, registrationFor, releasePathLock, unpackNarTree, writeEvalClosure)
import Nix.Store.DB (PathInfo (..), PathRegistration (..), queryPathInfo, registerPath)
import Nix.Store.Lock (pathLockFilePath)
import Nix.Store.Metadata (executablePermissions)
import Nix.Store.Ops (EvalObjects (..), StoreOps (..), StoreQueries (..), localQueries)
import Nix.Store.Optimise (FileIdentity, fileNames, optimisePath, registerReleased)
import Nix.Store.Path (StoreDir (..), StoreWriteMode (..), defaultStoreDir, parseStorePath, storePathToFilePath)
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Store.Tree (occupied, removeTree)
import qualified NovaCache.NAR as NAR
import qualified System.Directory as Dir
import System.FilePath (takeFileName, (</>))
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.Timeout (timeout)
import Test.Harness (TestResult (..), andThen, assertEqual, canonicalAs, eachOpening, fileUrlOf, forceRemoveIfExists, runTestM, runTogether, simpleTestDrv, symlinksAvailable, tarDir, tarFile, testLogger, testSessionStore, textLogger, urlPathOf)
import Test.PlaceFile (privateNames, writers)

-- | How many times the evaluations place the same two trees together, each
-- time at paths of their own.
treeRounds :: Int
treeRounds = 6

-- | How many files each tree has beside its directory.
treeFiles :: Int
treeFiles = 40

-- | How long a thread is given to come to wait for a lock.
waitMicros :: Int
waitMicros = 60 * 1000 * 1000

testPlaceTreeIO :: IO [Bool]
testPlaceTreeIO = do
  putStrLn "store/place-tree"
  root <- treesRoot
  canLink <- symlinksAvailable
  let inRoot = withSources root canLink [root]
      copyAgain = const (copyFolder root)
      fetchAgain = const (fetchArchive root)
      missing = ("nothing", nothingThere)
      partial = ("a part of its tree", partThere)
  sequence $
    [ runTestM (who <> " that waits for its path's lock with " <> found <> " at the path keeps the tree " <> ended <> " meanwhile") $
        inRoot (keepsPlaced root make again before end)
    | (who, make, again, starts) <-
        [ ("a folder's copy", copyFolder root, copyAgain, [missing, partial]),
          ("a fetched archive", fetchArchive root, fetchAgain, [missing, partial]),
          ("a remembered fetch", copyFolder root, adoptRemembered, [partial])
        ],
      (found, before) <- starts,
      (ended, end) <- [("placed and registered", registerTree), ("placed", \_ _ -> pure ())]
    ]
      <> [ runTestM "a remembered fetch does not take over a tree that lacks a part, and the fetch places it whole" $
             inRoot (completesPart root),
           runTestM "what is wrong at a tree's path is replaced, and a tree that is right stays the one it is" $
             inRoot (replacesWrong root),
           runTestM "a valid path is left as it is, down to its metadata" $
             inRoot (leavesValid root),
           runTestM "a valid path whose tree is gone gets back the tree it is registered with" $
             inRoot (restoresGone root),
           runTestM "a link that leads nowhere counts as something at a path" $
             inRoot (countsLinks root canLink),
           runTestM "a path input that is a relative link is registered as the link it is placed as" $
             if canLink then inRoot (registersLink root) else Pass <$ putStrLn "  SKIP  this host makes no links",
           runTestM "an evaluation opens the store before it asks whether the store holds a path" $
             inRoot (opensFirst root),
           runTestM "a registered tree whose files the store has linked stays the one it is" $
             inRoot (keepsOptimised root),
           runTestM "the files of a registered tree are linked under its path's lock" $
             inRoot (linksUnderLock root),
           runTestM "a derivation's file is linked, and no lock file is left for it" $
             inRoot (linksDerivation root),
           runTestM "an unpacking that is refused or fails leaves what is at the path" $
             inRoot (failureLeaves root),
           runTestM "a tree is moved to its path where another program holds a file of it open" $
             inRoot (movesHeldOpen root)
         ]

-- | Trees placed in parallel, on as many capabilities as 'writers'.
testPlaceTreeTogether :: IO [Bool]
testPlaceTreeTogether = do
  putStrLn "store/place-tree-together"
  root <- treesRoot
  canLink <- symlinksAvailable
  let together = withSources root canLink (ownSources root) . placeSameTrees root
  sequence
    [ runTestM "evaluations that copy the same folder and fetch the same archive at the same moment all succeed, and register the trees they name" $
        together LeavesAdded,
      runTestM "so do evaluations whose store links the files of each path it adds" $
        together OptimisesAdded
    ]

-- | The directory the tests of trees work in.
treesRoot :: IO FilePath
treesRoot = (</> "nova-nix-test-place-tree") <$> Dir.getTemporaryDirectory

-- | Run an action with an empty store in the directory and sources
-- ('makeSources') in each folder given, and remove the directory after it.
withSources :: FilePath -> Bool -> [FilePath] -> IO a -> IO a
withSources root canLink folders =
  bracket_
    (forceRemoveIfExists root *> Dir.createDirectoryIfMissing True (unStoreDir (storeIn root)) *> for_ folders (`makeSources` canLink))
    (forceRemoveIfExists root)

-- | The store the tests place trees in.
storeIn :: FilePath -> StoreDir
storeIn root = StoreDir (root </> "store")

-- | Make the folder to copy and the archive to fetch, and in the folder a
-- symlink where the host can make one.  Their files have the same names and
-- other contents, so a store that links equal files makes no file of one tree a
-- file of the other, and evaluations at the two paths never read the same file.
makeSources :: FilePath -> Bool -> IO ()
makeSources root canLink = do
  Dir.createDirectoryIfMissing True (folder </> "sub")
  for_ (filesOf "folder") $ \(name, contents) -> BS.writeFile (folder </> name) contents
  BS.writeFile (folder </> "sub" </> "inner") "inner of the folder"
  when canLink (Dir.createFileLink (".." </> firstFile) (folder </> "sub" </> "link"))
  BL.writeFile (archiveIn root) . GZip.compress . Tar.write $
    [tarDir "top"]
      <> [tarFile ("top/" <> name) (BL.fromStrict contents) | (name, contents) <- filesOf "archive"]
      <> [tarDir "top/sub", tarFile "top/sub/inner" "inner of the archive"]
  where
    folder = folderIn root
    filesOf tree = (firstFile, "first of the " <> tree) : [("file-" <> show n, "file " <> BS8.pack (show n) <> " of the " <> tree) | n <- [2 .. treeFiles]]

folderIn, archiveIn :: FilePath -> FilePath
folderIn root = root </> "folder"
archiveIn root = root </> "archive.tar.gz"

-- | A file that both trees have.
firstFile :: FilePath
firstFile = "file-1"

-- | Copy the folder as @builtins.path@ does, under the name.
copyFolderAs :: FilePath -> Text -> EvalIO Text
copyFolderAs root name = copyPathToStore Computed (canonPathValue (T.pack (folderIn root))) name Set.empty Nothing

-- | Fetch the archive as @builtins.fetchTarball@ does, under the name.
fetchArchiveAs :: FilePath -> Text -> EvalIO Text
fetchArchiveAs root name = do
  url <- either throwEvalError pure (fst (runChecked (tarballUrl (fileUrlOf (archiveIn root)))))
  fetchArchiveToStore url name Nothing >>= either (throwEvalError . T.pack . show) pure

copyFolder, fetchArchive :: FilePath -> EvalIO Text
copyFolder root = copyFolderAs root "folder"
fetchArchive root = fetchArchiveAs root "archive"

-- | Take over the path as a fetch that the fetch cache remembers does.
adoptRemembered :: Text -> EvalIO Text
adoptRemembered path = do
  adopted <- adoptStorePath path
  if adopted then pure path else throwEvalError "the path was not adopted"

-- | The state of an evaluation in the store the tests place trees in, with the
-- logger given.
evaluationWith :: Logger -> FilePath -> IO EvalState
evaluationWith logger root = newEvalStateWith logger unrestrictedPolicy [] (testSessionStore (storeIn root)) (storeIn root) root

-- | Run an action of an evaluation of its own.
evaluating :: FilePath -> EvalIO a -> IO (Either Text a)
evaluating root action = evaluationWith testLogger root >>= (`runEvalIO` action)

-- | Place both trees through several evaluations at once, and have the store of
-- each evaluation register them, as a build does once it has evaluated, over
-- and over.  Each evaluation copies and fetches from sources of its own
-- ('ownSources'), so that the evaluations meet only in the store, which is what
-- the test is about.
placeSameTrees :: FilePath -> AutoOptimise -> IO TestResult
placeSameTrees root choice = bracket (openStore testLogger dir) closeStore $ \store -> do
  outcomes <- for [1 .. treeRounds] $ \n -> do
    evaluations <- for (ownSources root) $ \from -> placeBoth (T.pack (show n)) from <$> newEvalStateWith testLogger unrestrictedPolicy [] (ReadWriteSession ops) dir root
    runTogether evaluations
  let placed = Set.toList (Set.fromList (concat (rights (concat outcomes))))
  right <- for placed (registeredAsPlaced store)
  left <- privateNames (unStoreDir dir)
  pure $
    assertEqual "the evaluations that failed" [] (lefts (concat outcomes))
      `andThen` assertEqual "how many trees were placed" (2 * treeRounds) (length placed)
      `andThen` foldr andThen Pass right
      `andThen` assertEqual "private names left in the store" [] left
  where
    dir = storeIn root
    ops = eachOpening (defaultBuildConfig dir) {bcAutoOptimise = choice}
    placeBoth number from st = do
      made <- runEvalIO st (sequence [copyFolderAs from ("folder-" <> number), fetchArchiveAs from ("archive-" <> number)])
      writes <- readIORef (esStoreWriteCache st)
      added <- soAddEvalObjects ops (EvalObjects Map.empty writes Map.empty)
      either (throwIO . userError . show) pure added
      either (throwIO . userError . T.unpack) pure made

-- | Where each evaluation of 'placeSameTrees' has its sources ('makeSources'),
-- which hold the same as the others', so that they make the same store paths.
ownSources :: FilePath -> [FilePath]
ownSources root = [root </> ("evaluation-" <> show n) | n <- [1 .. writers]]

-- | Whether the path is registered with the NAR hash its tree has, and the
-- tree has canonical metadata.
registeredAsPlaced :: Store -> Text -> IO TestResult
registeredAsPlaced store path = onStorePath path $ \sp -> do
  info <- queryPathInfo (stDB store) sp
  onDisk <- registrationFor store sp Nothing []
  sealed <- canonicalAs executablePermissions (storePathToFilePath (stDir store) sp)
  pure (assertEqual (path <> ": NAR hash") (Just (prNarHash onDisk)) (piNarHash <$> info) `andThen` sealed)

-- | Register the tree at a path.
registerTree :: Store -> StorePath -> IO ()
registerTree store sp = registrationFor store sp Nothing [] >>= registerPath (stDB store)

-- | Place a tree and take it away, put what is given at its path, and let an
-- evaluation come to it while its lock is held.  Once the evaluation waits,
-- which it does only for a path that is not valid, the tree is put at the path
-- and made canonical, and the last action run, as the evaluation that held the
-- lock does, and the lock released: the evaluation succeeds with that tree,
-- which stays the one it is.
keepsPlaced :: FilePath -> EvalIO Text -> (Text -> EvalIO Text) -> (FilePath -> IO ()) -> (Store -> StorePath -> IO ()) -> IO TestResult
keepsPlaced root make again before end = bracket (openStore testLogger dir) closeStore $ \store -> do
  made <- evaluating root make
  either (pure . Fail) (\path -> onStorePath path (whileLocked store path)) made
  where
    dir = storeIn root
    aside = root </> "aside"
    whileLocked store path sp = do
      (logger, waits) <- waitListener
      waiting <- evaluationWith logger root
      let tree = storePathToFilePath dir sp
      moveOutput tree aside
      before tree
      bracket (acquirePathLock testLogger dir sp) releasePathLock $ \lock ->
        withAsync (runEvalIO waiting (again path)) $ \evaluation -> do
          waited <- waits
          removeTree tree
          moveOutput aside tree
          canonicalizeMetadata tree
          end store sp
          placed <- identities tree
          releasePathLock lock
          outcome <- wait evaluation
          kept <- identities tree
          pure $
            assertEqual "the evaluation waited for the lock" (Just ()) waited
              `andThen` assertEqual "the evaluation's path" (Right path) outcome
              `andThen` assertEqual "the tree and its first file" placed kept

-- | A logger, and an action that waits until it has been told that a lock is
-- waited for, or answers nothing where that takes too long.
waitListener :: IO (Logger, IO (Maybe ()))
waitListener = do
  told <- newEmptyMVar
  let listen _ line = when ("waiting for lock on" `T.isInfixOf` line) (void (tryPutMVar told ()))
  pure (textLogger listen (const (pure ())), timeout waitMicros (takeMVar told))

-- | Take the last part that a process makes, a symlink where the host can make
-- one, from a tree that is not registered, as a process that is stopped before
-- it leaves the tree.
completesPart :: FilePath -> IO TestResult
completesPart root = bracket (openStore testLogger dir) closeStore $ \store -> do
  linked <- Dir.doesPathExist (folderIn root </> "sub" </> "link")
  let part = "sub" </> (if linked then "link" else "inner")
      hashOf sp = prNarHash <$> registrationFor store sp Nothing []
      check path sp = do
        let tree = storePathToFilePath dir sp
        whole <- hashOf sp
        giveWrite (tree </> "sub")
        removeTree (tree </> part)
        adopted <- evaluating root (adoptStorePath path)
        fetched <- evaluating root (copyFolder root)
        found <- hashOf sp
        adoptedWhole <- evaluating root (adoptStorePath path)
        pure $
          assertEqual "the tree without the part is taken over" (Right False) adopted
            `andThen` assertEqual "the fetch's path" (Right path) fetched
            `andThen` assertEqual "the NAR hash" whole found
            `andThen` assertEqual "the whole tree is taken over" (Right True) adoptedWhole
  evaluating root (copyFolder root) >>= either (pure . Fail) (\path -> onStorePath path (check path))
  where
    dir = storeIn root

-- | Place each tree over nothing, a file and a part of the tree, and each
-- again over itself.
replacesWrong :: FilePath -> IO TestResult
replacesWrong root = bracket (openStore testLogger dir) closeStore $ \store -> do
  results <- for [(make, before) | make <- [copyFolder root, fetchArchive root], before <- [nothingThere, fileThere, partThere]] $ \(make, before) -> do
    let place = evaluating root make
        hashOf sp = prNarHash <$> registrationFor store sp Nothing []
        check sp = do
          let tree = storePathToFilePath dir sp
          wanted <- hashOf sp
          removeTree tree
          before tree
          over <- place
          found <- hashOf sp
          sealed <- canonicalAs executablePermissions tree
          first <- identities tree
          again <- place
          second <- identities tree
          removeTree tree
          pure $
            assertEqual "both evaluations succeed" [] (lefts [over, again])
              `andThen` assertEqual "the NAR hash" wanted found
              `andThen` sealed
              `andThen` assertEqual "the tree that is kept" first second
    place >>= either (pure . Fail) (`onStorePath` check)
  pure (foldr andThen Pass results)
  where
    dir = storeIn root

-- | Give the nodes of a registered tree another time than a store path has, and
-- write permission, and place the tree and take it over again.
leavesValid :: FilePath -> IO TestResult
leavesValid root = bracket (openStore testLogger dir) closeStore $ \store -> do
  results <- for [copyFolder root, fetchArchive root] $ \make -> do
    let check path sp = do
          let nodes = [storePathToFilePath dir sp, storePathToFilePath dir sp </> firstFile]
              metadata = for nodes $ \node -> (,) . Dir.writable <$> Dir.getPermissions node <*> Dir.getModificationTime node
          registerTree store sp
          for_ nodes $ \node -> giveWrite node *> Dir.setModificationTime node anotherTime
          before <- metadata
          again <- evaluating root make
          adopted <- evaluating root (adoptStorePath path)
          after <- metadata
          pure $
            assertEqual "the times that were set" (map (const anotherTime) nodes) (map snd before)
              `andThen` assertEqual "both evaluations succeed" (Right path, Right True) (again, adopted)
              `andThen` assertEqual "the metadata" before after
    evaluating root make >>= either (pure . Fail) (\path -> onStorePath path (check path))
  pure (foldr andThen Pass results)
  where
    dir = storeIn root
    anotherTime = posixSecondsToUTCTime 1000000000

-- | Remove each tree once it is registered, and place it again.
restoresGone :: FilePath -> IO TestResult
restoresGone root = bracket (openStore testLogger dir) closeStore $ \store -> do
  results <- for [copyFolder root, fetchArchive root] $ \make -> do
    let check path sp = do
          registerTree store sp
          removeTree (storePathToFilePath dir sp)
          again <- evaluating root make
          restored <- registeredAsPlaced store path
          pure (assertEqual "the evaluation's path" (Right path) again `andThen` restored)
    evaluating root make >>= either (pure . Fail) (\path -> onStorePath path (check path))
  pure (foldr andThen Pass results)
  where
    dir = storeIn root

-- | Look for a link that leads nowhere, where the host can make one, and for
-- nothing.
countsLinks :: FilePath -> Bool -> IO TestResult
countsLinks root canLink = do
  let link = root </> "link"
  when canLink (Dir.createFileLink "nowhere" link)
  found <- traverse occupied [link, root </> "missing"]
  pure (assertEqual "whether the link and the missing path are there" [canLink, False] found)

-- | Fetch a relative link to the folder as a @flake:@ search path entry fetches
-- a path, and register it: from the store it leads nowhere.
registersLink :: FilePath -> IO TestResult
registersLink root = bracket (openStore testLogger dir) closeStore $ \store -> do
  Dir.createDirectoryLink target input
  st <- newEvalStateWith testLogger unrestrictedPolicy {epExperimentalFeatures = parseFeatures "flakes"} [] (testSessionStore dir) dir root
  fetched <- runEvalIO st (resolveSearchPathEntry (TE.encodeUtf8 ("flake:path:" <> urlPathOf input)))
  let check path sp = do
        materializeEvalStoreWrites store (Map.singleton path ([], WriteRecursive))
        placed <- Dir.getSymbolicLinkTarget (storePathToFilePath dir sp)
        valid <- isValid store sp
        pure (assertEqual "what the link names, and whether its path is valid" (target, True) (placed, valid))
  case fetched of
    Right (Just bytes) -> let path = TE.decodeUtf8 bytes in onStorePath path (check path)
    other -> pure (Fail ("expected a store path, got " <> T.pack (show other)))
  where
    dir = storeIn root
    target = takeFileName (folderIn root)
    input = root </> "relative"

-- | Fetch the archive in a read-only session, whose queries open no store, and
-- note what the session does.
opensFirst :: FilePath -> IO TestResult
opensFirst root = do
  calls <- newIORef []
  let note call = modifyIORef' calls (call :)
      ops = eachOpening (defaultBuildConfig dir)
      queries = localQueries dir
      asking = queries {sqValidPaths = \paths -> note "asks" *> sqValidPaths queries paths}
  st <- newEvalStateWith testLogger unrestrictedPolicy [] (ReadOnlySession asking ops {soOpen = note "opens" *> soOpen ops}) dir root
  fetched <- runEvalIO st (fetchArchive root)
  noted <- reverse <$> readIORef calls
  pure $
    assertEqual "the evaluation succeeds" [] (lefts [fetched])
      `andThen` assertEqual "what it does first" ["opens", "asks" :: Text] (take 2 noted)
  where
    dir = storeIn root

-- | Let the owner write a node of a store path.
giveWrite :: FilePath -> IO ()
giveWrite node = Dir.getPermissions node >>= Dir.setPermissions node . Dir.setOwnerWritable True

-- | Place each tree again once it is registered and its files are linked to
-- the links directory, which gives each a second name.
keepsOptimised :: FilePath -> IO TestResult
keepsOptimised root = bracket (openStore testLogger dir) closeStore $ \store -> do
  results <- for [copyFolder root, fetchArchive root] $ \make -> do
    let place = evaluating root make
        check sp = do
          let tree = storePathToFilePath dir sp
          registerTree store sp
          void (optimisePath store tree)
          linked <- identities tree
          again <- place
          kept <- identities tree
          pure (assertEqual "the evaluation succeeds" [] (lefts [again]) `andThen` assertEqual "the tree and its first file" linked kept)
    place >>= either (pure . Fail) (`onStorePath` check)
  pure (foldr andThen Pass results)
  where
    dir = storeIn root

-- | Register a tree whose path's lock is held, in a store that links the files
-- of each path it adds: the path is valid while the store waits for the lock,
-- and its files are linked once the lock is free.
linksUnderLock :: FilePath -> IO TestResult
linksUnderLock root = bracket (openStore testLogger dir) closeStore $ \store -> do
  let check sp = do
        (logger, waits) <- waitListener
        let first = storePathToFilePath dir sp </> firstFile
            names = snd <$> fileNames first
        registration <- registrationFor store sp Nothing []
        bracket (acquirePathLock testLogger dir sp) releasePathLock $ \lock ->
          withAsync (registerReleased store {stAutoOptimise = OptimisesAdded, stLogger = logger} [registration] []) $ \registering -> do
            waited <- waits
            valid <- isValid store sp
            namesBefore <- names
            releasePathLock lock
            wait registering
            namesAfter <- names
            pure $
              assertEqual "the store waited for the lock, with the path valid" (Just (), True) (waited, valid)
                `andThen` assertEqual "how many names the first file had, and has" (1, 2) (namesBefore, namesAfter)
  evaluating root (copyFolder root) >>= either (pure . Fail) (`onStorePath` check)
  where
    dir = storeIn root

-- | Register a tree and a derivation, as an evaluation's, in a store that links
-- the files of each path it adds: both are linked, and only the tree has a lock
-- file.
linksDerivation :: FilePath -> IO TestResult
linksDerivation root = bracket (openStore testLogger dir) closeStore $ \store -> do
  let recipe = StorePath (T.replicate 32 "d") "linked.drv"
      check path sp = do
        writeEvalClosure store {stAutoOptimise = OptimisesAdded} (Map.singleton path ([], WriteRecursive)) [(recipe, simpleTestDrv, toATerm simpleTestDrv)]
        names <- traverse (fmap snd . fileNames) [storePathToFilePath dir sp </> firstFile, storePathToFilePath dir recipe]
        locked <- traverse (Dir.doesPathExist . pathLockFilePath dir) [sp, recipe]
        pure $
          assertEqual "how many names the tree's first file and the derivation have" [2, 2] names
            `andThen` assertEqual "whether the tree and the derivation have a lock file" [True, False] locked
  evaluating root (copyFolder root) >>= either (pure . Fail) (\path -> onStorePath path (check path))
  where
    dir = storeIn root

-- | Place a tree by an action that refuses, and by one that throws, each once
-- it has written a part of it.
failureLeaves :: FilePath -> IO TestResult
failureLeaves root = bracket (openStore testLogger dir) closeStore $ \store -> do
  let sp = StorePath (T.replicate 32 "f") "not-unpacked"
      tree = storePathToFilePath dir sp
      place = placeTree testLogger dir (stCaseSensitivity store) sp (isValid store sp)
  partThere tree
  there <- identities tree
  refused <- place (\staged -> Left "refused" <$ BS.writeFile staged "half")
  failed <- try (place (\staged -> BS.writeFile staged "half" *> throwIO (userError "failed"))) :: IO (Either IOException (Either Text ()))
  kept <- identities tree
  left <- privateNames (unStoreDir dir)
  pure $
    assertEqual "the refusal" (Left "refused") refused
      `andThen` assertEqual "the failure is thrown" [()] (void (lefts [failed]))
      `andThen` assertEqual "what was at the path" there kept
      `andThen` assertEqual "private names left in the store" [] left
  where
    dir = storeIn root

-- | Move an unpacked tree while a file of it is open.  Windows then refuses to
-- rename the tree and to remove the file, so the tree is copied and what it was
-- copied from is left to the caller.
movesHeldOpen :: FilePath -> IO TestResult
movesHeldOpen root = bracket (openStore testLogger dir) closeStore $ \store -> do
  let from = root </> "unpacked"
      to = unStoreDir dir </> "moved"
      entry = NAR.NarDirectory [("held", NAR.NarRegular False "the bytes")]
  unpackNarTree (stCaseSensitivity store) from entry >>= \case
    Left refusal -> pure (Fail refusal)
    Right links -> do
      moved <- withBinaryFile (from </> "held") ReadMode (const (moveNarUnpack from to links))
      found <- BS.readFile (to </> "held")
      pure (assertEqual "the move" (Right ()) moved `andThen` assertEqual "the file" "the bytes" found)
  where
    dir = storeIn root

-- | What is at a tree's path before it is placed: nothing, a file, or a
-- directory with the first file of the tree cut short.
nothingThere, fileThere, partThere :: FilePath -> IO ()
nothingThere _ = pure ()
fileThere path = BS.writeFile path "half"
partThere path = Dir.createDirectory path *> BS.writeFile (path </> firstFile) "fi"

-- | Which nodes a tree and its first file are.
identities :: FilePath -> IO [FileIdentity]
identities tree = traverse (fmap fst . fileNames) [tree, tree </> firstFile]

-- | Run a check of the store path a text names.
onStorePath :: Text -> (StorePath -> IO TestResult) -> IO TestResult
onStorePath text check = maybe (pure (Fail ("not a store path: " <> text))) check (parseStorePath defaultStoreDir text)
