{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The removal of a tree on POSIX ("Nix.Store.Tree"'s 'removeTree'): a
-- path it refuses, how it words a step that fails, the call that gives a
-- directory its owner's access without opening it, and removals another
-- process races, moving directories out of the tree and putting links at
-- its names while the removal walks it.  Windows removes a tree through
-- handles, which the service checks of "Test.WindowsSandbox" test where
-- they run.
module Test.TreeRemoval
  ( testTreeRemovalIO,
    treeRaceChildFlag,
    treeRaceChild,
  )
where

import Control.Concurrent (setNumCapabilities)
import Control.Concurrent.Async (wait, withAsync)
import Control.Exception (IOException, bracket_, finally, try)
import Control.Monad (unless, void, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Either (isRight)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Text as T
import Foreign.C.Error (Errno, eLOOP, eNOTDIR)
import GHC.Clock (getMonotonicTime)
import GHC.IO.Exception (IOErrorType (InvalidArgument), IOException (ioe_description, ioe_type))
import Nix.Store.Tree (removeTree)
import NodeStatus (NodeStatus (..), nodeStatus)
import qualified System.Directory as Dir
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Error (ioeGetErrorString)
import qualified System.Info as SI
import qualified System.Process as Proc
import System.Timeout (timeout)
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, runTestM)

#if !defined(mingw32_HOST_OS)
import qualified Control.Exception as Exception
import Data.Traversable (for)
import qualified Foreign.C.Error as CError
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import System.Posix.Files (createLink)
import System.Posix.IO (OpenFileFlags (cloexec, directory), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd (..))
#endif

-- | The removal's refusals and races, POSIX only.
testTreeRemovalIO :: IO [Bool]
testTreeRemovalIO = do
  putStrLn "store/tree-removal"
  if SI.os == "mingw32"
    then [] <$ putStrLn "  SKIP  POSIX only"
    else do
      tmpBase <- Dir.getTemporaryDirectory
      let root = tmpBase </> "nova-nix-test-tree-removal"
      bracket_
        (forceRemoveIfExists root >> Dir.createDirectoryIfMissing True root)
        (forceRemoveIfExists root)
        ( sequence
            [ -- C ends a name at a NUL, so a path holding one would name
              -- what comes before it: a file there would be unlinked.
              runTestM "a path holding a NUL is refused as an invalid argument, and what the part before the NUL names stays" $ do
                let dir = root </> "nul"
                Dir.createDirectoryIfMissing True dir
                BS.writeFile (dir </> "foo") "kept"
                refused <- try (removeTree (dir </> "foo\0bar"))
                kept <- Dir.doesFileExist (dir </> "foo")
                pure $
                  assertEqual "the refusal" (Left InvalidArgument) (either (\(failure :: IOException) -> Left (ioe_type failure)) Right refused)
                    `andThen` assertEqual "what the part before the NUL names" True kept,
              -- The directory the tree is in may be written and searched
              -- but not read, so it cannot be opened; read but not
              -- searched, so the status of its entry cannot be read; or
              -- not written, so its entry cannot be removed once emptied.
              -- A process that may read, write and search any directory,
              -- as root may, meets none of these.
              runTestM "a removal that fails says so in upstream's words: the directory the tree is in that cannot be opened, the tree whose status cannot be read, and the tree that cannot be unlinked" $ do
                let closed = [("unreadable", "0300"), ("unsearchable", "0600"), ("unwritable", "0500")]
                    said step path = Left (step <> " \"" <> path <> "\": Permission denied")
                for_ closed $ \(name, mode) -> do
                  Dir.createDirectoryIfMissing True (root </> name </> "tree")
                  BS.writeFile (root </> name </> "tree" </> "file") "f"
                  Proc.callProcess "chmod" [mode, root </> name]
                listed <- try (Dir.listDirectory (root </> "unreadable"))
                case listed of
                  Right _ -> Pass <$ putStrLn "  SKIP  this process reads a directory its owner may not"
                  Left (_ :: IOException) -> do
                    failures <- traverse (\(name, _) -> try (removeTree (root </> name </> "tree"))) closed
                    pure $
                      assertEqual
                        "the failures"
                        [ said "opening directory" (root </> "unreadable"),
                          said "getting status of" (root </> "unsearchable" </> "tree"),
                          said "cannot unlink" (root </> "unwritable" </> "tree")
                        ]
                        (map (either (\(failure :: IOException) -> Left (ioeGetErrorString failure)) Right) failures),
              -- A removal gives a directory its owner may not read its
              -- owner's access by this call, after reading what is at the
              -- name; another process can put something else there
              -- meanwhile, which the call must refuse rather than change.
              runTestM "giving a directory its owner's access refuses a hard link to a file and a link to a directory put at its name, changing neither, and gives a directory there its owner's access" $ do
                let dir = root </> "grant"
                    file = root </> "grant-file"
                    target = root </> "grant-target"
                    shut = dir </> "shut"
                traverse_ (Dir.createDirectoryIfMissing True) [dir, target, shut]
                BS.writeFile file "file"
                Proc.callProcess "chmod" ["0600", file]
                Proc.callProcess "chmod" ["0500", target]
                Proc.callProcess "chmod" ["0000", shut]
                hardLink file (dir </> "hard")
                Dir.createDirectoryLink target (dir </> "soft")
                answers <- grantEach dir ["hard", "soft", "shut"]
                modes <- traverse (fmap (fmap nsPermissions) . nodeStatus) [file, target, shut]
                pure $
                  assertEqual "the answers, a refusal as no directory or ()" [Left True, Left True, Right ()] (map (either (Left . noDirectory) Right) answers)
                    `andThen` assertEqual "the modes of the file, the link's target and the directory" (map Just [0o600, 0o500, 0o700]) modes,
              -- The child races its own removals on two capabilities, so
              -- the races happen in parallel, and stops after a bounded
              -- number of rounds or seconds, whichever comes first, so a
              -- slow machine races less rather than failing.  How each
              -- racing removal ends is not compared: the race may move
              -- a directory out from under it, or put one back after it
              -- passed, and each is a failure of that removal.  What may
              -- never happen is a change outside the tree.
              runTestM "removals another process races, moving directories out of the tree and back and putting links at its names, change nothing outside the tree where entries named as the tree's wait, at least one is refused for a directory moved out, and a removal with nothing racing it then removes what is left" $ do
                self <- getExecutablePath
                let base = root </> "race"
                ran <-
                  timeout raceChildMicros (Proc.readCreateProcessWithExitCode ((Proc.proc self [treeRaceChildFlag, base]) {Proc.close_fds = True}) "")
                    `finally` Dir.removePathForcibly base
                let expected =
                      unlines
                        [ "what is outside the tree unchanged: True",
                          "a raced removal was refused for a directory moved out of the tree: True",
                          "every removal with nothing racing it removed what the race left: True"
                        ]
                pure $ case ran of
                  Nothing -> Fail "the racing removals did not end"
                  Just (code, out, err)
                    | (code, out) == (ExitSuccess, expected) -> Pass
                    | otherwise -> Fail (T.pack (show (code, out, err)))
            ]
        )

-- | The flag that makes the test binary a process that races removals of
-- a tree with a thread that moves its directories and links its names.
treeRaceChildFlag :: String
treeRaceChildFlag = "--tree-race-child"

-- | In the directory given, which it makes, remove a tree while a thread
-- on another capability moves a directory of it out to a directory beside
-- it and back, moves each directory its owner may not read out and puts
-- a link to a directory outside the tree at its name, and, on Linux, a
-- hard link to a file outside it, then moves it back, round after round
-- ('raceRounds'), and after each round remove what the race left in the
-- tree and beside it with nothing racing.
--
-- What is outside the tree waits to be changed by mistake: the file and
-- directory the links lead to, and, in each directory the race moves a
-- directory of the tree into, entries named as the tree's own
-- ('outsideNames').  A removal that climbed out of a directory moved out
-- of the tree into the one it was moved to, and went on there as if it
-- were the tree, would remove one of those, since it would go on with the
-- tree's names.  Each is given a mode that lacks some of its owner's
-- bits, so a removal that gave one its owner's access, as it gives a
-- directory it empties, would show too.  What came of each is a line on
-- standard output, for the parent to compare, and how the racing removals
-- ended a line on standard error.
treeRaceChild :: FilePath -> IO ()
treeRaceChild base = do
  setNumCapabilities 2
  let outside = outsideNodes base
  traverse_ (Dir.createDirectoryIfMissing True) [base </> "outside", linkedDirectory base]
  BS.writeFile (linkedFile base) "sentinel"
  BS.writeFile (linkedDirectory base </> "kept") "kept"
  for_ (outsideNames base) $ \(path, kind) -> case kind of
    WaitingFile -> BS.writeFile path ("outside " <> BS8.pack path)
    WaitingDirectory -> Dir.createDirectory path
  traverse_ (\(path, kind) -> Proc.callProcess "chmod" [waitingMode kind, path]) (outsideNames base)
  Proc.callProcess "chmod" ["0600", linkedFile base]
  Proc.callProcess "chmod" ["0500", linkedDirectory base]
  before <- traverse nodeState outside
  start <- getMonotonicTime
  rounds <- raceRounds base start 0 []
  after <- traverse nodeState outside
  let raced = map fst rounds
  hPutStrLn stderr ("rounds: " <> show (length rounds) <> ", racing removals that removed the tree: " <> show (length (filter isRight raced)) <> ", refused as moved out of it: " <> show (length (filter movedOut raced)) <> ", failed otherwise: " <> show (length (filter (\ended -> not (isRight ended || movedOut ended)) raced)))
  putStr . unlines $
    [ "what is outside the tree unchanged: " <> show (before == after),
      "a raced removal was refused for a directory moved out of the tree: " <> show (any movedOut raced),
      "every removal with nothing racing it removed what the race left: " <> show (all snd rounds)
    ]

-- | Whether a racing removal failed for a directory moved out of the tree
-- while the removal was in it.
movedOut :: Either IOException () -> Bool
movedOut = either (("moved out of the tree" `isInfixOf`) . ioe_description) (const False)

-- | The file outside the tree the race puts hard links to at the tree's
-- names, in the directory given.
linkedFile :: FilePath -> FilePath
linkedFile base = base </> "sentinel-file"

-- | The directory outside the tree the race puts links to at the tree's
-- names, in the directory given.
linkedDirectory :: FilePath -> FilePath
linkedDirectory base = base </> "sentinel-dir"

-- | What an entry named as one of the tree's, waiting outside it, is.
data Waiting = WaitingFile | WaitingDirectory

-- | The mode a waiting entry is given: one without all its owner's bits.
waitingMode :: Waiting -> String
waitingMode kind = case kind of
  WaitingFile -> "0600"
  WaitingDirectory -> "0500"

-- | The entries named as the tree's own that wait in the directories the
-- race moves the tree's directories into, the directory given, where each
-- directory its owner may not read is moved, and its directory
-- @outside@, where the mover is moved: each of the tree's names, but for
-- the mover's in @outside@, which the race moves the mover to.  A
-- directory is empty, so a removal would remove it with one call.
outsideNames :: FilePath -> [(FilePath, Waiting)]
outsideNames base = named base ++ [(path, kind) | (path, kind) <- named (base </> "outside"), path /= base </> "outside" </> "mover"]
  where
    named dir =
      (dir </> "mover", WaitingDirectory)
        : [(dir </> name, WaitingDirectory) | name <- raceShutNames]
        ++ [(dir </> name, WaitingFile) | name <- raceFileNames]

-- | Every node outside the tree the race must leave as it is.
outsideNodes :: FilePath -> [FilePath]
outsideNodes base = [linkedFile base, linkedDirectory base, linkedDirectory base </> "kept"] ++ map fst (outsideNames base)

-- | What a node is, to compare before and after: its status, and what it
-- holds, a directory's names or a file's bytes; 'Nothing' where it is not
-- there.
data NodeState = NodeState !(Maybe NodeStatus) !(Either [FilePath] BS.ByteString)
  deriving (Eq)

-- | The state of the node at the path.
nodeState :: FilePath -> IO (Maybe NodeState)
nodeState path = do
  there <- Dir.doesPathExist path
  isDirectory <- Dir.doesDirectoryExist path
  case (there, isDirectory) of
    (False, _) -> pure Nothing
    (True, True) -> Just <$> (NodeState <$> nodeStatus path <*> (Left <$> Dir.listDirectory path))
    (True, False) -> Just <$> (NodeState <$> nodeStatus path <*> (Right <$> BS.readFile path))

-- | Race removals of a tree, one a round, until 'raceRoundLimit' rounds
-- have run and one of them was refused for a directory moved out of the
-- tree, or 'raceSeconds' seconds from the start given have passed,
-- answering what came of each round ('raceRound'), the latest first.
raceRounds :: FilePath -> Double -> Int -> [(Either IOException (), Bool)] -> IO [(Either IOException (), Bool)]
raceRounds base start count rounds = do
  now <- getMonotonicTime
  if (count >= raceRoundLimit && any (movedOut . fst) rounds) || now - start >= raceSeconds
    then pure rounds
    else do
      ended <- raceRound base
      raceRounds base start (count + 1) (ended : rounds)

-- | Make the tree, remove it while the racing thread runs, stop the
-- thread, and remove what the race left in and beside the tree with
-- nothing racing, answering how the raced removal ended and whether the
-- one with nothing racing removed all of it.
raceRound :: FilePath -> IO (Either IOException (), Bool)
raceRound base = do
  makeRaceTree tree
  stop <- newIORef False
  outcome <- withAsync (racer base stop) $ \racing -> do
    removed <- try (removeTree tree)
    writeIORef stop True
    wait racing
    pure removed
  let leftovers = tree : (base </> "outside" </> "mover") : [base </> ("stash-" <> name) | name <- raceShutNames]
  cleared <- try (traverse_ removeTree leftovers) :: IO (Either IOException ())
  remaining <- or <$> traverse Dir.doesPathExist leftovers
  pure (outcome, isRight cleared && not remaining)
  where
    tree = base </> "tree"

-- | A tree with a directory to move out and back, directories their owner
-- may not read, which a removal gives their owner's access without
-- opening them, and some files.
makeRaceTree :: FilePath -> IO ()
makeRaceTree tree = do
  Dir.createDirectoryIfMissing True (tree </> "mover" </> "a" </> "b")
  BS.writeFile (tree </> "mover" </> "a" </> "b" </> "file") "m"
  for_ raceShutNames $ \name -> do
    Dir.createDirectoryIfMissing True (tree </> name </> "inside")
    BS.writeFile (tree </> name </> "inside" </> "file") "s"
    Dir.setPermissions (tree </> name) Dir.emptyPermissions
  for_ raceFileNames $ \name -> BS.writeFile (tree </> name) "f"

-- | Until told to stop, move the tree's mover out beside the tree and
-- back, and move each directory its owner may not read out of the tree,
-- put at its name a link to the outside directory and, on Linux, a hard
-- link to the outside file, each then taken away, and move the directory
-- back.  macOS changes such a directory by its name, after reading that
-- it is a directory the process owns, so a hard link put there between
-- the reading and the change, as the race puts one, is changed in its
-- place; the hard link is put there on Linux alone, where the change
-- holds the directory first.  A step that fails, as one does where the
-- removal got there first, is passed over.
racer :: FilePath -> IORef Bool -> IO ()
racer base stop = do
  stopped <- readIORef stop
  unless stopped $ do
    step (Dir.renamePath (tree </> "mover") (base </> "outside" </> "mover"))
    step (Dir.renamePath (base </> "outside" </> "mover") (tree </> "mover"))
    for_ raceShutNames $ \name -> do
      let at = tree </> name
          stash = base </> ("stash-" <> name)
      step (Dir.renamePath at stash)
      when (SI.os == "linux") $ do
        step (hardLink (linkedFile base) at)
        step (Dir.removeFile at)
      step (Dir.createDirectoryLink (linkedDirectory base) at)
      step (Dir.removeFile at)
      step (Dir.renamePath stash at)
    racer base stop
  where
    tree = base </> "tree"
    step action = void (try action :: IO (Either IOException ()))

-- | Whether a refusal of 'grantEach' says what was at the name is no
-- directory: ENOTDIR, or ELOOP where a system says that of a link opened
-- as itself.
noDirectory :: Errno -> Bool
noDirectory errno = errno == eNOTDIR || errno == eLOOP

-- | Give each entry of the directory at the path its owner's access
-- without opening it, through the call a removal makes, answering () or
-- the errno each was refused with.
grantEach :: FilePath -> [FilePath] -> IO [Either Errno ()]
#if defined(mingw32_HOST_OS)
grantEach _ _ = pure []
#else
grantEach dir names =
  Exception.bracket (openFd dir ReadOnly defaultFileFlags {directory = True, cloexec = True}) closeFd $ \(Fd fd) ->
    for names $ \name -> withCString name $ \cname -> do
      answer <- c_nn_tree_grant_owner fd cname
      if answer == 0 then pure (Right ()) else Left <$> CError.getErrno

foreign import ccall unsafe "nn_tree.h nn_tree_grant_owner"
  c_nn_tree_grant_owner :: CInt -> CString -> IO CInt
#endif

-- | Make a second name for a file, a hard link.
hardLink :: FilePath -> FilePath -> IO ()
#if defined(mingw32_HOST_OS)
hardLink _ _ = ioError (userError "the race makes hard links on POSIX alone")
#else
hardLink = createLink
#endif

-- | The names of the tree's directories their owner may not read.
raceShutNames :: [FilePath]
raceShutNames = ["shut-" <> show number | number <- [1 :: Int .. 4]]

-- | The names of the tree's files.
raceFileNames :: [FilePath]
raceFileNames = ["file-" <> show number | number <- [1 :: Int .. 8]]

-- | The rounds the child races, more if none of them has yet been refused
-- for a directory moved out of the tree.
raceRoundLimit :: Int
raceRoundLimit = 300

-- | The most seconds the child spends starting rounds; it stops there
-- whatever it has seen, and one refusal for a directory moved out of the
-- tree it has not seen by then fails the test.
raceSeconds :: Double
raceSeconds = 10

-- | How long the parent waits for the child, far past what its rounds
-- take, so only a removal that never ends trips it.
raceChildMicros :: Int
raceChildMicros = 120 * 1000000
