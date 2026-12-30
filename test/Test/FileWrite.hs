{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Tests of a file written whole in the place of another: what it keeps of
-- the one that was there, what refuses it, and that nothing is left beside
-- it.
module Test.FileWrite
  ( testFileWrite,
  )
where

import Control.Exception (IOException, bracket, bracket_, try)
import Control.Monad (unless, void, when)
import Control.Monad.Except (runExceptT)
import Data.Bifunctor (first)
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.Foldable (traverse_)
import Data.List (sort)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import DirDacl (Dacl (..), DaclEntry (..), entryDacl)
import Nix.FileWrite (GroupBits (..), otherGroupMode, replaceFile)
import NodeStatus (NodeStatus (..), nodeStatus)
import qualified System.Directory as Dir
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (IOMode (ReadWriteMode), withBinaryFile)
import qualified System.Info as SI
import qualified System.Process as Proc
import System.Timeout (timeout)
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, runTest, runTestM)
import Test.WindowsSandbox (PrivilegeState (..), walkPrivilegeStates, withPrivilegeStates)
#if defined(mingw32_HOST_OS)
import Foreign.C.String (CString, CWString, withCWString)
import Foreign.C.Types (CInt (..), CULong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import Nix.Store.Access (withOwnerOnlyDescriptor)
#else
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import System.Posix.Internals (c_close, withFilePath)
#endif

-- | A file replaced on this machine.
testFileWrite :: IO [Bool]
testFileWrite = do
  putStrLn "file-write"
  base <- Dir.getTemporaryDirectory >>= Dir.canonicalizePath
  let root = base </> "nova-nix-test-file-write"
      replacing path bytes = runExceptT (replaceFile path bytes)
      -- A folder of its own for each test, which holds what the test makes.
      within name action = do
        let folder = root </> name
        Dir.createDirectoryIfMissing True folder
        action folder
      modeOf path = fmap nsPermissions <$> nodeStatus path
      onWindows = SI.os == "mingw32"
      -- On Windows the reason is in the system's own words.
      refusedAs label doing path why outcome =
        let named = doing <> " \"" <> T.pack path <> "\": "
            compared = if onWindows then T.take (T.length named) else id
         in assertEqual label (Left (compared (named <> why))) (first compared outcome)
      -- What a class of accounts may do, the owner's 6 bits up, the group's 3.
      mayDo classShift mode = (mode `shiftR` classShift) .&. 0o7
      allows held may = held .&. may == held
      opensNothing bits mode =
        mayDo 6 narrowed == mayDo 6 mode && and [mayDo new narrowed `allows` mayDo old mode | new <- [0, 3], old <- [0, 3]]
        where
          narrowed = otherGroupMode bits mode
  bracket_ (forceRemoveIfExists root *> Dir.createDirectoryIfMissing True root) (forceRemoveIfExists root) $
    sequence
      [ runTest "whatever the mode, a file of another group opens to nobody what the one before it did not" $
          assertEqual "modes that open something" [] [(bits, mode) | bits <- [minBound .. maxBound], mode <- [0 .. 0o777], not (opensNothing bits mode)],
        runTest "a file that everyone may read stays so in another group, and one that its group alone may read is closed" $
          assertEqual "modes" [0o644, 0o600, 0o644, 0o600] (map (otherGroupMode BitsOfGroup) [0o644, 0o640, 0o664, 0o604])
            `andThen` assertEqual "a list's mask" 0o600 (otherGroupMode MaskOfList 0o664),
        runTestM "a file that is not there is made as any new file is, and nothing is left beside it" . within "new" $ \folder -> do
          BS.writeFile (folder </> "plain") "x"
          outcome <- replacing (folder </> "made") "bytes"
          modes <- traverse (modeOf . (folder </>)) ["plain", "made"]
          bytes <- BS.readFile (folder </> "made")
          names <- Dir.listDirectory folder
          pure $
            assertEqual "outcome" (Right ()) outcome
              `andThen` assertEqual "bytes" "bytes" bytes
              `andThen` assertEqual "mode" (take 1 modes) (drop 1 modes)
              `andThen` assertEqual "names" ["made", "plain"] (sort names),
        runTestM "a file that is there keeps its mode, and nothing is left beside it" . within "kept" $ \folder -> do
          let file = folder </> "file"
          BS.writeFile file "old"
          -- No file mask gives a new file this one.
          permissions <- Dir.getPermissions file
          Dir.setPermissions file (Dir.setOwnerExecutable True permissions)
          before <- modeOf file
          outcome <- replacing file "new"
          after <- modeOf file
          bytes <- BS.readFile file
          names <- Dir.listDirectory folder
          pure $
            assertEqual "outcome" (Right ()) outcome
              `andThen` assertEqual "bytes" "new" bytes
              `andThen` assertEqual "mode" before after
              `andThen` assertEqual "names" ["file"] names,
        keepsList root replacing,
        deniedByList root replacing,
        givesNoList root replacing,
        leavesNothing root replacing,
        keepsGroup root replacing,
        runTestM "what is there and is no regular file is refused and stays, a link among them" . within "others" $ \folder -> do
          let path = (folder </>)
          BS.writeFile (path "file") "old"
          Dir.createDirectory (path "folder")
          -- Windows lets only some accounts make a link, and has no command
          -- for a pipe.
          linked <- try (Dir.createFileLink (path "file") (path "link"))
          unless onWindows $ Proc.callProcess "mkfifo" [path "pipe"]
          before <- sort <$> Dir.listDirectory folder
          onFolder <- replacing (path "folder") "new"
          onLink <- replacing (path "link") "new"
          onPipe <- replacing (path "pipe") "new"
          -- With a reader, a pipe is opened to write as a file is.
          onReadPipe <- if onWindows then pure onPipe else withBinaryFile (path "pipe") ReadWriteMode (const (replacing (path "pipe") "new"))
          when onWindows $ skipping "Windows has no command that makes a pipe in a folder"
          when (isLeft (linked :: Either IOException ())) $ skipping "this account may make no link"
          bytes <- BS.readFile (path "file")
          after <- sort <$> Dir.listDirectory folder
          pure $
            refusedAs "a folder" "opening file" (path "folder") "Is a directory" onFolder
              `andThen` (if isLeft linked then Pass else refusedAs "a link" "opening file" (path "link") "Too many levels of symbolic links" onLink)
              `andThen` (if onWindows then Pass else assertEqual "a pipe" True (either (("opening file \"" <> T.pack (path "pipe") <> "\": ") `T.isPrefixOf`) (const False) onPipe))
              `andThen` (if onWindows then Pass else refusedAs "a pipe that is read" "opening file" (path "pipe") "Not a regular file" onReadPipe)
              `andThen` assertEqual "bytes" "old" bytes
              `andThen` (if onWindows then Pass else assertEqual "names" before after),
        runTestM "a file that may not be written to is refused in upstream's words, and stays" . within "read-only" $ \folder -> do
          let file = folder </> "file"
          BS.writeFile file "old"
          permissions <- Dir.getPermissions file
          Dir.setPermissions file (Dir.setOwnerWritable False permissions)
          writable <- try (withBinaryFile file ReadWriteMode (const (pure ())))
          outcome <- replacing file "new"
          bytes <- BS.readFile file
          case writable of
            Right () -> Pass <$ skipping "root may write to any file"
            Left (_ :: IOException) -> pure (refusedAs "refusal" "opening file" file "Permission denied" outcome `andThen` assertEqual "bytes" "old" bytes),
        runTestM "a folder that takes no new file is refused, naming the file and no other" . within "closed" $ \folder -> do
          let inside = folder </> "inside"
              file = inside </> "file"
          Dir.createDirectory inside
          BS.writeFile file "old"
          permissions <- Dir.getPermissions inside
          (probe, there, absent) <-
            bracket_ (Dir.setPermissions inside (Dir.setOwnerWritable False permissions)) (Dir.setPermissions inside permissions) $
              (,,) <$> try (BS.writeFile (inside </> "probe") "") <*> replacing file "new" <*> replacing (inside </> "new") "new"
          bytes <- BS.readFile file
          case probe of
            Right () -> Pass <$ skipping "no mode of a folder keeps this account from making a file in it"
            Left (_ :: IOException) ->
              pure $
                refusedAs "a file there" "making a new file beside" file "Permission denied" there
                  `andThen` refusedAs "none there" "opening file" (inside </> "new") "Permission denied" absent
                  `andThen` assertEqual "bytes" "old" bytes,
        runTestM "a folder that is not there is named by the file" . within "absent" $ \folder ->
          refusedAs "refusal" "opening file" (folder </> "no" </> "file") "No such file or directory" <$> replacing (folder </> "no" </> "file") "x",
        foreignGroup root replacing,
        closedFromBirth root,
        runTestM "a file in a folder whose path is longer than Windows gives a program is replaced" . within "long" $ \folder -> do
          let deep = foldl (</>) folder (replicate 3 (replicate 100 'x'))
          Dir.createDirectoryIfMissing True deep
          BS.writeFile (deep </> "file") "old"
          there <- replacing (deep </> "file") "new"
          made <- replacing (deep </> "made") "made"
          contents <- traverse (BS.readFile . (deep </>)) ["file", "made"]
          names <- sort <$> Dir.listDirectory deep
          pure $
            assertEqual "outcomes" [Right (), Right ()] [there, made]
              `andThen` assertEqual "bytes" ["new", "made"] contents
              `andThen` assertEqual "names" ["file", "made"] names,
        runTestM "a write that is interrupted leaves the old bytes or the new ones, and nothing beside them" . within "interrupted" $ \folder -> do
          let file = folder </> "file"
              (old, new) = (BS.replicate 100000 0x61, BS.replicate 100000 0x62)
              interrupted microseconds = do
                BS.writeFile file old
                answer <- timeout microseconds (replacing file new)
                bytes <- BS.readFile file
                names <- Dir.listDirectory folder
                pure (answer, bytes `elem` (new : [old | isNothing answer]), names)
          outcomes <- traverse interrupted ([5, 10 .. 500] <> [540, 580 .. 4500])
          pure $
            assertEqual "other than one whole file" [] [outcome | outcome@(answer, whole, names) <- outcomes, not whole || names /= ["file"] || maybe False isLeft answer]
              `andThen` assertEqual "whether any was interrupted" True (or [isNothing answer | (answer, _, _) <- outcomes])
      ]

-- | Say that a test, or a part of one, cannot be done here, and why.
skipping :: String -> IO ()
skipping why = putStrLn ("  SKIP  " <> why)

-- | Replace a file, as a test is given it.
type Replacing = FilePath -> ByteString -> IO (Either Text ())

-- | The commands of a host for access lists.
data Lists = Lists
  { -- | What the list of a file says.
    listOf :: FilePath -> IO Text,
    -- | Give a file a list of its own.
    giveOwn :: FilePath -> IO (),
    -- | Have a folder give a list to each new file in it.
    passOn :: FilePath -> IO (),
    -- | Keep a file from being removed, and by its folder too where that can
    -- allow it.
    keepThere :: FilePath -> IO (),
    -- | Have a folder keep each new file in it from being removed.
    keepEach :: FilePath -> IO (),
    -- | Take back what the others gave a file or a folder.
    takeBack :: FilePath -> IO ()
  }

-- | Run a test in a folder of its own with the host's commands for lists, or
-- skip it on a host without them.
withLists :: FilePath -> (Lists -> FilePath -> IO TestResult) -> IO TestResult
withLists folder test =
  hostLists >>= \case
    Nothing -> Pass <$ skipping "no command here gives a file an access list"
    Just lists -> do
      Dir.createDirectoryIfMissing True folder
      outcome <- try (test lists folder)
      -- A list may keep the folder from being removed.
      names <- Dir.listDirectory folder
      traverse_ (takeBack lists) (folder : map (folder </>) names)
      either (\(failure :: IOException) -> pure (Fail (T.pack (show failure)))) pure outcome

hostLists :: IO (Maybe Lists)
hostLists = case SI.os of
  "mingw32" ->
    pure . Just $
      Lists
        { listOf = fmap (T.pack . show) . entryDacl,
          giveOwn = \file -> quiet "icacls" [file, "/inheritance:d"],
          passOn = \folder -> quiet "icacls" [folder, "/grant", "*S-1-5-32-546:(OI)(R)"],
          keepThere = \file -> do
            quiet "icacls" [takeDirectory file, "/deny", "*S-1-1-0:(DC)"]
            quiet "icacls" [file, "/deny", "*S-1-1-0:(DE)"],
          keepEach = \folder -> quiet "icacls" [folder, "/deny", "*S-1-1-0:(DC)", "*S-1-1-0:(OI)(IO)(DE)"],
          takeBack = \path -> quiet "icacls" [path, "/reset"]
        }
  "darwin" ->
    pure . Just $
      Lists
        { -- Past the line of the file itself, which has its time and size.
          listOf = fmap (T.unlines . drop 1) . reading "/bin/ls" ["-le"],
          giveOwn = \file -> quiet "/bin/chmod" ["+a", "everyone allow readextattr", file],
          passOn = \folder -> quiet "/bin/chmod" ["+a", "everyone allow read,write,file_inherit", folder],
          keepThere = \file -> quiet "/bin/chmod" ["+a", "everyone deny delete", file],
          keepEach = \folder -> quiet "/bin/chmod" ["+a", "everyone deny delete,delete_child,file_inherit", folder],
          takeBack = \path -> quiet "/bin/chmod" ["-N", path]
        }
  _ -> do
    commands <- traverse Dir.findExecutable ["setfacl", "getfacl"]
    probe <- (</> "nova-nix-test-file-list") <$> Dir.getTemporaryDirectory
    -- The commands may be there and the file system keep no list.
    kept <- try (BS.writeFile probe "" *> quiet "setfacl" ["-m", "u:65534:r", probe])
    forceRemoveIfExists probe
    pure $ case kept of
      Right ()
        | all isJust commands ->
            Just
              Lists
                { listOf = fmap T.unlines . reading "getfacl" ["--omit-header", "--absolute-names", "--numeric"],
                  giveOwn = \file -> quiet "setfacl" ["-m", "u:65534:rw,g::-,m::rw", file],
                  passOn = \folder -> quiet "setfacl" ["-d", "-m", "u:65534:rw", folder],
                  -- The folder alone says whether a file may be removed.
                  keepThere = const (pure ()),
                  keepEach = const (pure ()),
                  takeBack = \path -> quiet "setfacl" ["-b", path]
                }
      Left (_ :: IOException) -> Nothing
      _ -> Nothing
  where
    quiet command arguments = void (Proc.readProcess command arguments "")
    reading command arguments path = T.lines . T.pack <$> Proc.readProcess command (arguments ++ [path]) ""

-- | A file with a list of its own, and one that has what a new file has, which
-- on Windows is the entries it inherits.
keepsList :: FilePath -> Replacing -> IO Bool
keepsList root replacing = runTestM "a file keeps its access list, and what of it is inherited" . withLists (root </> "list") $ \lists folder -> do
  let files = map (folder </>) ["file", "plain"]
  traverse_ (`BS.writeFile` "old") files
  traverse_ (giveOwn lists) (take 1 files)
  before <- traverse (listOf lists) files
  outcomes <- traverse (`replacing` "new") files
  after <- traverse (listOf lists) files
  pure $
    assertEqual "outcomes" [Right (), Right ()] outcomes
      `andThen` assertEqual "whether the two lists are one" [False] (zipWith (==) before (drop 1 before))
      `andThen` assertEqual "lists" before after

-- | A file whose list and not its mode says whether it may be written to.
deniedByList :: FilePath -> Replacing -> IO Bool
deniedByList root replacing =
  runTestM "a file whose list denies writing to it is refused, and one whose list denies adding to it alone is replaced" $
    if SI.os /= "darwin"
      then Pass <$ skipping "only a list of macOS tells the two apart"
      else withLists (root </> "denied") $ \lists folder -> do
        let files = map (folder </>) ["written", "added"]
            deny (right, file) = Proc.callProcess "/bin/chmod" ["+a", "everyone deny " <> right, file]
        traverse_ (`BS.writeFile` "old") files
        traverse_ deny (zip ["write", "append"] files)
        outcomes <- traverse (`replacing` "new") files
        contents <- traverse BS.readFile files
        listed <- traverse (listOf lists) files
        pure $
          assertEqual "outcomes" [Left ("opening file \"" <> T.pack file <> "\": Permission denied") | file <- take 1 files] (take 1 outcomes)
            `andThen` assertEqual "the other's" [Right ()] (drop 1 outcomes)
            `andThen` assertEqual "bytes" ["old", "new"] contents
            `andThen` assertEqual "lists" [" 0: group:everyone deny write\n", " 0: group:everyone deny append\n"] listed

givesNoList :: FilePath -> Replacing -> IO Bool
givesNoList root replacing = runTestM "a file that has nothing of the list its folder gives each new file is given nothing of it" . withLists (root </> "no-list") $ \lists folder -> do
  let file = folder </> "file"
  BS.writeFile file "old"
  -- Windows gives the entry to the files that are there, too, where their
  -- lists take any.
  when (SI.os == "mingw32") $ giveOwn lists file
  passOn lists folder
  before <- listOf lists file
  outcome <- replacing file "new"
  after <- listOf lists file
  BS.writeFile (folder </> "plain") "new"
  plain <- listOf lists (folder </> "plain")
  made <- replacing (folder </> "made") "new"
  given <- listOf lists (folder </> "made")
  pure $
    assertEqual "outcome" (Right ()) outcome
      `andThen` assertEqual "what the folder gives" True (before /= plain)
      `andThen` assertEqual "list" before after
      `andThen` assertEqual "a new file" (Right (), plain) (made, given)

leavesNothing :: FilePath -> Replacing -> IO Bool
leavesNothing root replacing = runTestM "a file whose list keeps it from being removed is whole after a write, and nothing is left beside it" . withLists (root </> "undeletable") $ \lists folder -> do
  let file = folder </> "file"
  BS.writeFile file "old"
  keepThere lists file
  outcome <- withoutBackupPrivileges (replacing file "new")
  bytes <- BS.readFile file
  names <- Dir.listDirectory folder
  let refused = either (("replacing \"" <> T.pack file <> "\": ") `T.isPrefixOf`) (const False) outcome && bytes == "old"
      replaced = outcome == Right () && bytes == "new"
  -- Whether a new file can be renamed there is the system's to say.
  keepEach lists folder
  made <- replacing (folder </> "made") "new"
  after <- sort <$> Dir.listDirectory folder
  pure $
    assertEqual "names" ["file"] names
      `andThen` assertEqual "names with a new file" ("file" : ["made" | made == Right ()]) after
      `andThen` assertEqual ("the file, after " <> T.pack (show (outcome, bytes))) True (if SI.os `elem` ["darwin", "mingw32"] then refused else replaced)

-- | Run an action as an account without the privileges to back up and to
-- restore files, which pass over what a list denies, and which a process of an
-- administrator's may have on.  Off Windows, and where the process does not
-- hold both, it runs as it is.
withoutBackupPrivileges :: IO a -> IO a
withoutBackupPrivileges action = do
  held <- walkPrivilegeStates
  if any (`elem` held) [PrivilegeLacking, PrivilegeUnread]
    then action
    else withPrivilegeStates [PrivilegeDisabled, PrivilegeDisabled] action

-- | A file of another of the user's groups than a new one there has.
keepsGroup :: FilePath -> Replacing -> IO Bool
keepsGroup root replacing = runTestM "a file of another group that the user is in keeps it and what the group may do" $ do
  let folder = root </> "group"
      file = folder </> "file"
      -- The mode, the owner and the group.
      facts = map (T.take 10) . (\columns -> take 1 columns <> take 2 (drop 2 columns)) . T.words . T.pack <$> Proc.readProcess "ls" ["-ln", file] ""
      given group = either (\(_ :: IOException) -> False) (const True) <$> try (Proc.readProcess "chgrp" [group, file] "")
  Dir.createDirectoryIfMissing True folder
  BS.writeFile file "old"
  if SI.os == "mingw32"
    then pure Pass
    else do
      own <- drop 2 <$> facts
      groups <- filter ((`notElem` own) . T.pack) . words <$> Proc.readProcess "id" ["-G"] ""
      moved <- anyM given groups
      Proc.callProcess "chmod" ["664", file]
      before <- facts
      outcome <- replacing file "new"
      after <- facts
      if moved
        then
          pure $
            assertEqual "outcome" (Right ()) outcome
              `andThen` assertEqual "another group" True (drop 2 before /= own)
              `andThen` assertEqual "mode, owner and group" before after
        else Pass <$ skipping "the user is in one group alone"
  where
    anyM check = foldr (\item rest -> check item >>= \held -> if held then pure True else rest) (pure False)

-- | A file of a group that the user is not in, as one moved out of @/tmp@ is
-- on macOS, whose files have their folder's group.
foreignGroup :: FilePath -> Replacing -> IO Bool
foreignGroup root replacing = runTestM "a file of a group that the user is not in is replaced, open to nobody it was closed to" $ do
  -- The group of /tmp.  There is nothing to test where the user is in it, as
  -- root is, or where a new file here has it too.
  groups <-
    if SI.os == "darwin"
      then do
        own <- words <$> Proc.readProcess "/usr/bin/id" ["-G"] ""
        here <- words <$> Proc.readProcess "/bin/ls" ["-ldn", root] ""
        pure (take 1 (drop 3 here) <> own)
      else pure ["0"]
  if "0" `elem` groups
    then Pass <$ skipping "no file here has a group that the user is not in"
    else do
      process <- Proc.getCurrentPid
      let outside = "/private/tmp" </> takeFileName root <> "-" <> show process
          moved mode name = do
            let file = root </> name
            Dir.createDirectoryIfMissing True outside
            BS.writeFile (outside </> name) "old"
            Proc.callProcess "/bin/chmod" [mode, outside </> name]
            Proc.callProcess "/bin/chmod" ["+a", listed, outside </> name]
            Dir.renameFile (outside </> name) file
            outcome <- replacing file "new"
            list <- drop 1 . lines <$> Proc.readProcess "/bin/ls" ["-le", file] ""
            bytes <- BS.readFile file
            permissions <- fmap nsPermissions <$> nodeStatus file
            pure (outcome, bytes, permissions, list)
          -- Its list says what it said, whatever the group.
          listed = "everyone deny readextattr"
          replaced mode = (Right (), "new", Just mode, [" 0: group:" <> listed])
      bracket_ (pure ()) (Dir.removePathForcibly outside) $
        assertEqual "replaced" [replaced 0o644, replaced 0o600]
          <$> traverse (uncurry moved) [("644", "open"), ("640", "shared")]

-- | The new file as it is made to take a file's place, before it is given
-- anything of that one.
closedFromBirth :: FilePath -> IO Bool
closedFromBirth root = runTestM "the new file is open to its owner alone from its first moment, whatever its folder gives each new file" . withLists (root </> "birth") $ \lists folder -> do
  let file = folder </> "file"
  passOn lists folder
  BS.writeFile (folder </> "plain") ""
  plain <- listOf lists (folder </> "plain")
  born <- makeForPlace folder file (listOf lists file)
  permissions <- fmap nsPermissions <$> nodeStatus file
  pure $ case SI.os of
    "mingw32" -> assertEqual "list" (T.pack (show (Just (Dacl True [DaclEntry 0 0 0x1F01FF (Just "S-1-3-4")])))) born
    -- What the folder gives is held to nothing by the group bits.
    "linux" -> assertEqual "mode" (Just 0o600) permissions `andThen` assertEqual "what the folder gives" True ("mask::---" `T.isInfixOf` born)
    _ -> assertEqual "mode" (Just 0o600) permissions `andThen` assertEqual "what the folder gives" True (plain /= "") `andThen` assertEqual "list" "" born

-- | Make the file in the folder as 'replaceFile' makes the one that is to take
-- a file's place, and run an action while it is held open.  What it is made
-- with is tested here alone: 'replaceFile' gives it the old file's list a moment
-- later, after which nothing tells how it was made.
makeForPlace :: FilePath -> FilePath -> IO a -> IO a
#if defined(mingw32_HOST_OS)
makeForPlace folder file action =
  withOwnerOnlyDescriptor $ \descriptor ->
    withCWString folder $ \inside -> withCWString (takeFileName file) $ \name ->
      holding (c_nn_node_open inside) $ \parent ->
        holding (c_nn_node_entry parent name entryCreate accessSynchronize descriptor) (const action)
  where
    holding open use = bracket (opened open) c_close_handle use
    opened open = alloca $ \nodeOut -> alloca $ \failedOut -> do
      code <- open nodeOut failedOut
      when (code /= 0) (ioError (userError ("making " <> file <> " failed, error " <> show code)))
      peek nodeOut
    -- NN_ENTRY_CREATE (nn_winfs.h) and SYNCHRONIZE (winnt.h).
    entryCreate = 2
    accessSynchronize = 0x100000

foreign import ccall safe "nn_node_open"
  c_nn_node_open :: CWString -> Ptr (Ptr ()) -> Ptr CString -> IO CULong

foreign import ccall safe "nn_node_entry"
  c_nn_node_entry :: Ptr () -> CWString -> CInt -> CULong -> Ptr () -> Ptr (Ptr ()) -> Ptr CString -> IO CULong

foreign import ccall unsafe "CloseHandle"
  c_close_handle :: Ptr () -> IO CInt
#else
makeForPlace folder file action =
  bracket (withFilePath folder (withFilePath file . c_nn_access_list_new_file)) (void . c_close) (const action)

foreign import ccall safe "nn_access_list_new_file"
  c_nn_access_list_new_file :: CString -> CString -> IO CInt
#endif
