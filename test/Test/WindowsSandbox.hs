{-# LANGUAGE ScopedTypeVariables #-}

-- | The sandbox helper's Windows backend (@sandbox\/windows.c@), run as
-- the service that logs each build slot on runs it.
--
-- Most of its checks need that service's account: a virtual account
-- holding the privileges that start a process as another account.  CI's
-- Windows build runs the suite as an administrator
-- ('windowsSandboxInstall'), given the runner's user, whose files, hive
-- and processes a build must not reach.  That run makes the build
-- accounts' group, two slot accounts in it, named as the installer names
-- them and with the batch logon right, an administrator that is in no
-- such group, and a test service that runs as its virtual account with
-- those privileges; lays out a directory that only the service, SYSTEM
-- and administrators may use, and writes there what the checks are given,
-- the accounts' passwords among it; starts the service, waits for it to
-- stop, and prints the checks' log.  It removes the service and the
-- accounts, each one's rights first, however the checks end.  The service
-- ('windowsSandboxService') runs the checks as a process of its own
-- ('windowsSandboxAccounts'), which logs each slot on as the service that
-- runs builds does ('Nix.Builder.BuildUser'), hands its token to the
-- helper by duplication, and runs the helper over the plans
-- 'Sandbox.renderWindowsPlan' writes, with the suite itself as the
-- builder ('windowsSandboxBuilder'); and builds a derivation through
-- "Nix.Builder" as the service does, in a slot of the group.  The suite's
-- own run, as a user without those privileges, checks that the probe and
-- a run report the step that needs them ('testWindowsSandboxIO').
module Test.WindowsSandbox
  ( testWindowsSandboxIO,
    windowsSandboxInstallFlag,
    windowsSandboxInstall,
    windowsSandboxServiceFlag,
    windowsSandboxService,
    windowsSandboxAccountsFlag,
    windowsSandboxAccounts,
    windowsSandboxBuilderFlag,
    windowsSandboxBuilder,

    -- * Accounts the administrator's runs make
    SlotAccount (..),
    accountPrefix,
    withBuildersGroup,
    withAccount,
    makeAccount,
    removeAccount,
    LoggedOn (..),
    withLogon,

    -- * Directories with a DACL of their own
    makeDirectory,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, poll, wait, waitCatch, withAsync)
import Control.Exception (IOException, SomeException, bracket, finally, mask_, try)
import Control.Monad (unless, void, when, (<=<))
import Data.Bits (complement, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Either (isLeft)
import Data.Foldable (traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (intercalate, isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word64)
import qualified DirDacl
import Foreign.C.Error (Errno (..), eINVAL)
import Foreign.C.String (CString, CWString, peekCString, peekCWString, withCString, withCWString)
import Foreign.C.Types (CInt (..), CULLong (..), CULong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr, nullPtr, ptrToWordPtr)
import Foreign.Storable (peek, poke)
import GHC.Clock (getMonotonicTime)
import GHC.IO.Handle (hDuplicateTo)
import qualified Nix.Builder as Builder
import qualified Nix.Builder.BuildDir as BuildDir
import qualified Nix.Builder.BuildUser as BuildUser
import Nix.Builder.Quarantine (giveSlotsBack, quarantineFileName, slotSetAside)
import qualified Nix.Builder.Sandbox as Sandbox
import qualified Nix.Builder.Sandbox.Spawn as Spawn
import Nix.Builder.Settings (MachineDefaults (..), UserPool (..), settingsBuildConfig)
import Nix.Config (NixConfig (..), defaultNixConfig)
import Nix.Daemon.BuildAccounts (passwordFilePath, passwordFromText, renderPasswordFile, slotName, slotNumber, stateDirectory)
import Nix.Derivation (Derivation (..))
import Nix.Logger (Level (..), Logger, plainLogger)
import Nix.Store (Store (..), canonicalizeMetadata, closeStore, openStore, rewriteStoreHashes)
import Nix.Store.Access (Sid, SlotIdentity (..), createStoreDirectory, sidFromText, sidText)
import Nix.Store.CaseSensitive (processCaseHack)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Metadata (OutputOwner (..), canonicalizeOutput, ownedByAnother, writableByOthers)
import Nix.Store.Path (StoreDir (..), defaultStoreDir, storePathToFilePath, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Store.Tree (clearTreeTo, openKeptTree, placeFile, removeTree, writeNewFile)
import Nix.Store.TreeWalk (heldNodeWaitSeconds, heldOpenStatus, isHeldOpenError)
import Nix.Substituter (OpeningScope (..))
import qualified NovaCache.Base64 as B64
import Numeric (showFFloat, showHex)
import qualified System.Directory as Dir
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.FilePath (takeDirectory, takeDrive, takeFileName, (</>))
import System.IO (BufferMode (..), Handle, IOMode (..), hClose, hFlush, hSetBuffering, stderr, stdout, withBinaryFile)
import System.IO.Error (ioeGetFileName)
import qualified System.Info as SI
import qualified System.Process as Proc
import System.Timeout (timeout)
import Test.Builder (processWaitMicros, sandboxHelperVar, startWaitMicros, waitUntil, waitUntilWithin)
import Test.Harness (TestResult (..), andThen, assertEqual, bytesText, mkTestBuildDrv, runTest, runTestM, testDrvPath, testLogger)
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- Windows' calls (test/cbits/nn_test_sandbox_windows.c)
-- ---------------------------------------------------------------------------

foreign import ccall unsafe "nova_test_account_make"
  c_account_make :: CWString -> Ptr CWString -> Ptr CString -> IO CULong

foreign import ccall unsafe "nova_test_group_make"
  c_group_make :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_group_add"
  c_group_add :: CWString -> CWString -> IO CULong

foreign import ccall unsafe "nova_test_group_remove"
  c_group_remove :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_account_sid"
  c_account_sid :: CWString -> Ptr CWString -> IO CULong

foreign import ccall unsafe "nova_test_mkdir"
  c_mkdir :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_lock"
  c_lock :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_open_to"
  c_open_to :: CWString -> CWString -> CWString -> IO CULong

foreign import ccall unsafe "nova_test_restrict_process"
  c_restrict_process :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_account_remove"
  c_account_remove :: CWString -> Ptr CString -> IO CULong

foreign import ccall unsafe "nova_test_account_grant"
  c_account_grant :: CWString -> CWString -> Ptr CString -> IO CULong

foreign import ccall unsafe "nova_test_service_install"
  c_service_install :: CWString -> CWString -> Ptr CWString -> Ptr CString -> IO CULong

foreign import ccall unsafe "nova_test_service_start"
  c_service_start :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_service_state"
  c_service_state :: CWString -> Ptr CULong -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_service_remove"
  c_service_remove :: CWString -> Ptr CString -> IO CULong

-- Safe, as it returns only once the service has stopped.
foreign import ccall safe "nova_test_service_dispatch"
  c_service_dispatch :: CWString -> CWString -> IO CULong

-- The production calls a service makes for a slot (cbits/nn_build_slots.c).
foreign import ccall unsafe "nn_slot_logon"
  c_slot_logon :: CWString -> CWString -> CWString -> Ptr CWString -> Ptr CWString -> Ptr Word64 -> Ptr (Ptr ()) -> Ptr CWString -> Ptr CString -> IO Word32

foreign import ccall unsafe "nn_slot_lock_open"
  c_slot_lock_open :: CWString -> Ptr (Ptr ()) -> Ptr CString -> IO Word32

foreign import ccall unsafe "nova_test_close_handle"
  c_close_handle :: Ptr () -> IO CULong

foreign import ccall unsafe "nova_test_local_free"
  c_local_free :: CWString -> IO ()

foreign import ccall unsafe "nova_test_directory_with_sddl"
  c_directory_with_sddl :: CWString -> CWString -> IO CULong

foreign import ccall unsafe "nova_test_set_sddl"
  c_set_sddl :: CWString -> CWString -> IO CULong

foreign import ccall unsafe "nova_test_kernel_set_dacl"
  c_kernel_set_dacl :: CWString -> CWString -> IO CULong

foreign import ccall unsafe "nova_test_start_as"
  c_start_as :: Ptr () -> CWString -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_process_running"
  c_process_running :: CULong -> IO CInt

foreign import ccall unsafe "nova_test_token_user"
  c_token_user :: Ptr CWString -> IO CULong

foreign import ccall unsafe "nova_test_user_object_name"
  c_user_object_name :: CInt -> CWString -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_logon_id"
  c_logon_id :: Ptr CULong -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_open_station"
  c_open_station :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_station_dacl"
  c_station_dacl :: CWString -> Ptr CWString -> IO CULong

foreign import ccall unsafe "nova_test_account_processes"
  c_account_processes :: CWString -> CWString -> CULong -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_stdout_value"
  c_stdout_value :: IO CULong

foreign import ccall unsafe "nova_test_hold_handle"
  c_hold_handle :: CULong -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_in_job"
  c_in_job :: IO CInt

foreign import ccall unsafe "nova_test_console"
  c_console :: IO CULong

foreign import ccall unsafe "nova_test_commit"
  c_commit :: CULLong -> IO CULong

foreign import ccall unsafe "nova_test_start"
  c_start :: CWString -> CULong -> Ptr CULong -> Ptr (Ptr ()) -> IO CULong

-- Safe, as it blocks until the process it waits for ends.
foreign import ccall safe "nova_test_wait"
  c_wait :: Ptr () -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_crash"
  c_crash :: IO ()

foreign import ccall unsafe "nova_test_open"
  c_open :: CWString -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_create"
  c_create :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_delete"
  c_delete :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_list"
  c_list :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_open_key"
  c_open_key :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_open_process"
  c_open_process :: CULong -> IO CULong

-- The oplock calls are safe: a request is made again where the file is
-- briefly open for another, and the release waits for the request to end.
foreign import ccall safe "nova_test_oplock_request"
  c_oplock_request :: CWString -> Ptr (Ptr ()) -> IO CULong

foreign import ccall safe "nova_test_oplock_release"
  c_oplock_release :: Ptr () -> IO ()

-- Whether the oplock has broken: 0 while it holds, 1 once its request has
-- completed, with the status it completed with, the level the oplock had,
-- the level it was broken to and the flags.
foreign import ccall unsafe "nova_test_oplock_broken"
  c_oplock_broken :: Ptr () -> Ptr CULong -> Ptr CULong -> Ptr CULong -> Ptr CULong -> IO CInt

-- A process held open to query it, so that its ID names it until it is
-- closed, and its exit code.
foreign import ccall unsafe "nova_test_process_open"
  c_process_open :: CULong -> Ptr (Ptr ()) -> IO CULong

foreign import ccall unsafe "nova_test_process_exit_code"
  c_process_exit_code :: Ptr () -> Ptr CULong -> IO CULong

-- What a build plants in a tree: a hard link to a file and a junction to a
-- directory, each answering 0 or the Win32 error of the step that failed.
foreign import ccall unsafe "nova_test_hard_link"
  c_hard_link :: CWString -> CWString -> IO CULong

foreign import ccall unsafe "nova_test_junction"
  c_junction :: CWString -> CWString -> IO CULong

-- What the system says of the file at a path: how many names it has, its
-- index on its volume, which every name of it shares, and the name of the
-- volume's file system, written to a buffer of the number of characters
-- given.  The Win32 error of the step that failed, or 0.
foreign import ccall unsafe "nova_test_file_facts"
  c_file_facts :: CWString -> Ptr CULong -> Ptr CULLong -> CWString -> CULong -> IO CULong

-- The status nn_winfs.c answers for a call it cancelled and the seconds it
-- gives each call, which the Haskell side has its own copies of.
foreign import ccall unsafe "nova_test_held_limits"
  c_held_limits :: Ptr CULong -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_set_extended_attribute"
  c_set_extended_attribute :: CWString -> CString -> CString -> IO CULong

foreign import ccall unsafe "nova_test_extended_attribute_bytes"
  c_extended_attribute_bytes :: CWString -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_node_delete_plain"
  c_node_delete_plain :: CWString -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_node_rename_plain"
  c_node_rename_plain :: CWString -> CWString -> CWString -> IO CULong

-- | A wide string the Win32 API allocated, read and then released.
takeWide :: CWString -> IO Text
takeWide wide = (T.pack <$> peekCWString wide) `finally` c_local_free wide

-- | Throw unless a call answered 0, naming the call and its error.
succeeded :: String -> CULong -> IO ()
succeeded call code =
  unless (code == 0) (ioError (userError (call <> " failed with Win32 error " <> show code)))

-- | Throw unless a call that names what failed in it answered 0, naming
-- that, or the call where it names nothing.
succeededNaming :: String -> String -> (Ptr CString -> IO CULong) -> IO ()
succeededNaming call subject run =
  alloca $ \failedOut -> do
    code <- run failedOut
    unless (code == 0) $ do
      failed <- peek failedOut
      named <- if failed == nullPtr then pure call else peekCString failed
      succeeded (named <> " for " <> subject) code

-- | @GENERIC_READ@ (winnt.h).
genericRead :: CULong
genericRead = 0x80000000

-- | @CREATE_BREAKAWAY_FROM_JOB@ (winbase.h).
breakawayFromJob :: CULong
breakawayFromJob = 0x01000000

-- | @ERROR_ACCESS_DENIED@ (winerror.h).
accessDenied :: CULong
accessDenied = 5

-- | @ERROR_FILE_NOT_FOUND@ (winerror.h).
fileNotFound :: Int
fileNotFound = 2

-- | @ERROR_NOT_ALL_ASSIGNED@ (winerror.h): what enabling a privilege the
-- token does not hold answers.
notAllAssigned :: Int
notAllAssigned = 1300

-- | @ERROR_LOGON_FAILURE@ and @ERROR_SHARING_VIOLATION@ (winerror.h): what
-- a logon with a wrong password and the open of a lock another handle
-- holds answer.
logonFailure, sharingViolation :: Word32
logonFailure = 1326
sharingViolation = 32

-- | What a logon answers for an account it will not give, which the
-- production calls name (cbits/nn_build_slots.h): the account this process
-- runs as, one that is an administrator, one whose token holds a
-- privilege a standard user's does not and one whose token holds a group
-- a build account's does not.
ownAccountRefusal, administratorRefusal, privilegedRefusal, groupRefusal :: Word32
ownAccountRefusal = 0x20000001
administratorRefusal = 0x20000002
privilegedRefusal = 0x20000003
groupRefusal = 0x20000005

-- | @SERVICE_STOPPED@ (winsvc.h).
serviceStopped :: CULong
serviceStopped = 1

-- | The code a builder that fails once it is released ends with.
failedBuildExitCode :: Int
failedBuildExitCode = 7

-- | The code a builder's crash raises (@nova_test_crash@).
crashExceptionCode :: Word32
crashExceptionCode = 0xE04E4E01

-- | The exit code the helper ends a build's processes with, the process
-- library's.
endedBuildExitCode :: Int
endedBuildExitCode = 1

-- ---------------------------------------------------------------------------
-- The suite's own run
-- ---------------------------------------------------------------------------

-- | The helper as the suite's own user runs it, which holds neither
-- privilege that starts a process as another account: the probe and a run
-- each fail at enabling them, and a plan the helper refuses is reported
-- as the plan's.  Windows only, with the helper 'sandboxHelperVar' names.
testWindowsSandboxIO :: IO [Bool]
testWindowsSandboxIO = do
  putStrLn "builder/sandbox-windows"
  named <- lookupEnv sandboxHelperVar
  case (SI.os, named) of
    ("mingw32", Just helper) -> do
      present <- Dir.doesFileExist helper
      if present
        then unprivilegedChecks helper
        else (: []) <$> runTest (T.pack sandboxHelperVar <> " names a file") (Fail (T.pack helper))
    ("mingw32", Nothing) -> do
      putStrLn ("  SKIP  needs " ++ sandboxHelperVar)
      pure []
    _ -> do
      putStrLn "  SKIP  Windows only"
      pure []

unprivilegedChecks :: FilePath -> IO [Bool]
unprivilegedChecks helper = case sidFromText localSystemSid of
  Nothing -> (: []) <$> runTest "SYSTEM's SID reads as one" (Fail localSystemSid)
  Just system -> unprivilegedChecksAs helper system

-- | SYSTEM's SID, which a plan whose run never reaches its token names.
localSystemSid :: Text
localSystemSid = "S-1-5-18"

-- | A plan's token value for a run that never reaches its token.
unreachedToken :: Word32
unreachedToken = 4

unprivilegedChecksAs :: FilePath -> Sid -> IO [Bool]
unprivilegedChecksAs helper system = do
  scratch <- Dir.getTemporaryDirectory
  let command = ["cmd.exe"]
      plan = Sandbox.WindowsPlan (pathBytes scratch) unreachedToken system (commandLineOf command) Nothing []
      runPlan rendered = fst <$> capturingBuildLog (\logger -> Spawn.runHelper logger helper rendered scratch command)
  sequence
    [ runTestM "without the privileges that start a build as another account, the probe fails at enabling them, as a run does" $ do
        (code, out, _) <- Proc.readCreateProcessWithExitCode ((Proc.proc helper ["probe"]) {Proc.env = Just []}) ""
        run <- runPlan (Sandbox.renderWindowsPlan plan)
        pure $
          assertEqual "probe" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.ProbePrivileges notAllAssigned Nothing))) (code, Sandbox.parseStatus Sandbox.probeStageName (BS8.pack out))
            `andThen` assertEqual "run" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.WindowsStagePrivileges notAllAssigned Nothing))) (Spawn.hrExit run, windowsRecord (Spawn.hrStatus run)),
      runTestM "a plan the helper refuses is reported as the plan's" $ do
        run <- runPlan (Sandbox.renderWindowsPlan plan {Sandbox.windowsPlanMemoryCap = Just 0})
        pure (assertEqual "run" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.WindowsStagePlan einval Nothing))) (Spawn.hrExit run, windowsRecord (Spawn.hrStatus run)))
    ]

-- | What the helper wrote on its status channel, read with the Windows
-- stages' names.
windowsRecord :: BS.ByteString -> Either Text (Maybe (Sandbox.StatusRecord Sandbox.WindowsStage))
windowsRecord = Sandbox.parseStatus Sandbox.windowsStageName

-- | The errno a plan the helper refuses is reported with.
einval :: Int
einval = case eINVAL of Errno number -> fromIntegral number

-- ---------------------------------------------------------------------------
-- What the checks are given
-- ---------------------------------------------------------------------------

-- | The runner's user, whose own a build must not reach: its SID, its
-- profile, TEMP and APPDATA directories, one of its processes, a file
-- only it may read and a file in its profile.
data Victim = Victim
  { victimSid :: !Text,
    victimProfile :: !FilePath,
    victimTemp :: !FilePath,
    victimAppData :: !FilePath,
    victimPid :: !Word32,
    victimOnlyFile :: !FilePath,
    victimProfileFile :: !FilePath
  }
  deriving (Show, Read)

-- | A slot's account as the service holds it: its name and its password,
-- which the service logs it on with.
data SlotAccount = SlotAccount
  { saName :: !Text,
    saPassword :: !Text
  }
  deriving (Show, Read)

-- | What the checks the test service runs are given: the directory they
-- lay out, which holds their log; the helper, which sits where only
-- administrators can change it, as a process that can start a build as
-- another account runs only a helper that does; a copy of it, in that
-- directory, that an account other than the trusted ones owns; MSYS2's bash; the runner's
-- user; the two slots' accounts; an administrator that is in no group of
-- build accounts; an account in none that holds a privilege a standard
-- user does not and one that raises the integrity level of its logon; an
-- account in none that holds none and is in a local group of its own, with
-- that group's name; a local group with no member; and a local group
-- whose one member is no build account; and a directory of symbolic links
-- and what they lead to.  The service's account may not make an account, a
-- group or a symbolic link, so the administrator's run makes them all,
-- and puts in the build accounts' group an account that is no slot's,
-- which no password file names.  It writes this in that directory, where
-- the service, SYSTEM and administrators alone may read it.
data ServiceChecks = ServiceChecks
  { scRoot :: !FilePath,
    scHelper :: !FilePath,
    scDistrusted :: !FilePath,
    scBash :: !FilePath,
    scVictim :: !Victim,
    scSlotOne :: !SlotAccount,
    scSlotTwo :: !SlotAccount,
    scAdministrator :: !SlotAccount,
    scPrivileged :: !SlotAccount,
    scClockSetter :: !SlotAccount,
    scGrouped :: !SlotAccount,
    scGroupName :: !String,
    scEmptyGroup :: !String,
    scNoSlotsGroup :: !String,
    scSymlinks :: !SymbolicLinks
  }
  deriving (Show, Read)

-- | A tree of the symbolic links the checks remove, which the
-- administrator's run makes, and what they lead to.
data SymbolicLinks = SymbolicLinks
  { -- | A directory holding a file and a link to a directory and a link to
    -- a file.
    slLinked :: !FilePath,
    -- | A directory holding the file the links lead to, @precious@.
    slTarget :: !FilePath
  }
  deriving (Show, Read)

-- | Make the tree of symbolic links in a directory, which the service may
-- change: a directory of a file and two links, one to a directory and one
-- to a file, and the directory and the file they lead to.  Making a
-- symbolic link takes the privilege an administrator's elevated process
-- holds.
makeSymbolicLinks :: FilePath -> IO SymbolicLinks
makeSymbolicLinks directory = do
  let linked = directory </> "links"
      target = directory </> "link-target"
  Dir.createDirectoryIfMissing True target
  BS.writeFile (target </> "precious") "kept"
  Dir.createDirectoryIfMissing True linked
  BS.writeFile (linked </> "plain") "plain"
  Dir.createDirectoryLink target (linked </> "to-directory")
  Dir.createFileLink (target </> "precious") (linked </> "to-file")
  pure (SymbolicLinks linked target)

-- | The file the checks are given in, in their directory.
checksConfig :: FilePath -> FilePath
checksConfig root = root </> "checks"

-- | The checks' log, in their directory.
checksLog :: FilePath -> FilePath
checksLog root = root </> "checks.log"

-- | The name every account the checks use starts with, which CI's step
-- that removes what a run left behind matches.
accountPrefix :: Text
accountPrefix = "nnslot"

-- | The name the test service starts with, which CI's step that removes
-- what a run left behind matches.
servicePrefix :: Text
servicePrefix = "nnsandbox"

-- ---------------------------------------------------------------------------
-- The administrator's run
-- ---------------------------------------------------------------------------

-- | The flag CI's step runs the suite with, as an administrator: the
-- directory the checks' directory is made in, the helper, which must be
-- where only administrators can change it, a copy of it there that the
-- runner's user owns, MSYS2's bash, and the runner's user ('Victim').
windowsSandboxInstallFlag :: String
windowsSandboxInstallFlag = "--windows-sandbox-install"

-- | Make the slot accounts and the test service, run the checks through
-- the service, print their log, and remove the service and the accounts
-- however the checks end; exit 0 only when every check passed.
windowsSandboxInstall :: [String] -> IO ()
windowsSandboxInstall args = case args of
  [parent, helper, distrusted, bash, sid, profile, temp, appData, pidText, onlyFile, profileFile]
    | Just pid <- readMaybe pidText -> do
        hSetBuffering stdout LineBuffering
        tag <- T.pack . show <$> Proc.getCurrentPid
        suite <- getExecutablePath
        let root = parent </> ("nova-nix-sandbox-windows-" <> T.unpack tag)
            service = servicePrefix <> tag
            command = unwords [quoted suite, windowsSandboxServiceFlag, T.unpack service, quoted (checksConfig root)]
            victim = Victim (T.pack sid) profile temp appData pid onlyFile profileFile
            groupName = T.unpack (accountPrefix <> tag <> "grp")
            emptyGroup = T.unpack (accountPrefix <> "empty" <> tag)
            noSlotsGroup = T.unpack (accountPrefix <> "noslots" <> tag)
        code <-
          withBuildersGroup $
            withAccount (slotName firstSlot) $ \one ->
              withAccount (slotName secondSlot) $ \two ->
                withAdministrator (accountPrefix <> tag <> "x") $ \administrator ->
                  withPrivileged raisingPrivilege (accountPrefix <> tag <> "p") $ \privileged ->
                    withPrivileged plainPrivilege (accountPrefix <> tag <> "c") $ \clockSetter ->
                      withGrouped (accountPrefix <> tag <> "g") groupName $ \grouped ->
                        withAccount (accountPrefix <> tag <> "s") $ \_ ->
                          withGroup emptyGroup $
                            withGrouped (accountPrefix <> tag <> "n") noSlotsGroup $ \_ ->
                              withService service command $ \serviceSid ->
                                withChecksRoot root serviceSid $ do
                                  links <- makeSymbolicLinks (root </> "symbolic-links")
                                  BS.writeFile (checksConfig root) (TE.encodeUtf8 (T.pack (show (ServiceChecks root helper distrusted bash victim one two administrator privileged clockSetter grouped groupName emptyGroup noSlotsGroup links))))
                                  runChecks service (checksLog root)
        exitWith code
  _ -> do
    putStrLn ("usage: " <> windowsSandboxInstallFlag <> " PARENT HELPER DISTRUSTED-HELPER BASH SID PROFILE TEMP APPDATA PID USER-ONLY-FILE PROFILE-FILE")
    exitFailure

-- | Run an action with a slot's account made for it, with the batch
-- logon right and a member of the build accounts' group, and removed
-- after it, its right first, however the action ends, a failure to make
-- it included.
withAccount :: Text -> (SlotAccount -> IO a) -> IO a
withAccount name use = (makeAccount name >>= joined >>= use) `finally` removeAccount name
  where
    joined account = do
      withCWString buildersGroupName $ \group ->
        withCWString (T.unpack name) (succeeded ("adding " <> T.unpack name <> " to the group " <> buildersGroupName) <=< c_group_add group)
      pure account

-- | The numbers of the two slots the checks make, which name their
-- accounts as the installer names them ('slotName'): the password file a
-- build reads an account's password from finds it by that number.
firstSlot, secondSlot :: Int
firstSlot = 1
secondSlot = 2

-- | Run an action with an account made for it that is an administrator
-- and in no group of build accounts, and removed after it however the
-- action ends.  Administrators is named in English, as the machines CI
-- runs on name it.
withAdministrator :: Text -> (SlotAccount -> IO a) -> IO a
withAdministrator name use = (makeAccount name >>= elevated >>= use) `finally` removeAccount name
  where
    elevated account = do
      withCWString "Administrators" $ \group ->
        withCWString (T.unpack name) (succeeded ("adding " <> T.unpack name <> " to Administrators") <=< c_group_add group)
      pure account

-- | A privilege a standard user's token does not hold that raises the
-- integrity level of a logon of the account that holds it, and one that
-- does not: the checks make an account for each.
raisingPrivilege, plainPrivilege :: Text
raisingPrivilege = "SeBackupPrivilege"
plainPrivilege = "SeSystemtimePrivilege"

-- | Run an action with an account made for it that is in no group of
-- build accounts and holds the privilege given, and removed after it, its
-- rights first, however the action ends.
withPrivileged :: Text -> Text -> (SlotAccount -> IO a) -> IO a
withPrivileged extra name use = (makeAccount name >>= granted >>= use) `finally` removeAccount name
  where
    granted account = do
      withCWString (T.unpack name) $ \wide -> withCWString (T.unpack extra) $ \privilege ->
        succeededNaming "nova_test_account_grant" (T.unpack name) (c_account_grant wide privilege)
      pure account

-- | Run an action with a local group of the given name made for it and
-- an account made for it that is in that group alone, both removed after
-- it however the action ends, the account first.
withGrouped :: Text -> String -> (SlotAccount -> IO a) -> IO a
withGrouped name group use = withGroup group ((makeAccount name >>= joined >>= use) `finally` removeAccount name)
  where
    joined account = do
      withCWString group $ \wide ->
        withCWString (T.unpack name) (succeeded ("adding " <> T.unpack name <> " to the group " <> group) <=< c_group_add wide)
      pure account

-- | The build accounts' local group, the one the store names
-- ("Nix.Store.Access"), which the checks make and every slot's account
-- is a member of.
buildersGroupName :: String
buildersGroupName = "nixbld"

-- | Run an action with the build accounts' group made for it and removed
-- after it however the action ends.  A group of that name already on the
-- machine fails the checks rather than being taken for theirs.
withBuildersGroup :: IO a -> IO a
withBuildersGroup = withGroup buildersGroupName

-- | Run an action with a local group of the given name made for it, with
-- no member, and removed after it however the action ends.  A group of
-- that name already on the machine fails the checks rather than being
-- taken for theirs.
withGroup :: String -> IO a -> IO a
withGroup name action =
  withCWString name $ \wide -> do
    succeeded ("making the group " <> name) =<< c_group_make wide
    action `finally` (c_group_remove wide >>= reportRemoval)
  where
    reportRemoval code =
      unless (code == 0) (putStrLn ("  removing the group " <> name <> " failed with Win32 error " <> show code))

-- | Run an action given the SID of the build accounts' group as the
-- logon call takes it, the string form.
withBuildersGroupSid :: (CWString -> IO a) -> IO a
withBuildersGroupSid use = do
  group <- buildersGroupSid
  withCWString (T.unpack (sidText group)) use

-- | The SID of the build accounts' group, which the administrator's run
-- made.
buildersGroupSid :: IO Sid
buildersGroupSid = do
  text <- withCWString buildersGroupName $ \wide -> wideResult (c_account_sid wide)
  maybe (ioError (userError ("the group " <> buildersGroupName <> " has no SID: " <> T.unpack text))) pure (sidFromText text)

makeAccount :: Text -> IO SlotAccount
makeAccount name =
  withCWString (T.unpack name) $ \wide -> alloca $ \passwordOut -> do
    succeededNaming "nova_test_account_make" (T.unpack name) (c_account_make wide passwordOut)
    SlotAccount name <$> (takeWide =<< peek passwordOut)

-- | Remove an account the checks used, saying why it could not be, where
-- it could not: CI's step after removes it by its name.
removeAccount :: Text -> IO ()
removeAccount name =
  withCWString (T.unpack name) $ \wide -> alloca $ \failedOut -> do
    code <- c_account_remove wide failedOut
    unless (code == 0) $ do
      failed <- peek failedOut
      call <- if failed == nullPtr then pure "nova_test_account_remove" else peekCString failed
      putStrLn ("  removing the account " <> T.unpack name <> ": " <> call <> " failed with Win32 error " <> show code)

-- | Run an action with the test service made for it, started by the
-- command line given and running as its virtual account, whose SID the
-- action is given, and removed after it, its account's rights first,
-- however the action ends, a failure to make it included.
withService :: Text -> String -> (Sid -> IO a) -> IO a
withService name command use = (installService name command >>= use) `finally` removeService name

installService :: Text -> String -> IO Sid
installService name command =
  withCWString (T.unpack name) $ \wideName -> withCWString command $ \wideCommand -> alloca $ \sidOut -> do
    succeededNaming "nova_test_service_install" (T.unpack name) (c_service_install wideName wideCommand sidOut)
    sidString <- takeWide =<< peek sidOut
    maybe (ioError (userError ("not a SID: " <> T.unpack sidString))) pure (sidFromText sidString)

-- | Remove the test service, saying why it could not be, where it could
-- not: CI's step after removes it by its name.
removeService :: Text -> IO ()
removeService name =
  withCWString (T.unpack name) $ \wide -> alloca $ \failedOut -> do
    code <- c_service_remove wide failedOut
    unless (code == 0) $ do
      failed <- peek failedOut
      call <- if failed == nullPtr then pure "nova_test_service_remove" else peekCString failed
      putStrLn ("  removing the service " <> T.unpack name <> ": " <> call <> " failed with Win32 error " <> show code)

-- | Run an action with the checks' directory made for it and removed
-- after it, saying why it could not be removed, where it could not.
withChecksRoot :: FilePath -> Sid -> IO a -> IO a
withChecksRoot root service action =
  (makeDirectory root (rootSddl service) *> action) `finally` removeRoot
  where
    removeRoot = do
      removed <- try (Dir.removePathForcibly root)
      case removed of
        Left (failure :: IOException) -> putStrLn ("  removing " <> root <> ": " <> show failure)
        Right () -> pure ()

-- | Start the test service, wait for it to stop, print the checks' log,
-- and answer whether every check passed: the service stopped within the
-- wait, with the checks' exit code 0, and the log ends with their count.
runChecks :: Text -> FilePath -> IO ExitCode
runChecks service logPath = do
  withCWString (T.unpack service) (succeeded "starting the test service" <=< c_service_start)
  stopped <- waitUntilWithin checksWaitMicros ((== serviceStopped) . fst <$> serviceState service)
  (_, code) <- serviceState service
  written <- try (BS.readFile logPath)
  let contents = either (\(_ :: IOException) -> "") id written
      counted = any isCount (BS8.lines contents)
  BS8.putStr contents
  unless stopped (putStrLn ("the test service had not stopped within " <> show checksWaitMinutes <> " minutes"))
  putStrLn ("the account checks ended with " <> show code)
  unless counted (putStrLn "the account checks did not finish: their log has no count")
  pure (if stopped && counted && code == 0 then ExitSuccess else ExitFailure 1)
  where
    isCount text = case BS8.words text of
      [flag, _, "passed"] -> flag == BS8.pack (windowsSandboxAccountsFlag <> ":")
      _ -> False

-- | How long the checks may take, in all.
checksWaitMinutes, checksWaitMicros :: Int
checksWaitMinutes = 20
checksWaitMicros = checksWaitMinutes * 60 * 1000000

-- | The test service's state and the code it stopped with.
serviceState :: Text -> IO (CULong, CULong)
serviceState service =
  withCWString (T.unpack service) $ \wide -> alloca $ \stateOut -> alloca $ \codeOut -> do
    succeeded "querying the test service" =<< c_service_state wide stateOut codeOut
    (,) <$> peek stateOut <*> peek codeOut

-- ---------------------------------------------------------------------------
-- The test service
-- ---------------------------------------------------------------------------

-- | The flag the test service is started with: its name, and the file
-- its checks are given in.
windowsSandboxServiceFlag :: String
windowsSandboxServiceFlag = "--windows-sandbox-service"

-- | Run as the test service until it stops, which runs the checks as a
-- process of its own and stops when they end.
windowsSandboxService :: [String] -> IO ()
windowsSandboxService args = case args of
  [name, config] -> do
    self <- getExecutablePath
    let checks = unwords [quoted self, windowsSandboxAccountsFlag, quoted config]
    code <- withCWString name $ \wideName -> withCWString checks (c_service_dispatch wideName)
    unless (code == 0) (exitWith (ExitFailure (fromIntegral code)))
  _ -> exitFailure

-- ---------------------------------------------------------------------------
-- The checks, as the test service
-- ---------------------------------------------------------------------------

-- | The flag the test service starts the checks with: the file they are
-- given in ('ServiceChecks').
windowsSandboxAccountsFlag :: String
windowsSandboxAccountsFlag = "--windows-sandbox-accounts"

-- | Run the checks as the test service, writing what the suite prints to
-- their log, and exit 0 only when every check passed.
windowsSandboxAccounts :: [String] -> IO ()
windowsSandboxAccounts args = case args of
  [config] -> do
    bytes <- BS.readFile config
    case either (const Nothing) (readMaybe . T.unpack) (TE.decodeUtf8' bytes) of
      Just checks ->
        withBinaryFile (checksLog (scRoot checks)) WriteMode $ \logHandle -> do
          redirectOutput logHandle
          results <- accountChecks checks
          let passed = length (filter id results)
          putStrLn (windowsSandboxAccountsFlag <> ": " <> show passed <> "/" <> show (length results) <> " passed")
          hFlush stdout
          when (passed /= length results) exitFailure
      Nothing -> exitFailure
  _ -> exitFailure

-- | Send this process's standard output and error to the log, line by
-- line, since no one reads the service's own.
redirectOutput :: Handle -> IO ()
redirectOutput logHandle = do
  hDuplicateTo logHandle stdout
  hDuplicateTo logHandle stderr
  hSetBuffering stdout LineBuffering

-- | A build slot: its account, the account's SID, the SID of the logon
-- session its token belongs to, its primary token, which this process
-- holds and no helper it starts inherits, and the directory its builds
-- start in.
data Slot = Slot
  { slotAccount :: !SlotAccount,
    slotSid :: !Sid,
    slotLogon :: !Sid,
    slotToken :: !(Ptr ()),
    slotBuildDir :: !FilePath
  }

-- | What a logon of a slot's account made: the account's SID, the logon
-- session's SID, the session's identifier, and the primary token.
data LoggedOn = LoggedOn
  { loggedAccount :: !Sid,
    loggedLogon :: !Sid,
    loggedSession :: !Word64,
    loggedToken :: !(Ptr ())
  }

-- | The owner of the output a slot's build wrote, as the service names it.
slotOwner :: Slot -> OutputOwner
slotOwner slot = OwnedBySlot (SlotIdentity (slotSid slot) (slotLogon slot))

-- | What every check runs with: the helper, the suite's copy every slot
-- may run as the builder, the directory the runs lay out, the service's
-- SID, Windows' directory, how many runs have started, which names
-- the files some of them hold, and the symbolic links the administrator's
-- run made.
data Fixture = Fixture
  { fxHelper :: !FilePath,
    fxBuilder :: !FilePath,
    fxRoot :: !FilePath,
    fxService :: !Sid,
    fxSystemRoot :: !FilePath,
    fxRuns :: !(IORef Int),
    fxSymlinks :: !SymbolicLinks
  }

-- | The memory check's cap, and a commit beneath it and past it, in
-- mebibytes.
cappedMemory :: Word64
cappedMemory = 256 * mebibyte

underCapMebibytes, overCapMebibytes :: Word64
underCapMebibytes = 64
overCapMebibytes = 1024

mebibyte :: Word64
mebibyte = 1024 * 1024

-- | The DACLs the checks' files are made with.  Each grants SYSTEM and
-- administrators full control, so the administrator's run can remove what
-- the checks leave.  The checks' directory grants the service full
-- control too, passing all three down, and Users read and execute on it
-- alone, so the slots reach their directories and the tools but not what
-- the checks are given; the tools grant the service full control and
-- Users read and execute, passing both down; and a slot's build directory
-- grants the service and the slot's logon session full control and OWNER
-- RIGHTS read control, passing each down, and carries the Low mandatory
-- label, passed down too, which a process of Low integrity needs to write
-- there, as the service's own does.
rootSddl, toolsSddl :: Sid -> Text
rootSddl service = "D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FA;;;" <> sidText service <> ")(A;;0x1200a9;;;BU)"
toolsSddl service = "D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FA;;;" <> sidText service <> ")(A;OICI;0x1200a9;;;BU)"

slotSddl :: Sid -> Sid -> Text
slotSddl service logon = "D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FA;;;" <> sidText service <> ")(A;OICI;FA;;;" <> sidText logon <> ")(A;OICI;0x20000;;;OW)S:(ML;OICI;NW;;;LW)"

-- | The DACL of a builder's image that one account alone, beside SYSTEM
-- and administrators, may read and run.
readableBySddl :: Sid -> Text
readableBySddl sid = "D:P(A;;FA;;;SY)(A;;FA;;;BA)(A;;0x1200a9;;;" <> sidText sid <> ")"

accountChecks :: ServiceChecks -> IO [Bool]
accountChecks checks = do
  putStrLn "builder/sandbox-windows-accounts"
  systemRoot <- fromMaybe defaultSystemRoot <$> lookupEnv "SystemRoot"
  self <- getExecutablePath
  service <- ownSid
  runs <- newIORef 0
  let root = scRoot checks
      tools = root </> "tools"
      builder = tools </> takeFileName self
      fixture = Fixture (scHelper checks) builder root service systemRoot runs (scSymlinks checks)
  makeDirectory tools (toolsSddl service)
  Dir.copyFile self builder
  builders <- buildersGroupSid
  withSlot fixture (scSlotOne checks) $ \one ->
    withSlot fixture (scSlotTwo checks) $ \two ->
      concat
        <$> sequence
          [ accountCheckList fixture checks one two,
            storeAccountChecks fixture builders one two,
            slotChecks fixture checks one two,
            buildChecks fixture checks one two
          ]

-- | Windows' directory where the environment does not say.
defaultSystemRoot :: FilePath
defaultSystemRoot = "C:\\Windows"

-- | The SID of the account this process runs as.
ownSid :: IO Sid
ownSid = do
  text <- wideResult c_token_user
  maybe (ioError (userError ("not a SID: " <> T.unpack text))) pure (sidFromText text)

-- | Make a directory with the DACL the SDDL describes.
makeDirectory :: FilePath -> Text -> IO ()
makeDirectory path sddl =
  withCWString path $ \wide -> withCWString (T.unpack sddl) (succeeded ("making " <> path) <=< c_directory_with_sddl wide)

-- | Give a file the DACL the SDDL describes, protected from its
-- directory's.
setSddl :: FilePath -> Text -> IO ()
setSddl path sddl =
  withCWString path $ \wide -> withCWString (T.unpack sddl) (succeeded ("setting the DACL of " <> path) <=< c_set_sddl wide)

-- | Run an action with a slot logged on, with a build directory of its
-- own; its token is closed after it.
withSlot :: Fixture -> SlotAccount -> (Slot -> IO a) -> IO a
withSlot fixture account use =
  withLogon account $ \made -> do
    let buildDir = fxRoot fixture </> T.unpack (saName account)
    makeDirectory buildDir (slotSddl (fxService fixture) (loggedLogon made))
    use (Slot account (loggedAccount made) (loggedLogon made) (loggedToken made) buildDir)

-- | Run an action with a slot's account logged on as the service logs it
-- on for a build, given what the logon made, whose token is closed after
-- it.
withLogon :: SlotAccount -> (LoggedOn -> IO a) -> IO a
withLogon account = bracket (logOn account) (void . c_close_handle . loggedToken)

logOn :: SlotAccount -> IO LoggedOn
logOn account =
  withCWString (T.unpack (saName account)) $ \wideName -> withCWString (T.unpack (saPassword account)) $ \widePassword -> withBuildersGroupSid $ \wideGroup ->
    alloca $ \sidOut -> alloca $ \logonOut -> alloca $ \sessionOut -> alloca $ \tokenOut -> alloca $ \whyOut -> alloca $ \failedOut -> do
      poke whyOut nullPtr
      poke failedOut nullPtr
      code <- c_slot_logon wideName widePassword wideGroup sidOut logonOut sessionOut tokenOut whyOut failedOut
      unless (code == 0) $ do
        failed <- peek failedOut
        named <- if failed == nullPtr then pure "nn_slot_logon" else peekCString failed
        whyText <- peek whyOut
        why <- if whyText == nullPtr then pure "" else (\what -> " (" <> T.unpack what <> ")") <$> takeWide whyText
        ioError (userError (named <> why <> " for " <> T.unpack (saName account) <> " failed with Win32 error " <> show code))
      sidString <- takeWide =<< peek sidOut
      logonString <- takeWide =<< peek logonOut
      session <- peek sessionOut
      token <- peek tokenOut
      case (sidFromText sidString, sidFromText logonString) of
        (Just sid, Just logon) -> pure (LoggedOn sid logon session token)
        _ -> c_close_handle token *> ioError (userError ("not a SID: " <> T.unpack sidString <> " or " <> T.unpack logonString))

-- | What a run of the helper came to: how it exited, what it wrote on its
-- status channel, and the build log.
data Run = Run
  { runExit :: !ExitCode,
    runStatus :: !BS.ByteString,
    runLog :: !BS.ByteString
  }

-- | A run's number, which names the files some runs hold.
nextRun :: Fixture -> IO Int
nextRun fixture = atomicModifyIORef' (fxRuns fixture) (\count -> (count + 1, count + 1))

-- | The plan of a run of a command in a slot, given the value its token
-- has in the helper: the slot's build directory, token and SID, the
-- command's line, no memory cap, as a build has none, and the environment
-- a builder here needs, whose @PATH@ is System32.
planFor :: Fixture -> Slot -> [String] -> Word32 -> Sandbox.WindowsPlan
planFor fixture slot command token =
  Sandbox.WindowsPlan
    { Sandbox.windowsPlanBuildDir = pathBytes (slotBuildDir slot),
      Sandbox.windowsPlanToken = token,
      Sandbox.windowsPlanSlot = slotSid slot,
      Sandbox.windowsPlanCommandLine = commandLineOf command,
      Sandbox.windowsPlanMemoryCap = Nothing,
      Sandbox.windowsPlanEnvironment = environmentWith fixture slot [system32 fixture]
    }

-- | The command line of a command whose every word is quoted whole, which
-- holds for a program's path, the flag and the paths an operation takes,
-- none holding a quote or ending in a backslash.
commandLineOf :: [String] -> BS.ByteString
commandLineOf = pathBytes . unwords . map quoted

-- | A token's handle as this process holds it, which a plan names only to
-- show that the helper does not hold it.
tokenValue :: Ptr () -> Word32
tokenValue = fromIntegral . ptrToWordPtr

-- | How a slot's token reaches a helper this process has started: the
-- value it has there, or why it could not be given.
type Handover = Proc.ProcessHandle -> IO (Either Text Word32)

-- | The handover the service makes: the token duplicated into the
-- helper's process, not inheritable.
duplicating :: Ptr () -> Handover
duplicating token child = BuildUser.duplicateToken child (BuildUser.SlotToken token)

-- | The plan a helper is given for a command in a slot, changed as given,
-- once the handover has reached it.
planHanded :: Fixture -> Slot -> Handover -> (Sandbox.WindowsPlan -> Sandbox.WindowsPlan) -> [String] -> Proc.ProcessHandle -> IO (Either Text BS.ByteString)
planHanded fixture slot handover change command child = fmap (Sandbox.renderWindowsPlan . change . planFor fixture slot command) <$> handover child

-- | A builder's environment: Windows' directory, a @PATH@ of the
-- directories given, and the slot's build directory as its temporary
-- directory.
environmentWith :: Fixture -> Slot -> [FilePath] -> [BS.ByteString]
environmentWith fixture slot path =
  map
    pathBytes
    [ "SystemRoot=" <> fxSystemRoot fixture,
      "PATH=" <> intercalate ";" path,
      "TEMP=" <> slotBuildDir slot,
      "TMP=" <> slotBuildDir slot
    ]

system32 :: Fixture -> FilePath
system32 fixture = fxSystemRoot fixture </> "System32"

-- | Windows PowerShell, which a builder starts a process through WMI
-- with.
powerShell :: FilePath -> FilePath
powerShell systemRoot = systemRoot </> "System32" </> "WindowsPowerShell" </> "v1.0" </> "powershell.exe"

-- | A path's or an entry's bytes, as a Windows plan holds them.
pathBytes :: String -> BS.ByteString
pathBytes = TE.encodeUtf8 . T.pack

-- | Run the helper over a command in a slot, its token duplicated into
-- it, the plan changed as given.
runCommand :: Fixture -> Slot -> (Sandbox.WindowsPlan -> Sandbox.WindowsPlan) -> [String] -> IO Run
runCommand fixture slot = runCommandHanding fixture slot (duplicating (slotToken slot))

-- | 'runCommand' with the token reaching the helper as given.
runCommandHanding :: Fixture -> Slot -> Handover -> (Sandbox.WindowsPlan -> Sandbox.WindowsPlan) -> [String] -> IO Run
runCommandHanding fixture slot handover change command = do
  (run, logBytes) <- capturingBuildLog (\logger -> Spawn.runHelperWith logger (fxHelper fixture) (planHanded fixture slot handover change command) (slotBuildDir slot) command)
  pure (Run (Spawn.hrExit run) (Spawn.hrStatus run) logBytes)

-- | Run an action with a logger that keeps each build line it is given,
-- and answer what the action answers with the build log those lines make,
-- each ended by its line feed again.  Messages go to this run's output.
capturingBuildLog :: (Logger -> IO a) -> IO (a, BS.ByteString)
capturingBuildLog action = do
  kept <- newIORef []
  let logger = plainLogger (const BS8.putStrLn) (\line -> atomicModifyIORef' kept (\earlier -> (line : earlier, ())))
  result <- action logger
  delivered <- readIORef kept
  pure (result, BS.concat [line <> "\n" | line <- reverse delivered])

-- | Run the helper over the suite's builder, with an operation and its
-- arguments.
runBuilder :: Fixture -> Slot -> (Sandbox.WindowsPlan -> Sandbox.WindowsPlan) -> [String] -> IO Run
runBuilder fixture slot change operation = runCommand fixture slot change (builderCommand (fxBuilder fixture) operation)

-- | 'runBuilder' with the token reaching the helper as given.
runBuilderHanding :: Fixture -> Slot -> Handover -> (Sandbox.WindowsPlan -> Sandbox.WindowsPlan) -> [String] -> IO Run
runBuilderHanding fixture slot handover change operation = runCommandHanding fixture slot handover change (builderCommand (fxBuilder fixture) operation)

builderCommand :: FilePath -> [String] -> [String]
builderCommand builder operation = builder : windowsSandboxBuilderFlag : operation

-- | The value a line of a run's log gives a name: the line @NAME VALUE@.
logged :: BS.ByteString -> Run -> Maybe BS.ByteString
logged name run = case mapMaybe (BS.stripPrefix (name <> " ")) (BS8.lines (runLog run)) of
  [value] -> Just value
  _ -> Nothing

-- | The result line a builder's attempt to reach something writes.
attempt :: Run -> Maybe CULong
attempt run = logged "result" run >>= readMaybe . BS8.unpack

-- | Who holds the oplock a check takes on a file.
data OplockHolder
  = -- | A slot's build, which makes the tree and the file itself.
    HeldBySlot !Slot
  | -- | A process of the service's own account, which finds them made.
    HeldByService

-- | What came of an oplock a holder took on a file, and of an action run
-- while the holder had it ('holdingOplock').
data Oplocked a = Oplocked
  { -- | The result of each step that made the tree and the file.
    oplockedSteps :: ![Maybe CULong],
    -- | Whether the holder asked for the oplock.
    oplockedRequested :: !Bool,
    -- | The words the holder wrote when it had asked: the request's answer,
    -- 0 where the oplock was granted.
    oplockedGranted :: !(Maybe [BS.ByteString]),
    -- | What the action answered.
    oplockedResult :: !a,
    -- | The result the holder's own operation ended with, 0 where it held
    -- the oplock to the end and let go.
    oplockedHolder :: !(Maybe CULong),
    -- | What the holder saw of the oplock breaking, where it did: when, and
    -- the status and the levels the system gave.
    oplockedBroke :: !(Maybe BS.ByteString)
  }

-- | Run the holder's operation as the holder.
runHolder :: Fixture -> OplockHolder -> [String] -> IO Run
runHolder fixture holder operation = case holder of
  HeldBySlot slot -> runBuilder fixture slot id operation
  HeldByService -> do
    (code, out, err) <- Proc.readCreateProcessWithExitCode (Proc.proc (fxBuilder fixture) (windowsSandboxBuilderFlag : operation)) ""
    pure (Run code (BS8.pack err) (BS8.pack out))

-- | Make a tree and a file in it that holds the bytes given, have the holder
-- take an oplock on the file and keep it, acknowledging no break, while the
-- action runs, and let go when the action ends.  The holder's builder makes
-- the tree and the file where it is a slot, and this where it is the
-- service.  The marker, which the holder writes once it has asked, is in the
-- tree, and the release, which this writes to tell the holder to let go, is
-- the file of the path given.  The holder lets go by itself 'oplockHoldMicros'
-- after it was granted the oplock, so a bound that does not hold ends the
-- action late and fails the check with how late, in place of leaving the
-- action blocked for ever.
holdingOplock :: Fixture -> OplockHolder -> FilePath -> FilePath -> BS.ByteString -> FilePath -> IO a -> IO (Oplocked a)
holdingOplock fixture holder tree file content release action = do
  let marker = tree </> "held"
  steps <- case holder of
    HeldBySlot slot -> traverse (runBuilder fixture slot id) ([["mkdir", tree], ["create", file]] <> [["stream", file, BS8.unpack content] | not (BS.null content)])
    HeldByService -> do
      Dir.createDirectory tree
      BS.writeFile file content
      pure []
  withAsync (runHolder fixture holder ["oplock", file, marker, release, show oplockHoldMicros]) $ \holding -> do
    requested <- waitUntil (Dir.doesFileExist marker)
    granted <- readWords marker
    result <- action
    BS.writeFile release ""
    held <- wait holding
    pure
      Oplocked
        { oplockedSteps = map attempt steps,
          oplockedRequested = requested,
          oplockedGranted = granted,
          oplockedResult = result,
          oplockedHolder = attempt held,
          oplockedBroke = logged "broken" held
        }

-- | What a call made while an oplock was held on a file came to: how it
-- ended, where it ended within the wait the service allows and the margin
-- past it ('timedCall'), the seconds it took, and whether the file was
-- still there after it.
data HeldCall = HeldCall
  { heldCallOutcome :: !(Maybe (Either IOException ())),
    heldCallSeconds :: !Double,
    heldCallKept :: !Bool
  }

-- | Make a call on a file, with no more than the wait the service allows and
-- the margin past it, and say what came of it.
timedCall :: FilePath -> IO (Either IOException ()) -> IO HeldCall
timedCall file call = do
  began <- getMonotonicTime
  outcome <- timeout (oplockWaitMicros + oplockMarginMicros) call
  waited <- subtract began <$> getMonotonicTime
  HeldCall outcome waited <$> Dir.doesPathExist file

-- | What a call that was made on a file while an oplock was held came to,
-- in words.
describeCall :: FilePath -> HeldCall -> Text
describeCall file call = case heldCallOutcome call of
  Nothing -> "did not end in " <> took
  Just (Right ()) -> "succeeded in " <> took
  Just (Left failure)
    | isHeldOpenError failure -> "failed in " <> took <> " because a file is held open, " <> maybe "naming no file" (\named -> if named == file then "naming the file" else "naming " <> T.pack named) (ioeGetFileName failure)
    | otherwise -> "failed in " <> took <> ": " <> T.pack (show failure)
  where
    took = T.pack (showFFloat (Just 1) (heldCallSeconds call) "") <> " seconds"

-- | What an oplock a holder took came to, in words: whether it was granted,
-- and whether and when it broke.
describeOplock :: Oplocked a -> Text
describeOplock held = granted <> broke
  where
    granted = case oplockedGranted held of
      Just ["0"] -> "the oplock was granted"
      Just other -> "no oplock was granted, the request answered " <> T.unwords (map TE.decodeUtf8Lenient other)
      Nothing -> "the holder did not ask for an oplock"
    broke = maybe ", and it did not break while the holder had it" (\report -> ", and it broke " <> TE.decodeUtf8Lenient report) (oplockedBroke held)

-- | Whether a call made while an oplock was held on the file ended within the
-- wait the service allows and the margin past it, and either succeeded or
-- failed because the file is held open, naming it, after the wait the
-- service allows.  A call that waits on the holder forever is the one this
-- rules out; whether a call waits at all is the system's.
boundHolds :: FilePath -> HeldCall -> Bool
boundHolds file call = case heldCallOutcome call of
  Just (Right ()) -> True
  Just (Left failure) -> isHeldOpenError failure && ioeGetFileName failure == Just file && waitedWithinBound (heldCallSeconds call)
  Nothing -> False

-- | The paths a check of a call on a held file uses: the tree, the file in
-- it and the release.
data HeldPaths = HeldPaths
  { pathsTree :: !FilePath,
    pathsFile :: !FilePath,
    pathsRelease :: !FilePath
  }

-- | What a call on a held file does to it: it removes the tree the file is
-- in, or it changes the file and leaves it.
data HeldKind = RemovesTree | ChangesFile

-- | What the file a check holds an oplock on holds, which a call may read.
heldContent :: BS.ByteString
heldContent = "held"

-- | A store hash a call rewrites, and the one it is rewritten to.
heldOldHash, heldNewHash :: Text
heldOldHash = T.replicate 32 "a"
heldNewHash = T.replicate 32 "b"

-- | Remove a tree.
removing :: FilePath -> IO (Either IOException ())
removing = try . removeTree

-- | Make a call with asynchronous exceptions masked, as the cleanups of a
-- build make theirs, in a thread of its own that this waits for; a thread
-- that ends in another exception is a failure.
masked :: IO (Either IOException ()) -> IO (Either IOException ())
masked call = withAsync (mask_ call) (fmap (either (\(failure :: SomeException) -> Left (userError (show failure))) id) . waitCatch)

-- | Whether the file is where a call on it leaves it: a removal that
-- succeeded took it, and any other call left it.
fileWhereLeft :: HeldKind -> HeldCall -> Bool
fileWhereLeft kind call = case kind of
  RemovesTree -> heldCallKept call == maybe True isLeft (heldCallOutcome call)
  ChangesFile -> heldCallKept call

-- | The checks of one call the service makes on a file while an oplock is
-- held on it: the holder takes the oplock, the call is made with the wait
-- the service allows and the margin ('timedCall'), and what came of the
-- oplock and of the call is printed and checked ('boundHolds').
heldCallChecks :: Fixture -> OplockHolder -> HeldPaths -> BS.ByteString -> HeldKind -> Text -> (HeldPaths -> IO (Either IOException ())) -> IO TestResult
heldCallChecks fixture holder paths content kind label call = do
  let file = pathsFile paths
  held <- holdingOplock fixture holder (pathsTree paths) file content (pathsRelease paths) (timedCall file (call paths))
  let observed = oplockedResult held
      said = describeOplock held <> ", and the call " <> describeCall file observed
  putStrLn ("  NOTE  " <> T.unpack label <> ": " <> T.unpack said)
  after <- try (removeTree (pathsTree paths))
  pure $
    assertEqual ("the steps that made the tree and the file, " <> T.pack (show (oplockedSteps held))) True (all (== Just 0) (oplockedSteps held))
      `andThen` assertEqual "the holder asked for the oplock" True (oplockedRequested held)
      `andThen` assertEqual ("the oplock was granted: " <> said) (Just ["0"]) (oplockedGranted held)
      `andThen` assertEqual ("the call ended in time, and succeeded or failed because the file is held open, naming it: " <> said) True (boundHolds file observed)
      `andThen` assertEqual ("the file is where the call left it: " <> said) True (fileWhereLeft kind observed)
      `andThen` assertEqual "the holder held the oplock to the end" (Just 0) (oplockedHolder held)
      `andThen` assertEqual "the tree is removed once the holder has let go" (Right ()) (either (\(failure :: IOException) -> Left (T.pack (show failure))) Right after)

-- | Whether a call that waited on a held file took the wait the service
-- allows each call, and no longer than 'oplockMarginMicros' past it.  The
-- wait is counted from the clock the watchdog reads, which advances in steps
-- of 16 milliseconds or less, so it may be 'heldWaitToleranceSeconds' short.
waitedWithinBound :: Double -> Bool
waitedWithinBound waited = waited >= bound - heldWaitToleranceSeconds && waited <= bound + fromIntegral (oplockMarginMicros `div` microsecondsPerSecond)
  where
    bound = fromIntegral heldNodeWaitSeconds

-- | That a run's builder ran and ended as expected, its status channel
-- empty, with its log shown should it not have.
ranAs :: ExitCode -> Run -> TestResult
ranAs expected run =
  assertEqual ("exit and status, log " <> TE.decodeUtf8Lenient (runLog run)) (expected, "") (runExit run, runStatus run)

-- | A run's record on its status channel, and how it exited.
reported :: Run -> (ExitCode, Either Text (Maybe (Sandbox.StatusRecord Sandbox.WindowsStage)))
reported run = (runExit run, windowsRecord (runStatus run))

-- | That a run's builder ran on the window station of its slot's logon,
-- which the logon's ID names, and its default desktop, as the slot's
-- account and with a console.
ranOnLogonStation :: Slot -> Run -> TestResult
ranOnLogonStation slot run =
  ranAs ExitSuccess run
    `andThen` assertEqual "user" (Just (TE.encodeUtf8 (sidText (slotSid slot)))) (logged "user" run)
    `andThen` assertEqual "the logon's station" (True, logged "logon-station" run) (isJust (logged "station" run), logged "station" run)
    `andThen` assertEqual "desktop" (Just "Default") (logged "desktop" run)
    `andThen` assertEqual "console" (Just "0") (logged "console" run)

accountCheckList :: Fixture -> ServiceChecks -> Slot -> Slot -> IO [Bool]
accountCheckList fixture checks one two =
  sequence
    [ runTestM "the probe finds the privileges that start a build as another account, which the service holds" $ do
        (code, out, err) <- Proc.readCreateProcessWithExitCode ((Proc.proc (fxHelper fixture) ["probe"]) {Proc.env = Just []}) ""
        pure (assertEqual "probe" (ExitSuccess, "", "") (code, out, err)),
      runTestM "a build runs as its slot's account, on the window station of its logon, with a console, and each logon's station is its own" $ do
        first <- runBuilder fixture one id ["identity"]
        other <- runBuilder fixture two id ["identity"]
        -- The directory is open to the logon of the slot's own token and to
        -- no other logon, so the second one is let into it for its run.
        again <- withLogon (slotAccount one) $ \second -> do
          setSddl (slotBuildDir one) (slotSddl (fxService fixture) (loggedLogon second))
          runBuilderHanding fixture one (duplicating (loggedToken second)) id ["identity"] <* setSddl (slotBuildDir one) (slotSddl (fxService fixture) (slotLogon one))
        let stations = traverse (logged "station") [first, other, again]
        pure $
          ranOnLogonStation one first
            `andThen` ranOnLogonStation two other
            `andThen` ranOnLogonStation one again
            `andThen` assertEqual "three logons, three stations" (Just 3) (Set.size . Set.fromList <$> stations),
      runTestM "a running build's window station opens by name for the build, and for no other slot's build" $ do
        number <- nextRun fixture
        let held = slotBuildDir one </> ("station-" <> show number)
            release = held <> ".release"
        withAsync (runBuilder fixture one id ["station-hold", held, release]) $ \build -> do
          started <- waitUntil (Dir.doesFileExist held)
          fields <- readFields held
          let field name = fields >>= lookup name
              dacl = maybe "unread" TE.decodeLatin1 (field "dacl")
          other <- traverse (\name -> runBuilder fixture two id ["open-station", BS8.unpack name]) (field "name")
          BS.writeFile release ""
          finished <- timeout startWaitMicros (wait build)
          pure $ case other of
            Just opened ->
              assertEqual ("opened by its own build, the station's DACL " <> dacl) (Just "0") (field "open")
                `andThen` ranAs ExitSuccess opened
                `andThen` assertEqual ("opened by another slot's build, which answered " <> T.pack (show (attempt opened)) <> ", the station's DACL " <> dacl) True (maybe False (/= 0) (attempt opened))
                `andThen` assertEqual "the build that held it" (Just (ExitSuccess, "")) (fmap (\run -> (runExit run, runStatus run)) finished)
            Nothing -> Fail ("the build wrote no station, started " <> T.pack (show started)),
      runTestM "a build's standard output and error are its log, and the helper exits as its builder does" $ do
        run <- runBuilder fixture one id ["echo", "7"]
        pure (ranAs (ExitFailure 7) run `andThen` assertEqual "log" "out\nerr\n" (runLog run)),
      runTestM "a plan that names a memory cap lets each process of a build commit up to it and no more, and the helper says so in the log" $ do
        let capped plan = plan {Sandbox.windowsPlanMemoryCap = Just cappedMemory}
        under <- runBuilder fixture one capped ["commit", show underCapMebibytes]
        over <- runBuilder fixture one capped ["commit", show overCapMebibytes]
        let limitLine = "reached its memory limit of " <> BS8.pack (show cappedMemory) <> " bytes"
        pure $
          ranAs ExitSuccess under
            `andThen` assertEqual "under the cap" (Just 0) (attempt under)
            `andThen` ranAs ExitSuccess over
            `andThen` assertEqual "past the cap, refused" True (maybe False (/= 0) (attempt over))
            `andThen` assertEqual "the helper's line" True (limitLine `BS.isInfixOf` runLog over),
      runTestM "a process a build starts shares its console, and none breaks away from the build's job" $ do
        shared <- runBuilder fixture one id ["spawn", "0"]
        breaking <- runBuilder fixture one id ["spawn", show breakawayFromJob]
        pure $
          ranAs ExitSuccess shared
            `andThen` assertEqual "sharing the console" (Just "0 0") (logged "spawn" shared)
            `andThen` ranAs ExitSuccess breaking
            `andThen` assertEqual "breaking away" (Just (BS8.pack (show accessDenied))) (BS8.takeWhile (/= ' ') <$> logged "spawn" breaking),
      runTestM "a crash ends its build at once with the crash's code" $ do
        run <- runBuilder fixture one id ["crash"]
        pure $ case runExit run of
          ExitFailure code -> assertEqual "code and status" (crashExceptionCode, "") (fromIntegral code, runStatus run)
          ExitSuccess -> Fail "the build ended with 0",
      runTestM "the helper waits for every process of its build, not its builder alone" $ do
        let release = slotBuildDir one </> "release"
            out = slotBuildDir one </> "lingered"
            pids = slotBuildDir one </> "pids"
        withAsync (runBuilder fixture one id ["leave", release, out, pids]) $ \build -> do
          started <- waitUntil (Dir.doesFileExist pids)
          written <- readPids pids
          case written of
            Just (builderPid, lingering) -> do
              builderGone <- waitUntil ((== 0) <$> c_process_running (fromIntegral builderPid))
              lingeringRuns <- (== 1) <$> c_process_running (fromIntegral lingering)
              stillWaiting <- isNothing <$> poll build
              BS.writeFile release ""
              finished <- timeout startWaitMicros (wait build)
              left <- BS.readFile out
              pure $
                assertEqual "the builder ended, and what it left runs while the helper waits" (True, True, True) (builderGone, lingeringRuns, stillWaiting)
                  `andThen` assertEqual "the helper's run" (Just (ExitSuccess, "")) (fmap (\run -> (runExit run, runStatus run)) finished)
                  `andThen` assertEqual "what the process it left wrote" "lingered\n" left
            Nothing -> pure (Fail ("the builder wrote no process IDs, started " <> T.pack (show started))),
      runTestM "the lifeline's end, or the helper's, ends every process of the build" $ do
        lifeline <- heldBuild fixture one (\planIn _ -> hClose planIn)
        terminated <- heldBuild fixture one (\_ process -> Proc.terminateProcess process)
        pure $
          assertEqual "the lifeline: started, helper ended, processes gone, exit" (True, True, True, Just (ExitFailure endedBuildExitCode)) lifeline
            `andThen` assertEqual "the helper terminated: started, helper ended, processes gone" (True, True, True) (dropExit terminated),
      runTestM "interrupting a run ends its build and sweeps the slot's account, a process started outside the build's job included" $ do
        number <- nextRun fixture
        let marker = slotBuildDir one </> ("interrupted-" <> show number)
            release = marker <> ".release"
            command = builderCommand (fxBuilder fixture) ["escape", marker, release]
            withPowerShell plan = plan {Sandbox.windowsPlanEnvironment = powerShellEnvironment fixture one}
            helped logger = Spawn.runHelperWith logger (fxHelper fixture) (planHanded fixture one (duplicating (slotToken one)) withPowerShell command) (slotBuildDir one) command
        withAsync (capturingBuildLog helped) $ \build -> do
          appeared <- waitUntilWithin startWaitMicros (Dir.doesFileExist marker)
          written <- readEscaped marker
          cancel build
          case written of
            Just (pid, _, _) -> do
              gone <- waitUntil ((== 0) <$> c_process_running (fromIntegral pid))
              pure (assertEqual "the process started outside the job is gone once the interrupted run has returned" True gone)
            Nothing -> pure (Fail ("the process started through WMI wrote nothing, appeared " <> T.pack (show appeared))),
      runTestM "a step that fails is the one record on the status channel" $ do
        missing <- runCommand fixture one id [slotBuildDir one </> "absent.exe"]
        otherToken <- runBuilderHanding fixture one (duplicating (slotToken two)) id ["echo", "0"]
        refused <- runBuilder fixture one (\plan -> plan {Sandbox.windowsPlanMemoryCap = Just 0}) ["echo", "0"]
        pure $
          assertEqual "a program that does not exist" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.WindowsStageExec fileNotFound Nothing))) (reported missing)
            `andThen` assertEqual "another slot's token" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.WindowsStageTokenUser 0 Nothing))) (reported otherToken)
            `andThen` assertEqual "a plan the helper refuses" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.WindowsStagePlan einval Nothing))) (reported refused),
      runTestM "the builder's image is opened as its slot: one the slot may not read is refused, and one only the slot may read runs" $ do
        let tools = takeDirectory (fxBuilder fixture)
            serviceOnly = tools </> "service-only.exe"
            slotOnly = tools </> "slot-only.exe"
        Dir.copyFile (fxBuilder fixture) serviceOnly
        setSddl serviceOnly (readableBySddl (fxService fixture))
        Dir.copyFile (fxBuilder fixture) slotOnly
        setSddl slotOnly (readableBySddl (slotSid one))
        refused <- runCommand fixture one id (builderCommand serviceOnly ["echo", "0"])
        ran <- runCommand fixture one id (builderCommand slotOnly ["echo", "0"])
        pure $
          assertEqual "an image the service alone may read" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.WindowsStageExec (fromIntegral accessDenied) Nothing))) (reported refused)
            `andThen` ranAs ExitSuccess ran
            `andThen` assertEqual "the log of the image the slot alone may read" "out\nerr\n" (runLog ran),
      runTestM "a process a build starts through WMI runs outside its job, the service may end every process of the slot's, and the build ends with them, its log with it, and is reported as one that left a process" $ do
        number <- nextRun fixture
        let marker = slotBuildDir one </> ("escaped-" <> show number)
            release = marker <> ".release"
            withPowerShell plan = plan {Sandbox.windowsPlanEnvironment = powerShellEnvironment fixture one}
        withAsync (runBuilder fixture one withPowerShell ["escape", marker, release]) $ \build -> do
          appeared <- waitUntilWithin startWaitMicros (Dir.doesFileExist marker)
          reach <- accountProcesses (slotSid one)
          BS.writeFile release ""
          finished <- timeout startWaitMicros (wait build)
          written <- readEscaped marker
          case (finished, written) of
            (Just run, Just (pid, inJob, held)) -> do
              running <- c_process_running (fromIntegral pid)
              pure $
                assertEqual "the build fails, and the record names the process that was ended" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.WindowsStageSurvivors 0 (Just (fromIntegral pid))))) (reported run)
                  `andThen` assertEqual "WMI's start" (Just "0") (logged "wmi" run)
                  `andThen` assertEqual "outside the job, holding the build log" (0, 0) (inJob, held)
                  `andThen` assertEqual ("the slot's processes, each its program, ending it, waiting on it: " <> reach) True (all endable (T.splitOn ";" reach))
                  `andThen` assertEqual "running once the build ended" 0 running
            (Nothing, _) -> pure (Fail ("the build, or its log, had not ended within the wait; the slot's processes " <> reach))
            (Just run, Nothing) -> pure (Fail ("the process started through WMI wrote nothing, appeared " <> T.pack (show appeared) <> "; log " <> TE.decodeUtf8Lenient (runLog run))),
      runTestM "a process left running as a slot's account is ended when the slot's next build starts, which is then not run: the record names the process" $ do
        pid <- startAs (slotToken two) (unwords (map quoted (builderCommand (fxBuilder fixture) ["wait"])))
        before <- c_process_running pid
        run <- runBuilder fixture two id ["echo", "0"]
        after <- c_process_running pid
        pure $
          assertEqual "running before the build" 1 before
            `andThen` assertEqual "refused, with the process named" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.WindowsStageSweep 0 (Just (fromIntegral pid))))) (reported run)
            `andThen` assertEqual "the builder did not run" False ("out" `elem` BS8.lines (runLog run))
            `andThen` assertEqual "running after it" 0 after,
      runTestM "a build cannot reach the user's own: its TEMP, profile and APPDATA, a file only it may read, a profile file, its hive or its process" $ do
        let victim = scVictim checks
            attempts =
              [ ("create in TEMP", ["create", victimTemp victim </> buildMade]),
                ("list the profile", ["list", victimProfile victim </> "*"]),
                ("create in the profile", ["create", victimProfile victim </> buildMade]),
                ("create in APPDATA", ["create", victimAppData victim </> buildMade]),
                ("read a file only the user may", ["open", victimOnlyFile victim]),
                ("read a profile file", ["open", victimProfileFile victim]),
                ("delete a profile file", ["delete", victimProfileFile victim]),
                ("read the hive", ["key", T.unpack (victimSid victim) <> "\\Software"]),
                ("open the process", ["process", show (victimPid victim)])
              ]
        outcomes <- traverse (\(label, operation) -> (,) label <$> runBuilder fixture one id operation) attempts
        pure (foldr (andThen . refusedAttempt) Pass outcomes),
      runTestM "a build cannot reach another slot's build directory" $ do
        let made = slotBuildDir one </> "made"
        own <- runBuilder fixture one id ["create", made]
        outcomes <-
          traverse
            (\(label, operation) -> (,) label <$> runBuilder fixture two id operation)
            [ ("read the other slot's file", ["open", made]),
              ("create in the other slot's directory", ["create", slotBuildDir one </> "other"]),
              ("delete the other slot's file", ["delete", made])
            ]
        pure (ranAs ExitSuccess own `andThen` assertEqual "its own" (Just 0) (attempt own) `andThen` foldr (andThen . refusedAttempt) Pass outcomes),
      runTestM "MSYS2's bash runs a command under the pseudoconsole, and starts an MSYS2 program" $ do
        let bash = scBash checks
            withBash plan = plan {Sandbox.windowsPlanEnvironment = environmentWith fixture one [takeDirectory bash, system32 fixture]}
        run <- runCommand fixture one withBash [bash, "-c", "/usr/bin/true && echo ok"]
        pure (assertEqual "exit and status" (ExitSuccess, "") (runExit run, runStatus run) `andThen` assertEqual "ok in the log" True ("ok\n" `BS.isInfixOf` runLog run))
    ]
  where
    dropExit (started, ended, gone, _) = (started, ended, gone)
    -- The name of a file a build tries to make where it may not.
    buildMade = "nova-nix-sandbox-build"

-- | A builder's environment for Windows PowerShell: the ordinary one,
-- PowerShell's directory on its @PATH@ too, and the slot's build
-- directory as its profile and application data.
powerShellEnvironment :: Fixture -> Slot -> [BS.ByteString]
powerShellEnvironment fixture slot =
  environmentWith fixture slot [system32 fixture, takeDirectory (powerShell (fxSystemRoot fixture))]
    <> map
      pathBytes
      [ "USERPROFILE=" <> slotBuildDir slot,
        "APPDATA=" <> slotBuildDir slot,
        "LOCALAPPDATA=" <> slotBuildDir slot
      ]

-- ---------------------------------------------------------------------------
-- The store, as build accounts meet it
-- ---------------------------------------------------------------------------

-- | The store's layout as build accounts meet it, this process being the
-- service: a store directory made where the machine has the build
-- accounts' group, an output a slot makes in it, which this process
-- registers, and what each slot may do to it before and after.  The
-- store is made at the system drive's root, since the store's open
-- checks every directory on the way to it, and the runner's own are not
-- the store's to vouch for.
storeAccountChecks :: Fixture -> Sid -> Slot -> Slot -> IO [Bool]
storeAccountChecks fixture builders one two = do
  putStrLn "store/build-accounts"
  tag <- Proc.getCurrentPid
  let base = takeDrive (fxSystemRoot fixture) </> ("nova-nix-store-accounts-" <> show tag)
      store = base </> "store"
      output = store </> "output"
      file = output </> "file"
      locked = store </> "locked"
      lockedFile = locked </> "file"
      planted = store </> "planted"
      junctionTarget = base </> "junction-target"
      linked = slLinked (fxSymlinks fixture)
      linkTarget = slTarget (fxSymlinks fixture)
      stuck = store </> "stuck"
      stuckInner = stuck </> "inner"
      multiple = store </> "multiple"
      written = store </> "written"
      rewritten = store </> "rewritten"
      keptTree = base </> "kept-tree"
      frozenChildren = base </> "frozen-children"
      writeTarget = base </> "write-target"
      rewriteTarget = base </> "rewrite-target"
      placedSlot = store </> "placed-by-slot.drv"
      placedService = store </> "placed-by-service.drv"
      unremovable = store </> "unremovable"
      unremovableInner = unremovable </> "inner"
      leftoverDirectory = store </> "aside"
      streamed = store </> "streamed"
      streamedFile = streamed </> "file"
      -- A check of a call on a held file has a tree of its own in the store
      -- and a release in the base, which names the check.
      heldPathsFor name = HeldPaths (store </> ("oplocked-" <> name)) (store </> ("oplocked-" <> name) </> "file") (base </> ("oplock-release-" <> name))
      plainNodes = base </> "plain-nodes"
      owned = store </> "owned"
      plantedIn = store </> "planted-in"
      granted = store </> "granted"
      service = sidText (fxService fixture)
      sidOf slot = sidText (slotSid slot)
      -- Each entry of a DACL as DirDacl reads it, the SIDs given as text.
      allowing flags rights sid = DirDacl.DaclEntry 0 flags rights (Just sid)
      itself = 0x0
      -- OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE.
      passedDown = 0x3
      -- INHERITED_ACE.
      inheritedFlag = 0x10
      -- The entries a valid path's node has: a directory's passed down, a
      -- file's with no inheritance flags.
      validEntries flags =
        [ allowing flags fileAllAccess service,
          allowing flags fileAllAccess localSystemSid,
          allowing flags fileAllAccess administratorsSid,
          allowing flags readAndExecute usersSid,
          allowing flags readAndExecute (sidText builders),
          allowing flags readControl ownerRightsSid
        ]
      carries label protected expected path = do
        dacl <- try (DirDacl.entryDacl path)
        pure $ case dacl of
          Left (failure :: IOException) -> Fail (label <> ": " <> T.pack (show failure))
          Right found -> assertEqual label (Just (DirDacl.Dacl protected (sort expected))) (fmap (\reading -> reading {DirDacl.daclEntries = sort (DirDacl.daclEntries reading)}) found)
      readDacl node = either (\(failure :: IOException) -> Left (T.pack (show failure))) Right <$> try (DirDacl.entryDacl node)
      dacls = traverse readDacl
      protectedOf = map (fmap (fmap DirDacl.daclProtected))
      -- A list with its entries in an order that does not depend on how the
      -- system lists them.
      ordered reading = reading {DirDacl.daclEntries = sort (DirDacl.daclEntries reading)}
      -- What Windows makes of a node's list when its directory is given a
      -- protected one: the entries the node inherited become its own, and
      -- its list is protected, with no entry added or removed.
      frozenDacl reading =
        ordered
          reading
            { DirDacl.daclProtected = True,
              DirDacl.daclEntries = map (\entry -> entry {DirDacl.deFlags = DirDacl.deFlags entry .&. complement inheritedFlag}) (DirDacl.daclEntries reading)
            }
      ownerOf path = do
        owner <- try (DirDacl.entryOwner path)
        pure (either (\(failure :: IOException) -> Left (T.pack (show failure))) Right owner)
      -- The rights a build might use to change a node.
      changes =
        [ ("write its data", fileWriteData),
          ("append to it", fileAppendData),
          ("write its attributes", fileWriteAttributes),
          ("delete it", deleteRight),
          ("change its DACL", writeDac),
          ("change its owner", writeOwner)
        ]
      refusedOpens slot path = traverse (\(label, access) -> (,) (label <> " as " <> sidOf slot) <$> runBuilder fixture slot id ["open-for", show access, path])
      refusedChanges slot path = refusedOpens slot path changes
      -- What the group's grant leaves out on the store's directory: the
      -- two rights it holds, FILE_ADD_FILE and FILE_ADD_SUBDIRECTORY, are
      -- the first two the list names on a file.
      storeChanges = drop 2 changes
      allRefused = foldr (andThen . refusedAttempt) Pass
  results <-
    sequence
      [ runTestM "where the machine has the build accounts' group, a store's directory grants its entries to itself alone, and the group the right to create entries alone" $ do
          createStoreDirectory store
          carries
            "the store's DACL"
            True
            [ allowing itself fileAllAccess service,
              allowing itself fileAllAccess localSystemSid,
              allowing itself fileAllAccess administratorsSid,
              allowing itself readAndExecute usersSid,
              allowing itself createOnly (sidText builders)
            ]
            store,
        -- The group's entry is the only one that lets a slot create in the
        -- store's directory, so a slot making its output there is the group
        -- entry standing for the account's.
        runTestM "a build account makes its output in the store's directory through the group's entry, and what it makes takes its token's own DACL" $ do
          made <- runBuilder fixture one id ["mkdir", output]
          filled <- runBuilder fixture one id ["create", file]
          aside <- refusedOpens one store storeChanges
          owner <- ownerOf output
          dacl <- try (DirDacl.entryDacl output)
          let entries = either (\(_ :: IOException) -> []) (maybe [] DirDacl.daclEntries) dacl
          pure $
            ranAs ExitSuccess made
              `andThen` assertEqual "the output made" (Just 0) (attempt made)
              `andThen` assertEqual "a file made in it" (Just 0) (attempt filled)
              `andThen` assertEqual "its owner" (Right (Just (sidOf one))) owner
              `andThen` assertEqual "an entry it took from the store's directory" [] (filter ((/= 0) . (.&. inheritedFlag) . DirDacl.deFlags) entries)
              `andThen` assertEqual "an entry for the group" [] (filter ((== Just (sidText builders)) . DirDacl.deSid) entries)
              `andThen` allRefused aside,
        runTestM "another build account cannot reach an output while it is built" $ do
          outcomes <-
            traverse
              (\(label, operation) -> (,) label <$> runBuilder fixture two id operation)
              [ ("read the other slot's output", ["open", file]),
                ("create in the other slot's output", ["create", output </> "added"]),
                ("delete the other slot's file", ["delete", file])
              ]
          pure (allRefused outcomes),
        runTestM "registering an output makes each node this process's, as the service's, with a valid path's DACL, and keeps its NAR hash" $ do
          before <- ExecBit.narHashOfPath processCaseHack output
          canonicalizeMetadata output
          after <- ExecBit.narHashOfPath processCaseHack output
          owners <- traverse ownerOf [output, file]
          outputDacl <- carries "the output's DACL" True (validEntries passedDown) output
          fileDacl <- carries "its file's DACL" True (validEntries itself) file
          pure $
            assertEqual "the NAR hash" before after
              `andThen` assertEqual "the owners" [Right (Just service), Right (Just service)] owners
              `andThen` outputDacl
              `andThen` fileDacl,
        runTestM "a registered output is kept from every build, the one that made it included, and each may read it" $ do
          changed <- concat <$> traverse (\slot -> (<>) <$> refusedChanges slot file <*> refusedChanges slot output) [one, two]
          others <-
            traverse
              (\(label, slot, operation) -> (,) label <$> runBuilder fixture slot id operation)
              [ ("create in it as the slot that made it", one, ["create", output </> "added"]),
                ("create in it as another slot", two, ["create", output </> "added"]),
                ("delete its file as the slot that made it", one, ["delete", file])
              ]
          readings <- traverse (\slot -> runBuilder fixture slot id ["open", file]) [one, two]
          pure (allRefused (changed <> others) `andThen` assertEqual "reading it" [Just 0, Just 0] (map attempt readings)),
        -- Whether the service can take such an output, holding the
        -- privileges it is given and no others, is what this measures, so
        -- the log says which it did: made the output its own, or failed,
        -- naming the node it could not reach.
        runTestM "registering an output whose DACL a build set to grant it alone makes it this process's, or fails naming a node of it" $ do
          steps <- traverse (runBuilder fixture one id) [["mkdir", locked], ["create", lockedFile], ["lock", lockedFile], ["lock", locked]]
          registered <- try (canonicalizeMetadata locked)
          outcome <- case registered of
            Right () -> do
              putStrLn "  NOTE  registering an output that grants this process nothing made it this process's"
              owner <- ownerOf locked
              pure (assertEqual "its owner" (Right (Just service)) owner)
            Left err -> do
              putStrLn ("  NOTE  registering an output that grants this process nothing failed: " <> show (err :: IOException))
              pure (assertEqual "the failure names a node of the output" True (maybe False (locked `isPrefixOf`) (ioeGetFileName err)))
          pure (assertEqual "the build's steps" (replicate 4 (Just 0)) (map attempt steps) `andThen` outcome),
        runTestM "removing a tree does not follow a junction a build planted in it: the junction goes, and the directory it led to is left as it was" $ do
          Dir.createDirectoryIfMissing True junctionTarget
          BS.writeFile (junctionTarget </> "precious") "kept"
          steps <- traverse (runBuilder fixture one id) [["mkdir", planted], ["create", planted </> "file"], ["junction", planted </> "link", junctionTarget]]
          removal <- try (removeTree planted)
          gone <- not <$> Dir.doesPathExist planted
          kept <- BS.readFile (junctionTarget </> "precious")
          pure $
            assertEqual "the build's steps" (replicate 3 (Just 0)) (map attempt steps)
              `andThen` assertEqual "the removal" (Right ()) (either (\(failure :: IOException) -> Left (T.pack (show failure))) Right removal)
              `andThen` assertEqual "the tree is gone" True gone
              `andThen` assertEqual "what the junction led to is kept" "kept" kept,
        runTestM "removing a tree does not follow a symbolic link in it, to a file or to a directory: the link goes, and what it led to is left as it was" $ do
          removal <- try (removeTree linked)
          gone <- not <$> Dir.doesPathExist linked
          kept <- BS.readFile (linkTarget </> "precious")
          pure $
            assertEqual "the removal" (Right ()) (either (\(failure :: IOException) -> Left (T.pack (show failure))) Right removal)
              `andThen` assertEqual "the tree is gone" True gone
              `andThen` assertEqual "what the links led to is kept" "kept" kept,
        runTestM "removing a tree with a directory the service cannot open fails, naming it, and a path that is not there is not an error" $ do
          steps <- traverse (runBuilder fixture one id) [["mkdir", stuck], ["mkdir", stuckInner], ["create", stuckInner </> "file"], ["lock", stuckInner]]
          removal <- try (removeTree stuck)
          still <- Dir.doesDirectoryExist stuck
          absent <- try (removeTree (base </> "no-such-tree"))
          -- What the slot locked is the slot's to remove.
          _ <- runBuilder fixture one id ["remove-tree", stuck]
          pure $
            assertEqual "the build's steps" (replicate 4 (Just 0)) (map attempt steps)
              `andThen` assertEqual "the node the failure names" (Just (Just stuckInner)) (either (Just . ioeGetFileName) (const Nothing) (removal :: Either IOException ()))
              `andThen` assertEqual "the tree it is in is left" True still
              `andThen` assertEqual "no tree" (Right ()) (either (\(failure :: IOException) -> Left (T.pack (show failure))) Right absent),
        runTestM "an output is the slot's to register only where the slot owns every node and no account but the service, SYSTEM and Administrators may change one" $ do
          steps <- traverse (runBuilder fixture one id) [["mkdir", owned], ["create", owned </> "file"], ["mkdir", plantedIn], ["mkdir", granted], ["create", granted </> "file"], ["open-to", granted </> "file", T.unpack service, T.unpack usersSid]]
          BS.writeFile (plantedIn </> "by-service") "the service wrote this"
          let slot = slotOwner one
          serviceOwned <- ownedByAnother slot (plantedIn </> "by-service")
          ownOwned <- ownedByAnother slot (owned </> "file")
          grantedWritable <- writableByOthers slot (granted </> "file")
          ownWritable <- writableByOthers slot (owned </> "file")
          ownTree <- canonicalizeOutput slot owned
          serviceTree <- canonicalizeOutput slot plantedIn
          grantedTree <- canonicalizeOutput slot granted
          -- A node that was checked is the service's now, and removed by it.
          traverse_ removeTree [owned, plantedIn, granted]
          pure $
            assertEqual "the build's steps" (replicate 6 (Just 0)) (map attempt steps)
              `andThen` assertEqual "the slot's own tree" Nothing ownTree
              `andThen` assertEqual "a node the service made" (Just (plantedIn </> "by-service")) serviceTree
              `andThen` assertEqual "a node another account may change" (Just (granted </> "file")) grantedTree
              `andThen` assertEqual "owned by the service" True serviceOwned
              `andThen` assertEqual "owned by the slot" False ownOwned
              `andThen` assertEqual "its DACL names another account" True grantedWritable
              `andThen` assertEqual "its DACL names the service and the slot alone" False ownWritable,
        runTestM "an output is refused for a file the slot does not own whatever its number of names" $ do
          -- Windows lets an account link only to a file whose attributes it
          -- may write, so the file is one the service wrote and gave the slot
          -- the right to write, as a file in a directory every account may
          -- write is.  The second name is made by the slot, as a build would.
          steps <- traverse (runBuilder fixture one id) [["mkdir", multiple], ["create", multiple </> "own"]]
          BS.writeFile (multiple </> "by-service") "the service wrote this"
          opened <- openedTo (multiple </> "by-service") (T.unpack service) (T.unpack (sidText (slotSid one)))
          hardLinked <- runBuilder fixture one id ["hard-link", multiple </> "by-service-too", multiple </> "by-service"]
          refused <- canonicalizeOutput (slotOwner one) multiple
          removeTree multiple
          pure $
            assertEqual "the build's steps" [Just 0, Just 0] (map attempt steps)
              `andThen` assertEqual "giving the slot the right to write the file's attributes, Win32 error" 0 opened
              `andThen` assertEqual "the slot's hard link, Win32 error" (Just 0) (attempt hardLinked)
              `andThen` assertEqual "a file of the service's with two names is refused, by whichever name is reached first" True (refused `elem` map (Just . (multiple </>)) ["by-service", "by-service-too"]),
        runTestM "writing a file into a directory a build wrote to refuses a name the build took, a file or a junction, and writes nothing through it" $ do
          Dir.createDirectoryIfMissing True writeTarget
          steps <- traverse (runBuilder fixture one id) [["mkdir", written], ["create", written </> "taken"], ["junction", written </> "link", writeTarget]]
          taken <- try (writeNewFile (written </> "taken") "service")
          viaLink <- try (writeNewFile (written </> "link") "service")
          fresh <- try (writeNewFile (written </> "fresh") "service")
          takenBytes <- BS.readFile (written </> "taken")
          reached <- Dir.listDirectory writeTarget
          freshBytes <- BS.readFile (written </> "fresh")
          removeTree written
          let refusal = either (\(_ :: IOException) -> True) (const False)
          pure $
            assertEqual "the build's steps" (replicate 3 (Just 0)) (map attempt steps)
              `andThen` assertEqual "a name taken by a file" True (refusal taken)
              `andThen` assertEqual "the file is as it was" "" takenBytes
              `andThen` assertEqual "a name taken by a junction" True (refusal viaLink)
              `andThen` assertEqual "nothing was written to what the junction led to" [] reached
              `andThen` assertEqual "a name nothing has is written" (Right ()) (either (\(failure :: IOException) -> Left (T.pack (show failure))) Right fresh)
              `andThen` assertEqual "the bytes" "service" freshBytes,
        runTestM "rewriting a tree's store hashes does not follow a junction a build planted in it: the files of the tree are rewritten, and what the junction led to is left as it was" $ do
          let oldHash = T.replicate 32 "a"
              newHash = T.replicate 32 "b"
              carrying = TE.encodeUtf8 ("a store path " <> oldHash)
          Dir.createDirectoryIfMissing True rewriteTarget
          BS.writeFile (rewriteTarget </> "precious") carrying
          steps <- traverse (runBuilder fixture one id) [["mkdir", rewritten], ["create", rewritten </> "a-file"], ["junction", rewritten </> "link", rewriteTarget]]
          BS.writeFile (rewritten </> "a-file") carrying
          rewriting <- try (rewriteStoreHashes [(oldHash, newHash)] rewritten)
          either (\(failure :: IOException) -> putStrLn ("  NOTE  the rewrite stopped at the junction: " <> show failure)) pure rewriting
          rewrittenBytes <- BS.readFile (rewritten </> "a-file")
          preciousBytes <- BS.readFile (rewriteTarget </> "precious")
          removeTree rewritten
          pure $
            assertEqual "the build's steps" (replicate 3 (Just 0)) (map attempt steps)
              `andThen` assertEqual "the file is rewritten" (TE.encodeUtf8 ("a store path " <> newHash)) rewrittenBytes
              `andThen` assertEqual "what the junction led to is left" carrying preciousBytes,
        runTestM "a directory given a protected access list through its handle freezes the entries its children inherited into entries of their own, protected, with none added or removed" $ do
          Dir.createDirectory frozenChildren
          BS.writeFile (frozenChildren </> "child") "child"
          let child = frozenChildren </> "child"
          before <- readDacl child
          shownBefore <- describeNode child
          setKernelDacl frozenChildren (toolsSddl (fxService fixture))
          after <- readDacl child
          shownAfter <- describeNode child
          removeTree frozenChildren
          pure $
            assertEqual ("a child inherited its list before: " <> shownBefore) (Right (Just False)) (fmap (fmap DirDacl.daclProtected) before)
              `andThen` assertEqual ("Windows no longer freezes what a child inherited when its directory is given a protected list; the child before: " <> shownBefore <> ", after: " <> shownAfter) (fmap (fmap frozenDacl) before) (fmap (fmap ordered) after),
        runTestM "opening a kept directory to every user gives the nodes below it a valid path's access list, except a file with a second name, which is left with the entries it inherited as its own" $ do
          Dir.createDirectoryIfMissing True keptTree
          BS.writeFile (keptTree </> "plain") "plain"
          BS.writeFile (keptTree </> "first") "two names"
          linkedTwice <- plantedHardLink (keptTree </> "second") (keptTree </> "first")
          let twoNames = [keptTree </> "first", keptTree </> "second"]
              nodes = keptTree : (keptTree </> "plain") : twoNames
              usersNamed = map (fmap (fmap (elem (Just usersSid) . map DirDacl.deSid . DirDacl.daclEntries)))
          beforePlain <- dacls [keptTree </> "plain"]
          beforeLinked <- dacls twoNames
          shownBefore <- traverse describeNode nodes
          openKeptTree keptTree
          shownAfter <- traverse describeNode nodes
          directoryChecked <- carries "the directory's DACL" True (validEntries passedDown) keptTree
          plainChecked <- carries "the DACL of a file with one name" True (validEntries itself) (keptTree </> "plain")
          afterLinked <- dacls twoNames
          let shown = "the nodes before: " <> T.intercalate "; " shownBefore <> ". After: " <> T.intercalate "; " shownAfter
          pure $
            assertEqual "the hard link, Win32 error" 0 linkedTwice
              `andThen` assertEqual "a file with one name inherited its access list before" [Right (Just False)] (protectedOf beforePlain)
              `andThen` assertEqual "the two names of one file inherited it before" [Right (Just False), Right (Just False)] (protectedOf beforeLinked)
              `andThen` directoryChecked
              `andThen` plainChecked
              `andThen` assertEqual ("the two names of one file keep the entries they had, as entries of their own, in a protected list: " <> shown) (map (fmap (fmap frozenDacl)) beforeLinked) (map (fmap (fmap ordered)) afterLinked)
              `andThen` assertEqual ("the two names of one file are not opened to Users: " <> shown) [Right (Just False), Right (Just False)] (usersNamed afterLinked),
        runTestM "a file at a store path that a build planted with the bytes the service would write is replaced by one the service made, and one it made is kept" $ do
          let wanted = "derivation bytes"
          steps <- traverse (runBuilder fixture one id) [["create", placedSlot]]
          BS.writeFile placedSlot wanted
          BS.writeFile placedService wanted
          before <- traverse ownerOf [placedSlot, placedService]
          traverse_ (\path -> placeFile testLogger path wanted) [placedSlot, placedService]
          after <- traverse ownerOf [placedSlot, placedService]
          bytes <- traverse BS.readFile [placedSlot, placedService]
          traverse_ removeTree [placedSlot, placedService]
          -- A file this process makes is owned by the account its token
          -- gives new files to, which is the owner of the file of its own
          -- that is kept as it was.
          pure $ case (before, after) of
            ([slotBefore, serviceBefore], [slotAfter, serviceAfter]) ->
              assertEqual "the build's steps" [Just 0] (map attempt steps)
                `andThen` assertEqual "the slot owned the file it made" (Right (Just (sidOf one))) slotBefore
                `andThen` assertEqual "the file this process made is kept as it was" serviceBefore serviceAfter
                `andThen` assertEqual "the file the slot made is replaced by one this process made" serviceAfter slotAfter
                `andThen` assertEqual "both hold the bytes" [wanted, wanted] bytes
            _ -> Fail "an owner was not read for each file",
        runTestM "a tree the service cannot remove is moved aside, whole, where a build cannot reach it again, and the path is free" $ do
          steps <- traverse (runBuilder fixture one id) [["mkdir", unremovable], ["mkdir", unremovableInner], ["create", unremovableInner </> "file"], ["lock", unremovableInner]]
          cleared <- try (clearTreeTo testLogger "" leftoverDirectory unremovable)
          there <- Dir.doesPathExist unremovable
          moved <- Dir.listDirectory leftoverDirectory
          -- What the slot locked is the slot's to remove.
          traverse_ (\entry -> runBuilder fixture one id ["remove-tree", leftoverDirectory </> entry]) moved
          pure $
            assertEqual "the build's steps" (replicate 4 (Just 0)) (map attempt steps)
              `andThen` assertEqual "clearing it" (Right ()) (either (\(failure :: IOException) -> Left (T.pack (show failure))) Right cleared)
              `andThen` assertEqual "nothing is at the path" False there
              `andThen` assertEqual "the tree is kept aside under its name" [True] (map (T.isPrefixOf "unremovable.leftover." . T.pack) moved),
        runTestM "registering an output removes the alternate data streams and the extended attributes a build wrote to its nodes, a directory's included, and keeps a file's executable stream with the bytes of a marker and no others" $ do
          steps <-
            traverse
              (runBuilder fixture one id)
              [ ["mkdir", streamed],
                ["create", streamedFile],
                ["stream", streamedFile <> ":extra", "payload"],
                ["stream", streamedFile <> ":" <> ExecBit.execStreamName, "bytes-the-build-chose"],
                ["stream", streamed <> ":on-the-directory", "payload"],
                ["extended-attribute", streamedFile, "NOVA.TEST", "payload"],
                ["extended-attribute", streamed, "NOVA.TEST", "payload"]
              ]
          before <- (,) <$> streamPresent (streamedFile <> ":extra") <*> streamPresent (streamed <> ":on-the-directory")
          attributesBefore <- traverse extendedAttributeBytes [streamedFile, streamed]
          refused <- canonicalizeOutput (slotOwner one) streamed
          after <- (,) <$> streamPresent (streamedFile <> ":extra") <*> streamPresent (streamed <> ":on-the-directory")
          attributesAfter <- traverse extendedAttributeBytes [streamedFile, streamed]
          executable <- ExecBit.isExecutable streamedFile
          marker <- try (BS.readFile (streamedFile <> ":" <> ExecBit.execStreamName))
          removeTree streamed
          pure $
            assertEqual "the build's steps" (replicate 7 (Just 0)) (map attempt steps)
              `andThen` assertEqual "the streams were there" (True, True) before
              `andThen` assertEqual "the extended attributes were there" [True, True] (map (either (const False) (> 0)) attributesBefore)
              `andThen` assertEqual "the output is accepted" Nothing refused
              `andThen` assertEqual "the streams are gone" (False, False) after
              `andThen` assertEqual "the extended attributes are gone" [Right 0, Right 0] attributesAfter
              `andThen` assertEqual "the file is still executable" True executable
              `andThen` assertEqual "its marker holds the bytes of a marker and not the build's" (Right ExecBit.execStreamContent) (either (\(failure :: IOException) -> Left (T.pack (show failure))) Right marker),
        runTestM "a node is deleted in the plain form through its handle, a read-only file included, and a directory that cannot be deleted is left read-only" $ do
          Dir.createDirectoryIfMissing True (plainNodes </> "full" </> "inner")
          BS.writeFile (plainNodes </> "read-only") "kept"
          traverse_ makeReadOnly [plainNodes </> "read-only", plainNodes </> "full"]
          before <- Dir.writable <$> Dir.getPermissions (plainNodes </> "full")
          let deleting = plainDeletionRights
          fileCode <- withCWString (plainNodes </> "read-only") (`c_node_delete_plain` deleting)
          directoryCode <- withCWString (plainNodes </> "full") (`c_node_delete_plain` deleting)
          fileGone <- not <$> Dir.doesPathExist (plainNodes </> "read-only")
          directoryKept <- Dir.doesDirectoryExist (plainNodes </> "full")
          after <- Dir.writable <$> Dir.getPermissions (plainNodes </> "full")
          pure $
            assertEqual "the directory was read-only to begin with" False before
              `andThen` assertEqual "the read-only file is deleted" 0 fileCode
              `andThen` assertEqual "it is gone" True fileGone
              `andThen` assertEqual "a directory with an entry is refused as not empty" errorDirNotEmpty directoryCode
              `andThen` assertEqual "it is still there" True directoryKept
              `andThen` assertEqual "and still read-only" False after,
        runTestM "a file is renamed over another in the plain form through its handle and its directory's" $ do
          Dir.createDirectoryIfMissing True plainNodes
          BS.writeFile (plainNodes </> "moved") "the moved file"
          BS.writeFile (plainNodes </> "replaced") "the replaced file"
          code <- withCWString (plainNodes </> "moved") $ \from -> withCWString plainNodes $ \directory -> withCWString "replaced" (c_node_rename_plain from directory)
          movedGone <- not <$> Dir.doesPathExist (plainNodes </> "moved")
          bytes <- BS.readFile (plainNodes </> "replaced")
          pure $
            assertEqual "the rename" 0 code
              `andThen` assertEqual "the name it had is gone" True movedGone
              `andThen` assertEqual "the name it took holds its bytes" "the moved file" bytes,
        -- What the system makes a call wait for is the system's, and the
        -- checks below measure it: each makes one call of the service's on a
        -- file an account holds an oplock on, acknowledging no break, and says
        -- whether the oplock was granted, whether and when it broke, and what
        -- the call answered and how soon.  What they hold is what the service
        -- relies on: no call ends later than the wait it allows and the margin
        -- past it, and one that waited that long failed, naming the file.
        runTestM "removing a tree whose file a slot holds an oplock on ends within the wait the service allows, and fails naming the file only where it waited" $
          heldCallChecks fixture (HeldBySlot one) (heldPathsFor "removal") heldContent RemovesTree "removing a tree, held by a slot" (removing . pathsTree),
        -- The bound does not depend on the caller: a removal made with
        -- asynchronous exceptions masked, as the cleanups of a build are,
        -- ends as one that is not masked does, where a bound that is an
        -- exception thrown to the caller would never come.
        runTestM "removing a tree whose file a slot holds an oplock on, with exceptions masked, ends as it does unmasked" $
          heldCallChecks fixture (HeldBySlot one) (heldPathsFor "masked") heldContent RemovesTree "removing a tree with exceptions masked, held by a slot" (masked . removing . pathsTree),
        runTestM "removing a tree whose file the service's own account holds an oplock on ends within the wait the service allows, and fails naming the file only where it waited" $
          heldCallChecks fixture HeldByService (heldPathsFor "service") heldContent RemovesTree "removing a tree, held by the service's account" (removing . pathsTree),
        -- Making a file canonical is what the service does to a .drv that
        -- already exists and that any local account may read, so an account
        -- that holds an oplock on it must not hold the service up either.
        runTestM "making a file canonical while a slot holds an oplock on it ends within the wait the service allows, and fails naming the file only where it waited" $
          heldCallChecks fixture (HeldBySlot one) (heldPathsFor "metadata") heldContent ChangesFile "making a file canonical, held by a slot" (try . canonicalizeMetadata . pathsFile),
        -- Rewriting a store hash reads the file and writes it back.
        runTestM "rewriting a store hash in a file a slot holds an oplock on ends within the wait the service allows, and fails naming the file only where it waited" $
          heldCallChecks fixture (HeldBySlot one) (heldPathsFor "rewrite") (TE.encodeUtf8 heldOldHash) ChangesFile "rewriting a store hash, held by a slot" (try . rewriteStoreHashes [(heldOldHash, heldNewHash)] . pathsTree),
        runTestM "the status and the seconds the C layer cancels a call that waits on another process with are the ones the Haskell side maps and says" $ do
          (code, status, seconds) <- alloca $ \statusOut -> alloca $ \secondsOut -> do
            answered <- c_held_limits statusOut secondsOut
            (,,) answered <$> peek statusOut <*> peek secondsOut
          pure $
            assertEqual "the call" 0 code
              `andThen` assertEqual "the status" (fromIntegral heldOpenStatus) status
              `andThen` assertEqual "the seconds" (fromIntegral heldNodeWaitSeconds) seconds
      ]
  -- What the slot locked is the slot's to remove, where registering it did
  -- not make it this process's.
  _ <- runBuilder fixture one id ["remove-tree", locked]
  removed <- try (Dir.removePathForcibly base)
  either (\err -> putStrLn ("  removing " <> base <> ": " <> show (err :: IOException))) pure removed
  pure results

-- ---------------------------------------------------------------------------
-- What the service does for a slot
-- ---------------------------------------------------------------------------

-- | What logging an account on answers, the Win32 error or a refusal of
-- the production call, 0 for a logon that was made, and the privilege or
-- group a refusal for one names, empty for every other answer; its token
-- and SID are released.
logonOutcome :: SlotAccount -> IO (Word32, Text)
logonOutcome account =
  withCWString (T.unpack (saName account)) $ \wideName -> withCWString (T.unpack (saPassword account)) $ \widePassword -> withBuildersGroupSid $ \wideGroup ->
    alloca $ \sidOut -> alloca $ \logonOut -> alloca $ \sessionOut -> alloca $ \tokenOut -> alloca $ \whyOut -> alloca $ \failedOut -> do
      code <- c_slot_logon wideName widePassword wideGroup sidOut logonOut sessionOut tokenOut whyOut failedOut
      when (code == 0) $ do
        void (takeWide =<< peek sidOut)
        void (takeWide =<< peek logonOut)
        void (c_close_handle =<< peek tokenOut)
      why <- peek whyOut
      named <- if why == nullPtr then pure "" else takeWide why
      pure (code, named)

-- | What logging an account on answers ('logonOutcome'), without the
-- privilege.
logonCode :: SlotAccount -> IO Word32
logonCode = fmap fst . logonOutcome

-- | Open a slot's lock file as the service does, making it where it is
-- missing: its handle, or the Win32 error that kept the file from being
-- opened.
openLock :: FilePath -> IO (Either Word32 (Ptr ()))
openLock path =
  withCWString path $ \wide -> alloca $ \lockOut -> alloca $ \failedOut -> do
    code <- c_slot_lock_open wide lockOut failedOut
    if code == 0 then Right <$> peek lockOut else pure (Left code)

-- | Whether a lock file can be opened, which is no one else's holding it;
-- the handle is closed again.
lockFree :: FilePath -> IO Bool
lockFree path = do
  opened <- openLock path
  traverse_ (void . c_close_handle) opened
  pure (either (const False) (const True) opened)

-- | The Win32 error a lock file's open answered, where it did.
lockRefusal :: Either Word32 (Ptr ()) -> Maybe Word32
lockRefusal = either Just (const Nothing)

-- | The checks of what a service does for a slot before its build: the
-- logon and what it refuses, the lock a slot is taken by, and the
-- handover to the helper.
slotChecks :: Fixture -> ServiceChecks -> Slot -> Slot -> IO [Bool]
slotChecks fixture checks one two =
  sequence
    [ runTestM "a logon is refused for the account its process runs as, for an administrator and for a wrong password, each by its own error" $ do
        let account = slotAccount one
            misspelled = (slotAccount two) {saPassword = saPassword (slotAccount two) <> "x"}
        own <- runBuilder fixture one id ["logon", T.unpack (saName account), T.unpack (saPassword account)]
        administrator <- logonCode (scAdministrator checks)
        wrong <- logonCode misspelled
        pure $
          ranAs ExitSuccess own
            `andThen` assertEqual "the account the process runs as" (Just ownAccountRefusal) (fromIntegral <$> attempt own)
            `andThen` assertEqual "an administrator" administratorRefusal administrator
            `andThen` assertEqual "a wrong password" logonFailure wrong,
      runTestM "a logon is refused for an account whose token holds a privilege a standard user's does not, naming it, whether or not the privilege raises the integrity level of the logon" $ do
        raising <- logonOutcome (scPrivileged checks)
        plain <- logonOutcome (scClockSetter checks)
        pure
          ( assertEqual "a privilege that raises the level" (privilegedRefusal, raisingPrivilege) raising
              `andThen` assertEqual "a privilege that does not" (privilegedRefusal, plainPrivilege) plain
          ),
      runTestM "a logon is refused for an account whose token holds a group that is none of the build accounts' and the standard ones, naming it, and made for a slot's, which holds only those" $ do
        (code, group) <- logonOutcome (scGrouped checks)
        slot <- logonCode (slotAccount two)
        pure $
          assertEqual "the answer" groupRefusal code
            `andThen` assertEqual ("the group it names, " <> group) True (T.pack (scGroupName checks) `T.isSuffixOf` group)
            `andThen` assertEqual "a slot's logon" 0 slot,
      runTestM "a slot's lock file is opened with no sharing: a second open is busy while the first handle lives, and free once it is closed" $ do
        number <- nextRun fixture
        let path = fxRoot fixture </> ("lock-" <> show number)
        first <- openLock path
        case first of
          Left code -> pure (Fail ("the first open answered " <> T.pack (show code)))
          Right lock -> do
            second <- openLock path
            traverse_ (void . c_close_handle) second
            closed <- c_close_handle lock
            third <- openLock path
            traverse_ (void . c_close_handle) third
            pure $
              assertEqual "the first handle closed" 0 closed
                `andThen` assertEqual "the second open" (Just sharingViolation) (lockRefusal second)
                `andThen` assertEqual "an open once it is closed" Nothing (lockRefusal third),
      runTestM "a lock handed to the helper stays held once the service closes its own handle, until the helper ends" $ do
        number <- nextRun fixture
        let path = fxRoot fixture </> ("lock-handed-" <> show number)
            held = slotBuildDir one </> ("lock-handed-" <> show number)
            release = held <> ".release"
        opened <- openLock path
        case opened of
          Left code -> pure (Fail ("the open answered " <> T.pack (show code)))
          Right lock -> do
            let handover child = do
                  token <- duplicating (slotToken one) child
                  copy <- BuildUser.duplicateLock child (BuildUser.SlotLock lock)
                  pure (token <* copy)
            withAsync (runBuilderHanding fixture one handover id ["station-hold", held, release]) $ \build -> do
              started <- waitUntil (Dir.doesFileExist held)
              closed <- c_close_handle lock
              during <- openLock path
              traverse_ (void . c_close_handle) during
              BS.writeFile release ""
              finished <- timeout startWaitMicros (wait build)
              after <- waitUntil (lockFree path)
              pure $
                assertEqual "the helper held the builder" True started
                  `andThen` assertEqual "the service's handle closed" 0 closed
                  `andThen` assertEqual "an open while the helper runs" (Just sharingViolation) (lockRefusal during)
                  `andThen` assertEqual "the helper's run" (Just (ExitSuccess, "")) (fmap (\run -> (runExit run, runStatus run)) finished)
                  `andThen` assertEqual "an open once the helper has ended" True after,
      runTestM "a slot's token reaches the helper only by duplication: the handle's value in this process names nothing the helper holds" $ do
        named <- runBuilderHanding fixture one (\_ -> pure (Right (tokenValue (slotToken one)))) id ["echo", "0"]
        pure (assertEqual "the step that failed" (ExitFailure 1, Right (Just Sandbox.WindowsStageToken)) (runExit named, fmap (fmap Sandbox.recordStage) (windowsRecord (runStatus named))))
    ]

-- | Builds through "Nix.Builder" as the service does them, with the
-- configuration the settings give a process that can start a build as
-- another account: in a store of its own, with the build accounts' group
-- named and the two slots' passwords in the password file of the store's
-- state directory, which holds the pool.
buildChecks :: Fixture -> ServiceChecks -> Slot -> Slot -> IO [Bool]
buildChecks fixture checks one two = do
  putStrLn "builder/build-slots"
  tag <- Proc.getCurrentPid
  let base = takeDrive (fxSystemRoot fixture) </> ("nova-nix-slot-build-" <> show tag)
      missingGroup = "nnslotabsent" <> show tag
  results <- bracket (openStore testLogger (StoreDir (base </> "store"))) closeStore $ \store -> do
    let storeDir = stDir store
        pool = BuildUser.userPoolDir (stateDirectory (unStoreDir storeDir))
        machine helper =
          MachineDefaults
            { mdCores = 1,
              mdExtraPlatforms = Set.empty,
              mdSandboxHelper = helper,
              mdSandboxShell = Set.empty,
              mdPrivilege = BuildUser.CanStartAsAccount,
              mdUserPool = Just InStoreState,
              mdCaFile = Nothing
            }
        -- The build configuration the settings give this process, the
        -- helper found or not, with the settings changed as given.
        configured helper change = settingsBuildConfig (machine helper) OpeningsPerRun (change defaultNixConfig) storeDir
        withHelper = configured (Just (fxHelper fixture))
        sandboxSetting mode config = config {ncSandbox = Just mode}
        groupSetting group config = config {ncBuildUsersGroup = Just group}
        output letter = StorePath (T.replicate 32 (T.singleton letter)) "slot-build"
        onDisk = storePathToFilePath storeDir
        derivationRunning operation path =
          let drv = mkTestBuildDrv "" path ""
           in drv
                { drvBuilder = pathBytes (fxBuilder fixture),
                  drvArgs = BS8.pack windowsSandboxBuilderFlag : map pathBytes operation,
                  drvEnv = Map.insert "SystemRoot" (pathBytes (fxSystemRoot fixture)) (drvEnv drv)
                }
        derivation = derivationRunning ["make-output"]
        built config drv = Builder.buildDerivation config store drv testDrvPath
        -- How a build ended, in words, with the reason where it failed.
        describeBuild result = case result of
          Builder.BuildFailure message _ -> "failed, " <> bytesText message
          Builder.BuildSuccess _ -> "succeeded"
        slotSids = map (sidText . slotSid) [one, two]
        slotsFree = and <$> traverse (waitUntil . lockFree . (pool </>) . T.unpack) slotSids
        passwordEntry account = (,) <$> slotNumber (saName account) <*> passwordFromText (saPassword account)
        -- A build that must have run as one of the two slots, and given it back.
        asSlot label config path drv = do
          result <- built config drv
          case result of
            Builder.BuildFailure message _ -> pure (Fail (label <> ": the build failed: " <> bytesText message))
            Builder.BuildSuccess _ -> do
              user <- TE.decodeUtf8Lenient <$> BS.readFile (onDisk path)
              given <- slotsFree
              pure (assertEqual (label <> ": the account it ran as is a slot's") True (user `elem` slotSids) `andThen` assertEqual (label <> ": each slot's lock free again") True given)
        -- A build that must have been refused with a reason holding each of
        -- the texts, and made no output.
        refusedWith label config path drv wanted = do
          result <- built config drv
          made <- Dir.doesPathExist (onDisk path)
          pure $ case result of
            Builder.BuildFailure message _ ->
              assertEqual (label <> ": the reason, " <> bytesText message) True (all (`T.isInfixOf` bytesText message) wanted)
                `andThen` assertEqual (label <> ": its output made") False made
            Builder.BuildSuccess _ -> Fail (label <> ": the build ran")
        everySetting = [("sandbox = false", Sandbox.SandboxDisabled), ("sandbox = relaxed", Sandbox.SandboxRelaxed), ("sandbox = true", Sandbox.SandboxEnabled)]
        allOf = foldr andThen Pass
    entries <- maybe (ioError (userError "a slot's account is not named as the password file names one")) pure (traverse passwordEntry [scSlotOne checks, scSlotTwo checks])
    BS.writeFile (passwordFilePath (unStoreDir storeDir)) (renderPasswordFile entries)
    sequence
      [ runTestM "a build as the service runs as a slot of the build accounts' group under every sandbox setting, and gives its slot back" $
          allOf <$> traverse (\((label, mode), letter) -> asSlot label (withHelper (sandboxSetting mode)) (output letter) (derivation (output letter))) (zip everySetting "abc"),
        runTestM "a build whose sandbox helper cannot be found is refused with the reason, and not run as the service" $ do
          let path = output 'd'
          refusedWith "no helper" (configured Nothing id) path (derivation path) ["builds run as a build account, which needs the sandbox helper"],
        runTestM "a derivation that sets __noChroot is refused under sandbox = true, and runs as a slot under relaxed as every build does" $ do
          let noChroot path = let drv = derivation path in drv {drvEnv = Map.insert "__noChroot" "1" (drvEnv drv)}
              enabled = output 'f'
              relaxed = output 'g'
          refused <- refusedWith "sandbox = true" (withHelper (sandboxSetting Sandbox.SandboxEnabled)) enabled (noChroot enabled) ["__noChroot"]
          allowed <- asSlot "sandbox = relaxed" (withHelper (sandboxSetting Sandbox.SandboxRelaxed)) relaxed (noChroot relaxed)
          pure (refused `andThen` allowed),
        runTestM "a group of build accounts that is missing, has no members or has none that is a build account refuses the build, naming the privileges that make this process build as one and the two ways out" $ do
          let missing = output 'h'
              empty = output 'i'
              noSlots = output 'p'
              wanted reason = [reason, "SeAssignPrimaryTokenPrivilege", "nova-nix daemon install", "'build-users-group =' in nix.conf"]
          refusedMissing <- refusedWith "a missing group" (withHelper (groupSetting (BS8.pack missingGroup))) missing (derivation missing) (wanted "does not exist")
          refusedEmpty <- refusedWith "a group with no members" (withHelper (groupSetting (BS8.pack (scEmptyGroup checks)))) empty (derivation empty) (wanted "has no members")
          refusedNoSlots <- refusedWith "a group of members that are no build account" (withHelper (groupSetting (BS8.pack (scNoSlotsGroup checks)))) noSlots (derivation noSlots) (wanted "none is a build account")
          pure (refusedMissing `andThen` refusedEmpty `andThen` refusedNoSlots),
        runTestM "a process whose own configuration sets no group of build accounts builds as itself, as root does with the setting empty, where sandbox = true says there is no build account to sandbox in and sandbox-fallback decides" $ do
          let ownAccount = sidText (fxService fixture)
              noGroup = groupSetting ""
              asService label config letter = do
                result <- built config (derivation (output letter))
                case result of
                  Builder.BuildFailure message _ -> pure (Fail (label <> ": the build failed: " <> bytesText message))
                  Builder.BuildSuccess _ -> do
                    user <- TE.decodeUtf8Lenient <$> BS.readFile (onDisk (output letter))
                    pure (assertEqual (label <> ": the account it ran as is the process's own") ownAccount user)
              refusing config = config {ncSandboxFallback = False}
          ranAsItself <- traverse (\((label, mode), letter) -> asService label (withHelper (sandboxSetting mode . noGroup)) letter) (zip everySetting "jkl")
          refused <- refusedWith "sandbox = true and no fallback" (withHelper (refusing . sandboxSetting Sandbox.SandboxEnabled . noGroup)) (output 'q') (derivation (output 'q')) ["'build-users-group' names no group", "--no-sandbox"]
          pure (allOf ranAsItself `andThen` refused),
        runTestM "an account in the group that is no build slot's, holding no password, is never taken for one: with both slots taken the build waits, and runs as a slot once one is free" $ do
          said <- newIORef []
          let path = output 'm'
              recording = store {stLogger = plainLogger (\_ line -> atomicModifyIORef' said (\earlier -> (line : earlier, ()))) (const (pure ()))}
              waiting = TE.encodeUtf8 (BuildUser.waitingForBuildUserMessage (storePathToText defaultStoreDir testDrvPath))
          -- The slots' locks are taken, so that the pool has to pass over
          -- each of them, and the stray account after them, to find a slot.
          held <- traverse (openLock . (pool </>) . T.unpack) slotSids
          case sequence held of
            Left code -> pure (Fail ("a slot's lock could not be taken: Win32 error " <> T.pack (show code)))
            Right handles -> do
              remaining <- newIORef handles
              let release = do
                    open <- readIORef remaining
                    writeIORef remaining []
                    traverse_ (void . c_close_handle) open
                  outcome = withAsync (Builder.buildDerivation (withHelper id) recording (derivation path) testDrvPath) $ \build -> do
                    announced <- waitUntil ((waiting `elem`) <$> readIORef said)
                    early <- poll build
                    release
                    result <- timeout (2 * startWaitMicros) (wait build)
                    messages <- readIORef said
                    pure (announced, isNothing early, result, length (filter (== waiting) messages))
              (announced, waited, result, announcements) <- outcome `finally` release
              case result of
                Just (Builder.BuildSuccess _) -> do
                  user <- TE.decodeUtf8Lenient <$> BS.readFile (onDisk path)
                  given <- slotsFree
                  pure $
                    assertEqual "the build said it waited for a free build user" True announced
                      `andThen` assertEqual "it said so once" 1 announcements
                      `andThen` assertEqual "it was still waiting, not failed for the stray account" True waited
                      `andThen` assertEqual "then it ran as a slot" True (user `elem` slotSids)
                      `andThen` assertEqual "each slot's lock free again" True given
                Just (Builder.BuildFailure message _) -> pure (Fail ("the build failed: " <> bytesText message))
                Nothing -> pure (Fail "the build did not finish once a slot was free"),
        runTestM "a logon for an account other than the one the slot's lock was taken for is refused, naming the mismatch" $ do
          group <- buildersGroupSid
          let member = BuildUser.Member {BuildUser.memberAccount = TE.encodeUtf8 (saName (scSlotOne checks)), BuildUser.memberUid = slotSid two, BuildUser.memberGid = group, BuildUser.memberGroups = []}
          result <- BuildUser.logOn (passwordFilePath (unStoreDir storeDir)) member
          case result of
            Left reason -> pure (assertEqual ("the refusal, " <> reason) True ("renamed or made again" `T.isInfixOf` reason))
            Right made -> do
              let BuildUser.SlotToken token = BuildUser.logonToken made
              void (c_close_handle token)
              pure (Fail "the logon was made"),
        runTestM "a helper that sits in a directory an account other than SYSTEM, Administrators and TrustedInstaller owns is not run with the privileges that start a build as a build account: the build is refused with the reason" $ do
          let path = output 'w'
              distrusted = fxRoot fixture </> "distrusted-helper"
              copy = distrusted </> takeFileName (fxHelper fixture)
          Dir.createDirectoryIfMissing True distrusted
          Dir.copyFile (fxHelper fixture) copy
          refused <- refusedWith "a helper the service made" (configured (Just copy) id) path (derivation path) ["the sandbox helper cannot be trusted", "cannot be trusted as the program the service runs"]
          Dir.removePathForcibly distrusted
          pure refused,
        -- The directory is the one the trusted helper is in, so the file
        -- is the only thing that can be refused, and the refusal names it
        -- as Windows spells its path, whatever the case.
        runTestM "a helper whose own owner is none of those, in a directory that is trusted, is refused, and the refusal names the file" $ do
          let path = output 'x'
              file = scDistrusted checks
          result <- built (configured (Just file) id) (derivation path)
          made <- Dir.doesPathExist (onDisk path)
          pure $ case result of
            Builder.BuildFailure message _ ->
              assertEqual ("the reason, " <> bytesText message) True (all (`T.isInfixOf` T.toLower (bytesText message)) ["the sandbox helper cannot be trusted", "cannot be trusted as the program the service runs", T.toLower (T.pack file)])
                `andThen` assertEqual "its output made" False made
            Builder.BuildSuccess _ -> Fail "a helper the runner owns was run",
        runTestM "a failed build's directory is closed to every other account while the build runs, and is opened to read when it is kept, a link a build planted in it left as it was" $ do
          let path = output 'n'
              dir = BuildDir.buildDirFor storeDir path
              held = dir </> "held"
              release = dir </> "release"
              link = dir </> "link"
              target = base </> "kept-link-target"
              service = sidText (fxService fixture)
              -- The accounts a node's DACL names.
              grantees node = do
                dacl <- try (DirDacl.entryDacl node)
                pure $ case dacl of
                  Left (failure :: IOException) -> Left (T.pack (show failure))
                  Right found -> Right (Set.fromList (mapMaybe DirDacl.deSid (maybe [] DirDacl.daclEntries found)))
              -- The service, one logon session and OWNER RIGHTS, on the
              -- directory and on a file made in it, which no other account
              -- is named on, the slot's own among them: a logon session's
              -- SID is under S-1-5-5.
              closed during = case during of
                [Right onDir, Right onFile] -> onDir == onFile && sessionOnly (Set.delete ownerRightsSid (Set.delete service onDir))
                _ -> False
              sessionOnly named = Set.size named == 1 && all ("S-1-5-5-" `T.isPrefixOf`) named
              -- Users and no slot, on the directory and on a file made in it.
              opened after = case after of
                [Right onDir, Right onFile] -> all (\named -> Set.member usersSid named && not (any (`Set.member` named) slotSids)) [onDir, onFile]
                _ -> False
              keeping = withHelper (\config -> config {ncKeepFailed = True})
              endedWith outcome = case outcome of
                Nothing -> "not within the wait"
                Just (Builder.BuildFailure message _) -> "failed, " <> bytesText message
                Just (Builder.BuildSuccess _) -> "succeeded"
          Dir.createDirectoryIfMissing True target
          BS.writeFile (target </> "precious") "kept"
          beforeTarget <- grantees target
          withAsync (built keeping (derivationRunning ["plant-and-fail", held, release, link, target] path)) $ \build -> do
            started <- waitUntil (Dir.doesFileExist held)
            during <- traverse grantees [dir, held]
            BS.writeFile release ""
            result <- timeout startWaitMicros (wait build)
            after <- traverse grantees [dir, held]
            afterTarget <- grantees target
            kept <- Dir.doesDirectoryExist dir
            pure $
              assertEqual ("the build held its directory, and ended: " <> endedWith result) True started
                `andThen` assertEqual ("the service and one logon session alone are named while the build runs, which read " <> T.pack (show during)) True (closed during)
                `andThen` assertEqual "the build failed" True (case result of Just (Builder.BuildFailure _ _) -> True; _ -> False)
                `andThen` assertEqual "its directory is kept" True kept
                `andThen` assertEqual ("Users and no slot are named once it is kept, which read " <> T.pack (show after)) True (opened after)
                `andThen` assertEqual "what the link led to is as it was" beforeTarget afterTarget,
        runTestM "an output with a node the build gave another account the right to change is refused, in upstream's words, and nothing is registered" $ do
          let service = T.unpack (sidText (fxService fixture))
              relaxed = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
          root <- refusedWith "the output itself" relaxed (output 'p') (derivationRunning ["make-output-open", service, T.unpack usersSid] (output 'p')) ["suspicious ownership or permission on", "rejecting this build output"]
          inside <- refusedWith "a node in the output" relaxed (output 'q') (derivationRunning ["make-tree-open", service, T.unpack usersSid] (output 'q')) ["invalid ownership on file"]
          pure (root `andThen` inside),
        -- The process the build leaves is one the service may query and not
        -- end, so it stays while the checks run, and the slots are given back
        -- only once it has ended, as the install gives them back once whoever
        -- runs the machine has looked at what a build left.
        runTestM "a slot whose process the sweep could not end after a build is set aside: the build fails, the pool passes the slot over, and every slot set aside is refused and not waited for" $ do
          let path = output 'r'
              -- The process the build leaves says its ID, and what it does, in
              -- files of a directory every slot may write, and looks there for
              -- the file that tells it to end.  A build directory is removed
              -- when its build fails, and the ID would go with it; the store's
              -- root is open to the service, SYSTEM and Administrators alone,
              -- so a file made in it is one no slot sees.
              progressDir = base </> "locked-progress"
              marker = progressDir </> "leftover.id"
              progress = progressDir </> "leftover.log"
              release = progressDir </> "leftover.release"
              service = T.unpack (sidText (fxService fixture))
              settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
              setAside = Set.fromList . mapMaybe (T.stripSuffix ".quarantine" . T.pack)
              markerOf slot = pool </> quarantineFileName (slotSid slot)
              ranAsSlot result made = case result of
                Builder.BuildSuccess _ -> Just . TE.decodeUtf8Lenient <$> BS.readFile (onDisk made)
                Builder.BuildFailure _ _ -> pure Nothing
              leftoverPid :: IO (Maybe Word32)
              leftoverPid = do
                written <- readWords marker
                pure $ case written of
                  Just [word] -> readMaybe (BS8.unpack word)
                  _ -> Nothing
          void (giveSlotsBack pool)
          slotGroup <- buildersGroupSid
          makeDirectory progressDir (slotSddl (fxService fixture) slotGroup)
          withAsync (built settings (derivationRunning ["locked-escape", service, marker, release, progress] path)) $ \build -> do
            -- The build logs on as the slot, starts the helper and the
            -- builder, and the builder starts PowerShell and WMI before the
            -- process it leaves writes its ID, so the wait is the one the
            -- builder gives that file.
            waitStarted <- getMonotonicTime
            appeared <- waitUntilWithin startWaitMicros (isJust <$> leftoverPid)
            waited <- subtract waitStarted <$> getMonotonicTime
            leftover <- if appeared then leftoverPid else pure Nothing
            idFile <- describeFiles [marker, marker <> ".partial"]
            progressed <- describeProgress progress
            buildEnded <- isJust <$> poll build
            let idSaid = "after " <> T.pack (showFFloat (Just 1) waited "") <> " seconds, with the build " <> (if buildEnded then "ended" else "running") <> ": " <> idFile <> ". The process's own account of what it did: " <> progressed
            withProcessHeld (fmap fromIntegral leftover) $ \leftoverState -> do
              failed <- wait build
              whileHeld <- leftoverState
              markers <- setAside <$> Dir.listDirectory pool
              reasons <- setAsideReasons pool [one, two]
              next <- built settings (derivation (output 's'))
              nextUser <- ranAsSlot next (output 's')
              traverse_ (\slot -> BS.writeFile (markerOf slot) "set aside") [one, two]
              refused <- timeout (2 * startWaitMicros) (built settings (derivation (output 't')))
              -- The process ends once it is told to.
              BS.writeFile release ""
              ended <- waitUntilWithin startWaitMicros (processEnded <$> leftoverState)
              afterwards <- leftoverState
              ownAccount <- describeProgress progress
              cleared <- giveSlotsBack pool
              remaining <- setAside <$> Dir.listDirectory pool
              again <- built settings (derivation (output 'u'))
              againUser <- ranAsSlot again (output 'u')
              Dir.removePathForcibly progressDir
              pure $
                assertEqual ("the build failed for the process it left: " <> describeBuild failed) True (case failed of Builder.BuildFailure message _ -> "could not all be ended after the build" `T.isInfixOf` bytesText message; _ -> False)
                  `andThen` assertEqual ("the process it left was seen: its ID was read from the file it wrote, " <> idSaid) True (isJust leftover)
                  `andThen` assertEqual ("the process it left was running when the build ended, which the service may query and not end, " <> T.pack (show leftover)) ProcessRunning whileHeld
                  `andThen` assertEqual ("one slot is set aside, and it is one of the two: " <> reasons) True (Set.size markers == 1 && all (`elem` slotSids) markers)
                  `andThen` assertEqual "the next build ran as the slot that is not set aside" (Just True) ((\user -> user `elem` slotSids && Set.notMember user markers) <$> nextUser)
                  `andThen` assertEqual "with every slot set aside the build is refused, and not waited for" True (case refused of Just (Builder.BuildFailure message _) -> "is set aside" `T.isInfixOf` bytesText message; _ -> False)
                  `andThen` assertEqual ("the process ended once it was told to, which the service saw through the handle it held: " <> T.pack (show afterwards) <> ". The process's own account of what it did: " <> ownAccount) True ended
                  `andThen` assertEqual "giving the slots back" (Right ()) cleared
                  `andThen` assertEqual "none is set aside" Set.empty remaining
                  `andThen` assertEqual "a slot is taken again, the one the process was in too" True (maybe False (`elem` slotSids) againUser),
        runTestM "a slot whose account has a process running before a build is set aside and the pool goes on to the next, so that with every slot refused the build fails and says so, and giving the slots back lets a build run" $ do
          let path = output 'v'
              settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
              setAside = Set.fromList . mapMaybe (T.stripSuffix ".quarantine" . T.pack)
              waiting slot = startAs (slotToken slot) (unwords (map quoted (builderCommand (fxBuilder fixture) ["wait"])))
          void (giveSlotsBack pool)
          before <- traverse (accountProcesses . slotSid) [one, two]
          firstPid <- waiting one
          secondPid <- waiting two
          withProcessesHeld [firstPid, secondPid] $ \states -> do
            refused <- built settings (derivation path)
            markers <- setAside <$> Dir.listDirectory pool
            reasons <- setAsideReasons pool [one, two]
            running <- sequence states
            directoryKept <- Dir.doesDirectoryExist (BuildDir.buildDirFor storeDir path)
            cleared <- giveSlotsBack pool
            next <- built settings (derivation (output 'w'))
            pure $
              assertEqual ("the build failed, saying that every slot is set aside: " <> describeBuild refused) True (case refused of Builder.BuildFailure message _ -> "is set aside" `T.isInfixOf` bytesText message; _ -> False)
                `andThen` assertEqual ("both slots are set aside: the pool went on to the next after the first: " <> reasons) (Set.fromList slotSids) markers
                `andThen` assertEqual ("each slot's process was ended, which the service saw through a handle it held to each: the slots' processes before were " <> T.pack (show before) <> ", the processes now " <> T.pack (show running) <> ", " <> reasons) [True, True] (map processEnded running)
                `andThen` assertEqual "a build that was refused leaves no directory" False directoryKept
                `andThen` assertEqual "giving the slots back" (Right ()) cleared
                `andThen` assertEqual "a build runs again" True (case next of Builder.BuildSuccess _ -> True; _ -> False),
        runTestM "a process left running in the slot a build would take sets that slot aside, and the build runs, and succeeds, in the other" $ do
          let settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
              setAside = Set.fromList . mapMaybe (T.stripSuffix ".quarantine" . T.pack)
              waiting slot = startAs (slotToken slot) (unwords (map quoted (builderCommand (fxBuilder fixture) ["wait"])))
              ranAsSlot result made = case result of
                Builder.BuildSuccess _ -> Just . TE.decodeUtf8Lenient <$> BS.readFile (onDisk made)
                Builder.BuildFailure _ _ -> pure Nothing
          void (giveSlotsBack pool)
          before <- traverse (accountProcesses . slotSid) [one, two]
          -- The slot the pool takes first, which is the one to leave a
          -- process in.
          probe <- built settings (derivation (output 'y'))
          probed <- ranAsSlot probe (output 'y')
          let (taken, spared) = if probed == Just (sidText (slotSid one)) then (one, two) else (two, one)
          stray <- waiting taken
          withProcessHeld (Just stray) $ \strayState -> do
            result <- built settings (derivation (output 'z'))
            markers <- setAside <$> Dir.listDirectory pool
            reasons <- setAsideReasons pool [one, two]
            running <- strayState
            user <- ranAsSlot result (output 'z')
            cleared <- giveSlotsBack pool
            pure $
              assertEqual "the first build ran as a slot" True (maybe False (`elem` slotSids) probed)
                `andThen` assertEqual ("the build succeeded, and it " <> describeBuild result <> ", the slots' processes before were " <> T.pack (show before) <> ", the slots set aside " <> reasons) True (case result of Builder.BuildSuccess _ -> True; _ -> False)
                `andThen` assertEqual ("the slot with the process is the one set aside: " <> reasons) (Set.singleton (sidText (slotSid taken))) markers
                `andThen` assertEqual "the build ran as the other slot" (Just (sidText (slotSid spared))) user
                `andThen` assertEqual ("the process was ended, which the service saw through a handle it held: " <> T.pack (show running)) True (processEnded running)
                `andThen` assertEqual "giving the slots back" (Right ()) cleared,
        -- A process that holds a file of the build directory open past the
        -- build's end, which the build's own removal then waits on until the
        -- service gives up on the file, leaves the directory where it is.  The
        -- removal runs masked, as the cleanups of a build do, and the build's
        -- slot is set aside for it.
        runTestM "a build directory with a file another process holds an oplock on is left when the build ends, the warning says why, and the slot the build ran as is set aside" $ do
          let path = output 'o'
              dir = BuildDir.buildDirFor storeDir path
              heldFile = dir </> "held"
              marker = base </> "build-directory-oplock"
              release = base </> "build-directory-release"
              settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
          said <- newIORef []
          let logger = plainLogger (\level message -> atomicModifyIORef' said (\earlier -> ((level, message) : earlier, ()))) (const (pure ()))
              building user = do
                (holder, requested) <- BuildDir.withBuildDir logger storeDir path BuildDir.WorksInBuildDir BuildDir.RemoveFailed (const (pure ())) (Builder.setAsideForHeldNode logger (Builder.AsBuildUser user)) (const BuildDir.BuildSucceeded) $ \_ -> do
                  BS.writeFile heldFile "held"
                  started <- startSelf ["oplock", heldFile, marker, release, show oplockHoldMicros]
                  (,) started <$> waitUntil (Dir.doesFileExist marker)
                kept <- Dir.doesFileExist heldFile
                aside <- maybe (pure False) (slotSetAside pool) (BuildUser.buildUserSid user)
                BS.writeFile release ""
                ended <- waitUntil ((== 0) <$> c_process_running (fromIntegral holder))
                pure (requested, kept, aside, ended)
          taken <- BuildUser.withBuildUser logger (Builder.bcBuildUsers settings) "held-build-directory" (const Nothing) (traverse building) `finally` (void (giveSlotsBack pool) *> Dir.removePathForcibly dir)
          warnings <- reverse <$> readIORef said
          let warned = any (\(level, message) -> level == LevelWarn && all (`BS.isInfixOf` message) ["cannot remove the build directory", "did not let go"]) warnings
          pure $
            assertEqual "a build user was taken, and the build directory held a file the other process held the oplock on, was left, and set the slot aside, and the process ended" (Right (Just (True, True, True, True))) taken
              `andThen` assertEqual "the warning" True warned
      ]
  removed <- try (Dir.removePathForcibly base)
  either (\err -> putStrLn ("  removing " <> base <> ": " <> show (err :: IOException))) pure removed
  pure results

-- | The rights a node is opened for to delete it in the plain form
-- (winnt.h): @DELETE@, @FILE_READ_ATTRIBUTES@, @FILE_WRITE_ATTRIBUTES@ and
-- @SYNCHRONIZE@.
plainDeletionRights :: CULong
plainDeletionRights = 0x110180

-- | @ERROR_DIR_NOT_EMPTY@, which a directory with an entry is refused with.
errorDirNotEmpty :: CULong
errorDirNotEmpty = 145

-- | Give a file or a directory the read-only attribute.
makeReadOnly :: FilePath -> IO ()
makeReadOnly path = Dir.getPermissions path >>= Dir.setPermissions path . Dir.setOwnerWritable False

-- | Whether the stream a path names, a file's or a directory's, can be
-- opened and read.
streamPresent :: FilePath -> IO Bool
streamPresent path = either (\(_ :: IOException) -> False) (const True) <$> try (BS.readFile path)

-- | The size in bytes of the extended attributes of the node at the path,
-- or the Win32 error that says why it could not be read.
extendedAttributeBytes :: FilePath -> IO (Either CULong CULong)
extendedAttributeBytes path = withCWString path $ \wide -> alloca $ \bytesOut -> do
  code <- c_extended_attribute_bytes wide bytesOut
  if code == 0 then Right <$> peek bytesOut else pure (Left code)

-- | The rights a node's DACL grants (winnt.h): @FILE_ALL_ACCESS@,
-- @FILE_GENERIC_READ | FILE_GENERIC_EXECUTE@, the build accounts' group's
-- create-only grant on the store's directory, and @READ_CONTROL@.
fileAllAccess, readAndExecute, createOnly, readControl :: Word32
fileAllAccess = 0x1F01FF
readAndExecute = 0x1200A9
createOnly = 0x1000A6
readControl = 0x20000

-- | The rights a build could change a node through (winnt.h):
-- @FILE_WRITE_DATA@, @FILE_APPEND_DATA@, @FILE_WRITE_ATTRIBUTES@,
-- @DELETE@, @WRITE_DAC@ and @WRITE_OWNER@.
fileWriteData, fileAppendData, fileWriteAttributes, deleteRight, writeDac, writeOwner :: CULong
fileWriteData = 0x2
fileAppendData = 0x4
fileWriteAttributes = 0x100
deleteRight = 0x10000
writeDac = 0x40000
writeOwner = 0x80000

-- | The well-known SIDs a store's DACLs name beside SYSTEM's:
-- Administrators, Users and OWNER RIGHTS.
administratorsSid, usersSid, ownerRightsSid :: Text
administratorsSid = "S-1-5-32-544"
usersSid = "S-1-5-32-545"
ownerRightsSid = "S-1-3-4"

-- | That a builder's attempt was refused access, labelled.
refusedAttempt :: (Text, Run) -> TestResult
refusedAttempt (label, run) =
  ranAs ExitSuccess run `andThen` assertEqual label (Just accessDenied) (attempt run)

-- | What a process held open ('withProcessHeld') is doing.
data ProcessState
  = -- | It has not ended.
    ProcessRunning
  | -- | It ended, with this exit code.
    ProcessEnded !CULong
  | -- | It could not be opened or its exit code read, for this Win32 error:
    -- 0 where no process ID was given.
    ProcessUnreadable !CULong
  deriving (Eq, Show)

-- | Whether a process ended.
processEnded :: ProcessState -> Bool
processEnded state = case state of
  ProcessEnded _ -> True
  _ -> False

-- | The exit code a process that has not ended reports (@STILL_ACTIVE@,
-- winbase.h).
stillActive :: CULong
stillActive = 259

-- | Run an action given what the process with the ID given is doing, read
-- through a handle held open until the action ends.  A handle names the
-- process, where its ID may name another once it has ended, and its exit
-- code is readable with the right a process's access list can grant a
-- service that may not end it or wait on it.
withProcessHeld :: Maybe CULong -> (IO ProcessState -> IO a) -> IO a
withProcessHeld pid use = bracket open close (use . stateOf)
  where
    open = case pid of
      Nothing -> pure (0, nullPtr)
      Just known -> alloca $ \out -> do
        code <- c_process_open known out
        (,) code <$> peek out
    close (_, process) = when (process /= nullPtr) (void (c_close_handle process))
    stateOf (code, process)
      | code /= 0 || process == nullPtr = pure (ProcessUnreadable code)
      | otherwise = alloca $ \exitOut -> do
          queried <- c_process_exit_code process exitOut
          if queried /= 0 then pure (ProcessUnreadable queried) else classify <$> peek exitOut
    classify exit = if exit == stillActive then ProcessRunning else ProcessEnded exit

-- | 'withProcessHeld' for several processes at once, each given what it is
-- doing in the order of the IDs.
withProcessesHeld :: [CULong] -> ([IO ProcessState] -> IO a) -> IO a
withProcessesHeld pids use = foldr (\pid inner states -> withProcessHeld (Just pid) (\state -> inner (state : states))) (use . reverse) pids []

-- | What each file given holds, or why it was not read, in words.
describeFiles :: [FilePath] -> IO Text
describeFiles files = T.intercalate ", " <$> traverse describe files
  where
    describe file = do
      contents <- try (BS.readFile file)
      pure $
        T.pack (takeFileName file) <> case contents of
          Left (failure :: IOException) -> " not read: " <> T.pack (show failure)
          Right bytes -> " holds " <> T.pack (show bytes)

-- | Why each of the slots given is set aside in the pool's directory, in
-- words: the reason its file holds, as the sandbox helper's record gave it.
setAsideReasons :: FilePath -> [Slot] -> IO Text
setAsideReasons pool slots = do
  readings <- traverse reading slots
  pure (if all null readings then "no slot is set aside" else T.intercalate "; " (concat readings))
  where
    reading slot = do
      let file = pool </> quarantineFileName (slotSid slot)
      present <- Dir.doesFileExist file
      if present
        then (\reason -> [sidText (slotSid slot) <> " is set aside: " <> TE.decodeUtf8Lenient reason]) <$> BS.readFile file
        else pure []

-- | Start a command line as the account whose token is given, outside
-- any job, as a process a build left running is: its process ID.
startAs :: Ptr () -> String -> IO CULong
startAs token command =
  withCWString command $ \wide -> alloca $ \pidOut -> do
    succeeded "starting a process as a slot's account" =<< c_start_as token wide pidOut
    peek pidOut

-- | The words a file holds, once it appears whole.
readWords :: FilePath -> IO (Maybe [BS.ByteString])
readWords path = do
  contents <- try (BS.readFile path)
  pure $ case contents of
    Left (_ :: IOException) -> Nothing
    Right bytes -> Just (BS8.words bytes)

-- | The process IDs a builder wrote: its own and the one it started.
readPids :: FilePath -> IO (Maybe (Word32, Word32))
readPids path = do
  written <- readWords path
  pure $ case traverse (readMaybe . BS8.unpack) =<< written of
    Just [builderPid, started] -> Just (builderPid, started)
    _ -> Nothing

-- | The lines of a file a builder wrote whole, each a name and a value.
readFields :: FilePath -> IO (Maybe [(BS.ByteString, BS.ByteString)])
readFields path = do
  contents <- try (BS.readFile path)
  pure $ case contents of
    Left (_ :: IOException) -> Nothing
    Right bytes -> traverse field (BS8.lines bytes)
  where
    field text = case BS8.words text of
      [name, value] -> Just (name, value)
      _ -> Nothing

-- | What the test service may do to each process running as an account,
-- as @nova_test_account_processes@ lists it.
accountProcesses :: Sid -> IO Text
accountProcesses sid =
  withCWString (T.unpack (sidText sid)) $ \wide -> allocaArray processListChars $ \text -> alloca $ \countOut -> do
    succeeded "listing an account's processes" =<< c_account_processes wide text (fromIntegral processListChars) countOut
    T.pack <$> peekCWString text

-- | The room a listing of an account's processes is given.
processListChars :: Int
processListChars = 4096

-- | Whether an entry of 'accountProcesses' says the process may be ended;
-- the empty text after the last entry's semicolon is no entry.
endable :: Text -> Bool
endable entry = case T.splitOn ":" entry of
  [_, terminate, _] -> terminate == "0"
  [""] -> True
  _ -> False

-- | What a process a build started through WMI wrote: its ID, whether it
-- is in a job, and what copying the build log answered.
readEscaped :: FilePath -> IO (Maybe (Word32, CInt, CULong))
readEscaped path = do
  written <- readWords path
  pure $ case written of
    Just [pidText, inJobText, heldText] -> (,,) <$> readMaybe (BS8.unpack pidText) <*> readMaybe (BS8.unpack inJobText) <*> readMaybe (BS8.unpack heldText)
    _ -> Nothing

-- | Start the helper over a builder that starts a process and holds the
-- lifeline, end the build as told once both run, and answer whether they
-- started, the helper ended within the wait, both processes are gone,
-- and how the helper exited.
heldBuild :: Fixture -> Slot -> (Handle -> Proc.ProcessHandle -> IO ()) -> IO (Bool, Bool, Bool, Maybe ExitCode)
heldBuild fixture slot stop = do
  number <- nextRun fixture
  let pids = slotBuildDir slot </> ("held-" <> show number)
      logPath = fxRoot fixture </> ("run-" <> show number <> ".log")
      command = builderCommand (fxBuilder fixture) ["hold", pids]
      spec =
        (Proc.proc (fxHelper fixture) ("run" : command))
          { Proc.cwd = Just (slotBuildDir slot),
            Proc.env = Just [],
            Proc.std_in = Proc.CreatePipe,
            Proc.std_out = Proc.CreatePipe
          }
  withBinaryFile logPath WriteMode $ \logHandle -> do
    spawned <- Proc.createProcess spec {Proc.std_err = Proc.UseHandle logHandle}
    case spawned of
      (Just planIn, Just statusOut, _, process) -> do
        plan <- either (ioError . userError . T.unpack) pure =<< planHanded fixture slot (duplicating (slotToken slot)) id command process
        BS.hPut planIn plan *> hFlush planIn
        started <- waitUntil (Dir.doesFileExist pids)
        written <- readPids pids
        let running = maybe [] (\(builderPid, held) -> [builderPid, held]) written
        stop planIn process
        ended <- timeout processWaitMicros (Proc.waitForProcess process)
        when (isNothing ended) (Proc.terminateProcess process *> void (Proc.waitForProcess process))
        gone <- waitUntil (all (== 0) <$> traverse (c_process_running . fromIntegral) running)
        -- A pipe whose reader or writer is gone can fail its close.
        traverse_ (\handle -> void (try (hClose handle) :: IO (Either IOException ()))) [planIn, statusOut]
        pure (started && isJust written, isJust ended, gone && not (null running), ended)
      _ -> pure (False, False, False, Nothing)

-- ---------------------------------------------------------------------------
-- The builder
-- ---------------------------------------------------------------------------

-- | The flag that makes the suite a builder the helper runs as a slot's
-- account, given an operation and its arguments.
windowsSandboxBuilderFlag :: String
windowsSandboxBuilderFlag = "--windows-sandbox-builder"

-- | How long a process a build starts through WMI holds what it copied
-- from the build: past the check's wait for the build to end, so that the
-- build ends within it only when the process is ended.
escapedHoldMicros :: Int
escapedHoldMicros = 2 * startWaitMicros

-- | How long the service waits for the holder of an oplock on a node to
-- acknowledge its break before it gives up on the node
-- ('heldNodeWaitSeconds'), in microseconds.
oplockWaitMicros :: Int
oplockWaitMicros = heldNodeWaitSeconds * microsecondsPerSecond

-- | How many seconds short of the wait the service allows a call that
-- waited on a held file may be: the clock the watchdog reads advances in
-- steps of 16 milliseconds or less.
heldWaitToleranceSeconds :: Double
heldWaitToleranceSeconds = 1

-- | Microseconds in a second.
microsecondsPerSecond :: Int
microsecondsPerSecond = 1000000

-- | How long past the wait the service allows ('oplockWaitMicros') a check
-- lets a call that waits on the holder of an oplock take before it takes the
-- call as never ended.
oplockMarginMicros :: Int
oplockMarginMicros = processWaitMicros

-- | How long a builder holds an oplock it was granted, acknowledging no
-- break, unless it is told to release it before: the wait the service allows
-- and twice the margin a check gives that wait, so that a call that outlasted
-- its limit ends only by the holder's release, after the margin, and fails
-- the check with the time it took, and the holder's own release is never
-- taken for the service's.
oplockHoldMicros :: Int
oplockHoldMicros = oplockWaitMicros + 2 * oplockMarginMicros

-- | Carry out one operation as a builder, writing what it finds to
-- standard output, the build log, as lines of a name and a value.
-- Output is written as bytes, which no newline translation touches.
windowsSandboxBuilder :: [String] -> IO ()
windowsSandboxBuilder operation = case operation of
  ["echo", codeText] | Just code <- readMaybe codeText -> do
    BS8.hPutStr stdout "out\n" *> hFlush stdout
    BS8.hPutStr stderr "err\n"
    exitWith (if code == 0 then ExitSuccess else ExitFailure code)
  ["logon", name, password] -> do
    code <- logonCode (SlotAccount (T.pack name) (T.pack password))
    logLine ("result", T.pack (show code))
  ["make-output"] -> do
    user <- wideResult c_token_user
    target <- lookupEnv "out"
    maybe exitFailure (\path -> BS.writeFile path (TE.encodeUtf8 user)) target
  ["identity"] -> do
    user <- wideResult c_token_user
    station <- userObjectName 0
    desktop <- userObjectName 1
    console <- c_console
    logonStation <- logonStationName
    traverse_ logLine [("user", user), ("station", station), ("desktop", desktop), ("console", T.pack (show console)), ("logon-station", logonStation)]
  ["station-hold", held, release] -> do
    station <- userObjectName 0
    own <- withCWString (T.unpack station) c_open_station
    dacl <- withCWString (T.unpack station) (wideResult . c_station_dacl)
    writeWhole held (BS8.unlines [field "name" station, field "open" (T.pack (show own)), field "dacl" dacl])
    released <- waitUntilWithin startWaitMicros (Dir.doesFileExist release)
    unless released exitFailure
  ["fail-after", held, release] -> do
    writeWhole held ""
    void (waitUntilWithin startWaitMicros (Dir.doesFileExist release))
    exitWith (ExitFailure failedBuildExitCode)
  ["open-station", name] -> attemptOn name c_open_station
  ["commit", mebibytesText] | Just mebibytes <- readMaybe mebibytesText -> do
    code <- c_commit (fromIntegral (mebibytes * mebibyte))
    logLine ("result", T.pack (show code))
  ["spawn", flagsText] | Just flags <- readMaybe flagsText -> do
    self <- getExecutablePath
    (code, process) <- start (quoted self <> " " <> windowsSandboxBuilderFlag <> " console") flags
    exitCode <- if code == 0 then waitFor process else pure 0
    logLine ("spawn", T.pack (show code <> " " <> show exitCode))
  ["console"] -> do
    code <- c_console
    exitWith (if code == 0 then ExitSuccess else ExitFailure (fromIntegral code))
  ["crash"] -> c_crash
  ["open", path] -> attemptOn path (`c_open` genericRead)
  ["open-for", accessText, path] | Just access <- readMaybe accessText -> attemptOn path (`c_open` access)
  ["create", path] -> attemptOn path c_create
  ["mkdir", path] -> attemptOn path c_mkdir
  ["lock", path] -> attemptOn path c_lock
  ["open-to", path, service, other] -> openedTo path service other >>= \code -> logLine ("result", T.pack (show code))
  ["junction", link, target] -> plantedJunction link target >>= \code -> logLine ("result", T.pack (show code))
  ["hard-link", link, target] -> plantedHardLink link target >>= \code -> logLine ("result", T.pack (show code))
  ["make-output-open", service, other] -> outputPath $ \path -> do
    BS.writeFile path "built"
    openedTo path service other >>= checked
  ["make-tree-open", service, other] -> outputPath $ \path -> do
    Dir.createDirectory path
    BS.writeFile (path </> "child") "built"
    openedTo (path </> "child") service other >>= checked
  ["plant-and-fail", held, release, link, target] -> do
    plantedJunction link target >>= \code -> logLine ("junction", T.pack (show code)) *> checked code
    writeWhole held ""
    void (waitUntilWithin startWaitMicros (Dir.doesFileExist release))
    exitWith (ExitFailure failedBuildExitCode)
  ["locked-escape", service, marker, release, progress] -> lockedEscape service marker release progress
  ["locked-escaped", service, marker, release, progress] -> do
    note <- progressNote progress
    own <- Proc.getCurrentPid
    note ("process " <> show own <> " started")
    restricted <- withCWString service c_restrict_process
    note ("restricting its own access list answered Win32 error " <> show restricted)
    checked restricted
    written <- try (writeWhole marker (BS8.pack (show own)))
    case written of
      Left (failure :: IOException) -> note ("writing its ID failed: " <> show failure) *> exitFailure
      Right () -> note "wrote its ID"
    released <- waitUntilWithin startWaitMicros (Dir.doesFileExist release)
    note (if released then "was released" else "was not released in time")
  ["remove-tree", path] -> do
    removed <- try (Dir.removePathForcibly path)
    logLine ("result", either (\(failure :: IOException) -> T.pack (show failure)) (const "0") removed)
  ["delete", path] -> attemptOn path c_delete
  ["stream", path, bytes] -> do
    written <- try (BS.writeFile path (BS8.pack bytes))
    logLine ("result", either (\(failure :: IOException) -> T.pack (show failure)) (const "0") written)
  ["extended-attribute", path, name, value] ->
    withCString name $ \cName -> withCString value $ \cValue -> attemptOn path (\wide -> c_set_extended_attribute wide cName cValue)
  ["oplock", path, marker, release, holdText] | Just holdMicros <- readMaybe holdText -> do
    (code, held) <- withCWString path $ \wide -> alloca $ \heldOut -> do
      requested <- c_oplock_request wide heldOut
      (,) requested <$> peek heldOut
    writeWhole marker (BS8.pack (show code))
    granted <- getMonotonicTime
    when (code == 0) $ do
      seen <- newIORef False
      void (waitUntilWithin holdMicros (reportBreak held granted seen *> Dir.doesFileExist release))
      c_oplock_release held
    logLine ("result", T.pack (show code))
  ["list", wildcard] -> attemptOn wildcard c_list
  ["key", path] -> attemptOn path c_open_key
  ["process", pidText] | Just pid <- readMaybe pidText -> c_open_process pid >>= \code -> logLine ("result", T.pack (show code))
  ["escape", marker, release] -> escapeThroughWmi marker release
  ["escaped", marker, builderText, valueText]
    | Just builderPid <- readMaybe builderText,
      Just value <- readMaybe valueText -> do
        held <- c_hold_handle builderPid value
        inJob <- c_in_job
        own <- Proc.getCurrentPid
        writeWhole marker (BS8.pack (unwords [show own, show inJob, show held]))
        threadDelay escapedHoldMicros
  ["hold", pids] -> do
    held <- startSelf ["wait"]
    writePids pids held
    threadDelay startWaitMicros
  ["leave", release, out, pids] -> do
    held <- startSelf ["linger", release, out]
    writePids pids held
  ["linger", release, out] -> do
    released <- waitUntilWithin startWaitMicros (Dir.doesFileExist release)
    when released (BS.writeFile out "lingered\n")
  ["wait"] -> threadDelay startWaitMicros
  _ -> do
    BS8.hPutStr stderr ("unknown builder operation: " <> BS8.pack (show operation) <> "\n")
    exitFailure
  where
    attemptOn path call = withCWString path call >>= \code -> logLine ("result", T.pack (show code))
    outputPath action = lookupEnv "out" >>= maybe exitFailure action
    checked :: CULong -> IO ()
    checked code = unless (code == 0) exitFailure
    -- A line of a name and a value, the value's spaces made dashes so
    -- that it stays one word.
    field name value = name <> " " <> TE.encodeUtf8 (T.replace " " "-" value)

-- | Say in the build log, once, that the oplock the holder has been granted
-- at the time given broke, as the system reports it: how long after it was
-- granted, the status its request completed with, the level it had and the
-- level it was broken to.  The holder acknowledges no break.
reportBreak :: Ptr () -> Double -> IORef Bool -> IO ()
reportBreak held granted seen = do
  already <- readIORef seen
  unless already $ alloca $ \statusOut -> alloca $ \originalOut -> alloca $ \levelOut -> alloca $ \flagsOut -> do
    broken <- c_oplock_broken held statusOut originalOut levelOut flagsOut
    when (broken == 1) $ do
      writeIORef seen True
      elapsed <- subtract granted <$> getMonotonicTime
      status <- peek statusOut
      original <- peek originalOut
      level <- peek levelOut
      flags <- peek flagsOut
      let hex number = "0x" <> showHex number ""
      logLine ("broken", T.pack (showFFloat (Just 1) elapsed "" <> " seconds after it was granted, status " <> hex status <> ", level " <> hex original <> " broken to " <> hex level <> ", flags " <> hex flags))

-- | Write a line of a name and a value to the build log.
logLine :: (BS.ByteString, Text) -> IO ()
logLine (name, value) = BS8.hPutStr stdout (name <> " " <> TE.encodeUtf8 value <> "\n")

-- | The name of this process's window station, for 0, or of its thread's
-- desktop, or the error that kept it from being read.
userObjectName :: CInt -> IO Text
userObjectName which =
  allocaArray objectNameChars $ \name -> do
    code <- c_user_object_name which name (fromIntegral objectNameChars)
    if code == 0 then T.pack <$> peekCWString name else pure ("error " <> T.pack (show code))

-- | The name of the window station Windows makes for this process's
-- logon: @Service-0x@, the logon's ID's high and low parts in hex, and a
-- dollar sign.
logonStationName :: IO Text
logonStationName =
  alloca $ \highOut -> alloca $ \lowOut -> do
    code <- c_logon_id highOut lowOut
    high <- peek highOut
    low <- peek lowOut
    pure $
      if code == 0
        then T.pack ("Service-0x" <> showHex high "" <> "-" <> showHex low "" <> "$")
        else "error " <> T.pack (show code)

-- | Have WMI start this program for the build, as a process that copies
-- the build log from this one and says in MARKER whether it is in a job,
-- then wait for that, write what WMI's start answered, and wait for
-- RELEASE before ending.
escapeThroughWmi :: FilePath -> FilePath -> IO ()
escapeThroughWmi marker release = do
  self <- getExecutablePath
  builderPid <- Proc.getCurrentPid
  value <- c_stdout_value
  startThroughWmi (unwords [quoted self, windowsSandboxBuilderFlag, "escaped", quoted marker, show builderPid, show value])
  written <- waitUntilWithin startWaitMicros (Dir.doesFileExist marker)
  released <- waitUntilWithin startWaitMicros (Dir.doesFileExist release)
  unless (written && released) exitFailure

-- | Have WMI start this program as a process that restricts its own
-- access list, so that the service named by the SID SERVICE may query it
-- and not end it, and that says its ID in MARKER, which this waits for; the
-- process holds on until the file RELEASE appears, or for a while, and then
-- ends of itself.  The process adds a line to PROGRESS as each step ends,
-- and this says in the build log whether the ID appeared.
lockedEscape :: String -> FilePath -> FilePath -> FilePath -> IO ()
lockedEscape service marker release progress = do
  self <- getExecutablePath
  startThroughWmi (unwords [quoted self, windowsSandboxBuilderFlag, "locked-escaped", service, quoted marker, quoted release, quoted progress])
  written <- waitUntilWithin startWaitMicros (Dir.doesFileExist marker)
  logLine ("leftover-id", if written then "appeared" else "did not appear")
  unless written exitFailure

-- | An action that adds a line to the file at the path, each led by the
-- seconds since this was made, so that a process nobody watches says how far
-- it got and when.  A line that cannot be written is an exception: the file
-- then holds what came before it.
progressNote :: FilePath -> IO (String -> IO ())
progressNote path = do
  begun <- getMonotonicTime
  pure $ \text -> do
    now <- getMonotonicTime
    BS.appendFile path (BS8.pack (showFFloat (Just 2) (now - begun) " s: " <> text <> "\n"))

-- | What 'progressNote' wrote to the file at the path, one line after
-- another, or why it could not be read.
describeProgress :: FilePath -> IO Text
describeProgress path = do
  contents <- try (BS.readFile path)
  pure $ case contents of
    Left (failure :: IOException) -> "no progress file read: " <> T.pack (show failure)
    Right bytes -> T.intercalate "; " (T.lines (TE.decodeUtf8Lenient bytes))

-- | Have WMI start the command line given, as a process of this build's
-- account that is outside its job, and write what WMI's start answered, and
-- how many seconds the start took, to the build log.
startThroughWmi :: String -> IO ()
startThroughWmi commandLine = do
  systemRoot <- fromMaybe defaultSystemRoot <$> lookupEnv "SystemRoot"
  let script = "$r = Invoke-CimMethod -ClassName Win32_Process -MethodName Create -Arguments @{CommandLine='" <> T.pack commandLine <> "'}; exit [int]$r.ReturnValue"
      encoded = T.unpack (B64.encode (TE.encodeUtf16LE script))
  begun <- getMonotonicTime
  (code, _, err) <- Proc.readCreateProcessWithExitCode (Proc.proc (powerShell systemRoot) ["-NoProfile", "-NonInteractive", "-EncodedCommand", encoded]) ""
  took <- subtract begun <$> getMonotonicTime
  logLine ("wmi", T.pack (exitNumber code))
  logLine ("wmi-seconds", T.pack (showFFloat (Just 1) took ""))
  unless (code == ExitSuccess) (putStr err)
  where
    exitNumber code = case code of
      ExitSuccess -> "0"
      ExitFailure number -> show number

-- | Give a path a DACL that names this process's user, the service and one
-- other account, each with full control: the Win32 error, or 0.
openedTo :: FilePath -> String -> String -> IO CULong
openedTo path service other = withCWString path $ \wide -> withCWString service $ \wideService -> withCWString other (c_open_to wide wideService)

-- | Make a junction at the first path to the directory the second names,
-- as @mklink \/J@ does, which needs no privilege: 0, or the Win32 error of
-- the step that failed.
plantedJunction :: FilePath -> FilePath -> IO CULong
plantedJunction link target = withCWString link (withCWString target . c_junction)

-- | Give a directory the protected DACL the SDDL describes through a handle
-- opened to it, by the kernel call the service sets a node's list with, so
-- that no entry of the list is passed on to the directory's children.
setKernelDacl :: FilePath -> Text -> IO ()
setKernelDacl path sddl =
  withCWString path $ \wide -> withCWString (T.unpack sddl) (succeeded ("setting the DACL of " <> path <> " through its handle") <=< c_kernel_set_dacl wide)

-- | What the system says of the node at the path, in words, named by the
-- last part of its path: how many names its file has, the file's index
-- on its volume, which every name of the file shares, the file system of
-- the volume, and whether its access list is protected, with its entries,
-- each as its type, flags and mask in hexadecimal and the SID it names.
describeNode :: FilePath -> IO Text
describeNode path = do
  (code, links, index, system) <- withCWString path $ \wide -> alloca $ \linksOut -> alloca $ \indexOut -> allocaArray fileSystemChars $ \systemOut -> do
    answered <- c_file_facts wide linksOut indexOut systemOut (fromIntegral fileSystemChars)
    (,,,) answered <$> peek linksOut <*> peek indexOut <*> peekCWString systemOut
  dacl <- try (DirDacl.entryDacl path)
  owner <- try (DirDacl.entryOwner path)
  pure $
    T.pack (takeFileName path <> ": ")
      <> (if code == 0 then T.pack (show links <> " names, file index 0x" <> showHex index "" <> ", " <> system) else "facts failed with Win32 error " <> T.pack (show code))
      <> ", owned by "
      <> either (\(failure :: IOException) -> "none read: " <> T.pack (show failure)) (fromMaybe "nothing") owner
      <> ", "
      <> case dacl of
        Left (failure :: IOException) -> "no access list read: " <> T.pack (show failure)
        Right Nothing -> "no access list"
        Right (Just found) -> (if DirDacl.daclProtected found then "protected" else "inheriting") <> " " <> T.unwords (map entryText (DirDacl.daclEntries found))
  where
    entryText entry =
      T.pack (showHex (DirDacl.deType entry) "" <> "/" <> showHex (DirDacl.deFlags entry) "" <> "/" <> showHex (DirDacl.deMask entry) "")
        <> maybe "" (" " <>) (DirDacl.deSid entry)

-- | The room the name of a volume's file system is given.
fileSystemChars :: Int
fileSystemChars = 64

-- | Make a hard link at the first path to the file the second names: 0, or
-- the Win32 error of the call, which is @ERROR_ACCESS_DENIED@ where this
-- process may not write the file's attributes.
plantedHardLink :: FilePath -> FilePath -> IO CULong
plantedHardLink link target = withCWString link (withCWString target . c_hard_link)

-- | A word of a command line, quoted whole.
quoted :: String -> String
quoted word = "\"" <> word <> "\""

-- | The room a window station's or desktop's name is given.
objectNameChars :: Int
objectNameChars = 256

-- | A wide string a call writes for LocalFree, or the call's error.
wideResult :: (Ptr CWString -> IO CULong) -> IO Text
wideResult call =
  alloca $ \out -> do
    code <- call out
    if code == 0 then takeWide =<< peek out else pure ("error " <> T.pack (show code))

-- | Start a command line with CreateProcessW's flags, inheriting no
-- handle: the call's error, and the process, for 'waitFor'.
start :: String -> CULong -> IO (CULong, (CULong, Ptr ()))
start command flags =
  withCWString command $ \wide -> alloca $ \pidOut -> alloca $ \processOut -> do
    code <- c_start wide flags pidOut processOut
    pid <- peek pidOut
    process <- peek processOut
    pure (code, (pid, process))

-- | Wait for a process 'start' started, answering its exit code.
waitFor :: (CULong, Ptr ()) -> IO CULong
waitFor (_, process) =
  alloca $ \codeOut -> do
    succeeded "waiting for a process" =<< c_wait process codeOut
    peek codeOut

-- | Start this program as a builder with an operation, not waiting for it,
-- answering its process ID.  Each word is quoted whole, which holds for
-- the program's path, the flag and the paths an operation takes, none
-- holding a quote or ending in a backslash.
startSelf :: [String] -> IO CULong
startSelf operation = do
  self <- getExecutablePath
  (code, (pid, process)) <- start (unwords (map quoted (builderCommand self operation))) 0
  succeeded "starting a process" code
  succeeded "closing a process's handle" =<< c_close_handle process
  pure pid

-- | Write this process's ID and another's to a file, whole.
writePids :: FilePath -> CULong -> IO ()
writePids path other = do
  own <- Proc.getCurrentPid
  writeWhole path (BS8.pack (show own <> " " <> show other))

-- | Write a file whole: it appears by a rename once it holds every byte.
writeWhole :: FilePath -> BS.ByteString -> IO ()
writeWhole path bytes = do
  let partial = path <> ".partial"
  BS.writeFile partial bytes
  Dir.renameFile partial path
