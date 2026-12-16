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
    withLogon,

    -- * Directories with a DACL of their own
    makeDirectory,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, poll, wait, withAsync)
import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (unless, void, when, (<=<))
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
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
import Foreign.C.String (CString, CWString, peekCString, peekCWString, withCWString)
import Foreign.C.Types (CInt (..), CULLong (..), CULong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr, nullPtr, ptrToWordPtr)
import Foreign.Storable (peek, poke)
import GHC.IO.Handle (hDuplicateTo)
import qualified Nix.Builder as Builder
import qualified Nix.Builder.BuildDir as BuildDir
import qualified Nix.Builder.BuildUser as BuildUser
import qualified Nix.Builder.Sandbox as Sandbox
import qualified Nix.Builder.Sandbox.Spawn as Spawn
import Nix.Builder.Settings (MachineDefaults (..), UserPool (..), settingsBuildConfig)
import Nix.Config (NixConfig (..), defaultNixConfig)
import Nix.Daemon.BuildAccounts (passwordFilePath, passwordFromText, renderPasswordFile, slotName, slotNumber, stateDirectory)
import Nix.Derivation (Derivation (..))
import Nix.Logger (Logger, plainLogger)
import Nix.Store (Store (..), canonicalizeMetadata, closeStore, openStore)
import Nix.Store.Access (Sid, createStoreDirectory, sidFromText, sidText)
import Nix.Store.CaseSensitive (processCaseHack)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Path (StoreDir (..), defaultStoreDir, storePathToFilePath, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Substituter (OpeningScope (..))
import qualified NovaCache.Base64 as B64
import Numeric (showHex)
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
  c_slot_logon :: CWString -> CWString -> CWString -> Ptr CWString -> Ptr (Ptr ()) -> Ptr CWString -> Ptr CString -> IO Word32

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
-- whose one member is no build account.  The service's account may not
-- make an account or a group, so the administrator's run makes them all,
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
    scNoSlotsGroup :: !String
  }
  deriving (Show, Read)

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
                                  BS.writeFile (checksConfig root) (TE.encodeUtf8 (T.pack (show (ServiceChecks root helper distrusted bash victim one two administrator privileged clockSetter grouped groupName emptyGroup noSlotsGroup))))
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

-- | A build slot: its account, the account's SID, its primary token,
-- which this process holds and no helper it starts inherits, and the
-- directory its builds start in.
data Slot = Slot
  { slotAccount :: !SlotAccount,
    slotSid :: !Sid,
    slotToken :: !(Ptr ()),
    slotBuildDir :: !FilePath
  }

-- | What every check runs with: the helper, the suite's copy every slot
-- may run as the builder, the directory the runs lay out, the service's
-- SID, Windows' directory, and how many runs have started, which names
-- the files some of them hold.
data Fixture = Fixture
  { fxHelper :: !FilePath,
    fxBuilder :: !FilePath,
    fxRoot :: !FilePath,
    fxService :: !Sid,
    fxSystemRoot :: !FilePath,
    fxRuns :: !(IORef Int)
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
-- grants the service and that slot's account full control, passing both
-- down.
rootSddl, toolsSddl :: Sid -> Text
rootSddl service = "D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FA;;;" <> sidText service <> ")(A;;0x1200a9;;;BU)"
toolsSddl service = "D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FA;;;" <> sidText service <> ")(A;OICI;0x1200a9;;;BU)"

slotSddl :: Sid -> Sid -> Text
slotSddl service sid = "D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FA;;;" <> sidText service <> ")(A;OICI;FA;;;" <> sidText sid <> ")"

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
      fixture = Fixture (scHelper checks) builder root service systemRoot runs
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
  withLogon account $ \(sid, token) -> do
    let buildDir = fxRoot fixture </> T.unpack (saName account)
    makeDirectory buildDir (slotSddl (fxService fixture) sid)
    use (Slot account sid token buildDir)

-- | Run an action with a slot's account logged on as the service logs it
-- on for a build, given its SID and its token, which is closed after it.
withLogon :: SlotAccount -> ((Sid, Ptr ()) -> IO a) -> IO a
withLogon account = bracket (logOn account) (void . c_close_handle . snd)

logOn :: SlotAccount -> IO (Sid, Ptr ())
logOn account =
  withCWString (T.unpack (saName account)) $ \wideName -> withCWString (T.unpack (saPassword account)) $ \widePassword -> withBuildersGroupSid $ \wideGroup ->
    alloca $ \sidOut -> alloca $ \tokenOut -> alloca $ \whyOut -> alloca $ \failedOut -> do
      poke whyOut nullPtr
      poke failedOut nullPtr
      code <- c_slot_logon wideName widePassword wideGroup sidOut tokenOut whyOut failedOut
      unless (code == 0) $ do
        failed <- peek failedOut
        named <- if failed == nullPtr then pure "nn_slot_logon" else peekCString failed
        whyText <- peek whyOut
        why <- if whyText == nullPtr then pure "" else (\what -> " (" <> T.unpack what <> ")") <$> takeWide whyText
        ioError (userError (named <> why <> " for " <> T.unpack (saName account) <> " failed with Win32 error " <> show code))
      sidString <- takeWide =<< peek sidOut
      token <- peek tokenOut
      case sidFromText sidString of
        Just sid -> pure (sid, token)
        Nothing -> c_close_handle token *> ioError (userError ("not a SID: " <> T.unpack sidString))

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
        again <- withLogon (slotAccount one) $ \(_, token) -> runBuilderHanding fixture one (duplicating token) id ["identity"]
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
      runTestM "a process a build starts through WMI runs outside its job, the service may end every process of the slot's, and the build ends with them, its log with it" $ do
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
                ranAs ExitSuccess run
                  `andThen` assertEqual "WMI's start" (Just "0") (logged "wmi" run)
                  `andThen` assertEqual "outside the job, holding the build log" (0, 0) (inJob, held)
                  `andThen` assertEqual ("the slot's processes, each its program, ending it, waiting on it: " <> reach) True (all endable (T.splitOn ";" reach))
                  `andThen` assertEqual "running once the build ended" 0 running
            (Nothing, _) -> pure (Fail ("the build, or its log, had not ended within the wait; the slot's processes " <> reach))
            (Just run, Nothing) -> pure (Fail ("the process started through WMI wrote nothing, appeared " <> T.pack (show appeared) <> "; log " <> TE.decodeUtf8Lenient (runLog run))),
      runTestM "a process left running as a slot's account ends when the slot's next build starts" $ do
        pid <- startAs (slotToken two) (unwords (map quoted (builderCommand (fxBuilder fixture) ["wait"])))
        before <- c_process_running pid
        run <- runBuilder fixture two id ["echo", "0"]
        after <- c_process_running pid
        pure (assertEqual "running before the build" 1 before `andThen` ranAs ExitSuccess run `andThen` assertEqual "running after it" 0 after),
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
      service = sidText (fxService fixture)
      sidOf slot = sidText (slotSid slot)
      -- Each entry of a DACL as DirDacl reads it, the SIDs given as text.
      allowing flags rights sid = DirDacl.DaclEntry 0 flags rights (Just sid)
      itself = 0x0
      -- OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE.
      passedDown = 0x3
      -- INHERITED_ACE.
      inheritedFlag = 0x10
      carries label protected expected path = do
        dacl <- try (DirDacl.entryDacl path)
        pure $ case dacl of
          Left (failure :: IOException) -> Fail (label <> ": " <> T.pack (show failure))
          Right found -> assertEqual label (Just (DirDacl.Dacl protected (sort expected))) (fmap (\reading -> reading {DirDacl.daclEntries = sort (DirDacl.daclEntries reading)}) found)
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
          -- A directory's entries are passed down; a file's carry no
          -- inheritance flags.
          let valid flags =
                [ allowing flags fileAllAccess service,
                  allowing flags fileAllAccess localSystemSid,
                  allowing flags fileAllAccess administratorsSid,
                  allowing flags readAndExecute usersSid,
                  allowing flags readAndExecute (sidText builders),
                  allowing flags readControl ownerRightsSid
                ]
          outputDacl <- carries "the output's DACL" True (valid passedDown) output
          fileDacl <- carries "its file's DACL" True (valid itself) file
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
          pure (assertEqual "the build's steps" (replicate 4 (Just 0)) (map attempt steps) `andThen` outcome)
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
    alloca $ \sidOut -> alloca $ \tokenOut -> alloca $ \whyOut -> alloca $ \failedOut -> do
      code <- c_slot_logon wideName widePassword wideGroup sidOut tokenOut whyOut failedOut
      when (code == 0) $ do
        void (takeWide =<< peek sidOut)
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
            Right (BuildUser.SlotToken token) -> do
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
        runTestM "a failed build's directory is closed to every other account while the build runs and stays closed when it is kept, as is what it made" $ do
          let path = output 'n'
              dir = BuildDir.buildDirFor storeDir path
              held = dir </> "held"
              release = dir </> "release"
              service = sidText (fxService fixture)
              -- The accounts a node's DACL names.
              grantees node = do
                dacl <- try (DirDacl.entryDacl node)
                pure $ case dacl of
                  Left (failure :: IOException) -> Left (T.pack (show failure))
                  Right found -> Right (Set.fromList (mapMaybe DirDacl.deSid (maybe [] DirDacl.daclEntries found)))
              -- The service and one slot, on the directory and on a file made
              -- in it, which no other account is named on.
              closed during = case during of
                [Right onDir, Right onFile] -> onDir == onFile && Set.delete service onDir `elem` map Set.singleton slotSids
                _ -> False
              keeping = withHelper (\config -> config {ncKeepFailed = True})
          withAsync (built keeping (derivationRunning ["fail-after", held, release] path)) $ \build -> do
            started <- waitUntil (Dir.doesFileExist held)
            during <- traverse grantees [dir, held]
            BS.writeFile release ""
            result <- timeout startWaitMicros (wait build)
            after <- traverse grantees [dir, held]
            kept <- Dir.doesDirectoryExist dir
            pure $
              assertEqual "the build held its directory" True started
                `andThen` assertEqual ("the service and one slot alone are named while the build runs, which read " <> T.pack (show during)) True (closed during)
                `andThen` assertEqual "the build failed" True (case result of Just (Builder.BuildFailure _ _) -> True; _ -> False)
                `andThen` assertEqual "its directory is kept" True kept
                `andThen` assertEqual ("the service and one slot alone are named once it is kept, which read " <> T.pack (show after)) True (closed after)
      ]
  removed <- try (Dir.removePathForcibly base)
  either (\err -> putStrLn ("  removing " <> base <> ": " <> show (err :: IOException))) pure removed
  pure results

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
  ["remove-tree", path] -> do
    removed <- try (Dir.removePathForcibly path)
    logLine ("result", either (\(failure :: IOException) -> T.pack (show failure)) (const "0") removed)
  ["delete", path] -> attemptOn path c_delete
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
    -- A line of a name and a value, the value's spaces made dashes so
    -- that it stays one word.
    field name value = name <> " " <> TE.encodeUtf8 (T.replace " " "-" value)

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
  systemRoot <- fromMaybe defaultSystemRoot <$> lookupEnv "SystemRoot"
  let escaped = unwords [quoted self, windowsSandboxBuilderFlag, "escaped", quoted marker, show builderPid, show value]
      script = "$r = Invoke-CimMethod -ClassName Win32_Process -MethodName Create -Arguments @{CommandLine='" <> T.pack escaped <> "'}; exit [int]$r.ReturnValue"
      encoded = T.unpack (B64.encode (TE.encodeUtf16LE script))
  (code, _, err) <- Proc.readCreateProcessWithExitCode (Proc.proc (powerShell systemRoot) ["-NoProfile", "-NonInteractive", "-EncodedCommand", encoded]) ""
  logLine ("wmi", T.pack (exitNumber code))
  unless (code == ExitSuccess) (putStr err)
  written <- waitUntilWithin startWaitMicros (Dir.doesFileExist marker)
  released <- waitUntilWithin startWaitMicros (Dir.doesFileExist release)
  unless (written && released) exitFailure
  where
    exitNumber code = case code of
      ExitSuccess -> "0"
      ExitFailure number -> show number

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
