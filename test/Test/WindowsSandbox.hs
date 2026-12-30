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
-- them and with the batch logon right, the group of the fixed-output
-- builds' accounts with two of its own, an account in neither group, the
-- filters that keep the first group off the network, a listener on the
-- loopback address, an administrator that is in no such group, and a test
-- service that runs as its virtual account with those privileges; checks
-- what an install gives a store's directory ('storeDirectoryChecks'); lays
-- out a directory that
-- only the service, SYSTEM and administrators may use, and writes there
-- what the checks are given, the accounts' passwords among it; starts the
-- service, waits for it to stop, answering its requests to take the
-- filters out of the engine and put them back, and prints the checks'
-- log.  It removes the service and the accounts, each one's rights first,
-- and the filters, however the checks end.  The service
-- ('windowsSandboxService') runs the checks as a process of its own
-- ('windowsSandboxAccounts'), which logs each slot on as the service that
-- runs builds does ('Nix.Builder.BuildUser'), hands its token to the
-- helper by duplication, and runs the helper over the plans
-- 'Sandbox.renderWindowsPlan' writes, with the suite itself as the
-- builder ('windowsSandboxBuilder'); and builds a derivation through
-- "Nix.Builder" as the service does, in a slot of the pool its derivation's
-- kind names.  The suite's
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
    withPlainLogon,

    -- * Directories with a DACL of their own
    makeDirectory,

    -- * The privileges this process holds
    PrivilegeState (..),
    walkPrivilegeStates,
    withPrivilegeStates,
  )
where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (cancel, poll, wait, waitCatch, withAsync)
import Control.Exception (AsyncException (ThreadKilled), ErrorCall (..), IOException, SomeException, bracket, bracket_, finally, mask_, onException, throwIO, try)
import Control.Monad (filterM, join, unless, void, when, (<=<))
import Data.Bits (complement, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (chr, isDigit, ord, toLower)
import Data.Either (isLeft, isRight)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, intercalate, isPrefixOf, sort, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word64, Word8)
import qualified DirDacl
import Foreign.C.Error (Errno (..), eINVAL)
import Foreign.C.String (CString, CWString, peekCString, peekCWString, withCString, withCWString)
import Foreign.C.Types (CInt (..), CULLong (..), CULong (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, nullPtr, ptrToWordPtr)
import Foreign.Storable (peek, poke)
import GHC.Clock (getMonotonicTime)
import GHC.IO.Handle (hDuplicateTo)
import qualified Nix.Builder as Builder
import qualified Nix.Builder.BuildDir as BuildDir
import qualified Nix.Builder.BuildUser as BuildUser
import Nix.Builder.LogonSession (LogonSession (..), logonSessionEndSeconds, sessionText)
import Nix.Builder.Quarantine (quarantineFileName, slotSetAside)
import qualified Nix.Builder.Sandbox as Sandbox
import qualified Nix.Builder.Sandbox.Spawn as Spawn
import Nix.Builder.Settings (MachineDefaults (..), UserPool (..), settingsBuildConfig)
import qualified Nix.Builder.SlotWait as SlotWait
import Nix.Builder.Timeout (BuildTimeouts (..), TimedOut (..), noTimeouts)
import Nix.Config (NixConfig (..), defaultNixConfig)
import Nix.Daemon.BuildAccounts (AccountPool (..), parseSlotName, passwordFilePath, passwordFromText, renderPasswordFile, slotName, stateDirectory)
import qualified Nix.Daemon.BuildAccounts as Accounts (Slot (..))
import qualified Nix.Daemon.LocalStore as LocalStore
import Nix.Daemon.NetworkRule (addRule, afdPrincipals, emptyRule, networkRuleRefusal, presentParts, removeRule, ruleAddition, surveyRule)
import qualified Nix.Daemon.Ops as Ops
import qualified Nix.Daemon.Protocol as Proto
import Nix.Derivation (Derivation (..), DerivationOutput (..), Platform (OtherPlatform))
import qualified Nix.Hash as Hash
import Nix.Logger (Level (..), Logger, plainLogger)
import Nix.Store (Store (..), canonicalizeMetadata, closeStore, createStagingDirectory, isValid, openStore, replaceWithPrivateCopy, rewriteStoreHashes)
import Nix.Store.Access (DirAccess (..), Sid, SlotIdentity (..), appContainerSid, createDirectoryWith, createStoreDirectory, fixedOutputGroupName, handBackStoreDirectory, internetClientCapability, readStoreDirectory, registryReadCapability, resetStoreDirectory, sidFromText, sidText, storeCapability, storeDirectorySecurity, storeSlotsRefusal, withWalkPrivileges)
import Nix.Store.CaseSensitive (processCaseHack, trySetCaseSensitiveDir, volumeCaseHack)
import Nix.Store.DB (PathInfo (..), metaDirName, queryPathInfo)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Metadata (OutputOwner (..), canonicalizeOutput, ownedByAnother, readOnlyPermissions, writableByOthers)
import Nix.Store.Optimise (fileNames)
import Nix.Store.Path (StoreDir (..), defaultStoreDir, storePathToFilePath, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Store.Tree (clearTree, clearTreeTo, emptyLeftover, emptyLeftoverWith, openKeptTree, placeFile, removeTree, writeNewFile)
import Nix.Store.TreeWalk (heldNodeWaitSeconds, heldOpenError, heldOpenStatus, isHeldOpenError)
import Nix.Substituter (OpeningScope (..))
import qualified NovaCache.Base64 as B64
import qualified NovaCache.Hash as CHash
import Numeric (showFFloat, showHex)
import qualified System.Directory as Dir
import System.Environment (getExecutablePath, lookupEnv, setEnv)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.FilePath (dropTrailingPathSeparator, takeDirectory, takeDrive, takeFileName, (</>))
import System.IO (BufferMode (..), Handle, IOMode (..), hClose, hFlush, hSetBuffering, stderr, stdout, withBinaryFile)
import System.IO.Error (ioeGetFileName)
import qualified System.Info as SI
import qualified System.Process as Proc
import System.Timeout (timeout)
import Test.Builder (processWaitMicros, sandboxHelperVar, startWaitMicros, waitUntil, waitUntilWithin)
import Test.Devices (testDevicesElevatedIO, withDeviceAccess)
import Test.Harness (TestResult (..), andThen, assertEqual, bytesText, canonicalAs, giveSlotsBack, mkTestBuildDrv, runTest, runTestM, testDrvPath, testLogger, textLogger)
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
  c_restrict_process :: CWString -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_container_report"
  c_container_report :: CWString -> CULong -> IO CULong

-- Safe, as looking up an account's name may ask a domain controller.
foreign import ccall safe "nova_test_account_name"
  c_account_name :: IO CULong

foreign import ccall unsafe "nova_test_container_verdict"
  c_container_verdict :: CWString -> Ptr CULong -> IO CULong

-- Safe, as it makes and removes a container's profile and starts a process.
foreign import ccall safe "nova_test_started_container_verdicts"
  c_started_container_verdicts :: CWString -> CWString -> CInt -> Ptr CULong -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_attributes_verdict"
  c_attributes_verdict :: CULong -> CULong -> CULLong -> CInt -> Ptr CInt -> Ptr CInt -> IO CULong

foreign import ccall unsafe "nova_test_user_object_entries"
  c_user_object_entries :: CInt -> CWString -> CULong -> IO CULong

-- Safe, as the logons, the password change and the NTLM exchange ask the
-- system's services.
foreign import ccall safe "nova_test_lockout"
  c_lockout :: CWString -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_event_make"
  c_event_make :: CWString -> Ptr (Ptr ()) -> IO CULong

foreign import ccall unsafe "nova_test_event_make_open"
  c_event_make_open :: CWString -> Ptr (Ptr ()) -> IO CULong

foreign import ccall unsafe "nova_test_event_open"
  c_event_open :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_logon_medium"
  c_logon_medium :: CWString -> CWString -> Ptr (Ptr ()) -> IO CULong

foreign import ccall unsafe "nova_test_new_credentials"
  c_new_credentials :: Ptr () -> CWString -> Ptr (Ptr ()) -> Ptr Word64 -> IO CULong

foreign import ccall unsafe "nova_test_open_process_for"
  c_open_process_for :: CULong -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_parent_pid"
  c_parent_pid :: Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_token_report"
  c_token_report :: CWString -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_pipe_make"
  c_pipe_make :: CWString -> CWString -> Ptr (Ptr ()) -> IO CULong

-- Safe, as the Secondary Logon service answers it.
foreign import ccall safe "nova_test_secondary_logon"
  c_secondary_logon :: CWString -> Ptr CULong -> IO CULong

-- Safe, as the WMI service answers it.
foreign import ccall safe "nova_test_wbem_connect"
  c_wbem_connect :: IO Word32

foreign import ccall unsafe "nova_test_account_remove"
  c_account_remove :: CWString -> Ptr CString -> IO CULong

-- What a build account can reach (test/cbits/nn_test_network_windows.c).
-- Safe, as each waits on the network until it has an answer.
foreign import ccall safe "nova_test_net_tcp"
  c_net_tcp :: CString -> CString -> Ptr CULong -> IO CULong

foreign import ccall safe "nova_test_net_udp"
  c_net_udp :: CString -> CString -> Ptr CULong -> IO CULong

foreign import ccall safe "nova_test_net_own"
  c_net_own :: CInt -> Ptr CULong -> IO CULong

foreign import ccall safe "nova_test_net_accepts"
  c_net_accepts :: Ptr () -> Ptr CULong -> IO CULong

foreign import ccall safe "nova_test_net_datagram"
  c_net_datagram :: CInt -> Ptr CULong -> IO CULong

foreign import ccall safe "nova_test_net_echo"
  c_net_echo :: CString -> Ptr CULong -> IO CULong

foreign import ccall safe "nova_test_net_change"
  c_net_change :: CInt -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_net_listen"
  c_net_listen :: Ptr CULong -> Ptr (Ptr ()) -> IO CULong

foreign import ccall unsafe "nova_test_net_listen6"
  c_net_listen6 :: Ptr CULong -> Ptr (Ptr ()) -> IO CULong

foreign import ccall safe "nova_test_net_resolve"
  c_net_resolve :: CString -> Ptr CULong -> IO CULong

foreign import ccall safe "nova_test_net_impersonating"
  c_net_impersonating :: CInt -> CInt -> CString -> CString -> Ptr CULong -> IO CULong

foreign import ccall safe "nova_test_net_restricted"
  c_net_restricted :: CWString -> CWString -> Ptr CULong -> IO CULong

foreign import ccall safe "nova_test_net_container"
  c_net_container :: CWString -> CInt -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_net_listen_close"
  c_net_listen_close :: Ptr () -> IO CULong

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
  c_slot_logon :: CWString -> CWString -> CWString -> CWString -> CWString -> Ptr CWString -> Ptr CWString -> Ptr Word64 -> Ptr (Ptr ()) -> Ptr (Ptr ()) -> Ptr CWString -> Ptr CString -> IO Word32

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

foreign import ccall unsafe "nova_test_label_low"
  c_label_low :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_label_children_only"
  c_label_children_only :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_start_as"
  c_start_as :: Ptr () -> CWString -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_start_as_process_of"
  c_start_as_process_of :: CULong -> CWString -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_open_for_writing"
  c_open_for_writing :: CWString -> Ptr (Ptr ()) -> IO CULong

foreign import ccall unsafe "nova_test_write_through"
  c_write_through :: Ptr () -> CString -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_reparse_tag"
  c_reparse_tag :: CWString -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_node_attributes"
  c_node_attributes :: CWString -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_process_running"
  c_process_running :: CULong -> IO CInt

foreign import ccall unsafe "nova_test_token_user"
  c_token_user :: Ptr CWString -> IO CULong

foreign import ccall unsafe "nova_test_user_object_name"
  c_user_object_name :: CInt -> CWString -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_logon_id"
  c_logon_id :: Ptr CULong -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_open_station"
  c_open_station :: CWString -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_create_desktop"
  c_create_desktop :: IO CULong

foreign import ccall unsafe "nova_test_station_dacl"
  c_station_dacl :: CWString -> Ptr CWString -> IO CULong

foreign import ccall unsafe "nova_test_process_privileges"
  c_process_privileges :: CULong -> Ptr CULLong -> Ptr CInt -> Ptr CInt -> IO CULong

foreign import ccall unsafe "nova_test_own_privilege_state"
  c_own_privilege_state :: CWString -> IO CInt

foreign import ccall unsafe "nova_test_set_own_privilege"
  c_set_own_privilege :: CWString -> CInt -> IO CULong

foreign import ccall unsafe "nova_test_start_privilege_luids"
  c_start_privilege_luids :: Ptr CULLong -> Ptr CULLong -> IO CULong

foreign import ccall unsafe "nova_test_own_privileges"
  c_own_privileges :: CULLong -> CULLong -> Ptr CInt -> Ptr CInt -> IO CULong

foreign import ccall unsafe "nova_test_account_processes"
  c_account_processes :: CWString -> CWString -> CULong -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_console_host"
  c_console_host :: Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_attach_console"
  c_attach_console :: CULong -> IO CULong

foreign import ccall unsafe "nova_test_descendant_privileges"
  c_descendant_privileges :: CWString -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_process_directory"
  c_process_directory :: CULong -> CWString -> CULong -> IO CULong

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

foreign import ccall unsafe "nova_test_null_device"
  c_null_device :: CULong -> Ptr CULong -> Ptr CULong -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_final_path"
  c_final_path :: CWString -> CWString -> CULong -> IO CULong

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

foreign import ccall unsafe "nova_test_label_entries"
  c_label_entries :: CWString -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_node_delete_plain"
  c_node_delete_plain :: CWString -> CULong -> IO CULong

-- Safe, as the call waits on the holder of an oplock.
foreign import ccall safe "nova_test_node_move_deleting"
  c_node_move_deleting :: CWString -> CWString -> CWString -> IO CULong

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

-- | @GENERIC_READ@ and @GENERIC_WRITE@ (winnt.h).
genericRead, genericWrite :: CULong
genericRead = 0x80000000
genericWrite = 0x40000000

-- | @MAXIMUM_ALLOWED@ (winnt.h): the access an object's list grants the
-- caller, whatever it is.
maximumAllowed :: CULong
maximumAllowed = 0x02000000

-- | The rights to a process that make a new process in it or copy a handle
-- into it (@PROCESS_CREATE_PROCESS@ and @PROCESS_DUP_HANDLE@, winnt.h), which
-- either would let a build act as the process it opens.
processCreateProcess, processDupHandle :: CULong
processCreateProcess = 0x0080
processDupHandle = 0x0040

-- | The integrity level a slot's token is lowered to
-- (@SECURITY_MANDATORY_LOW_RID@, winnt.h), and the access mask that grants
-- OWNER RIGHTS only the right to read an object's own access list
-- (@READ_CONTROL@).
lowIntegrityRid, readControlMask :: Int
lowIntegrityRid = 4096
readControlMask = 0x20000

-- | @CREATE_BREAKAWAY_FROM_JOB@ and @CREATE_NEW_CONSOLE@ (winbase.h).
breakawayFromJob, createNewConsole :: CULong
breakawayFromJob = 0x01000000
createNewConsole = 0x10

-- | @ERROR_ACCESS_DENIED@ (winerror.h).
accessDenied :: CULong
accessDenied = 5

-- | @ERROR_INVALID_HANDLE@ (winerror.h), which attaching to the console of a
-- process that has none answers.
invalidHandle :: CULong
invalidHandle = 6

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
-- a build account's does not, and one whose token lacks the group of the
-- pool the logon is for.
ownAccountRefusal, administratorRefusal, privilegedRefusal, groupRefusal, lacksGroupRefusal :: Word32
ownAccountRefusal = 0x20000001
administratorRefusal = 0x20000002
privilegedRefusal = 0x20000003
groupRefusal = 0x20000005
lacksGroupRefusal = 0x20000009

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
      plan = Sandbox.WindowsPlan (pathBytes scratch) unreachedToken system (commandLineOf command) Nothing Nothing []
      runPlan rendered = fst <$> capturingBuildLog (\logger -> Spawn.runHelper logger noTimeouts helper rendered scratch command)
  sequence
    [ runTestM "without the privileges that start a build as another account, the probe fails at enabling them, as a run does" $ do
        (code, out, _) <- Proc.readCreateProcessWithExitCode ((Proc.proc helper ["probe"]) {Proc.env = Just []}) ""
        run <- runPlan (Sandbox.renderWindowsPlan plan)
        pure $
          assertEqual "probe" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.ProbePrivileges notAllAssigned Nothing))) (code, Sandbox.parseStatus Sandbox.probeStageName (BS8.pack out))
            `andThen` assertEqual "run" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.WindowsStagePrivileges notAllAssigned Nothing))) (Spawn.hrExit run, windowsRecord (Spawn.hrStatus run)),
      runTestM "a plan the helper refuses is reported as the plan's" $ do
        run <- runPlan (Sandbox.renderWindowsPlan plan {Sandbox.windowsPlanMemoryCap = Just 0})
        pure (assertEqual "run" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.WindowsStagePlan einval Nothing))) (Spawn.hrExit run, windowsRecord (Spawn.hrStatus run))),
      -- The check of a builder's token reads the list of security attributes
      -- a token gives, which no test can make a token give: buffers laid out
      -- as that list is stand in for it.  Only the first layout is read, a
      -- buffer whose array of attributes leads outside it is not read, and
      -- an attribute that is disabled, whose first value is 0, or whose name
      -- or values lead outside the buffer is not the one that marks a less
      -- privileged container.
      runTestM "the check of a builder's token reads a token's security attributes of the first layout only, and reads an attribute that is disabled, whose first value is 0, or whose name or values lead outside the buffer as no mark of a less privileged container" $ do
        let verdictFor version flags value fault = alloca $ \readOut -> alloca $ \markedOut -> do
              answered <- c_attributes_verdict version flags value (fromIntegral (fromEnum fault)) readOut markedOut
              (,,) answered <$> peek readOut <*> peek markedOut
            intact = verdictFor attributesFirstVersion 0 1
        enabled <- intact NoFault
        later <- verdictFor (attributesFirstVersion + 1) 0 1 NoFault
        unversioned <- verdictFor 0 0 1 NoFault
        disabled <- verdictFor attributesFirstVersion attributeDisabled 1 NoFault
        zeroValue <- verdictFor attributesFirstVersion 0 0 NoFault
        arrayOutside <- intact ArrayOutside
        nameOutside <- intact NameOutside
        valuesOutside <- intact ValuesOutside
        noAttributes <- intact NoAttributes
        truncated <- intact Truncated
        pure $
          assertEqual "the first layout, enabled and set: read, and the mark" (0, 1, 1) enabled
            `andThen` assertEqual "a later layout: not read" (0, 0, 0) later
            `andThen` assertEqual "no version: not read" (0, 0, 0) unversioned
            `andThen` assertEqual "disabled: read, and no mark" (0, 1, 0) disabled
            `andThen` assertEqual "a first value of 0: read, and no mark" (0, 1, 0) zeroValue
            `andThen` assertEqual "the array of attributes outside the buffer: not read" (0, 0, 0) arrayOutside
            `andThen` assertEqual "the attribute's name outside the buffer: read, and no mark" (0, 1, 0) nameOutside
            `andThen` assertEqual "the attribute's values outside the buffer: read, and no mark" (0, 1, 0) valuesOutside
            `andThen` assertEqual "a count of no attributes: read, and no mark" (0, 1, 0) noAttributes
            `andThen` assertEqual "a buffer too small for the header: not read" (0, 0, 0) truncated
    ]

-- | What is wrong with a buffer laid out as a token's security attributes,
-- which 'c_attributes_verdict' makes, in the order @enum attribute_fault@ of
-- test\/cbits\/nn_test_sandbox_windows.c numbers them.
data AttributeFault
  = -- | Nothing.
    NoFault
  | -- | The array of attributes leads outside the buffer.
    ArrayOutside
  | -- | The attribute's name leads outside the buffer.
    NameOutside
  | -- | The attribute's values lead outside the buffer.
    ValuesOutside
  | -- | The count of attributes is 0.
    NoAttributes
  | -- | The buffer is smaller than the header.
    Truncated
  deriving (Enum)

-- | The version of the layout of a token's security attributes that the
-- check of a builder's token reads, and the flag that marks an attribute
-- disabled (@CLAIM_SECURITY_ATTRIBUTES_INFORMATION_VERSION_V1@ and
-- @CLAIM_SECURITY_ATTRIBUTE_DISABLED@).
attributesFirstVersion, attributeDisabled :: CULong
attributesFirstVersion = 1
attributeDisabled = 0x10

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
-- directory, that an account other than the trusted ones owns; MSYS2's bash
-- and a MinGW gcc; the runner's user; the two slots' accounts; an
-- administrator that is in no group of build accounts; an account in none
-- that holds a privilege a standard user does not and one that raises the
-- integrity level of its logon; an account in none that holds none and is
-- in a local group of its own, with that group's name; a local group with
-- no member; and a local group whose one member is no build account; and a
-- directory of symbolic links and what they lead to.  The service's account may not make an account, a
-- group or a symbolic link, so the administrator's run makes them all,
-- and puts in the build accounts' group an account that is no slot's,
-- which no password file names.  It makes the group of the fixed-output
-- builds' accounts too, with two accounts in it, and the filters that keep
-- the build accounts' group off the network, which the service reads and
-- may not change; and it holds a listener on the loopback address, over
-- IPv4 and over IPv6 where the machine has it, whose ports it gives, for
-- the builds to try, and a file that every account may read through a
-- network share of the machine, whose path it gives.  It writes this in that
-- directory, where the service, SYSTEM and administrators alone may read
-- it.
data ServiceChecks = ServiceChecks
  { scRoot :: !FilePath,
    scHelper :: !FilePath,
    scDistrusted :: !FilePath,
    scBash :: !FilePath,
    scGcc :: !FilePath,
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
    scSymlinks :: !SymbolicLinks,
    scFixedOutputOne :: !SlotAccount,
    scFixedOutputTwo :: !SlotAccount,
    scListenerPort :: !CULong,
    scListenerPort6 :: !CULong,
    scSharePath :: !String,
    scUnpooled :: !SlotAccount,
    scSystemOrdinary :: !SlotAccount,
    scSystemFixedOutput :: !SlotAccount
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
-- runner's user owns, MSYS2's bash, a MinGW gcc, and the runner's user
-- ('Victim').
windowsSandboxInstallFlag :: String
windowsSandboxInstallFlag = "--windows-sandbox-install"

-- | Make the slot accounts of both pools, the filters that keep the first
-- pool's group off the network and the test service, run the checks
-- through the service, print their log, and remove the service, the
-- filters and the accounts however the checks end; exit 0 only when every
-- check passed.
windowsSandboxInstall :: [String] -> IO ()
windowsSandboxInstall args = case args of
  [parent, helper, distrusted, bash, gcc, sid, profile, temp, appData, pidText, onlyFile, profileFile]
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
            withGroup fixedOutputGroupName $
              withAccount (slotName (Accounts.Slot OrdinaryPool firstSlot)) $ \one ->
                withAccount (slotName (Accounts.Slot OrdinaryPool secondSlot)) $ \two ->
                  withAccountIn fixedOutputGroupName (slotName (Accounts.Slot FixedOutputPool firstSlot)) $ \fixedOne ->
                    withAccountIn fixedOutputGroupName (slotName (Accounts.Slot FixedOutputPool secondSlot)) $ \fixedTwo ->
                      withAdministrator (accountPrefix <> tag <> "x") $ \administrator ->
                        withPrivileged raisingPrivilege (accountPrefix <> tag <> "p") $ \privileged ->
                          withPrivileged plainPrivilege (accountPrefix <> tag <> "c") $ \clockSetter ->
                            withGrouped (accountPrefix <> tag <> "g") groupName $ \grouped ->
                              withAccount (accountPrefix <> tag <> "s") $ \_ ->
                                withUnpooledAccount (accountPrefix <> tag <> "u") $ \unpooled ->
                                  withAccount (accountPrefix <> tag <> "m") $ \systemOrdinary ->
                                    withAccountIn fixedOutputGroupName (accountPrefix <> tag <> "o") $ \systemFixedOutput ->
                                      withGroup emptyGroup $
                                        withGrouped (accountPrefix <> tag <> "n") noSlotsGroup $ \_ ->
                                          withLoopbackListener $ \port ->
                                            withLoopbackListener6 $ \port6 ->
                                              withSmbShare tag $ \share ->
                                                withService service command $ \serviceSid ->
                                                  withNetworkRule serviceSid $
                                                    withChecksRoot root serviceSid $ do
                                                      links <- makeSymbolicLinks (root </> "symbolic-links")
                                                      BS.writeFile (checksConfig root) (TE.encodeUtf8 (T.pack (show (ServiceChecks root helper distrusted bash gcc victim one two administrator privileged clockSetter grouped groupName emptyGroup noSlotsGroup links fixedOne fixedTwo port port6 share unpooled systemOrdinary systemFixedOutput))))
                                                      group <- groupSidNamed buildersGroupName
                                                      storeResets <- storeDirectoryChecks tag
                                                      walked <- walkPrivilegeChecks
                                                      devicesChanged <- testDevicesElevatedIO
                                                      -- The access a container needs to the devices is given the
                                                      -- way the service nova-nix-devices gives it, since nothing
                                                      -- registers that service here, and the lists are put back.
                                                      served <- withDeviceAccess (withAsync (answerRequests root group serviceSid) (const (runChecks service (checksLog root))))
                                                      pure (if and (storeResets <> walked <> devicesChanged) then served else ExitFailure 1)
        exitWith code
  _ -> do
    putStrLn ("usage: " <> windowsSandboxInstallFlag <> " PARENT HELPER DISTRUSTED-HELPER BASH GCC SID PROFILE TEMP APPDATA PID USER-ONLY-FILE PROFILE-FILE")
    exitFailure

-- | Run an action with a slot's account made for it, with the batch
-- logon right and a member of the build accounts' group, and removed
-- after it, its right first, however the action ends, a failure to make
-- it included.
withAccount :: Text -> (SlotAccount -> IO a) -> IO a
withAccount = withAccountIn buildersGroupName

-- | 'withAccount' with the account made a member of the group named, which
-- the checks made: a pool's.
withAccountIn :: String -> Text -> (SlotAccount -> IO a) -> IO a
withAccountIn group name use = (makeAccount name >>= joined >>= use) `finally` removeAccount name
  where
    joined account = do
      withCWString group $ \wideGroup ->
        withCWString (T.unpack name) (succeeded ("adding " <> T.unpack name <> " to the group " <> group) <=< c_group_add wideGroup)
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

-- | Run an action given an account that is in neither pool's group, which
-- is no slot's, and remove it after, however the action ends.
withUnpooledAccount :: Text -> (SlotAccount -> IO a) -> IO a
withUnpooledAccount name use = (makeAccount name >>= use) `finally` removeAccount name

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

-- | Run an action with the filters that keep the build accounts' group off
-- the network in the filtering engine, as the install adds them, readable
-- by the account with this SID, which is the test service's, and taken out
-- again after it however it ends.  A build that is not fixed-output is
-- refused a slot without them.
withNetworkRule :: Sid -> IO a -> IO a
withNetworkRule reader action = do
  group <- buildersGroupSid
  principals <- afdPrincipals >>= either (ioError . userError . T.unpack) pure
  bracket (addRule group (ruleAddition principals emptyRule) reader) removeRule (const action)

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

-- | Run an action given the SID of a pool's group as the logon call takes
-- it, the string form.
withGroupSid :: String -> (CWString -> IO a) -> IO a
withGroupSid name use = do
  group <- groupSidNamed name
  withCWString (T.unpack (sidText group)) use

-- | The SID of the build accounts' group, which the administrator's run
-- made.
buildersGroupSid :: IO Sid
buildersGroupSid = groupSidNamed buildersGroupName

-- | The SID of a local group the administrator's run made.
groupSidNamed :: String -> IO Sid
groupSidNamed name = do
  text <- withCWString name $ \wide -> wideResult (c_account_sid wide)
  maybe (ioError (userError ("the group " <> name <> " has no SID: " <> T.unpack text))) pure (sidFromText text)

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
          -- The daemon's first act as a service, which the checks are run
          -- under.
          BuildUser.disableServicePrivileges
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
    -- | The token the helper is handed: the logon's, or its container's.
    slotToken :: !(Ptr ()),
    -- | The SID of the container the slot's builds run in, where they run
    -- in one.
    slotContainer :: !(Maybe Sid),
    slotBuildDir :: !FilePath
  }

-- | A slot's account and its SID, with no logon of the test's own open.
data Bare = Bare
  { bareAccount :: !SlotAccount,
    bareSid :: !Sid
  }

-- | A slot's account and its SID, made known by a logon that is closed again.
bareOf :: SlotAccount -> IO Bare
bareOf = bareOfIn buildersGroupName

-- | 'bareOf' for an account of the pool whose group is named.
bareOfIn :: String -> SlotAccount -> IO Bare
bareOfIn group account = withLogonIn group account (pure . Bare account . loggedAccount)

-- | Start a command line as a slot's account outside any job, in a logon
-- that is closed once the process has started: the process holds the
-- logon's session.  Its process ID.
startAsBare :: Bare -> String -> IO CULong
startAsBare bare command = withLogon (bareAccount bare) (\made -> startAs (loggedToken made) command)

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
slotOwner slot = OwnedBySlot (SlotIdentity (slotSid slot) (slotLogon slot) (slotContainer slot))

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
-- Users and the capability every build's container holds read and execute,
-- passing them down; and a slot's build directory
-- grants the service and the slot's logon session full control and OWNER
-- RIGHTS read control, passing each down, and carries the Low mandatory
-- label, passed down too, which a process of Low integrity needs to write
-- there, as the service's own does.
rootSddl, toolsSddl :: Sid -> Text
rootSddl service = "D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FA;;;" <> sidText service <> ")(A;;0x1200a9;;;BU)"
toolsSddl service = "D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FA;;;" <> sidText service <> ")(A;OICI;0x1200a9;;;BU)(A;OICI;0x1200a9;;;" <> sidText storeCapability <> ")"

slotSddl :: Sid -> Sid -> Text
slotSddl service logon = "D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FA;;;" <> sidText service <> ")(A;OICI;FA;;;" <> sidText logon <> ")(A;OICI;0x20000;;;OW)S:(ML;OICI;NW;;;LW)"

-- | 'slotSddl' for a build in a container, which the container is granted
-- too.
containedSlotSddl :: Sid -> Sid -> Sid -> Text
containedSlotSddl service logon container = "D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FA;;;" <> sidText service <> ")(A;OICI;FA;;;" <> sidText logon <> ")(A;OICI;FA;;;" <> sidText container <> ")(A;OICI;0x20000;;;OW)S:(ML;OICI;NW;;;LW)"

-- | The DACL of a directory that the service and the accounts given have
-- full control of, passing it down, with the Low mandatory label, passed
-- down too, which a process of Low integrity needs to write there: a place
-- for a process of an account to leave what it found, past the end of a
-- build and of its directory.
accountsSddl :: Sid -> [Sid] -> Text
accountsSddl service accounts =
  "D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FA;;;" <> sidText service <> ")" <> foldMap (\sid -> "(A;OICI;FA;;;" <> sidText sid <> ")") accounts <> "S:(ML;OICI;NW;;;LW)"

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
  fixedOutput <- groupSidNamed fixedOutputGroupName
  held <-
    withSlot fixture (scSlotOne checks) $ \one ->
      withSlot fixture (scSlotTwo checks) $ \two ->
        concat
          <$> sequence
            [ accountCheckList fixture checks one two,
              storeAccountChecks fixture [builders, fixedOutput] one two,
              slotChecks fixture checks one two,
              withSlotIn fixedOutputGroupName fixture (scFixedOutputOne checks) (networkChecks fixture checks one),
              containerChecks fixture checks one,
              withSlot fixture (scSystemOrdinary checks) $ \ordinary ->
                withSlotIn fixedOutputGroupName fixture (scSystemFixedOutput checks) (systemChecks fixture checks ordinary)
            ]
  -- The checks that run builds as the service does log each account on
  -- themselves, and look at what logon sessions the account has once a
  -- build ends, so no logon of the test's own is open to them.
  bareOne <- bareOf (scSlotOne checks)
  bareTwo <- bareOf (scSlotTwo checks)
  fixedOutputBare <- traverse (bareOfIn fixedOutputGroupName) [scFixedOutputOne checks, scFixedOutputTwo checks]
  (held <>) <$> buildChecks fixture checks bareOne bareTwo fixedOutputBare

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

-- | Give a file or a directory the Low mandatory label, which a process at
-- the Low integrity level needs on what it is to write, and leave its DACL
-- as it is.  The Win32 error, or 0.
labelledLow :: FilePath -> IO CULong
labelledLow path = withCWString path c_label_low

-- | Make a directory, with a name that starts as given and ends in the
-- number of a run, that the service and the account of the slot given have
-- full control of, with the Low label that a process of that account at
-- Low integrity needs to write there.  What a process of the slot's
-- account that is outside its build's logon session leaves is left here,
-- since the build's own directory is open to the build's logon session
-- alone.
accountDirectory :: Fixture -> Slot -> String -> IO FilePath
accountDirectory fixture slot name = do
  number <- nextRun fixture
  let dir = fxRoot fixture </> (name <> "-" <> show number)
  makeDirectory dir (accountsSddl (fxService fixture) [slotSid slot])
  pure dir

-- | Run an action with a slot logged on, with a build directory of its
-- own; its token is closed after it.
withSlot :: Fixture -> SlotAccount -> (Slot -> IO a) -> IO a
withSlot = withSlotIn buildersGroupName

-- | 'withSlot' for an account of the pool whose group is named.
withSlotIn :: String -> Fixture -> SlotAccount -> (Slot -> IO a) -> IO a
withSlotIn group fixture account use =
  withLogonIn group account $ \made -> do
    let buildDir = fxRoot fixture </> T.unpack (saName account)
    makeDirectory buildDir (slotSddl (fxService fixture) (loggedLogon made))
    use (Slot account (loggedAccount made) (loggedLogon made) (loggedToken made) Nothing buildDir)

-- | Run an action with a slot of the pool whose group is named logged on
-- as the service logs one on for a build in a container: with a container
-- of its own, holding the capabilities the network given has the service
-- give one, and a build directory of its own that grants the container
-- too.  Both tokens are closed after it.
withContainedSlotIn :: String -> Fixture -> Sandbox.Network -> SlotAccount -> (Slot -> IO a) -> IO a
withContainedSlotIn group fixture network account use = do
  pid <- Proc.getCurrentPid
  run <- nextRun fixture
  -- A number no other container of this run, or of another run at once,
  -- is named for.
  let number = fromIntegral pid * containerNumberSpan + fromIntegral run
      container = appContainerSid (BuildUser.containerName number)
  bracket (logOnContained group account container (BuildUser.containerCapabilities network)) closeBoth $ \(made, contained) -> do
    let buildDir = fxRoot fixture </> (T.unpack (saName account) <> "-contained-" <> show number)
    makeDirectory buildDir (containedSlotSddl (fxService fixture) (loggedLogon made) container)
    use (Slot account (loggedAccount made) (loggedLogon made) contained (Just container) buildDir)
  where
    closeBoth (made, contained) = void (c_close_handle contained) *> void (c_close_handle (loggedToken made))

-- | Run an action with a slot's account logged on as the service logs it
-- on for a build, given what the logon made, whose token is closed after
-- it.
withLogon :: SlotAccount -> (LoggedOn -> IO a) -> IO a
withLogon = withLogonIn buildersGroupName

-- | 'withLogon' for an account of the pool whose group is named.
withLogonIn :: String -> SlotAccount -> (LoggedOn -> IO a) -> IO a
withLogonIn group account = bracket (logOnIn group account) (void . c_close_handle . loggedToken)

logOn :: SlotAccount -> IO LoggedOn
logOn = logOnIn buildersGroupName

-- | How many containers a run of the checks names apart from another
-- run's: the run's numbers are below it.
containerNumberSpan :: Word64
containerNumberSpan = 1000000

-- | Log a slot's account on with a container, as the service does for a
-- build in one, given the container's SID and its capabilities: the logon
-- and the container's token.
logOnContained :: String -> SlotAccount -> Sid -> [Sid] -> IO (LoggedOn, Ptr ())
logOnContained group account container capabilities =
  withCWString (T.unpack (saName account)) $ \wideName -> withCWString (T.unpack (saPassword account)) $ \widePassword -> withGroupSid group $ \wideGroup ->
    withCWString (T.unpack (sidText container)) $ \wideContainer -> withCWString (concatMap ((<> "\0") . T.unpack . sidText) capabilities) $ \wideCapabilities ->
      alloca $ \sidOut -> alloca $ \logonOut -> alloca $ \sessionOut -> alloca $ \tokenOut -> alloca $ \containedOut -> alloca $ \whyOut -> alloca $ \failedOut -> do
        poke whyOut nullPtr
        poke failedOut nullPtr
        code <- c_slot_logon wideName widePassword wideGroup wideContainer wideCapabilities sidOut logonOut sessionOut tokenOut containedOut whyOut failedOut
        unless (code == 0) $ do
          failed <- peek failedOut
          named <- if failed == nullPtr then pure "nn_slot_logon" else peekCString failed
          ioError (userError (named <> " with a container for " <> T.unpack (saName account) <> " failed with Win32 error " <> show code))
        sidString <- takeWide =<< peek sidOut
        logonString <- takeWide =<< peek logonOut
        session <- peek sessionOut
        token <- peek tokenOut
        contained <- peek containedOut
        case (sidFromText sidString, sidFromText logonString) of
          (Just sid, Just logon) -> pure (LoggedOn sid logon session token, contained)
          _ -> c_close_handle contained *> c_close_handle token *> ioError (userError ("not a SID: " <> T.unpack sidString <> " or " <> T.unpack logonString))

logOnIn :: String -> SlotAccount -> IO LoggedOn
logOnIn group account =
  withCWString (T.unpack (saName account)) $ \wideName -> withCWString (T.unpack (saPassword account)) $ \widePassword -> withGroupSid group $ \wideGroup ->
    alloca $ \sidOut -> alloca $ \logonOut -> alloca $ \sessionOut -> alloca $ \tokenOut -> alloca $ \containedOut -> alloca $ \whyOut -> alloca $ \failedOut -> do
      poke whyOut nullPtr
      poke failedOut nullPtr
      code <- c_slot_logon wideName widePassword wideGroup nullPtr nullPtr sidOut logonOut sessionOut tokenOut containedOut whyOut failedOut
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
-- status channel, the build log, and what that said of the sandbox.
data Run = Run
  { runExit :: !ExitCode,
    runStatus :: !BS.ByteString,
    runLog :: !BS.ByteString,
    runSetup :: !Sandbox.SandboxSetup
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
      Sandbox.windowsPlanContainer = slotContainer slot,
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
  (run, logBytes) <- capturingBuildLog (\logger -> Spawn.runHelperWith logger noTimeouts (fxHelper fixture) (planHanded fixture slot handover change command) (slotBuildDir slot) command)
  pure (Run (Spawn.hrExit run) (Spawn.hrStatus run) logBytes (Spawn.hrSetup run))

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
    pure (Run code (BS8.pack err) (BS8.pack out) Sandbox.SandboxReady)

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
  steps <- case holder of
    HeldBySlot slot -> traverse (runBuilder fixture slot id) ([["mkdir", tree], ["create", file]] <> [["stream", file, BS8.unpack content] | not (BS.null content)])
    HeldByService -> do
      Dir.createDirectory tree
      BS.writeFile file content
      pure []
  held <- oplockedOn fixture holder file (tree </> "held") release Nothing action
  pure held {oplockedSteps = map attempt steps}

-- | Have the holder take an oplock on a file that is there and keep it
-- while the action runs, as 'holdingOplock' does, the marker the holder
-- writes once it has asked being the path given.  Where a signal is given,
-- the holder writes that file once the oplock breaks, so that the action
-- can wait for a call that conflicts with it to have been made.  A slot
-- holder writes where its account may, which is the tree it made and not
-- the folder of the check.
oplockedOn :: Fixture -> OplockHolder -> FilePath -> FilePath -> FilePath -> Maybe FilePath -> IO a -> IO (Oplocked a)
oplockedOn fixture holder file marker release signal action =
  withAsync (runHolder fixture holder (["oplock", file, marker, release, show oplockHoldMicros] <> maybe [] pure signal)) $ \holding -> do
    requested <- waitUntil (Dir.doesFileExist marker)
    granted <- readWords marker
    result <- action
    BS.writeFile release ""
    held <- wait holding
    pure
      Oplocked
        { oplockedSteps = [],
          oplockedRequested = requested,
          oplockedGranted = granted,
          oplockedResult = result,
          oplockedHolder = attempt held,
          oplockedBroke = logged "broken" held
        }

-- | What a check that waits for an oplock to break appends to the name of
-- its release for the file the holder writes when it does.
brokenSuffix :: String
brokenSuffix = ".broken"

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
  HeldCall outcome waited <$> entryExists file

-- | Whether the path's directory has an entry of its name.  The directory is
-- asked, since 'Dir.doesPathExist' opens the path itself and so answers that a
-- file closed to this process is not there.
entryExists :: FilePath -> IO Bool
entryExists path = do
  directoryThere <- Dir.doesDirectoryExist (takeDirectory path)
  if directoryThere then elem (takeFileName path) <$> Dir.listDirectory (takeDirectory path) else pure False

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
  _ -> failedHeldOpen file call

-- | Whether a call made while an oplock was held on the file failed because
-- the file is held open, naming it, after the wait the service allows and
-- within the margin past it: the call did not succeed.
failedHeldOpen :: FilePath -> HeldCall -> Bool
failedHeldOpen file call = case heldCallOutcome call of
  Just (Left failure) -> isHeldOpenError failure && ioeGetFileName failure == Just file && waitedWithinBound (heldCallSeconds call)
  _ -> False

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

-- | What a call made while an oplock is held on a file must come to.
data HeldExpectation
  = -- | It ends within the bound: it succeeds, or it fails because the file
    -- is held open, naming it, after the wait the service allows
    -- ('boundHolds').
    BoundedCall
  | -- | The oplock breaks, and the call fails because the file is held open,
    -- naming it, after the wait the service allows: it does not succeed
    -- ('failedHeldOpen').
    HeldOpenCall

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

-- | Move the file of the paths given aside, within its tree, through the
-- handle a move opens a node with for the right to delete alone.
movingAside :: HeldPaths -> IO (Either IOException ())
movingAside paths = do
  code <- withCWString (pathsFile paths) $ \from -> withCWString (pathsTree paths) $ \directory -> withCWString "moved" (c_node_move_deleting from directory)
  pure (if code == 0 then Right () else Left (if code == fromIntegral heldOpenStatus then heldOpenError (pathsFile paths) else userError ("moving the file aside answered " <> show code)))

-- | Whether the file is where a call on it leaves it: a removal that
-- succeeded took it, and any other call left it.
fileWhereLeft :: HeldKind -> HeldCall -> Bool
fileWhereLeft kind call = case kind of
  RemovesTree -> heldCallKept call == maybe True isLeft (heldCallOutcome call)
  ChangesFile -> heldCallKept call

-- | The checks of one call the service makes on a file while an oplock is
-- held on it: the holder takes the oplock, the call is made with the wait
-- the service allows and the margin ('timedCall'), and what came of the
-- oplock and of the call is printed and checked as the expectation says.
heldCallChecks :: Fixture -> OplockHolder -> HeldPaths -> BS.ByteString -> HeldKind -> HeldExpectation -> Text -> (HeldPaths -> IO (Either IOException ())) -> IO TestResult
heldCallChecks fixture holder paths content kind expectation label call = do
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
      `andThen` heldExpectation expectation file held said
      `andThen` assertEqual ("the file is where the call left it: " <> said) True (fileWhereLeft kind observed)
      `andThen` assertEqual "the holder held the oplock to the end" (Just 0) (oplockedHolder held)
      `andThen` assertEqual "the tree is removed once the holder has let go" (Right ()) (either (\(failure :: IOException) -> Left (T.pack (show failure))) Right after)

-- | The check that a call made while an oplock was held on the file came to
-- what the expectation says, given what came of the oplock and of the call
-- and the words that say it.
heldExpectation :: HeldExpectation -> FilePath -> Oplocked HeldCall -> Text -> TestResult
heldExpectation expectation file held said = case expectation of
  BoundedCall -> assertEqual ("the call ended in time, and succeeded or failed because the file is held open, naming it: " <> said) True (boundHolds file (oplockedResult held))
  HeldOpenCall ->
    assertEqual ("the oplock broke: " <> said) True (isJust (oplockedBroke held))
      `andThen` assertEqual ("the call failed because the file is held open, naming it, after the wait the service allows: " <> said) True (failedHeldOpen file (oplockedResult held))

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
      runTestM "a process a build starts shares its console, none breaks away from the build's job, and one that asks for a console of its own starts" $ do
        shared <- runBuilder fixture one id ["spawn", "0"]
        breaking <- runBuilder fixture one id ["spawn", show breakawayFromJob]
        owning <- runBuilder fixture one id ["spawn", show createNewConsole]
        pure $
          ranAs ExitSuccess shared
            `andThen` assertEqual "sharing the console" (Just "0 0") (logged "spawn" shared)
            `andThen` ranAs ExitSuccess owning
            `andThen` assertEqual ("a console of its own, in the log " <> TE.decodeUtf8Lenient (runLog owning)) (Just "0 0") (logged "spawn" owning)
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
      runTestM "while a build runs the helper's current directory is its own folder, which only administrators can change, and not the build directory, which the slot owns, and the builder's is the build directory" $ do
        shared <- accountDirectory fixture one "directories"
        let started = shared </> "started"
            go = started <> ".go"
            -- The same place, whatever the case or a trailing separator.
            sameDirectory expected found = map toLower (dropTrailingPathSeparator expected) == map toLower (dropTrailingPathSeparator found)
        withAsync (runBuilder fixture one id ["gated", started, go, "directory"]) $ \build -> do
          running <- waitUntilWithin startWaitMicros (Dir.doesFileExist started)
          listed <- descendantPrivileges
          let helperIds = [pid | fields <- privilegeEntries listed, programNamed (takeFileName (fxHelper fixture)) fields, Just pid <- [readMaybe (T.unpack (entryId fields))]]
          helperDirectories <- traverse processDirectory helperIds
          BS.writeFile go ""
          run <- wait build
          let builderDirectory = BS8.unpack <$> logged "directory" run
          pure $
            assertEqual "the builder ran" True running
              `andThen` assertEqual ("one helper ran, which the listing read " <> listed) 1 (length helperIds)
              `andThen` assertEqual ("the helper's own folder is its current directory, which read " <> T.pack (show helperDirectories)) [True] (map (sameDirectory (takeDirectory (fxHelper fixture))) helperDirectories)
              `andThen` assertEqual "the build directory is not the helper's" [False] (map (sameDirectory (slotBuildDir one)) helperDirectories)
              `andThen` assertEqual "the builder's current directory is the build directory" (Just True) (sameDirectory (slotBuildDir one) <$> builderDirectory),
      runTestM "interrupting a run ends its build and sweeps the slot's account, a process of the account outside the build's job included" $ do
        shared <- accountDirectory fixture one "interrupted"
        let started = shared </> "started"
            go = started <> ".go"
            command = builderCommand (fxBuilder fixture) ["gated", started, go, "wait"]
            outside = unwords (map quoted (builderCommand (fxBuilder fixture) ["wait"]))
            helped logger = Spawn.runHelperWith logger noTimeouts (fxHelper fixture) (planHanded fixture one (duplicating (slotToken one)) id command) (slotBuildDir one) command
        withAsync (capturingBuildLog helped) $ \build -> do
          running <- waitUntilWithin startWaitMicros (Dir.doesFileExist started)
          -- This process starts the process once the builder runs, as the
          -- slot's account and in no job, which is where a process that a
          -- launcher starts for the build is.
          pid <- startAs (slotToken one) outside
          BS.writeFile go ""
          before <- c_process_running pid
          cancel build
          gone <- waitUntil ((== 0) <$> c_process_running pid)
          pure $
            assertEqual "the builder ran" True running
              `andThen` assertEqual "the process outside the job ran while the build did" 1 before
              `andThen` assertEqual "the process outside the job is gone once the interrupted run has returned" True gone,
      -- The builder waits, writing nothing, and ends by itself well after
      -- its limit, which a run that is not stopped fails on; a run that
      -- outlasts even that is cancelled, which ends its build.
      runTestM "a run whose builder writes nothing for max-silent-time is stopped, its build ended and the slot's account swept, and says the limit it ran past" $ do
        let command = builderCommand (fxBuilder fixture) ["wait"]
            helped logger = Spawn.runHelperWith logger (BuildTimeouts 0 1) (fxHelper fixture) (planHanded fixture one (duplicating (slotToken one)) id command) (slotBuildDir one) command
        begun <- getMonotonicTime
        finished <- withAsync (capturingBuildLog helped) (timeout startWaitMicros . wait)
        ended <- getMonotonicTime
        pure $ case finished of
          Just (run, _) ->
            assertEqual "the limit it ran past, and the status, which names no process of the account left" (Just (TimedOutAfter 1), "") (Spawn.hrTimedOut run, Spawn.hrStatus run)
              `andThen` assertEqual "stopped well before the builder would have ended by itself" True (ended - begun < fromIntegral startWaitMicros / 2000000)
          Nothing -> Fail "the run went on past its limit and the builder's own end",
      runTestM "a process of the slot's account that is outside the build's job when the build ends is ended with it, and the build fails and names that process" $ do
        shared <- accountDirectory fixture one "survivor"
        let started = shared </> "started"
            go = started <> ".go"
            outside = unwords (map quoted (builderCommand (fxBuilder fixture) ["wait"]))
        withAsync (runBuilder fixture one id ["gated", started, go, "echo", "0"]) $ \build -> do
          running <- waitUntilWithin startWaitMicros (Dir.doesFileExist started)
          -- The builder is waiting for the go file, so the process that
          -- starts now is the slot's account's, in no job, as a launcher
          -- starts one.
          pid <- startAs (slotToken one) outside
          before <- c_process_running pid
          BS.writeFile go ""
          finished <- timeout startWaitMicros (wait build)
          after <- waitUntil ((== 0) <$> c_process_running pid)
          pure $ case finished of
            Nothing -> Fail "the build, or its log, had not ended within the wait"
            Just run ->
              assertEqual "the builder ran" True running
                `andThen` assertEqual "the process outside the job ran while the build did" 1 before
                `andThen` assertEqual "the build fails, and the record names the process that was ended" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.WindowsStageSurvivors 0 (Just (fromIntegral pid))))) (reported run)
                `andThen` assertEqual "the process is gone once the build has ended" True after,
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
      runTestM "a process a build starts through WMI is not running once the build ends, whether it never ran or the sweep of the slot's account ended it" $ do
        shared <- accountDirectory fixture one "escaped"
        let marker = shared </> "marker"
            release = marker <> ".release"
            withPowerShell plan = plan {Sandbox.windowsPlanEnvironment = powerShellEnvironment fixture one}
        withAsync (runBuilder fixture one withPowerShell ["escape", marker, release]) $ \build -> do
          -- The marker appears once a process WMI started runs; a start that
          -- made none ends the build instead.
          appeared <- waitUntilWithin startWaitMicros ((||) <$> Dir.doesFileExist marker <*> (isJust <$> poll build))
          reach <- accountProcesses (slotSid one)
          BS.writeFile release ""
          finished <- timeout startWaitMicros (wait build)
          written <- readEscaped marker
          settled <- waitUntil ((== "") <$> accountProcesses (slotSid one))
          left <- accountProcesses (slotSid one)
          case finished of
            Nothing -> pure (Fail ("the build, or its log, had not ended within the wait; the slot's processes " <> reach))
            Just run -> do
              running <- traverse (\(pid, _, _) -> c_process_running (fromIntegral pid)) written
              let happened = case written of
                    Just (pid, inJob, held) -> "ran as process " <> show pid <> ", " <> (if inJob == 0 then "outside" else "inside") <> " a job, and copying the build log from the builder answered Win32 error " <> show held
                    Nothing -> "wrote nothing, appeared " <> show appeared
                  said = T.intercalate "; " (T.lines (TE.decodeUtf8Lenient (runLog run)))
              putStrLn ("  NOTE  the process the build started through WMI " <> happened <> "; the helper's record " <> show (reported run) <> "; the build's log: " <> T.unpack said)
              pure $
                assertEqual ("the slot's processes while the build ran, each its program, ending it, waiting on it: " <> reach) True (all endable (T.splitOn ";" reach))
                  `andThen` assertEqual ("no process of the slot's account is running once the build ended: " <> left) True settled
                  `andThen` assertEqual "the process, where one ran, is not running once the build ended" True (all (== 0) running),
      runTestM "a process left running as a slot's account is ended when the slot's next build starts, which is then not run: the record names the process" $ do
        pid <- startAs (slotToken two) (unwords (map quoted (builderCommand (fxBuilder fixture) ["wait"])))
        before <- c_process_running pid
        run <- runBuilder fixture two id ["echo", "0"]
        after <- c_process_running pid
        let keptNote setup = case setup of
              Sandbox.SetupUnfinished [line] -> ") was running as the build's account before the build and was ended" `BS.isSuffixOf` line
              _ -> False
        pure $
          assertEqual "running before the build" 1 before
            `andThen` assertEqual "refused, with the process named" (ExitFailure 1, Right (Just (Sandbox.StatusRecord Sandbox.WindowsStageSweep 0 (Just (fromIntegral pid))))) (reported run)
            `andThen` assertEqual "the helper's note of it, kept for the build's error and not logged" (True, "") (keptNote (runSetup run), runLog run)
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
        pure (assertEqual "exit and status" (ExitSuccess, "") (runExit run, runStatus run) `andThen` assertEqual "ok in the log" True ("ok\n" `BS.isInfixOf` runLog run)),
      runTestM "MSYS2's bash and gcc make and run a C program under the slot's Low token" $ do
        let bash = scBash checks
            toolchain = takeDirectory (scGcc checks)
            withTools plan = plan {Sandbox.windowsPlanEnvironment = environmentWith fixture one [toolchain, takeDirectory bash, system32 fixture]}
        run <- runCommand fixture one withTools [bash, "-c", "printf 'int main(void){return 7;}\\n' > t.c && gcc t.c -o t.exe && ./t.exe; echo status $?"]
        pure (assertEqual "exit and status" (ExitSuccess, "") (runExit run, runStatus run) `andThen` assertEqual ("the program's status in the log, with gcc at " <> T.pack (scGcc checks) <> " and its directory first on the path: " <> TE.decodeUtf8Lenient (runLog run)) True ("status 7\n" `BS.isInfixOf` runLog run)),
      runTestM "a slot's token is at the Low integrity level, and its default access list names SYSTEM, the service and the logon session, with OWNER RIGHTS read control, and not the slot's account" $ do
        run <- runBuilder fixture one id ["token-report"]
        let report = T.splitOn ";" . TE.decodeUtf8Lenient <$> logged "token" run
            grants = Map.fromList [(sid, mask) | entry <- maybe [] (drop 1) report, [sid, mask] <- [T.splitOn "/" entry]]
            wanted = Set.fromList [localSystemSid, sidText (fxService fixture), sidText (slotLogon one), ownerRightsSid]
        pure $
          ranAs ExitSuccess run
            `andThen` assertEqual "integrity" (Just ("integrity=" <> T.pack (show lowIntegrityRid))) (listToMaybe =<< report)
            `andThen` assertEqual "who the default access list names" wanted (Map.keysSet grants)
            `andThen` assertEqual "what OWNER RIGHTS is given" (Just (T.pack (show readControlMask))) (Map.lookup ownerRightsSid grants),
      -- The helper has no console, so a build attaching to it is told so;
      -- the service's console is a process of the service's, which a build is
      -- refused.
      runTestM "a slot's build cannot open its helper or the service to make a process in it or to copy a handle into it, or attach to the console of the service, and the helper has no console to attach to" $ do
        service <- Proc.getCurrentPid
        let runAll :: [(Text, [String])] -> IO [(Text, Run)]
            runAll = traverse (\(label, operation) -> (,) label <$> runBuilder fixture one id operation)
        outcomes <-
          runAll
            [ ("create a process in the helper", ["open-parent-for", show processCreateProcess]),
              ("copy a handle into the helper", ["open-parent-for", show processDupHandle]),
              ("create a process in the service", ["open-process-for", show processCreateProcess, show service]),
              ("copy a handle into the service", ["open-process-for", show processDupHandle, show service])
            ]
        consoles <-
          runAll
            [ ("attach to the console of the helper", ["attach-parent-console"]),
              ("attach to the console of the service", ["attach-console", show service])
            ]
        pure
          ( foldr (andThen . refusedAttempt) Pass outcomes
              `andThen` foldr (andThen . ranAs ExitSuccess . snd) Pass consoles
              `andThen` assertEqual "what attaching to the console of the helper, which has none, and to the service's answers" [Just invalidHandle, Just accessDenied] (map (attempt . snd) consoles)
          ),
      runTestM "a pipe whose access list lets everyone write is open for writing to the service and not to a slot's build, which runs at the Low integrity level" $ do
        tag <- Proc.getCurrentPid
        let name = "\\\\.\\pipe\\nova-nix-low-" <> show tag
        withCWString name $ \wide -> withCWString "D:(A;;GRGW;;;WD)" $ \sddl -> alloca $ \pipeOut -> do
          succeeded "making a pipe" =<< c_pipe_make wide sddl pipeOut
          pipe <- peek pipeOut
          -- The slot is asked first: a client that connects holds the
          -- pipe's only instance until it is disconnected.
          run <- runBuilder fixture one id ["open-for", show genericWrite, name]
          own <- c_open wide genericWrite
          void (c_close_handle pipe)
          pure (refusedAttempt ("a slot's build", run) `andThen` assertEqual "the service's own open" 0 own),
      runTestM "another logon of a slot's account cannot open what its build made, in a directory made for the build's logon session" $
        withLogon (slotAccount one) $ \second -> do
          let made = slotBuildDir one </> "first-logon"
              secondDir = fxRoot fixture </> "second-logon"
          own <- runBuilder fixture one id ["create", made]
          makeDirectory secondDir (slotSddl (fxService fixture) (loggedLogon second))
          let inSecondDir plan = plan {Sandbox.windowsPlanBuildDir = pathBytes secondDir}
          other <- runBuilderHanding fixture one (duplicating (loggedToken second)) inSecondDir ["open-for", show (0x40000 :: Word32), made]
          pure (ranAs ExitSuccess own `andThen` assertEqual "its own" (Just 0) (attempt own) `andThen` refusedAttempt ("another logon's change of the access list", other)),
      -- A slot's build in no container, as a build under sandbox = false
      -- or a derivation relaxed with __noChroot runs, is held by its token's
      -- Low integrity level alone: WMI refuses the token itself, by the
      -- access denied its namespace security answers, and the Task
      -- Scheduler and the Secondary Logon service refuse it, each with the
      -- error that says why.  A build in a container is refused COM
      -- altogether ('containerChecks').
      launcherRefused "WMI, which the Low integrity level refuses by WMI's own access denied" "wmi" refusedByWmi,
      launcherRefused "the Task Scheduler" "tasks" refusedTask,
      launcherRefused "the Task Scheduler for its own account with no password" "tasks-s4u" refusedTask,
      launcherRefused "the Secondary Logon service" "seclogon" refusedCode,
      -- A process of the account at the Medium integrity level, as a
      -- plain logon makes it and the slot's lowered token is not, shows
      -- what the Low token adds: the Secondary Logon service starts one,
      -- and the Task Scheduler takes a task of the account, each of which
      -- the Low token is refused.  The task is one with no stored
      -- credentials, and the check says what it registered.  WMI starts a
      -- process for the same process, and the process connects to WMI
      -- through COM alone, with no host between.
      launcherAtMedium "the Secondary Logon service starts a process" "seclogon" (maybe False startedProcess),
      launcherAtMedium "the Task Scheduler takes a task for the account, which it refuses the Low token" "tasks" (maybe False startedProcess),
      launcherAtMedium "WMI starts a process" "wmi" (maybe False startedProcess),
      launcherAtMedium "COM connects to WMI" "wbem" (maybe False connectedToWmi),
      runTest "the error records PowerShell writes as CLIXML read as the words they hold, and any other error as it is" $
        assertEqual "CLIXML" clixmlWords (errorWords clixmlSample)
          `andThen` assertEqual "text" "ERROR: Access is denied." (errorWords "ERROR: Access is denied.\r\n")
    ]
  where
    dropExit (started, ended, gone, _) = (started, ended, gone)
    -- A build that tries a launcher, and what the launcher answered, as the
    -- build log says it.
    tryLauncher name = do
      run <- runBuilder fixture one underPowerShell ["launch", name, T.unpack (saName (slotAccount one))]
      left <- accountProcesses (slotSid one)
      let launched = Launched . TE.decodeUtf8Lenient <$> logged "launch" run <*> pure (maybe "" TE.decodeUtf8Lenient (logged "launch-error" run)) <*> pure ""
      pure (run, launched, left)
    -- A build that tries a launcher is refused, in the way the predicate
    -- says, and no process of the slot's account is left.
    launcherRefused title name refusal =
      runTestM ("a build in no container cannot start a process as its account outside its job through " <> title) $ do
        (run, launched, left) <- tryLauncher name
        pure $
          ranAs ExitSuccess run
            `andThen` assertEqual ("the launcher's answer, which is its refusal, in the log " <> TE.decodeUtf8Lenient (runLog run)) True (maybe False refusal launched)
            `andThen` assertEqual "the processes of the account left" "" left
    -- What a launcher answers a process of the slot's account at the Medium
    -- integrity level.
    launcherAtMedium title name expected =
      runTestM ("at the Medium integrity level, " <> title) $ do
        answered <- launchAtMedium fixture one name
        left <- waitUntilWithin (2 * launchedPauseMicros) ((== "") <$> accountProcesses (slotSid one))
        pure $
          assertEqual ("the launcher's answer " <> T.pack (show answered)) True (expected answered)
            `andThen` assertEqual "no process of the account is left once the one the launcher started has ended" True left
    underPowerShell plan = plan {Sandbox.windowsPlanEnvironment = powerShellEnvironment fixture one}
    -- The name of a file a build tries to make where it may not.
    buildMade = "nova-nix-sandbox-build"

-- | What a launcher answers a process of a slot's account at the Medium
-- integrity level, which a plain batch logon gives and the slot's lowered
-- token does not: the process, started outside any job, writes the answer
-- in a directory its account may write, which is read once it appears.
launchAtMedium :: Fixture -> Slot -> String -> IO (Maybe Launched)
launchAtMedium fixture slot name = do
  dir <- accountDirectory fixture slot "medium"
  let answer = dir </> "answer"
      account = slotAccount slot
  withPlainLogon account $ \token -> do
    void (startAs token (unwords (map quoted (builderCommand (fxBuilder fixture) ["launch-to", name, T.unpack (saName account), answer]))))
    appeared <- waitUntilWithin startWaitMicros (Dir.doesFileExist answer)
    registered <- Dir.doesFileExist (answer <> registeredSuffix)
    when registered $ do
      listing <- BS.readFile (answer <> registeredSuffix)
      putStrLn ("  NOTE  what the " <> name <> " launcher registered for the account at the Medium integrity level: " <> T.unpack (TE.decodeUtf8Lenient listing))
    if appeared
      then do
        said <- TE.decodeUtf8Lenient <$> BS.readFile answer
        failure <- TE.decodeUtf8Lenient <$> BS.readFile (answer <> errorSuffix)
        pure (Just (Launched said failure ""))
      else pure Nothing

-- | Whether a launcher started the process.
startedProcess :: Launched -> Bool
startedProcess launched = launchedAnswer launched == launchStarted

-- | Whether WMI did not start the process, and said it was its own namespace
-- security that refused the call: the access denied of WMI, which COM's
-- limits do not give, since they refuse a call before WMI sees it, and with
-- the error of COM.
refusedByWmi :: Launched -> Bool
refusedByWmi launched = not (startedProcess launched) && saysAny [wbemAccessDenied] (launchedError launched)

-- | Whether the connection to WMI through COM was made.
connectedToWmi :: Launched -> Bool
connectedToWmi launched = launchedAnswer launched == launchStarted

-- | Whether the Task Scheduler took no task, and said it was for want of
-- access or because it found no folder of tasks to put it in, which is
-- how it answers a caller at the Low integrity level.
refusedTask :: Launched -> Bool
refusedTask launched = not (startedProcess launched) && saysAny (accessDeniedMarkers <> taskNotFoundMarkers) (launchedError launched)

-- | Whether the Secondary Logon service answered access denied, as the
-- Win32 error code.
refusedCode :: Launched -> Bool
refusedCode launched = launchedAnswer launched == T.pack (show accessDenied)

-- | Whether a text holds one of the markers, in any case.
saysAny :: [Text] -> Text -> Bool
saysAny markers text = any (`T.isInfixOf` T.toLower text) markers

-- | The HRESULT of @WBEM_E_ACCESS_DENIED@, which WMI answers a caller its
-- own namespace security refuses.  Lower case.
wbemAccessDenied :: Text
wbemAccessDenied = "0x80041003"

-- | The HRESULT of @E_ACCESSDENIED@, which COM answers a caller it refuses,
-- a less privileged container among them.  Lower case.
comAccessDenied :: Text
comAccessDenied = "0x80070005"

-- | What an access denied reads as in the error a PowerShell or a command
-- line tool writes: its words, the HRESULT of @E_ACCESSDENIED@ and the one
-- of @WBEM_E_ACCESS_DENIED@, and the category PowerShell files it under.
-- Lower case.
accessDeniedMarkers :: [Text]
accessDeniedMarkers = ["access is denied", "access denied", comAccessDenied, wbemAccessDenied, "permissiondenied"]

-- | How a launcher's process exited, as the answer a check reads:
-- 'launchStarted' where it succeeded, and where it failed its status in
-- hexadecimal, as an HRESULT is written.  A status is 32 bits, which the
-- library gives signed.
exitText :: ExitCode -> Text
exitText code = case code of
  ExitSuccess -> launchStarted
  ExitFailure status -> hexText (fromIntegral status)

-- | How the connection to WMI through COM ended, as the answer a check
-- reads: 'launchStarted' for @S_OK@, and otherwise the HRESULT in
-- hexadecimal.
hresultText :: Word32 -> Text
hresultText hresult
  | hresult == 0 = launchStarted
  | otherwise = hexText hresult

-- | A status in hexadecimal, as an HRESULT is written.
hexText :: Word32 -> Text
hexText status = "0x" <> T.pack (showHex status "")

-- | What PowerShell or a command line tool wrote as its error, as words.
-- A PowerShell given an encoded command writes each error record to a
-- redirected error stream as CLIXML whatever output format it is asked
-- for, so the text of the records marked as errors is read out of it, with
-- the escapes of CLIXML and of XML undone; any other text is taken as it
-- is.
errorWords :: String -> Text
errorWords written
  | clixmlMarker `T.isPrefixOf` text = collapse (T.concat (map errorText (drop 1 (T.splitOn errorRecordOpen text))))
  | otherwise = collapse text
  where
    text = T.strip (T.pack written)
    collapse = T.unwords . T.words
    errorText = unescaped . fst . T.breakOn errorRecordClose
    unescaped =
      T.replace "&amp;" "&"
        . T.replace "&quot;" "\""
        . T.replace "&apos;" "'"
        . T.replace "&gt;" ">"
        . T.replace "&lt;" "<"
        . T.replace "_x000A_" " "
        . T.replace "_x000D_" " "

-- | What CLIXML starts with, and what marks the start and the end of an
-- error record in it.
clixmlMarker, errorRecordOpen, errorRecordClose :: Text
clixmlMarker = "#< CLIXML"
errorRecordOpen = "<S S=\"Error\">"
errorRecordClose = "</S>"

-- | A PowerShell's error stream as WMI's refusal of a Low token wrote it,
-- progress record and all, and the words 'errorWords' reads out of it.
clixmlSample :: String
clixmlSample =
  "#< CLIXML\r\n<Objs Version=\"1.1.0.1\" xmlns=\"http://schemas.microsoft.com/powershell/2004/04\"><Obj S=\"progress\" RefId=\"0\"><MS><AV>Preparing modules for first use.</AV></MS></Obj>"
    <> "<S S=\"Error\">Invoke-CimMethod : Access to a CIM resource was not available to the client._x000D__x000A_</S>"
    <> "<S S=\"Error\"> + CategoryInfo : PermissionDenied: (root\\cimv2:Win32_Process:String) [Invoke-CimMethod], CimException_x000D__x000A_</S>"
    <> "<S S=\"Error\"> + FullyQualifiedErrorId : HRESULT 0x80041003,Microsoft.Management.Infrastructure.CimCmdlets.InvokeCimMethodCommand &amp; more_x000D__x000A_</S></Objs>"

-- | The words 'errorWords' reads out of 'clixmlSample'.
clixmlWords :: Text
clixmlWords = "Invoke-CimMethod : Access to a CIM resource was not available to the client. + CategoryInfo : PermissionDenied: (root\\cimv2:Win32_Process:String) [Invoke-CimMethod], CimException + FullyQualifiedErrorId : HRESULT 0x80041003,Microsoft.Management.Infrastructure.CimCmdlets.InvokeCimMethodCommand & more"

-- | What the Task Scheduler says where it finds no folder to make a task
-- in.  Lower case.
taskNotFoundMarkers :: [Text]
taskNotFoundMarkers = ["cannot find the path", "cannot find the file"]

-- | What follows the name of the file a launcher's answer is written to, in
-- the name of the file that says what the launcher registered.
registeredSuffix :: FilePath
registeredSuffix = ".registered"

-- | What follows the name of the file a launcher's answer is written to, in
-- the name of the file that holds the error the call wrote.
errorSuffix :: FilePath
errorSuffix = ".error"

-- | Run an action with an account logged on as a batch logon, its token as
-- the logon made it, at the Medium integrity level a standard account's has
-- and a slot's lowered token ('withLogon') has not: the token an account
-- has as a client of a service, which is closed after the action.
withPlainLogon :: SlotAccount -> (Ptr () -> IO a) -> IO a
withPlainLogon account = bracket logon (void . c_close_handle)
  where
    logon = withCWString (T.unpack (saName account)) $ \name -> withCWString (T.unpack (saPassword account)) $ \password -> alloca $ \tokenOut -> do
      succeeded ("logging " <> T.unpack (saName account) <> " on without lowering its token") =<< c_logon_medium name password tokenOut
      peek tokenOut

-- | While a token of the account given is impersonated, log on with
-- credentials that are used for the network only, naming another account:
-- the session that makes, and the token that holds it, which is closed
-- after the action given.
withNewCredentials :: Bare -> SlotAccount -> (Word64 -> IO a) -> IO a
withNewCredentials source named use =
  bracket (withLogon (bareAccount source) (newCredentials named . loggedToken)) (void . c_close_handle . fst) (use . snd)

-- | The token and the session of a logon that uses credentials for the
-- network only, naming the account given, made while the token given is
-- impersonated.
newCredentials :: SlotAccount -> Ptr () -> IO (Ptr (), Word64)
newCredentials named token =
  withCWString (T.unpack (saName named)) $ \name -> alloca $ \madeOut -> alloca $ \sessionOut -> do
    succeeded "logging on with credentials used for the network only" =<< c_new_credentials token name madeOut sessionOut
    (,) <$> peek madeOut <*> peek sessionOut

-- | A builder's environment for Windows PowerShell: the ordinary one,
-- PowerShell's directory on its @PATH@ too, and the slot's build
-- directory as its profile and application data.
powerShellEnvironment :: Fixture -> Slot -> [BS.ByteString]
powerShellEnvironment fixture slot = profileEnvironment fixture slot [system32 fixture, takeDirectory (powerShell (fxSystemRoot fixture))]

-- | A builder's environment ('environmentWith') with the slot's build
-- directory as its profile and application data too, as a build's is.
profileEnvironment :: Fixture -> Slot -> [FilePath] -> [BS.ByteString]
profileEnvironment fixture slot path =
  environmentWith fixture slot path
    <> map
      pathBytes
      [ "USERPROFILE=" <> slotBuildDir slot,
        "APPDATA=" <> slotBuildDir slot,
        "LOCALAPPDATA=" <> slotBuildDir slot
      ]

-- ---------------------------------------------------------------------------
-- The network rule
-- ---------------------------------------------------------------------------

-- | What a build account is tried with: public addresses that answer, a
-- resolver that answers a datagram, the loopback addresses, a name that
-- resolves and a page, as text, and the ports of the connections and of the
-- datagram.
publicIPv4, publicResolver, loopbackAddress, loopbackAddress6, resolvedName, containerUrl, httpsPort, dnsPort :: String
publicIPv4 = "1.1.1.1"
publicResolver = "8.8.8.8"
loopbackAddress = "127.0.0.1"
loopbackAddress6 = "::1"
resolvedName = "example.com"
containerUrl = "https://1.1.1.1/"
httpsPort = "443"
dnsPort = "53"

-- | The Winsock error a connection that the rule blocks ends with, which is
-- WSAEACCES.
blockedByRule :: CULong
blockedByRule = 10013

-- | The Winsock error a datagram that an unbound socket sends ends with where
-- the rule blocks the bind the send makes, which is WSAEINVAL.  The bind
-- layer is matched for an implicit bind as for an explicit one, and an
-- explicit bind the rule blocks answers 'blockedByRule'; Windows documents
-- no error for the send, so the check pins the one the system gives.
blockedImplicitBind :: CULong
blockedImplicitBind = 10022

-- | The Winsock error a socket that a thread makes under a token that is
-- not among the socket driver's principals ends with, which is
-- WSAEPROVIDERFAILEDINIT: the system loads the socket provider for the
-- first socket the thread makes, and cannot under such a token.  The token
-- cannot make a socket, so there is no connection for the rule to stop.
socketRefusedForToken :: CULong
socketRefusedForToken = 10106

-- | The Win32 error a path on an SMB share answers where the open is
-- refused, which is ERROR_NETWORK_ACCESS_DENIED.
networkAccessDenied :: CULong
networkAccessDenied = 65

-- | The code a child that was to make a connection ends with where the call
-- that makes it failed, which no Winsock error is.
childSetupFailedCode :: Int
childSetupFailedCode = 2

-- | The port that stands for the IPv6 loopback listener the machine could not
-- make, which no listener has.
noIPv6Listener :: CULong
noIPv6Listener = 0

-- | The name the file the machine shares has, with the name its share has
-- and what it holds.
shareFileName, shareNamePrefix, shareFileContents :: String
shareFileName = "probe"
shareNamePrefix = "nnsmb"
shareFileContents = "shared\n"

-- | What a fixed-output build writes where it reached the network, which
-- fixes the output's hash.
fetchedPayload :: String
fetchedPayload = "fetched"

-- | The outputs that checks of the build register by a name and not by a
-- letter.  A build whose output is already registered is not run again, so
-- each output of a check has a store path no other check's has, and
-- 'namedHashPart' gives each constructor one that no other constructor has
-- and no letter's path is.  A check that builds takes a constructor of its
-- own here.
data NamedOutput
  = -- | The fixed-output derivation that reaches the network.
    FetchedFixedOutput
  | -- | The derivation that is not fixed-output, whose output says the
    -- connection was refused.
    FetchedOrdinary
  | -- | The derivation that is not fixed-output, built with the network
    -- rule out of the filtering engine, which is refused.
    RuleOutOrdinary
  | -- | The fixed-output derivation built with the network rule out of the
    -- filtering engine.
    RuleOutFixedOutput
  | -- | The derivation a daemon that builds only as build accounts runs where
    -- the group of build accounts is named.
    ServiceBuildsInSlots
  | -- | The derivation whose builder writes the ID of the console host that
    -- serves it and what its own token holds of the two privileges that
    -- start a process as another account.
    ConsoleHostOutput
  | -- | The derivation built under sandbox = true, whose builder writes its
    -- account and the container it runs in.
    ContainedOutput
  | -- | The same, built for a client the daemon does not trust.
    UntrustedOutput
  | -- | The derivation whose build plants a tree at 'PlantedOutput' and
    -- fails, registering nothing.
    PlantingOutput
  | -- | The derivation whose output path a build of another derivation
    -- planted a tree at, which its own build moves aside.
    PlantedOutput
  | -- | The fixed-output derivation whose builder writes its payload only
    -- where it runs in a container that holds @internetClient@ and
    -- connects.
    ContainedFixedOutput
  | -- | The derivation whose build ends while a process of its own logon
    -- session that the service cannot open holds the output open for
    -- writing, so that the output is registered from a copy.
    PrivateCopyOutput
  | -- | The derivation whose build ends with its logon session, so that no
    -- slot waits, and whose output is registered from a copy all the same.
    EndedSessionOutput
  | -- | The derivation whose builder gives a file of its output a second
    -- name.
    LinkedOutput
  deriving (Eq, Show, Enum, Bounded)

-- | The length of the hash part of a store path.
storeHashPartLength :: Int
storeHashPartLength = 32

-- | How many digits a named output's hash part is made of, which are
-- characters of the store hash alphabet.  The pairs of two different digits
-- number 'digitCount' times one fewer, which bounds the constructors of
-- 'NamedOutput'.
digitCount :: Int
digitCount = 10

-- | The hash part of a named output: two different digits, repeated to the
-- length of a hash part.  The pair is the constructor's position counted
-- as a first digit and how far past it the second is, so no two
-- constructors have the same pair, and a pair of different digits is never
-- the one character repeated that a letter's path is.
namedHashPart :: NamedOutput -> Text
namedHashPart named = T.replicate (storeHashPartLength `div` 2) (T.pack [digit first, digit second])
  where
    position = fromEnum named
    first = position `mod` digitCount
    second = (first + 1 + position `div` digitCount) `mod` digitCount
    digit offset = chr (ord '0' + offset)

-- | What the fetching builder writes where the connection was not made: the
-- word and the outcome the attempt came to, 'Nothing' where the call that
-- makes it failed.
refusedOutput :: Maybe CULong -> BS.ByteString
refusedOutput outcome = BS8.pack ("refused " <> maybe "without an outcome" show outcome)

-- | Run an action with a listener on the loopback address, given its port,
-- which a build tries to connect to.  Its connections wait to be accepted,
-- and none is: a connection is made once the system queues it.
withLoopbackListener :: (CULong -> IO a) -> IO a
withLoopbackListener use = bracket open (c_net_listen_close . fst) (use . snd)
  where
    open = alloca $ \portOut -> alloca $ \handleOut -> do
      succeeded "listening on the loopback address" =<< c_net_listen portOut handleOut
      (,) <$> peek handleOut <*> peek portOut

-- | What an attempt to reach the network came to, made by this process: the
-- outcome of the attempt, 0 where it connected or was answered and the error
-- that ended it otherwise, or the error of the call that kept it from being
-- made.
reachedBy :: (Ptr CULong -> IO CULong) -> IO (Either CULong CULong)
reachedBy call = alloca $ \outcomeOut -> do
  ran <- call outcomeOut
  if ran == 0 then Right <$> peek outcomeOut else pure (Left ran)

-- | 'reachedBy' for a call that takes the address and the port it is to reach.
reachingBy :: (CString -> CString -> Ptr CULong -> IO CULong) -> String -> String -> IO (Either CULong CULong)
reachingBy call host port = withCString host $ \narrowHost -> withCString port $ \narrowPort -> reachedBy (call narrowHost narrowPort)

-- | 'withLoopbackListener' on the IPv6 loopback address, which gives
-- 'noIPv6Listener' where the machine cannot listen on it, except on CI,
-- whose runners have it and where a missing listener would leave the IPv6
-- layers untried: there it fails the run.
withLoopbackListener6 :: (CULong -> IO a) -> IO a
withLoopbackListener6 use = alloca $ \portOut -> alloca $ \handleOut -> do
  code <- c_net_listen6 portOut handleOut
  if code == 0
    then do
      handle <- peek handleOut
      port <- peek portOut
      use port `finally` c_net_listen_close handle
    else do
      onCi <- isJust <$> lookupEnv ciVariable
      if onCi
        then ioError (userError ("no listener on the IPv6 loopback address, which a CI runner has: Winsock error " <> show code))
        else do
          putStrLn ("  no listener on the IPv6 loopback address: Winsock error " <> show code)
          use noIPv6Listener

-- | The environment variable GitHub Actions sets for every step of a run.
ciVariable :: String
ciVariable = "GITHUB_ACTIONS"

-- | Run an action given the path, through the machine's own network share,
-- of a file that every account may read, or the empty path where the share
-- could not be made, and the share and the file removed after it however it
-- ends.  The path names the loopback address, so what reads it reaches the
-- machine through the SMB client and not through a socket of its own.
withSmbShare :: Text -> (FilePath -> IO a) -> IO a
withSmbShare tag use = do
  systemRoot <- fromMaybe defaultSystemRoot <$> lookupEnv "SystemRoot"
  let directory = takeDrive systemRoot </> ("nova-nix-share-" <> T.unpack tag)
      name = shareNamePrefix <> T.unpack tag
      unc = "\\\\" <> loopbackAddress <> "\\" <> name <> "\\" <> shareFileName
      net arguments = Proc.readProcessWithExitCode "net" arguments ""
      sharing = do
        Dir.createDirectoryIfMissing True directory
        BS.writeFile (directory </> shareFileName) (BS8.pack shareFileContents)
        net ["share", name <> "=" <> directory, "/GRANT:Everyone,READ"]
      unsharing = do
        _ <- try (net ["share", name, "/delete"]) :: IO (Either IOException (ExitCode, String, String))
        removed <- try (Dir.removePathForcibly directory)
        either (\failure -> putStrLn ("  removing " <> directory <> ": " <> show (failure :: IOException))) pure removed
  made <- try sharing
  case made of
    Right (ExitSuccess, _, _) -> use unc `finally` unsharing
    Right (code, output, errors) -> do
      putStrLn ("  sharing " <> directory <> " ended with " <> show code <> ": " <> output <> errors)
      unsharing
      use ""
    Left (failure :: IOException) -> do
      putStrLn ("  sharing " <> directory <> ": " <> show failure)
      unsharing
      use ""

-- | What the service asks of the administrator's run, which alone may
-- change the filtering engine: the rule's parts taken out of it, and put
-- back.
data RuleRequest = WithdrawRule | RestoreRule
  deriving (Eq, Show, Read)

-- | The files a request and its answer are written in, in the checks'
-- directory, which the request's number names.
requestFileName, answerFileName :: Int -> FilePath
requestFileName number = "ask-" <> show number
answerFileName number = "answer-" <> show number

-- | The number a request's file name holds, where it is one.
requestNumber :: FilePath -> Maybe Int
requestNumber name = stripPrefix "ask-" name >>= readMaybe

-- | The words an answer holds where the request was carried out.
requestDone :: BS.ByteString
requestDone = "done"

-- | How often the administrator's run looks for a request, and how long
-- the service waits for its answer.
requestPollMicros, requestAnswerMicros :: Int
requestPollMicros = 200 * 1000
requestAnswerMicros = 5 * 60 * 1000000

-- | Carry out the requests the service writes in the checks' directory, one
-- after the other and each once, for as long as this runs: take the rule's
-- parts out of the engine, where it asks, and add those it lacks, readable
-- by the account with the second SID, which is the service's, where it
-- asks for them back.  What failed is the answer.
answerRequests :: FilePath -> Sid -> Sid -> IO ()
answerRequests root group reader = go Set.empty
  where
    go answered = do
      names <- Dir.listDirectory root
      let pending = sort [number | Just number <- map requestNumber names, number `Set.notMember` answered]
      traverse_ answer pending
      threadDelay requestPollMicros
      go (answered <> Set.fromList pending)
    answer number = do
      asked <- readMaybe . BS8.unpack <$> BS.readFile (root </> requestFileName number)
      outcome <- try (maybe (ioError (userError "a request that is not one")) carryOut asked)
      writeWhole (root </> answerFileName number) (either (\(failure :: IOException) -> TE.encodeUtf8 (T.pack (show failure))) (const requestDone) outcome)
    carryOut request = case request of
      WithdrawRule -> surveyRule Nothing >>= either (ioError . userError . T.unpack) (removeRule . presentParts)
      RestoreRule -> do
        principals <- afdPrincipals >>= either (ioError . userError . T.unpack) pure
        void (addRule group (ruleAddition principals emptyRule) reader)

-- | Ask the administrator's run to change the filtering engine, and wait
-- for its answer: 'Nothing' where it was done, or why it was not.
askAdministrator :: Fixture -> RuleRequest -> IO (Maybe Text)
askAdministrator fixture request = do
  number <- nextRun fixture
  let answer = fxRoot fixture </> answerFileName number
  writeWhole (fxRoot fixture </> requestFileName number) (BS8.pack (show request))
  answered <- waitUntilWithin requestAnswerMicros (Dir.doesFileExist answer)
  if answered
    then (\held -> if held == requestDone then Nothing else Just (TE.decodeUtf8Lenient held)) <$> BS.readFile answer
    else pure (Just "the administrator's run did not answer")

-- | Run an action with the rule's filters taken out of the engine, and put
-- back after it however it ends.  The reason where they could not be taken
-- out, which the action then does not run for.
withRuleWithdrawn :: Fixture -> IO a -> IO (Either Text a)
withRuleWithdrawn fixture action = do
  withdrawn <- askAdministrator fixture WithdrawRule
  case withdrawn of
    Just reason -> pure (Left ("taking the rule out of the engine: " <> reason))
    Nothing -> (Right <$> action) `finally` (askAdministrator fixture RestoreRule >>= traverse_ (\reason -> putStrLn ("  putting the rule back: " <> T.unpack reason)))

-- | Which loopback address a listener is on, and what the machine calls it.
data Family = IPv4 | IPv6
  deriving (Eq, Show, Enum, Bounded)

-- | The words, the argument a builder operation takes and the loopback
-- address of a family.
familyWords, familyArgument, familyLoopback :: Family -> String
familyWords family = case family of
  IPv4 -> "IPv4"
  IPv6 -> "IPv6"
familyArgument family = case family of
  IPv4 -> "4"
  IPv6 -> "6"
familyLoopback family = case family of
  IPv4 -> loopbackAddress
  IPv6 -> loopbackAddress6

-- | The tokens a thread of a build impersonates, in the order of the macros
-- the C side numbers them by: the anonymous token, the build's own with
-- every group and the user made deny-only, and the build's own at Untrusted
-- integrity.
data Impersonated = AnonymousToken | EveryGroupDenyOnly | UntrustedLevel
  deriving (Eq, Show, Enum, Bounded)

-- | The words and the argument of a token a builder operation takes.
impersonatedWords, impersonatedArgument :: Impersonated -> String
impersonatedWords token = case token of
  AnonymousToken -> "the anonymous token"
  EveryGroupDenyOnly -> "its own token with every group and the user deny-only"
  UntrustedLevel -> "its own token at Untrusted integrity"
impersonatedArgument token = case token of
  AnonymousToken -> "anonymous"
  EveryGroupDenyOnly -> "deny-only"
  UntrustedLevel -> "untrusted"

-- | Whether the thread makes its socket before it takes the token, as the
-- build, or after, as the token.
data SocketMadeBy = MadeByBuild | MadeByToken
  deriving (Eq, Show, Enum, Bounded)

-- | The words and the argument of who made the socket.
madeByWords, madeByArgument :: SocketMadeBy -> String
madeByWords made = case made of
  MadeByBuild -> "the build, and connects as the token"
  MadeByToken -> "the token"
madeByArgument made = case made of
  MadeByBuild -> "build"
  MadeByToken -> "token"

-- | The datagram sockets an attempt makes, in the order of the macros the C
-- side numbers them by: one bound to every address, one that has joined a
-- multicast group and sends to it, and one that sends to the limited
-- broadcast address; each receives what it sent where the machine delivers
-- it.
data DatagramKind = BindOnly | MulticastGroup | LimitedBroadcast
  deriving (Eq, Show, Enum, Bounded)

-- | The words and the argument of a datagram socket.
datagramWords, datagramArgument :: DatagramKind -> String
datagramWords kind = case kind of
  BindOnly -> "bind to every address"
  MulticastGroup -> "bind to every address and receive a multicast datagram"
  LimitedBroadcast -> "bind to every address and receive a broadcast datagram"
datagramArgument kind = case kind of
  BindOnly -> "bind"
  MulticastGroup -> "multicast"
  LimitedBroadcast -> "broadcast"

-- | The changes to the network rule an attempt makes as an account that
-- may not, in the order of the macros the C side numbers them by.
data RuleChange = DeleteFilter | ReplaceAccessList | AddFilter
  deriving (Eq, Show, Enum, Bounded)

-- | The argument of a change a builder operation takes.
changeArgument :: RuleChange -> String
changeArgument change = case change of
  DeleteFilter -> "delete"
  ReplaceAccessList -> "access-list"
  AddFilter -> "add"

-- | The kinds of AppContainer a child is run in: the ordinary kind, which
-- holds the package group every AppContainer does, and the less privileged
-- kind, which does not.
data ContainerKind = PlainContainer | LessPrivilegedContainer
  deriving (Eq, Show, Enum, Bounded)

-- | The flag the C side is given for a kind of container: 1 for the less
-- privileged kind.
containerFlag :: ContainerKind -> CInt
containerFlag kind = case kind of
  PlainContainer -> 0
  LessPrivilegedContainer -> 1

-- | The words and the argument of a kind of AppContainer.
containerWords, containerArgument :: ContainerKind -> String
containerWords kind = case kind of
  PlainContainer -> "an AppContainer with the internet capability"
  LessPrivilegedContainer -> "a less privileged AppContainer with the internet capability"
containerArgument kind = case kind of
  PlainContainer -> "plain"
  LessPrivilegedContainer -> "less-privileged"

-- | What a listener that a build holds met: what the build's attempt to
-- listen came to, the port it listened at or the error that refused it;
-- what the service's attempt to connect to it came to; and what the
-- build's accept came to afterwards.  Each is 'Nothing' where it did not
-- happen.
data Held = Held
  { heldListening :: !(Maybe (Either CULong Int)),
    heldConnected :: !(Maybe (Either CULong CULong)),
    heldAccepted :: !(Maybe CULong)
  }
  deriving (Eq, Show)

-- | The errors that say an account was denied access: the Win32 one and
-- the HRESULT of it.
accessDeniedCodes :: [CULong]
accessDeniedCodes = [5, 0x80070005]

-- | What a build account can reach, an ordinary slot's and a fixed-output
-- slot's through the same operation: the fixed-output slot is the control,
-- which reaches what the rule keeps the ordinary one from, so what the
-- ordinary slot is refused is the rule's doing and not a network that is
-- down.  What a build may do to shed what the rule matches it by is tried
-- too, each by what it answers, and what the rule is not meant to stop is
-- asserted as the documentation says it is.
networkChecks :: Fixture -> ServiceChecks -> Slot -> Slot -> IO [Bool]
networkChecks fixture checks ordinary fixedOutput = do
  putStrLn "builder/sandbox-windows-network"
  builders <- buildersGroupSid
  fixedOutputGroup <- groupSidNamed fixedOutputGroupName
  sequence $
    [ differing "a connection over TCP to a public IPv4 address" ["net-tcp", publicIPv4, httpsPort],
      datagramToResolver,
      differing "a connection to a listener on the loopback address that another account holds" ["net-tcp", loopbackAddress, show (scListenerPort checks)],
      differing "a connection to a listener of its own on the loopback address" ["net-own", familyArgument IPv4],
      differingOver6 "a connection to a listener on the IPv6 loopback address that another account holds" ["net-tcp", loopbackAddress6, show (scListenerPort6 checks)],
      differingOver6 "a connection to a listener of its own on the IPv6 loopback address" ["net-own", familyArgument IPv6]
    ]
      <> [heldListener family | family <- [minBound .. maxBound]]
      <> [datagram kind | kind <- [minBound .. maxBound]]
      <> [ echoRequest,
           runTestM "a build whose child has the build accounts' group made deny-only cannot connect over TCP to a public IPv4 address, and a fixed-output slot's build whose child has its group made deny-only can" $ do
             blocked <- reach ordinary ["net-restricted", T.unpack (sidText builders), publicIPv4, httpsPort]
             open <- reach fixedOutput ["net-restricted", T.unpack (sidText fixedOutputGroup), publicIPv4, httpsPort]
             pure (blockedWhereOpen blocked open)
         ]
      <> [impersonation token made | token <- [minBound .. maxBound], made <- [minBound .. maxBound]]
      <> [container kind | kind <- [minBound .. maxBound]]
      <> [ runTestM "the test service's own account reaches a public IPv4 address, and its name resolution, which the DNS Client service answers, works" $ do
             connected <- reachingBy c_net_tcp publicIPv4 httpsPort
             resolved <- withCString resolvedName (reachedBy . c_net_resolve)
             pure $
               assertEqual "the service's connection" (Right 0) connected
                 `andThen` assertEqual "the service's name resolution" (Right 0) resolved,
           runTestM "a slot's build and the service are each refused, as access denied, deleting a filter of the network rule, replacing its access list and adding a filter to the rule's sub-layer" $ do
             fromSlot <- traverse (\change -> (,) change <$> reach ordinary ["net-change", changeArgument change]) [minBound .. maxBound]
             fromService <- traverse (\change -> (,) change <$> reachedBy (c_net_change (changeCode change))) [minBound .. maxBound]
             pure $
               assertEqual ("a slot's build, which answered " <> T.pack (show fromSlot)) [] [change | (change, outcome) <- fromSlot, maybe True (`notElem` accessDeniedCodes) outcome]
                 `andThen` assertEqual ("the service, which answered " <> T.pack (show fromService)) [] [change | (change, outcome) <- fromService, either (const True) (`notElem` accessDeniedCodes) outcome]
         ]
  where
    reach slot operation = attempt <$> runBuilder fixture slot id operation
    differing what operation = runTestM ("an ordinary slot's build cannot make " <> what <> ", which a fixed-output slot's build can") (differingResult operation)
    differingResult operation = blockedWhereOpen <$> reach ordinary operation <*> reach fixedOutput operation
    blockedWhereOpen = answeringWhereOpen blockedByRule
    -- What the ordinary slot's attempt answers where the rule stops it, and
    -- the fixed-output slot's where nothing does.
    answeringWhereOpen expected blocked open =
      assertEqual "the fixed-output slot's attempt" (Just 0) open
        `andThen` assertEqual ("the ordinary slot's attempt, which answered " <> T.pack (show blocked) <> " where the rule answers " <> T.pack (show expected)) (Just expected) blocked
    -- The IPv6 loopback address is what the machine has or not: a CI runner
    -- has it, and a machine without it reports the layers untried.
    differingOver6 what operation
      | scListenerPort6 checks == noIPv6Listener = runTestM ("an ordinary slot's build cannot make " <> what <> ", which a fixed-output slot's build can") (noted "the machine has no IPv6 loopback address to listen on, so the IPv6 layers were not tried")
      | otherwise = differing what operation
    -- A build that holds a listener, which the service connects to and the
    -- build then accepts on: an ordinary slot's build cannot bind its
    -- socket, so it has no listener to connect to and accepts nothing, and
    -- a fixed-output slot's build listens, is connected to and accepts the
    -- connection.
    heldListener family =
      runTestM ("a listener that an ordinary slot's build holds on the " <> T.pack (familyWords family) <> " loopback address cannot be made, which a fixed-output slot's build can, and the service's connection to it is accepted") $
        if family == IPv6 && scListenerPort6 checks == noIPv6Listener
          then noted "the machine has no IPv6 loopback address to listen on, so the IPv6 layers were not tried"
          else do
            refused <- heldBy ordinary family
            allowed <- heldBy fixedOutput family
            pure $
              assertEqual ("a fixed-output slot's build listened, which " <> T.pack (show allowed)) True (maybe False (either (const False) (const True)) (heldListening allowed))
                `andThen` assertEqual "the service's connection to it" (Just (Right 0)) (heldConnected allowed)
                `andThen` assertEqual "its accept" (Just 0) (heldAccepted allowed)
                `andThen` assertEqual ("an ordinary slot's build, which listened " <> T.pack (show refused) <> " where the rule's block answers " <> T.pack (show blockedByRule)) (Just (Left blockedByRule)) (heldListening refused)
                `andThen` assertEqual "a connection to it" Nothing (heldConnected refused)
                `andThen` assertEqual "its accept, which saw none" Nothing (heldAccepted refused)
    heldBy holder family = do
      number <- nextRun fixture
      let held = slotBuildDir holder </> ("listener-" <> show number)
          release = held <> ".release"
      withAsync (runBuilder fixture holder id ["net-hold", familyArgument family, held, release]) $ \build -> do
        said <- waitUntil (Dir.doesFileExist held)
        listening <- if said then listeningOf . BS8.unpack <$> BS.readFile held else pure Nothing
        connected <- case listening of
          Just (Right port) -> Just <$> reachingBy c_net_tcp (familyLoopback family) (show port)
          _ -> pure Nothing
        BS.writeFile release ""
        run <- timeout startWaitMicros (wait build)
        pure (Held listening connected (run >>= logged "accepted" >>= readMaybe . BS8.unpack))
    listeningOf text = case words text of
      ["port", port] -> Right <$> readMaybe port
      ["refused", code] -> Left <$> readMaybe code
      _ -> Nothing
    -- The datagram is sent from a socket that was never bound, so the send
    -- makes the bind, which the rule blocks.
    datagramToResolver = runTestM "an ordinary slot's build cannot send a datagram from a socket it never bound to a public resolver, which a fixed-output slot's build can, and which answers it" $ do
      blocked <- reach ordinary ["net-udp", publicResolver, dnsPort]
      open <- reach fixedOutput ["net-udp", publicResolver, dnsPort]
      pure (answeringWhereOpen blockedImplicitBind blocked open)
    datagram kind = runTestM ("a datagram socket of an ordinary slot's build cannot " <> T.pack (datagramWords kind) <> ", which a fixed-output slot's build can") $ do
      blocked <- reach ordinary ["net-datagram", datagramArgument kind]
      open <- reach fixedOutput ["net-datagram", datagramArgument kind]
      case kind of
        BindOnly -> pure (blockedWhereOpen blocked open)
        _ -> do
          putStrLn ("  NOTE  a fixed-output slot's datagram socket, which receives what it sends where the machine delivers it, answered " <> show open)
          pure (assertEqual ("the ordinary slot's socket, which the bind filters refuse before it can receive, answered " <> T.pack (show blocked)) (Just blockedByRule) blocked)
    -- An echo request goes through no socket of the caller's, so the check
    -- asks whether the filters see it at all.  It goes to the loopback
    -- address, which every runner has and which the rule closes to an
    -- ordinary slot, so the service's request and a fixed-output slot's are
    -- replied to and an ordinary slot's is not.
    -- The system refuses an echo request to a slot of either pool, and
    -- answers the service's, so the rule is not what stops it and the check
    -- shows no more of the rule than that the request gets no reply.
    echoRequest = runTestM "an echo request from a slot's build to the loopback address is refused as access denied, for a slot of either pool, and the service's request is answered" $ do
      fromService <- withCString loopbackAddress (reachedBy . c_net_echo)
      fromOrdinary <- reach ordinary ["net-echo", loopbackAddress]
      fromFixedOutput <- reach fixedOutput ["net-echo", loopbackAddress]
      let said = "the service's request answered " <> T.pack (show fromService) <> ", an ordinary slot's " <> T.pack (show fromOrdinary) <> ", a fixed-output slot's " <> T.pack (show fromFixedOutput)
      pure $
        assertEqual ("the service's request, where " <> said) (Right 0) fromService
          `andThen` assertEqual ("an ordinary slot's request, where " <> said) (Just accessDenied) fromOrdinary
          `andThen` assertEqual ("a fixed-output slot's request, where " <> said) (Just accessDenied) fromFixedOutput
    impersonation token made = runTestM ("a thread of an ordinary slot's build that impersonates " <> T.pack (impersonatedWords token) <> " and makes its socket as " <> T.pack (madeByWords made) <> " cannot connect over TCP to a public IPv4 address") $ do
      blocked <- reach ordinary ["net-impersonating", impersonatedArgument token, madeByArgument made, publicIPv4, httpsPort]
      let wanted = cannotConnectAnswers token made
      pure (assertEqual ("the attempt, which answered " <> T.pack (show blocked) <> " where the answers that say it could not connect are " <> T.pack (show wanted)) True (maybe False (`elem` wanted) blocked))
    -- The rule's block is what stops a connection.  A token that is not
    -- among the socket driver's principals, which the anonymous token and
    -- one whose groups are all deny-only are not, cannot make a socket where
    -- the thread makes it as the token, so there the socket's refusal is
    -- the other answer.
    cannotConnectAnswers token made = case (token, made) of
      (UntrustedLevel, _) -> [blockedByRule]
      (_, MadeByBuild) -> [blockedByRule]
      (_, MadeByToken) -> [blockedByRule, socketRefusedForToken]
    -- The system refuses a slot's build the child in an AppContainer, with
    -- access denied from the call that creates the process, whichever pool
    -- the slot is of and whether the container is the less privileged
    -- kind, so a build has no container to take its network through.  The
    -- builder runs with the environment of a build that names its profile
    -- directories, which the system needs to start a process in an
    -- AppContainer from it, and the answer to wait for is the one it gives
    -- once it has them.  The service's own child in the same container is
    -- run for the note: it says whether a container starts where the caller
    -- is no slot.
    container kind = runTestM ("a build's child in " <> T.pack (containerWords kind) <> " is refused as access denied, for a slot of either pool") $ do
      let inContainer slot = runBuilder fixture slot (\plan -> plan {Sandbox.windowsPlanEnvironment = profileEnvironment fixture slot [system32 fixture]}) ["net-container", containerArgument kind]
      fromOrdinary <- inContainer ordinary
      fromFixedOutput <- inContainer fixedOutput
      fromService <- withCWString containerUrl $ \wide -> reachedBy (c_net_container wide (containerFlag kind))
      putStrLn ("  NOTE  the service's child in the same container, which is another account's, " <> either (\code -> "failed with " <> show code) (\code -> "ended with " <> show code) fromService)
      let said = "an ordinary slot's child " <> describeAttempt fromOrdinary <> ", a fixed-output slot's " <> describeAttempt fromFixedOutput
          refused label run = assertEqual (label <> " child, where " <> said) (Just (BS8.pack (show accessDenied))) (logged "setup" run)
      pure (refused "an ordinary slot's" fromOrdinary `andThen` refused "a fixed-output slot's" fromFixedOutput)

-- | What a run's builder said of its attempt, in words: the outcome it
-- reached, or the error of the call that made the attempt where that
-- failed, or that it was not made.
describeAttempt :: Run -> Text
describeAttempt run = maybe (maybe "the attempt was not made" (\setup -> "its setup failed with " <> TE.decodeUtf8 setup) (logged "setup" run)) (\outcome -> "answered " <> T.pack (show outcome)) (attempt run)

-- | The checks of what the system does for a build that is not a socket of
-- the build's own: name resolution, which the DNS Client service answers,
-- and a read over SMB, which the system refuses a slot of either pool, and
-- so not the rule.  They run as accounts no other check uses, since what the
-- system's services hold of the account that asked may outlive the
-- check, a logon session among it, and a later build's look at the
-- account's sessions refuses the slot for one it did not make.
systemChecks :: Fixture -> ServiceChecks -> Slot -> Slot -> IO [Bool]
systemChecks fixture checks ordinary fixedOutput = do
  putStrLn "builder/sandbox-windows-system"
  sequence
    [ runTestM "name resolution from an ordinary slot's build, which the DNS Client service answers for any name, works, as the rule leaves it open" $ do
        run <- runBuilder fixture ordinary id ["net-resolve", resolvedName]
        pure (assertEqual ("name resolution from an ordinary slot's build, which " <> describeAttempt run) (Just 0) (attempt run)),
      runTestM "a file read over SMB from the loopback address is refused to a slot's build, as network access denied, for a slot of either pool" $
        case scSharePath checks of
          "" -> pure (Fail "the machine made no share, so no read over SMB was tried")
          share -> do
            fromOrdinary <- runBuilder fixture ordinary id ["open", share]
            fromFixedOutput <- runBuilder fixture fixedOutput id ["open", share]
            let said = "an ordinary slot's build " <> describeAttempt fromOrdinary <> ", a fixed-output slot's " <> describeAttempt fromFixedOutput
            pure $
              assertEqual ("a file read over SMB from the loopback address, which " <> said) (Just networkAccessDenied) (attempt fromOrdinary)
                `andThen` assertEqual ("a file read over SMB from the loopback address, which " <> said) (Just networkAccessDenied) (attempt fromFixedOutput)
    ]

-- | The number a change is given to the C side by.
changeCode :: RuleChange -> CInt
changeCode = fromIntegral . fromEnum

-- | Report what was found, which no outcome of fails the checks.
noted :: Text -> IO TestResult
noted message = Pass <$ putStrLn ("  NOTE  " <> T.unpack message)

-- | The checks of what an install gives the store's directory: laid out as a
-- store that names only the first pool's group, which a store made before
-- the second pool's group was has, it is refused for the second pool's
-- builds; given what the install gives it, it names both groups, with the
-- owner, list and label of a store the service makes, and is refused for
-- neither pool; handed back by an uninstall it names neither group and has
-- no label, and a directory changed since is left as it is.  The refusal
-- asked is the one a slot's logon asks.  They run
-- in the administrator's run: the install gives the directory the list that
-- names the daemon's own service and Administrators as its owner, which the
-- test service is neither of.
storeDirectoryChecks :: Text -> IO [Bool]
storeDirectoryChecks tag = do
  putStrLn "builder/store-directory-reset"
  builders <- buildersGroupSid
  fixedOutput <- groupSidNamed fixedOutputGroupName
  systemRoot <- fromMaybe defaultSystemRoot <$> lookupEnv "SystemRoot"
  let directory = takeDrive systemRoot </> ("nova-nix-store-reset-" <> T.unpack tag)
      both = [builders, fixedOutput]
      removeDirectory = do
        removed <- try (Dir.removePathForcibly directory)
        either (\failure -> putStrLn ("  removing " <> directory <> ": " <> show (failure :: IOException))) pure removed
  bracket_ (Dir.createDirectoryIfMissing True directory) removeDirectory $ do
    void (resetStoreDirectory directory [builders])
    narrowFixedOutput <- storeSlotsRefusal fixedOutput directory
    narrowOrdinary <- storeSlotsRefusal builders directory
    void (resetStoreDirectory directory both)
    wideFixedOutput <- storeSlotsRefusal fixedOutput directory
    wideOrdinary <- storeSlotsRefusal builders directory
    layout <- readStoreDirectory directory
    let handBack = either (\(failure :: IOException) -> Left (T.pack (show failure))) Right <$> try (handBackStoreDirectory directory both)
    handedBack <- handBack
    handedLayout <- readStoreDirectory directory
    handedBackAgain <- handBack
    againLayout <- readStoreDirectory directory
    sequence
      [ runTestM "a store's directory that names only the build accounts' group is refused for the fixed-output pool's builds, and not for the ordinary pool's"
          $ pure
          $ assertEqual "the fixed-output pool's, which said" True (maybe False (T.isInfixOf (T.pack directory)) narrowFixedOutput)
            `andThen` assertEqual "the ordinary pool's" Nothing narrowOrdinary,
        runTestM "an install gives that directory the owner, list and label that name both groups, so that neither pool's builds are refused"
          $ pure
          $ assertEqual "the layout" (Just (storeDirectorySecurity both, True)) layout
            `andThen` assertEqual "the fixed-output pool's" Nothing wideFixedOutput
            `andThen` assertEqual "the ordinary pool's" Nothing wideOrdinary,
        runTestM "an uninstall takes both groups' entries and the label off that directory, leaving the layout of a store that names no group, and leaves a directory that has changed since as it is, saying so"
          $ pure
          $ assertEqual "the hand back" (Right ()) handedBack
            `andThen` assertEqual "the layout" (Just (storeDirectorySecurity [], False)) handedLayout
            `andThen` assertEqual "a hand back of a directory that no longer has what the install gave it, which said" True (either (T.isInfixOf "no longer has") (const False) handedBackAgain)
            `andThen` assertEqual "the layout it is left with" handedLayout againLayout
      ]

-- | The privileges a walk of a store enables.
walkPrivilegeNames :: [Text]
walkPrivilegeNames = ["SeBackupPrivilege", "SeRestorePrivilege"]

-- | What a token holds of a privilege.
data PrivilegeState = PrivilegeLacking | PrivilegeDisabled | PrivilegeEnabled | PrivilegeUnread
  deriving (Eq, Show)

-- | The state of each of the walk's privileges in this process's token, as
-- 'ownPrivilegeState' reads it.
walkPrivilegeStates :: IO [PrivilegeState]
walkPrivilegeStates = traverse (fmap stateOf . ownPrivilegeState . T.unpack) walkPrivilegeNames
  where
    stateOf :: CInt -> PrivilegeState
    stateOf code = case code of
      0 -> PrivilegeLacking
      1 -> PrivilegeDisabled
      2 -> PrivilegeEnabled
      _ -> PrivilegeUnread

-- | Run the action with each of the walk's privileges in this process's
-- token as given, and put each as it was found after it, however it ends,
-- and when the first is set and the second cannot be, the first too.  A
-- privilege the token does not hold fails the call.
withPrivilegeStates :: [PrivilegeState] -> IO a -> IO a
withPrivilegeStates wanted action = do
  found <- walkPrivilegeStates
  bracket_ (setStates wanted `onException` setStates found) (setStates found) action
  where
    setStates = traverse_ set . zip walkPrivilegeNames
    set (name, state) = withCWString (T.unpack name) $ \wide ->
      succeeded ("setting " <> T.unpack name) =<< c_set_own_privilege wide (if state == PrivilegeEnabled then 1 else 0)

-- | The checks of what a walk of a store does to the privileges it enables
-- ('withWalkPrivileges'): both are enabled while the action runs, and the
-- token has them as it had them after the action returns and after it
-- fails, the action's own failure being what the caller gets.  The token
-- has them disabled when the walk starts, whatever the process's own were.
-- A process whose token does not hold both cannot show this, and the checks
-- say so.
walkPrivilegeChecks :: IO [Bool]
walkPrivilegeChecks = do
  putStrLn "store/walk-privileges"
  found <- walkPrivilegeStates
  if PrivilegeLacking `elem` found || PrivilegeUnread `elem` found
    then [] <$ putStrLn ("  SKIP  this token holds the walk's privileges as " <> show found <> ", so what a walk does to them cannot be checked")
    else withPrivilegeStates [PrivilegeDisabled, PrivilegeDisabled] $ do
      insideReturned <- newIORef []
      returned <- try (withWalkPrivileges (walkPrivilegeStates >>= writeIORef insideReturned))
      afterReturned <- walkPrivilegeStates
      insideFailed <- newIORef []
      failed <- try (withWalkPrivileges (walkPrivilegeStates >>= writeIORef insideFailed >> ioError (userError walkActionFailure) :: IO ()))
      afterFailed <- walkPrivilegeStates
      enabledReturned <- readIORef insideReturned
      enabledFailed <- readIORef insideFailed
      let shown = either (\(failure :: IOException) -> Left (T.pack (show failure))) Right
          disabled = [PrivilegeDisabled, PrivilegeDisabled]
          enabled = [PrivilegeEnabled, PrivilegeEnabled]
      sequence
        [ runTestM "a walk's privileges are enabled while its action runs and are disabled again once it returns"
            $ pure
            $ assertEqual "the action returned" (Right ()) (shown returned)
              `andThen` assertEqual "inside the walk" enabled enabledReturned
              `andThen` assertEqual "after it" disabled afterReturned,
          runTestM "a walk's privileges are enabled while its action runs and are disabled again once it fails, and its failure is the action's"
            $ pure
            $ assertEqual "the walk's failure" (Left (T.pack (show (userError walkActionFailure)))) (shown failed)
              `andThen` assertEqual "inside the walk" enabled enabledFailed
              `andThen` assertEqual "after it" disabled afterFailed
        ]

-- | What the action of a walk that fails fails with.
walkActionFailure :: String
walkActionFailure = "the action of the walk fails"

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
storeAccountChecks :: Fixture -> [Sid] -> Slot -> Slot -> IO [Bool]
storeAccountChecks fixture groups one two = do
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
      serviceOnlyTarget = base </> "service-only-target"
      refusedTree = store </> "junction-refused"
      linked = slLinked (fxSymlinks fixture)
      linkTarget = slTarget (fxSymlinks fixture)
      stuck = store </> "stuck"
      stuckInner = stuck </> "inner"
      multiple = store </> "multiple"
      paired = store </> "paired"
      beside = store </> "beside"
      canonicalFile = base </> "canonical-file"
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
      -- The stores of the checks of emptying the leftover directory: one
      -- the slot may make entries in, one whose leftover directory cannot be
      -- listed, one that has none and one whose removals fail as no I/O
      -- failure does.
      leftoverStore = base </> "leftover-store"
      -- The store of the check of the directory that holds the build
      -- directories.
      buildsStore = base </> "builds-store"
      unlistedStore = base </> "leftover-unlisted-store"
      absentStore = base </> "leftover-absent-store"
      defectStore = base </> "leftover-defect-store"
      recordingLogger = do
        said <- newIORef []
        pure (said, textLogger (\level message -> atomicModifyIORef' said (\earlier -> (earlier <> [(level, message)], ()))) (const (pure ())))
      -- A file a build planted at a path and closed to the service, which a
      -- slot holds an oplock on, and where the holder says it has it and
      -- is told to let go.
      heldRoot = store </> "held-root"
      heldRootSupport = store </> "held-root-support"
      heldRootMarker = heldRootSupport </> "held"
      heldRootRelease = base </> "held-root-release"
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
      -- A directory a build at the Low integrity level may point a junction
      -- at: the system lets it set one only to a directory it may write, so
      -- the directory gives the slot full control and carries the Low label
      -- that writing needs.
      slotWritable target = makeDirectory target (accountsSddl (fxService fixture) [slotSid one])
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
          allowing flags readControl ownerRightsSid,
          allowing flags readAndExecute (sidText storeCapability)
        ]
          <> [allowing flags readAndExecute (sidText group) | group <- groups]
      -- What the state directory grants, as 'accessSddl' writes it.
      stateEntries flags =
        [ allowing flags fileAllAccess service,
          allowing flags fileAllAccess localSystemSid,
          allowing flags fileAllAccess administratorsSid,
          allowing flags readAndExecute usersSid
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
      [ runTestM "where the machine has the build accounts' groups, a store's directory grants its entries to itself alone, each group and the capability of the builds' containers the right to create entries, and the capability the right to list it" $ do
          createStoreDirectory store
          carries
            "the store's DACL"
            True
            ( [ allowing itself fileAllAccess service,
                allowing itself fileAllAccess localSystemSid,
                allowing itself fileAllAccess administratorsSid,
                allowing itself readAndExecute usersSid,
                allowing itself createOnly (sidText storeCapability)
              ]
                <> [allowing itself createOnly (sidText group) | group <- groups]
                <> [allowing itself listOnly (sidText storeCapability)]
            )
            store,
        runTestM "the directory that holds the build directories is the state directory's, with the capability of the builds' containers given the right to list it, itself alone" $ do
          let state = stateDirectory buildsStore
              builds = state </> BuildDir.buildsDirName
          createStoreDirectory buildsStore
          createDirectoryWith StateAccess state
          createDirectoryWith BuildsAccess builds
          stateAfter <- carries "the state directory, which has no right of the kind" True (stateEntries passedDown) state
          buildsAfter <- carries "the directory that holds the build directories" True (stateEntries passedDown <> [allowing itself listOnly (sidText storeCapability)]) builds
          pure (stateAfter `andThen` buildsAfter),
        -- The entry of the slot's pool's group is the only one that lets a
        -- slot create in the store's directory, so a slot making its output
        -- there is the group entry standing for the account's.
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
              `andThen` assertEqual "an entry for the group" [] (filter ((`elem` map (Just . sidText) groups) . DirDacl.deSid) entries)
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
          slotWritable junctionTarget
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
        -- The system checks, as it sets a junction's data, that a caller at
        -- the Low integrity level may write the directory the junction
        -- leads to, so a build cannot lead one to the service's own.
        runTestM "a build at the Low integrity level cannot plant a junction to a directory it may not write, and the directory the junction would have been is not left" $ do
          Dir.createDirectoryIfMissing True serviceOnlyTarget
          made <- runBuilder fixture one id ["mkdir", refusedTree]
          planting <- runBuilder fixture one id ["junction", refusedTree </> "link", serviceOnlyTarget]
          left <- Dir.doesPathExist (refusedTree </> "link")
          removeTree refusedTree
          pure $
            assertEqual "the directory made" (Just 0) (attempt made)
              `andThen` refusedAttempt ("the junction", planting)
              `andThen` assertEqual "nothing is left where the junction was" False left,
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
          -- A build at the Low integrity level can link only to a file whose
          -- attributes it may write, which takes a grant in the file's access
          -- list and the Low label, so the file is one the service wrote and
          -- gave the slot both, as a file in a directory every account may
          -- write is.  The second name is made by the slot, as a build would.
          steps <- traverse (runBuilder fixture one id) [["mkdir", multiple], ["create", multiple </> "own"]]
          BS.writeFile (multiple </> "by-service") "the service wrote this"
          opened <- openedTo (multiple </> "by-service") (T.unpack service) (T.unpack (sidText (slotSid one)))
          labelled <- labelledLow (multiple </> "by-service")
          hardLinked <- runBuilder fixture one id ["hard-link", multiple </> "by-service-too", multiple </> "by-service"]
          refused <- canonicalizeOutput (slotOwner one) multiple
          removeTree multiple
          pure $
            assertEqual "the build's steps" [Just 0, Just 0] (map attempt steps)
              `andThen` assertEqual "giving the slot the right to write the file's attributes, Win32 error" 0 opened
              `andThen` assertEqual "giving the file the Low label, Win32 error" 0 labelled
              `andThen` assertEqual "the slot's hard link, Win32 error" (Just 0) (attempt hardLinked)
              `andThen` assertEqual "a file of the service's with two names is refused, by whichever name is reached first" True (refused `elem` map (Just . (multiple </>)) ["by-service", "by-service-too"]),
        runTestM "an output is the slot's to register where a file it owns has two names in it, in two directories" $ do
          let names = [paired </> "first", paired </> "sub" </> "second"]
          steps <- traverse (runBuilder fixture one id) [["mkdir", paired], ["create", paired </> "first"], ["mkdir", paired </> "sub"], ["hard-link", paired </> "sub" </> "second", paired </> "first"]]
          refused <- canonicalizeOutput (slotOwner one) paired
          owners <- traverse ownerOf names
          carried <- traverse (carries "a name's DACL" True (validEntries itself)) names
          removeTree paired
          pure $
            assertEqual "the build's steps" (replicate 4 (Just 0)) (map attempt steps)
              `andThen` assertEqual "a node refused" Nothing refused
              `andThen` assertEqual "the owner by each name" (map (const (Right (Just service))) names) owners
              `andThen` foldr andThen Pass carried,
        -- NTFS lists a directory in the order of its names, so the walk
        -- reaches the link before the slot's file by the first name and after
        -- both of the file's names by the second.  The file linked to is one
        -- the service made canonical itself, so that nothing but its identity
        -- tells it from a file of the output the walk has changed.
        runTestM "an output is refused for a link to a canonical file of the service's, reached before or after the two names of a file the slot owns" $ do
          BS.writeFile canonicalFile "the service wrote this"
          canonicalizeMetadata canonicalFile
          let refusedBeside name = do
                steps <- traverse (runBuilder fixture one id) [["mkdir", beside], ["create", beside </> "own"], ["hard-link", beside </> "own-too", beside </> "own"]]
                linking <- plantedHardLink (beside </> name) canonicalFile
                refused <- canonicalizeOutput (slotOwner one) beside
                removeTree beside
                pure $
                  assertEqual (T.pack name <> ": the build's steps") (replicate 3 (Just 0)) (map attempt steps)
                    `andThen` assertEqual (T.pack name <> ": the service's hard link, Win32 error") 0 linking
                    `andThen` assertEqual (T.pack name <> ": the node refused") (Just (beside </> name)) refused
          before <- refusedBeside "a-link"
          after <- refusedBeside "z-link"
          removeTree canonicalFile
          pure (before `andThen` after),
        runTestM "writing a file into a directory a build wrote to refuses a name the build took, a file or a junction, and writes nothing through it" $ do
          slotWritable writeTarget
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
          slotWritable rewriteTarget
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
          madeBySlot <- ownerOf placedSlot
          before <- traverse fileNames [placedSlot, placedService]
          traverse_ (\path -> placeFile testLogger path wanted) [placedSlot, placedService]
          after <- traverse fileNames [placedSlot, placedService]
          sealed <- traverse (canonicalAs readOnlyPermissions) [placedSlot, placedService]
          owners <- traverse ownerOf [placedSlot, placedService]
          bytes <- traverse BS.readFile [placedSlot, placedService]
          traverse_ removeTree [placedSlot, placedService]
          pure $
            assertEqual "the build's steps" [Just 0] (map attempt steps)
              `andThen` assertEqual "the slot owned the file it made" (Right (Just (sidOf one))) madeBySlot
              `andThen` assertEqual "the file the slot made is another file, and the one this process made is the same" [False, True] (zipWith (==) before after)
              `andThen` foldr andThen Pass sealed
              `andThen` assertEqual "both are the service's" [Right (Just service), Right (Just service)] owners
              `andThen` assertEqual "both hold the bytes" [wanted, wanted] bytes,
        runTestM "a tree the service cannot remove is moved aside under its name, and the path is free" $ do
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
        -- The store is the check's own, so that the leftover directory holds
        -- what this check puts there and nothing another check left.
        runTestM "the leftover directory is emptied: a tree moved aside that the service can remove goes, and one it cannot stays, named in a warning" $ do
          let kept = leftoverStore </> "kept-by-slot"
              keptInner = kept </> "inner"
              leftover = leftoverStore </> metaDirName </> "leftover"
              removable = leftover </> "removable"
          createStoreDirectory leftoverStore
          createDirectoryWith StateAccess (leftoverStore </> metaDirName)
          steps <- traverse (runBuilder fixture one id) [["mkdir", kept], ["mkdir", keptInner], ["create", keptInner </> "file"], ["lock", keptInner]]
          -- What the service moves aside as it clears a path, closed to it.
          cleared <- try (clearTree testLogger kept)
          Dir.createDirectoryIfMissing True (removable </> "inner")
          BS.writeFile (removable </> "inner" </> "file") "removable"
          (said, logger) <- recordingLogger
          emptyLeftover logger leftoverStore
          warnings <- readIORef said
          removableThere <- Dir.doesPathExist removable
          remaining <- Dir.listDirectory leftover
          -- What the slot closed is the slot's to remove.
          traverse_ (\entry -> runBuilder fixture one id ["remove-tree", leftover </> entry]) remaining
          pure $
            assertEqual "the build's steps" (replicate 4 (Just 0)) (map attempt steps)
              `andThen` assertEqual "moving the tree aside" (Right ()) (either (\(failure :: IOException) -> Left (T.pack (show failure))) Right cleared)
              `andThen` assertEqual "what the service can remove goes" False removableThere
              `andThen` assertEqual "what it cannot remove stays, under its name" [True] (map (T.isPrefixOf "kept-by-slot.leftover." . T.pack) remaining)
              `andThen` assertEqual "one warning, naming the tree that stays" [(LevelWarn, True)] (map (\(level, message) -> (level, any (\entry -> T.isInfixOf (T.pack (leftover </> entry)) message) remaining)) warnings),
        -- A leftover directory that cannot be listed is a warning that names
        -- it, not a failure that stops the service: one whose list grants
        -- the service nothing is there.
        runTestM "a leftover directory that cannot be listed is named in a warning, and the call returns" $ do
          let state = unlistedStore </> metaDirName
              leftover = state </> "leftover"
          Dir.createDirectoryIfMissing True state
          makeDirectory leftover "D:P(A;;FA;;;SY)"
          (said, logger) <- recordingLogger
          emptied <- try (emptyLeftover logger unlistedStore)
          warnings <- readIORef said
          setSddl leftover "D:P(A;;FA;;;OW)"
          Dir.removeDirectory leftover
          pure $
            assertEqual "the call" (Right ()) (either (\(failure :: IOException) -> Left (T.pack (show failure))) Right emptied)
              `andThen` assertEqual "one warning, naming the directory" [(LevelWarn, True)] (map (fmap (T.isInfixOf (T.pack leftover))) warnings),
        runTestM "a store with no leftover directory is emptied with no warning" $ do
          (said, logger) <- recordingLogger
          emptied <- try (emptyLeftover logger absentStore)
          warnings <- readIORef said
          pure $
            assertEqual "the call" (Right ()) (either (\(failure :: IOException) -> Left (T.pack (show failure))) Right emptied)
              `andThen` assertEqual "no warning" [] warnings,
        -- A removal that fails as no I/O failure does is a defect, which an
        -- error names, and the entries after it are removed; an interrupt of
        -- the thread that empties the directory is not one, and ends the call.
        runTestM "a removal in the leftover directory that fails with no I/O failure is named in an error and the entries after it are still removed, and an interrupt of the thread ends the call" $ do
          let leftover = defectStore </> metaDirName </> "leftover"
              defective = leftover </> "a-defective"
              removable = leftover </> "b-removable"
              removal entry
                | entry == defective = throwIO (ErrorCall "the removal broke")
                | otherwise = removeTree entry
          traverse_ (Dir.createDirectoryIfMissing True) [defective, removable </> "inner"]
          (said, logger) <- recordingLogger
          emptied <- try (emptyLeftoverWith removal logger defectStore)
          errors <- readIORef said
          removableThere <- Dir.doesPathExist removable
          defectiveThere <- Dir.doesPathExist defective
          interrupted <- try (emptyLeftoverWith (const (throwIO ThreadKilled)) logger defectStore)
          pure $
            assertEqual "the call" (Right ()) (either (\(failure :: SomeException) -> Left (T.pack (show failure))) Right emptied)
              `andThen` assertEqual "one error, naming the entry" [(LevelError, True)] (map (\(level, message) -> (level, T.isInfixOf (T.pack defective) message && T.isInfixOf "the removal broke" message)) errors)
              `andThen` assertEqual "the entry after it goes" False removableThere
              `andThen` assertEqual "the entry that failed stays" True defectiveThere
              `andThen` assertEqual "an interrupt" (Left ThreadKilled) (either (\(failure :: AsyncException) -> Left failure) Right interrupted),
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
          heldCallChecks fixture (HeldBySlot one) (heldPathsFor "removal") heldContent RemovesTree BoundedCall "removing a tree, held by a slot" (removing . pathsTree),
        -- The bound does not depend on the caller: a removal made with
        -- asynchronous exceptions masked, as the cleanups of a build are,
        -- ends as one that is not masked does, where a bound that is an
        -- exception thrown to the caller would never come.
        runTestM "removing a tree whose file a slot holds an oplock on, with exceptions masked, ends as it does unmasked" $
          heldCallChecks fixture (HeldBySlot one) (heldPathsFor "masked") heldContent RemovesTree BoundedCall "removing a tree with exceptions masked, held by a slot" (masked . removing . pathsTree),
        runTestM "removing a tree whose file the service's own account holds an oplock on ends within the wait the service allows, and fails naming the file only where it waited" $
          heldCallChecks fixture HeldByService (heldPathsFor "service") heldContent RemovesTree BoundedCall "removing a tree, held by the service's account" (removing . pathsTree),
        -- Making a file canonical is what the service does to a .drv that
        -- already exists and that any local account may read, so an account
        -- that holds an oplock on it must not hold the service up either.
        runTestM "making a file canonical while a slot holds an oplock on it ends within the wait the service allows, and fails naming the file only where it waited" $
          heldCallChecks fixture (HeldBySlot one) (heldPathsFor "metadata") heldContent ChangesFile BoundedCall "making a file canonical, held by a slot" (try . canonicalizeMetadata . pathsFile),
        -- Rewriting a store hash reads the file and writes it back.
        runTestM "rewriting a store hash in a file a slot holds an oplock on ends within the wait the service allows, and fails naming the file only where it waited" $
          heldCallChecks fixture (HeldBySlot one) (heldPathsFor "rewrite") (TE.encodeUtf8 heldOldHash) ChangesFile BoundedCall "rewriting a store hash, held by a slot" (try . rewriteStoreHashes [(heldOldHash, heldNewHash)] . pathsTree),
        -- The handle a move of a tree a build closed to the service opens is
        -- not made for synchronous I/O.  This check holds the service's own
        -- account to an oplock it never acknowledges the break of and moves
        -- the file through that handle: the oplock breaks, and the move
        -- fails after the wait the service allows, naming the file.
        runTestM "moving a file aside through the handle opened for the right to delete alone, which the service's own account holds an oplock on and never acknowledges the break of, breaks the oplock and fails after the wait the service allows, naming the file" $
          heldCallChecks fixture HeldByService (heldPathsFor "move") heldContent RemovesTree HeldOpenCall "moving a file aside through the handle opened to delete it alone, held by the service's account" movingAside,
        -- A tree a build closed to the service is moved aside through a
        -- handle opened for the right to delete alone, the one the store
        -- directory's own right to delete what it holds allows, which has no
        -- other access to wait on.  The rename on it ends as a call on
        -- another handle does where the build holds an oplock on the root
        -- and never acknowledges the break.
        runTestM "moving aside a file a slot closed to the service, which the slot holds an oplock on and never acknowledges the break of, ends within the wait the service allows, and fails naming the file only where it waited" $ do
          steps <- traverse (runBuilder fixture one id) [["mkdir", heldRootSupport], ["create", heldRoot], ["lock", heldRoot]]
          held <- withAsync (runBuilder fixture one id ["oplock", heldRoot, heldRootMarker, heldRootRelease, show oplockHoldMicros]) $ \holding -> do
            requested <- waitUntil (Dir.doesFileExist heldRootMarker)
            oplockWords <- readWords heldRootMarker
            observed <- timedCall heldRoot (try (clearTreeTo testLogger "" leftoverDirectory heldRoot))
            BS.writeFile heldRootRelease ""
            holder <- wait holding
            pure (requested, oplockWords, observed, logged "broken" holder)
          let (requested, oplockWords, observed, broke) = held
              said = "the call " <> describeCall heldRoot observed <> maybe ", and the oplock did not break while the holder had it" (\report -> ", and the oplock broke " <> TE.decodeUtf8Lenient report) broke
          putStrLn ("  NOTE  moving aside a file closed to the service, held by a slot: " <> T.unpack said)
          -- What the slot closed is the slot's to remove, wherever it is.
          moved <- Dir.doesDirectoryExist leftoverDirectory >>= \there -> if there then Dir.listDirectory leftoverDirectory else pure []
          traverse_ (\entry -> runBuilder fixture one id ["remove-tree", leftoverDirectory </> entry]) moved
          _ <- runBuilder fixture one id ["remove-tree", heldRoot]
          _ <- runBuilder fixture one id ["remove-tree", heldRootSupport]
          pure $
            assertEqual "the build's steps" (replicate 3 (Just 0)) (map attempt steps)
              `andThen` assertEqual "the holder asked for the oplock" True requested
              `andThen` assertEqual ("the oplock was granted: " <> said) (Just ["0"]) oplockWords
              `andThen` assertEqual ("the call ended in time, and succeeded or failed because the file is held open, naming it: " <> said) True (boundHolds heldRoot observed)
              `andThen` assertEqual ("the file is where the call left it: " <> said) True (fileWhereLeft RemovesTree observed),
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
logonOutcome = logonOutcomeIn buildersGroupName

-- | 'logonOutcome' naming the group of the pool whose group is given.
logonOutcomeIn :: String -> SlotAccount -> IO (Word32, Text)
logonOutcomeIn group account =
  withCWString (T.unpack (saName account)) $ \wideName -> withCWString (T.unpack (saPassword account)) $ \widePassword -> withGroupSid group $ \wideGroup ->
    alloca $ \sidOut -> alloca $ \logonOut -> alloca $ \sessionOut -> alloca $ \tokenOut -> alloca $ \containedOut -> alloca $ \whyOut -> alloca $ \failedOut -> do
      code <- c_slot_logon wideName widePassword wideGroup nullPtr nullPtr sidOut logonOut sessionOut tokenOut containedOut whyOut failedOut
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
logonCode = logonCodeIn buildersGroupName

-- | 'logonCode' naming the group of the pool whose group is given.
logonCodeIn :: String -> SlotAccount -> IO Word32
logonCodeIn group = fmap fst . logonOutcomeIn group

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
      runTestM "a logon for a pool is refused for an account of the other pool, naming the other pool's group, and for an account of neither, naming the pool's, and made for an account of the pool" $ do
        ordinaryForFixedOutput <- logonOutcomeIn fixedOutputGroupName (slotAccount two)
        fixedOutputForOrdinary <- logonOutcomeIn buildersGroupName (scFixedOutputOne checks)
        neitherForOrdinary <- logonOutcomeIn buildersGroupName (scUnpooled checks)
        neitherForFixedOutput <- logonOutcomeIn fixedOutputGroupName (scUnpooled checks)
        ordinaryOwn <- logonCode (slotAccount two)
        fixedOutputOwn <- logonCodeIn fixedOutputGroupName (scFixedOutputOne checks)
        pure $
          assertEqual "an ordinary account for the fixed-output pool" groupRefusal (fst ordinaryForFixedOutput)
            `andThen` assertEqual ("the group it names, " <> snd ordinaryForFixedOutput) True (T.pack buildersGroupName `T.isSuffixOf` snd ordinaryForFixedOutput)
            `andThen` assertEqual "a fixed-output account for the ordinary pool" groupRefusal (fst fixedOutputForOrdinary)
            `andThen` assertEqual ("the group it names, " <> snd fixedOutputForOrdinary) True (T.pack fixedOutputGroupName `T.isSuffixOf` snd fixedOutputForOrdinary)
            `andThen` assertEqual "an account of neither pool for the ordinary pool" lacksGroupRefusal (fst neitherForOrdinary)
            `andThen` assertEqual ("the group it names, " <> snd neitherForOrdinary) True (T.pack buildersGroupName `T.isSuffixOf` snd neitherForOrdinary)
            `andThen` assertEqual "an account of neither pool for the fixed-output pool" lacksGroupRefusal (fst neitherForFixedOutput)
            `andThen` assertEqual "an ordinary account for the ordinary pool" 0 ordinaryOwn
            `andThen` assertEqual "a fixed-output account for the fixed-output pool" 0 fixedOutputOwn,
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

-- | What a build in a container, as a build the sandbox holds runs, may not
-- reach, beside a slot's build in no container for the checks that need
-- one: the account it runs as and the container and capabilities its token
-- holds; a file that grants ALL APPLICATION PACKAGES alone, which only a
-- container that is not less privileged reaches, and which a process the
-- build starts is refused too; the network, which a build of the fixed-output
-- pool, whose network the rule leaves open, is refused in a container
-- without @internetClient@ and reaches as a client in one with it; a password
-- of any account; the namespace of named objects of the session; COM; and a
-- folder that lets Users create in it and carries the Low label, which only
-- the container refuses; and what it is given, which the grant of the
-- devices makes: @NUL@ by name, a path's DOS name, and a GHC program's path
-- of its own executable.
containerChecks :: Fixture -> ServiceChecks -> Slot -> IO [Bool]
containerChecks fixture checks one = do
  putStrLn "builder/sandbox-windows-container"
  withContainedSlotIn buildersGroupName fixture Sandbox.PrivateNetwork (scSlotTwo checks) $ \contained ->
    withContainedSlotIn fixedOutputGroupName fixture Sandbox.HostNetwork (scFixedOutputTwo checks) $ \fetching ->
      withContainedSlotIn fixedOutputGroupName fixture Sandbox.PrivateNetwork (scFixedOutputTwo checks) $ \offline ->
        sequence
          [ runTestM "a build in a container runs as its slot's account in a less privileged AppContainer of its own, which holds registryRead and nova-nix's store capability and, for a fixed-output build alone, internetClient" $ do
              ran <- runBuilder fixture contained id ["container"]
              identity <- runBuilder fixture contained id ["identity"]
              fetched <- runBuilder fixture fetching id ["container"]
              let reportOf run = case maybe [] (T.words . TE.decodeUtf8Lenient) (logged "container" run) of
                    container : capabilities -> Just (container, Set.fromList capabilities)
                    [] -> Nothing
                  expected slot capabilities = (\container -> (sidText container, Set.fromList (map sidText capabilities))) <$> slotContainer slot
              pure $
                ranAs ExitSuccess ran
                  `andThen` assertEqual "the container and its capabilities" (expected contained [registryReadCapability, storeCapability]) (reportOf ran)
                  `andThen` assertEqual "a fixed-output build's" (expected fetching [registryReadCapability, storeCapability, internetClientCapability]) (reportOf fetched)
                  `andThen` assertEqual "the account" (Just (sidText (slotSid contained))) (TE.decodeUtf8Lenient <$> logged "user" identity),
            runTestM "the container is a less privileged one: a file that grants ALL APPLICATION PACKAGES and not ALL RESTRICTED APPLICATION PACKAGES is refused it, and one that grants the second is not" $ do
              (allPackages, restricted) <- packageFiles contained "packages"
              refused <- runBuilder fixture contained id ["open", allPackages]
              opened <- runBuilder fixture contained id ["open", restricted]
              pure (assertEqual "ALL APPLICATION PACKAGES alone" (Just accessDenied) (attempt refused) `andThen` assertEqual "ALL RESTRICTED APPLICATION PACKAGES" (Just 0) (attempt opened)),
            -- The fixed-output pool's network is one the rule leaves open, so
            -- what is refused a build of that pool is refused by its container.
            runTestM "a build of the fixed-output pool in a container without internetClient has no socket, which only its container refuses: it cannot connect to a public address or to a listener on the loopback address, listen on its own, or resolve a name" $ do
              public <- runBuilder fixture offline id ["net-tcp", publicIPv4, httpsPort]
              connected <- runBuilder fixture offline id ["net-tcp", loopbackAddress, show (scListenerPort checks)]
              listened <- runBuilder fixture offline id ["net-own", familyArgument IPv4]
              resolved <- runBuilder fixture offline id ["net-resolve", resolvedName]
              pure (unreached "the connection to a public address" public `andThen` unreached "the connection to the loopback address" connected `andThen` unreached "the listener" listened `andThen` unreached "the name" resolved),
            runTestM "a fixed-output build in a container, which holds internetClient, connects to a public address and resolves a name as a client, and does not reach a listener on the loopback address" $ do
              public <- runBuilder fixture fetching id ["net-tcp", publicIPv4, httpsPort]
              resolved <- runBuilder fixture fetching id ["net-resolve", resolvedName]
              loopback <- runBuilder fixture fetching id ["net-tcp", loopbackAddress, show (scListenerPort checks)]
              let reached label run = ranAs ExitSuccess run `andThen` assertEqual (label <> " is made, in the log " <> TE.decodeUtf8Lenient (runLog run)) (Just "0") (logged "result" run)
              pure (reached "the connection to a public address" public `andThen` reached "the name" resolved `andThen` unreached "the connection to the loopback address" loopback),
            -- A build's tools start processes of their own, as the command
            -- interpreter is started here, and what it reads shows where it
            -- runs: a file granted to its account and ALL APPLICATION PACKAGES
            -- alone is refused only in a less privileged container, and one
            -- granted to its account and the build's container alone is read
            -- in that container or in none.  The files are in the build
            -- directory, which grants the container, since the interpreter's
            -- type lists the directory a file is in.  A program GHC built
            -- loads user32, which connects it to the build's window station,
            -- and it starts as the interpreter does.
            runTestM "a process a build in a container starts is in the same less privileged container: the command interpreter it starts is refused a file granted to its account and ALL APPLICATION PACKAGES alone, and reads one granted to ALL RESTRICTED APPLICATION PACKAGES and one granted to its account and the build's container alone, and a program GHC built, which loads user32, starts and runs" $ do
              let grantedTo name grantee = do
                    let path = slotBuildDir contained </> name
                    BS.writeFile path "granted"
                    setSddl path ("D:P(A;;FA;;;SY)(A;;FA;;;BA)(A;;FA;;;" <> sidText (fxService fixture) <> ")(A;;0x1200a9;;;" <> sidText (slotSid contained) <> ")(A;;0x1200a9;;;" <> grantee <> ")")
                    pure path
                  typed file = runBuilder fixture contained id ["child-type", system32 fixture </> "cmd.exe", file]
                  exited run = case runExit run of
                    ExitSuccess -> 0
                    ExitFailure code -> code
              allPackages <- grantedTo "all-packages" allApplicationPackages
              restricted <- grantedTo "all-restricted-packages" allRestrictedPackages
              own <- grantedTo "container-only" (maybe "" sidText (slotContainer contained))
              refused <- typed allPackages
              opened <- typed restricted
              ownOpened <- typed own
              ghcChild <- runBuilder fixture contained id ["child", "container"]
              -- The interpreter's type ends with 0 where it read the file and 1
              -- where it could not.
              pure $
                assertEqual ("the file granted to ALL APPLICATION PACKAGES is refused, in the log " <> TE.decodeUtf8Lenient (runLog refused)) 1 (exited refused)
                  `andThen` assertEqual ("the file granted to ALL RESTRICTED APPLICATION PACKAGES is read, in the log " <> TE.decodeUtf8Lenient (runLog opened)) 0 (exited opened)
                  `andThen` assertEqual ("the file granted to the build's container is read, in the log " <> TE.decodeUtf8Lenient (runLog ownOpened)) 0 (exited ownOpened)
                  `andThen` assertEqual ("the program GHC built ends with 0, in the log " <> TE.decodeUtf8Lenient (runLog ghcChild)) 0 (exited ghcChild),
            -- The station and the desktop the helper makes for the build are
            -- the ones the builder is on, and what a process of the build
            -- that loads user32 connects to.  Any entry a list holds that
            -- is not one of these, the slot's account, Administrators or
            -- the service among them, is spelt out as the SID it has, as
            -- OWNER RIGHTS' is: the right to read the list and no other.
            runTestM "a build in a container runs on a window station and a desktop whose access lists hold its logon and its container, with the rights of a connection and for the station none to make a desktop, and OWNER RIGHTS, with the right to read the list alone" $ do
              run <- runBuilder fixture contained id ["window-objects"]
              let entriesOf name = sort (maybe [] (T.words . TE.decodeUtf8Lenient) (logged name run))
              pure $
                ranAs ExitSuccess run
                  `andThen` assertEqual "the station's entries" ["A:20000:S-1-3-4", "A:20026:CONTAINER", "A:20026:LOGON"] (entriesOf "station-entries")
                  `andThen` assertEqual "the desktop's entries" ["A:20000:S-1-3-4", "A:200c7:CONTAINER", "A:200c7:LOGON"] (entriesOf "desktop-entries"),
            -- The list of the station leaves out the right to make a desktop,
            -- which a build that could change the list could give itself.  A
            -- container cannot open its station by name for any right, the
            -- right to read the list included; which entries the list holds
            -- is what the check above shows.
            runTestM "a build in a container cannot make a desktop on its window station, and cannot open that station by its name even for the right to read its access list" $ do
              made <- runBuilder fixture contained id ["create-desktop"]
              opened <- runBuilder fixture contained id ["open-own-station", show readControl]
              pure $
                assertEqual ("making a desktop, in the log " <> TE.decodeUtf8Lenient (runLog made)) (Just accessDenied) (attempt made)
                  `andThen` assertEqual ("opening the station for READ_CONTROL, in the log " <> TE.decodeUtf8Lenient (runLog opened)) (Just accessDenied) (attempt opened),
            runTestM "a process a build in a container starts with a console of its own starts" $ do
              run <- runBuilder fixture contained id ["spawn", show createNewConsole]
              pure (ranAs ExitSuccess run `andThen` assertEqual ("the process, in the log " <> TE.decodeUtf8Lenient (runLog run)) (Just "0 0") (logged "spawn" run)),
            -- What the helper checks of its builder's token before the builder
            -- runs is the same question, asked of the tokens here: only a
            -- token of the less privileged container whose SID is given is
            -- the plan's, and a token of no container, of another slot's
            -- container, or one that cannot be read is refused.
            runTestM "the check of a builder's token passes a token of the less privileged container the plan names, and refuses a token of no container and one of another container" $ do
              let containerOf slot = maybe "" sidText (slotContainer slot)
                  verdictIn slot named = runBuilder fixture slot id ["container-verdict", T.unpack named]
              planned <- verdictIn contained (containerOf contained)
              other <- verdictIn contained (containerOf fetching)
              uncontained <- verdictIn one (containerOf contained)
              suite <- alloca $ \verdictOut -> withCWString (T.unpack (containerOf contained)) $ \wide -> do
                answered <- c_container_verdict wide verdictOut
                (,) answered <$> peek verdictOut
              pure $
                ranAs ExitSuccess planned
                  `andThen` assertEqual "its own container" (Just (verdictText verdictPlanned)) (logged "verdict" planned)
                  `andThen` ranAs ExitSuccess other
                  `andThen` assertEqual "another slot's container" (Just (verdictText verdictOther)) (logged "verdict" other)
                  `andThen` ranAs ExitSuccess uncontained
                  `andThen` assertEqual "a builder in no container" (Just (verdictText verdictNone)) (logged "verdict" uncontained)
                  `andThen` assertEqual "the suite's own token" (0, verdictNone) suite,
            -- The same question, asked of the tokens of processes started
            -- suspended in a container as the helper starts a builder, one
            -- opted out of ALL APPLICATION PACKAGES and one not: the plain
            -- container is the token a helper that left the opt-out off
            -- would start the builder with.
            runTestM "the check of a builder's token passes the token of a less privileged container started suspended, for its own SID, and refuses it for another's and refuses a plain AppContainer's for either" $ do
              let verdictsOf lessPrivileged = alloca $ \ownOut -> alloca $ \otherOut ->
                    withCWString "nova-nix-token-check" $ \named -> withCWString "nova-nix-token-check-other" $ \other -> do
                      answered <- c_started_container_verdicts named other lessPrivileged ownOut otherOut
                      (,,) answered <$> peek ownOut <*> peek otherOut
              lessPrivileged <- verdictsOf 1
              plain <- verdictsOf 0
              pure $
                assertEqual "a less privileged container: the call, its own SID, another SID" (0, verdictPlanned, verdictOther) lessPrivileged
                  `andThen` assertEqual "a plain AppContainer: the call, its own SID, another SID" (0, verdictNotLessPrivileged, verdictNotLessPrivileged) plain,
            runTestM "a build in a container tries no password of any account: a batch logon, a network logon, the Secondary Logon service, a change of the password and an NTLM exchange are each refused before the password is checked, so none counts against the account's lockout threshold" $ do
              run <- runBuilder fixture contained id ["lockout", T.unpack (saName (slotAccount one))]
              let codes = maybe [] (mapMaybe (readMaybe . T.unpack) . T.words . TE.decodeUtf8Lenient) (logged "lockout" run) :: [Word32]
              putStrLn ("  NOTE  what each try of a password from a container was answered: " <> show codes)
              pure $
                ranAs ExitSuccess run
                  `andThen` assertEqual "an answer for each" lockoutAttempts (length codes)
                  `andThen` assertEqual ("the answers that say the password was checked, of " <> T.pack (show codes)) [] (filter (`elem` passwordChecked) codes),
            runTestM "a named object a build in a container makes is in the container's own namespace: the service cannot open it in the session's, where it opens one a build in no container makes" $ do
              containedOpen <- heldEventOpen contained
              plainOpen <- heldEventOpen one
              pure (assertEqual "in a container" (Right errorFileNotFound) containedOpen `andThen` assertEqual "in no container" (Right 0) plainOpen),
            -- The event is made outside any container, in the namespace every
            -- slot's build shares, with no access list, so what keeps a
            -- container from it is its own directory of named objects and
            -- not the event's list.
            runTestM "a build in a container cannot open a named object made outside any container with no access list, where a build in no container can" $ do
              number <- nextRun fixture
              let name = "Global\\nova-nix-event-open-" <> show number
              (made, event) <- alloca $ \eventOut -> (,) <$> withCWString name (`c_event_make_open` eventOut) <*> peek eventOut
              (fromContainer, fromSlot) <-
                ((,) <$> runBuilder fixture contained id ["event-open", name] <*> runBuilder fixture one id ["event-open", name])
                  `finally` when (made == 0) (void (c_close_handle event))
              putStrLn ("  NOTE  a named object made outside any container, with no access list, opened from a container: " <> show (attempt fromContainer) <> ", from a slot in none: " <> show (attempt fromSlot))
              pure $
                assertEqual "the event is made" 0 made
                  `andThen` assertEqual "in no container" (Just 0) (attempt fromSlot)
                  `andThen` assertEqual "in a container, it is refused as access denied" (Just accessDenied) (attempt fromContainer),
            runTestM "a build in a container is refused COM, so it cannot ask WMI, or any other COM server, for anything" $ do
              run <- runBuilder fixture contained id ["com"]
              pure (ranAs ExitSuccess run `andThen` assertEqual "the answer" (Just comAccessDenied) (TE.decodeUtf8Lenient <$> logged "result" run)),
            runTestM "a build in a container cannot look up the name of its own account, where a build in no container can" $ do
              fromContainer <- runBuilder fixture contained id ["account-name"]
              fromSlot <- runBuilder fixture one id ["account-name"]
              pure (assertEqual "in a container" (Just accessDenied) (attempt fromContainer) `andThen` assertEqual "in no container" (Just 0) (attempt fromSlot)),
            -- The devices a container opens are given it by the grant the
            -- administrator's run makes, as the service @nova-nix-devices@
            -- does ('withDeviceAccess'), so a tool that opens NUL, asks for a
            -- path's drive letter or a GHC program's path of its own
            -- executable works there.
            runTestM "a build in a container opens NUL by name for reading and writing, reads the end of its input and writes all it writes, as a build in no container does" $ do
              fromContainer <- runBuilder fixture contained id ["null-device", show nullWriteBytes]
              fromSlot <- runBuilder fixture one id ["null-device", show nullWriteBytes]
              let expected = Just (BS8.pack (unwords ["0", "0", "0", show nullWriteBytes]))
              pure $
                ranAs ExitSuccess fromContainer
                  `andThen` assertEqual "in a container: the open, the bytes read, the read's error, the bytes written" expected (logged "null-device" fromContainer)
                  `andThen` assertEqual "in no container" expected (logged "null-device" fromSlot),
            runTestM "a build in a container is given the name with a drive letter that GetFinalPathNameByHandleW answers for a path, which the mount point manager gives it, as the suite is" $ do
              fromContainer <- runBuilder fixture contained id ["final-path", slotBuildDir contained]
              (suiteCode, suiteName) <- finalPathOf (slotBuildDir contained)
              pure $
                assertEqual "the suite's own call" 0 suiteCode
                  `andThen` ranAs ExitSuccess fromContainer
                  `andThen` assertEqual "the call in a container" (Just "0") (logged "final-path" fromContainer)
                  `andThen` assertEqual "the name" (TE.encodeUtf8 <$> suiteName) (logged "name" fromContainer)
                  `andThen` assertEqual "the name leads with the prefix of a DOS name" True (maybe False (dosNamePrefix `T.isPrefixOf`) suiteName),
            runTestM "a program GHC built finds the path of its own executable in a container, as it does in none" $ do
              fromContainer <- runBuilder fixture contained id ["executable-path"]
              fromSlot <- runBuilder fixture one id ["executable-path"]
              let fileName = fmap (takeFileName . BS8.unpack) . logged "executable"
              pure $
                ranAs ExitSuccess fromContainer
                  `andThen` assertEqual "in a container, the executable's name" (Just (takeFileName (fxBuilder fixture))) (fileName fromContainer)
                  `andThen` assertEqual "in no container" (logged "executable" fromSlot) (logged "executable" fromContainer),
            runTestM "a build in a container cannot create in a folder that lets Users create in it and carries the Low label, where a build in no container can, so the container, and not the Low integrity level, refuses it" $ do
              number <- nextRun fixture
              let open = fxRoot fixture </> ("users-create-" <> show number)
              makeDirectory open ("D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;FA;;;" <> sidText (fxService fixture) <> ")(A;;0x1200af;;;BU)")
              labelled <- labelledLow open
              fromContainer <- runBuilder fixture contained id ["mkdir", open </> "from-container"]
              fromSlot <- runBuilder fixture one id ["mkdir", open </> "from-slot"]
              pure $
                assertEqual "the Low label" 0 labelled
                  `andThen` assertEqual "in a container" (Just accessDenied) (attempt fromContainer)
                  `andThen` assertEqual "in no container" (Just 0) (attempt fromSlot)
          ]
  where
    -- Whether an attempt to reach the network failed, as its log says.
    unreached label run = ranAs ExitSuccess run `andThen` assertEqual (label <> " is not made, in the log " <> TE.decodeUtf8Lenient (runLog run)) True (logged "result" run /= Just "0")
    -- Two files in a directory of the slot given, each readable to its
    -- account and to one group of containers alone: ALL APPLICATION
    -- PACKAGES, which a less privileged container does not hold, and ALL
    -- RESTRICTED APPLICATION PACKAGES, which every container holds.
    packageFiles slot name = do
      dir <- accountDirectory fixture slot name
      let grantedTo grantee = "D:P(A;;FA;;;SY)(A;;FA;;;BA)(A;;0x1200a9;;;" <> sidText (slotSid slot) <> ")(A;;0x1200a9;;;" <> grantee <> ")"
          allPackages = dir </> "all-packages"
          restricted = dir </> "all-restricted-packages"
      traverse_ (\(path, grantee) -> BS.writeFile path "granted" *> setSddl path (grantedTo grantee)) [(allPackages, allApplicationPackages), (restricted, allRestrictedPackages)]
      pure (allPackages, restricted)
    -- Whether the service can open, in the session's namespace, an event a
    -- build of the slot given made as @Local\@ and a name and holds.
    heldEventOpen slot = do
      number <- nextRun fixture
      let name = "Local\\nova-nix-event-" <> show number
          held = slotBuildDir slot </> ("event-held-" <> show number)
          release = slotBuildDir slot </> ("event-release-" <> show number)
      withAsync (runBuilder fixture slot id ["event-hold", name, held, release]) $ \build -> do
        appeared <- waitUntilWithin startWaitMicros (Dir.doesFileExist held)
        made <- if appeared then BS.readFile held else pure "never made"
        opened <- withCWString name c_event_open
        BS.writeFile release ""
        void (waitCatch build)
        pure (if made == "0" then Right opened else Left (TE.decodeUtf8Lenient made))

-- | The answers to a try of a password that say it was checked against the
-- account, and so counts against its lockout threshold where it was wrong:
-- success, the wrong password a logon reports (@ERROR_LOGON_FAILURE@) and
-- a change reports (@ERROR_INVALID_PASSWORD@, @NERR_BadPassword@), and the
-- logon NTLM denies (@SEC_E_LOGON_DENIED@).
passwordChecked :: [Word32]
passwordChecked = [0, 1326, 86, 2203, 0x8009030C]

-- | What 'c_container_verdict' answers (@enum nn_container_verdict@ in
-- cbits/nn_container_token.h): a token of the less privileged container
-- asked for, a token of no container, a token of a container that is not a
-- less privileged one, and a token of another container.
verdictPlanned, verdictNone, verdictNotLessPrivileged, verdictOther :: CULong
verdictPlanned = 0
verdictNone = 1
verdictNotLessPrivileged = 2
verdictOther = 3

-- | A verdict as a builder logs it.
verdictText :: CULong -> BS.ByteString
verdictText = BS8.pack . show

-- | The groups an AppContainer's token may be granted access by: ALL
-- APPLICATION PACKAGES, which a less privileged container does not hold,
-- and ALL RESTRICTED APPLICATION PACKAGES, which every container holds.
allApplicationPackages, allRestrictedPackages :: Text
allApplicationPackages = "S-1-15-2-1"
allRestrictedPackages = "S-1-15-2-2"

-- | @ERROR_FILE_NOT_FOUND@ (winerror.h): what opening a named object no
-- namespace of the caller holds answers.
errorFileNotFound :: CULong
errorFileNotFound = 2

-- | Builds through "Nix.Builder" as the service does them, with the
-- configuration the settings give a process that can start a build as
-- another account: in a store of its own, with the build accounts' group
-- named and the two slots' passwords in the password file of the store's
-- state directory, which holds the pool.
buildChecks :: Fixture -> ServiceChecks -> Bare -> Bare -> [Bare] -> IO [Bool]
buildChecks fixture checks one two fixedOutputSlots = do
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
              mdPasta = Nothing,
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
        -- A build whose output is already registered is not run again, so
        -- each output a check builds has a store path of its own: a check
        -- that reuses one finds the earlier check's output and runs no
        -- builder.  Every letter of the store hash alphabet is in use as a
        -- path, some through the lists of letters below, so a new check
        -- takes a constructor of 'NamedOutput' and 'namedOutput'.  Builds
        -- that are refused and register nothing may share a letter.
        output letter = StorePath (T.replicate storeHashPartLength (T.singleton letter)) "slot-build"
        namedOutput named = StorePath (namedHashPart named) "slot-build"
        onDisk = storePathToFilePath storeDir
        derivationRunning operation path =
          let drv = mkTestBuildDrv "" path ""
           in drv
                { drvBuilder = pathBytes (fxBuilder fixture),
                  drvArgs = BS8.pack windowsSandboxBuilderFlag : map pathBytes operation,
                  drvEnv = Map.insert "SystemRoot" (pathBytes (fxSystemRoot fixture)) (drvEnv drv)
                }
        derivation = derivationRunning ["make-output"]
        -- The same builder as a fixed-output derivation whose output the
        -- payload is, which a build that did not write it fails the hash of.
        fixedOutputRunning operation path payload =
          (derivationRunning operation path)
            { drvOutputs = [DerivationOutput {doName = "out", doPath = path, doHashAlgo = "sha256", doHash = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" (BS8.pack payload))}]
            }
        built = builtIn store
        builtIn inStore config drv = Builder.buildDerivation config inStore drv testDrvPath
        -- How a build ended, in words, with the reason where it failed.
        describeBuild result = case result of
          Builder.BuildFailure message _ -> "failed, " <> bytesText message
          Builder.BuildSuccess _ -> "succeeded"
        slotSids = map (sidText . bareSid) [one, two]
        -- A build that must have run as one of the two slots, in a container
        -- of its own that holds the capabilities of a build that is not
        -- fixed-output, and whose output is registered.
        containedBuild label config path = do
          result <- built config (derivationRunning ["make-output-contained"] path)
          case result of
            Builder.BuildFailure message _ -> pure (Fail (label <> ": the build failed: " <> bytesText message))
            Builder.BuildSuccess _ -> do
              written <- T.lines . TE.decodeUtf8Lenient <$> BS.readFile (onDisk path)
              registered <- isValid store path
              builds <- try (DirDacl.entryDacl (stateDirectory (unStoreDir storeDir) </> BuildDir.buildsDirName))
              let listing = either (\(_ :: IOException) -> []) (maybe [] (filter (\entry -> DirDacl.deSid entry == Just (sidText storeCapability)) . DirDacl.daclEntries)) builds
              pure $ case written of
                [user, report]
                  | container : capabilities <- T.words report ->
                      assertEqual (label <> ": the account it ran as is a slot's") True (user `elem` slotSids)
                        `andThen` assertEqual (label <> ": the container, " <> container) True ("S-1-15-2-" `T.isPrefixOf` container)
                        `andThen` assertEqual (label <> ": its capabilities") (Set.fromList (map sidText [registryReadCapability, storeCapability])) (Set.fromList capabilities)
                        `andThen` assertEqual (label <> ": the output is registered") True registered
                        `andThen` assertEqual (label <> ": the directory that holds the build directories lets the capability list it, itself alone") [DirDacl.DaclEntry 0 0 0x100081 (Just (sidText storeCapability))] listing
                _ -> Fail (label <> ": the output reads " <> T.pack (show written))
        slotsFree = and <$> traverse (waitUntil . lockFree . (pool </>) . T.unpack) slotSids
        passwordEntry account = (,) <$> parseSlotName (saName account) <*> passwordFromText (saPassword account)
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
                `andThen` assertEqual (label <> ": no build as the service's own account is offered") False ("build-users-group =" `T.isInfixOf` bytesText message)
                `andThen` assertEqual (label <> ": its output made") False made
            Builder.BuildSuccess _ -> Fail (label <> ": the build ran")
        everySetting = [("sandbox = false", Sandbox.SandboxDisabled), ("sandbox = relaxed", Sandbox.SandboxRelaxed), ("sandbox = true", Sandbox.SandboxEnabled)]
        allOf = foldr andThen Pass
        -- A build whose builder, once it runs, waits to be told to carry out
        -- the operation: the action given is handed the build and the action
        -- that tells the builder to go on.
        gatedBuild = gatedBuildIn store
        -- 'gatedBuild' in the store given, which a check that reads the
        -- build's log opens with a logger of its own.
        gatedBuildIn inStore config path operation use = do
          let dir = BuildDir.buildDirFor storeDir path
              started = dir </> "started"
              go = dir </> "go"
          withAsync (builtIn inStore config (derivationRunning (["gated", started, go] <> operation) path)) $ \build -> do
            running <- waitUntil (Dir.doesFileExist started)
            unless running (ioError (userError "the builder did not start"))
            use build (BS.writeFile go "")
        -- Run an action with a slot's lock held, so that a build can take
        -- only the other slot.
        withLockHeld slot use =
          bracket (openLock (pool </> T.unpack (sidText (bareSid slot)))) (traverse_ (void . c_close_handle)) $
            either (\code -> pure (Fail ("the slot's lock could not be taken: Win32 error " <> T.pack (show code)))) (const use)
        -- The account a build ran as, which its output names.
        slotRanAs result made = case result of
          Builder.BuildSuccess _ -> Just . TE.decodeUtf8Lenient <$> BS.readFile (onDisk made)
          Builder.BuildFailure _ _ -> pure Nothing
        -- The slots of the two that are set aside, and what each was set
        -- aside for.
        slotsAside = do
          aside <- filterM (slotSetAside pool . bareSid) [one, two]
          traverse (\slot -> (,) (bareSid slot) . TE.decodeUtf8Lenient <$> BS.readFile (pool </> quarantineFileName (bareSid slot))) aside
        -- Whom a build runs as, for a check that takes a slot itself.
        slotUsers = BuildUser.buildUsersFor BuildUser.CanStartAsAccount pool (BS8.pack buildersGroupName)
        -- A process of another account that waits for its input, to be given a
        -- copy of a slot's token, and its end.
        slotHolder = (Proc.proc (system32 fixture </> "findstr.exe") ["x"]) {Proc.std_in = Proc.CreatePipe, Proc.std_out = Proc.NoStream, Proc.std_err = Proc.NoStream}
        endSlotHolder (_, _, _, process) = Proc.terminateProcess process *> void (Proc.waitForProcess process)
        -- Take a slot, as a build does, and answer its account's SID.
        takingASlot users = BuildUser.withBuildUser testLogger users Sandbox.Uncontained "/nix/store/x.drv" (const Nothing) (pure . (BuildUser.buildUserSid =<<))
        -- How long a check waits to show that no slot is taken: a build that
        -- finds every slot taken or passed over looks again after the poll
        -- interval, so this covers its first look and its second.
        passedOverWaitMicros = BuildUser.pollIntervalMicros + BuildUser.pollIntervalMicros `div` 2
        -- The slots a running build holds, which are the slots whose lock is
        -- taken.
        slotsTaken = filterM (fmap not . lockFree . (pool </>) . T.unpack . sidText . bareSid) [one, two]
        -- A check that starts with every slot given back, as the install
        -- gives them back, so that a slot an earlier check set aside, or one
        -- it did not give back, does not decide this one.
        slotCheck name body = runTestM name (void (giveSlotsBack pool) *> body)
    entries <- maybe (ioError (userError "a slot's account is not named as the password file names one")) pure (traverse passwordEntry [scSlotOne checks, scSlotTwo checks, scFixedOutputOne checks, scFixedOutputTwo checks])
    BS.writeFile (passwordFilePath (unStoreDir storeDir)) (renderPasswordFile entries)
    sequence
      [ runTestM "the named outputs have hash parts of the store hash length made of digits, each different, none the one character repeated that a letter's path is, and fit the pairs of different digits" $ do
          let parts = map namedHashPart [minBound .. maxBound]
          pure $
            assertEqual "their lengths" True (all ((== storeHashPartLength) . T.length) parts)
              `andThen` assertEqual "their characters" True (all (T.all isDigit) parts)
              `andThen` assertEqual "how many differ" (length parts) (Set.size (Set.fromList parts))
              `andThen` assertEqual "how many are of one character" 0 (length (filter ((== 1) . Set.size . Set.fromList . T.unpack) parts))
              `andThen` assertEqual "that they fit the pairs" True (length parts <= digitCount * (digitCount - 1)),
        slotCheck "a build as the service runs as a slot of the build accounts' group under every sandbox setting, and gives its slot back" $
          allOf <$> traverse (\((label, mode), letter) -> asSlot label (withHelper (sandboxSetting mode)) (output letter) (derivation (output letter))) (zip everySetting "abc"),
        -- The helper and the console host that serves the builder run as the
        -- service outside the build's job, and the privileges that start a
        -- process as another account are held by the service and the helper
        -- and nothing else.  The service has them disabled after it
        -- starts.  The helper has them disabled until the call that starts
        -- the builder, which it makes with them enabled and then disables
        -- them again.  The helper is started with no console, so its only
        -- console host is the one the pseudoconsole it makes starts, which
        -- serves the builder alone and is made after the helper has
        -- disabled the privileges.  The builder runs as a slot's account,
        -- whose token holds neither.  No process the service started holds
        -- either enabled while the build runs or after it, and the service
        -- itself holds neither enabled throughout.
        slotCheck "while a build runs and after it, no process the service started holds a privilege that starts a process as another account enabled, the helper has no console host of its own and the builder's is the pseudoconsole's" $ do
          let path = namedOutput ConsoleHostOutput
              helperName = takeFileName (fxHelper fixture)
          -- The privilege that creates a symbolic link, enabled by hand and
          -- then disabled by the step the service takes as it starts.
          enableOwnPrivilege linkPrivilege
          linkEnabled <- ownPrivilegeState linkPrivilege
          BuildUser.disableServicePrivileges
          linkBefore <- ownPrivilegeState linkPrivilege
          before <- ownPrivileges
          (assignLuid, quotaLuid) <- startPrivilegeLuids
          (during, ownDuring, ownAfter, seenAfter, listedAfter, result) <- gatedBuild (withHelper (sandboxSetting Sandbox.SandboxRelaxed)) path ["console-host-output", show assignLuid, show quotaLuid] $ \build go -> do
            listed <- descendantPrivileges
            ownDuring <- ownPrivileges
            go
            result <- wait build
            ownAfter <- ownPrivileges
            -- A process the build's helper started can outlive it as an
            -- orphan, which a listing of the service's descendants no longer
            -- reaches, so each one seen is read by its ID.
            seenAfter <- traverse (maybe (pure Nothing) (uncurry processPrivileges) . entryProcess) (privilegeEntries listed)
            listedAfter <- descendantPrivileges
            pure (listed, ownDuring, ownAfter, seenAfter, listedAfter, result)
          report <- case result of
            Builder.BuildSuccess _ -> T.words . TE.decodeUtf8Lenient <$> BS.readFile (onDisk path)
            Builder.BuildFailure _ _ -> pure []
          let duringEntries = privilegeEntries during
              helpers = filter (programNamed helperName) duringEntries
              hosts = helperConsoleHosts (fxHelper fixture) during
              enabledAfter = [fields | (fields, Just states) <- zip duringEntries seenAfter, holdsEnabled states] <> filter holdsAnyEnabled (privilegeEntries listedAfter)
          pure $ case (result, report) of
            (Builder.BuildFailure message _, _) -> Fail ("the build failed: " <> bytesText message)
            (Builder.BuildSuccess _, [builderHost, builderAssign, builderQuota]) ->
              assertEqual "the service's own privileges before the build" (Just (1, 1)) before
                `andThen` assertEqual "the privilege that creates a symbolic link is held enabled once it is enabled" 2 linkEnabled
                `andThen` assertEqual "the service's own step disables the privilege that creates a symbolic link, which stays held" 1 linkBefore
                `andThen` assertEqual "the service's own privileges while the build runs" (Just (1, 1)) ownDuring
                `andThen` assertEqual ("one helper runs, which holds both disabled, and the listing read " <> during) True (length helpers == 1 && all holdsBothDisabled helpers)
                `andThen` assertEqual ("the helper's only console host is the builder's, and the listing read " <> during) [builderHost] (map entryId hosts)
                `andThen` assertEqual ("that console host holds both disabled, and the listing read " <> during) True (all holdsBothDisabled hosts)
                `andThen` assertEqual ("no process of the service holds either enabled while the build runs, and the listing read " <> during) [] (filter holdsAnyEnabled duringEntries)
                `andThen` assertEqual "what the builder's own token holds of the two, a slot's account holding neither" ["0", "0"] [builderAssign, builderQuota]
                `andThen` assertEqual "the service's own privileges after the build" (Just (1, 1)) ownAfter
                `andThen` assertEqual ("no process of the service holds either enabled after the build, and the listing read " <> listedAfter) [] enabledAfter
            (Builder.BuildSuccess _, other) -> Fail ("the builder reported " <> T.unwords other <> ", not its console host and what its token holds of the two privileges"),
        -- A node a slot's build makes takes the Low label its integrity
        -- level gives it, and registering the output writes the node an
        -- empty system access list, which takes the label off.  The store's
        -- own directory holds the label, which shows that the reading finds
        -- one where there is one.
        slotCheck "a registered output has no mandatory label on any node, the nodes a slot's build made at the Low integrity level included" $ do
          let path = output '2'
          result <- built (withHelper (sandboxSetting Sandbox.SandboxRelaxed)) (derivationRunning ["make-tree"] path)
          nodes <- treeNodes (onDisk path)
          labels <- traverse labelEntries nodes
          directory <- labelEntries (unStoreDir storeDir)
          pure $ case result of
            Builder.BuildSuccess _ ->
              assertEqual "the output's nodes" 4 (length nodes)
                `andThen` assertEqual ("the entries of each node's label, of " <> T.pack (show nodes)) (map (const (Right 0)) nodes) labels
                `andThen` assertEqual "the store's directory holds the label" (Right 1) directory
            Builder.BuildFailure message _ -> Fail ("the build failed: " <> bytesText message),
        slotCheck "a build whose sandbox helper cannot be found is refused with the reason, and not run as the service" $ do
          let path = output 'd'
          refusedWith "no helper" (configured Nothing id) path (derivation path) ["builds run as a build account, which needs the sandbox helper"],
        slotCheck "a derivation that sets __noChroot is refused under sandbox = true, and runs as a slot under relaxed as every build does, except for a client the daemon does not trust, for whom relaxed reads as true" $ do
          let noChroot path = let drv = derivation path in drv {drvEnv = Map.insert "__noChroot" "1" (drvEnv drv)}
              enabled = output 'f'
              relaxed = output 'g'
              untrustedRelaxed = (withHelper (sandboxSetting Sandbox.SandboxRelaxed)) {Builder.bcClientTrust = Sandbox.UntrustedClient}
          refused <- refusedWith "sandbox = true" (withHelper (sandboxSetting Sandbox.SandboxEnabled)) enabled (noChroot enabled) ["__noChroot"]
          allowed <- asSlot "sandbox = relaxed" (withHelper (sandboxSetting Sandbox.SandboxRelaxed)) relaxed (noChroot relaxed)
          refusedUntrusted <- refusedWith "sandbox = relaxed, a client it does not trust" untrustedRelaxed enabled (noChroot enabled) ["__noChroot", "'sandbox' is 'true'"]
          pure (refused `andThen` allowed `andThen` refusedUntrusted),
        slotCheck "a group of build accounts that is missing, has no members or has none that is a build account refuses the build, naming the privileges that make this process build as one and the way out, which is not a build as the service's own account" $ do
          let missing = output 'h'
              empty = output 'i'
              noSlots = output 'p'
              wanted reason = [reason, "SeAssignPrimaryTokenPrivilege", "nova-nix daemon install"]
          refusedMissing <- refusedWith "a missing group" (withHelper (groupSetting (BS8.pack missingGroup))) missing (derivation missing) (wanted "does not exist")
          refusedEmpty <- refusedWith "a group with no members" (withHelper (groupSetting (BS8.pack (scEmptyGroup checks)))) empty (derivation empty) (wanted "has no members")
          refusedNoSlots <- refusedWith "a group of members that are no build account" (withHelper (groupSetting (BS8.pack (scNoSlotsGroup checks)))) noSlots (derivation noSlots) (wanted "none is a build account")
          pure (refusedMissing `andThen` refusedEmpty `andThen` refusedNoSlots),
        slotCheck "a process whose own configuration sets no group of build accounts builds as itself, as root does with the setting empty, where sandbox = true says there is no build account to sandbox in and sandbox-fallback decides" $ do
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
        -- A builder of the service's own account could take the privileges
        -- from the service's token, so a daemon that is the service, which
        -- holds both, runs no program where the connection's settings name
        -- no build account.  The daemon refuses a build by what
        -- 'Builder.builderRefusalFor' answers under the admission it decides
        -- for the connection, which is asked here, so that nothing is built
        -- where it refuses.
        slotCheck "a daemon that is a service holding the privileges that start a build as a build account has no program run where the group of build accounts is set to nothing, in words that name the setting, runs a builtin, and runs a program as a slot where the group is named" $ do
          account <- (`Ops.serviceBuilderAccount` Nothing) <$> BuildUser.heldPrivileges
          let admitted config = config {Builder.bcBuilderAdmission = LocalStore.builderAdmission account Proto.Trusted (Builder.bcBuildUsers config)}
              nothing = admitted (withHelper (sandboxSetting Sandbox.SandboxDisabled . groupSetting ""))
              named = admitted (withHelper (sandboxSetting Sandbox.SandboxRelaxed))
              program = derivation (output 'q')
              slotPath = namedOutput ServiceBuildsInSlots
              builtin = (mkTestBuildDrv "" (output 'q') "") {drvBuilder = "builtin:fetchurl", drvArgs = [], drvPlatform = OtherPlatform "builtin", drvEnv = Map.empty}
              refusalOf config drv = (\said -> Builder.brReason said <> " " <> Builder.brHint said) <$> Builder.builderRefusalFor config drv
              refusal = refusalOf nothing program
              namesTheSetting text = all (`T.isInfixOf` text) ["builds only as build accounts", "'build-users-group'", "the daemon's administrator"] && not ("build-users-group =" `T.isInfixOf` text)
          allowed <- asSlot "the group named" named slotPath (derivation slotPath)
          pure $
            assertEqual "the service's token holds both privileges, so it builds only in slots" Ops.RunsInSlots account
              `andThen` assertEqual ("a program is refused where the group is set to nothing, naming the setting, which read " <> T.pack (show refusal)) True (maybe False namesTheSetting refusal)
              `andThen` assertEqual "a builtin is not refused where the group is set to nothing" Nothing (refusalOf nothing builtin)
              `andThen` assertEqual "a program is not refused where the group is named" Nothing (refusalOf named program)
              `andThen` allowed,
        -- The container is the sandbox: under sandbox = true, which is the
        -- setting's default for this process, a build runs as a slot in a
        -- container of its own, and a client the daemon does not trust has
        -- its program built so too.
        slotCheck "a build under sandbox = true runs as a slot in a less privileged AppContainer of its own, holding the capabilities of a build that is not fixed-output, and its output is registered" $
          containedBuild "sandbox = true" (withHelper (sandboxSetting Sandbox.SandboxEnabled)) (namedOutput ContainedOutput),
        -- A build account may create an entry at any name in the store's
        -- directory and give it an access list that grants the service
        -- nothing, at its creation, which no right it holds is needed for.
        slotCheck "a tree a build plants at another derivation's output path, with an access list that grants the service nothing, is moved aside when that derivation is built, and that build succeeds and registers its output" $ do
          let victim = namedOutput PlantedOutput
              state = stateDirectory (unStoreDir storeDir)
              asideOf name = (takeFileName (onDisk victim) <> ".leftover.") `isPrefixOf` name
              listedIn dir = either (\(_ :: IOException) -> []) id <$> try (Dir.listDirectory dir)
          planting <- built (withHelper id) (derivationRunning ["plant-closed", onDisk victim, T.unpack (sidText storeCapability)] (namedOutput PlantingOutput))
          -- The service cannot open the node to ask after it, so its name is
          -- looked for in the store's directory.
          planted <- elem (takeFileName (onDisk victim)) <$> listedIn (unStoreDir storeDir)
          closed <- either (\(_ :: IOException) -> True) (const False) <$> try (Dir.listDirectory (onDisk victim))
          result <- built (withHelper id) (derivation victim)
          registered <- isValid store victim
          stateEntries <- listedIn state
          moved <- or <$> traverse (fmap (any asideOf) . listedIn . (state </>)) stateEntries
          pure $
            assertEqual ("the planting build failed, which " <> describeBuild planting) True (case planting of Builder.BuildFailure _ _ -> True; Builder.BuildSuccess _ -> False)
              `andThen` assertEqual "a tree is at the other output's path" True planted
              `andThen` assertEqual "the service cannot list it" True closed
              `andThen` assertEqual ("the build of that derivation succeeded, which " <> describeBuild result) True (case result of Builder.BuildSuccess _ -> True; Builder.BuildFailure _ _ -> False)
              `andThen` assertEqual "its output is registered" True registered
              `andThen` assertEqual "the planted tree is in the state directory, moved aside" True moved,
        slotCheck "a daemon that is a service builds a program for a client it does not trust as a slot in a container, under the setting's default, and refuses that client a builtin that unpacks what it supplies" $ do
          account <- (`Ops.serviceBuilderAccount` Nothing) <$> BuildUser.heldPrivileges
          let untrusted config = config {Builder.bcBuilderAdmission = LocalStore.builderAdmission account Proto.NotTrusted (Builder.bcBuildUsers config)}
              settings = untrusted (withHelper id)
              unpacking = (mkTestBuildDrv "" (output 'q') "") {drvBuilder = "builtin:unpack", drvArgs = [], drvPlatform = OtherPlatform "builtin", drvEnv = Map.empty}
          program <- containedBuild "a client it does not trust" settings (namedOutput UntrustedOutput)
          pure $
            assertEqual "the setting's default" Sandbox.SandboxEnabled (Sandbox.scMode (Builder.bcSandbox settings))
              `andThen` program
              `andThen` assertEqual "a builtin that unpacks what the client supplies is refused" True (isJust (Builder.builderRefusalFor settings unpacking)),
        slotCheck "an account in the group that is no build slot's, holding no password, is never taken for one: with both slots taken the build waits, and runs as a slot once one is free" $ do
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
        slotCheck "a logon for an account other than the one the slot's lock was taken for is refused, naming the mismatch" $ do
          group <- buildersGroupSid
          let member = BuildUser.Member {BuildUser.memberAccount = TE.encodeUtf8 (saName (scSlotOne checks)), BuildUser.memberUid = bareSid two, BuildUser.memberGid = group, BuildUser.memberGroups = []}
          result <- BuildUser.logOn (passwordFilePath (unStoreDir storeDir)) Sandbox.Uncontained member
          case result of
            Left reason -> pure (assertEqual ("the refusal, " <> reason) True ("renamed or made again" `T.isInfixOf` reason))
            Right made -> do
              let BuildUser.SlotToken token = BuildUser.logonToken made
              void (c_close_handle token)
              pure (Fail "the logon was made"),
        slotCheck "a helper that sits in a directory an account other than SYSTEM, Administrators and TrustedInstaller owns is not run with the privileges that start a build as a build account: the build is refused with the reason" $ do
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
        slotCheck "a helper whose own owner is none of those, in a directory that is trusted, is refused, and the refusal names the file" $ do
          let path = output 'x'
              file = scDistrusted checks
          result <- built (configured (Just file) id) (derivation path)
          made <- Dir.doesPathExist (onDisk path)
          pure $ case result of
            Builder.BuildFailure message _ ->
              assertEqual ("the reason, " <> bytesText message) True (all (`T.isInfixOf` T.toLower (bytesText message)) ["the sandbox helper cannot be trusted", "cannot be trusted as the program the service runs", T.toLower (T.pack file)])
                `andThen` assertEqual "its output made" False made
            Builder.BuildSuccess _ -> Fail "a helper the runner owns was run",
        slotCheck "a failed build's directory is closed to every other account while the build runs, and is opened to read when it is kept, a link a build planted in it left as it was" $ do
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
              -- A build in a container is refused a junction to a directory
              -- outside its build directory, whatever that directory grants
              -- the container's capabilities, so the build that plants one
              -- runs as a slot in no container, as under sandbox = false.
              keeping = withHelper (sandboxSetting Sandbox.SandboxDisabled . \config -> config {ncKeepFailed = True})
              endedWith outcome = case outcome of
                Nothing -> "not within the wait"
                Just (Builder.BuildFailure message _) -> "failed, " <> bytesText message
                Just (Builder.BuildSuccess _) -> "succeeded"
          -- The system lets a build at Low integrity set a junction only to a
          -- directory it may write.
          makeDirectory target (accountsSddl (fxService fixture) [bareSid one, bareSid two])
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
        slotCheck "an output with a node the build gave another account the right to change is refused, in upstream's words, and nothing is registered" $ do
          let service = T.unpack (sidText (fxService fixture))
              relaxed = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
          root <- refusedWith "the output itself" relaxed (output 'p') (derivationRunning ["make-output-open", service, T.unpack usersSid] (output 'p')) ["suspicious ownership or permission on", "rejecting this build output"]
          inside <- refusedWith "a node in the output" relaxed (output 'q') (derivationRunning ["make-tree-open", service, T.unpack usersSid] (output 'q')) ["invalid ownership on file"]
          pure (root `andThen` inside),
        slotCheck "an output in which the build gave a file two names is registered with a file under each, which holds what the build wrote" $ do
          let path = namedOutput LinkedOutput
          result <- built (withHelper (sandboxSetting Sandbox.SandboxRelaxed)) (derivationRunning ["make-tree-linked"] path)
          case result of
            Builder.BuildFailure message _ -> pure (Fail ("the build failed: " <> bytesText message))
            Builder.BuildSuccess _ -> do
              registered <- isValid store path
              contents <- traverse (BS.readFile . (onDisk path </>)) ["child", "sub" </> "linked"]
              pure $
                assertEqual "the output is registered" True registered
                  `andThen` assertEqual "what the file under each name holds" ["built", "built"] contents,
        -- The process the build leaves is one the service may query and not
        -- end, so it stays while the checks run, and the slots are given back
        -- only once it has ended, as the install gives them back once whoever
        -- runs the machine has looked at what a build left.  It is started as
        -- the account of the slot the build runs as, while the build runs,
        -- where a process a launcher starts for the build is: the check is of
        -- the sweep and not of a launcher.
        slotCheck "a slot whose process the sweep could not end after a build is set aside: the build fails, the pool passes the slot over, and every slot set aside is refused and not waited for" $ do
          let path = output 'r'
              -- The process the build leaves is another logon of the slot's
              -- account, which the build's directory is closed to.  It says its
              -- ID, and what it does, in files of a directory every slot may
              -- write, and looks there for the file that tells it to end.  A
              -- build directory is removed when its build fails, and the ID
              -- would go with it; the store's root is open to the service,
              -- SYSTEM and Administrators alone, so a file made in it is one no
              -- slot sees.
              progressDir = base </> "locked-progress"
              marker = progressDir </> "leftover.id"
              progress = progressDir </> "leftover.log"
              release = progressDir </> "leftover.release"
              service = T.unpack (sidText (fxService fixture))
              settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
              setAside = Set.fromList . mapMaybe (T.stripSuffix ".quarantine" . T.pack)
              markerOf slot = pool </> quarantineFileName (bareSid slot)
              ranAsSlot result made = case result of
                Builder.BuildSuccess _ -> Just . TE.decodeUtf8Lenient <$> BS.readFile (onDisk made)
                Builder.BuildFailure _ _ -> pure Nothing
              leftoverCommand = unwords (map quoted (builderCommand (fxBuilder fixture) ["locked-escaped", service, marker, release, progress]))
              leftoverId :: IO (Maybe Word32)
              leftoverId = do
                written <- readWords marker
                pure $ case written of
                  Just [word] -> readMaybe (BS8.unpack word)
                  _ -> Nothing
          void (giveSlotsBack pool)
          slotGroup <- buildersGroupSid
          makeDirectory progressDir (slotSddl (fxService fixture) slotGroup)
          gatedBuild settings path ["make-output"] $ \build go -> do
            taken <- slotsTaken
            case taken of
              [slot] -> do
                leftover <- startAsBare slot leftoverCommand
                waitStarted <- getMonotonicTime
                void (waitUntilWithin startWaitMicros (isJust <$> leftoverId))
                waited <- subtract waitStarted <$> getMonotonicTime
                said <- leftoverId
                idFile <- describeFiles [marker, marker <> ".partial"]
                progressed <- describeProgress progress
                let idSaid = "the process started as " <> T.pack (show leftover) <> " wrote " <> T.pack (show said) <> " after " <> T.pack (showFFloat (Just 1) waited "") <> " seconds: " <> idFile <> ". The process's own account of what it did: " <> progressed
                (failed, whileHeld, markers, reasons, nextUser, refused, ended, afterwards, ownAccount) <- withProcessHeld (Just leftover) $ \leftoverState -> do
                  go
                  failed <- wait build
                  whileHeld <- leftoverState
                  markers <- setAside <$> Dir.listDirectory pool
                  reasons <- setAsideReasons pool (map bareSid [one, two])
                  next <- built settings (derivation (output 's'))
                  nextUser <- ranAsSlot next (output 's')
                  traverse_ (\other -> BS.writeFile (markerOf other) "set aside") [one, two]
                  refused <- timeout (2 * startWaitMicros) (built settings (derivation (output 't')))
                  -- The process ends once it is told to.
                  BS.writeFile release ""
                  ended <- waitUntilWithin startWaitMicros (processEnded <$> leftoverState)
                  afterwards <- leftoverState
                  ownAccount <- describeProgress progress
                  pure (failed, whileHeld, markers, reasons, nextUser, refused, ended, afterwards, ownAccount)
                -- The handle to the process is closed, which a logon session of
                -- the account that the process held would otherwise outlive.
                cleared <- giveSlotsBack pool
                remaining <- setAside <$> Dir.listDirectory pool
                again <- built settings (derivation (output 'u'))
                againUser <- ranAsSlot again (output 'u')
                Dir.removePathForcibly progressDir
                pure $
                  assertEqual ("the build failed for the process it left: " <> describeBuild failed) True (case failed of Builder.BuildFailure message _ -> "could not all be ended after the build" `T.isInfixOf` bytesText message; _ -> False)
                    `andThen` assertEqual ("the process it left said its ID, which is the one it started as: " <> idSaid) (Just leftover) (fromIntegral <$> said)
                    `andThen` assertEqual ("the process it left was running when the build ended, which the service may query and not end, " <> T.pack (show leftover)) ProcessRunning whileHeld
                    `andThen` assertEqual ("one slot is set aside, and it is one of the two: " <> reasons) True (Set.size markers == 1 && all (`elem` slotSids) markers)
                    `andThen` assertEqual "the next build ran as the slot that is not set aside" (Just True) ((\user -> user `elem` slotSids && Set.notMember user markers) <$> nextUser)
                    `andThen` assertEqual "with every slot set aside the build is refused, and not waited for" True (case refused of Just (Builder.BuildFailure message _) -> "is set aside" `T.isInfixOf` bytesText message; _ -> False)
                    `andThen` assertEqual ("the process ended once it was told to, which the service saw through the handle it held: " <> T.pack (show afterwards) <> ". The process's own account of what it did: " <> ownAccount) True ended
                    `andThen` assertEqual "giving the slots back" (Right ()) cleared
                    `andThen` assertEqual "none is set aside" Set.empty remaining
                    `andThen` assertEqual ("a slot is taken again, the one the process was in too, and it " <> describeBuild again) True (maybe False (`elem` slotSids) againUser)
              _ -> pure (Fail ("a running build holds the lock of one slot, which read " <> T.pack (show (map (sidText . bareSid) taken)))),
        slotCheck "a slot whose account has a process running before a build is set aside and the pool goes on to the next, so that with every slot refused the build fails and says so, and giving the slots back lets a build run" $ do
          let path = output 'v'
              settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
              setAside = Set.fromList . mapMaybe (T.stripSuffix ".quarantine" . T.pack)
              waiting slot = startAsBare slot (unwords (map quoted (builderCommand (fxBuilder fixture) ["wait"])))
          void (giveSlotsBack pool)
          before <- traverse (accountProcesses . bareSid) [one, two]
          firstPid <- waiting one
          secondPid <- waiting two
          (refused, markers, reasons, running, directoryKept) <- withProcessesHeld [firstPid, secondPid] $ \states -> do
            refused <- built settings (derivation path)
            markers <- setAside <$> Dir.listDirectory pool
            reasons <- setAsideReasons pool (map bareSid [one, two])
            running <- sequence states
            directoryKept <- Dir.doesDirectoryExist (BuildDir.buildDirFor storeDir path)
            pure (refused, markers, reasons, running, directoryKept)
          -- The handles to the two processes are closed, which a logon session
          -- of the account that each held would otherwise outlive.
          cleared <- giveSlotsBack pool
          next <- built settings (derivation (output 'w'))
          pure $
            assertEqual ("the build failed, saying that every slot is set aside: " <> describeBuild refused) True (case refused of Builder.BuildFailure message _ -> "is set aside" `T.isInfixOf` bytesText message; _ -> False)
              `andThen` assertEqual ("both slots are set aside: the pool went on to the next after the first: " <> reasons) (Set.fromList slotSids) markers
              `andThen` assertEqual ("each slot's process was ended, which the service saw through a handle it held to each: the slots' processes before were " <> T.pack (show before) <> ", the processes now " <> T.pack (show running) <> ", " <> reasons) [True, True] (map processEnded running)
              `andThen` assertEqual "a build that was refused leaves no directory" False directoryKept
              `andThen` assertEqual "giving the slots back" (Right ()) cleared
              `andThen` assertEqual ("a build runs again, and it " <> describeBuild next) True (case next of Builder.BuildSuccess _ -> True; _ -> False),
        slotCheck "a process left running in the slot a build would take sets that slot aside, and the build runs, and succeeds, in the other" $ do
          let settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
              setAside = Set.fromList . mapMaybe (T.stripSuffix ".quarantine" . T.pack)
              waiting slot = startAsBare slot (unwords (map quoted (builderCommand (fxBuilder fixture) ["wait"])))
              ranAsSlot result made = case result of
                Builder.BuildSuccess _ -> Just . TE.decodeUtf8Lenient <$> BS.readFile (onDisk made)
                Builder.BuildFailure _ _ -> pure Nothing
          void (giveSlotsBack pool)
          before <- traverse (accountProcesses . bareSid) [one, two]
          -- The slot the pool takes first, which is the one to leave a
          -- process in.
          probe <- built settings (derivation (output 'y'))
          probed <- ranAsSlot probe (output 'y')
          let (taken, spared) = if probed == Just (sidText (bareSid one)) then (one, two) else (two, one)
          stray <- waiting taken
          withProcessHeld (Just stray) $ \strayState -> do
            result <- built settings (derivation (output 'z'))
            markers <- setAside <$> Dir.listDirectory pool
            reasons <- setAsideReasons pool (map bareSid [one, two])
            running <- strayState
            user <- ranAsSlot result (output 'z')
            cleared <- giveSlotsBack pool
            pure $
              assertEqual "the first build ran as a slot" True (maybe False (`elem` slotSids) probed)
                `andThen` assertEqual ("the build succeeded, and it " <> describeBuild result <> ", the slots' processes before were " <> T.pack (show before) <> ", the slots set aside " <> reasons) True (case result of Builder.BuildSuccess _ -> True; _ -> False)
                `andThen` assertEqual ("the slot with the process is the one set aside: " <> reasons) (Set.singleton (sidText (bareSid taken))) markers
                `andThen` assertEqual "the build ran as the other slot" (Just (sidText (bareSid spared))) user
                `andThen` assertEqual ("the process was ended, which the service saw through a handle it held: " <> T.pack (show running)) True (processEnded running)
                `andThen` assertEqual "giving the slots back" (Right ()) cleared,
        -- A process that holds a file of the build directory open past the
        -- build's end, which the build's own removal then waits on until the
        -- service gives up on the file, leaves the directory where it is.  The
        -- removal runs masked, as the cleanups of a build do, and the build's
        -- slot is set aside for it.
        slotCheck "a build directory with a file another process holds an oplock on is left when the build ends, the warning says why, and the slot the build ran as is set aside" $ do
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
          taken <- BuildUser.withBuildUser logger (Builder.bcBuildUsers settings) Sandbox.Uncontained "held-build-directory" (const Nothing) (traverse building) `finally` (void (giveSlotsBack pool) *> Dir.removePathForcibly dir)
          warnings <- reverse <$> readIORef said
          let warned = any (\(level, message) -> level == LevelWarn && all (`BS.isInfixOf` message) ["cannot remove the build directory", "did not let go"]) warnings
          pure $
            assertEqual "a build user was taken, and the build directory held a file the other process held the oplock on, was left, and set the slot aside, and the process ended" (Right (Just (True, True, True, True))) taken
              `andThen` assertEqual "the warning" True warned,
        slotCheck "a slot's logon session ends when the last copy of its token is closed, and while a process of another account holds a copy the build stands and the slot waits for the session, which is recorded in the pool and does not set the slot aside" $ do
          let -- Give the slot to the holder, let the holder end or not as
              -- the function given says, and end the slot's logon.
              holding :: BuildUser.BuildUser -> (Maybe Handle -> Proc.ProcessHandle -> IO ()) -> IO (Either Text Word32, Either Text BuildUser.SlotEnd)
              holding user finish = bracket (Proc.createProcess slotHolder) endSlotHolder $ \(input, _, _, process) -> do
                handed <- BuildUser.handOverSlot user process
                () <- finish input process
                ended <- BuildUser.endSlotLogon user
                pure (handed, ended)
              taking :: (Maybe Handle -> Proc.ProcessHandle -> IO ()) -> IO (Either Text (Either Text Word32, Either Text BuildUser.SlotEnd))
              taking finish = fmap join (BuildUser.withBuildUser testLogger slotUsers Sandbox.Uncontained "/nix/store/x.drv" (const Nothing) (maybe (pure (Left "no slot was taken")) (fmap Right . (`holding` finish))))
              waitedFor kept = case kept of
                Right (_, Right (BuildUser.SlotWaits session)) -> Just session
                _ -> Nothing
          gone <- taking (\input process -> traverse_ hClose input *> void (Proc.waitForProcess process))
          kept <- taking (\_ _ -> pure ())
          given <- slotsFree
          aside <- slotsAside
          records <- traverse (SlotWait.readWait pool . bareSid) [one, two]
          cleared <- giveSlotsBack pool
          pure $
            assertEqual "the copy's holder ended: the token was handed over, and the logon ended" True (case gone of Right (Right _, Right BuildUser.SlotEnded) -> True; _ -> False)
              `andThen` assertEqual ("the copy's holder ran: the token was handed over, the logon did not end, and the build stands with its slot waiting for the session, " <> T.pack (show kept)) True (isJust (waitedFor kept))
              `andThen` assertEqual ("the one slot that waits has its session recorded, and the other has no record, " <> T.pack (show records)) (maybeToList (waitedFor kept)) [SlotWait.waitSession record | Right (Just record) <- records]
              `andThen` assertEqual "each slot's lock free again" True given
              `andThen` assertEqual ("no slot is set aside, and it read " <> T.pack (show aside)) [] (map fst aside)
              `andThen` assertEqual "giving the slots back" (Right ()) cleared,
        -- A slot that waits for a session is passed over as a taken slot is:
        -- with the other slot's lock held, the build waits for a free slot and
        -- takes none, and the waiting slot is not set aside.  The session is a
        -- logon of the slot's account that the check holds open, so that it
        -- is listed until the check closes its token; once it is gone the
        -- slot is taken again and its record is gone.
        slotCheck "a slot that waits for a logon session is passed over and not set aside while the system lists the session, and is taken again, its record removed, once the session ends" $
          withLockHeld two $ do
            SlotWait.Moment now boot <- BuildUser.currentMoment
            (record, written, whileListed, asideWhileListed, stillRecorded) <- withLogon (bareAccount one) $ \held -> do
              let waiting = SlotWait.SlotWait (LogonSession (loggedSession held)) now boot
              made <- SlotWait.recordWait pool (bareSid one) waiting
              taken <- timeout passedOverWaitMicros (takingASlot slotUsers)
              aside <- slotsAside
              found <- SlotWait.readWait pool (bareSid one)
              pure (waiting, made, taken, aside, found)
            afterwards <- timeout startWaitMicros (takingASlot slotUsers)
            afterRecord <- SlotWait.readWait pool (bareSid one)
            cleared <- giveSlotsBack pool
            pure $
              assertEqual "the wait is recorded" (Right ()) written
                `andThen` assertEqual "while the session is listed no slot is taken: the waiting slot is passed over, and the other is held" Nothing whileListed
                `andThen` assertEqual ("and no slot is set aside, " <> T.pack (show asideWhileListed)) [] (map fst asideWhileListed)
                `andThen` assertEqual "and the record stays" (Right (Just record)) stillRecorded
                `andThen` assertEqual "once the session ended the waiting slot is taken" (Just (Right (Just (bareSid one)))) afterwards
                `andThen` assertEqual "and its record is removed" (Right Nothing) afterRecord
                `andThen` assertEqual "giving the slots back" (Right ()) cleared,
        -- A session still listed past the limit sets the slot aside, with a
        -- reason that names the session: the record says the wait began at
        -- the start of the clock, on the machine that is running.
        slotCheck "a slot that waits for a logon session the system still lists past the limit is set aside, for a reason that names the session, and its record is removed" $
          withLockHeld two $ do
            SlotWait.Moment _ boot <- BuildUser.currentMoment
            (written, taken, aside, afterRecord, session) <- withLogon (bareAccount one) $ \held -> do
              let session = LogonSession (loggedSession held)
              made <- SlotWait.recordWait pool (bareSid one) (SlotWait.SlotWait session 0 boot)
              outcome <- timeout passedOverWaitMicros (takingASlot slotUsers)
              marked <- slotsAside
              remaining <- SlotWait.readWait pool (bareSid one)
              pure (made, outcome, marked, remaining, session)
            cleared <- giveSlotsBack pool
            pure $
              assertEqual "the wait is recorded" (Right ()) written
                `andThen` assertEqual "no slot is taken: the waiting slot was set aside and the other is held" Nothing taken
                `andThen` assertEqual ("the slot is set aside, naming the session, which read " <> T.pack (show aside)) True (case aside of [(sid, reason)] -> sid == bareSid one && sessionText session `T.isInfixOf` reason; _ -> False)
                `andThen` assertEqual "its record is removed" (Right Nothing) afterRecord
                `andThen` assertEqual "giving the slots back" (Right ()) cleared,
        -- The build's own logon session is kept listed by a process of it that
        -- the service cannot open: started outside the build's job with a copy
        -- of the builder's token, it opens the output for writing (sharing it
        -- for reading, writing and deletion), shuts the service out of its own
        -- access list, and waits to be told that the build is over, then
        -- writes through the handle it kept.  The sweep finds nothing to end,
        -- so the build stands with its slot waiting for the session, and the
        -- output is registered from a copy that the process holds no handle
        -- to: the process's write reaches neither what is registered nor
        -- what was recorded of it.
        slotCheck "a build whose own logon session stays listed for a process the service cannot open, which holds the output open for writing, stands with its slot waiting, and registers the output from a copy that the process's write after the build does not reach" $ do
          let path = namedOutput PrivateCopyOutput
              shared = base </> "private-copy"
              pidFile = shared </> "builder.pid"
              builderRelease = shared </> "builder.release"
              marker = shared </> "writer"
              proceed = shared </> "proceed"
              ended = shared </> "ended"
              service = T.unpack (sidText (fxService fixture))
              -- The builder and the process it starts write to a directory
              -- that no container is granted, so the build runs as a slot
              -- in no container, as under sandbox = false.
              settings = withHelper (sandboxSetting Sandbox.SandboxDisabled)
              writer = unwords (map quoted (builderCommand (fxBuilder fixture) ["hold-writing", service, onDisk path, marker, proceed, ended]))
              -- What the registered output holds and whether its archive
              -- hashes to what the store recorded for it.
              registered = do
                content <- BS.readFile (onDisk path)
                actual <- CHash.formatNixHash <$> ExecBit.narHashOfPath (volumeCaseHack (stCaseSensitivity store)) (onDisk path)
                recorded <- fmap piNarHash <$> queryPathInfo (stDB store) path
                pure (content, Just actual == recorded)
          makeDirectory shared (accountsSddl (fxService fixture) [bareSid one, bareSid two])
          said <- newIORef []
          let capturing = store {stLogger = capturingLogger said}
          withLockHeld two $ do
            (steps, result) <- gatedBuildIn capturing settings path ["make-output-noting", pidFile, builderRelease] $ \build go -> do
              go
              noting <- waitUntil (isJust <$> readPid pidFile)
              builderPid <- readPid pidFile
              hidden <- traverse (`startAsProcessOf` writer) builderPid
              opened <- waitUntil (Dir.doesFileExist marker)
              BS.writeFile builderRelease ""
              (,) (noting, isJust hidden, opened) <$> wait build
            before <- registered
            waitRecord <- SlotWait.readWait pool (bareSid one)
            asideWhileWaiting <- slotsAside
            -- The wait is made to have run past its limit while the process
            -- holds on, which sets the slot aside, and does not end the
            -- process the service cannot open.
            limitReached <- case waitRecord of
              Right (Just record) -> do
                void (SlotWait.recordWait pool (bareSid one) record {SlotWait.waitSince = 0})
                taken <- timeout passedOverWaitMicros (takingASlot slotUsers)
                marked <- slotsAside
                holding <- not <$> Dir.doesFileExist ended
                pure (Just (taken, marked, holding))
              _ -> pure Nothing
            BS.writeFile proceed ""
            wrote <- waitUntilWithin startWaitMicros (Dir.doesFileExist ended)
            written <- readWords ended
            after <- registered
            messages <- reverse <$> readIORef said
            cleared <- giveSlotsBack pool
            pure $
              assertEqual "the build, the process that held the output and the file that told the build's pid" (True, True, True) steps
                `andThen` assertEqual ("the build stood, " <> describeBuild result) True (case result of Builder.BuildSuccess _ -> True; _ -> False)
                `andThen` assertEqual ("the slot waited for the session, which the pool recorded, and was not set aside, " <> T.pack (show (waitRecord, asideWhileWaiting))) True (case (waitRecord, asideWhileWaiting) of (Right (Just record), []) -> SlotWait.waitSession record /= LogonSession 0; _ -> False)
                `andThen` assertEqual "the build said that the output was registered from a copy" True (any ("is registered from a copy" `BS.isInfixOf`) messages)
                `andThen` assertEqual "the registered output holds what the build wrote and hashes to what was recorded" (heldOutputPayload, True) before
                `andThen` assertEqual ("past the limit the slot is set aside, naming the session, and the process the service cannot open is not ended, " <> T.pack (show limitReached)) True (case (limitReached, waitRecord) of (Just (Nothing, [(sid, reason)], True), Right (Just record)) -> sid == bareSid one && sessionText (SlotWait.waitSession record) `T.isInfixOf` reason; _ -> False)
                `andThen` assertEqual "the process wrote through the handle it held, after the build" (True, Just ["0"]) (wrote, written)
                `andThen` assertEqual "the registered output still holds what the build wrote and still hashes to what was recorded" (heldOutputPayload, True) after
                `andThen` assertEqual "giving the slots back" (Right ()) cleared,
        -- The copy is made through the handles of the tree's nodes, so a
        -- junction in the tree is copied as a link to where it led and
        -- nothing it leads to is in the copy, and every node of the copy is
        -- made with the access list the staging directory passes down, which
        -- is the service's alone: it names no build account, so none may
        -- change a node of the copy while it is in staging or after it is
        -- moved to the output's name.
        slotCheck "a private copy holds a junction in the tree as a link and nothing it leads to, keeps each file's bytes and executable mark, and has no entry for any account but the service in the access list of any node, as a node made in the staging directory has" $
          do
            let tree = unStoreDir storeDir </> "private-copy-tree"
                lure = base </> "private-copy-lure"
                nested = tree </> "sub"
                junction = nested </> "junction"
                plain = tree </> "plain"
                executable = tree </> "executable"
                inner = nested </> "inner"
                contents = [(plain, "plain bytes"), (executable, "executable bytes"), (inner, "inner bytes")]
                -- What each entry of a node's list grants and to whom, as its
                -- type, rights and SID.  The flags are left out: the entry of
                -- the root, which is renamed to its name, reads as explicit
                -- where every other node's reads as inherited.
                listOf node = fmap (fmap (fmap (map (\entry -> (DirDacl.deType entry, DirDacl.deMask entry, DirDacl.deSid entry)) . DirDacl.daclEntries))) (try (DirDacl.entryDacl node)) :: IO (Either IOException (Maybe [(Word8, Word32, Maybe Text)]))
                stagingNames = filter ("tmp-" `isPrefixOf`) <$> Dir.listDirectory (unStoreDir storeDir)
            Dir.createDirectoryIfMissing True lure
            BS.writeFile (lure </> lureFileName) "a file the junction leads to"
            Dir.createDirectoryIfMissing True nested
            traverse_ (uncurry BS.writeFile) contents
            ExecBit.markExecutable executable
            made <- plantedJunction junction lure
            -- An output is canonical before it is copied, which the copy
            -- requires of each node it reads.
            canonicalizeMetadata tree
            targetBefore <- try (Dir.getSymbolicLinkTarget junction) :: IO (Either IOException FilePath)
            stagingBefore <- stagingNames
            copied <- replaceWithPrivateCopy store tree
            stagingAfter <- stagingNames
            top <- Dir.listDirectory tree
            inside <- Dir.listDirectory nested
            junctionTag <- reparseTag junction
            targetAfter <- try (Dir.getSymbolicLinkTarget junction) :: IO (Either IOException FilePath)
            bytes <- traverse (BS.readFile . fst) contents
            marks <- traverse ExecBit.isExecutable [plain, executable, inner]
            lists <- traverse listOf [tree, plain, executable, nested, inner]
            -- What a file and a directory made in a staging directory carry.
            (fileList, directoryList) <- bracket (createStagingDirectory storeDir) removeTree $ \staging -> do
              BS.writeFile (staging </> "file") ""
              Dir.createDirectory (staging </> "directory")
              (,) <$> listOf (staging </> "file") <*> listOf (staging </> "directory")
            let service = sidText (fxService fixture)
                named = [sid | Right (Just granted) <- lists, (_, _, sid) <- granted]
            pure $
              assertEqual "the junction was made" 0 made
                `andThen` assertEqual "the tree was copied" (Right ()) copied
                `andThen` assertEqual "the tree holds the entries it held, the junction among them and nothing of what it leads to" (["executable", "plain", "sub"], ["inner", "junction"]) (sort top, sort inside)
                `andThen` assertEqual "the junction is a link now, a symbolic link, to where it led" (symbolicLinkTag, targetBefore) (junctionTag, targetAfter)
                `andThen` assertEqual "each file holds its bytes" (map snd contents) bytes
                `andThen` assertEqual "the executable keeps its mark and no other file has one" [False, True, False] marks
                `andThen` assertEqual "no staging directory is left" stagingBefore stagingAfter
                `andThen` assertEqual ("every node's list has the service's entries alone, " <> T.pack (show lists)) True (not (null named) && all (== Just service) named)
                `andThen` assertEqual "each node's list is the list of a node made in the staging directory: a file's and a directory's" [directoryList, fileList, fileList, directoryList, fileList] lists,
        -- The copy reads the original through the handle of each node it
        -- judges, never by a path.  The service holds a file of the tree
        -- while the copy waits on it, and a directory the copy has yet to
        -- enter is swapped for a junction to a directory of another tree.
        -- A copy that opened the directory by its path would be led through
        -- the junction to what the service may read; the copy opens it as
        -- the node it is, finds a node that is not as the build left it,
        -- and fails, naming it, with nothing taken and nothing left.
        slotCheck "a private copy that waits on a file of the tree and finds a directory it has yet to enter swapped for a junction is refused, naming the junction, and takes nothing of what the junction leads to" $
          do
            let tree = unStoreDir storeDir </> "private-copy-swap"
                lure = base </> "private-copy-swap-lure"
                heldDirectory = tree </> "a-held"
                heldFile = heldDirectory </> "file"
                swapped = tree </> "z-swapped"
                marker = base </> "private-copy-swap-held"
                release = base </> "private-copy-swap-release"
                storeNames = Dir.listDirectory (unStoreDir storeDir)
            Dir.createDirectoryIfMissing True lure
            BS.writeFile (lure </> lureFileName) "a file the junction leads to"
            Dir.createDirectoryIfMissing True heldDirectory
            Dir.createDirectory swapped
            BS.writeFile heldFile "held bytes"
            BS.writeFile (swapped </> "inner") "inner bytes"
            canonicalizeMetadata tree
            namesBefore <- sort <$> storeNames
            copyMayStart <- newEmptyMVar
            (held, copied) <- withAsync (takeMVar copyMayStart *> replaceWithPrivateCopy store tree) $ \copying -> do
              held <- oplockedOn fixture HeldByService heldFile marker release (Just (release <> brokenSuffix)) $ do
                putMVar copyMayStart ()
                -- The copy opens the file, which breaks the oplock, and
                -- waits on the holder to read it.
                waiting <- waitUntil (Dir.doesFileExist (release <> brokenSuffix))
                removal <- try (removeTree swapped) :: IO (Either IOException ())
                made <- plantedJunction swapped lure
                pure (waiting, removal, made)
              (,) held <$> wait copying
            namesAfter <- sort <$> storeNames
            treeKept <- Dir.doesDirectoryExist tree
            lureKept <- BS.readFile (lure </> lureFileName)
            junctionTag <- reparseTag swapped
            removeTree tree
            Dir.removeDirectoryRecursive lure
            let (waiting, removal, made) = oplockedResult held
            pure $
              assertEqual ("the oplock was granted, " <> describeOplock held) (Just ["0"]) (oplockedGranted held)
                `andThen` assertEqual "the copy was waiting on the held file when the directory was swapped" True waiting
                `andThen` assertEqual "the directory was removed and the junction made in its place" (Right (), 0) (removal, made)
                `andThen` assertEqual "the holder held the oplock to the end" (Just 0) (oplockedHolder held)
                `andThen` ( case copied of
                              Left message -> assertEqual ("the copy failed naming the junction, which read " <> message) True (T.pack swapped `T.isInfixOf` message)
                              Right () -> Fail "the copy of a tree whose directory was swapped for a junction succeeded"
                          )
                `andThen` assertEqual "the original tree is where it was, the junction in it" (True, True) (treeKept, junctionTag /= 0)
                `andThen` assertEqual "nothing was added to the store and no staging directory is left" namesBefore namesAfter
                `andThen` assertEqual "what the junction leads to is as it was" "a file the junction leads to" lureKept,
        -- A node made in the tree after it was made canonical is not as the
        -- build left it, whoever made it, and the copy fails naming it.  One
        -- is made by the service, which owns it where it is made but gives
        -- it the list its directory passes down, and one by the account of a
        -- slot, which owns it.
        slotCheck "a private copy of a tree with a node made in it after the tree was made canonical, by the service or by a slot's account, is refused, naming the node, and takes nothing" $
          do
            let byService = unStoreDir storeDir </> "private-copy-late-service"
                bySlot = unStoreDir storeDir </> "private-copy-late-slot"
                shared = base </> "private-copy-late-shared"
                slotMade = shared </> "slot-made"
                lateNode = "late"
                storeNames = Dir.listDirectory (unStoreDir storeDir)
                copyLeaving tree = do
                  before <- sort <$> storeNames
                  copied <- replaceWithPrivateCopy store tree
                  after <- sort <$> storeNames
                  pure (copied, before == after)
            for_ [byService, bySlot] $ \tree -> do
              Dir.createDirectory tree
              BS.writeFile (tree </> "file") "a file the tree held"
              canonicalizeMetadata tree
            BS.writeFile (byService </> lateNode) "made after"
            makeDirectory shared (accountsSddl (fxService fixture) [bareSid one])
            void (startAsBare one (unwords (map quoted (builderCommand (fxBuilder fixture) ["create", slotMade]))))
            -- The file is moved into the tree as it was made, so that it
            -- keeps the slot's account as its owner, once the process that
            -- made it has let go of it.
            moved <- waitUntil (isRight <$> (try (Dir.renameFile slotMade (bySlot </> lateNode)) :: IO (Either IOException ())))
            (serviceCopied, serviceUnchanged) <- copyLeaving byService
            (slotCopied, slotUnchanged) <- copyLeaving bySlot
            serviceKept <- Dir.doesFileExist (byService </> "file")
            slotKept <- Dir.doesFileExist (bySlot </> "file")
            pure $
              assertEqual "the slot's file was moved into the tree" True moved
                `andThen` ( case serviceCopied of
                              Left message -> assertEqual ("the copy failed naming the service's node, which read " <> message) True (T.pack (byService </> lateNode) `T.isInfixOf` message)
                              Right () -> Fail "the copy of a tree with a node the service made in it after it was made canonical succeeded"
                          )
                `andThen` ( case slotCopied of
                              Left message ->
                                assertEqual ("the copy failed naming the slot's node, which read " <> message) True (T.pack (bySlot </> lateNode) `T.isInfixOf` message)
                                  `andThen` assertEqual ("it names the slot's account as its owner, which read " <> message) True (sidText (bareSid one) `T.isInfixOf` message)
                              Right () -> Fail "the copy of a tree with a node a slot's account made in it after it was made canonical succeeded"
                          )
                `andThen` assertEqual "neither copy left anything in the store" (True, True) (serviceUnchanged, slotUnchanged)
                `andThen` assertEqual "each tree is where it was" (True, True) (serviceKept, slotKept),
        -- A directory the copy makes is as case sensitive as the one it
        -- copies, as an unpacked archive's is, so that names that differ in
        -- case only stay two; a directory that folds names stays one that
        -- does.  A link the copy makes is of the kind the link it copies is,
        -- a directory's or a file's, whether or not its target is there,
        -- and is made with the privilege that creates a link held disabled
        -- by the service, as a service holds it: the system turns it on for
        -- the call that makes the link.
        slotCheck "a private copy makes a directory case sensitive where the directory it copies is, and each link of the kind of the link it copies, a dangling one included, with the privilege to create a link held disabled" $
          do
            let tree = unStoreDir storeDir </> "private-copy-kinds"
                sensitive = tree </> "sensitive"
                folding = tree </> "folding"
                real = tree </> "real"
                plainFile = tree </> "plain-file"
                links = [(tree </> "directory-link", "real", True), (tree </> "file-link", "plain-file", False), (tree </> "dangling-directory-link", "absent", True)]
                names = ["Name", "name"]
            Dir.createDirectory tree
            Dir.createDirectory sensitive
            flagged <- trySetCaseSensitiveDir sensitive
            Dir.createDirectory folding
            Dir.createDirectory real
            BS.writeFile plainFile "plain bytes"
            BS.writeFile (folding </> "file") "folding bytes"
            -- The service holds the privilege disabled, as its own step
            -- leaves it, and the links are made all the same.
            enableOwnPrivilege linkPrivilege
            BuildUser.disableServicePrivileges
            heldBefore <- ownPrivilegeState linkPrivilege
            when flagged $ traverse_ (\name -> BS.writeFile (sensitive </> name) (BS8.pack name)) names
            for_ links $ \(link, target, towardsDirectory) -> (if towardsDirectory then Dir.createDirectoryLink else Dir.createFileLink) target link
            canonicalizeMetadata tree
            copied <- replaceWithPrivateCopy store tree
            heldAfter <- ownPrivilegeState linkPrivilege
            copiedNames <- sort <$> Dir.listDirectory sensitive
            contents <- traverse (BS.readFile . (sensitive </>)) names
            foldedRead <- Dir.doesFileExist (folding </> "FILE")
            copiedLinks <- traverse (\(link, _, _) -> (,,) <$> reparseTag link <*> listedAsDirectory link <*> Dir.getSymbolicLinkTarget link) links
            let expected = [(symbolicLinkTag, towardsDirectory, target) | (_, target, towardsDirectory) <- links]
            pure $
              assertEqual "the volume lets a directory be made case sensitive" True flagged
                `andThen` assertEqual "the service holds the privilege to create a link, disabled, before the links are made" 1 heldBefore
                `andThen` assertEqual "the tree was copied" (Right ()) copied
                `andThen` assertEqual "the service holds it disabled after the links are copied" 1 heldAfter
                `andThen` assertEqual "the case sensitive directory holds both names, and each holds its bytes" (names, map BS8.pack names) (copiedNames, contents)
                `andThen` assertEqual "the directory that folds names still does" True foldedRead
                `andThen` assertEqual "each link is a symbolic link of its kind to the target it had" expected copiedLinks,
        -- The sweep of the slot's account does not reach a process of another
        -- account, so a build's output is registered from a copy whether or
        -- not its session is still listed.
        slotCheck "a build whose logon session ended with it registers its output from a copy as well, and no slot waits" $ do
          let path = namedOutput EndedSessionOutput
              settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
          said <- newIORef []
          let capturing = store {stLogger = capturingLogger said}
          result <- builtIn capturing settings (derivationRunning ["make-output"] path)
          messages <- readIORef said
          aside <- slotsAside
          waitRecords <- traverse (SlotWait.readWait pool . bareSid) [one, two]
          pure $
            assertEqual ("the build succeeded, " <> describeBuild result) True (case result of Builder.BuildSuccess _ -> True; _ -> False)
              `andThen` assertEqual "the build said that the output was registered from a copy" True (any ("is registered from a copy" `BS.isInfixOf`) messages)
              `andThen` assertEqual "no slot waits and none is set aside" ([], [Right Nothing, Right Nothing]) (map fst aside, waitRecords),
        slotCheck "a build whose slot's account has another logon session once the build ended fails, naming the session, registers nothing, and sets the slot aside" $ do
          let path = output 'e'
              settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
          -- The other slot's lock is held, so that the build can take only
          -- the slot whose account has the second logon, which is made once
          -- the build runs, after the service has asked about the account's
          -- sessions, and held through the build's end.
          withLockHeld two $ do
            (session, result) <- gatedBuild settings path ["make-output"] $ \build release ->
              withLogon (bareAccount one) $ \extra -> release *> ((,) (loggedSession extra) <$> wait build)
            made <- Dir.doesPathExist (onDisk path)
            aside <- slotsAside
            cleared <- giveSlotsBack pool
            pure $ case result of
              Builder.BuildFailure message _ ->
                assertEqual ("the build failed naming the other session, " <> bytesText message) True (sessionText (LogonSession session) `T.isInfixOf` bytesText message)
                  `andThen` assertEqual "its output made" False made
                  `andThen` assertEqual ("the slot is set aside, naming the session, which read " <> T.pack (show aside)) True (case aside of [(sid, reason)] -> sid == bareSid one && sessionText (LogonSession session) `T.isInfixOf` reason; _ -> False)
                  `andThen` assertEqual "giving the slots back" (Right ()) cleared
              Builder.BuildSuccess _ -> Fail "the build ran and succeeded with another logon session of its account held",
        -- A process of the slot's account whose access list grants the
        -- service nothing is not among the account's processes the service
        -- lists to end: only the logon sessions of the account show it.  It
        -- is started as the account while the build runs, where a process a
        -- launcher starts for the build is.  The other slot's lock is held,
        -- so that the build can take only the slot the process is started
        -- as.
        slotCheck "a build whose slot's account has a process started while it ran, whose access list grants the service nothing, fails naming a logon session of its account, registers nothing, and sets the slot aside" $ do
          let path = output '3'
              shared = base </> "hidden-process"
              marker = shared </> "process"
              ended = shared </> "ended"
              service = T.unpack (sidText (fxService fixture))
              settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
              hidden = unwords (map quoted (builderCommand (fxBuilder fixture) ["hidden-escaped", service, marker, ended]))
          makeDirectory shared (accountsSddl (fxService fixture) [bareSid one, bareSid two])
          withLockHeld two $ do
            (started, result) <- gatedBuild settings path ["make-output"] $ \build go -> do
              void (startAsBare one hidden)
              appeared <- waitUntil (Dir.doesFileExist marker)
              go
              (,) appeared <$> wait build
            made <- Dir.doesPathExist (onDisk path)
            aside <- slotsAside
            gone <- waitUntilWithin startWaitMicros (Dir.doesFileExist ended)
            cleared <- giveSlotsBack pool
            pure $
              assertEqual "the process started" True started
                `andThen` ( case result of
                              Builder.BuildFailure message _ -> assertEqual ("the build failed naming a logon session, " <> bytesText message) True ("logon session" `T.isInfixOf` bytesText message)
                              Builder.BuildSuccess _ -> Fail "the build ran and succeeded with a process of its account left that the service could not list"
                          )
                `andThen` assertEqual "its output made" False made
                `andThen` assertEqual ("one slot is set aside, for a logon session, which read " <> T.pack (show aside)) True (case aside of [(_, reason)] -> "logon session" `T.isInfixOf` reason; _ -> False)
                `andThen` assertEqual "the process ended of itself" True gone
                `andThen` assertEqual "giving the slots back" (Right ()) cleared,
        -- A logon of the slot's account made with credentials used for the
        -- network only, while the account's token is impersonated, is a
        -- logon session of the account.
        slotCheck "a logon session made while a slot's account is impersonated, with credentials used for the network only, and held through a build fails the build, which names the session, registers nothing, and sets the slot aside" $ do
          let path = output '4'
              settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
          withLockHeld two $ do
            -- The session is made once the build runs, and held through its end.
            (session, result) <- gatedBuild settings path ["make-output"] $ \build release ->
              withNewCredentials one (bareAccount one) $ \held -> release *> ((,) held <$> wait build)
            made <- Dir.doesPathExist (onDisk path)
            aside <- slotsAside
            cleared <- giveSlotsBack pool
            pure $ case result of
              Builder.BuildFailure message _ ->
                assertEqual ("the build failed naming the session, " <> bytesText message) True (sessionText (LogonSession session) `T.isInfixOf` bytesText message)
                  `andThen` assertEqual "its output made" False made
                  `andThen` assertEqual ("the slot is set aside, naming the session, which read " <> T.pack (show aside)) True (case aside of [(sid, reason)] -> sid == bareSid one && sessionText (LogonSession session) `T.isInfixOf` reason; _ -> False)
                  `andThen` assertEqual "giving the slots back" (Right ()) cleared
              Builder.BuildSuccess _ -> Fail "the build ran and succeeded with a logon session of its account held",
        -- The same kind of logon, made as another account and naming this
        -- slot's, is that other account's logon session, and not the slot's.
        slotCheck "a logon session made while another account is impersonated, with credentials used for the network only that name a slot's account, does not fail a build in the slot or set it aside" $ do
          let path = output '5'
              settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
          withLockHeld two $ do
            -- A slot set aside for it would leave the build waiting for the
            -- other, which is held, so the wait is bounded.
            result <- withNewCredentials two (bareAccount one) (const (timeout startWaitMicros (built settings (derivation path))))
            user <- maybe (pure Nothing) (`slotRanAs` path) result
            aside <- slotsAside
            cleared <- giveSlotsBack pool
            pure $
              assertEqual "the build ended within the wait" True (isJust result)
                `andThen` assertEqual ("the build succeeded as the slot the credentials name, " <> T.pack (show user)) (Just (sidText (bareSid one))) user
                `andThen` assertEqual ("no slot is set aside, which read " <> T.pack (show aside)) [] (map fst aside)
                `andThen` assertEqual "giving the slots back" (Right ()) cleared,
        slotCheck "a slot whose account has another logon session before a build is set aside, naming the session, and the build runs, and succeeds, in the other" $ do
          let settings = withHelper (sandboxSetting Sandbox.SandboxRelaxed)
          -- The slot the pool takes first, which is the one to hold a logon
          -- of.
          probe <- built settings (derivation (output '6'))
          probed <- slotRanAs probe (output '6')
          let (taken, spared) = if probed == Just (sidText (bareSid one)) then (one, two) else (two, one)
          (session, result) <- withLogon (bareAccount taken) $ \extra -> do
            outcome <- built settings (derivation (output '0'))
            pure (loggedSession extra, outcome)
          user <- slotRanAs result (output '0')
          aside <- slotsAside
          cleared <- giveSlotsBack pool
          pure $
            assertEqual "the first build ran as a slot" True (maybe False (`elem` slotSids) probed)
              `andThen` assertEqual "the build succeeded, as the other slot" (Just (sidText (bareSid spared))) user
              `andThen` assertEqual ("the slot with the logon is the one set aside, naming the session, which read " <> T.pack (show aside)) True (case aside of [(sid, reason)] -> sid == bareSid taken && sessionText (LogonSession session) `T.isInfixOf` reason; _ -> False)
              `andThen` assertEqual "giving the slots back" (Right ()) cleared,
        -- The logon's end is checked and the slot set aside on the way out of
        -- a build whose action threw as on the way out of one that returned.
        slotCheck "a slot whose account has another logon session because the build's action made one and threw is set aside as one whose action returned is, and the exception goes on" $ do
          let users = BuildUser.buildUsersFor BuildUser.CanStartAsAccount pool (BS8.pack buildersGroupName)
              -- A process that waits for its input, to be given the slot.
              holder = (Proc.proc (system32 fixture </> "findstr.exe") ["x"]) {Proc.std_in = Proc.CreatePipe, Proc.std_out = Proc.NoStream, Proc.std_err = Proc.NoStream}
              endHolder (_, _, _, process) = Proc.terminateProcess process *> void (Proc.waitForProcess process)
              thrown = userError "the build's action threw"
              slotOf user = find ((== BuildUser.buildUserSid user) . Just . bareSid) [one, two]
              -- The token is handed over and its holder ends, so that the
              -- build's own session ends and the checks go on to ask about
              -- the others; a logon of the account that outlives the
              -- action is the other.
              acting extras handles@(_, _, _, process) user = do
                void (BuildUser.handOverSlot user process)
                endHolder handles
                traverse_ (\slot -> logOn (bareAccount slot) >>= \extra -> atomicModifyIORef' extras (\held -> (extra : held, ()))) (slotOf user)
                ioError thrown
              closeExtras = traverse_ (void . c_close_handle . loggedToken) <=< readIORef
          outcome <- bracket (newIORef []) closeExtras $ \extras ->
            bracket (Proc.createProcess holder) endHolder $ \handles ->
              try (BuildUser.withBuildUser testLogger users Sandbox.Uncontained "/nix/store/y.drv" (const Nothing) (traverse_ (acting extras handles)))
          aside <- slotsAside
          given <- slotsFree
          cleared <- giveSlotsBack pool
          pure $
            assertEqual ("the action's exception went on, which read " <> T.pack (show outcome)) True (case outcome of Left failure -> failure == thrown; Right _ -> False)
              `andThen` assertEqual ("one slot is set aside, for a logon session, which read " <> T.pack (show aside)) True (case aside of [(_, reason)] -> "logon session" `T.isInfixOf` reason; _ -> False)
              `andThen` assertEqual "each slot's lock free again" True given
              `andThen` assertEqual "giving the slots back" (Right ()) cleared,
        -- A store whose directory a service was not handed carries neither
        -- the build accounts' group's create entry nor the Low label, as a
        -- store another account keeps does, and a build there is refused for
        -- it before a slot is logged on.
        slotCheck "a build is refused, naming what the store lacks, where the store's directory was not handed to a service, and takes no slot" $ do
          let other = base </> "unhanded-store"
              state = stateDirectory other
              otherPool = BuildUser.userPoolDir state
              users = BuildUser.buildUsersFor BuildUser.CanStartAsAccount otherPool (BS8.pack buildersGroupName)
          traverse_ (createDirectoryWith PoolAccess) [other, state]
          BS.readFile (passwordFilePath (unStoreDir storeDir)) >>= BS.writeFile (passwordFilePath other)
          refused <- BuildUser.withBuildUser testLogger users Sandbox.Uncontained "/nix/store/z.drv" (const Nothing) (pure . isJust)
          aside <- traverse (slotSetAside otherPool . bareSid) [one, two]
          pure $ case refused of
            Left reason ->
              assertEqual ("the reason, " <> reason) True (all (`T.isInfixOf` reason) ["was not handed to a service", "no right to create files and directories", "Low mandatory label"])
                `andThen` assertEqual "no slot is set aside" [False, False] aside
            Right _ -> Fail "a build ran as a slot in a store that was not handed to a service",
        -- A directory whose Low label is an entry for what it holds alone
        -- has no label itself, so a build of Low integrity cannot create
        -- entries in it: the label is read as absent, though an entry of
        -- the Low level is in the list.
        slotCheck "a build is refused for the missing Low label alone where the store's directory holds that label only for what is in it, and takes no slot" $ do
          let other = base </> "children-labelled-store"
              state = stateDirectory other
              otherPool = BuildUser.userPoolDir state
              users = BuildUser.buildUsersFor BuildUser.CanStartAsAccount otherPool (BS8.pack buildersGroupName)
          createStoreDirectory other
          createDirectoryWith StateAccess state
          labelled <- withCWString other c_label_children_only
          BS.readFile (passwordFilePath (unStoreDir storeDir)) >>= BS.writeFile (passwordFilePath other)
          refused <- BuildUser.withBuildUser testLogger users Sandbox.Uncontained "/nix/store/y.drv" (const Nothing) (pure . isJust)
          aside <- traverse (slotSetAside otherPool . bareSid) [one, two]
          pure $ case refused of
            Left reason ->
              assertEqual "giving the directory the label for its entries, Win32 error" 0 labelled
                `andThen` assertEqual ("the reason, " <> reason) (True, False) ("Low mandatory label" `T.isInfixOf` reason, "no right to create files and directories" `T.isInfixOf` reason)
                `andThen` assertEqual "no slot is set aside" [False, False] aside
            Right _ -> Fail "a build ran as a slot in a store whose directory has no Low label of its own",
        -- The pool a build's slot comes from is the derivation's kind's: the
        -- slots of the fixed-output pool are the accounts of the group nixfod.
        slotCheck "the build user taken for a fixed-output derivation is an account of the group nixfod, and for any other derivation an account of nixbld" $ do
          let users = BuildUser.buildUsersFor BuildUser.CanStartAsAccount pool (BS8.pack buildersGroupName)
              taking pooled name = BuildUser.withBuildUser testLogger pooled Sandbox.Uncontained name (const Nothing) (pure . (>>= BuildUser.buildUserSid))
              isOneOf slots taken = case taken of
                Right (Just sid) -> sid `elem` map bareSid slots
                _ -> False
          ordinaryTaken <- taking users "/nix/store/n.drv"
          fixedOutputTaken <- taking (BuildUser.fixedOutputUsers users) "/nix/store/f.drv"
          cleared <- giveSlotsBack pool
          pure $
            assertEqual ("a user of the ordinary pool for the derivation that is not fixed-output, which was " <> T.pack (show ordinaryTaken)) True (isOneOf [one, two] ordinaryTaken)
              `andThen` assertEqual ("a user of the fixed-output pool for the derivation that is, which was " <> T.pack (show fixedOutputTaken)) True (isOneOf fixedOutputSlots fixedOutputTaken)
              `andThen` assertEqual "giving the slots back" (Right ()) cleared,
        -- Both builds run the same builder, which writes the payload where it
        -- reached the network and the refusal's outcome where it did not, so
        -- that only the derivation's kind differs.  The build that is not
        -- fixed-output succeeds and registers its output, so it has a
        -- named output of its own.
        slotCheck "a build of a fixed-output derivation reaches the network, and the same builder in a derivation that is not fixed-output does not" $ do
          let settings = withHelper (sandboxSetting Sandbox.SandboxEnabled)
              fetch = ["net-fetch", publicIPv4, httpsPort, fetchedPayload]
              fixedPath = namedOutput FetchedFixedOutput
              ordinaryPath = namedOutput FetchedOrdinary
          fixedResult <- built settings (fixedOutputRunning fetch fixedPath fetchedPayload)
          ordinaryResult <- built settings (derivationRunning fetch ordinaryPath)
          fixedMade <- Dir.doesPathExist (onDisk fixedPath)
          ordinaryOutput <- case ordinaryResult of
            Builder.BuildSuccess _ -> Just <$> BS.readFile (onDisk ordinaryPath)
            Builder.BuildFailure _ _ -> pure Nothing
          given <- slotsFree
          pure $
            assertEqual ("the build of the fixed-output derivation " <> describeBuild fixedResult) True (case fixedResult of Builder.BuildSuccess _ -> True; _ -> False)
              `andThen` assertEqual "its output made" True fixedMade
              `andThen` assertEqual ("the build of the derivation that is not fixed-output " <> describeBuild ordinaryResult <> ", whose output was " <> T.pack (show ordinaryOutput)) (Just (refusedOutput (Just blockedByRule))) ordinaryOutput
              `andThen` assertEqual "each slot's lock free again" True given,
        -- The fixed-output build above runs in a container as well, but its
        -- builder would write the payload whether it did or not.  This one
        -- writes it only where its token is of a container that holds
        -- internetClient and the connection is made, and the output's hash is
        -- the payload's, so the build succeeds only where both held.
        slotCheck "a fixed-output build through the builder runs in a container that holds internetClient and reaches the network, which only the output it hashes to shows" $ do
          let settings = withHelper (sandboxSetting Sandbox.SandboxEnabled)
              path = namedOutput ContainedFixedOutput
          result <- built settings (fixedOutputRunning ["net-fetch-contained", publicIPv4, httpsPort, fetchedPayload] path fetchedPayload)
          made <- Dir.doesPathExist (onDisk path)
          given <- slotsFree
          pure $
            assertEqual ("the build " <> describeBuild result) True (case result of Builder.BuildSuccess _ -> True; Builder.BuildFailure _ _ -> False)
              `andThen` assertEqual "its output made" True made
              `andThen` assertEqual "each slot's lock free again" True given,
        -- The service reads the filtering engine as itself, which only the
        -- administrator's run may change.
        slotCheck "the network rule holds for the build accounts' group and for no other group, as the service reads it" $ do
          builders <- buildersGroupSid
          other <- groupSidNamed (scEmptyGroup checks)
          held <- networkRuleRefusal builders
          elsewhere <- networkRuleRefusal other
          pure $
            assertEqual ("the rule for the build accounts' group, which said " <> T.pack (show held)) Nothing held
              `andThen` assertEqual ("the rule for another group, which said " <> T.pack (show elsewhere)) True (maybe False (T.isInfixOf ("names the group with the SID " <> sidText builders)) elsewhere),
        slotCheck "a build that is not fixed-output is refused, saying the filters that keep the build accounts off the network are not in place, where the engine holds none, and takes no slot, and a fixed-output build is not refused" $ do
          let ordinaryPath = namedOutput RuleOutOrdinary
              fixedPath = namedOutput RuleOutFixedOutput
              settings = withHelper (sandboxSetting Sandbox.SandboxEnabled)
          outcome <- withRuleWithdrawn fixture $ do
            refused <- built settings (derivation ordinaryPath)
            made <- Dir.doesPathExist (onDisk ordinaryPath)
            aside <- slotsAside
            given <- slotsFree
            fixedResult <- built settings (fixedOutputRunning ["net-fetch", publicIPv4, httpsPort, fetchedPayload] fixedPath fetchedPayload)
            pure (refused, made, aside, given, fixedResult)
          pure $ case outcome of
            Left reason -> Fail reason
            Right (Builder.BuildFailure message _, made, aside, given, fixedResult) ->
              assertEqual ("the reason, " <> bytesText message) True (all (`T.isInfixOf` bytesText message) ["the filters that keep the build accounts off the network are not in place", "the provider is missing", "nova-nix daemon install"])
                `andThen` assertEqual "its output made" False made
                `andThen` assertEqual ("no slot is set aside, which read " <> T.pack (show aside)) [] (map fst aside)
                `andThen` assertEqual "each slot's lock free again" True given
                `andThen` assertEqual ("the fixed-output build, which " <> describeBuild fixedResult) True (case fixedResult of Builder.BuildSuccess _ -> True; _ -> False)
            Right (Builder.BuildSuccess _, _, _, _, _) -> Fail "a build that is not fixed-output ran as a slot with the network rule out of the engine"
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

-- | How many entries the mandatory label read from the node at the path
-- holds, 0 for a node that has none, or the Win32 error that says why it
-- could not be read.
labelEntries :: FilePath -> IO (Either CULong CULong)
labelEntries path = withCWString path $ \wide -> alloca $ \entriesOut -> do
  code <- c_label_entries wide entriesOut
  if code == 0 then Right <$> peek entriesOut else pure (Left code)

-- | Every node of the tree at the path, the path first: the nodes of a
-- tree a build made, which hold no link.
treeNodes :: FilePath -> IO [FilePath]
treeNodes path = do
  isDirectory <- Dir.doesDirectoryExist path
  below <- if isDirectory then Dir.listDirectory path >>= traverse (treeNodes . (path </>)) else pure []
  pure (path : concat below)

-- | The rights a node's DACL grants (winnt.h): @FILE_ALL_ACCESS@,
-- @FILE_GENERIC_READ | FILE_GENERIC_EXECUTE@, the build accounts' group's
-- create-only grant on the store's directory, the capability of the builds'
-- containers' right to list a directory (@FILE_LIST_DIRECTORY |
-- FILE_READ_ATTRIBUTES | SYNCHRONIZE@), and @READ_CONTROL@.
fileAllAccess, readAndExecute, createOnly, listOnly, readControl :: Word32
fileAllAccess = 0x1F01FF
readAndExecute = 0x1200A9
createOnly = 0x1000A6
listOnly = 0x100081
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

-- | Why each of the slots with the account SIDs given is set aside in the
-- pool's directory, in words: the reason its file holds, as the service or
-- the sandbox helper's record gave it.
setAsideReasons :: FilePath -> [Sid] -> IO Text
setAsideReasons pool slots = do
  readings <- traverse reading slots
  pure (if all null readings then "no slot is set aside" else T.intercalate "; " (concat readings))
  where
    reading slot = do
      let file = pool </> quarantineFileName slot
      present <- Dir.doesFileExist file
      if present
        then (\reason -> [sidText slot <> " is set aside: " <> TE.decodeUtf8Lenient reason]) <$> BS.readFile file
        else pure []

-- | Start a command line in the logon session of the process with the ID
-- given, outside any job, with a copy of that process's token, as a
-- process the build itself left running would be: its process ID.
startAsProcessOf :: CULong -> String -> IO CULong
startAsProcessOf pid command =
  withCWString command $ \wide -> alloca $ \pidOut -> do
    succeeded "starting a process in a build's logon session" =<< c_start_as_process_of pid wide pidOut
    peek pidOut

-- | The process ID a file holds, once it appears whole.
readPid :: FilePath -> IO (Maybe CULong)
readPid path = do
  written <- readWords path
  pure $ case written of
    Just [word] -> readMaybe (BS8.unpack word)
    _ -> Nothing

-- | A logger that keeps each message it is given.
capturingLogger :: IORef [BS.ByteString] -> Logger
capturingLogger said = plainLogger (\_ message -> atomicModifyIORef' said (\earlier -> (message : earlier, ()))) (const (pure ()))

-- | What a builder writes as an output it leaves open to a process that
-- outlives it.
heldOutputPayload :: BS.ByteString
heldOutputPayload = "built"

-- | What that process writes through its handle once the build has ended:
-- other bytes than the output holds.
tamperedPayload :: BS.ByteString
tamperedPayload = "tampered"

-- | Start a command line as the account whose token is given, outside
-- any job, as a process a build left running is: its process ID.
startAs :: Ptr () -> String -> IO CULong
startAs token command =
  withCWString command $ \wide -> alloca $ \pidOut -> do
    succeeded "starting a process as a slot's account" =<< c_start_as token wide pidOut
    peek pidOut

-- | The variables that name where a process keeps its profile and its
-- temporary files, which PowerShell writes to.
profileVariables :: [String]
profileVariables = ["USERPROFILE", "APPDATA", "LOCALAPPDATA", "TEMP", "TMP"]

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

-- | What the token of the running process with this ID holds of the two
-- privileges that start a process as another account, as
-- @nova_test_process_privileges@ reads it: for each, 0 where the token lacks
-- it, 1 where it holds it disabled and 2 where it holds it enabled.  A
-- process ID is reused once its process has ended, so the time the process
-- began, as a listing gave it, must match: another process with the ID is
-- no process found, and so is a process that has ended.  'unchecked' takes
-- whatever process has the ID.
processPrivileges :: CULong -> CULLong -> IO (Maybe (CInt, CInt))
processPrivileges pid created = alloca $ \createdOut -> alloca $ \assignOut -> alloca $ \quotaOut -> do
  poke createdOut created
  code <- c_process_privileges pid createdOut assignOut quotaOut
  if code == errorNotFound
    then pure Nothing
    else do
      succeeded "reading a process's privileges" code
      Just <$> ((,) <$> peek assignOut <*> peek quotaOut)

-- | The privilege that creates a symbolic link, which the service's token
-- holds.
linkPrivilege :: String
linkPrivilege = "SeCreateSymbolicLinkPrivilege"

-- | What this process's own token holds of the privilege with the name, as
-- @nova_test_own_privilege_state@ reads it: 0 where the token lacks it, 1
-- where it holds it disabled and 2 where it holds it enabled.
ownPrivilegeState :: String -> IO CInt
ownPrivilegeState = (`withCWString` c_own_privilege_state)

-- | Enable this process's own privilege of the name, as
-- @nova_test_set_own_privilege@ does.
enableOwnPrivilege :: String -> IO ()
enableOwnPrivilege name = succeeded "enabling a privilege of the service's token" =<< withCWString name (`c_set_own_privilege` 1)

-- | The creation time that 'processPrivileges' does not check, which no
-- process has.
unchecked :: CULLong
unchecked = 0

-- | What this process's own token holds of the two privileges, as
-- 'processPrivileges' gives it: no other process can have this one's ID
-- while it runs.
ownPrivileges :: IO (Maybe (CInt, CInt))
ownPrivileges = do
  own <- Proc.getCurrentPid
  processPrivileges (fromIntegral own) unchecked

-- | The LUIDs of the two privileges, each as one number, which a build is
-- given to find them in its own token by ('heldPrivileges').
startPrivilegeLuids :: IO (CULLong, CULLong)
startPrivilegeLuids = alloca $ \assignOut -> alloca $ \quotaOut -> do
  succeeded "looking up the privileges' LUIDs" =<< c_start_privilege_luids assignOut quotaOut
  (,) <$> peek assignOut <*> peek quotaOut

-- | What this process's own token holds of the privileges whose LUIDs are
-- given, as 'processPrivileges' gives it, read without opening the process
-- by its ID or looking a name up, which a build in a less privileged
-- container may not be able to do: the Win32 error where the token cannot
-- be opened.
heldPrivileges :: CULLong -> CULLong -> IO (Either CULong (CInt, CInt))
heldPrivileges assignLuid quotaLuid = alloca $ \assignOut -> alloca $ \quotaOut -> do
  code <- c_own_privileges assignLuid quotaLuid assignOut quotaOut
  if code /= 0
    then pure (Left code)
    else Right <$> ((,) <$> peek assignOut <*> peek quotaOut)

-- | @ERROR_NOT_FOUND@ (winerror.h), which @nova_test_process_privileges@
-- answers for a process that does not run.
errorNotFound :: CULong
errorNotFound = 1168

-- | What the test service may do to each process running as an account,
-- as @nova_test_account_processes@ lists it.
accountProcesses :: Sid -> IO Text
accountProcesses sid =
  withCWString (T.unpack (sidText sid)) $ \wide -> allocaArray processListChars $ \text -> alloca $ \countOut -> do
    succeeded "listing an account's processes" =<< c_account_processes wide text (fromIntegral processListChars) countOut
    T.pack <$> peekCWString text

-- | The entries of a listing of 'descendantPrivileges', each as its fields:
-- the program's name, its ID, its parent's ID, the state of each privilege,
-- @0@ where the token lacks it, @1@ where it holds it disabled and @2@
-- where it holds it enabled, and when the process began.
privilegeEntries :: Text -> [[Text]]
privilegeEntries listing = [fields | entry <- T.splitOn ";" listing, let fields = T.splitOn ":" entry, length fields == 6]

-- | Whether an entry of 'privilegeEntries' is of the program with this file
-- name, whatever its case.
programNamed :: FilePath -> [Text] -> Bool
programNamed wanted fields = case fields of
  name : _ -> T.toLower name == T.toLower (T.pack wanted)
  [] -> False

-- | Whether an entry of 'privilegeEntries' holds both privileges disabled,
-- and whether it holds either enabled.
holdsBothDisabled, holdsAnyEnabled :: [Text] -> Bool
holdsBothDisabled fields = privilegeStates fields == ["1", "1"]
holdsAnyEnabled fields = "2" `elem` privilegeStates fields

-- | The states of the two privileges an entry of 'privilegeEntries' gives.
privilegeStates :: [Text] -> [Text]
privilegeStates = take 2 . drop 3

-- | The ID an entry of 'privilegeEntries' gives its process.
entryId :: [Text] -> Text
entryId fields = case fields of
  _ : identifier : _ -> identifier
  _ -> ""

-- | The ID of the process an entry of 'privilegeEntries' is of and when it
-- began, which together name it while it runs ('processPrivileges').
entryProcess :: [Text] -> Maybe (CULong, CULLong)
entryProcess fields = case fields of
  [_, identifier, _, _, _, created] -> (,) <$> readMaybe (T.unpack identifier) <*> readMaybe (T.unpack created)
  _ -> Nothing

-- | Whether either privilege of a pair as 'processPrivileges' gives it is
-- enabled.
holdsEnabled :: (CInt, CInt) -> Bool
holdsEnabled (assign, quota) = 2 `elem` [assign, quota]

-- | The entries of a listing of 'descendantPrivileges' that are console
-- hosts, @conhost.exe@, started by the sandbox helper with the file path
-- given.
helperConsoleHosts :: FilePath -> Text -> [[Text]]
helperConsoleHosts helper listing =
  [ fields
  | fields@(_ : _ : parent : _) <- processes,
    programNamed "conhost.exe" fields,
    parent `elem` helperIds
  ]
  where
    processes = privilegeEntries listing
    helperIds = [identifier | fields@(_ : identifier : _) <- processes, programNamed (takeFileName helper) fields]

-- | What the processes descended from the test service that run as it hold
-- of the two privileges that start a process as another account, as
-- @nova_test_descendant_privileges@ lists it.
descendantPrivileges :: IO Text
descendantPrivileges = allocaArray processListChars $ \text -> do
  succeeded "listing the privileges of the service's processes" =<< c_descendant_privileges text (fromIntegral processListChars)
  T.pack <$> peekCWString text

-- | The current directory a process of the test service's account has when
-- this reads it, as @nova_test_process_directory@ reads it from the process
-- (the PEB's current directory): where it started, unless it has changed
-- directory since.
processDirectory :: CULong -> IO FilePath
processDirectory pid = allocaArray directoryChars $ \text -> do
  succeeded ("reading the current directory of process " <> show pid) =<< c_process_directory pid text (fromIntegral directoryChars)
  peekCWString text

-- | The room a directory's path is given: Windows' longest path.
directoryChars :: Int
directoryChars = 32768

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

-- | How long a process a build starts through WMI holds on: past the
-- check's wait for the build to end, so that the build ends within it only
-- when the process is ended.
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
  ["directory"] -> Dir.getCurrentDirectory >>= \directory -> logLine ("directory", T.pack directory)
  ["container"] -> containerReport >>= \report -> logLine ("container", report)
  ["make-output-contained"] -> outputPath $ \path -> do
    user <- wideResult c_token_user
    report <- containerReport
    BS.writeFile path (TE.encodeUtf8 (user <> "\n" <> report))
  -- 'make-output-contained' with a third line: what opening each of the two
  -- files given for reading answered, 0 or the Win32 error, a file that
  -- grants ALL APPLICATION PACKAGES and one that grants ALL RESTRICTED
  -- APPLICATION PACKAGES, which CI's install check makes.
  ["make-output-contained", allPackages, restricted] -> outputPath $ \path -> do
    user <- wideResult c_token_user
    report <- containerReport
    codes <- traverse (\file -> withCWString file (`c_open` genericRead)) [allPackages, restricted]
    BS.writeFile path (TE.encodeUtf8 (T.intercalate "\n" [user, report, T.unwords (map (T.pack . show) codes)]))
  ["lockout", name] -> do
    codes <- withCWString name $ \wide -> allocaArray lockoutAttempts $ \codesOut -> do
      c_lockout wide codesOut >>= checked
      peekArray lockoutAttempts codesOut
    logLine ("lockout", T.unwords (map (T.pack . show) codes))
  ["event-hold", name, held, release] -> alloca $ \eventOut -> do
    code <- withCWString name (`c_event_make` eventOut)
    writeWhole held (BS8.pack (show code))
    when (code == 0) $ do
      released <- waitUntilWithin startWaitMicros (Dir.doesFileExist release)
      peek eventOut >>= void . c_close_handle
      unless released exitFailure
  -- Opens the event of the given name, as a name in the namespace this
  -- builder opens, and says what that answered.
  ["event-open", name] -> withCWString name c_event_open >>= \code -> logLine ("result", T.pack (show code))
  ["com"] -> c_wbem_connect >>= \hresult -> logLine ("result", hresultText hresult)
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
  -- The entries of the access lists of the window station and the desktop
  -- this builder runs on, as 'c_user_object_entries' writes them.
  ["window-objects"] -> do
    station <- userObjectEntries 0
    desktop <- userObjectEntries 1
    traverse_ logLine [("station-entries", station), ("desktop-entries", desktop)]
  ["account-name"] -> c_account_name >>= \code -> logLine ("result", T.pack (show code))
  -- What the check of a token says of this builder's, for the container
  -- whose SID is given.
  ["container-verdict", container] -> do
    verdict <- alloca $ \verdictOut -> withCWString container $ \wide -> do
      answered <- c_container_verdict wide verdictOut
      verdict <- peek verdictOut
      pure (if answered == 0 then T.pack (show verdict) else "error-" <> T.pack (show answered))
    logLine ("verdict", verdict)
  ["console-host-output", assignText, quotaText]
    | Just assignLuid <- readMaybe assignText,
      Just quotaLuid <- readMaybe quotaText ->
        outputPath $ \path -> do
          host <- alloca $ \hostOut -> do
            code <- c_console_host hostOut
            checked code
            peek hostOut
          privileges <- heldPrivileges assignLuid quotaLuid
          (assign, quota) <- either (\code -> logLine ("own-privileges", T.pack (show code)) *> exitFailure) pure privileges
          BS.writeFile path (BS8.pack (unwords [show host, show assign, show quota]))
  ["station-hold", held, release] -> do
    station <- userObjectName 0
    own <- withCWString (T.unpack station) (`c_open_station` maximumAllowed)
    dacl <- withCWString (T.unpack station) (wideResult . c_station_dacl)
    writeWhole held (BS8.unlines [field "name" station, field "open" (T.pack (show own)), field "dacl" dacl])
    released <- waitUntilWithin startWaitMicros (Dir.doesFileExist release)
    unless released exitFailure
  ["fail-after", held, release] -> do
    writeWhole held ""
    void (waitUntilWithin startWaitMicros (Dir.doesFileExist release))
    exitWith (ExitFailure failedBuildExitCode)
  ["open-station", name] -> attemptOn name (`c_open_station` maximumAllowed)
  -- Opens this build's own window station by its name, for the access
  -- given, and says what that answered.
  ["open-own-station", accessText] | Just access <- readMaybe accessText -> do
    station <- userObjectName 0
    attemptOn (T.unpack station) (`c_open_station` access)
  -- Makes a desktop on this build's window station, and says what that
  -- answered.
  ["create-desktop"] -> c_create_desktop >>= \code -> logLine ("result", T.pack (show code))
  ["commit", mebibytesText] | Just mebibytes <- readMaybe mebibytesText -> do
    code <- c_commit (fromIntegral (mebibytes * mebibyte))
    logLine ("result", T.pack (show code))
  ["spawn", flagsText] | Just flags <- readMaybe flagsText -> getExecutablePath >>= spawning flags
  ["console"] -> do
    code <- c_console
    exitWith (if code == 0 then ExitSuccess else ExitFailure (fromIntegral code))
  ["crash"] -> c_crash
  ["open", path] -> attemptOn path (`c_open` genericRead)
  -- What opening NUL by its name, reading from it and writing the number of
  -- bytes given to it comes to.
  ["null-device", countText] | Just count <- readMaybe countText -> alloca $ \readOut -> alloca $ \readErrorOut -> alloca $ \writtenOut -> do
    code <- c_null_device count readOut readErrorOut writtenOut
    values <- traverse peek [readOut, readErrorOut, writtenOut]
    logLine ("null-device", T.unwords (map (T.pack . show) (code : values)))
  -- The name with its drive letter that the system gives the file at the
  -- path, as the mount point manager gives it.
  ["final-path", path] -> do
    (code, name) <- finalPathOf path
    logLine ("final-path", T.pack (show code))
    traverse_ (\text -> logLine ("name", text)) name
  -- The path of this builder's own executable, as GHC's @getExecutablePath@
  -- answers it.
  ["executable-path"] -> getExecutablePath >>= \path -> logLine ("executable", T.pack path)
  ["open-for", accessText, path] | Just access <- readMaybe accessText -> attemptOn path (`c_open` access)
  ["create", path] -> attemptOn path c_create
  ["mkdir", path] -> attemptOn path c_mkdir
  -- A directory at the path, which may be another derivation's output, with
  -- a protected access list that grants the build's own account, as OWNER
  -- RIGHTS, and the capability every build's container holds, and nothing
  -- to the service, and a file in it, after which the build fails.
  ["plant-closed", path, capability] -> do
    makeDirectory path ("D:P(A;OICI;FA;;;OW)(A;OICI;FA;;;" <> T.pack capability <> ")")
    BS.writeFile (path </> "planted") "planted"
    exitFailure
  -- This builder run again with the operation that follows, as a process the
  -- build starts, which inherits its token and its console and no handle, and
  -- its exit code passed on.
  ("child" : rest) -> getExecutablePath >>= \program -> startChild (unwords (map quoted (program : windowsSandboxBuilderFlag : rest)))
  -- The command interpreter given made to type the file given, as a process
  -- the build starts, and its exit code passed on: 0 where it read the file.
  ["child-type", interpreter, file] -> startChild (quoted interpreter <> " /c type " <> quoted file)
  ["lock", path] -> attemptOn path c_lock
  ["open-to", path, service, other] -> openedTo path service other >>= \code -> logLine ("result", T.pack (show code))
  ["junction", link, target] -> plantedJunction link target >>= \code -> logLine ("result", T.pack (show code))
  ["hard-link", link, target] -> plantedHardLink link target >>= \code -> logLine ("result", T.pack (show code))
  ["make-output-noting", pidFile, release] -> outputPath $ \path -> do
    BS.writeFile path heldOutputPayload
    own <- Proc.getCurrentPid
    writeWhole pidFile (BS8.pack (show own))
    released <- waitUntilWithin startWaitMicros (Dir.doesFileExist release)
    unless released exitFailure
  ["hold-writing", service, target, marker, proceed, ended] -> do
    held <- alloca $ \heldOut -> do
      opened <- withCWString target (`c_open_for_writing` heldOut)
      checked opened
      peek heldOut
    withCWString service (`c_restrict_process` noRights) >>= checked
    own <- Proc.getCurrentPid
    writeWhole marker (BS8.pack (show own))
    told <- waitUntilWithin startWaitMicros (Dir.doesFileExist proceed)
    unless told exitFailure
    written <- BS.useAsCStringLen tamperedPayload (\(bytes, count) -> c_write_through held bytes (fromIntegral count))
    writeWhole ended (BS8.pack (show written))
  ["make-output-open", service, other] -> outputPath $ \path -> do
    BS.writeFile path "built"
    openedTo path service other >>= checked
  ["make-tree"] -> outputPath $ \path -> do
    Dir.createDirectory path
    BS.writeFile (path </> "child") "built"
    Dir.createDirectory (path </> "sub")
    BS.writeFile (path </> "sub" </> "leaf") "built"
  ["make-tree-open", service, other] -> outputPath $ \path -> do
    Dir.createDirectory path
    BS.writeFile (path </> "child") "built"
    openedTo (path </> "child") service other >>= checked
  ["make-tree-linked"] -> outputPath $ \path -> do
    Dir.createDirectory path
    BS.writeFile (path </> "child") "built"
    Dir.createDirectory (path </> "sub")
    plantedHardLink (path </> "sub" </> "linked") (path </> "child") >>= checked
  ["plant-and-fail", held, release, link, target] -> do
    plantedJunction link target >>= \code -> logLine ("junction", T.pack (show code)) *> checked code
    writeWhole held ""
    void (waitUntilWithin startWaitMicros (Dir.doesFileExist release))
    exitWith (ExitFailure failedBuildExitCode)
  ("gated" : started : go : rest) -> do
    writeWhole started ""
    proceed <- waitUntilWithin startWaitMicros (Dir.doesFileExist go)
    if proceed then windowsSandboxBuilder rest else exitFailure
  ["locked-escaped", service, marker, release, progress] -> do
    note <- progressNote progress
    own <- Proc.getCurrentPid
    note ("process " <> show own <> " started")
    restricted <- withCWString service (`c_restrict_process` queryRight)
    note ("restricting its own access list answered Win32 error " <> show restricted)
    checked restricted
    written <- try (writeWhole marker (BS8.pack (show own)))
    case written of
      Left (failure :: IOException) -> note ("writing its ID failed: " <> show failure) *> exitFailure
      Right () -> note "wrote its ID"
    released <- waitUntilWithin startWaitMicros (Dir.doesFileExist release)
    note (if released then "was released" else "was not released in time")
  ["hidden-escaped", service, marker, ended] -> do
    withCWString service (`c_restrict_process` noRights) >>= checked
    own <- Proc.getCurrentPid
    writeWhole marker (BS8.pack (show own))
    threadDelay hiddenHoldMicros
    writeWhole ended ""
  ["remove-tree", path] -> do
    removed <- try (Dir.removePathForcibly path)
    logLine ("result", either (\(failure :: IOException) -> T.pack (show failure)) (const "0") removed)
  ["delete", path] -> attemptOn path c_delete
  ["stream", path, bytes] -> do
    written <- try (BS.writeFile path (BS8.pack bytes))
    logLine ("result", either (\(failure :: IOException) -> T.pack (show failure)) (const "0") written)
  ["extended-attribute", path, name, value] ->
    withCString name $ \cName -> withCString value $ \cValue -> attemptOn path (\wide -> c_set_extended_attribute wide cName cValue)
  ["oplock", path, marker, release, holdText] | Just holdMicros <- readMaybe holdText -> holdOplock path marker release holdMicros Nothing
  ["oplock", path, marker, release, holdText, signal] | Just holdMicros <- readMaybe holdText -> holdOplock path marker release holdMicros (Just signal)
  ["list", wildcard] -> attemptOn wildcard c_list
  ["key", path] -> attemptOn path c_open_key
  ["process", pidText] | Just pid <- readMaybe pidText -> c_open_process pid >>= \code -> logLine ("result", T.pack (show code))
  ["escape", marker, release] -> escapeThroughWmi marker release
  ["token-report"] -> do
    report <- allocaArray processListChars $ \buffer -> do
      code <- c_token_report buffer (fromIntegral processListChars)
      if code == 0 then T.pack <$> peekCWString buffer else pure ("error-" <> T.pack (show code))
    logLine ("token", report)
  ["open-process-for", accessText, pidText]
    | Just access <- readMaybe accessText,
      Just pid <- readMaybe pidText ->
        c_open_process_for pid access >>= \code -> logLine ("result", T.pack (show code))
  ["open-parent-for", accessText] | Just access <- readMaybe accessText ->
    alloca $ \parentOut -> do
      found <- c_parent_pid parentOut
      parent <- peek parentOut
      code <- if found == 0 then c_open_process_for parent access else pure found
      logLine ("result", T.pack (show code))
  ["attach-parent-console"] ->
    alloca $ \parentOut -> do
      found <- c_parent_pid parentOut
      parent <- peek parentOut
      code <- if found == 0 then c_attach_console parent else pure found
      logLine ("result", T.pack (show code))
  ["attach-console", pidText] | Just pid <- readMaybe pidText -> do
    code <- c_attach_console pid
    logLine ("result", T.pack (show code))
  ["launch", name, account] -> do
    launched <- launch name account
    logLine ("launch", launchedAnswer launched)
    unless (T.null (launchedError launched)) (logLine ("launch-error", launchedError launched))
    unless (T.null (launchedRegistered launched)) (logLine ("registered", launchedRegistered launched))
  ["launch-to", name, account, answer] -> do
    -- A process started outside a build has its starter's environment,
    -- whose profile and temporary directories the account may not write,
    -- and PowerShell needs somewhere to write: the directory the answer is
    -- left in, as a build's own is the slot's build directory.
    traverse_ (`setEnv` takeDirectory answer) profileVariables
    launched <- launch name account
    unless (T.null (launchedRegistered launched)) (writeWhole (answer <> registeredSuffix) (TE.encodeUtf8 (launchedRegistered launched)))
    writeWhole (answer <> errorSuffix) (TE.encodeUtf8 (launchedError launched))
    writeWhole answer (TE.encodeUtf8 (launchedAnswer launched))
  ["pause"] -> threadDelay launchedPauseMicros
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
  ["net-tcp", host, port] -> void (reaching c_net_tcp host port)
  ["net-udp", host, port] -> void (reaching c_net_udp host port)
  ["net-own", family] -> void (reached (c_net_own (if family == familyArgument IPv6 then 1 else 0)))
  ["net-impersonating", token, made, host, port]
    | Just kind <- lookup token [(impersonatedArgument candidate, candidate) | candidate <- [minBound .. maxBound]],
      Just by <- lookup made [(madeByArgument candidate, candidate) | candidate <- [minBound .. maxBound]] ->
        void (reaching (c_net_impersonating (fromIntegral (fromEnum kind)) (if by == MadeByBuild then 1 else 0)) host port)
  ["net-datagram", name]
    | Just kind <- lookup name [(datagramArgument candidate, candidate) | candidate <- [minBound .. maxBound]] ->
        void (reached (c_net_datagram (fromIntegral (fromEnum kind))))
  ["net-echo", host] -> withCString host $ \narrow -> void (reached (c_net_echo narrow))
  ["net-change", name]
    | Just change <- lookup name [(changeArgument candidate, candidate) | candidate <- [minBound .. maxBound]] ->
        void (reached (c_net_change (changeCode change)))
  ["net-resolve", name] -> withCString name $ \wide -> void (reached (c_net_resolve wide))
  -- What a child that was to make the connection ended with is its outcome,
  -- which the helper that ran it logs.  It has no log of its own.
  ["net-tcp-exit", host, port] -> do
    outcome <- reachingBy c_net_tcp host port
    exitWith (either (const (ExitFailure childSetupFailedCode)) (\code -> if code == 0 then ExitSuccess else ExitFailure (fromIntegral code)) outcome)
  ["net-restricted", group, host, port] -> do
    self <- getExecutablePath
    let command = quoted self <> " " <> windowsSandboxBuilderFlag <> " net-tcp-exit " <> host <> " " <> port
    withCWString command $ \wideCommand -> withCWString group $ \wideGroup -> void (reached (c_net_restricted wideCommand wideGroup))
  ["net-container", kind]
    | Just chosen <- lookup kind [(containerArgument candidate, candidate) | candidate <- [minBound .. maxBound]] ->
        withCWString containerUrl $ \wide -> void (reached (c_net_container wide (containerFlag chosen)))
  -- A listener on the loopback address of a family, whose port is written
  -- where it was made, or the error that refused it, and which is held
  -- until the release, when what accepting on it comes to is logged.
  ["net-hold", family, held, release] -> alloca $ \portOut -> alloca $ \handleOut -> do
    code <- (if family == familyArgument IPv6 then c_net_listen6 else c_net_listen) portOut handleOut
    if code /= 0
      then writeWhole held (BS8.pack ("refused " <> show code))
      else do
        handle <- peek handleOut
        port <- peek portOut
        writeWhole held (BS8.pack ("port " <> show port))
        released <- waitUntilWithin startWaitMicros (Dir.doesFileExist release)
        when released $ do
          accepted <- reachedBy (c_net_accepts handle)
          logLine (either (\ran -> ("setup", T.pack (show ran))) (\outcome -> ("accepted", T.pack (show outcome))) accepted)
        void (c_net_listen_close handle)
        unless released exitFailure
  -- The output is the payload where the connection was made and the
  -- refusal's outcome where it was not, so that a build that could not
  -- connect still succeeds and the check reads what came of it.
  ["net-fetch", host, port, payload] -> outputPath $ \path -> do
    outcome <- reaching c_net_tcp host port
    BS.writeFile path (if outcome == Just 0 then BS8.pack payload else refusedOutput outcome)
  -- The same, and the payload only where this builder's token is also of a
  -- container that holds internetClient.
  ["net-fetch-contained", host, port, payload] -> outputPath $ \path -> do
    report <- containerReport
    outcome <- reaching c_net_tcp host port
    let holdsInternet = case T.words report of
          container : capabilities -> "S-1-15-2-" `T.isPrefixOf` container && sidText internetClientCapability `elem` capabilities
          [] -> False
    BS.writeFile path (if outcome == Just 0 && holdsInternet then BS8.pack payload else refusedOutput outcome)
  _ -> do
    BS8.hPutStr stderr ("unknown builder operation: " <> BS8.pack (show operation) <> "\n")
    exitFailure
  where
    spawning flags program = do
      (code, process) <- start (quoted program <> " " <> windowsSandboxBuilderFlag <> " console") flags
      exitCode <- if code == 0 then waitFor process else pure 0
      logLine ("spawn", T.pack (show code <> " " <> show exitCode))
    startChild line = do
      (code, process) <- start line 0
      exitCode <- if code == 0 then waitFor process else pure code
      exitWith (if exitCode == 0 then ExitSuccess else ExitFailure (fromIntegral exitCode))
    attemptOn path call = withCWString path call >>= \code -> logLine ("result", T.pack (show code))
    outputPath action = lookupEnv "out" >>= maybe exitFailure action
    -- What an attempt to reach the network at an address came to, as 'reached'
    -- says it.
    reaching call host port = reachingBy call host port >>= logOutcome
    -- What an attempt to reach the network came to, as the result line, or
    -- the error of the call that kept it from being made.
    reached call = reachedBy call >>= logOutcome
    logOutcome outcome = case outcome of
      Right result -> Just result <$ logLine ("result", T.pack (show result))
      Left ran -> Nothing <$ logLine ("setup", T.pack (show ran))
    checked :: CULong -> IO ()
    checked code = unless (code == 0) exitFailure
    -- A line of a name and a value, the value's spaces made dashes so
    -- that it stays one word.
    field name value = name <> " " <> TE.encodeUtf8 (T.replace " " "-" value)

-- | Take an oplock on the file at the path and keep it, acknowledging no
-- break, until the release file is there or the microseconds given are up.
-- The marker is written once the request has been answered, with the answer,
-- 0 where the oplock was granted, which the log says too.
holdOplock :: FilePath -> FilePath -> FilePath -> Int -> Maybe FilePath -> IO ()
holdOplock path marker release holdMicros signal = do
  (code, held) <- withCWString path $ \wide -> alloca $ \heldOut -> do
    requested <- c_oplock_request wide heldOut
    (,) requested <$> peek heldOut
  writeWhole marker (BS8.pack (show code))
  granted <- getMonotonicTime
  when (code == 0) $ do
    seen <- newIORef False
    void (waitUntilWithin holdMicros (reportBreak held granted seen signal *> Dir.doesFileExist release))
    c_oplock_release held
  logLine ("result", T.pack (show code))

-- | Say in the build log, once, that the oplock the holder has been granted
-- at the time given broke, as the system reports it: how long after it was
-- granted, the status its request completed with, the level it had and the
-- level it was broken to, and write the signal file, empty, where there is
-- one.  The holder acknowledges no break.
reportBreak :: Ptr () -> Double -> IORef Bool -> Maybe FilePath -> IO ()
reportBreak held granted seen signal = do
  already <- readIORef seen
  unless already $ alloca $ \statusOut -> alloca $ \originalOut -> alloca $ \levelOut -> alloca $ \flagsOut -> do
    broken <- c_oplock_broken held statusOut originalOut levelOut flagsOut
    when (broken == 1) $ do
      writeIORef seen True
      traverse_ (`BS.writeFile` "") signal
      elapsed <- subtract granted <$> getMonotonicTime
      status <- peek statusOut
      original <- peek originalOut
      level <- peek levelOut
      flags <- peek flagsOut
      let hex number = "0x" <> showHex number ""
      logLine ("broken", T.pack (showFFloat (Just 1) elapsed "" <> " seconds after it was granted, status " <> hex status <> ", level " <> hex original <> " broken to " <> hex level <> ", flags " <> hex flags))

-- | What this process's token says of the AppContainer it is in
-- ('c_container_report'), or the error that kept it from being read.
containerReport :: IO Text
containerReport =
  allocaArray containerReportChars $ \buffer -> do
    code <- c_container_report buffer (fromIntegral containerReportChars)
    if code == 0 then T.pack <$> peekCWString buffer else pure ("error-" <> T.pack (show code))

-- | The room the report of a container is given, in characters: a
-- container's SID and a few capabilities', each under 200.
containerReportChars :: Int
containerReportChars = 2048

-- | How many ways a build tries a wrong password ('c_lockout').
lockoutAttempts :: Int
lockoutAttempts = 5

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

-- | The entries of the access list of this process's window station, for 0,
-- or of its thread's desktop, as 'c_user_object_entries' writes them, or
-- the error that kept them from being read.
userObjectEntries :: CInt -> IO Text
userObjectEntries which =
  allocaArray objectEntriesChars $ \entries -> do
    code <- c_user_object_entries which entries (fromIntegral objectEntriesChars)
    if code == 0 then T.pack <$> peekCWString entries else pure ("error " <> T.pack (show code))

-- | The room the entries of an access list are given, in characters.
objectEntriesChars :: Int
objectEntriesChars = 2048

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

-- | Have WMI start this program for the build, as a process that tries to
-- copy the build log from this one and says in MARKER whether it is in a
-- job and what the copy answered, then wait for that, write what WMI's
-- start answered, and wait for RELEASE before ending.  A start that made no
-- process ends the build at once.
escapeThroughWmi :: FilePath -> FilePath -> IO ()
escapeThroughWmi marker release = do
  self <- getExecutablePath
  builderPid <- Proc.getCurrentPid
  value <- c_stdout_value
  started <- startThroughWmi (unwords [quoted self, windowsSandboxBuilderFlag, "escaped", quoted marker, show builderPid, show value])
  written <- waitStartedWrite started marker
  unless written exitFailure
  released <- waitUntilWithin startWaitMicros (Dir.doesFileExist release)
  unless released exitFailure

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

-- | The right to query a process's limited information, which a process
-- that keeps the service from ending it still grants the service
-- (@PROCESS_QUERY_LIMITED_INFORMATION@, winnt.h), and no right at all.
queryRight, noRights :: CULong
queryRight = 0x1000
noRights = 0

-- | The tag of the reparse point a node is, as the system lists it
-- without following it, and 0 for a node that is none.
reparseTag :: FilePath -> IO CULong
reparseTag path =
  withCWString path $ \wide -> alloca $ \tagOut -> do
    code <- c_reparse_tag wide tagOut
    succeeded ("reading the reparse tag of " <> path) code
    peek tagOut

-- | @IO_REPARSE_TAG_SYMLINK@ (winnt.h): the tag of a symbolic link.
symbolicLinkTag :: CULong
symbolicLinkTag = 0xA000000C

-- | The attributes the system lists for the node at the path, as
-- @FindFirstFileW@ reads them, which never follow a link.
nodeAttributes :: FilePath -> IO CULong
nodeAttributes path =
  withCWString path $ \wide -> alloca $ \attributesOut -> do
    code <- c_node_attributes wide attributesOut
    succeeded ("reading the attributes of " <> path) code
    peek attributesOut

-- | @FILE_ATTRIBUTE_DIRECTORY@ (winnt.h): set on a directory, and on a
-- symbolic link made to be one to a directory.
directoryAttribute :: CULong
directoryAttribute = 0x10

-- | Whether the node at the path is listed with the directory attribute.
listedAsDirectory :: FilePath -> IO Bool
listedAsDirectory path = (\attributes -> attributes .&. directoryAttribute /= 0) <$> nodeAttributes path

-- | The name of the file the private copy check's lure holds.
lureFileName :: FilePath
lureFileName = "lure-file"

-- | How long a process of a slot's account, whose access list grants the
-- service nothing, holds on: past the wait the service gives a logon
-- session to end ('logonSessionEndSeconds'), so that the check of that wait
-- finds it, and not so long that the checks after it wait on it.
hiddenHoldMicros :: Int
hiddenHoldMicros = 3 * logonSessionEndSeconds * microsecondsPerSecond

-- | How long the process a launcher starts holds on before it ends of
-- itself.
launchedPauseMicros :: Int
launchedPauseMicros = processWaitMicros

-- | The script that has WMI start the command line given, which answers the
-- ID of the process it started and ends with WMI's return value.  The error
-- preference is @Stop@, so that a call WMI refuses ends the script with an
-- error and a nonzero exit: with the default preference the error is not
-- fatal, the result is empty, and the script ends with 0, since an empty
-- return value converts to 0, so that a refused call reads as a start that
-- made no process and gave no ID.
wmiCreateScript :: String -> Text
wmiCreateScript commandLine =
  "$ErrorActionPreference = 'Stop'; $r = Invoke-CimMethod -ClassName Win32_Process -MethodName Create -Arguments @{CommandLine='" <> T.pack commandLine <> "'}; Write-Output $r.ProcessId; exit [int]$r.ReturnValue"

-- | Have WMI start the command line given, as a process of this build's
-- account that is outside its job, write what WMI's start answered, how
-- many seconds the start took and what PowerShell wrote as its error to
-- the build log, and answer the ID of the process it started, where it
-- started one.
startThroughWmi :: String -> IO (Maybe CULong)
startThroughWmi commandLine = do
  begun <- getMonotonicTime
  (code, out, err) <- runPowerShellOutput (wmiCreateScript commandLine)
  took <- subtract begun <$> getMonotonicTime
  logLine ("wmi", exitText code)
  logLine ("wmi-seconds", T.pack (showFFloat (Just 1) took ""))
  unless (null err) (logLine ("wmi-error", errorWords err))
  pure (startedProcessId code out)
  where
    startedProcessId code out
      | code == ExitSuccess = readMaybe (T.unpack (T.strip (T.pack out)))
      | otherwise = Nothing

-- | Wait for the process WMI started to write the file given, and where it
-- does not, say in the build log what became of the process, as its handle
-- shows it: whether it could be opened, and whether it runs or how it ended,
-- which tells a process that could not write there from one that never ran
-- or never initialised.  A start that gave no process ID made none, which
-- is said at once.
waitStartedWrite :: Maybe CULong -> FilePath -> IO Bool
waitStartedWrite started marker = case started of
  Nothing -> do
    logLine ("wmi-process", "none was started")
    pure False
  Just pid -> do
    written <- waitUntilWithin startWaitMicros (Dir.doesFileExist marker)
    unless written $ withProcessHeld started $ \state -> do
      seen <- state
      logLine ("wmi-process", T.pack (show pid) <> " " <> describeProcessState seen)
    pure written

-- | What a process held open is doing, in words, an exit code in hex as
-- Windows lists them.
describeProcessState :: ProcessState -> Text
describeProcessState state = case state of
  ProcessRunning -> "running"
  ProcessEnded code -> "ended with exit code 0x" <> T.pack (showHex code "")
  ProcessUnreadable code -> "unreadable, Win32 error " <> T.pack (show code)

-- | What a launcher answered: its answer, which is 'launchStarted' where it
-- started the process, the words of the error the call wrote, where it
-- wrote one, and what the Task Scheduler registered for the account, where
-- it took a task.
data Launched = Launched
  { launchedAnswer :: !Text,
    launchedError :: !Text,
    launchedRegistered :: !Text
  }
  deriving (Show)

-- | The answer of a launcher that started the process, or, for the one that
-- connects to WMI, made the connection.
launchStarted :: Text
launchStarted = "0"

-- | Try to start a process as this build's own account, outside its job,
-- through the launcher called NAME, for the account named ACCOUNT, and say
-- what it answered.  The process it would start only pauses.  The launchers
-- are the ones a user's process reaches a service through: WMI, the Task
-- Scheduler, which is asked for a task of the account too with no password,
-- and the Secondary Logon service.  Where the Task Scheduler took a task,
-- which is removed at once, the answer says what it registered, in words.
-- A launcher called @wbem@ starts nothing: it
-- connects to WMI's @cimv2@ namespace through COM, with no host
-- between, and answers the HRESULT.
launch :: String -> String -> IO Launched
launch name account = do
  self <- getExecutablePath
  systemRoot <- fromMaybe defaultSystemRoot <$> lookupEnv "SystemRoot"
  let waiting = unwords [quoted self, windowsSandboxBuilderFlag, "pause"]
      taskName = "nova-nix-launch-" <> name
      create = "$ErrorActionPreference = 'Stop'; $r = Invoke-CimMethod -ClassName Win32_Process -MethodName Create -Arguments @{CommandLine='" <> T.pack waiting <> "'}; exit [int]$r.ReturnValue"
      schtasks = Proc.proc (systemRoot </> "System32" </> "schtasks.exe")
      tasks asAccount = schtasks (["/create", "/tn", taskName, "/tr", waiting, "/sc", "once", "/st", "23:59", "/f"] <> asAccount)
      scheduled asAccount = do
        (code, _, err) <- Proc.readCreateProcessWithExitCode (tasks asAccount) ""
        registered <-
          if code == ExitSuccess
            then do
              -- The principal and the logon mode the task was given, which
              -- the query lists with the rest of its settings.
              described <- try (Proc.readCreateProcessWithExitCode (schtasks ["/query", "/tn", taskName, "/v", "/fo", "list"]) "")
              void (Proc.readCreateProcessWithExitCode (schtasks ["/delete", "/tn", taskName, "/f"]) "")
              pure $ case described of
                Right (_, listing, _) -> T.intercalate " | " (filter (not . T.null) (map T.strip (T.lines (T.pack listing))))
                Left (failure :: IOException) -> "the task could not be listed: " <> T.pack (show failure)
            else pure ""
        pure (Launched (exitText code) (errorWords err) registered)
      throughPowerShell script = (\(code, err) -> Launched (exitText code) (errorWords err) "") <$> runPowerShell script
  case name of
    "wmi" -> throughPowerShell create
    "tasks" -> scheduled []
    "tasks-s4u" -> scheduled ["/ru", account, "/np"]
    "seclogon" -> alloca $ \pidOut -> withCWString waiting $ \wide -> (\code -> Launched (T.pack (show code)) "" "") <$> c_secondary_logon wide pidOut
    "wbem" -> (\hresult -> Launched (hresultText hresult) "" "") <$> c_wbem_connect
    _ -> pure (Launched "unknown-launcher" "" "")

-- | Run a PowerShell script as Windows PowerShell does, not looking at a
-- profile or asking anything, and answer how it exited and what it wrote
-- as its error.  The output format is text: with a redirected error stream
-- and an encoded command, PowerShell otherwise writes an error as CLIXML.
runPowerShell :: Text -> IO (ExitCode, String)
runPowerShell script = do
  (code, _, err) <- runPowerShellOutput script
  pure (code, err)

-- | 'runPowerShell', answering what the script wrote as its output too.
runPowerShellOutput :: Text -> IO (ExitCode, String, String)
runPowerShellOutput script = do
  systemRoot <- fromMaybe defaultSystemRoot <$> lookupEnv "SystemRoot"
  let encoded = T.unpack (B64.encode (TE.encodeUtf16LE script))
  Proc.readCreateProcessWithExitCode (Proc.proc (powerShell systemRoot) ["-NoProfile", "-NonInteractive", "-OutputFormat", "Text", "-EncodedCommand", encoded]) ""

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

-- | The name with its drive letter the system gives the file at the path
-- (@GetFinalPathNameByHandleW@, which asks the mount point manager), and the
-- Win32 error that kept it from being given.
finalPathOf :: FilePath -> IO (CULong, Maybe Text)
finalPathOf path = withCWString path $ \wide -> allocaBytes (finalPathCharacters * wideCharacterBytes) $ \out -> do
  code <- c_final_path wide out (fromIntegral finalPathCharacters)
  name <- if code == 0 then Just . T.pack <$> peekCWString out else pure Nothing
  pure (code, name)

-- | The room for a path's name, in characters, and the bytes a character
-- takes.
finalPathCharacters, wideCharacterBytes :: Int
finalPathCharacters = 1024
wideCharacterBytes = 2

-- | How many bytes a build writes to NUL, and the prefix that leads the name
-- of a path as a DOS name.
nullWriteBytes :: CULong
nullWriteBytes = 1000

dosNamePrefix :: Text
dosNamePrefix = "\\\\?\\"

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
