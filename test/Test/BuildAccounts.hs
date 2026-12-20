{-# LANGUAGE CPP #-}

-- | Tests of the build accounts ("Nix.Daemon.BuildAccounts"): their names
-- and counts, the passwords and the file that holds them, the plan of an
-- install and of an uninstall over a survey of the machine, the undoing of
-- a step that fails, and the descriptor the password file is created with.
-- All of it is pure, over a survey given in the test, and runs on every
-- system.  What the plan does to a machine, the group, the accounts, the
-- rights, the entries and the file, is checked by CI's step that installs
-- the service, which also logs each account on with the password the file
-- holds, acts as it, and tries to create in the denied directories
-- ('buildAccountsLogon'), and which reads the password file down a walk
-- that crosses a junction, offers the calls of that walk names that are
-- no one name of a directory, makes directories by name, and hands a store
-- to the service where a name it is to make is taken or a directory it finds
-- is another account's ('buildAccountsWalk'), and reads and writes
-- the COM limits' values in a key of its own, never the machine's
-- ('buildAccountsComKey').
module Test.BuildAccounts
  ( testBuildAccounts,
    buildAccountsLogonFlag,
    buildAccountsLogon,
    buildAccountsWalkFlag,
    buildAccountsWalk,
    buildAccountsComKeyFlag,
    buildAccountsComKey,
  )
where

import Control.Monad (foldM)
import Control.Monad.State.Strict (State, execState, get, modify', runState)
import qualified Data.ByteString as BS
import Data.Either (fromLeft, fromRight, isLeft, isRight)
import Data.Functor.Identity (Identity (..))
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word8)
import Nix.Daemon.BuildAccounts
  ( AccountPool (..),
    AccountsRemoval (..),
    Action (..),
    Change (..),
    DenyPlace (..),
    DenyTarget (..),
    Described (..),
    DirectoryFault (..),
    DomainRole (..),
    Effect (..),
    FileFault (..),
    FileIdentity (..),
    FileState (..),
    GroupsEnd (..),
    HandBackStage (..),
    LogonRight (..),
    Occupant (..),
    Password,
    Plan (..),
    PoolSurvey (..),
    Progress (..),
    Reading (..),
    ServicePrivilege (..),
    Slot (..),
    StagedEntry (..),
    Step (..),
    StoreDirectory (..),
    StoreHandBack (..),
    Survey (..),
    SystemConfig (..),
    Undo (..),
    Undoing (..),
    Uninstall (..),
    UninstallStop (..),
    accountComment,
    accountCount,
    allDenyTargets,
    allPools,
    allRights,
    allServicePrivileges,
    checkBuildAccounts,
    defaultFixedOutputSlotCount,
    defaultPoolSizes,
    defaultSlotCount,
    denyMask,
    describeChange,
    describeEntries,
    describeRemoval,
    describeStep,
    failureText,
    fileStateOf,
    groupComment,
    groupKeptReason,
    handBackDropped,
    handBackRemoved,
    installPlan,
    makeBuildAccounts,
    maxSlotCount,
    minimumWindowsBuild,
    ourGroups,
    parsePasswordFile,
    parseSlotCount,
    parseSlotName,
    passwordFilePath,
    passwordFromBytes,
    passwordFromText,
    passwordPrefix,
    passwordRandomBytes,
    passwordText,
    planPrincipals,
    poolName,
    poolSize,
    poolSurvey,
    previewing,
    removeBuildAccounts,
    renderPasswordFile,
    rightName,
    rolledBack,
    runSteps,
    runUninstall,
    servicePrivilegeName,
    slotName,
    splitPlan,
    stagedEntryOf,
    stateWalk,
    stepUndo,
    symbolicLinkGap,
    unSlotCount,
    uninstallPlan,
    uninstallStoreDirectory,
    windowsBuildRefusal,
  )
import Nix.Daemon.ComLimit
  ( ComLimit (..),
    EntryPlace (..),
    LimitValue (..),
    Removal (..),
    allComLimits,
    denyEffective,
    limitPlace,
    oleKeyName,
    policyKeyName,
    undeny,
  )
import Nix.Daemon.NetworkRule
  ( ContainerFault (..),
    FilterRole (..),
    FilterState (..),
    NetworkLayer (..),
    RuleAddition (..),
    RuleContainer (..),
    RuleFilter (..),
    RuleParts (..),
    RuleSurvey (..),
    allFilters,
    allParts,
    anonymousGap,
    completeRule,
    emptyRule,
    isNoParts,
    missingParts,
    noParts,
    presentParts,
    ruleGap,
    ruleRefusals,
    staleFilters,
  )
import Nix.Daemon.Service (serviceName)
import Nix.Store.Access
  ( AclEntry (..),
    ConfigEntry (..),
    ConfigFound (..),
    DirSecurity (..),
    DroppedGroup (..),
    SavedSecurity,
    Sid,
    StoreMaking (..),
    Unopened (..),
    administratorAccounts,
    administratorsSid,
    configFileName,
    everyoneSid,
    fileAddFile,
    fileAddSubdirectory,
    localSystemSid,
    noSavedSecurity,
    noSavedStore,
    novaNixServiceSid,
    passwordFileSddl,
    sidFromText,
    sidText,
    storeCapability,
    storeDirectorySecurity,
    systemConfigFolderSecurity,
  )
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO.Error (doesNotExistErrorType, mkIOError)
import qualified System.Info as Info
import Test.ComLimit (bareLimit, limitBytesGen, shadowedLimit)
import Test.Harness (TestResult (..), andThen, assertEqual, runTest, runTestM)
import qualified Test.QuickCheck as QC
#if defined(mingw32_HOST_OS)
import Control.Exception (IOException, bracket_, finally, onException, try)
import Control.Monad (filterM, join, unless, void, when)
import Data.Bits ((.|.))
import Data.Char (toLower)
import Data.List (isInfixOf)
import qualified Nix.Daemon.BuildAccounts as Accounts
import Nix.Daemon.ComLimit (MachineKey (..), limitValueName)
import DirDacl (Dacl, entryDacl, entryOwner, processUserSid)
import Nix.Daemon.ServiceInstall (describeInstall)
import Nix.Daemon.ServiceInstall.Internal (InstallPlan (..), ServiceState (..))
import Nix.Store.Access (DirAccess (..), GiveBack (..), Given (..), GivenKind (..), Handed (..), HandoverDirection (..), HandoverPlan, RootListing (..), checkHandover, checkHandoverAfterRemoving, checkHandoverGivingBack, daclProtected, handStore, longStorePath, madeDirectorySddl, parseSecurityDescriptor, planGivenBack, planMaking, planNodes, storeRootListing)
import Nix.Builder.BuildUser (userPoolDir)
import Nix.Builder.Quarantine (quarantineSuffix)
import Test.ComLimit (descriptorHeaderBytes, overreachingLimit)
import Foreign.C.String (CString, CWString, withCWString)
import Foreign.C.Types (CInt (..), CULong (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (peekArray, withArray, withArrayLen)
import Foreign.Marshal.Utils (withMany)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import System.Directory (createDirectoryIfMissing, createFileLink, doesDirectoryExist, doesFileExist, doesPathExist, listDirectory, removeDirectoryLink, removeFile, removePathForcibly, renameDirectory)
import System.FilePath (takeDrive)
import System.IO (IOMode (ReadMode), hPutStrLn, stderr, withFile)
import qualified System.Process as Proc
import Text.Read (readMaybe)
#endif

-- | A QuickCheck property as a test result.
property :: (QC.Testable prop) => prop -> IO TestResult
property prop = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | The tests, over no machine state.
testBuildAccounts :: IO [Bool]
testBuildAccounts = do
  putStrLn "daemon/build-accounts"
  sequence (nameTests <> passwordTests <> fileTests <> planTests <> networkTests <> runTests <> descriptorTests <> refusalTests)

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | The password of the account of a number in these tests: bytes that
-- are that number's, which no two numbers share.
passwordOf :: Int -> Password
passwordOf number = passwordFromBytes (BS.replicate passwordRandomBytes (fromIntegral number))

-- | The password the account of a number had in the file an earlier
-- install wrote, which differs from 'passwordOf'.
oldPasswordOf :: Int -> Password
oldPasswordOf number = passwordFromBytes (BS.replicate passwordRandomBytes (fromIntegral number + oldPasswordShift))

-- | How far an old password's bytes are from a new one's.
oldPasswordShift :: Word8
oldPasswordShift = 100

-- | The account of a number in the pool of the builds that are not
-- fixed-output, which most of these tests are about.
ordinarySlot :: Int -> Slot
ordinarySlot = Slot OrdinaryPool

-- | The account of a number in the pool of the fixed-output builds.
fixedOutputSlot :: Int -> Slot
fixedOutputSlot = Slot FixedOutputPool

-- | What the number of an account in the fixed-output pool is moved by to
-- make its password, so that no two accounts of the two pools share one.
fixedOutputPasswordShift :: Int
fixedOutputPasswordShift = 50

-- | The new password of an account.
newPasswordOf :: Slot -> Password
newPasswordOf (Slot OrdinaryPool number) = passwordOf number
newPasswordOf (Slot FixedOutputPool number) = passwordOf (fixedOutputPasswordShift + number)

-- | The password an account had in the file an earlier install wrote.
oldPasswordOfSlot :: Slot -> Password
oldPasswordOfSlot (Slot OrdinaryPool number) = oldPasswordOf number
oldPasswordOfSlot (Slot FixedOutputPool number) = oldPasswordOf (fixedOutputPasswordShift + number)

-- | The accounts 1 to a count of each pool, a pool of none not at all.
slotsOf :: [(AccountPool, Int)] -> [Slot]
slotsOf pools = [Slot pool number | (pool, count) <- pools, number <- [1 .. count]]

-- | The passwords of the accounts 1 to a count of the ordinary pool.
passwordsFor :: Int -> Map.Map Slot Password
passwordsFor count = passwordsForPools [(OrdinaryPool, count)]

-- | The passwords of the accounts 1 to a count of each pool named.
passwordsForPools :: [(AccountPool, Int)] -> Map.Map Slot Password
passwordsForPools pools = Map.fromList [(slot, newPasswordOf slot) | slot <- slotsOf pools]

-- | The accounts 1 to a count of the ordinary pool with their new
-- passwords, as the file is written.
entriesOf :: Int -> [(Slot, Password)]
entriesOf = Map.toAscList . passwordsFor

-- | The accounts of the ordinary pool of these numbers with the passwords
-- an earlier install gave them.
oldEntriesOf :: [Int] -> [(Slot, Password)]
oldEntriesOf = oldEntriesIn OrdinaryPool

-- | The accounts of a pool of these numbers with the passwords an earlier
-- install gave them.
oldEntriesIn :: AccountPool -> [Int] -> [(Slot, Password)]
oldEntriesIn pool numbers = [(slot, oldPasswordOfSlot slot) | number <- numbers, let slot = Slot pool number]

-- | The text a SID in these tests has, for a number: a machine's own
-- account, which no well-known SID is.
sidTextOf :: Int -> Text
sidTextOf number = "S-1-5-21-1-2-3-" <> T.pack (show number)

-- | The SID of a number in these tests.
sidOf :: Int -> Sid
sidOf = fromMaybe localSystemSid . sidFromText . sidTextOf

-- | The SID of the ordinary pool's group in these tests.
groupSid :: Sid
groupSid = sidOf groupSidNumber

-- | The number the ordinary pool's group's SID is made from, which no
-- account's is.
groupSidNumber :: Int
groupSidNumber = 999

-- | The SID of the fixed-output pool's group in these tests.
fixedOutputGroupSid :: Sid
fixedOutputGroupSid = sidOf fixedOutputGroupSidNumber

-- | The number the fixed-output pool's group's SID is made from, which no
-- account's is.
fixedOutputGroupSidNumber :: Int
fixedOutputGroupSidNumber = 998

-- | The SID of a pool's group in these tests.
groupSidOf :: AccountPool -> Sid
groupSidOf OrdinaryPool = groupSid
groupSidOf FixedOutputPool = fixedOutputGroupSid

-- | The SID of the account of a number in the ordinary pool in these tests.
accountSid :: Int -> Sid
accountSid number = accountSidOf (ordinarySlot number)

-- | The SID of an account in these tests, which no account of the other
-- pool has.
accountSidOf :: Slot -> Sid
accountSidOf (Slot pool number) = sidOf (accountSidBase + poolShift pool + number)
  where
    poolShift OrdinaryPool = 0
    poolShift FixedOutputPool = fixedOutputAccountShift

-- | How far the SIDs of the fixed-output pool's accounts are from the
-- ordinary pool's.
fixedOutputAccountShift :: Int
fixedOutputAccountShift = 500

-- | What the accounts' SID numbers start from.
accountSidBase :: Int
accountSidBase = 1000

-- | The SID of an account or group that someone else made.
foreignSid :: Sid
foreignSid = sidOf foreignSidNumber

-- | The number the SID of what someone else made is made from.
foreignSidNumber :: Int
foreignSidNumber = 7

-- | The principals the socket driver's access list allows in these tests,
-- which the filters of the network rule name.
driverPrincipals :: [Sid]
driverPrincipals = [administratorsSid, localSystemSid, everyoneSid]

-- | A principal list other than the driver's, which a filter of an earlier
-- reading may hold.
otherPrincipals :: [Sid]
otherPrincipals = [everyoneSid]

-- | What an install adds where the engine holds none of the rule: every
-- part, and no filter to replace.
wholeAddition :: RuleAddition
wholeAddition = RuleAddition allParts Set.empty driverPrincipals

-- | A pool's group nova-nix made, as a survey finds it.
ownGroupOf :: AccountPool -> Occupant
ownGroupOf pool = Group (groupSidOf pool) groupComment

-- | The ordinary pool's group nova-nix made, as a survey finds it.
ownGroup :: Occupant
ownGroup = ownGroupOf OrdinaryPool

-- | The account that nova-nix made, as a survey finds it.
ownAccountOf :: Slot -> Occupant
ownAccountOf slot = Account (accountSidOf slot) accountComment

-- | The account of a number in the ordinary pool that nova-nix made, as a
-- survey finds it.
ownAccount :: Int -> Occupant
ownAccount = ownAccountOf . ordinarySlot

-- | Whether an occupant is an account nova-nix made.
isOwnAccount :: Occupant -> Bool
isOwnAccount (Account _ comment) = comment == accountComment
isOwnAccount _ = False

-- | Where the password file goes in the plans.
passwordFile :: FilePath
passwordFile = "/state/build-account-passwords"

-- | Where the store's directory is in the plans.
storeDirectory :: FilePath
storeDirectory = "/nix/store"

-- | The owner and list of a store's directory as it is where the service
-- made it before the group nixfod, which names the group nixbld alone, and
-- carries the label.
nixbldOnlyStore :: (DirSecurity, Bool)
nixbldOnlyStore = (storeDirectorySecurity [groupSid], True)

-- | The owner and list of a store's directory as it is once an install has
-- given it both groups, and the label.
bothGroupsStore :: (DirSecurity, Bool)
bothGroupsStore = (storeDirectorySecurity [groupSid, fixedOutputGroupSid], True)

-- | The owner and list the model of the machine gives back to a store's
-- directory where the reset of it is undone: none of the install's.
previousStore :: (DirSecurity, Bool)
previousStore = (DirSecurity (Just localSystemSid) (Just [AllowEntry 0x0 0x1F01FF administratorsSid]), False)

-- | A machine with the store's directory as this, as the survey says.
withStore :: Maybe (DirSecurity, Bool) -> Survey -> Survey
withStore found survey = survey {svStore = StoreAt storeDirectory found}

-- | Where an uninstall finds the password file of the store of the plans,
-- in the store's state directory.
storedPasswordFile :: FilePath
storedPasswordFile = passwordFilePath storeDirectory

-- | The uninstall of a survey that names the store of the plans: a survey
-- that names none is given the directory of a store that names no group,
-- which an uninstall does not hand back as an install gave it, and one that
-- names a store is as it is.
uninstalling :: Survey -> Either Text (Uninstall ())
uninstalling survey = uninstallPlan placed
  where
    placed = case svStore survey of
      StoreUnplaced -> withStore (Just (storeDirectorySecurity [], False)) survey
      _ -> survey

-- | An uninstall that hands back the store of the plans, after these files,
-- and takes these actions of the pools, and then deletes the groups of
-- these pools.  It takes nothing of the service's account.
uninstallNamed :: [Action] -> [Action] -> [AccountPool] -> Uninstall ()
uninstallNamed files pools groups = Uninstall [] pools (GroupsDeleted (StoreHandBack storeDirectory files [] [(pool, groupSidOf pool) | pool <- groups] ()))

-- | An uninstall that names no store, takes these actions of the pools and
-- keeps the groups of these pools.  It takes nothing of the service's
-- account.
uninstallKept :: [Action] -> [AccountPool] -> Uninstall ()
uninstallKept pools groups = Uninstall [] pools (GroupsKept [(pool, groupSidOf pool) | pool <- groups])

-- | The same uninstall, taking every right of the service's account as well,
-- which an uninstall of a machine that holds some does.
revoked :: Uninstall preview -> Uninstall preview
revoked plan = plan {uninstallServiceRights = serviceRevoked}

-- | The uninstall that names the store of the plans where an install
-- finished the pools with accounts of these numbers and the store's
-- directory is not as an install gives it: the password file, and each
-- pool's removal.
uninstallOf :: [(AccountPool, [Int])] -> Uninstall ()
uninstallOf pools = revoked (uninstallNamed [DeletePasswordFile storedPasswordFile] (concat [poolRemovals pool numbers | (pool, numbers) <- pools]) (map fst pools))

-- | The changes of an uninstall in the order they are carried out, the
-- store's walk and the notes on the groups it keeps aside: the files, the
-- store's directory, the pools' actions and the deletion of the groups.
actionsOf :: Uninstall p -> [Change]
actionsOf (Uninstall service pools ending) = case ending of
  GroupsKept _ -> map Take (service <> pools)
  GroupsDeleted store -> map Take (handBackFiles store <> service <> handBackFirst store <> pools) <> [DeleteGroup pool sid | (pool, sid) <- handBackGroups store]

-- | The actions of the uninstall of a survey that names the store of the
-- plans, none where the uninstall is refused.
uninstallingActions :: Survey -> [Change]
uninstallingActions = either (const []) actionsOf . uninstalling

-- | The mask of the access that reads and runs: what an entry for a build
-- account's group gives on a path registered in the store.
readAndExecuteMask :: Word32
readAndExecuteMask = 0x1200A9

-- | The account an entry allows, or none where it is another kind.
allowedSid :: AclEntry -> [Sid]
allowedSid entry = case entry of
  AllowEntry _ _ sid -> [sid]
  SpecialAllowEntry _ _ _ sid client -> sid : maybeToList client
  _ -> []

-- | The steps with those that reset the store's directory.
storeResets :: [Step] -> [Step]
storeResets steps = [step | step@(ResetStoreDirectory _) <- steps]

-- | Where the system configuration folder is in the plans.
configFolder :: FilePath
configFolder = "/programdata/nix"

-- | Where the @nix.conf@ in it is.
configFile :: FilePath
configFile = configFolder </> configFileName

-- | The account the install runs as.
installerSid :: Sid
installerSid = sidOf installerSidNumber

installerSidNumber :: Int
installerSidNumber = 9

-- | What an install finds at a node: with this owner and list, this many
-- names, and these entries owned by others beside it, none of whose owners is
-- found to be an administrator.
foundWith :: DirSecurity -> Word32 -> [(FilePath, Maybe Sid)] -> ConfigEntry
foundWith = foundBy []

-- | What an install finds at a node, as 'foundWith', where these accounts are
-- found to be administrators.  The account the install runs as is trusted
-- only where it is one of them, as any account is.
foundBy :: [Sid] -> DirSecurity -> Word32 -> [(FilePath, Maybe Sid)] -> ConfigEntry
foundBy admins security names neighbours = ConfigPresent (ConfigFound security names neighbours (administratorAccounts admins))

-- | A folder made by hand, which the account given owns, and in which Users
-- may create entries, as ProgramData lets them in a folder made there.
handMadeFolder :: Sid -> ConfigEntry
handMadeFolder owner = foundWith (DirSecurity (Just owner) (Just [AllowEntry 0x3 0x1F01FF administratorsSid, AllowEntry 0x3 0x1301BF usersSid])) 1 []

-- | A folder that SYSTEM and Administrators alone can change and that
-- Administrators own, which has the owner of the folder an install makes and
-- not its list.
plainFolder :: ConfigEntry
plainFolder = foundWith (DirSecurity (Just administratorsSid) (Just [AllowEntry 0x3 0x1F01FF localSystemSid, AllowEntry 0x3 0x1F01FF administratorsSid, AllowEntry 0x3 0x1200A9 usersSid])) 1 []

-- | A folder with the list of the one an install makes, and an entry for
-- Users that is passed to what the folder holds alone, which gives them the
-- right to change a file made there.
inheritOnlyChange :: ConfigEntry
inheritOnlyChange = foundWith (DirSecurity (Just administratorsSid) (Just (fromMaybe [] (dsDacl systemConfigFolderSecurity) <> [AllowEntry 0xB 0x1301BF usersSid]))) 1 []

-- | A file made by hand, which the account given owns, and which only
-- SYSTEM, Administrators and TrustedInstaller can change.
handMadeFile :: Sid -> ConfigEntry
handMadeFile owner = foundWith (DirSecurity (Just owner) (Just [AllowEntry 0x0 0x1F01FF administratorsSid, AllowEntry 0x0 0x1200A9 usersSid])) 1 []

-- | A file that Users may change, and whose owner is SYSTEM.
writableFile :: ConfigEntry
writableFile = foundWith (DirSecurity (Just localSystemSid) (Just [AllowEntry 0x0 0x1F01FF administratorsSid, AllowEntry 0x0 0x1301BF usersSid])) 1 []

-- | A file the installing account owns, which is an administrator, that has
-- the list a file inherits in the folder an install makes.
administratorFile :: ConfigEntry
administratorFile = foundBy [installerSid] (DirSecurity (Just installerSid) (Just (inheritedEntries <> [AllowEntry 0x0 0x1200A9 ownerRightsSid]))) 1 []

-- | A folder with the owner and list of the one an install makes, which the
-- installing account owns, which is an administrator.
administratorFolder :: ConfigEntry
administratorFolder = foundBy [installerSid] (DirSecurity (Just installerSid) (dsDacl systemConfigFolderSecurity)) 1 []

-- | A file an account owns that has the list a file inherits in the folder
-- an install makes: full control to SYSTEM and Administrators, read and
-- execute to Users, and read and execute to the owner by the entry for
-- @OWNER RIGHTS@, which takes the place of the rights an owner has.
inheritedFile :: Sid -> ConfigEntry
inheritedFile owner = foundWith (DirSecurity (Just owner) (Just (inheritedEntries <> [AllowEntry 0x0 0x1200A9 ownerRightsSid]))) 1 []

-- | The entries of the list a file inherits in the folder an install makes,
-- without the one for its owner.
inheritedEntries :: [AclEntry]
inheritedEntries = [AllowEntry 0x0 0x1F01FF localSystemSid, AllowEntry 0x0 0x1F01FF administratorsSid, AllowEntry 0x0 0x1200A9 usersSid]

-- | The folder as an install gives it, and a file an administrator wrote in
-- it, owned by SYSTEM.
exactFolder, exactFile :: ConfigEntry
exactFolder = foundWith systemConfigFolderSecurity 1 []
exactFile = inheritedFile administratorsSid

-- | The SID of the entries that stand for the owner of what they are on.
ownerRightsSid :: Sid
ownerRightsSid = fromMaybe localSystemSid (sidFromText "S-1-3-4")

-- | The SID of Users.
usersSid :: Sid
usersSid = fromMaybe localSystemSid (sidFromText "S-1-5-32-545")

-- | A machine with none of what an install makes, and the system
-- configuration as the survey says.
withConfig :: ConfigEntry -> ConfigEntry -> Survey
withConfig folder file = emptySurvey {svConfig = ConfigAt configFolder folder file []}

-- | The steps of an install of one account on a machine with none of what an
-- install makes, with these steps of the system configuration before the new
-- password file.
freshWithConfig :: [Step] -> [Step]
freshWithConfig steps = steps <> freshSteps 1

-- | Whether a step is one that changes the system configuration.
isConfigStep :: Step -> Bool
isConfigStep step = case step of
  MakeConfigFolder _ -> True
  ProtectConfigFolder _ -> True
  _ -> False

-- | What is found at the place of the password file, of each kind.
fileStates :: [FileState]
fileStates =
  [ StateMissing,
    StateNotADirectory,
    FileAbsent,
    FileUnread,
    FileBlocked FileIsDirectory,
    FileBlocked FileIsLink,
    FileBlocked FileHasSeveralNames,
    FileBlocked (FileNotOpenable 5),
    FilePresent (Left "not accounts"),
    FilePresent (Right [])
  ]

-- | The reasons an install of one account is refused on a machine, or none.
refusalsFor :: Survey -> [Text]
refusalsFor = refusalsOf . installPlan passwordFile (passwordsFor 1)

-- | A machine with none of what an install makes, the state directory
-- there and no file in it.
emptySurvey :: Survey
emptySurvey =
  Survey
    { svDomain = NotDomainController,
      svPools = Map.empty,
      svFaults = Map.empty,
      svComLimits = Map.fromList [(limit, LimitBytes (bareLimit limit)) | limit <- allComLimits],
      svComPolicy = Set.empty,
      svFile = FileAbsent,
      svStaged = Nothing,
      svConfig = ConfigUnplaced,
      svStore = StoreUnplaced,
      svMaking = MakesNone,
      svNetwork = Right emptyRule,
      svPrincipals = Right driverPrincipals,
      svService = Set.empty,
      svServiceRights = 0
    }

-- | A machine an install of the ordinary pool finished on, with accounts of
-- these numbers and the passwords the file holds for them.
installedSurvey :: [Int] -> Survey
installedSurvey numbers = installedPools [(OrdinaryPool, numbers)]

-- | A machine an install of both pools finished on, with accounts of these
-- numbers in each and the passwords the file holds for them.
installedBothSurvey :: [Int] -> [Int] -> Survey
installedBothSurvey ordinary fixedOutput = installedPools [(OrdinaryPool, ordinary), (FixedOutputPool, fixedOutput)]

-- | A machine an install of these pools finished on, with accounts of
-- these numbers in each.
installedPools :: [(AccountPool, [Int])] -> Survey
installedPools pools =
  Survey
    { svDomain = NotDomainController,
      svPools = Map.fromList [(pool, installedPool pool numbers) | (pool, numbers) <- pools],
      svFaults = Map.empty,
      svComLimits = Map.fromList [(limit, LimitBytes (installedLimitFor (map fst pools) limit)) | limit <- allComLimits],
      svComPolicy = Set.empty,
      svFile = FilePresent (Right (concat [oldEntriesIn pool numbers | (pool, numbers) <- pools])),
      svStaged = Nothing,
      svConfig = ConfigUnplaced,
      svStore = StoreUnplaced,
      svMaking = MakesNone,
      svNetwork = Right (if OrdinaryPool `elem` map fst pools then completeRule groupSid driverPrincipals else emptyRule),
      svPrincipals = Right driverPrincipals,
      svService = Set.fromList allServicePrivileges,
      svServiceRights = length allServicePrivileges
    }

-- | What a pool has where an install finished: its group, its rights, its
-- entries and accounts of these numbers.
installedPool :: AccountPool -> [Int] -> PoolSurvey
installedPool pool numbers =
  PoolSurvey
    { psGroup = ownGroupOf pool,
      psAccounts = Map.fromList [(number, ownAccountOf (Slot pool number)) | number <- numbers],
      psRights = Set.fromList allRights,
      psDenied = Map.fromList [(target, DenyEffective) | target <- allDenyTargets]
    }

-- | What a pool has where none of it is.
noPool :: PoolSurvey
noPool = PoolSurvey Vacant Map.empty Set.empty Map.empty

-- | A survey with one pool's part changed.  A pool left with none of it is
-- not named, so that two surveys of machines that hold the same are equal.
onPool :: AccountPool -> (PoolSurvey -> PoolSurvey) -> Survey -> Survey
onPool pool change survey = survey {svPools = if changed == noPool then Map.delete pool (svPools survey) else Map.insert pool changed (svPools survey)}
  where
    changed = change (poolSurvey pool survey)

-- | A survey whose ordinary pool's group is this.
withGroup :: Occupant -> Survey -> Survey
withGroup occupant = onPool OrdinaryPool (\surveyed -> surveyed {psGroup = occupant})

-- | A survey whose ordinary pool's names are held by these occupants.
withAccounts :: [(Int, Occupant)] -> Survey -> Survey
withAccounts occupants = onPool OrdinaryPool (\surveyed -> surveyed {psAccounts = Map.fromList occupants})

-- | A survey whose ordinary pool's group holds these rights.
withRights :: [LogonRight] -> Survey -> Survey
withRights rights = onPool OrdinaryPool (\surveyed -> surveyed {psRights = Set.fromList rights})

-- | A survey whose ordinary pool's group is denied in these directories.
withDenied :: [(DenyTarget, DenyPlace)] -> Survey -> Survey
withDenied denied = onPool OrdinaryPool (\surveyed -> surveyed {psDenied = Map.fromList denied})

-- | A survey of the machine as an uninstall leaves it: a pool with its
-- group, rights and entries gone, and with the accounts that are
-- nova-nix's gone.
withoutOurs :: AccountPool -> Survey -> Survey
withoutOurs pool = onPool pool (\surveyed -> noPool {psAccounts = Map.filter (not . isOwnAccount) (psAccounts surveyed)})

-- | The value a COM limit has where an install wrote it on a machine whose
-- limit was 'bareLimit': that value with the entry that denies the group
-- ahead of the entries that allow.
installedLimit :: ComLimit -> BS.ByteString
installedLimit = installedLimitFor [OrdinaryPool]

-- | The same where an install wrote it for each of these pools' groups.
installedLimitFor :: [AccountPool] -> ComLimit -> BS.ByteString
installedLimitFor pools limit = foldl' put (bareLimit limit) pools
  where
    put value pool = fromRight value (denyEffective limit (groupSidOf pool) (LimitBytes value))

-- | What the registry holds for a COM limit in a survey.
limitOf :: ComLimit -> Survey -> LimitValue
limitOf limit = Map.findWithDefault LimitAbsent limit . svComLimits

-- | A survey with a COM limit holding a value; an absent one is not
-- named.
withLimit :: ComLimit -> LimitValue -> Survey -> Survey
withLimit limit value survey = survey {svComLimits = update (svComLimits survey)}
  where
    update = case value of
      LimitAbsent -> Map.delete limit
      _ -> Map.insert limit value

-- | Whether the state is a file that is there and holds no password file.
unreadableFile :: Either Text FileState -> Bool
unreadableFile state = case state of
  Right (FilePresent (Left _)) -> True
  _ -> False

-- | What a read of a file that Administrators own found: these bytes.
ownedByAdministrators :: BS.ByteString -> Reading
ownedByAdministrators = Contents (Just administratorsSid)

-- | Why a state is a file that is no password file, or a word that says it
-- is another state.
stateReason :: FileState -> Text
stateReason (FilePresent (Left reason)) = reason
stateReason _ = "another state"

-- | An owner of a file that is not Administrators: an account, a well-known
-- group, or none.
otherOwnerGen :: QC.Gen (Maybe Sid)
otherOwnerGen =
  QC.frequency
    [ (3, Just . sidOf <$> QC.choose (1, accountRange)),
      (1, pure (Just localSystemSid)),
      (1, pure (Just novaNixServiceSid)),
      (1, pure Nothing)
    ]

-- | The identity the new password file has in these tests.
stagedIdentity :: FileIdentity
stagedIdentity = FileIdentity 1 2 3

-- | The steps of an install of this many accounts on 'emptySurvey'.
freshSteps :: Int -> [Step]
freshSteps count = freshStepsOf [(OrdinaryPool, count)]

-- | The steps of an install of this many accounts of each pool named, in
-- the order of the pools, on 'emptySurvey': the new file, then for each
-- pool its group, rights, entries and accounts, then the replacement of the
-- file, and last the grant of both privileges to the service's account.  A
-- pool with no accounts is not installed.
freshStepsOf :: [(AccountPool, Int)] -> [Step]
freshStepsOf pools =
  [StagePasswordFile passwordFile (Map.toAscList (passwordsForPools pools))]
    <> concat [freshPoolSteps pool count | (pool, count) <- pools, count > 0]
    <> [ReplacePasswordFile passwordFile Nothing]
    <> [GrantServicePrivileges allServicePrivileges]

-- | The steps that make a pool of this many accounts where there is none
-- of it: the ordinary pool's include the network rule, whole, after its
-- entries and before its accounts.
freshPoolSteps :: AccountPool -> Int -> [Step]
freshPoolSteps pool count =
  [MakeGroup pool, GrantRights pool allRights]
    <> [AddDeny pool target Nothing | target <- allDenyTargets]
    <> [AddComDeny pool limit EntryMissing | limit <- allComLimits]
    <> [AddNetworkRule wholeAddition | pool == OrdinaryPool]
    <> [MakeAccount slot (newPasswordOf slot) | number <- [1 .. count], let slot = Slot pool number]

-- | The step that writes the new password file for the accounts 1 to a
-- count.
stageStep :: Int -> Step
stageStep count = StagePasswordFile passwordFile (entriesOf count)

-- | The step that sets the password of the account of a number again,
-- where the file held the password it had.
resetStep :: Int -> Step
resetStep = resetStepFor . ordinarySlot

-- | The same for an account of either pool.
resetStepFor :: Slot -> Step
resetStepFor slot = ResetAccount passwordFile slot (accountSidOf slot) (newPasswordOf slot) (Just (oldPasswordOfSlot slot))

-- | The step that replaces the file an install of 'installedSurvey' of
-- these numbers found.
replaceOver :: [Int] -> Step
replaceOver numbers = ReplacePasswordFile passwordFile (Just (oldEntriesOf numbers))

-- | The steps of an install of this many accounts over a machine that
-- has the accounts 1 to the same many, its group, rights and entries too.
resetSteps :: Int -> [Step]
resetSteps count = [stageStep count] <> map resetStep [1 .. count] <> [replaceOver [1 .. count]]

-- | The actions that remove a pool where an install finished it with
-- accounts of these numbers: its entries, its COM entries, its accounts, for
-- the ordinary pool the network rule, and its rights.  Its group is deleted
-- or kept by what the uninstall does to the groups.
poolRemovals :: AccountPool -> [Int] -> [Action]
poolRemovals pool numbers =
  map (RemoveDeny pool sid) allDenyTargets
    <> map (RemoveComDeny pool sid) allComLimits
    <> [DeleteAccount slot (accountSidOf slot) | number <- numbers, let slot = Slot pool number]
    <> [networkRemoval | pool == OrdinaryPool]
    <> [RevokeAllRights pool sid]
  where
    sid = groupSidOf pool

-- | What an uninstall of a machine an install finished takes first: every
-- right of the service's account, which holds both privileges there.
serviceRevoked :: [Action]
serviceRevoked = [RevokeServiceRights]

-- | The action that removes the network rule where an install finished it
-- whole, for the ordinary pool's group.
networkRemoval :: Action
networkRemoval = RemoveNetworkRule (Just groupSid) allParts

-- | The steps of an install of these accounts over a machine it finished,
-- which set each password again, to the one the file holds.
againSteps :: Map.Map Slot Password -> [Step]
againSteps passwords =
  [StagePasswordFile passwordFile (Map.toAscList passwords)]
    <> [ResetAccount passwordFile slot (accountSidOf slot) password (Just password) | (slot, password) <- Map.toAscList passwords]
    <> [ReplacePasswordFile passwordFile (Just (Map.toAscList passwords))]

-- | The reasons an install is refused, none where it is not.
refusalsOf :: Either (NonEmpty Text) [Step] -> [Text]
refusalsOf = either NE.toList (const [])

-- | Whether any of the texts has the text in it.
mentions :: Text -> [Text] -> Bool
mentions needle = any (T.isInfixOf needle)

-- ---------------------------------------------------------------------------
-- Names and counts
-- ---------------------------------------------------------------------------

nameTests :: [IO Bool]
nameTests =
  [ runTest "a pool's group is named nixbld or nixfod, an account for its group and its number, and a name reads back as the account" $
      assertEqual "the groups" ["nixbld", "nixfod"] (map poolName allPools)
        `andThen` assertEqual "an account" "nixbld7" (slotName (ordinarySlot 7))
        `andThen` assertEqual "a fixed-output account" "nixfod3" (slotName (fixedOutputSlot 3))
        `andThen` assertEqual "a name" (Just (ordinarySlot 7)) (parseSlotName "nixbld7")
        `andThen` assertEqual "a fixed-output name" (Just (fixedOutputSlot 3)) (parseSlotName "nixfod3")
        `andThen` assertEqual "in any case, as Windows compares names" (Just (ordinarySlot 12)) (parseSlotName "NixBld12")
        `andThen` assertEqual "a fixed-output name in any case" (Just (fixedOutputSlot 12)) (parseSlotName "NIXFOD12")
        `andThen` assertEqual "a group's own name" [Nothing, Nothing] [parseSlotName "nixbld", parseSlotName "nixfod"]
        `andThen` assertEqual "no account 0" [Nothing, Nothing] [parseSlotName "nixbld0", parseSlotName "nixfod0"]
        `andThen` assertEqual "a leading zero names another account" [Nothing, Nothing] [parseSlotName "nixbld07", parseSlotName "nixfod07"]
        `andThen` assertEqual "something after the number" [Nothing, Nothing] [parseSlotName "nixbld7a", parseSlotName "nixfod7a"]
        `andThen` assertEqual "a sign" Nothing (parseSlotName "nixbld-7")
        `andThen` assertEqual "another name" Nothing (parseSlotName "builder7")
        `andThen` assertEqual "a number too long to be an account's" [Nothing, Nothing] [parseSlotName "nixbld1234567890", parseSlotName "nixfod1234567890"],
    runTestM "an account's name reads back as the account, for every pool and every number that is one" $
      property $
        QC.forAll ((,) <$> QC.elements allPools <*> QC.choose (1, 999999999)) $ \(pool, number) ->
          parseSlotName (slotName (Slot pool number)) QC.=== Just (Slot pool number),
    runTest "a count is a whole number from 1 to the most there may be, as --build-accounts and --fixed-output-accounts give it" $
      assertEqual "the default" 32 (unSlotCount defaultSlotCount)
        `andThen` assertEqual "the fixed-output default is fewer, as fixed-output builds are fetches" True (unSlotCount defaultFixedOutputSlotCount < unSlotCount defaultSlotCount)
        `andThen` assertEqual "each pool's size" (unSlotCount defaultSlotCount, unSlotCount defaultFixedOutputSlotCount) (unSlotCount (poolSize defaultPoolSizes OrdinaryPool), unSlotCount (poolSize defaultPoolSizes FixedOutputPool))
        `andThen` assertEqual "the most" 1024 maxSlotCount
        `andThen` assertEqual "one" (Right 1) (unSlotCount <$> parseSlotCount flag "1")
        `andThen` assertEqual "the default's own" (Right 32) (unSlotCount <$> parseSlotCount flag "32")
        `andThen` assertEqual "the most" (Right 1024) (unSlotCount <$> parseSlotCount flag "1024")
        `andThen` assertEqual "leading zeros are the number" (Right 7) (unSlotCount <$> parseSlotCount flag "007")
        `andThen` assertEqual "none" True (isLeft (parseSlotCount flag "0"))
        `andThen` assertEqual "one too many" True (isLeft (parseSlotCount flag "1025"))
        `andThen` assertEqual "nothing" True (isLeft (parseSlotCount flag ""))
        `andThen` assertEqual "a sign" True (isLeft (parseSlotCount flag "+3") && isLeft (parseSlotCount flag "-1"))
        `andThen` assertEqual "a space" True (isLeft (parseSlotCount flag " 3"))
        `andThen` assertEqual "letters" True (isLeft (parseSlotCount flag "3x"))
        `andThen` assertEqual "a number that does not fit an Int" True (isLeft (parseSlotCount flag "99999999999999999999"))
        `andThen` assertEqual "the message names the flag and what was given" (Left "--build-accounts takes a whole number from 1 to 1024, not 'many'") (parseSlotCount flag "many")
        `andThen` assertEqual "whichever flag it was given by" (Left "--fixed-output-accounts takes a whole number from 1 to 1024, not '0'") (parseSlotCount "--fixed-output-accounts" "0")
  ]
  where
    flag = "--build-accounts"

-- ---------------------------------------------------------------------------
-- Passwords
-- ---------------------------------------------------------------------------

passwordTests :: [IO Bool]
passwordTests =
  [ runTest "a password is the complexity prefix and 32 bytes in base64url without padding" $
      assertEqual "the prefix" "Aa1!" passwordPrefix
        `andThen` assertEqual "bytes" 32 passwordRandomBytes
        `andThen` assertEqual "zeros" (passwordFromText ("Aa1!" <> T.replicate 43 "A")) (Just (passwordFromBytes (BS.replicate 32 0)))
        `andThen` assertEqual "the characters that differ from base64" (passwordFromText ("Aa1!" <> T.replicate 10 "-_v7" <> "-_s")) (Just (passwordFromBytes (BS.replicate 32 0xfb)))
        `andThen` assertEqual "its length" (4 + 43) (T.length (passwordText (passwordOf 1))),
    runTest "a password does not show itself" $
      let text = passwordText (passwordOf 9)
       in assertEqual "shown" False (T.isInfixOf text (T.pack (show (passwordOf 9))))
            `andThen` assertEqual "in a step" False (T.isInfixOf text (T.pack (show (MakeAccount (ordinarySlot 9) (passwordOf 9)))))
            `andThen` assertEqual "in a plan" False (T.isInfixOf text (T.pack (show (installPlan passwordFile (passwordsFor 9) emptySurvey)))),
    runTestM "a password from bytes is one the password file holds, with the four kinds of character a complexity policy counts, and bytes that differ give passwords that do" $
      property $
        QC.forAll ((,) <$> bytesOf passwordRandomBytes <*> bytesOf passwordRandomBytes) $ \(first, second) ->
          let password = passwordText (passwordFromBytes first)
           in QC.conjoin
                [ fmap passwordText (passwordFromText password) QC.=== Just password,
                  QC.counterexample "no upper case letter" (T.any (`elem` ['A' .. 'Z']) password),
                  QC.counterexample "no lower case letter" (T.any (`elem` ['a' .. 'z']) password),
                  QC.counterexample "no digit" (T.any (`elem` ['0' .. '9']) password),
                  QC.counterexample "no symbol" (T.any (`elem` ("!-_" :: String)) password),
                  QC.counterexample "a separator" (not (T.any (`elem` (" \t\n\r=+/" :: String)) password)),
                  (first == second) QC.=== (passwordFromBytes first == passwordFromBytes second)
                ],
    runTest "a text is a password only where the password file can hold it" $
      assertEqual "plain" True (isJust (passwordFromText "Aa1!xyz"))
        `andThen` assertEqual "empty" False (isJust (passwordFromText ""))
        `andThen` assertEqual "a space" False (isJust (passwordFromText "a b"))
        `andThen` assertEqual "a tab" False (isJust (passwordFromText "a\tb"))
        `andThen` assertEqual "a line feed" False (isJust (passwordFromText "a\nb"))
        `andThen` assertEqual "not ASCII" False (isJust (passwordFromText "caf\233"))
  ]

-- | Some bytes of a length.
bytesOf :: Int -> QC.Gen BS.ByteString
bytesOf size = BS.pack <$> QC.vectorOf size QC.arbitrary

-- ---------------------------------------------------------------------------
-- The password file
-- ---------------------------------------------------------------------------

fileTests :: [IO Bool]
fileTests =
  [ runTest "the password file's state directory is reached from the root of the handover, a directory at a time" $
      assertEqual "the default store" (Just ("C:\\nix", ["store", ".nova-nix"])) (stateWalk "C:\\nix\\store")
        `andThen` assertEqual "a trailing separator" (Just ("C:\\nix", ["store", ".nova-nix"])) (stateWalk "C:\\nix\\store\\")
        `andThen` assertEqual "deeper" (Just ("D:\\a\\b", ["store", ".nova-nix"])) (stateWalk "D:\\a\\b\\store")
        `andThen` assertEqual "a store in a drive's root is its own root" (Just ("D:\\store", [".nova-nix"])) (stateWalk "D:\\store")
        `andThen` assertEqual "a drive's root is no store" Nothing (stateWalk "D:\\"),
    runTest "each status of the password file is a state, and one the check does not have is an error" $
      assertEqual "no state directory" (Right StateMissing) (fileStateOf 0 0 Unread)
        `andThen` assertEqual "a link for it" (Right StateNotADirectory) (fileStateOf 1 0 Unread)
        `andThen` assertEqual "no file" (Right FileAbsent) (fileStateOf 2 0 Unread)
        `andThen` assertEqual "a file" (Right (FilePresent (Right [(ordinarySlot 1, passwordOf 1)]))) (fileStateOf 3 0 (ownedByAdministrators (renderPasswordFile [(ordinarySlot 1, passwordOf 1)])))
        `andThen` assertEqual "a file that is not a password file" True (unreadableFile (fileStateOf 3 0 (ownedByAdministrators "not accounts")))
        `andThen` assertEqual "a directory" (Right (FileBlocked FileIsDirectory)) (fileStateOf 4 0 Unread)
        `andThen` assertEqual "a link" (Right (FileBlocked FileIsLink)) (fileStateOf 5 0 Unread)
        `andThen` assertEqual "several names" (Right (FileBlocked FileHasSeveralNames)) (fileStateOf 6 0 Unread)
        `andThen` assertEqual "a file that cannot be opened, with why" (Right (FileBlocked (FileNotOpenable 32))) (fileStateOf 7 32 Unread)
        `andThen` assertEqual "a file whose bytes cannot be had is a file that is not a password file" True (unreadableFile (fileStateOf 8 223 Unread))
        `andThen` assertEqual "a status that is none of them" (Left "nn_build_file_state answered a status it does not have: 9") (fileStateOf 9 0 Unread)
        `andThen` assertEqual "a negative one" (Left "nn_build_file_state answered a status it does not have: -1") (fileStateOf (-1) 0 Unread),
    runTestM "a status is a state exactly when it is one of the nine the check has" $
      property $
        QC.forAll (QC.choose (-4, 16)) $ \status ->
          isRight (fileStateOf status 0 Unread) QC.=== (status >= 0 && status <= 8),
    runTest "a file is a password file only where Administrators own it, the owner the file's descriptor gives it" $
      let held = renderPasswordFile [(ordinarySlot 1, passwordOf 1)]
          ownedBy owner = fileStateOf 3 0 (Contents owner held)
          refusedFor owner = either (const "answered") stateReason (ownedBy owner)
       in assertEqual "the owner an install gives the file" True (T.isPrefixOf ("O:" <> sidText administratorsSid) passwordFileSddl)
            `andThen` assertEqual "Administrators" (Right (FilePresent (Right [(ordinarySlot 1, passwordOf 1)]))) (ownedBy (Just administratorsSid))
            `andThen` assertEqual "an account of the machine, as the runner is" "it is owned by S-1-5-21-1-2-3-1001, and Administrators own the file an install writes" (refusedFor (Just (sidOf 1001)))
            `andThen` assertEqual "the service, which can read the file and does not own it" True (T.isInfixOf "it is owned by S-1-5-80" (refusedFor (Just novaNixServiceSid)))
            `andThen` assertEqual "SYSTEM" True (T.isInfixOf "it is owned by S-1-5-18" (refusedFor (Just localSystemSid)))
            `andThen` assertEqual "Users" True (T.isInfixOf "it is owned by S-1-5-32-545" (refusedFor (sidFromText "S-1-5-32-545")))
            `andThen` assertEqual "no owner" "it has no owner, and Administrators own the file an install writes" (refusedFor Nothing),
    runTestM "a file another account owns is no password file, whatever it holds, and its passwords are not looked at" $
      property $
        QC.forAllShow ((,) <$> otherOwnerGen <*> entriesGen) (\(owner, entries) -> show (owner, map (fmap passwordText) entries)) $ \(owner, entries) ->
          let state = fileStateOf 3 0 (Contents owner (renderPasswordFile entries))
           in QC.conjoin
                [ QC.counterexample "accepted" (unreadableFile state),
                  QC.counterexample "the reason depends on what the file holds" (state QC.=== fileStateOf 3 0 (Contents owner ""))
                ],
    runTest "a file that was not read is a state of its own, which an install does not replace and an uninstall removes" $
      let survey = withGroup ownGroup emptySurvey {svFile = FileUnread}
       in assertEqual "from a status" (Right FileUnread) (fileStateOf 3 0 Unread)
            `andThen` assertEqual "an install is refused" True (mentions "/state/build-account-passwords was not read" (refusalsOf (installPlan passwordFile (passwordsFor 1) survey)))
            `andThen` assertEqual "an uninstall removes it" (Right (uninstallNamed [DeletePasswordFile storedPasswordFile] [RevokeAllRights OrdinaryPool groupSid] [OrdinaryPool])) (uninstalling survey),
    runTest "a file whose bytes cannot be had is a file that is not a password file, and says why" $
      let reasonOf code = either (const "answered") stateReason (fileStateOf 8 code Unread)
       in assertEqual "too long" "it is longer than a password file is" (reasonOf 223)
            `andThen` assertEqual "a read that failed" "it could not be read (Windows error 33)" (reasonOf 33)
            `andThen` assertEqual "an install is refused, naming it" True (mentions "is not a password file nova-nix wrote (it is longer than a password file is)" (refusalsOf (installPlan passwordFile (passwordsFor 1) emptySurvey {svFile = fromRight StateMissing (fileStateOf 8 223 Unread)})))
            `andThen` assertEqual "an uninstall removes it" (Right (uninstallNamed [DeletePasswordFile storedPasswordFile] [] [])) (uninstalling emptySurvey {svFile = fromRight StateMissing (fileStateOf 8 33 Unread)}),
    runTest "an install is refused over a password file another account owns, and plans no step that would use or copy what it holds" $
      let owned = fileStateOf 3 0 (Contents (Just (sidOf 1001)) (renderPasswordFile (oldEntriesOf [1, 2])))
          survey = (installedSurvey [1, 2]) {svFile = fromRight StateMissing owned}
          planned = installPlan passwordFile (passwordsFor 2) survey
       in assertEqual "refused" True (mentions "is not a password file nova-nix wrote (it is owned by" (refusalsOf planned))
            `andThen` assertEqual "no steps, so no password is restored and no file is written" True (isLeft planned),
    runTest "a Windows build is refused below the first with the rename and deletion flags, and the refusal names the minimum and the build" $
      let refusal = fromMaybe "accepted" (windowsBuildRefusal 17762)
       in assertEqual "the first build" 17763 minimumWindowsBuild
            `andThen` assertEqual "the first is accepted" Nothing (windowsBuildRefusal 17763)
            `andThen` assertEqual "the one before it is refused" True (isJust (windowsBuildRefusal 17762))
            `andThen` assertEqual "it names the minimum" True (T.isInfixOf "Windows 10 version 1809 (build 17763)" refusal)
            `andThen` assertEqual "it names this build" True (T.isInfixOf "this is build 17762" refusal)
            `andThen` assertEqual "a later build" Nothing (windowsBuildRefusal 26100),
    runTestM "a Windows build is refused exactly when it is below the minimum" $
      property $
        QC.forAll (QC.oneof [QC.choose (0, 2 * minimumWindowsBuild), QC.elements [minimumWindowsBuild - 1, minimumWindowsBuild, minimumWindowsBuild + 1]]) $ \build ->
          isJust (windowsBuildRefusal build) QC.=== (build < minimumWindowsBuild),
    runTest "the password file has a line for each account, its name, a tab and its password" $
      let one = passwordOf 1
          two = passwordOf 2
          rendered = TE.encodeUtf8 ("nixbld1\t" <> passwordText one <> "\nnixbld2\t" <> passwordText two <> "\n")
       in assertEqual "two" rendered (renderPasswordFile [(ordinarySlot 1, one), (ordinarySlot 2, two)])
            `andThen` assertEqual "none" "" (renderPasswordFile [])
            `andThen` assertEqual "read back" (Right [(ordinarySlot 1, one), (ordinarySlot 2, two)]) (parsePasswordFile rendered)
            `andThen` assertEqual "a line for each pool, the ordinary pool's first, in one file" (TE.encodeUtf8 ("nixbld1\t" <> passwordText one <> "\nnixfod1\t" <> passwordText two <> "\n")) (renderPasswordFile [(ordinarySlot 1, one), (fixedOutputSlot 1, two)])
            `andThen` assertEqual "read back with the pool each account is in" (Right [(ordinarySlot 1, one), (fixedOutputSlot 1, two)]) (parsePasswordFile (TE.encodeUtf8 ("nixbld1\t" <> passwordText one <> "\nnixfod1\t" <> passwordText two <> "\n")))
            `andThen` assertEqual "an empty file" (Right []) (parsePasswordFile "")
            `andThen` assertEqual "no line feed at the end" (Right [(ordinarySlot 3, passwordOf 3)]) (parsePasswordFile (TE.encodeUtf8 ("nixbld3\t" <> passwordText (passwordOf 3)))),
    runTestM "a password file reads back as the accounts it was written for" $
      property $
        QC.forAllShow entriesGen (show . map (fmap passwordText)) $ \entries ->
          parsePasswordFile (renderPasswordFile entries) QC.=== Right entries,
    runTest "a file that is not accounts and their passwords is refused, and the refusal does not say what was in it" $
      let refused input = fromLeft "accepted" (parsePasswordFile input)
          secretInputs =
            [ "nixbld1 Secret!1\n",
              "nixbld1\tSecret!1\n\nnixbld2\tSecret!2\n",
              "nixbld1\tSecret!1\tmore\n",
              "nixbld1\tSecret !1\n",
              "other1\tSecret!1\n",
              "nixbld1\tSecret!1\nnixbld1\tSecret!2\n"
            ]
       in assertEqual "each is refused" [] [input | input <- secretInputs, not (isLeft (parsePasswordFile input))]
            `andThen` assertEqual "not UTF-8" True (isLeft (parsePasswordFile (BS.pack [0x6e, 0x09, 0xff, 0xfe])))
            `andThen` assertEqual "nothing said of a password" [] [input | input <- secretInputs, T.isInfixOf "Secret" (refused input)]
            `andThen` assertEqual "the line is named" "line 2 of the password file is not an account's name and its password, separated by a tab" (refused "nixbld1\tSecret!1\nbroken\n")
            `andThen` assertEqual "an account twice is said" "the password file names an account twice" (refused "nixbld1\tSecret!1\nnixbld1\tSecret!2\n")
  ]

-- | Accounts of both pools by distinct numbers, each with a password of
-- printable ASCII.
entriesGen :: QC.Gen [(Slot, Password)]
entriesGen = do
  slots <- Set.toAscList . Set.fromList <$> QC.listOf (Slot <$> QC.elements allPools <*> QC.choose (1, 999999999))
  traverse (\slot -> (,) slot <$> passwordGen) slots

-- | A password of printable ASCII with no space.
passwordGen :: QC.Gen Password
passwordGen = QC.suchThatMap (T.pack <$> QC.listOf1 (QC.choose ('!', '~'))) passwordFromText

-- ---------------------------------------------------------------------------
-- The plans
-- ---------------------------------------------------------------------------

planTests :: [IO Bool]
planTests =
  [ runTest "the SIDs these tests use are SIDs" $
      assertEqual "all of them" [] [number | number <- groupSidNumber : foreignSidNumber : [accountSidBase .. accountSidBase + accountRange + foreignRange], isNothing (sidFromText (sidTextOf number))],
    runTest "an install on a machine with nothing stages the file, makes the group, grants its rights, denies it four directories, makes each account and last replaces the file" $
      assertEqual "three accounts" (Right (freshSteps 3)) (installPlan passwordFile (passwordsFor 3) emptySurvey)
        `andThen` assertEqual "the accounts made" (Map.fromList [(OrdinaryPool, 3)]) (accountCount (freshSteps 3))
        `andThen` assertEqual "the rights" ["SeBatchLogonRight", "SeDenyInteractiveLogonRight", "SeDenyNetworkLogonRight", "SeDenyRemoteInteractiveLogonRight", "SeDenyServiceLogonRight"] (map rightName allRights)
        `andThen` assertEqual "the directories" [DriveRoot, ProgramData, PublicFolder, WindowsTemp] allDenyTargets,
    runTest "every directory's entry denies creating a file and creating a subdirectory" $
      assertEqual "a file" 0x2 fileAddFile
        `andThen` assertEqual "a subdirectory" 0x4 fileAddSubdirectory
        `andThen` assertEqual "both" 0x6 denyMask,
    runTest "an install over its own accounts sets their passwords again, makes what is missing and removes what is above the count" $
      assertEqual "the same count" (Right (resetSteps 3)) (installPlan passwordFile (passwordsFor 3) (installedSurvey [1 .. 3]))
        `andThen` assertEqual "a smaller count" (Right [stageStep 1, resetStep 1, DropAccount (ordinarySlot 2) (accountSid 2), DropAccount (ordinarySlot 3) (accountSid 3), replaceOver [1 .. 3]]) (installPlan passwordFile (passwordsFor 1) (installedSurvey [1 .. 3]))
        `andThen` assertEqual "a larger count" (Right [stageStep 3, resetStep 1, MakeAccount (ordinarySlot 2) (passwordOf 2), MakeAccount (ordinarySlot 3) (passwordOf 3), replaceOver [1]]) (installPlan passwordFile (passwordsFor 3) (installedSurvey [1]))
        `andThen` assertEqual "a gap" (Right [stageStep 2, MakeAccount (ordinarySlot 1) (passwordOf 1), resetStep 2, replaceOver [2]]) (installPlan passwordFile (passwordsFor 2) (installedSurvey [2])),
    runTest "the groups nova-nix made are found by pool, and a group someone else made is not nova-nix's" $
      assertEqual "both" (Map.fromList [(OrdinaryPool, groupSid), (FixedOutputPool, fixedOutputGroupSid)]) (ourGroups (installedBothSurvey [1] [1]))
        `andThen` assertEqual "one" (Map.fromList [(FixedOutputPool, fixedOutputGroupSid)]) (ourGroups (installedPools [(FixedOutputPool, [])]))
        `andThen` assertEqual "someone else's" Map.empty (ourGroups (withGroup (Group foreignSid "made by hand") emptySurvey))
        `andThen` assertEqual "none" Map.empty (ourGroups emptySurvey),
    runTest "an install of both pools stages one file for both, then makes each pool's group, rights, entries and accounts in turn, the ordinary pool's first, and last replaces the file" $
      let pools = [(OrdinaryPool, 2), (FixedOutputPool, 1)]
          steps = freshStepsOf pools
       in assertEqual "both pools" (Right steps) (installPlan passwordFile (passwordsForPools pools) emptySurvey)
            `andThen` assertEqual "the accounts made in each" (Map.fromList pools) (accountCount steps)
            `andThen` assertEqual "the one file holds every account" [["nixbld1", "nixbld2", "nixfod1"]] [[slotName slot | (slot, _) <- entries] | StagePasswordFile _ entries <- steps]
            `andThen` assertEqual "each pool has a group of its own" [OrdinaryPool, FixedOutputPool] [pool | MakeGroup pool <- steps]
            `andThen` assertEqual "and entries of its own, in each COM limit" [(OrdinaryPool, LaunchLimit), (OrdinaryPool, AccessLimit), (FixedOutputPool, LaunchLimit), (FixedOutputPool, AccessLimit)] [(pool, limit) | AddComDeny pool limit _ <- steps],
    runTest "an install of both pools over a machine with both sets each pool's passwords again, drops what is above its count, and makes what it lacks, and leaves the other pool's accounts alone" $
      let pools = [(OrdinaryPool, 1), (FixedOutputPool, 2)]
          fixedTwo = fixedOutputSlot 2
          expected =
            [ StagePasswordFile passwordFile (Map.toAscList (passwordsForPools pools)),
              resetStepFor (ordinarySlot 1),
              DropAccount (ordinarySlot 2) (accountSid 2),
              resetStepFor (fixedOutputSlot 1),
              MakeAccount fixedTwo (newPasswordOf fixedTwo),
              ReplacePasswordFile passwordFile (Just (oldEntriesIn OrdinaryPool [1, 2] <> oldEntriesIn FixedOutputPool [1]))
            ]
       in assertEqual "each pool" (Right expected) (installPlan passwordFile (passwordsForPools pools) (installedBothSurvey [1, 2] [1])),
    runTest "an install of both pools where only the ordinary pool was installed makes the fixed-output pool, with its group and entries, and sets the ordinary pool's passwords again" $
      let pools = [(OrdinaryPool, 1), (FixedOutputPool, 1)]
          expected =
            [StagePasswordFile passwordFile (Map.toAscList (passwordsForPools pools)), resetStepFor (ordinarySlot 1)]
              <> freshPoolSteps FixedOutputPool 1
              <> [replaceOver [1]]
       in assertEqual "the fixed-output pool alone is made" (Right expected) (installPlan passwordFile (passwordsForPools pools) (installedSurvey [1])),
    runTest "a group or an account of a pool that nova-nix did not make is refused by its own name, and the other pool is not refused for it" $
      let pools = [(OrdinaryPool, 2), (FixedOutputPool, 2)]
          refusals survey = refusalsOf (installPlan passwordFile (passwordsForPools pools) survey)
          foreignGroup = onPool FixedOutputPool (\surveyed -> surveyed {psGroup = Group foreignSid "made by hand"}) emptySurvey
          foreignAccount = onPool FixedOutputPool (\surveyed -> surveyed {psAccounts = Map.fromList [(2, Account foreignSid "someone's")]}) emptySurvey
          accountAsGroup = onPool FixedOutputPool (\surveyed -> surveyed {psGroup = Account foreignSid "someone's"}) emptySurvey
       in assertEqual "the group" True (mentions "a local group named nixfod exists that nova-nix did not make" (refusals foreignGroup))
            `andThen` assertEqual "and only it" 1 (length (refusals foreignGroup))
            `andThen` assertEqual "an account of the pool" True (mentions "a local account named nixfod2 exists that nova-nix did not make" (refusals foreignAccount))
            `andThen` assertEqual "an account named as the group" True (mentions "an account is named nixfod" (refusals accountAsGroup))
            `andThen` assertEqual "a pool that is not installed is not looked at" (Right (freshSteps 2)) (installPlan passwordFile (passwordsFor 2) foreignGroup),
    runTest "an account the file did not hold the password of is reset with no previous password, and a file that is not there has no previous entries" $
      let lacking = (installedSurvey [1]) {svFile = FilePresent (Right [])}
          absent = (installedSurvey [1]) {svFile = FileAbsent}
          unknown = ResetAccount passwordFile (ordinarySlot 1) (accountSid 1) (passwordOf 1) Nothing
       in assertEqual "lacking" (Right [stageStep 1, unknown, ReplacePasswordFile passwordFile (Just [])]) (installPlan passwordFile (passwordsFor 1) lacking)
            `andThen` assertEqual "absent" (Right [stageStep 1, unknown, ReplacePasswordFile passwordFile Nothing]) (installPlan passwordFile (passwordsFor 1) absent),
    runTest "an install grants only the rights the group lacks, and denies only the directories that have no entry" $
      let partial = withDenied [(DriveRoot, DenyEffective), (WindowsTemp, DenyEffective)] (withRights [BatchLogon] (installedSurvey [1]))
       in assertEqual "the rest" (Right [stageStep 1, GrantRights OrdinaryPool [DenyInteractiveLogon, DenyNetworkLogon, DenyRemoteInteractiveLogon, DenyServiceLogon], AddDeny OrdinaryPool ProgramData Nothing, AddDeny OrdinaryPool PublicFolder Nothing, resetStep 1, replaceOver [1]]) (installPlan passwordFile (passwordsFor 1) partial),
    runTest "an install denies the group in each COM limit that does not have the entry in effect, and says where the limit had it" $
      let limitsAre launch access = (installedSurvey [1]) {svComLimits = Map.fromList [(LaunchLimit, launch), (AccessLimit, access)]}
          bare limit = LimitBytes (bareLimit limit)
          later limit = LimitBytes (shadowedLimit limit groupSid)
          comSteps survey = [step | step@(AddComDeny {}) <- fromRight [] (installPlan passwordFile (passwordsFor 1) survey)]
          missing = [AddComDeny OrdinaryPool LaunchLimit EntryMissing, AddComDeny OrdinaryPool AccessLimit EntryMissing]
          -- Both limits hold the entry of the group an install made before.
          oldEntries = svComLimits (installedSurvey [1])
          gone = emptySurvey {svComLimits = oldEntries}
          remade = withGroup (Group foreignSid groupComment) emptySurvey {svComLimits = oldEntries}
       in assertEqual "values without the entry" missing (comSteps (limitsAre (bare LaunchLimit) (bare AccessLimit)))
            `andThen` assertEqual "the entry after an entry that allows" [AddComDeny OrdinaryPool LaunchLimit EntryShadowed] (comSteps (limitsAre (later LaunchLimit) (LimitBytes (installedLimit AccessLimit))))
            `andThen` assertEqual "the entry in effect in both" [] (comSteps (installedSurvey [1]))
            `andThen` assertEqual "an entry on the SID of a group that is gone is not the group's" missing (comSteps gone)
            `andThen` assertEqual "an entry on the SID a group had before it was made again is not the group's" missing (comSteps remade),
    runTest "an install is refused where Group Policy sets a COM limit, a limit is absent or a limit cannot take the entry, and plans nothing" $
      let refusals survey = refusalsOf (installPlan passwordFile (passwordsFor 1) survey)
          policy = emptySurvey {svComPolicy = Set.fromList [AccessLimit]}
          other = emptySurvey {svComLimits = Map.fromList [(LaunchLimit, LimitOtherType 1)]}
          garbage = emptySurvey {svComLimits = Map.fromList [(AccessLimit, LimitBytes BS.empty)]}
          absent = withLimit LaunchLimit LimitAbsent emptySurvey
       in assertEqual "the policy, named" True (mentions ("Group Policy sets MachineAccessRestriction in " <> policyKeyName) (refusals policy))
            `andThen` assertEqual "the policy's way out is to remove it, and no entry by hand stands in for it" True (mentions "remove the policy setting" (refusals policy) && not (mentions "by hand" (refusals policy)))
            `andThen` assertEqual "only the limit it sets" False (mentions "MachineLaunchRestriction" (refusals policy))
            `andThen` assertEqual "another type" True (mentions ("MachineLaunchRestriction in " <> oleKeyName <> " is not a binary value") (refusals other))
            `andThen` assertEqual "bytes that are no descriptor" True (mentions "MachineAccessRestriction in " (refusals garbage) && mentions "is shorter than a security descriptor's header" (refusals garbage))
            `andThen` assertEqual "a value that is absent, named" True (mentions ("MachineLaunchRestriction in " <> oleKeyName <> " is absent") (refusals absent))
            `andThen` assertEqual "nothing is planned" [True, True, True, True] (map (isLeft . installPlan passwordFile (passwordsFor 1)) [policy, other, garbage, absent]),
    runTest "a group that nova-nix did not make is refused, naming the comment that marks its own" $
      let refusals = refusalsOf (installPlan passwordFile (passwordsFor 2) (withGroup (Group foreignSid "made by hand") emptySurvey))
       in assertEqual "one" 1 (length refusals)
            `andThen` assertEqual "the group" True (mentions "a local group named nixbld exists that nova-nix did not make" refusals)
            `andThen` assertEqual "its comment" True (mentions "\"made by hand\"" refusals)
            `andThen` assertEqual "the marker" True (mentions "\"nova-nix build accounts\"" refusals),
    runTest "an account named as the group is refused" $
      assertEqual "refused" True (mentions "an account is named nixbld" (refusalsOf (installPlan passwordFile (passwordsFor 2) (withGroup (Account foreignSid "someone's") emptySurvey)))),
    runTest "an account that nova-nix did not make is refused where the install would make it, and left alone where it would not" $
      let foreignTwo = withAccounts [(2, Account foreignSid "someone's")] emptySurvey
          refusals = refusalsOf (installPlan passwordFile (passwordsFor 3) foreignTwo)
          group = refusalsOf (installPlan passwordFile (passwordsFor 3) (withAccounts [(2, Group foreignSid "a group")] emptySurvey))
       in assertEqual "in the count" True (mentions "a local account named nixbld2 exists that nova-nix did not make" refusals)
            `andThen` assertEqual "its comment and the marker" True (mentions "\"someone's\"" refusals && mentions "\"nova-nix build account\"" refusals)
            `andThen` assertEqual "a group of its name" True (mentions "a local group is named nixbld2" group)
            `andThen` assertEqual "above the count it is not in the way" (Right (freshSteps 1)) (installPlan passwordFile (passwordsFor 1) foreignTwo)
            `andThen` assertEqual "and is not removed" False (any isDrop (fromRight [] (installPlan passwordFile (passwordsFor 1) foreignTwo))),
    runTest "a domain controller is refused before anything is planned, in nova-nix's words" $
      let refusals = refusalsOf (installPlan passwordFile (passwordsFor 2) emptySurvey {svDomain = DomainController})
       in assertEqual "one" 1 (length refusals)
            `andThen` assertEqual "what it says" True (mentions "this machine is a domain controller" refusals)
            `andThen` assertEqual "its own accounts too" True (isLeft (installPlan passwordFile (passwordsFor 2) (installedSurvey [1, 2]) {svDomain = DomainController})),
    runTest "a directory that cannot have its entry is refused" $
      let missing = emptySurvey {svFaults = Map.fromList [(ProgramData, DirectoryMissing)]}
          link = emptySurvey {svFaults = Map.fromList [(WindowsTemp, NotADirectory)]}
       in assertEqual "a missing directory" True (mentions "the ProgramData folder does not exist" (refusalsOf (installPlan passwordFile (passwordsFor 1) missing)))
            `andThen` assertEqual "a link" True (mentions "the Windows temporary directory is a file or a link" (refusalsOf (installPlan passwordFile (passwordsFor 1) link))),
    runTest "a state directory that is missing or is a link is refused, as is a place the password file cannot go" $
      let refusalWith state = refusalsOf (installPlan passwordFile (passwordsFor 1) emptySurvey {svFile = state})
       in assertEqual "no state directory" True (mentions "/state does not exist" (refusalWith StateMissing))
            `andThen` assertEqual "a link for the state directory" True (mentions "/state is a file or a link" (refusalWith StateNotADirectory))
            `andThen` assertEqual "a directory where the file goes" True (mentions "a directory is at /state/build-account-passwords" (refusalWith (FileBlocked FileIsDirectory)))
            `andThen` assertEqual "a link where the file goes" True (mentions "a link is at /state/build-account-passwords" (refusalWith (FileBlocked FileIsLink)))
            `andThen` assertEqual "a file with several names" True (mentions "has more than one name" (refusalWith (FileBlocked FileHasSeveralNames)))
            `andThen` assertEqual "a file that cannot be opened" True (mentions "cannot be opened to read it and delete it (Windows error 5)" (refusalWith (FileBlocked (FileNotOpenable 5))))
            `andThen` assertEqual "a file that is not a password file" True (mentions "is not a password file nova-nix wrote (not accounts)" (refusalWith (FilePresent (Left "not accounts"))))
            `andThen` assertEqual "a password file is replaced" True (isRight (installPlan passwordFile (passwordsFor 1) emptySurvey {svFile = FilePresent (Right [])})),
    runTest "a state directory the install makes is no refusal, and one the install found and that has gone since is, as a link or a file in its place is whatever the install makes" $
      let refusalWith making state = refusalsOf (installPlan passwordFile (passwordsFor 1) emptySurvey {svFile = state, svMaking = making})
          makes = [MakesState, MakesStore, MakesRoot]
       in assertEqual "a missing state directory, made" [[], [], []] [refusalWith making StateMissing | making <- makes]
            `andThen` assertEqual "one that was there and has gone is refused, and is made by an install run again" True (mentions "/state does not exist, and the build accounts' passwords are kept in it; it was there when the install looked at the store, and an install run again makes it" (refusalWith MakesNone StateMissing))
            `andThen` assertEqual "a link or a file in its place, whatever is made" True (all (\making -> mentions "/state is a file or a link" (refusalWith making StateNotADirectory)) (MakesNone : makes))
            `andThen` assertEqual "the plan of an install that makes the state directory is a plan" True (all (\making -> isRight (installPlan passwordFile (passwordsFor 1) emptySurvey {svFile = StateMissing, svMaking = making})) makes),
    runTestM "no refusal of an install says to use the store once, whatever the store lacks and whatever is at the password file" $
      property $
        QC.forAll ((,,) <$> anySurveyGen <*> QC.elements [MakesNone, MakesState, MakesStore, MakesRoot] <*> QC.elements fileStates) $ \(survey, making, state) ->
          QC.counterexample "a refusal says to use the store once" (not (mentions "use the store once" (refusalsFor survey {svFile = state, svMaking = making}))),
    runTest "a store's directory the install makes is given the owner, list and label of a service's store after the groups and before the password file, and one it does not make is not" $
      let stepsFor making store = fromRight [] (installPlan passwordFile (passwordsFor 1) emptySurvey {svStore = store, svMaking = making})
          reset = ResetStoreDirectory storeDirectory
          written = ReplacePasswordFile passwordFile Nothing
          ordered making store = [step | step <- stepsFor making store, step `elem` [MakeGroup OrdinaryPool, reset, written]]
          absent = StoreAt storeDirectory Nothing
       in assertEqual "a store's directory it makes" [MakeGroup OrdinaryPool, reset, written] (ordered MakesStore absent)
            `andThen` assertEqual "a root it makes, and the store's directory in it" [MakeGroup OrdinaryPool, reset, written] (ordered MakesRoot absent)
            `andThen` assertEqual "a store's directory that is there, and not made" [MakeGroup OrdinaryPool, written] (ordered MakesNone absent)
            `andThen` assertEqual "a state directory made in a store's directory that is there" [MakeGroup OrdinaryPool, written] (ordered MakesState absent)
            `andThen` assertEqual "a store's directory that is there keeps the reset it has for an old layout" [MakeGroup OrdinaryPool, reset, written] (ordered MakesState (StoreAt storeDirectory (Just previousStore)))
            `andThen` assertEqual "a store's directory that is not known is not reset" [MakeGroup OrdinaryPool, written] (ordered MakesStore StoreUnplaced),
    runTest "an install that made a store's directory finds, when it is run again, nothing to make and nothing to reset" $
      let made = emptySurvey {svStore = StoreAt storeDirectory Nothing, svMaking = MakesStore, svFile = StateMissing}
          installPlanFor = installPlan passwordFile (passwordsFor 1)
          after = fmap (\steps -> (applySteps steps made) {svMaking = MakesNone, svFile = FileAbsent}) (installPlanFor made)
       in assertEqual "the first install resets the store's directory once" (Right [ResetStoreDirectory storeDirectory]) (storeResets <$> installPlanFor made)
            `andThen` assertEqual "the directory it gave" (Right (StoreAt storeDirectory (Just (storeDirectorySecurity [groupSid], True)))) (svStore <$> after)
            `andThen` assertEqual "the next install plans, and resets nothing" (Right (Right [])) (fmap (fmap storeResets . installPlanFor) after),
    runTest "every refusal is given at once, and nothing is planned" $
      let everything = withGroup (Group foreignSid "made by hand") (withAccounts [(1, Account foreignSid "someone's")] emptySurvey {svDomain = DomainController, svFaults = Map.fromList [(DriveRoot, DirectoryMissing)], svFile = StateMissing})
       in assertEqual "five" 5 (length (refusalsOf (installPlan passwordFile (passwordsFor 2) everything)))
            `andThen` assertEqual "no steps" True (isLeft (installPlan passwordFile (passwordsFor 2) everything)),
    runTestM "an install is refused exactly when an account it would make is another's" $
      property $
        QC.forAll ((,) <$> QC.choose (1, accountRange) <*> anySurveyGen) $ \(count, survey) ->
          let blocked = or [not (isOwnAccount occupant) | (number, occupant) <- Map.toList (psAccounts (poolSurvey OrdinaryPool survey)), number <= count]
           in isLeft (installPlan passwordFile (passwordsFor count) survey) QC.=== blocked,
    runTestM "an install again changes nothing but the passwords, which it gives back from the file" $
      property $
        QC.forAll ((,) <$> QC.choose (1, accountRange) <*> installedGen) $ \(count, survey) ->
          case installPlan passwordFile (passwordsFor count) survey of
            Left refusals -> QC.counterexample (show refusals) False
            Right steps ->
              let after = applySteps steps survey
               in installPlan passwordFile (passwordsFor count) after QC.=== Right (againSteps (passwordsFor count)),
    runTestM "an install again of both pools changes nothing but the passwords, which it gives back from the file, in each pool" $
      property $
        QC.forAll ((,,) <$> QC.choose (1, accountRange) <*> QC.choose (1, accountRange) <*> installedBothGen) $ \(ordinary, fixedOutput, survey) ->
          let passwords = passwordsForPools [(OrdinaryPool, ordinary), (FixedOutputPool, fixedOutput)]
           in case installPlan passwordFile passwords survey of
                Left refusals -> QC.counterexample (show refusals) False
                Right steps -> installPlan passwordFile passwords (applySteps steps survey) QC.=== Right (againSteps passwords),
    runTestM "an install and then an uninstall leaves the machine as it was, but for the accounts that were nova-nix's, which are gone" $
      property $
        QC.forAll ((,) <$> QC.choose (1, accountRange) <*> installedGen) $ \(count, survey) ->
          case installPlan passwordFile (passwordsFor count) survey of
            Left refusals -> QC.counterexample (show refusals) False
            Right steps ->
              let installed = applySteps steps survey
                  removed = afterUninstall (uninstalling installed) installed
               in removed
                    QC.=== withoutOurs
                      OrdinaryPool
                      survey
                        { svComLimits = Map.mapWithKey (withoutEntries [groupSid]) (svComLimits survey),
                          svFile = FileAbsent,
                          svStaged = Nothing,
                          svNetwork = Right emptyRule,
                          svService = Set.empty,
                          svServiceRights = 0
                        },
    runTestM "the undoing of an install on a machine with none of it leaves the machine as it was" $
      property $
        QC.forAll ((,) <$> QC.choose (1, accountRange) <*> foreignGen) $ \(count, survey) ->
          case installPlan passwordFile (passwordsFor count) survey of
            Left refusals -> QC.counterexample (show refusals) False
            Right steps ->
              let installed = applySteps steps survey
                  undone = foldl' (flip applyUndo) installed (undosOf Nothing steps)
               in undone QC.=== survey,
    runTestM "an install of both pools and then an uninstall leaves the machine as it was, but for the accounts that were nova-nix's, which are gone" $
      property $
        QC.forAll ((,,) <$> QC.choose (1, accountRange) <*> QC.choose (1, accountRange) <*> installedBothGen) $ \(ordinary, fixedOutput, survey) ->
          case installPlan passwordFile (passwordsForPools [(OrdinaryPool, ordinary), (FixedOutputPool, fixedOutput)]) survey of
            Left refusals -> QC.counterexample (show refusals) False
            Right steps ->
              let installed = applySteps steps survey
                  removed = afterUninstall (uninstalling installed) installed
               in removed
                    QC.=== withoutOurs
                      FixedOutputPool
                      ( withoutOurs
                          OrdinaryPool
                          survey
                            { svComLimits = Map.mapWithKey (withoutEntries [groupSid, fixedOutputGroupSid]) (svComLimits survey),
                              svFile = FileAbsent,
                              svStaged = Nothing,
                              svNetwork = Right emptyRule,
                              svService = Set.empty,
                              svServiceRights = 0
                            }
                      ),
    runTestM "the undoing of an install of both pools on a machine with none of it leaves the machine as it was" $
      property $
        QC.forAll ((,,) <$> QC.choose (1, accountRange) <*> QC.choose (1, accountRange) <*> foreignGen) $ \(ordinary, fixedOutput, survey) ->
          case installPlan passwordFile (passwordsForPools [(OrdinaryPool, ordinary), (FixedOutputPool, fixedOutput)]) survey of
            Left refusals -> QC.counterexample (show refusals) False
            Right steps ->
              let installed = applySteps steps survey
                  undone = foldl' (flip applyUndo) installed (undosFrom Map.empty steps)
               in undone QC.=== survey,
    runTest "an install gives the store's directory the owner, list and label of a service's store after the pools are made and before the password file is replaced, naming both groups, and leaves one that has them as it is" $
      let bothPools = [(OrdinaryPool, 1), (FixedOutputPool, 1)]
          plan = installPlan passwordFile (passwordsForPools bothPools)
          resets = fmap storeResets . plan
          installedBoth = installedBothSurvey [1] [1]
          beforeReplace extra steps = let (before, after) = splitAt (length steps - 2) steps in before <> extra <> after
          namedBy (found, _) = [sid | Just entries <- [dsDacl found], AllowEntry _ _ sid <- entries]
       in assertEqual "the store of an earlier install, with nixbld's entries alone" (Right (beforeReplace [ResetStoreDirectory storeDirectory] (freshStepsOf bothPools))) (plan (withStore (Just nixbldOnlyStore) emptySurvey))
            `andThen` assertEqual "a store whose owner, list and label are another's" (Right [ResetStoreDirectory storeDirectory]) (resets (withStore (Just previousStore) emptySurvey))
            `andThen` assertEqual "no directory" (Right (freshStepsOf bothPools)) (plan (withStore Nothing emptySurvey))
            `andThen` assertEqual "a run that is told no store" (Right (freshStepsOf bothPools)) (plan emptySurvey)
            `andThen` assertEqual "both groups' entries, the owner and the label, and no more" (Right []) (resets (withStore (Just bothGroupsStore) installedBoth))
            `andThen` assertEqual "nixbld's entries alone where both groups are there" (Right [ResetStoreDirectory storeDirectory]) (resets (withStore (Just nixbldOnlyStore) installedBoth))
            `andThen` assertEqual "no label" (Right [ResetStoreDirectory storeDirectory]) (resets (withStore (Just (fst bothGroupsStore, False)) installedBoth))
            `andThen` assertEqual "a pool whose group is not there yet" (Right [ResetStoreDirectory storeDirectory]) (resets (withStore (Just bothGroupsStore) emptySurvey))
            `andThen` assertEqual "the ordinary pool alone, whose entry the store has" (Right []) (fmap storeResets (installPlan passwordFile (passwordsFor 1) (withStore (Just nixbldOnlyStore) (installedSurvey [1]))))
            `andThen` assertEqual "the owner is Administrators" (Just administratorsSid) (dsOwner (fst bothGroupsStore))
            `andThen` assertEqual "the list names each group once" [groupSid, fixedOutputGroupSid] (filter (`elem` [groupSid, fixedOutputGroupSid]) (namedBy bothGroupsStore))
            `andThen` assertEqual "the list of the earlier store names nixbld and not nixfod" ([groupSid], []) (let named = namedBy nixbldOnlyStore in (filter (== groupSid) named, filter (== fixedOutputGroupSid) named)),
    runTest "an install makes the system configuration folder where it is not there, before anything else, and gives a folder that is there and is as it should be kept the list it lacks, never touching the file" $
      let plan = installPlan passwordFile (passwordsFor 1)
       in assertEqual "no folder" (Right (freshWithConfig [MakeConfigFolder configFolder])) (plan (withConfig ConfigAbsent ConfigAbsent))
            `andThen` assertEqual "a folder SYSTEM and Administrators alone can change, and no file" (Right (freshWithConfig [ProtectConfigFolder configFolder])) (plan (withConfig plainFolder ConfigAbsent))
            `andThen` assertEqual "the file in it is not given a list" (Right (freshWithConfig [ProtectConfigFolder configFolder])) (plan (withConfig plainFolder (handMadeFile localSystemSid)))
            `andThen` assertEqual "a file an administrator owns is kept as it is" (Right (freshWithConfig [])) (plan (withConfig exactFolder administratorFile))
            `andThen` assertEqual "a folder an administrator owns, with the list of the one an install makes, is kept and given the owner an install makes" (Right (freshWithConfig [ProtectConfigFolder configFolder])) (plan (withConfig administratorFolder ConfigAbsent))
            `andThen` assertEqual "a folder and a file that are as they should be need nothing" (Right (freshWithConfig [])) (plan (withConfig exactFolder exactFile))
            `andThen` assertEqual "a folder that is as it should be, and no file" (Right (freshWithConfig [])) (plan (withConfig exactFolder ConfigAbsent))
            `andThen` assertEqual "where the install is not told a folder, nothing" (Right (freshWithConfig [])) (plan emptySurvey)
            `andThen` assertEqual "the steps of the folder are the plan's apart from the accounts'" (Plan Map.empty [MakeConfigFolder configFolder] (freshSteps 1)) (splitPlan Map.empty (freshWithConfig [MakeConfigFolder configFolder]))
            `andThen` assertEqual "none where there are none" (Plan Map.empty [] (freshSteps 1)) (splitPlan Map.empty (freshSteps 1)),
    runTest "an install refuses a system configuration it cannot make the machine's, before it changes anything, and says to replace what it refuses, never to repair it" $
      let stranger = sidTextOf foreignSidNumber
          owned :: Text
          owned = ", not to SYSTEM, Administrators, TrustedInstaller or a member of Administrators"
          owners :: Text
          owners = ", not to SYSTEM, Administrators, TrustedInstaller or a member of Administrators"
          otherAdministrator = sidOf 12
          neighbourBy admins owner = foundBy admins (DirSecurity (Just administratorsSid) (Just [AllowEntry 0x3 0x1F01FF administratorsSid])) 1 [(configFolder </> "included.conf", owner)]
          neighbour = neighbourBy []
          several = foundWith (DirSecurity (Just administratorsSid) (Just [AllowEntry 0x0 0x1F01FF administratorsSid])) 2 []
          granting rights = foundBy [foreignSid] (DirSecurity (Just foreignSid) (Just (inheritedEntries <> [AllowEntry 0x0 rights ownerRightsSid]))) 1 []
          ownerChanges = foundBy [foreignSid] (DirSecurity (Just foreignSid) (Just (inheritedEntries <> [AllowEntry 0x0 0x2 foreignSid]))) 1 []
          anotherChanges = foundBy [foreignSid, otherAdministrator] (DirSecurity (Just foreignSid) (Just (inheritedEntries <> [AllowEntry 0x0 0x2 otherAdministrator]))) 1 []
          strangerChanges = foundBy [foreignSid] (DirSecurity (Just foreignSid) (Just (inheritedEntries <> [AllowEntry 0x0 0x2 otherAdministrator]))) 1 []
          refused = refusalsFor . uncurry withConfig
          never wording = assertEqual ("no advice to " <> wording) False . mentions wording
       in assertEqual "a link or a file where the folder goes" ["/programdata/nix is a file or a link and no folder, and the system configuration is kept in it; a link is not followed, so remove it and run install again"] (refusalsFor (withConfig ConfigBlocked ConfigAbsent))
            `andThen` assertEqual "a link or a folder where the file goes" [T.pack configFile <> " is a link or a folder and no file, and it is the system configuration; a link is not followed, so remove it and run install again"] (refusalsFor (withConfig exactFolder ConfigBlocked))
            `andThen` assertEqual "a file another account owns, which the lookup found to be no administrator" True (mentions (T.pack configFile <> " belongs to " <> stranger <> owners) (refused (exactFolder, handMadeFile foreignSid)))
            `andThen` assertEqual "and it is replaced" True (mentions "replace it: read it, delete it, and write the settings in a new file as an administrator" (refused (exactFolder, handMadeFile foreignSid)))
            `andThen` assertEqual "a file the installing account owns, where the lookup found it to be no administrator" 1 (length (refused (exactFolder, handMadeFile installerSid)))
            `andThen` assertEqual "and where it found it to be one" [] (refused (exactFolder, administratorFile))
            `andThen` assertEqual "an entry for OWNER RIGHTS does not make another account's file one an install keeps" True (mentions (T.pack configFile <> " belongs to " <> stranger <> owners) (refused (exactFolder, inheritedFile foreignSid)))
            `andThen` assertEqual "an entry for OWNER RIGHTS that grants a right to change the file is its owner's, which an administrator may be" [] (refused (exactFolder, granting 0x2))
            `andThen` assertEqual "an entry that lets its owner, an administrator, change the file" [] (refused (exactFolder, ownerChanges))
            `andThen` assertEqual "an entry that lets another account change the file, which the lookup found to be an administrator" [] (refused (exactFolder, anotherChanges))
            `andThen` assertEqual "and one that lets an account change it which the lookup did not find to be one" True (mentions ("lets " <> sidTextOf 12 <> " change it") (refused (exactFolder, strangerChanges)))
            `andThen` assertEqual "a file SYSTEM owns that Users may change" True (mentions "lets S-1-5-32-545 change it" (refused (exactFolder, writableFile)))
            `andThen` assertEqual "a file with more than one name" True (mentions "has 2 names" (refused (exactFolder, several)))
            `andThen` assertEqual "a folder another account owns, though its file is not there" True (mentions ("/programdata/nix belongs to " <> stranger <> owners) (refused (handMadeFolder foreignSid, ConfigAbsent)))
            `andThen` assertEqual "a folder the installing account owns, where the lookup found it to be no administrator" 1 (length (refused (handMadeFolder installerSid, ConfigAbsent)))
            `andThen` assertEqual "and an entry an administrator owns, in a folder as an install leaves it" [] (refused (foundBy [foreignSid] (DirSecurity (Just administratorsSid) (dsDacl systemConfigFolderSecurity)) 1 [(configFolder </> "included.conf", Just foreignSid)], ConfigAbsent))
            `andThen` assertEqual "a folder in which Users may create entries, as ProgramData lets them in one made there" True (mentions "lets S-1-5-32-545 change it" (refused (handMadeFolder administratorsSid, ConfigAbsent)))
            `andThen` assertEqual "a folder with an entry that gives Users a right to change a file made in it" True (mentions "lets S-1-5-32-545 change it" (refused (inheritOnlyChange, ConfigAbsent)))
            `andThen` assertEqual "and it is moved away, not given a list" True (mentions "move the folder away, make it again (nova-nix daemon install makes %ProgramData%\\nix), and write nix.conf anew in it or copy the settings into a new file there; a file moved in keeps the owner and access list it had" (refused (handMadeFolder administratorsSid, ConfigAbsent)))
            `andThen` assertEqual "a folder holding an entry another account owns" True (mentions (T.pack (configFolder </> "included.conf") <> " belongs to " <> stranger <> owned) (refused (neighbour (Just foreignSid), ConfigAbsent)))
            `andThen` assertEqual "an entry whose owner could not be read" True (mentions (T.pack (configFolder </> "included.conf") <> ", whose owner could not be read,") (refused (neighbour Nothing, ConfigAbsent)))
            `andThen` assertEqual "an entry the installing account owns, where the lookup found it to be an administrator, is accepted" [] (refused (neighbourBy [installerSid] (Just installerSid), ConfigAbsent))
            `andThen` assertEqual "and where it found it to be no administrator, it is refused as any other account's is" True (mentions (T.pack (configFolder </> "included.conf") <> " belongs to " <> sidTextOf installerSidNumber <> owned) (refused (neighbour (Just installerSid), ConfigAbsent)))
            `andThen` assertEqual "a file SYSTEM or Administrators own and only they can change is kept" [] (refused (exactFolder, handMadeFile localSystemSid))
            `andThen` never "make Administrators its owner" (concatMap refused [(handMadeFolder foreignSid, handMadeFile foreignSid), (exactFolder, handMadeFile foreignSid)])
            `andThen` never "fix its owner and access list" (concatMap refused [(handMadeFolder foreignSid, handMadeFile foreignSid), (exactFolder, handMadeFile foreignSid)])
            `andThen` assertEqual "the other refusals stand beside" 2 (length (refusalsFor (withConfig exactFolder (handMadeFile foreignSid)) {svDomain = DomainController})),
    runTestM "an install leaves the system folder as an install gives it and the file as it was, which a second install leaves as it is, whatever the machine had" $
      property $
        QC.forAll configGen $ \survey ->
          case installPlan passwordFile (passwordsFor 1) survey of
            Left refusals -> QC.counterexample (show refusals) False
            Right steps ->
              let installed = applySteps steps survey
                  file = case svConfig survey of
                    ConfigAt _ _ existing _ -> existing
                    ConfigUnplaced -> ConfigAbsent
               in QC.conjoin
                    [ QC.counterexample "the folder is not given, or the file is changed" (svConfig installed QC.=== ConfigAt configFolder exactFolder file []),
                      QC.counterexample "a second install changes it again" (filter isConfigStep (fromRight [] (installPlan passwordFile (passwordsFor 1) installed)) QC.=== [])
                    ],
    runTest "the system configuration folder an install made is kept, empty and protected, by the undo of a later failure, and said to be, and a folder it only gave its list has the list it had put back" $
      let (failed, failedTrace) = runWith Nothing (failingAt (MakeGroup OrdinaryPool) Unchanged) (const False) (freshWithConfig [MakeConfigFolder configFolder])
          (restored, restoredTrace) = runWith Nothing (failingAt (MakeGroup OrdinaryPool) Unchanged) (const False) (freshWithConfig [ProtectConfigFolder configFolder])
          (broken, brokenTrace) = runConfigWith (failingAt (ProtectConfigFolder configFolder) Unchanged) (const False) [ProtectConfigFolder configFolder]
          (brokenAfter, _) = runConfigWith (failingAt (ProtectConfigFolder configFolder) Unchanged) (const False) [MakeConfigFolder configFolder, ProtectConfigFolder configFolder]
          (stuck, _) = runConfigWith (failingAt (MakeConfigFolder configFolder) Unchanged) (== restoring) [ProtectConfigFolder configFolder, MakeConfigFolder configFolder]
          restoring = RestoreConfigFolder configFolder oldFolderSecurity
          kept = "the folder /programdata/nix, which this install made, was kept, empty and protected, so that no other account can make it"
       in assertEqual "a folder it made" (Left ("making the group nixbld: it broke; the changes made to the build accounts were undone except that " <> kept)) failed
            `andThen` assertEqual "is never removed" [stepped (MakeConfigFolder configFolder), stepped (stageStep 1), stepped (MakeGroup OrdinaryPool), acted (DeleteStagedFile passwordFile stagedIdentity)] failedTrace
            `andThen` assertEqual "a list it gave is put back, and nothing is left" (Left "making the group nixbld: it broke; the changes made to the build accounts were undone") restored
            `andThen` assertEqual "after the staged file" [stepped (ProtectConfigFolder configFolder), stepped (stageStep 1), stepped (MakeGroup OrdinaryPool), acted (DeleteStagedFile passwordFile stagedIdentity), acted restoring] restoredTrace
            `andThen` assertEqual "a folder whose list was not written has nothing to put back, and the failure says the configuration was undone" (Left "giving the system configuration folder /programdata/nix its owner and access list: it broke; the changes made to the system configuration folder were undone") broken
            `andThen` assertEqual "the steps taken" [stepped (ProtectConfigFolder configFolder)] brokenTrace
            `andThen` assertEqual "a folder made by the step before it is kept, and the failure says the configuration folder, not the accounts" (Left ("giving the system configuration folder /programdata/nix its owner and access list: it broke; the changes made to the system configuration folder were undone except that " <> kept)) brokenAfter
            `andThen` assertEqual "what could not be put back is said" (Left "making the system configuration folder /programdata/nix: it broke; the changes made to the system configuration folder were undone except that putting back the owner and access list the system configuration folder /programdata/nix had: it broke") stuck
            `andThen` assertEqual "a step that did nothing needs nothing undone" [] (undoStep Nothing Unchanged (MakeConfigFolder configFolder) <> undoStep Nothing Unchanged (ProtectConfigFolder configFolder))
            `andThen` assertEqual "a folder that was made is kept, and no action removes it" [Irreversible (T.pack ("the folder " <> configFolder <> ", which this install made, was kept, empty and protected, so that no other account can make it"))] (undoStep Nothing ConfigMade (MakeConfigFolder configFolder))
            `andThen` assertEqual "a list that was given is put back, by the descriptor read before" [Reverse restoring] (undoStep Nothing (ConfigProtected oldFolderSecurity) (ProtectConfigFolder configFolder)),
    runTestM "the undoing of an install on a machine with a system configuration leaves the folder as it was, but for a folder the install made, which is kept protected" $
      property $
        QC.forAll configGen $ \survey ->
          case installPlan passwordFile (passwordsFor 1) survey of
            Left refusals -> QC.counterexample (show refusals) False
            Right steps ->
              let installed = applySteps steps survey
                  undone = foldl' (flip applyUndo) installed (undosOf Nothing steps)
               in undone QC.=== keepingMadeFolder survey,
    runTest "an install refuses an entry of the system configuration it could not open, and what the service would refuse above the folder or where NIX_CONF_DIR puts the file, once each" $
      let serving reasons = emptySurvey {svConfig = ConfigAt configFolder exactFolder ConfigAbsent reasons}
          unopened folder file = refusalsFor (withConfig folder file)
       in assertEqual "a file that is held open" [T.pack configFile <> " is held open by another process that does not share it, so it cannot be checked; close what holds it open, and run install again"] (unopened exactFolder (ConfigUnopened HeldOpen))
            `andThen` assertEqual "a folder that is held open" [T.pack configFolder <> " is held open by another process that does not share it, so it cannot be checked; close what holds it open, and run install again"] (unopened (ConfigUnopened HeldOpen) ConfigAbsent)
            `andThen` assertEqual "a folder it may not open is moved away" True (mentions "as access to it is denied, so it cannot be checked; move the folder away" (unopened (ConfigUnopened AccessDenied) ConfigAbsent))
            `andThen` assertEqual "a folder that is not opened is not given steps" [] (filter isConfigStep (fromRight [] (installPlan passwordFile (passwordsFor 1) (withConfig (ConfigUnopened HeldOpen) ConfigAbsent))))
            `andThen` assertEqual "a reason the service would refuse a folder above" ["C:\\ProgramData belongs to S-1-5-32-545, so it is refused"] (refusalsFor (serving ["C:\\ProgramData belongs to S-1-5-32-545, so it is refused"]))
            `andThen` assertEqual "a reason given twice is said once" 1 (length (refusalsFor (serving ["the same", "the same"])))
            `andThen` assertEqual "none are none" [] (refusalsFor (serving [])),
    runTest "an uninstall removes the file, hands the store back, and removes the entries, the accounts that are nova-nix's, the network rule and every right of the group, and then the group, each by the SID the survey found, in that order" $
      assertEqual "all of it" (Right (revoked (uninstallNamed [DeletePasswordFile storedPasswordFile] (map (RemoveDeny OrdinaryPool groupSid) allDenyTargets <> map (RemoveComDeny OrdinaryPool groupSid) allComLimits <> [DeleteAccount (ordinarySlot 1) (accountSid 1), DeleteAccount (ordinarySlot 2) (accountSid 2), networkRemoval, RevokeAllRights OrdinaryPool groupSid]) [OrdinaryPool]))) (uninstalling (installedSurvey [1, 2]))
        `andThen` assertEqual "a machine with none of it, whose store is handed back" (Right (uninstallNamed [] [] [])) (uninstalling emptySurvey)
        `andThen` assertEqual "no store is named, so no file and no hand back, and the group is kept" (Right (revoked (uninstallKept (poolRemovals OrdinaryPool [1]) [OrdinaryPool]))) (uninstallPlan (installedSurvey [1]))
        `andThen` assertEqual "a directory in the file's place is no file of ours" (Right (uninstallNamed [] [RevokeAllRights OrdinaryPool groupSid] [OrdinaryPool])) (uninstalling ((withGroup ownGroup emptySurvey) {svFile = FileBlocked FileIsDirectory}))
        `andThen` assertEqual "a link in its place is removed as itself" (Right (uninstallNamed [DeletePasswordFile storedPasswordFile] [RevokeAllRights OrdinaryPool groupSid] [OrdinaryPool])) (uninstalling ((withGroup ownGroup emptySurvey) {svFile = FileBlocked FileIsLink}))
        `andThen` assertEqual "a file that cannot be opened is tried" (Right (uninstallNamed [DeletePasswordFile storedPasswordFile] [RevokeAllRights OrdinaryPool groupSid] [OrdinaryPool])) (uninstalling ((withGroup ownGroup emptySurvey) {svFile = FileBlocked (FileNotOpenable 5)}))
        `andThen` assertEqual "the rights are all of the group's, whichever of ours it holds, since a right of another's would be left on a deleted SID" (Right (uninstallNamed [] [RevokeAllRights OrdinaryPool groupSid] [OrdinaryPool])) (uninstalling (withRights [BatchLogon] (withGroup ownGroup emptySurvey)))
        `andThen` assertEqual "even where it holds none of ours" (Right (uninstallNamed [] [RevokeAllRights OrdinaryPool groupSid] [OrdinaryPool])) (uninstalling (withGroup ownGroup emptySurvey)),
    runTest "an uninstall of both pools removes the file, hands the store back for both groups, then removes each pool's entries, COM entries, accounts and rights, the ordinary pool's first, and deletes both groups, each by the SID the survey found" $
      assertEqual "both" (Right (uninstallOf [(OrdinaryPool, [1, 2]), (FixedOutputPool, [1])])) (uninstalling (installedBothSurvey [1, 2] [1]))
        `andThen` assertEqual "where only the fixed-output pool is installed" (Right (uninstallOf [(FixedOutputPool, [1])])) (uninstalling (installedPools [(FixedOutputPool, [1])]))
        `andThen` assertEqual "a pool's group that is not nova-nix's is left, and the other pool is removed" (Right (uninstallOf [(OrdinaryPool, [])])) (uninstalling (onPool FixedOutputPool (\surveyed -> surveyed {psGroup = Group foreignSid "made by hand"}) (installedPools [(OrdinaryPool, [])])))
        `andThen` assertEqual "an uninstall on a domain controller removes the password file, takes nothing of either pool, and hands the store back for no group" (Right (uninstallNamed [DeletePasswordFile storedPasswordFile] [] [])) (uninstalling (installedBothSurvey [1] [1]) {svDomain = DomainController})
        `andThen` assertEqual "and does nothing where no store is named" (Right (uninstallKept [] [])) (uninstallPlan (installedBothSurvey [1] [1]) {svDomain = DomainController}),
    runTest "an uninstall hands the store's directory back after the file, where it has exactly what an install gives it for the groups that are nova-nix's, with or without the entry of the builds' containers' capability, and hands the store back, taking those groups' entries off its nodes, before any pool's removal" $
      let bothGroups = [groupSid, fixedOutputGroupSid]
          both = installedBothSurvey [1] [1]
          removals = poolRemovals OrdinaryPool [1] <> poolRemovals FixedOutputPool [1]
          handingBack first groups = Right (Uninstall serviceRevoked removals (GroupsDeleted (StoreHandBack storeDirectory [DeletePasswordFile storedPasswordFile] first groups ())))
          bothHandedBack first = handingBack first [(OrdinaryPool, groupSid), (FixedOutputPool, fixedOutputGroupSid)]
          directoryAs found = uninstallPlan (withStore found both)
          withoutCapability (DirSecurity owner dacl) = DirSecurity owner (filter (not . capabilityEntry) <$> dacl)
          capabilityEntry entry = case entry of
            AllowEntry _ _ sid -> sid == storeCapability
            _ -> False
       in assertEqual "both groups' entries, the owner and the label" (bothHandedBack [HandBackStoreDirectory storeDirectory bothGroups]) (directoryAs (Just bothGroupsStore))
            `andThen` assertEqual "those without the capability's entry, as a store handed over without that grant has them" (bothHandedBack [HandBackStoreDirectory storeDirectory bothGroups]) (directoryAs (Just (withoutCapability (fst bothGroupsStore), True)))
            `andThen` assertEqual "the capability's entry is there to take" True (withoutCapability (fst bothGroupsStore) /= fst bothGroupsStore)
            `andThen` assertEqual "the ordinary pool alone, whose entry the store has" (Right (Uninstall serviceRevoked (poolRemovals OrdinaryPool [1]) (GroupsDeleted (StoreHandBack storeDirectory [DeletePasswordFile storedPasswordFile] [HandBackStoreDirectory storeDirectory [groupSid]] [(OrdinaryPool, groupSid)] ())))) (uninstallPlan (withStore (Just nixbldOnlyStore) (installedPools [(OrdinaryPool, [1])])))
            `andThen` assertEqual "nixbld's entries alone where both groups are there: the directory is left to the walk, which takes both groups' entries off" (bothHandedBack []) (directoryAs (Just nixbldOnlyStore))
            `andThen` assertEqual "no label" (bothHandedBack []) (directoryAs (Just (fst bothGroupsStore, False)))
            `andThen` assertEqual "a store whose owner, list and label are another's" (bothHandedBack []) (directoryAs (Just previousStore))
            `andThen` assertEqual "the directory of a store that names no group" (bothHandedBack []) (directoryAs (Just (storeDirectorySecurity [], False)))
            `andThen` assertEqual "a directory that is not there or cannot be read is refused, and plans nothing" True (isLeft (directoryAs Nothing))
            `andThen` assertEqual "a group that is not nova-nix's has no entry of ours" (Right (uninstallNamed [] [] [])) (uninstallPlan (withStore (Just bothGroupsStore) (onPool OrdinaryPool (\surveyed -> surveyed {psGroup = Group foreignSid "made by hand"}) emptySurvey)))
            `andThen` assertEqual "a domain controller's store is handed back for no group, after its files" (Right (uninstallNamed [DeletePasswordFile storedPasswordFile] [] [])) (uninstallPlan (withStore (Just bothGroupsStore) both) {svDomain = DomainController}),
    runTest "an uninstall keeps a group, with none of its accounts, rights or entries, where no store is named, and deletes it wherever a store is named, whatever its directory holds" $
      let both = installedBothSurvey [1, 2] [1]
          listed entries = withStore (Just (DirSecurity (Just administratorsSid) (Just entries), True)) both
          bothDeleted = Right (uninstallOf [(OrdinaryPool, [1, 2]), (FixedOutputPool, [1])])
       in assertEqual "no store is named, so both groups are kept, with nothing of theirs left, and no store is handed back" (Right (revoked (uninstallKept (poolRemovals OrdinaryPool [1, 2] <> poolRemovals FixedOutputPool [1]) allPools))) (uninstallPlan both)
            `andThen` assertEqual "a group that has no account is kept as well" (Right (uninstallKept [RevokeAllRights OrdinaryPool groupSid] [OrdinaryPool])) (uninstallPlan (withGroup ownGroup emptySurvey))
            `andThen` assertEqual "a group that is not nova-nix's is neither deleted nor kept" (Right (uninstallKept [] [])) (uninstallPlan (withGroup (Group foreignSid "made by hand") emptySurvey))
            `andThen` assertEqual "a domain controller's is not touched where no store is named" (Right (uninstallKept [] [])) (uninstallPlan both {svDomain = DomainController})
            `andThen` assertEqual "an entry that allows nixbld, and is inherit-only" bothDeleted (uninstallPlan (listed [AllowEntry 0xB 0x2 groupSid]))
            `andThen` assertEqual "a compound entry for nixfod" bothDeleted (uninstallPlan (listed [SpecialAllowEntry 0x4 0x0 0x2 fixedOutputGroupSid Nothing]))
            `andThen` assertEqual "an entry that denies nixbld, which the hand back of the store refuses before it changes a node" bothDeleted (uninstallPlan (listed [OtherEntry 0x0 groupSid]))
            `andThen` assertEqual "an entry nova-nix cannot read, which it refuses as well" bothDeleted (uninstallPlan (listed [UnknownEntry 0x11 0]))
            `andThen` assertEqual "entries of other accounts only" bothDeleted (uninstallPlan (listed [AllowEntry 0x0 0x1F01FF administratorsSid, OtherEntry 0x0 foreignSid]))
            `andThen` assertEqual "no entry" bothDeleted (uninstallPlan (listed []))
            `andThen` assertEqual "no list" bothDeleted (uninstallPlan (withStore (Just (DirSecurity (Just administratorsSid) Nothing, True)) both))
            `andThen` assertEqual "a group that is not nova-nix's is neither kept nor deleted for an entry that names its SID" (Right (uninstallNamed [] [] [])) (uninstallPlan (withStore (Just nixbldOnlyStore) (withGroup (Group groupSid "made by hand") emptySurvey))),
    runTest "what an uninstall says of a group it keeps is the group and why, with the command that takes the entries off and removes it, after what else it passed over" $
      let performed = Identity . const (Right ())
          said = runIdentity (runUninstall performed (const (Identity (Right 0))) (uninstallKept [] allPools))
          reason = "it holds no descriptor"
          lookingIn = LeaveComLimit OrdinaryPool LaunchLimit reason
          withLeftLimit = runIdentity (runUninstall (\change -> Identity (if change == Take lookingIn then Left "in use" else Right ())) (const (Identity (Right 0))) (uninstallKept [lookingIn] [OrdinaryPool]))
       in assertEqual "a group each, in the order of the pools" (Right (AccountsRemoval 0 0 ["keeping the group nixbld: " <> groupKeptReason, "keeping the group nixfod: " <> groupKeptReason])) said
            `andThen` assertEqual "after a COM limit it could not look in" (Right (AccountsRemoval 0 0 ["looking in MachineLaunchRestriction for the entry that denies the group nixbld: in use", "keeping the group nixbld: " <> groupKeptReason])) withLeftLimit
            `andThen` assertEqual "no store is named" True (T.isInfixOf "no store is named, so the store's directory and the paths registered in it may still have entries for the group" groupKeptReason)
            `andThen` assertEqual "the command that names the store" True (T.isInfixOf "nova-nix daemon uninstall --store DIR hands the store back, takes those entries off, and removes the group" groupKeptReason),
    runTest "an uninstall carries its parts out in order: the files, the store, the pools, and the groups last, and a failure stops it where it is, with the hand back's failure naming the store, and a file that cannot be removed stops it before the store is touched" $
      let plan = uninstallNamed [DeletePasswordFile storedPasswordFile] (poolRemovals OrdinaryPool [1, 2]) [OrdinaryPool]
          traced failing = traceUninstall failing Nothing plan
          fileLeft action = case action of DeletePasswordFile {} -> Just "in use"; _ -> Nothing
          accountLeft action = case action of DeleteAccount slot _ | slot == ordinarySlot 1 -> Just "in use"; _ -> Nothing
          (afterHandBack, handBackTrace) = traceUninstall (const Nothing) (Just "access is denied") plan
          (afterFile, fileTrace) = traced fileLeft
          deleted trace = [sid | Deleted _ sid <- trace]
          fileFailure = "removing the password file " <> T.pack storedPasswordFile <> ": in use; the file is left in place, so close whatever holds it, or remove it, and run the uninstall again"
       in assertEqual "in order, the hand back after the file and before the pools, the group after the rest" (Right (AccountsRemoval 2 3 []), [Performed (DeletePasswordFile storedPasswordFile)] <> [HandedBack [groupSid]] <> map Performed (poolRemovals OrdinaryPool [1, 2]) <> [Deleted OrdinaryPool groupSid]) (traced (const Nothing))
            `andThen` assertEqual "a file that cannot be removed stops the run, and says which and what to do" (Left (UninstallStop HandBackNotBegun fileFailure)) afterFile
            `andThen` assertEqual "and nothing else is done: no hand back, no pool, no group" [Performed (DeletePasswordFile storedPasswordFile)] fileTrace
            `andThen` assertEqual "a hand back that fails says which store, and nothing of a pool or a group is taken" (Left (UninstallStop HandBackBegun ("handing back the store " <> T.pack storeDirectory <> ": access is denied")), [Performed (DeletePasswordFile storedPasswordFile), HandedBack [groupSid]]) (afterHandBack, handBackTrace)
            `andThen` assertEqual "an account that cannot be removed stops the run before the group is deleted, after the hand back began" (True, True) (either (Just . stopStage) (const Nothing) (fst (traced accountLeft)) == Just HandBackBegun, null (deleted (snd (traced accountLeft))))
            `andThen` assertEqual "the group is the last thing done" (Just (Deleted OrdinaryPool groupSid)) (listToMaybe (reverse (snd (traced (const Nothing))))),
    runTest "a staged file that cannot be removed stops an uninstall before the store is handed back, as the password file does, and a staged link or directory, which holds no password, is passed over and said" $
      let files = [DeleteStagedFile storedPasswordFile stagedIdentity, DeleteStagedEntry storedPasswordFile, DeletePasswordFile storedPasswordFile]
          plan = uninstallNamed files (poolRemovals OrdinaryPool [1]) [OrdinaryPool]
          failingOn broken action = if action == broken then Just "in use" else Nothing
          stopped broken = traceUninstall (failingOn broken) Nothing plan
          isFile (Performed action) = action `elem` files
          isFile _ = False
          untouched = all isFile
          fileAfterEntry = "removing the password file " <> T.pack storedPasswordFile <> ": in use; the file is left in place, so close whatever holds it, or remove it, and run the uninstall again"
          stagedFileFailure = "removing the new password file staged beside " <> T.pack storedPasswordFile <> ": in use; the file is left in place, so close whatever holds it, or remove it, and run the uninstall again"
          entryNote = "removing the link or directory at " <> T.pack (storedPasswordFile <> ".new") <> ", the name of the new password file staged beside " <> T.pack storedPasswordFile <> ": in use; it holds no password and is left in place, so remove it yourself"
          (entryResult, entryTrace) = stopped (DeleteStagedEntry storedPasswordFile)
       in assertEqual "a new password file" (Left (UninstallStop HandBackNotBegun stagedFileFailure), [Performed (DeleteStagedFile storedPasswordFile stagedIdentity)]) (stopped (DeleteStagedFile storedPasswordFile stagedIdentity))
            `andThen` assertEqual "the password file, after the staged entry" (Left (UninstallStop HandBackNotBegun fileAfterEntry), map Performed files) (stopped (DeletePasswordFile storedPasswordFile))
            `andThen` assertEqual "whichever file stops the run, nothing of the store, a pool or a group was done" True (all (untouched . snd . stopped) [DeleteStagedFile storedPasswordFile stagedIdentity, DeletePasswordFile storedPasswordFile])
            `andThen` assertEqual "an entry at its name is said, and the run goes on" (Right [entryNote]) (either (Left . stopCause) (Right . passedOverAccounts) entryResult)
            `andThen` assertEqual "and does everything else: the file, the hand back, the pool and the group" (map Performed files <> [HandedBack [groupSid]] <> map Performed (poolRemovals OrdinaryPool [1]) <> [Deleted OrdinaryPool groupSid]) entryTrace,
    runTest "the preview of a hand back is made of the store an uninstall names, and of no other: an uninstall that names none is as it was, and a preview that fails fails the uninstall" $
      let plan = uninstallNamed [DeletePasswordFile storedPasswordFile] [] [OrdinaryPool, FixedOutputPool]
          previewedGroups = previewing (Just . map droppedSid . handBackDropped) plan
       in assertEqual "what the preview holds is the preview's" (Just (Just [groupSid, fixedOutputGroupSid])) (fmap (fmap handBackPreview . storeOf) previewedGroups)
            `andThen` assertEqual "an uninstall that names no store has none to preview" (Just (uninstallKept [] [OrdinaryPool])) (previewing (const Nothing :: StoreHandBack () -> Maybe ()) (uninstallKept [] [OrdinaryPool]))
            `andThen` assertEqual "a preview that fails" Nothing (previewing (const (Nothing :: Maybe ())) plan)
            `andThen` assertEqual "the store's directory of an uninstall that names one" (Just storeDirectory) (uninstallStoreDirectory plan)
            `andThen` assertEqual "and of one that names none" Nothing (uninstallStoreDirectory (uninstallKept [] []))
            `andThen` assertEqual "a preview is made once, of the one store" 1 (length (execState (previewing (\store -> modify' (store :)) plan) [])),
    runTestM "an uninstall deletes a group wherever a store is named and keeps it where none is, takes every account, right and entry of the pool either way, removes the files and then hands the store back before anything of a pool goes, and leaves no allow entry of a deleted group in the store's directory" $
      property $
        QC.forAll ((,) <$> storeDirectoryGen <*> QC.sublistOf allPools) $ \(store, pools) ->
          let survey = (installedPools [(pool, [1, 2]) | pool <- pools]) {svStore = store}
              isNamed = store /= StoreUnplaced
           in case uninstallPlan survey of
                Left reason -> QC.counterexample ("refused: " <> T.unpack reason) False
                Right plan ->
                  let (outcome, after, events) = modelUninstall plan survey
                      settled pool =
                        let surveyed = poolSurvey pool after
                         in QC.counterexample ("the pool " <> show pool <> " is left as " <> show surveyed) $
                              (psGroup surveyed == ownGroupOf pool) QC.=== not isNamed
                                QC..&&. (Map.null (psAccounts surveyed) && Set.null (psRights surveyed) && Map.null (psDenied surveyed)) QC.=== True
                      indexed = zip [0 :: Int ..] events
                      handBacks = [index | (index, HandedBack _) <- indexed]
                      fileRemovals = [index | (index, Performed action) <- indexed, isFileRemoval action]
                      directoryHandBacks = [index | (index, Performed action) <- indexed, isDirectoryHandBack action]
                      serviceRights = [index | (index, Performed RevokeServiceRights) <- indexed]
                      ofPools = [index | (index, Performed action) <- indexed, not (isFileRemoval action), not (isDirectoryHandBack action), action /= RevokeServiceRights]
                      deletions = [(index, sid) | (index, Deleted _ sid) <- indexed]
                      deleted = [groupSidOf pool | pool <- pools]
                      allowedAfter = case svStore after of
                        StoreAt _ (Just (found, _)) -> [sid | entry <- fromMaybe [] (dsDacl found), sid <- allowedSid entry, sid `elem` deleted]
                        _ -> []
                   in QC.counterexample (show plan) $
                        QC.counterexample ("the run failed: " <> show outcome) (isRight outcome)
                          QC..&&. QC.conjoin (map settled pools)
                          QC..&&. QC.counterexample "a file removed after the store was handed back" (all (\handBack -> all (< handBack) fileRemovals) handBacks)
                          QC..&&. QC.counterexample "the store's directory is handed back before a file is removed, or after the walk of the store" (all (\directory -> all (< directory) fileRemovals && all (directory <) handBacks) directoryHandBacks)
                          QC..&&. QC.counterexample "something of a pool before the store was handed back" (all (\handBack -> all (> handBack) ofPools) handBacks)
                          QC..&&. QC.counterexample "the service's rights are taken once, after the files and before the store, the directory and any pool" (length serviceRights QC.=== 1 QC..&&. all (\right -> all (< right) fileRemovals && all (right <) (handBacks <> directoryHandBacks <> ofPools)) serviceRights)
                          QC..&&. QC.counterexample "the service's account holds a right once it is done" (svServiceRights after QC.=== 0)
                          QC..&&. QC.counterexample "the store is handed back once where it is named and never where it is not" (length handBacks QC.=== (if isNamed then 1 else 0))
                          QC..&&. QC.counterexample "a group is deleted wherever a store is named, and after the hand back that took its entries" (map snd deletions QC.=== (if isNamed then deleted else []))
                          QC..&&. QC.counterexample "a group is deleted before the hand back" (all (\(index, _) -> all (< index) handBacks) deletions)
                          QC..&&. QC.counterexample "an allow entry of a deleted group is left" (allowedAfter QC.=== []),
    runTestM "an uninstall that names no store, and one that names it after, remove the accounts, hand the store back and delete the groups, each group being kept in between with nothing of its own" $
      property $
        QC.forAll ((,) <$> QC.choose (1, accountRange) <*> QC.choose (1, accountRange)) $ \(ordinary, fixedOutput) ->
          let installed = installedBothSurvey [1 .. ordinary] [1 .. fixedOutput]
              first = afterUninstall (uninstallPlan installed) installed
              secondPlan = uninstallPlan (withStore (Just bothGroupsStore) first)
              second = afterUninstall secondPlan (withStore (Just bothGroupsStore) first)
              emptied surveyed = Map.null (psAccounts surveyed) && Set.null (psRights surveyed) && Map.null (psDenied surveyed)
           in QC.conjoin
                [ QC.counterexample "the first run keeps both groups" ([psGroup (poolSurvey pool first) | pool <- allPools] QC.=== map ownGroupOf allPools),
                  QC.counterexample "and nothing else of the pools" (all (emptied . (`poolSurvey` first)) allPools QC.=== True),
                  QC.counterexample "and the rule" (svNetwork first QC.=== Right emptyRule),
                  QC.counterexample "the second run deletes the groups" ([psGroup (poolSurvey pool second) | pool <- allPools] QC.=== [Vacant, Vacant]),
                  QC.counterexample "after it has handed the store back" (svStore second QC.=== StoreAt storeDirectory (Just (storeDirectorySecurity [], False))),
                  QC.counterexample "and removed the file" (svFile second QC.=== FileAbsent),
                  QC.counterexample "a third run has only the store to hand back" (uninstallPlan second QC.=== Right (uninstallNamed [] [] []))
                ],
    runTest "a store whose directory has changed has the entries of the groups taken off by the hand back of the store, and the groups deleted, with the directory's other entries and its label left" $
      let installed = installedBothSurvey [1] [1]
          extra = AllowEntry 0x0 0x1F01FF foreignSid
          readOnly = AllowEntry 0xB readAndExecuteMask groupSid
          changed = (DirSecurity (Just administratorsSid) (fmap (<> [extra, readOnly]) (dsDacl (fst bothGroupsStore))), True)
          survey = withStore (Just changed) installed
          after = afterUninstall (uninstallPlan survey) survey
          groupsIn surveyed = [psGroup (poolSurvey pool surveyed) | pool <- allPools]
          directoryEntries (StoreAt _ (Just (found, _))) = fromMaybe [] (dsDacl found)
          directoryEntries _ = []
       in assertEqual "the groups are deleted" [Vacant, Vacant] (groupsIn after)
            `andThen` assertEqual "no entry names a group" [] [sid | entry <- directoryEntries (svStore after), sid <- allowedSid entry, sid `elem` [groupSid, fixedOutputGroupSid]]
            `andThen` assertEqual "the other entries stay" [extra] [entry | entry <- directoryEntries (svStore after), entry == extra]
            `andThen` assertEqual "the label stays, since the hand back of the directory is for the directory an install gave" (Just True) (case svStore after of StoreAt _ (Just (_, label)) -> Just label; _ -> Nothing),
    runTest "an install over a store's directory and then an uninstall leaves the directory of a store that names no group, which the next install gives its entries again" $
      let bothPools = [(OrdinaryPool, 1), (FixedOutputPool, 1)]
          installPlanFor = installPlan passwordFile (passwordsForPools bothPools)
          afterInstall = fmap (\steps -> applySteps steps (withStore (Just previousStore) emptySurvey)) (installPlanFor (withStore (Just previousStore) emptySurvey))
          afterUninstalling = fmap (\installed -> afterUninstall (uninstalling installed) installed) afterInstall
          namedBy (found, _) = [sid | Just entries <- [dsDacl found], AllowEntry _ _ sid <- entries]
          layout = svStore <$> afterUninstalling
       in assertEqual "the directory an install gave" (Right (StoreAt storeDirectory (Just bothGroupsStore))) (svStore <$> afterInstall)
            `andThen` assertEqual "the directory once the groups are gone" (Right (StoreAt storeDirectory (Just (storeDirectorySecurity [], False)))) layout
            `andThen` assertEqual "no entry names a group" (Right []) (fmap (\after -> [sid | StoreAt _ (Just found) <- [after], sid <- namedBy found, sid `elem` [groupSid, fixedOutputGroupSid]]) layout)
            `andThen` assertEqual "the next install gives it the layout again" (Right [ResetStoreDirectory storeDirectory]) (fmap (\after -> storeResets (fromRight [] (installPlanFor emptySurvey {svStore = after}))) layout),
    runTest "an uninstall takes the entry from each COM limit that has it, wherever it is, and from no limit that has none or is another's, and says a limit that holds no descriptor is left" $
      let survey limits = withGroup ownGroup emptySurvey {svComLimits = Map.fromList limits}
          later limit = LimitBytes (shadowedLimit limit groupSid)
          removals limits = fmap uninstallPools (uninstalling (survey limits))
          unreadableIn limit = fromLeft "" (limitPlace limit (Just groupSid) (LimitBytes BS.empty)) <> "; an entry that denies the group may be in it"
          unreadable = unreadableIn LaunchLimit
          unreadableBoth = (installedBothSurvey [] []) {svComLimits = Map.fromList [(limit, LimitBytes BS.empty) | limit <- allComLimits]}
       in assertEqual "in effect, and after an entry that allows" (Right [RemoveComDeny OrdinaryPool groupSid LaunchLimit, RemoveComDeny OrdinaryPool groupSid AccessLimit, RevokeAllRights OrdinaryPool groupSid]) (removals [(LaunchLimit, LimitBytes (installedLimit LaunchLimit)), (AccessLimit, later AccessLimit)])
            `andThen` assertEqual "no entry, another type, no descriptor" (Right [RevokeAllRights OrdinaryPool groupSid]) (removals [(LaunchLimit, LimitBytes (bareLimit LaunchLimit)), (AccessLimit, LimitOtherType 1)])
            `andThen` assertEqual "bytes that are no descriptor may hold the entry, so the limit is left and said to be" (Right [LeaveComLimit OrdinaryPool LaunchLimit unreadable, RevokeAllRights OrdinaryPool groupSid]) (removals [(LaunchLimit, LimitBytes BS.empty)])
            `andThen` assertEqual "and so is each other limit that holds such bytes, beside one that has the entry" (Right [RemoveComDeny OrdinaryPool groupSid LaunchLimit, LeaveComLimit OrdinaryPool AccessLimit (unreadableIn AccessLimit), RevokeAllRights OrdinaryPool groupSid]) (removals [(LaunchLimit, LimitBytes (installedLimit LaunchLimit)), (AccessLimit, LimitBytes BS.empty)])
            `andThen` assertEqual "each pool's group is looked for in each such limit, the ordinary pool's first" [(pool, limit) | pool <- [OrdinaryPool, FixedOutputPool], limit <- allComLimits] [(pool, limit) | LeaveComLimit pool limit _ <- plannedPools (uninstallPlan unreadableBoth)]
            `andThen` assertEqual "a group that is not nova-nix's has no entry of ours" (Right (uninstallNamed [] [] [])) (uninstalling (withGroup (Group foreignSid "made by hand") (survey [(LaunchLimit, LimitBytes (installedLimit LaunchLimit))])))
            `andThen` assertEqual "a policy that sets one does not stand in the way" (Right [RemoveComDeny OrdinaryPool groupSid LaunchLimit, RevokeAllRights OrdinaryPool groupSid]) (fmap uninstallPools (uninstalling (survey [(LaunchLimit, LimitBytes (installedLimit LaunchLimit))]) {svComPolicy = Set.fromList [LaunchLimit]})),
    runTest "an uninstall removes the new password file an install that stopped left, by the identity it was found with, and only where the store is known" $
      let stale = (installedSurvey [1]) {svStaged = Just (StagedFile stagedIdentity)}
       in assertEqual "first" (Right [DeleteStagedFile storedPasswordFile stagedIdentity, DeletePasswordFile storedPasswordFile]) (fmap (maybe [] handBackFiles . storeOf) (uninstalling stale))
            `andThen` assertEqual "with no file of the password's own" (Right (uninstallNamed [DeleteStagedFile storedPasswordFile stagedIdentity] [] [])) (uninstalling emptySurvey {svStaged = Just (StagedFile stagedIdentity)})
            `andThen` assertEqual "no store is known, so none" False (any isStaged (plannedFiles (uninstallPlan stale)))
            `andThen` assertEqual "none was found" False (any isStaged [action | Take action <- uninstallingActions (installedSurvey [1])])
            `andThen` assertEqual "a domain controller's goes too, before the hand back of the store" (Right (uninstallNamed [DeleteStagedFile storedPasswordFile stagedIdentity, DeletePasswordFile storedPasswordFile] [] [])) (uninstalling stale {svDomain = DomainController}),
    runTest "an uninstall removes a link or a directory at the name the new password file is written under, as itself, in the store it knows" $
      let blocked = (installedSurvey [1]) {svStaged = Just StagedLinkOrDirectory}
       in assertEqual "the entry goes first" (Right [DeleteStagedEntry storedPasswordFile, DeletePasswordFile storedPasswordFile]) (fmap (maybe [] handBackFiles . storeOf) (uninstalling blocked))
            `andThen` assertEqual "with no file of the password's own" (Right (uninstallNamed [DeleteStagedEntry storedPasswordFile] [] [])) (uninstalling emptySurvey {svStaged = Just StagedLinkOrDirectory})
            `andThen` assertEqual "no store is known, so none" False (any isStagedEntry (plannedFiles (uninstallPlan blocked)))
            `andThen` assertEqual "a domain controller's goes too, before the hand back of the store" (Right (uninstallNamed [DeleteStagedEntry storedPasswordFile, DeletePasswordFile storedPasswordFile] [] [])) (uninstalling blocked {svDomain = DomainController})
            `andThen` assertEqual "nothing was found" False (any isStagedEntry [action | Take action <- uninstallingActions (installedSurvey [1])]),
    runTest "what is at the name the new password file is written under is told from how it stands: a regular file with its identity, or a link or a directory, and nothing else" $
      let entryOf = (`stagedEntryOf` stagedIdentity)
       in assertEqual "a regular file" (Just (StagedFile stagedIdentity)) (entryOf (FilePresent (Right [])))
            `andThen` assertEqual "a file that is no password file is still a file" (Just (StagedFile stagedIdentity)) (entryOf (FilePresent (Left "not accounts")))
            `andThen` assertEqual "a file that was not read is a file too" (Just (StagedFile stagedIdentity)) (entryOf FileUnread)
            `andThen` assertEqual "a link" (Just StagedLinkOrDirectory) (entryOf (FileBlocked FileIsLink))
            `andThen` assertEqual "a directory" (Just StagedLinkOrDirectory) (entryOf (FileBlocked FileIsDirectory))
            `andThen` assertEqual "a file with several names is left" Nothing (entryOf (FileBlocked FileHasSeveralNames))
            `andThen` assertEqual "a file that cannot be opened is left" Nothing (entryOf (FileBlocked (FileNotOpenable 32)))
            `andThen` assertEqual "nothing there" Nothing (entryOf FileAbsent)
            `andThen` assertEqual "no state directory" [Nothing, Nothing] [entryOf StateMissing, entryOf StateNotADirectory]
            `andThen` assertEqual "from the statuses of the call, a link and a directory" (Right [Just StagedLinkOrDirectory, Just StagedLinkOrDirectory]) (traverse (\status -> entryOf <$> fileStateOf status 0 Unread) [5, 4]),
    runTest "an uninstall removes the entry that denies the group wherever it is in a list, and an install puts it first" $
      let behind = withDenied [(DriveRoot, DenyShadowed), (WindowsTemp, DenyEffective)] (withGroup ownGroup emptySurvey)
       in assertEqual "both removed" (Right (uninstallNamed [] [RemoveDeny OrdinaryPool groupSid DriveRoot, RemoveDeny OrdinaryPool groupSid WindowsTemp, RevokeAllRights OrdinaryPool groupSid] [OrdinaryPool])) (uninstalling behind)
            `andThen` assertEqual "the one that is not in effect is put first, and the plan says where the list had it" [AddDeny OrdinaryPool DriveRoot (Just DenyShadowed), AddDeny OrdinaryPool ProgramData Nothing, AddDeny OrdinaryPool PublicFolder Nothing] [step | step@(AddDeny {}) <- fromRight [] (installPlan passwordFile (passwordsFor 1) behind)],
    runTest "an uninstall leaves a group and accounts that nova-nix did not make, and what is denied them" $
      let others = withGroup (Group foreignSid "made by hand") (withAccounts [(1, Account foreignSid "someone's"), (2, ownAccount 2), (3, Group foreignSid "a group")] (installedSurvey []))
       in assertEqual "only its own account" (Right (revoked (uninstallNamed [DeletePasswordFile storedPasswordFile] [DeleteAccount (ordinarySlot 2) (accountSid 2), RemoveNetworkRule Nothing allParts] []))) (uninstalling others)
            `andThen` assertEqual "nothing of the group" False (any touchesGroup (uninstallingActions others)),
    runTest "an uninstall on a domain controller removes the password file and nothing else, and hands the store back for no group" $
      assertEqual "the file" (Right (uninstallNamed [DeletePasswordFile storedPasswordFile] [] [])) (uninstalling (installedSurvey [1, 2]) {svDomain = DomainController})
        `andThen` assertEqual "and nothing where no store is named" (Right (uninstallKept [] [])) (uninstallPlan (installedSurvey [1, 2]) {svDomain = DomainController}),
    runTest "an install grants the service's account the privileges it lacks, in one step after the password file is replaced and no other step follows, and none where it holds all" $
      let plan = installPlan passwordFile (passwordsFor 1)
          grantsOf = fmap (\steps -> [privileges | GrantServicePrivileges privileges <- steps])
          withHeld held = withServiceRights held 0
       in assertEqual "none held, on a machine with none of it" (Right [allServicePrivileges]) (grantsOf (plan emptySurvey))
            `andThen` assertEqual "the grant is the last step, after the replacement" [ReplacePasswordFile passwordFile Nothing, GrantServicePrivileges allServicePrivileges] (drop (length (freshSteps 1) - 2) (freshSteps 1))
            `andThen` assertEqual "one held, the others are granted" (Right [[IncreaseQuota, CreateSymbolicLink]]) (grantsOf (plan (withHeld [AssignPrimaryToken] emptySurvey)))
            `andThen` assertEqual "another held, the others are granted" (Right [[AssignPrimaryToken, CreateSymbolicLink]]) (grantsOf (plan (withHeld [IncreaseQuota] emptySurvey)))
            `andThen` assertEqual "the two that start a process held, the one that creates a link is granted alone" (Right [[CreateSymbolicLink]]) (grantsOf (plan (withHeld [AssignPrimaryToken, IncreaseQuota] emptySurvey)))
            `andThen` assertEqual "all held, there is no step" (Right []) (grantsOf (plan (withHeld allServicePrivileges emptySurvey)))
            `andThen` assertEqual "a re-run on a machine an install finished grants nothing" (Right []) (grantsOf (plan (installedSurvey [1])))
            `andThen` assertEqual "each privilege has the name Windows gives it" ["SeAssignPrimaryTokenPrivilege", "SeIncreaseQuotaPrivilege", "SeCreateSymbolicLinkPrivilege"] (map servicePrivilegeName allServicePrivileges),
    runTest "a service says that its token lacks the privilege that creates a symbolic link, naming it and the command that grants it, and says nothing where the token holds it" $
      let others = ["SeChangeNotifyPrivilege", "SeAssignPrimaryTokenPrivilege", "SeIncreaseQuotaPrivilege"]
          gap = symbolicLinkGap others
       in assertEqual "held among others" Nothing (symbolicLinkGap ("SeCreateSymbolicLinkPrivilege" : others))
            `andThen` assertEqual "held alone" Nothing (symbolicLinkGap ["SeCreateSymbolicLinkPrivilege"])
            `andThen` assertEqual "a token without the privilege is said to lack it, naming it and what to run" (Just True) (T.isInfixOf "the service's token lacks SeCreateSymbolicLinkPrivilege, so it cannot store a path that holds a symbolic link; run nova-nix daemon install again" <$> gap)
            `andThen` assertEqual "a token with no privilege lacks it too" True (isJust (symbolicLinkGap [])),
    runTest "an uninstall takes every right of the service's account where the policy holds any for it, by its SID, a right that is not one of the privileges too, and none where it holds none, or the machine is a domain controller" $
      let serviceOf = fmap uninstallServiceRights . uninstalling
          holding held = withServiceRights held 0
       in assertEqual "all held" (Right serviceRevoked) (serviceOf (installedSurvey [1]))
            `andThen` assertEqual "one held" (Right serviceRevoked) (serviceOf (holding [IncreaseQuota] emptySurvey))
            `andThen` assertEqual "the other held" (Right serviceRevoked) (serviceOf (holding [AssignPrimaryToken] emptySurvey))
            `andThen` assertEqual "the one that creates a link alone" (Right serviceRevoked) (serviceOf (holding [CreateSymbolicLink] emptySurvey))
            `andThen` assertEqual "where a service has gone and left only the rights" (Right serviceRevoked) (serviceOf (holding allServicePrivileges emptySurvey))
            `andThen` assertEqual "a right of another kind alone" (Right serviceRevoked) (serviceOf (withServiceRights [] 1 emptySurvey))
            `andThen` assertEqual "a privilege and a right of another kind" (Right serviceRevoked) (serviceOf (withServiceRights [IncreaseQuota] 1 emptySurvey))
            `andThen` assertEqual "where no store is named" (Right serviceRevoked) (fmap uninstallServiceRights (uninstallPlan (installedSurvey [1])))
            `andThen` assertEqual "none held, none taken" (Right []) (serviceOf (holding [] emptySurvey))
            `andThen` assertEqual "none held beside the rest of an install, only the rest is" (Right ((uninstallOf [(OrdinaryPool, [1])]) {uninstallServiceRights = []})) (uninstalling (holding [] (installedSurvey [1])))
            `andThen` assertEqual "a domain controller's is not touched" (Right []) (serviceOf (installedSurvey [1]) {svDomain = DomainController}),
    runTest "an uninstall takes the service's rights after the files and before the store is handed back, or first where no store is named, and one it cannot take stops the run before the hand back, with what it was taking" $
      let named = uninstallOf [(OrdinaryPool, [1])]
          kept = revoked (uninstallKept (poolRemovals OrdinaryPool [1]) [OrdinaryPool])
          failing broken action = if action == broken then Just "it broke" else Nothing
          (_, namedTrace) = traceUninstall (const Nothing) Nothing named
          (_, keptTrace) = traceUninstall (const Nothing) Nothing kept
          (rightsStop, rightsTrace) = traceUninstall (failing RevokeServiceRights) Nothing named
          (keptStop, keptStopTrace) = traceUninstall (failing RevokeServiceRights) Nothing kept
          (fileStop, fileTrace) = traceUninstall (failing (DeletePasswordFile storedPasswordFile)) Nothing named
          rightsFailure = "taking every right from the service's account: it broke"
       in assertEqual "after the file, before the hand back and the pools" (map Performed [DeletePasswordFile storedPasswordFile, RevokeServiceRights] <> [HandedBack [groupSid]]) (take 3 namedTrace)
            `andThen` assertEqual "first where no store is named" (Just (Performed RevokeServiceRights)) (listToMaybe keptTrace)
            `andThen` assertEqual "a right that cannot be taken stops the run before the hand back began" (Left (UninstallStop HandBackNotBegun rightsFailure)) rightsStop
            `andThen` assertEqual "and nothing of the store, a pool or a group was done" (map Performed [DeletePasswordFile storedPasswordFile, RevokeServiceRights]) rightsTrace
            `andThen` assertEqual "where no store is named, it stops there too" (Left (UninstallStop HandBackNotBegun rightsFailure), [Performed RevokeServiceRights]) (keptStop, keptStopTrace)
            `andThen` assertEqual "a file that cannot be removed stops the run before the rights are taken, so that the service still starts" (True, [Performed (DeletePasswordFile storedPasswordFile)]) (either ((== HandBackNotBegun) . stopStage) (const False) fileStop, fileTrace),
    runTest "an uninstall is described in the order the run changes things, with the hand back of the store where the run makes it and the groups it keeps said after, as notes and not changes" $
      let named = uninstallOf [(OrdinaryPool, [1])]
          namedBoth = uninstallOf [(OrdinaryPool, [1]), (FixedOutputPool, [1])]
          kept = revoked (uninstallKept (poolRemovals OrdinaryPool [1]) [OrdinaryPool])
          changes = map (describeChange . Take)
          handBack count suffix = "handing back " <> count <> " of the store " <> T.pack storeDirectory <> suffix
          rewriting = const 12
       in assertEqual "a store named: its file, the service's rights, the hand back, the pool, the group" (changes ([DeletePasswordFile storedPasswordFile] <> serviceRevoked) <> [handBack "12 entries" ", taking the entries of the group nixbld off them"] <> changes (poolRemovals OrdinaryPool [1]) <> ["removing the group nixbld"]) (describedChanges (describeRemoval rewriting named))
            `andThen` assertEqual "of both pools the hand back names both groups" True (handBack "12 entries" ", taking the entries of the groups nixbld and nixfod off them" `elem` describedChanges (describeRemoval rewriting namedBoth))
            `andThen` assertEqual "a hand back of one entry says one entry" True (handBack "1 entry" ", taking the entries of the group nixbld off them" `elem` describedChanges (describeRemoval (const 1) named))
            `andThen` assertEqual "a hand back that rewrites no node is no change, and the rest is as it was" (filter (not . T.isPrefixOf "handing back") (describedChanges (describeRemoval rewriting named))) (describedChanges (describeRemoval (const 0) named))
            `andThen` assertEqual "a store named keeps no group, and passes nothing over" [] (describedNotes (describeRemoval rewriting named))
            `andThen` assertEqual "no store named: the service's rights and the pool, and no hand back" (changes (serviceRevoked <> poolRemovals OrdinaryPool [1])) (describedChanges (describeRemoval rewriting kept))
            `andThen` assertEqual "and the group it keeps is said as a note, with why, which is no change" ["keeping the group nixbld: " <> groupKeptReason] (describedNotes (describeRemoval rewriting kept)),
    runTest "the entries a hand back removes first are the password file and what is staged beside it, which a preview of the walk leaves out" $
      let staged = storedPasswordFile <> ".new"
          handBackOf files = StoreHandBack storeDirectory files [] [] ()
       in assertEqual "a staged file, a staged link or directory, and the password file" [staged, staged, storedPasswordFile] (handBackRemoved (handBackOf [DeleteStagedFile storedPasswordFile stagedIdentity, DeleteStagedEntry storedPasswordFile, DeletePasswordFile storedPasswordFile]))
            `andThen` assertEqual "a hand back that removes none" [] (handBackRemoved (handBackOf [])),
    runTest "a look in a COM limit that holds no descriptor to look in is no change, and the note is what the run says of it" $
      let reason = "the limit holds no descriptor; an entry that denies the group may be in it"
          looking = Take (LeaveComLimit OrdinaryPool LaunchLimit reason)
          limited = Uninstall [] [RevokeAllRights OrdinaryPool groupSid, LeaveComLimit OrdinaryPool LaunchLimit reason] (GroupsKept [])
          described = describeRemoval (const 0) limited
       in assertEqual "the right is taken, and the look is no change" [describeChange (Take (RevokeAllRights OrdinaryPool groupSid))] (describedChanges described)
            `andThen` assertEqual "the note is the change and why, as the run says it" [describeChange looking <> ": " <> reason] (describedNotes described),
    runTestM "what an uninstall is described as doing is what the run does, in its order, the hand back of the store after the files, the service's rights and the store's directory, and a group is kept as often as it is described as kept" $
      property $
        QC.forAll ((,) <$> storeDirectoryGen <*> QC.sublistOf allPools) $ \(store, pools) ->
          case uninstallPlan ((installedPools [(pool, [1, 2]) | pool <- pools]) {svStore = store}) of
            Left reason -> QC.counterexample ("refused: " <> T.unpack reason) False
            Right plan ->
              let changes = map describeChange (actionsOf plan)
                  described = describedChanges (describeRemoval (const 1) plan)
                  keptGroups = case uninstallGroups plan of
                    GroupsKept groups -> length groups
                    GroupsDeleted _ -> 0
               in length (describedNotes (describeRemoval (const 1) plan)) QC.=== keptGroups
                    QC..&&. case storeOf plan of
                      Nothing -> described QC.=== changes
                      Just handing ->
                        let before = length (handBackFiles handing) + length (uninstallServiceRights plan) + length (handBackFirst handing)
                            (first, rest) = splitAt before described
                         in QC.conjoin
                              [ first QC.=== take before changes,
                                map (T.isPrefixOf ("handing back 1 entry of the store " <> T.pack storeDirectory)) (take 1 rest) QC.=== [True],
                                drop 1 rest QC.=== drop before changes
                              ],
    runTest "a count of entries says entry for one and entries for any other" $
      assertEqual "none" "0 entries" (describeEntries 0)
        `andThen` assertEqual "one" "1 entry" (describeEntries 1)
        `andThen` assertEqual "many" "12 entries" (describeEntries 12),
    runTestM "the steps of an install are described one to a line, and no line shows a password" $
      property $
        QC.forAll ((,) <$> QC.choose (1, accountRange) <*> installedGen) $ \(count, survey) ->
          case installPlan passwordFile (passwordsFor count) survey of
            Left refusals -> QC.counterexample (show refusals) False
            Right steps ->
              let plan = splitPlan (ourGroups survey) steps
                  described = map describeStep (planConfig plan <> planSteps plan)
                  passwords = map passwordText (Map.elems (passwordsFor count))
               in length described QC.=== length steps
                    QC..&&. QC.counterexample "a line shows a password" (not (any (\line -> any (`T.isInfixOf` line) passwords) described)),
    runTest "the steps of an install of a machine with none of it are described by what they change" $
      let described = map describeStep (freshSteps 1)
       in assertEqual "the group, the account, the password file and the service's privileges" True (all (`elem` described) ["making the group nixbld", "making the account nixbld1", "replacing the password file " <> T.pack passwordFile, "granting the service's account the privileges SeAssignPrimaryTokenPrivilege, SeIncreaseQuotaPrivilege, SeCreateSymbolicLinkPrivilege"]),
    runTest "the grant of the service's privileges is undone by taking back only what the run granted, and a grant that changed nothing is not undone" $
      let grant = GrantServicePrivileges allServicePrivileges
       in assertEqual "all granted" [Reverse (RevokeServicePrivileges allServicePrivileges)] (undoStep Nothing Granted (GrantServicePrivileges allServicePrivileges))
            `andThen` assertEqual "one granted" [Reverse (RevokeServicePrivileges [IncreaseQuota])] (undoStep Nothing Granted (GrantServicePrivileges [IncreaseQuota]))
            `andThen` assertEqual "a grant that failed" [] (undoStep Nothing Unchanged (GrantServicePrivileges allServicePrivileges))
            `andThen` assertEqual "a grant that fails says what it was granting, and undoes the steps before it" (Left "granting the service's account the privileges SeAssignPrimaryTokenPrivilege, SeIncreaseQuotaPrivilege, SeCreateSymbolicLinkPrivilege: it broke; the changes made to the build accounts were undone") (fst (runWith Nothing (failingAt grant Unchanged) (const False) (freshSteps 1)))
            `andThen` assertEqual "a grant whose undo fails says what it was taking back" (Left "granting the service's account the privileges SeAssignPrimaryTokenPrivilege, SeIncreaseQuotaPrivilege, SeCreateSymbolicLinkPrivilege: it broke; the changes made to the build accounts were undone except that taking the privileges SeAssignPrimaryTokenPrivilege, SeIncreaseQuotaPrivilege, SeCreateSymbolicLinkPrivilege from the service's account: it broke") (fst (runWith Nothing (failingAt grant Granted) (== RevokeServicePrivileges allServicePrivileges) (freshSteps 1))),
    runTest "each step knows what undoes it, from what it did" $
      assertEqual "the group" [ReverseGroup OrdinaryPool groupSid] (undoStep Nothing (Touched groupSid) (MakeGroup OrdinaryPool))
        `andThen` assertEqual "a group that was taken is not deleted" [] (undoStep Nothing Unchanged (MakeGroup OrdinaryPool))
        `andThen` assertEqual "rights" [Reverse (RevokeRights OrdinaryPool groupSid [BatchLogon])] (undoStep (Just groupSid) Unchanged (GrantRights OrdinaryPool [BatchLogon]))
        `andThen` assertEqual "no group, no rights or entries to take away" [] (undoStep Nothing Unchanged (GrantRights OrdinaryPool [BatchLogon]) <> undoStep Nothing Denied (AddDeny OrdinaryPool ProgramData Nothing))
        `andThen` assertEqual "an account" [Reverse (DeleteAccount (ordinarySlot 4) (accountSid 4))] (undoStep (Just groupSid) (Touched (accountSid 4)) (MakeAccount (ordinarySlot 4) (passwordOf 4)))
        `andThen` assertEqual "an account that was taken is not deleted" [] (undoStep (Just groupSid) Unchanged (MakeAccount (ordinarySlot 4) (passwordOf 4)))
        `andThen` assertEqual "the new file staged is deleted by the identity it was written with" [Reverse (DeleteStagedFile passwordFile stagedIdentity)] (undoStep Nothing (Staged stagedIdentity) (stageStep 1))
        `andThen` assertEqual "a file that was not written is not deleted" [] (undoStep Nothing Unchanged (stageStep 1))
        `andThen` assertEqual "a file that was not there" [Reverse (DeletePasswordFile passwordFile)] (undoStep Nothing Replaced (ReplacePasswordFile passwordFile Nothing))
        `andThen` assertEqual "a file that was" [Reverse (WritePasswordFile passwordFile (oldEntriesOf [1, 2]))] (undoStep Nothing Replaced (replaceOver [1, 2]))
        `andThen` assertEqual "a file that was not replaced is not put back, or deleted" [] (undoStep Nothing Unchanged (replaceOver [1, 2]) <> undoStep Nothing Unchanged (ReplacePasswordFile passwordFile Nothing)),
    runTest "a step of a pool is undone by the group of its own pool, and by no other" $
      let both = Map.fromList [(OrdinaryPool, groupSid), (FixedOutputPool, fixedOutputGroupSid)]
          onlyOrdinary = Map.fromList [(OrdinaryPool, groupSid)]
          fixedTwo = fixedOutputSlot 2
       in assertEqual "the fixed-output group's rights" [Reverse (RevokeRights FixedOutputPool fixedOutputGroupSid [BatchLogon])] (stepUndo both Unchanged (GrantRights FixedOutputPool [BatchLogon]))
            `andThen` assertEqual "the ordinary group is not the fixed-output pool's" [] (stepUndo onlyOrdinary Unchanged (GrantRights FixedOutputPool [BatchLogon]) <> stepUndo onlyOrdinary Denied (AddDeny FixedOutputPool ProgramData Nothing) <> stepUndo onlyOrdinary Denied (AddComDeny FixedOutputPool LaunchLimit EntryMissing))
            `andThen` assertEqual "its entries" [Reverse (RemoveDeny FixedOutputPool fixedOutputGroupSid ProgramData), Reverse (RemoveComDeny FixedOutputPool fixedOutputGroupSid LaunchLimit)] (stepUndo both Denied (AddDeny FixedOutputPool ProgramData Nothing) <> stepUndo both Denied (AddComDeny FixedOutputPool LaunchLimit EntryMissing))
            `andThen` assertEqual "the group it made" [ReverseGroup FixedOutputPool fixedOutputGroupSid] (stepUndo Map.empty (Touched fixedOutputGroupSid) (MakeGroup FixedOutputPool))
            `andThen` assertEqual "an account of the pool" [Reverse (DeleteAccount fixedTwo (accountSidOf fixedTwo))] (stepUndo onlyOrdinary (Touched (accountSidOf fixedTwo)) (MakeAccount fixedTwo (newPasswordOf fixedTwo))),
    runTest "an entry that denies the group is removed by the undo only where this run wrote it" $
      let undoOf before effect = undoStep (Just groupSid) effect (AddDeny OrdinaryPool ProgramData before)
       in assertEqual "written by this run" [Reverse (RemoveDeny OrdinaryPool groupSid ProgramData)] (undoOf Nothing Denied)
            `andThen` assertEqual "the list had it, after an entry that does not deny, and the run put it first" [] (undoOf (Just DenyShadowed) Denied)
            `andThen` assertEqual "the list had it in effect" [] (undoOf (Just DenyEffective) Denied)
            `andThen` assertEqual "the step failed, and wrote nothing" [] (undoOf Nothing Unchanged)
            `andThen` assertEqual "the step failed over an entry the list had" [] (undoOf (Just DenyShadowed) Unchanged),
    runTest "an entry in a COM limit is removed by the undo only where this run wrote it, and a step that fails says what it was doing" $
      let undoOf before effect = undoStep (Just groupSid) effect (AddComDeny OrdinaryPool LaunchLimit before)
          steps = [MakeGroup OrdinaryPool, AddComDeny OrdinaryPool LaunchLimit EntryMissing, MakeAccount (ordinarySlot 1) (passwordOf 1)]
          (result, trace) = runWith Nothing (failingAt (AddComDeny OrdinaryPool LaunchLimit EntryMissing) Unchanged) (const False) steps
       in assertEqual "written beside the others' entries" [Reverse (RemoveComDeny OrdinaryPool groupSid LaunchLimit)] (undoOf EntryMissing Denied)
            `andThen` assertEqual "the limit had it after an entry that allows, and the run put it first" [] (undoOf EntryShadowed Denied)
            `andThen` assertEqual "the limit had it in effect" [] (undoOf EntryEffective Denied)
            `andThen` assertEqual "the step failed, and wrote nothing" [] (undoOf EntryMissing Unchanged)
            `andThen` assertEqual "no group, no entry to take away" [] (undoStep Nothing Denied (AddComDeny OrdinaryPool LaunchLimit EntryMissing))
            `andThen` assertEqual "what it says" (Left "denying the group nixbld every right that MachineLaunchRestriction limits: it broke; the changes made to the build accounts were undone") result
            `andThen` assertEqual "only the group is undone" (map stepped (take 2 steps) <> [deletedGroup OrdinaryPool groupSid]) trace,
    runTest "a group is not deleted after the removal of its entry from a COM limit failed, and is said to be left in place" $
      let steps = freshSteps 1
          failing = MakeAccount (ordinarySlot 1) (passwordOf 1)
          entry = RemoveComDeny OrdinaryPool groupSid LaunchLimit
          (result, trace) = runWith Nothing (failingAt failing Unchanged) (== entry) steps
          reason = "removing the entry that denies the group nixbld in MachineLaunchRestriction"
       in assertEqual "what it says" True (T.isInfixOf ("the group nixbld (S-1-5-21-1-2-3-999) was left in place, because " <> reason <> " failed: it broke") (fromLeft "" result))
            `andThen` assertEqual "it is not deleted, and the other undos are taken" (False, True) (deletedGroup OrdinaryPool groupSid `elem` trace, acted (RemoveComDeny OrdinaryPool groupSid AccessLimit) `elem` trace),
    runTest "a password set again is given back where the file held it, and otherwise kept in the file, and kept there too where it cannot be given back" $
      let known = resetStep 3
          unknown = ResetAccount passwordFile (ordinarySlot 3) (accountSid 3) (passwordOf 3) Nothing
          kept = "the password of the account nixbld3 was set again, and the new one is in the password file /state/build-account-passwords"
       in assertEqual "given back, or kept where that fails" [ReverseOrRetain (RestorePassword (ordinarySlot 3) (accountSid 3) (oldPasswordOf 3)) (KeepPassword passwordFile (ordinarySlot 3) (passwordOf 3)) kept] (undoStep (Just groupSid) (Touched (accountSid 3)) known)
            `andThen` assertEqual "kept" [Retain (KeepPassword passwordFile (ordinarySlot 3) (passwordOf 3)) kept] (undoStep (Just groupSid) (Touched (accountSid 3)) unknown)
            `andThen` assertEqual "a password that was not set is not touched" [] (undoStep (Just groupSid) Unchanged known <> undoStep (Just groupSid) Unchanged unknown),
    runTest "an account removed is not made again, and one that was not removed is said of nothing" $
      assertEqual "removed" [Irreversible "the account nixbld5 was removed, and is not made again"] (undoStep (Just groupSid) (Touched (accountSid 5)) (DropAccount (ordinarySlot 5) (accountSid 5)))
        `andThen` assertEqual "not removed" [] (undoStep (Just groupSid) Unchanged (DropAccount (ordinarySlot 5) (accountSid 5)))
  ]
  where
    isDrop (DropAccount _ _) = True
    isDrop _ = False
    isStaged (DeleteStagedFile _ _) = True
    isStaged _ = False
    isStagedEntry (DeleteStagedEntry _) = True
    isStagedEntry _ = False
    touchesGroup (DeleteGroup _ _) = True
    touchesGroup (Take action) = case action of
      RevokeRights {} -> True
      RevokeAllRights _ _ -> True
      RemoveDeny {} -> True
      RemoveComDeny {} -> True
      RemoveNetworkRule (Just _) _ -> True
      _ -> False

-- | The most accounts the properties make.
accountRange :: Int
accountRange = 12

-- | How many accounts someone else's the properties put above them.
foreignRange :: Int
foreignRange = 8

-- | The most rights, besides the two privileges, that the properties give
-- the service's account: rights another party granted it.
otherServiceRights :: Int
otherServiceRights = 2

-- | A machine where the service's account holds these privileges and this
-- many rights of other kinds.
withServiceRights :: [ServicePrivilege] -> Int -> Survey -> Survey
withServiceRights privileges others survey = survey {svService = Set.fromList privileges, svServiceRights = length privileges + others}

-- | A machine in which an install of the ordinary pool may have been
-- finished, with nova-nix's group, rights and entries or none, some of its
-- accounts, a file with the passwords of some accounts or none, and
-- accounts and groups of other people's above any count the properties
-- use.
installedGen :: QC.Gen Survey
installedGen = installedGenOf [OrdinaryPool]

-- | The same for both pools, each with what an install may have finished
-- of it.
installedBothGen :: QC.Gen Survey
installedBothGen = installedGenOf allPools

-- | A machine in which an install of these pools may have been finished.
installedGenOf :: [AccountPool] -> QC.Gen Survey
installedGenOf pools = do
  surveyed <- traverse poolGen pools
  held <- traverse (\pool -> (,) pool <$> QC.sublistOf [1 .. accountRange]) pools
  file <- QC.elements [FileAbsent, FilePresent (Right (concat [oldEntriesIn pool numbers | (pool, numbers) <- held]))]
  staged <- QC.elements [Nothing, Just (StagedFile stagedIdentity), Just StagedLinkOrDirectory]
  survey <- foreignGen
  let ours = [groupSidOf pool | (pool, found) <- zip pools surveyed, psGroup found /= Vacant]
      ordinaryOurs = or [psGroup found /= Vacant | (OrdinaryPool, found) <- zip pools surveyed]
  limits <- traverse (\limit -> (,) limit <$> installedLimitGen ours limit) allComLimits
  network <- if ordinaryOurs then networkGen else pure emptyRule
  privileges <- QC.sublistOf allServicePrivileges
  granted <- QC.choose (0, otherServiceRights)
  let withPool acc (pool, found) = onPool pool (\others -> found {psAccounts = psAccounts others <> psAccounts found}) acc
      withPools = foldl' withPool survey (zip pools surveyed)
  pure (withServiceRights privileges granted withPools {svComLimits = Map.fromList limits, svFile = file, svStaged = staged, svNetwork = Right network})

-- | What the engine may hold of the rule where the ordinary pool's group is
-- nova-nix's and nothing refuses an install: the provider, the sub-layer and
-- the filters that an install made of it, each there or not, and each
-- allowing the principals of the driver or those of an earlier reading.
networkGen :: QC.Gen RuleSurvey
networkGen = do
  provider <- QC.arbitrary
  sublayer <- QC.arbitrary
  filters <- QC.sublistOf allFilters
  stood <- traverse (\filt -> (,) filt <$> QC.elements (standings [groupSid] [driverPrincipals, otherPrincipals])) filters
  pure (RuleSurvey provider sublayer Set.empty (Map.fromList stood))

-- | The states a filter may stand in for one of these groups and one of
-- these lists of principals.
standings :: [Sid] -> [[Sid]] -> [FilterState]
standings groups lists = [FilterStands group principals | group <- groups, principals <- lists]

-- | What the engine may hold of the rule, whoever's it is and whatever
-- state it is in.
anyRuleGen :: QC.Gen RuleSurvey
anyRuleGen = do
  provider <- QC.arbitrary
  sublayer <- QC.arbitrary
  faults <- Set.fromList <$> QC.sublistOf [(container, fault) | container <- [minBound .. maxBound], fault <- [minBound .. maxBound]]
  filters <- traverse (\filt -> (,) filt <$> QC.elements (FilterAbsent : FilterChanged : standings [groupSid, foreignSid] [driverPrincipals, otherPrincipals])) allFilters
  pure (RuleSurvey provider sublayer faults (Map.fromList [(filt, state) | (filt, state) <- filters, state /= FilterAbsent]))

-- | What a pool may hold of an install: its group, its rights and entries
-- where the group is nova-nix's, and some of its accounts.
poolGen :: AccountPool -> QC.Gen PoolSurvey
poolGen pool = do
  group <- QC.elements [Vacant, ownGroupOf pool]
  let ours = group /= Vacant
  rights <- if ours then QC.sublistOf allRights else pure []
  denied <- if ours then traverse (\target -> (,) target <$> QC.elements [DenyEffective, DenyShadowed]) =<< QC.sublistOf allDenyTargets else pure []
  mine <- QC.sublistOf [1 .. accountRange]
  pure
    PoolSurvey
      { psGroup = group,
        psAccounts = Map.fromList [(number, ownAccountOf (Slot pool number)) | number <- mine],
        psRights = Set.fromList rights,
        psDenied = Map.fromList denied
      }

-- | A machine with none of what an install makes, whose system
-- configuration folder is not there, is there and owned by Administrators
-- without the list an install gives it, or is as an install leaves it, and
-- whose @nix.conf@, where the folder is there, is not, or is a file an
-- install keeps as it is.
configGen :: QC.Gen Survey
configGen = do
  folder <- QC.elements [ConfigAbsent, plainFolder, exactFolder]
  file <- QC.elements [ConfigAbsent, handMadeFile localSystemSid, administratorFile, exactFile]
  pure (withConfig folder (if folder == ConfigAbsent then ConfigAbsent else file))

-- | What a COM limit holds on a machine an install may have been finished
-- on: a value of another's and, for each of nova-nix's groups that is
-- there, that group's entry that denies it ahead of the entries that
-- allow, or none.  Where one group is there, its entry may also be after
-- an entry that allows.
installedLimitGen :: [Sid] -> ComLimit -> QC.Gen LimitValue
installedLimitGen ours limit = do
  base <- plainLimitGen
  foldM put base ours
  where
    shapes = case ours of
      [_] -> [Bare, Effective, Shadowed]
      _ -> [Bare, Effective]
    put value sid = do
      shape <- QC.elements shapes
      pure $ case shape of
        Bare -> value
        Effective -> either (const value) LimitBytes (denyEffective limit sid value)
        -- The group's entry after an entry that allows, which leaves it
        -- without effect.
        Shadowed -> LimitBytes (shadowedLimit limit sid)

-- | How a value holds the entry that denies the group.
data LimitShape = Bare | Effective | Shadowed
  deriving (Eq, Show)

-- | The value of another's.
plainLimitGen :: QC.Gen LimitValue
plainLimitGen = LimitBytes <$> limitBytesGen

-- | A machine with accounts and groups that are other people's, all of
-- them numbered above 'accountRange', and none of what an install makes,
-- whose COM limits hold values of another's.
foreignGen :: QC.Gen Survey
foreignGen = do
  numbers <- QC.sublistOf [accountRange + 1 .. accountRange + foreignRange]
  occupants <- traverse (\number -> (,) number <$> QC.elements [Account (accountSid number) "made by hand", Group (accountSid number) "made by hand"]) numbers
  limits <- traverse (\limit -> (,) limit <$> plainLimitGen) allComLimits
  privileges <- QC.sublistOf allServicePrivileges
  granted <- QC.choose (0, otherServiceRights)
  pure (withServiceRights privileges granted (withAccounts occupants emptySurvey) {svComLimits = Map.fromList limits})

-- | A machine with accounts, within the counts the properties use, that
-- are nova-nix's, someone else's or groups.
anySurveyGen :: QC.Gen Survey
anySurveyGen = do
  numbers <- QC.sublistOf [1 .. accountRange]
  occupants <- traverse (\number -> (,) number <$> QC.elements [ownAccount number, Account (accountSid number) "made by hand", Group (accountSid number) "made by hand"]) numbers
  pure (withAccounts occupants emptySurvey)

-- | What the survey may find of the store's directory in an uninstall: none
-- named, or one that is there, as an install gives it for one pool's group,
-- both pools' or none, and then changed: its label taken off, an entry added
-- or dropped, the account of a run that handed the store back where the
-- service's was, or an owner or a list that is another's.  A directory that
-- is not there or cannot be read is refused by 'uninstallPlan', and is no
-- state of a plan.
storeDirectoryGen :: QC.Gen StoreDirectory
storeDirectoryGen =
  QC.frequency
    [ (1, pure StoreUnplaced),
      (7, StoreAt storeDirectory . Just <$> directoryGen)
    ]

-- | A store's directory as the survey reads it: what an install gives it for
-- some of the groups, changed by any of 'directoryChangeGen'.
directoryGen :: QC.Gen (DirSecurity, Bool)
directoryGen = do
  groups <- QC.elements [[], [groupSid], [fixedOutputGroupSid], [groupSid, fixedOutputGroupSid]]
  changes <- QC.listOf directoryChangeGen
  pure (foldl' (flip ($)) (storeDirectorySecurity groups, True) changes)

-- | One change to a directory: the label gone, an entry added, an entry
-- dropped, the runner's account in the service's place, the owner another
-- account, or no list.
directoryChangeGen :: QC.Gen ((DirSecurity, Bool) -> (DirSecurity, Bool))
directoryChangeGen =
  QC.oneof
    [ pure (\(security, _) -> (security, False)),
      (\entry (security, label) -> (security {dsDacl = (<> [entry]) <$> dsDacl security}, label)) <$> directoryEntryGen,
      (\index (security, label) -> (security {dsDacl = dropAt index <$> dsDacl security}, label)) <$> QC.choose (0, 6),
      pure (\(security, label) -> (security {dsDacl = map runnerForService <$> dsDacl security}, label)),
      (\owner (security, label) -> (security {dsOwner = owner}, label)) <$> QC.elements [Nothing, Just localSystemSid, Just groupSid],
      pure (\(security, label) -> (security {dsDacl = Nothing}, label))
    ]
  where
    dropAt index entries = [entry | (place, entry) <- zip [0 :: Int ..] entries, place /= index]
    runnerForService entry = case entry of
      AllowEntry flags mask sid | sid == novaNixServiceSid -> AllowEntry flags mask foreignSid
      SpecialAllowEntry kind flags mask sid client | sid == novaNixServiceSid -> SpecialAllowEntry kind flags mask foreignSid client
      _ -> entry

-- | An entry a directory may come to have: an allow entry, for the groups,
-- the service or others, that reads and runs, creates or does anything, a
-- compound one, one that denies, or one nova-nix cannot read.
directoryEntryGen :: QC.Gen AclEntry
directoryEntryGen =
  QC.frequency
    [ (4, AllowEntry <$> QC.elements [0x0, 0xB] <*> QC.elements [0x2, readAndExecuteMask, 0x1F01FF] <*> accountGen),
      (2, SpecialAllowEntry 0x4 0x0 0x2 <$> accountGen <*> QC.oneof [pure Nothing, Just <$> accountGen]),
      (2, OtherEntry 0x0 <$> accountGen),
      (1, UnknownEntry <$> QC.elements [0x11, 0x12] <*> QC.elements [0x0, 0x10])
    ]
  where
    accountGen = QC.elements [groupSid, fixedOutputGroupSid, foreignSid, administratorsSid, localSystemSid, novaNixServiceSid]

-- | Whether an action removes the password file, or a file staged beside it.
isFileRemoval :: Action -> Bool
isFileRemoval action = case action of
  DeletePasswordFile {} -> True
  DeleteStagedFile {} -> True
  DeleteStagedEntry {} -> True
  _ -> False

-- | Whether an action takes the groups' entries and the label off the
-- store's directory, which is the first of the hand back of the store.
isDirectoryHandBack :: Action -> Bool
isDirectoryHandBack action = case action of
  HandBackStoreDirectory {} -> True
  _ -> False

-- | The pools' actions of an uninstall, or none where it is refused.
plannedPools :: Either Text (Uninstall preview) -> [Action]
plannedPools = either (const []) uninstallPools

-- | The files an uninstall removes, or none where it is refused or names no
-- store.
plannedFiles :: Either Text (Uninstall preview) -> [Action]
plannedFiles = either (const []) (maybe [] handBackFiles . storeOf)

-- | The store an uninstall hands back, where it names one.
storeOf :: Uninstall preview -> Maybe (StoreHandBack preview)
storeOf uninstall = case uninstallGroups uninstall of
  GroupsDeleted store -> Just store
  GroupsKept _ -> Nothing

-- | Why an uninstall of a survey is refused, where it is.
uninstallRefusal :: Survey -> Maybe Text
uninstallRefusal = either Just (const Nothing) . uninstallPlan

-- | Run these actions as the pools' part of an uninstall that names no
-- store, with the function that performs a change, and say what it passed
-- over, or what failed.
runningActions :: (Monad m) => (Change -> m (Either Text ())) -> [Action] -> m (Either Text [Text])
runningActions act actions = either (Left . stopCause) (Right . passedOverAccounts) <$> runUninstall act (const (pure (Right 0))) (Uninstall [] actions (GroupsKept []) :: Uninstall ())

-- | What a run of an uninstall did, in order.
data Event
  = -- | It performed this action, whether it went well or not.
    Performed Action
  | -- | It deleted the group of this pool, which has this SID, whether it
    -- went well or not.
    Deleted AccountPool Sid
  | -- | It handed a store back, taking the entries of these groups off its
    -- nodes.
    HandedBack [Sid]
  deriving (Eq, Show)

-- | Carry an uninstall out with performers that record each change and each
-- hand back, and fail where the functions say: an action for the cause the
-- first gives, and the hand back for the cause given.  A hand back that goes
-- well rewrote 3 nodes.
traceUninstall :: (Action -> Maybe Text) -> Maybe Text -> Uninstall () -> (Either UninstallStop AccountsRemoval, [Event])
traceUninstall failing handFailing plan = (result, reverse events)
  where
    (result, events) = runState (runUninstall act hand plan) []
    act :: Change -> State [Event] (Either Text ())
    act (Take action) = modify' (Performed action :) >> pure (maybe (Right ()) Left (failing action))
    act (DeleteGroup pool sid) = modify' (Deleted pool sid :) >> pure (Right ())
    hand :: StoreHandBack () -> State [Event] (Either Text Int)
    hand store = modify' (HandedBack (map droppedSid (handBackDropped store)) :) >> pure (maybe (Right 3) Left handFailing)

-- | Carry an uninstall out on the model of the machine: each action changes
-- the survey as 'applyAction' says, the hand back of the store takes the
-- entries that allow the groups it is given off the store's directory, and
-- the deletion of a group fails where an entry that allows it is still there,
-- as the group's deletion would leave that entry naming nothing.  What it
-- says, the survey it leaves and what it did, in order.
modelUninstall :: Uninstall () -> Survey -> (Either UninstallStop AccountsRemoval, Survey, [Event])
modelUninstall plan survey = (result, after, reverse events)
  where
    (result, (after, events)) = runState (runUninstall act hand plan) (survey, [])
    act :: Change -> State (Survey, [Event]) (Either Text ())
    act change = do
      (current, done) <- get
      case change of
        Take action -> modify' (const (applyAction action current, Performed action : done)) >> pure (Right ())
        DeleteGroup pool sid
          | namesGroup current sid -> modify' (const (current, Deleted pool sid : done)) >> pure (Left "an entry of the store still names the group")
          | otherwise -> modify' (const (applyDeletion pool sid current, Deleted pool sid : done)) >> pure (Right ())
    hand :: StoreHandBack () -> State (Survey, [Event]) (Either Text Int)
    hand store = do
      (current, done) <- get
      let dropped = map droppedSid (handBackDropped store)
      modify' (const (current {svStore = withoutGroupEntries dropped (svStore current)}, HandedBack dropped : done))
      pure (Right 1)
    namesGroup current sid = case svStore current of
      StoreAt _ (Just (found, _)) -> any ((sid `elem`) . allowedSid) (fromMaybe [] (dsDacl found))
      _ -> False

-- | The machine's model once an uninstall is carried out, or as it was where
-- the uninstall is refused.
afterUninstall :: Either Text (Uninstall ()) -> Survey -> Survey
afterUninstall planned survey = case planned of
  Left _ -> survey
  Right plan -> let (_, after, _) = modelUninstall plan survey in after

-- | What steps that all succeed do to a survey of the machine.
applySteps :: [Step] -> Survey -> Survey
applySteps steps survey = foldl' (flip (applyStep staged)) survey steps
  where
    staged = concat [entries | StagePasswordFile _ entries <- steps]

-- | A COM limit's value as it is once the entries that deny these groups
-- are taken out, where it holds them.
withoutEntries :: [Sid] -> ComLimit -> LimitValue -> LimitValue
withoutEntries sids limit value = foldl' without value sids
  where
    without held sid = case undeny limit sid held of
      Right (ReplaceValue bytes) -> LimitBytes bytes
      _ -> held

-- | What a step does to a survey of the machine, given the entries the
-- new password file holds.
applyStep :: [(Slot, Password)] -> Step -> Survey -> Survey
applyStep staged step survey = case step of
  StagePasswordFile _ _ -> survey {svStaged = Just (StagedFile stagedIdentity)}
  MakeGroup pool -> onPool pool (\surveyed -> surveyed {psGroup = ownGroupOf pool}) survey
  GrantRights pool rights -> onPool pool (\surveyed -> surveyed {psRights = psRights surveyed <> Set.fromList rights}) survey
  AddDeny pool target _ -> onPool pool (\surveyed -> surveyed {psDenied = Map.insert target DenyEffective (psDenied surveyed)}) survey
  AddComDeny pool limit _ -> either (const survey) (\bytes -> withLimit limit (LimitBytes bytes) survey) (denyEffective limit (groupSidOf pool) (limitOf limit survey))
  AddNetworkRule _ -> survey {svNetwork = completeRule groupSid driverPrincipals <$ svNetwork survey}
  MakeAccount slot _ -> withAccount slot
  ResetAccount _ slot _ _ _ -> withAccount slot
  DropAccount (Slot pool number) _ -> onPool pool (\surveyed -> surveyed {psAccounts = Map.delete number (psAccounts surveyed)}) survey
  ReplacePasswordFile _ _ -> survey {svFile = FilePresent (Right staged), svStaged = Nothing}
  GrantServicePrivileges privileges -> survey {svService = svService survey <> Set.fromList privileges, svServiceRights = svServiceRights survey + length privileges}
  MakeConfigFolder folder -> survey {svConfig = ConfigAt folder exactFolder ConfigAbsent []}
  ProtectConfigFolder _ -> survey {svConfig = withFolder exactFolder survey}
  ResetStoreDirectory dir -> survey {svStore = StoreAt dir (Just (storeDirectorySecurity [sid | pool <- allPools, Just sid <- [Map.lookup pool (ourGroups survey)]], True))}
  where
    withAccount slot@(Slot pool number) = onPool pool (\surveyed -> surveyed {psAccounts = Map.insert number (ownAccountOf slot) (psAccounts surveyed)}) survey

-- | What an action does to a survey of the machine.  An action that names
-- a SID changes only what has it.
applyAction :: Action -> Survey -> Survey
applyAction action survey = case action of
  RevokeRights pool _ rights -> onPool pool (\surveyed -> surveyed {psRights = psRights surveyed `Set.difference` Set.fromList rights}) survey
  RevokeAllRights pool _ -> onPool pool (\surveyed -> surveyed {psRights = Set.empty}) survey
  RevokeServicePrivileges privileges -> survey {svService = svService survey `Set.difference` Set.fromList privileges, svServiceRights = svServiceRights survey - Set.size (svService survey `Set.intersection` Set.fromList privileges)}
  RevokeServiceRights -> survey {svService = Set.empty, svServiceRights = 0}
  RemoveDeny pool _ target -> onPool pool (\surveyed -> surveyed {psDenied = Map.delete target (psDenied surveyed)}) survey
  RemoveComDeny _ sid limit -> case undeny limit sid (limitOf limit survey) of
    Right (ReplaceValue bytes) -> withLimit limit (LimitBytes bytes) survey
    _ -> survey
  LeaveComLimit {} -> survey
  RemoveNetworkRule _ parts -> survey {svNetwork = withoutParts parts <$> svNetwork survey}
  DeleteAccount (Slot pool number) sid -> onPool pool (\surveyed -> surveyed {psAccounts = Map.update (\occupant -> if occupantSid occupant == Just sid then Nothing else Just occupant) number (psAccounts surveyed)}) survey
  RestorePassword {} -> survey
  KeepPassword {} -> survey
  WritePasswordFile _ entries -> survey {svFile = FilePresent (Right entries)}
  DeleteStagedFile _ _ -> survey {svStaged = Nothing}
  DeleteStagedEntry _ -> survey {svStaged = Nothing}
  DeletePasswordFile _ -> survey {svFile = FileAbsent}
  RestoreConfigFolder _ _ -> survey {svConfig = withFolder plainFolder survey}
  RestoreStoreDirectory dir _ _ -> survey {svStore = StoreAt dir (Just previousStore)}
  HandBackStoreDirectory dir _ -> survey {svStore = StoreAt dir (Just (storeDirectorySecurity [], False))}

-- | A store's directory as the hand back of the store leaves it: the entries
-- that allow these groups taken off, and its owner and label as they were.
withoutGroupEntries :: [Sid] -> StoreDirectory -> StoreDirectory
withoutGroupEntries groups store = case store of
  StoreAt dir (Just (security, label)) -> StoreAt dir (Just (security {dsDacl = filter (not . namesGroup) <$> dsDacl security}, label))
  _ -> store
  where
    namesGroup entry = any (`elem` groups) (allowedSid entry)

-- | What the engine holds of the rule once these parts are gone from it.
withoutParts :: RuleParts -> RuleSurvey -> RuleSurvey
withoutParts parts rule =
  RuleSurvey
    { rsProvider = rsProvider rule && not (partProvider parts),
      rsSublayer = rsSublayer rule && not (partSublayer parts),
      rsFaults = Set.filter (not . gone . fst) (rsFaults rule),
      rsFilters = Map.withoutKeys (rsFilters rule) (partFilters parts)
    }
  where
    gone container = case container of
      RuleProvider -> partProvider parts
      RuleSublayer -> partSublayer parts

-- | The system configuration of a survey with this entry in the folder's place,
-- or none where the machine has none.
withFolder :: ConfigEntry -> Survey -> SystemConfig
withFolder folder survey = case svConfig survey of
  ConfigAt place _ file serving -> ConfigAt place folder file serving
  ConfigUnplaced -> ConfigUnplaced

-- | What the deletion of the group of a pool, which has this SID, does to a
-- survey of the machine.
applyDeletion :: AccountPool -> Sid -> Survey -> Survey
applyDeletion pool sid = onPool pool (\surveyed -> if occupantSid (psGroup surveyed) == Just sid then surveyed {psGroup = Vacant} else surveyed)

-- | What an undo does to a survey of the machine.
applyUndo :: Undo -> Survey -> Survey
applyUndo (Reverse action) = applyAction action
applyUndo (ReverseGroup pool sid) = applyDeletion pool sid
applyUndo (Retain action _) = applyAction action
applyUndo (ReverseOrRetain action _ _) = applyAction action
applyUndo (Irreversible _) = id

-- | The SID of what holds a name, where something does.
occupantSid :: Occupant -> Maybe Sid
occupantSid Vacant = Nothing
occupantSid (Account sid _) = Just sid
occupantSid (Group sid _) = Just sid

-- | What a step did, as the performer answers it where the step succeeds.
effectOf :: Step -> Effect
effectOf step = case step of
  StagePasswordFile _ _ -> Staged stagedIdentity
  MakeGroup pool -> Touched (groupSidOf pool)
  MakeAccount slot _ -> Touched (accountSidOf slot)
  ResetAccount _ _ sid _ _ -> Touched sid
  DropAccount _ sid -> Touched sid
  ReplacePasswordFile _ _ -> Replaced
  GrantServicePrivileges _ -> Granted
  GrantRights _ _ -> Unchanged
  AddDeny {} -> Denied
  AddComDeny {} -> Denied
  AddNetworkRule addition -> RuleMade (raMissing addition)
  MakeConfigFolder _ -> ConfigMade
  ProtectConfigFolder _ -> ConfigProtected oldFolderSecurity
  ResetStoreDirectory _ -> StoreReset noSavedStore

-- | The owner and list the system configuration folder had before it was given
-- its own, which the model of the machine puts back as 'plainFolder'.
oldFolderSecurity :: SavedSecurity
oldFolderSecurity = noSavedSecurity

-- | The survey as an undo of an install leaves it: a folder the install made
-- is kept as it made it, and the rest is as it was.
keepingMadeFolder :: Survey -> Survey
keepingMadeFolder survey = case svConfig survey of
  ConfigAt place ConfigAbsent file serving -> survey {svConfig = ConfigAt place exactFolder file serving}
  _ -> survey

-- | The groups there are, given the SID of the ordinary pool's group where
-- it is there.
groupsOf :: Maybe Sid -> Map.Map AccountPool Sid
groupsOf = maybe Map.empty (Map.singleton OrdinaryPool)

-- | What undoes a step, given the SID of the ordinary pool's group where it
-- is there.
undoStep :: Maybe Sid -> Effect -> Step -> [Undo]
undoStep = stepUndo . groupsOf

-- | The undos of steps that all succeed, the last step's first, given the
-- SID of the ordinary pool's group where it is there already.
undosOf :: Maybe Sid -> [Step] -> [Undo]
undosOf = undosFrom . groupsOf

-- | The undos of steps that all succeed, the last step's first, given the
-- SID of each group that is there already.
undosFrom :: Map.Map AccountPool Sid -> [Step] -> [Undo]
undosFrom initial = concat . snd . foldl' go (initial, [])
  where
    go (groups, done) step =
      let effect = effectOf step
          known = case (step, effect) of
            (MakeGroup pool, Touched sid) -> Map.insert pool sid groups
            _ -> groups
       in (known, stepUndo known effect step : done)

-- ---------------------------------------------------------------------------
-- Carrying a plan out
-- ---------------------------------------------------------------------------

-- | What a run of the plan did, in order, and what it said.
type Trace = [Text]

-- | The trace line of a step taken.
stepped :: Step -> Text
stepped step = "step " <> T.pack (show step)

-- | The trace line of an action taken.
acted :: Action -> Text
acted action = "action " <> T.pack (show action)

-- | The trace line of the deletion of the group of a pool, which has this
-- SID.
deletedGroup :: AccountPool -> Sid -> Text
deletedGroup pool sid = "action " <> T.pack (show (DeleteGroup pool sid))

-- | What a step does where it is not made to fail: it makes what the real
-- step makes.
succeeds :: Step -> (Effect, Either Text ())
succeeds step = (effectOf step, Right ())

-- | A performer that logs each step and answers as the behaviour says.  A
-- step that acts on a pool's group fails where the group is not known, and the
-- one that replaces the password file fails where no file was staged, as
-- the real ones do.
performStep :: (Step -> (Effect, Either Text ())) -> Progress -> Step -> State Trace (Effect, Either Text ())
performStep behaviour progress step = do
  modify' (<> [stepped step])
  pure (if groupMissing then (Unchanged, Left "the group is not known") else if needsStaged step && isNothing (prStaged progress) then (Unchanged, Left "the new password file was not written") else behaviour step)
  where
    groupMissing = maybe False (`Map.notMember` prGroups progress) (needsGroup step)
    needsGroup taken = case taken of
      GrantRights pool _ -> Just pool
      AddDeny pool _ _ -> Just pool
      AddComDeny pool _ _ -> Just pool
      AddNetworkRule _ -> Just OrdinaryPool
      MakeAccount (Slot pool _) _ -> Just pool
      _ -> Nothing
    needsStaged taken = case taken of
      ReplacePasswordFile _ _ -> True
      _ -> False

-- | A performer that logs each change and fails the actions the predicate
-- names.  The deletion of a group does not fail.
performChange :: (Action -> Bool) -> Change -> State Trace (Either Text ())
performChange failing change = case change of
  Take action -> do
    modify' (<> [acted action])
    pure (if failing action then Left "it broke" else Right ())
  DeleteGroup pool sid -> do
    modify' (<> [deletedGroup pool sid])
    pure (Right ())

-- | A run of steps from the ordinary pool's group where there is one, with
-- the steps and actions that fail as the arguments say, and what it did.
runWith :: Maybe Sid -> (Step -> (Effect, Either Text ())) -> (Action -> Bool) -> [Step] -> (Either Text [Undo], Trace)
runWith group behaviour failingAction steps = runState (runSteps UndoingAccounts (groupsOf group) (performStep behaviour) (performChange failingAction) steps) []

-- | A run of steps that change the system configuration folder alone, as
-- the install takes them before anything else.
runConfigWith :: (Step -> (Effect, Either Text ())) -> (Action -> Bool) -> [Step] -> (Either Text [Undo], Trace)
runConfigWith behaviour failingAction steps = runState (runSteps UndoingConfig Map.empty (performStep behaviour) (performChange failingAction) steps) []

-- | A behaviour in which one step fails, having done what the effect says.
failingAt :: Step -> Effect -> Step -> (Effect, Either Text ())
failingAt wanted done step
  | step == wanted = (done, Left "it broke")
  | otherwise = succeeds step

runTests :: [IO Bool]
runTests =
  [ runTest "steps that all succeed are taken in order and none undone, and their undos are kept for a later failure" $
      let (result, trace) = runWith Nothing succeeds (const False) (freshSteps 2)
       in assertEqual "the undos" (Right (undosOf Nothing (freshSteps 2))) result
            `andThen` assertEqual "each taken" (map stepped (freshSteps 2)) trace
            `andThen` assertEqual "the group made is the one the later steps undo by" True (ReverseGroup OrdinaryPool groupSid `elem` fromRight [] result),
    runTest "the group a run starts with is the one its steps act on" $
      let (result, trace) = runWith (Just groupSid) succeeds (const False) (resetSteps 1)
       in assertEqual "the undos" (Right (undosOf (Just groupSid) (resetSteps 1))) result
            `andThen` assertEqual "each taken" (map stepped (resetSteps 1)) trace,
    runTest "a step that fails is undone, and each step before it, the last first, and an entry that was not written is not removed" $
      let (result, trace) = runWith Nothing (failingAt (AddDeny OrdinaryPool ProgramData Nothing) Unchanged) (const False) (freshSteps 1)
       in assertEqual "what it says" (Left "denying the group nixbld creating in the ProgramData folder: it broke; the changes made to the build accounts were undone") result
            `andThen` assertEqual
              "what it did"
              [ stepped (stageStep 1),
                stepped (MakeGroup OrdinaryPool),
                stepped (GrantRights OrdinaryPool allRights),
                stepped (AddDeny OrdinaryPool DriveRoot Nothing),
                stepped (AddDeny OrdinaryPool ProgramData Nothing),
                acted (RemoveDeny OrdinaryPool groupSid DriveRoot),
                acted (RevokeRights OrdinaryPool groupSid allRights),
                deletedGroup OrdinaryPool groupSid,
                acted (DeleteStagedFile passwordFile stagedIdentity)
              ]
              trace,
    runTest "the owner, list and label an install gave the store's directory are put back by the ones it had where a later step fails, with the groups the install knows by then, and an install that is undone leaves the machine as it was" $
      let bothPools = [(OrdinaryPool, 1), (FixedOutputPool, 1)]
          survey = withStore (Just previousStore) emptySurvey
          bothGroups = Map.fromList [(OrdinaryPool, groupSid), (FixedOutputPool, fixedOutputGroupSid)]
          restoring = RestoreStoreDirectory storeDirectory [groupSid, fixedOutputGroupSid] noSavedStore
          resetting = ResetStoreDirectory storeDirectory
          steps = fromRight [] (installPlan passwordFile (passwordsForPools bothPools) survey)
          (failed, failedTrace) = runWith Nothing (failingAt (ReplacePasswordFile passwordFile Nothing) Unchanged) (const False) steps
          (broken, brokenTrace) = runWith Nothing (failingAt resetting Unchanged) (const False) steps
          undone = foldl' (flip applyUndo) (applySteps steps survey) (undosFrom Map.empty steps)
          taken = filter ("action " `T.isPrefixOf`)
       in assertEqual "the groups in the order of the pools" [Reverse restoring] (stepUndo bothGroups (StoreReset noSavedStore) resetting)
            `andThen` assertEqual "the groups known so far" [Reverse (RestoreStoreDirectory storeDirectory [groupSid] noSavedStore)] (stepUndo (Map.singleton OrdinaryPool groupSid) (StoreReset noSavedStore) resetting)
            `andThen` assertEqual "a reset that changed nothing needs nothing undone" [] (stepUndo bothGroups Unchanged resetting)
            `andThen` assertEqual "the reset is the last step before the new file replaces the old" [resetting, ReplacePasswordFile passwordFile Nothing] (take 2 (drop (length steps - 3) steps))
            `andThen` assertEqual "a failure after it puts the store back first" [acted restoring] (take 1 (taken failedTrace))
            `andThen` assertEqual "it is undone with the steps before it" True (isLeft failed)
            `andThen` assertEqual "a reset that fails puts nothing back" [] (filter (== acted restoring) brokenTrace)
            `andThen` assertEqual "and fails the install" True (isLeft broken)
            `andThen` assertEqual "the machine an install that is undone left" survey undone,
    runTest "a step that fails in the second pool is undone with every step before it, each by the group of its own pool, the last first" $
      let steps = freshStepsOf [(OrdinaryPool, 1), (FixedOutputPool, 1)]
          failing = MakeAccount (fixedOutputSlot 1) (newPasswordOf (fixedOutputSlot 1))
          taken = map stepped (takeWhile (/= failing) steps <> [failing])
          poolUndos pool numbers =
            map
              acted
              ( [DeleteAccount slot (accountSidOf slot) | number <- reverse numbers, let slot = Slot pool number]
                  <> [networkRemoval | pool == OrdinaryPool]
                  <> map (RemoveComDeny pool (groupSidOf pool)) (reverse allComLimits)
                  <> map (RemoveDeny pool (groupSidOf pool)) (reverse allDenyTargets)
                  <> [RevokeRights pool (groupSidOf pool) allRights]
              )
              <> [deletedGroup pool (groupSidOf pool)]
          undone = poolUndos FixedOutputPool [] <> poolUndos OrdinaryPool [1] <> [acted (DeleteStagedFile passwordFile stagedIdentity)]
          (result, trace) = runWith Nothing (failingAt failing Unchanged) (const False) steps
       in assertEqual "what it says" (Left "making the account nixfod1: it broke; the changes made to the build accounts were undone") result
            `andThen` assertEqual "each by the group of its own pool" (taken <> undone) trace,
    runTest "a step that acts on a pool's group fails where that pool's group is not known, though another pool's is" $
      let step = GrantRights FixedOutputPool [BatchLogon]
          (result, trace) = runWith (Just groupSid) succeeds (const False) [step]
       in assertEqual "refused, saying why" True (T.isInfixOf "the group is not known" (fromLeft "" result))
            `andThen` assertEqual "nothing was done" [stepped step] trace,
    runTest "a group or an account that appeared after the survey is not undone, since the step that found its name taken made nothing" $
      let (groupResult, groupTrace) = runWith Nothing (failingAt (MakeGroup OrdinaryPool) Unchanged) (const False) (freshSteps 1)
          (accountResult, accountTrace) = runWith (Just groupSid) (failingAt (MakeAccount (ordinarySlot 2) (passwordOf 2)) Unchanged) (const False) [MakeAccount (ordinarySlot 1) (passwordOf 1), MakeAccount (ordinarySlot 2) (passwordOf 2)]
       in assertEqual "the group" (Left "making the group nixbld: it broke; the changes made to the build accounts were undone") groupResult
            `andThen` assertEqual "only the staged file is removed" [stepped (stageStep 1), stepped (MakeGroup OrdinaryPool), acted (DeleteStagedFile passwordFile stagedIdentity)] groupTrace
            `andThen` assertEqual "the account" (Left "making the account nixbld2: it broke; the changes made to the build accounts were undone") accountResult
            `andThen` assertEqual "only the first account is removed" [stepped (MakeAccount (ordinarySlot 1) (passwordOf 1)), stepped (MakeAccount (ordinarySlot 2) (passwordOf 2)), acted (DeleteAccount (ordinarySlot 1) (accountSid 1))] accountTrace,
    runTest "a password set again is given back where the file held it, and kept where it did not" $
      let given = [resetStep 1, resetStep 2]
          (givenResult, givenTrace) = runWith (Just groupSid) (failingAt (resetStep 2) (Touched (accountSid 2))) (const False) given
          unknown number = ResetAccount passwordFile (ordinarySlot number) (accountSid number) (passwordOf number) Nothing
          (keptResult, keptTrace) = runWith (Just groupSid) (failingAt (unknown 2) (Touched (accountSid 2))) (const False) [unknown 1, unknown 2, unknown 3]
          kept :: Int -> Text
          kept number = "the password of the account nixbld" <> T.pack (show number) <> " was set again, and the new one is in the password file /state/build-account-passwords"
       in assertEqual "given back" (Left "setting the password of the account nixbld2: it broke; the changes made to the build accounts were undone") givenResult
            `andThen` assertEqual "in turn" (map stepped given <> [acted (RestorePassword (ordinarySlot 2) (accountSid 2) (oldPasswordOf 2)), acted (RestorePassword (ordinarySlot 1) (accountSid 1) (oldPasswordOf 1))]) givenTrace
            `andThen` assertEqual "kept, and said" (Left ("setting the password of the account nixbld2: it broke; the changes made to the build accounts were undone except that " <> kept 2 <> "; " <> kept 1)) keptResult
            `andThen` assertEqual "the third was not taken, and each kept" [stepped (unknown 1), stepped (unknown 2), acted (KeepPassword passwordFile (ordinarySlot 2) (passwordOf 2)), acted (KeepPassword passwordFile (ordinarySlot 1) (passwordOf 1))] keptTrace,
    runTest "a password that was not set is not undone" $
      let given = [resetStep 1, resetStep 2]
          (result, trace) = runWith (Just groupSid) (failingAt (resetStep 2) Unchanged) (const False) given
       in assertEqual "what it says" (Left "setting the password of the account nixbld2: it broke; the changes made to the build accounts were undone") result
            `andThen` assertEqual "only the first is given back" (map stepped given <> [acted (RestorePassword (ordinarySlot 1) (accountSid 1) (oldPasswordOf 1))]) trace,
    runTest "a password that cannot be given back is kept in the password file, so that the file holds the password the account has" $
      let given = [resetStep 1, resetStep 2]
          restoreTwo = RestorePassword (ordinarySlot 2) (accountSid 2) (oldPasswordOf 2)
          keepTwo = KeepPassword passwordFile (ordinarySlot 2) (passwordOf 2)
          kept = "the password of the account nixbld2 was set again, and the new one is in the password file /state/build-account-passwords"
          start = "setting the password of the account nixbld2: it broke; the changes made to the build accounts were undone except that giving the account nixbld2 the password it had: it broke"
          behaviour = failingAt (resetStep 2) (Touched (accountSid 2))
          (result, trace) = runWith (Just groupSid) behaviour (== restoreTwo) given
          (neither, neitherTrace) = runWith (Just groupSid) behaviour (`elem` [restoreTwo, keepTwo]) given
       in assertEqual "what it says" (Left (start <> "; " <> kept)) result
            `andThen` assertEqual "the new password is kept and the earlier account is given back all the same" (map stepped given <> [acted restoreTwo, acted keepTwo, acted (RestorePassword (ordinarySlot 1) (accountSid 1) (oldPasswordOf 1))]) trace
            `andThen` assertEqual "where it cannot be kept either, both failures are said" (Left (start <> "; keeping the password of the account nixbld2 in the password file /state/build-account-passwords: it broke")) neither
            `andThen` assertEqual "and the rest is undone" (map stepped given <> [acted restoreTwo, acted keepTwo, acted (RestorePassword (ordinarySlot 1) (accountSid 1) (oldPasswordOf 1))]) neitherTrace,
    runTest "a step that fails undoes what it had done: a file not written is not deleted, and one not replaced does not put the old one back" $
      let replaceStep = ReplacePasswordFile passwordFile Nothing
          (stageFails, stageTrace) = runWith Nothing (failingAt (stageStep 1) Unchanged) (const False) (freshSteps 1)
          (replaceFails, replaceTrace) = runWith Nothing (failingAt replaceStep Unchanged) (const False) (freshSteps 1)
          (laterFails, laterTrace) = runWith (Just groupSid) (failingAt (MakeAccount (ordinarySlot 2) (passwordOf 2)) Unchanged) (const False) [stageStep 1, replaceStep, MakeAccount (ordinarySlot 2) (passwordOf 2)]
       in assertEqual "a file that was not written is not deleted" (Left "writing the new password file beside /state/build-account-passwords: it broke; the changes made to the build accounts were undone", [stepped (stageStep 1)]) (stageFails, stageTrace)
            `andThen` assertEqual "a file that was not replaced is not put back, and the staged one is deleted by its identity" (True, True, False) (isLeft replaceFails, acted (DeleteStagedFile passwordFile stagedIdentity) `elem` replaceTrace, acted (DeletePasswordFile passwordFile) `elem` replaceTrace)
            `andThen` assertEqual "one that was replaced is put back before the staged one is looked for" ([stepped (stageStep 1), stepped replaceStep, stepped (MakeAccount (ordinarySlot 2) (passwordOf 2)), acted (DeletePasswordFile passwordFile), acted (DeleteStagedFile passwordFile stagedIdentity)], True) (laterTrace, isLeft laterFails),
    runTest "the file that replaces the password file is the one that was written, whose identity the step that wrote it gave" $
      let (result, trace) = runWith Nothing succeeds (const False) [ReplacePasswordFile passwordFile Nothing]
       in assertEqual "no file was written, so none is replaced" (Left "replacing the password file /state/build-account-passwords: the new password file was not written; the changes made to the build accounts were undone", [stepped (ReplacePasswordFile passwordFile Nothing)]) (result, trace)
            `andThen` assertEqual "one that was is" True (isRight (fst (runWith Nothing succeeds (const False) [stageStep 1, ReplacePasswordFile passwordFile Nothing]))),
    runTest "a password that cannot be kept is said, with the action that failed" $
      let unknown = ResetAccount passwordFile (ordinarySlot 1) (accountSid 1) (passwordOf 1) Nothing
          (result, _) = runWith (Just groupSid) (failingAt (MakeAccount (ordinarySlot 2) (passwordOf 2)) Unchanged) (== KeepPassword passwordFile (ordinarySlot 1) (passwordOf 1)) [unknown, MakeAccount (ordinarySlot 2) (passwordOf 2)]
       in assertEqual "what it says" (Left "making the account nixbld2: it broke; the changes made to the build accounts were undone except that keeping the password of the account nixbld1 in the password file /state/build-account-passwords: it broke") result,
    runTest "an undoing that fails does not stop the rest, and is said" $
      let steps = [MakeAccount (ordinarySlot number) (passwordOf number) | number <- [1 .. 3]]
          (result, trace) = runWith (Just groupSid) (failingAt (MakeAccount (ordinarySlot 3) (passwordOf 3)) (Touched (accountSid 3))) (== DeleteAccount (ordinarySlot 2) (accountSid 2)) steps
       in assertEqual "what it says" (Left "making the account nixbld3: it broke; the changes made to the build accounts were undone except that removing the account nixbld2: it broke") result
            `andThen` assertEqual "each undone" (map acted [DeleteAccount (ordinarySlot 3) (accountSid 3), DeleteAccount (ordinarySlot 2) (accountSid 2), DeleteAccount (ordinarySlot 1) (accountSid 1)]) (drop 3 trace),
    runTest "an account removed is said where a later step fails" $
      let steps = [DropAccount (ordinarySlot 2) (accountSid 2), MakeAccount (ordinarySlot 1) (passwordOf 1)]
          (result, _) = runWith (Just groupSid) (failingAt (MakeAccount (ordinarySlot 1) (passwordOf 1)) Unchanged) (const False) steps
       in assertEqual "what it says" (Left "making the account nixbld1: it broke; the changes made to the build accounts were undone except that the account nixbld2 was removed, and is not made again") result,
    runTest "an entry the list had is not removed where a later step fails, and one this run wrote is" $
      let steps = [MakeGroup OrdinaryPool, AddDeny OrdinaryPool DriveRoot (Just DenyShadowed), AddDeny OrdinaryPool ProgramData Nothing, MakeAccount (ordinarySlot 1) (passwordOf 1)]
          (result, trace) = runWith Nothing (failingAt (MakeAccount (ordinarySlot 1) (passwordOf 1)) Unchanged) (const False) steps
       in assertEqual "what it says" (Left "making the account nixbld1: it broke; the changes made to the build accounts were undone") result
            `andThen` assertEqual "only the entry this run wrote is removed" (map stepped steps <> [acted (RemoveDeny OrdinaryPool groupSid ProgramData), deletedGroup OrdinaryPool groupSid]) trace,
    runTest "a group is not deleted after an undo that names its SID failed, and is said to be left in place with the SID and why" $
      let steps = freshSteps 1
          failing = MakeAccount (ordinarySlot 1) (passwordOf 1)
          taken = map stepped (takeWhile (/= failing) steps <> [failing])
          entry = RemoveDeny OrdinaryPool groupSid ProgramData
          rights = RevokeRights OrdinaryPool groupSid allRights
          undone = [networkRemoval, RemoveComDeny OrdinaryPool groupSid AccessLimit, RemoveComDeny OrdinaryPool groupSid LaunchLimit, RemoveDeny OrdinaryPool groupSid WindowsTemp, RemoveDeny OrdinaryPool groupSid PublicFolder, entry, RemoveDeny OrdinaryPool groupSid DriveRoot, rights, DeleteStagedFile passwordFile stagedIdentity]
          entryReason = "removing the entry that denies the group nixbld creating in the ProgramData folder"
          rightsReason = "taking the rights SeBatchLogonRight, SeDenyInteractiveLogonRight, SeDenyNetworkLogonRight, SeDenyRemoteInteractiveLogonRight, SeDenyServiceLogonRight from the group nixbld"
          leftInPlace reason = "the group nixbld (S-1-5-21-1-2-3-999) was left in place, because " <> reason <> " failed: it broke"
          (entryResult, entryTrace) = runWith Nothing (failingAt failing Unchanged) (== entry) steps
          (rightsResult, rightsTrace) = runWith Nothing (failingAt failing Unchanged) (== rights) steps
          (accountResult, accountTrace) = runWith Nothing (failingAt (MakeAccount (ordinarySlot 2) (passwordOf 2)) Unchanged) (== DeleteAccount (ordinarySlot 1) (accountSid 1)) [MakeGroup OrdinaryPool, MakeAccount (ordinarySlot 1) (passwordOf 1), MakeAccount (ordinarySlot 2) (passwordOf 2)]
       in assertEqual
            "an entry that could not be removed leaves the group, and says why"
            (Left ("making the account nixbld1: it broke; the changes made to the build accounts were undone except that " <> entryReason <> ": it broke; " <> leftInPlace entryReason))
            entryResult
            `andThen` assertEqual "the group is not deleted and every other undo is taken" (taken <> map acted undone) entryTrace
            `andThen` assertEqual
              "rights that could not be taken leave it too"
              (Left ("making the account nixbld1: it broke; the changes made to the build accounts were undone except that " <> rightsReason <> ": it broke; " <> leftInPlace rightsReason))
              rightsResult
            `andThen` assertEqual "and every other undo is taken" (taken <> map acted undone) rightsTrace
            `andThen` assertEqual "an undo that names an account does not strand the group" (False, [stepped (MakeGroup OrdinaryPool), stepped (MakeAccount (ordinarySlot 1) (passwordOf 1)), stepped (MakeAccount (ordinarySlot 2) (passwordOf 2)), acted (DeleteAccount (ordinarySlot 1) (accountSid 1)), deletedGroup OrdinaryPool groupSid]) (T.isInfixOf "left in place" (fromLeft "" accountResult), accountTrace),
    runTest "actions are taken in order up to the first that fails, which is said" $
      let actions = [RemoveDeny OrdinaryPool groupSid DriveRoot, DeleteAccount (ordinarySlot 1) (accountSid 1), RevokeAllRights OrdinaryPool groupSid]
          (result, trace) = runState (runningActions (performChange (== DeleteAccount (ordinarySlot 1) (accountSid 1))) actions) []
       in assertEqual "what it says" (Left "removing the account nixbld1: it broke") result
            `andThen` assertEqual "what it did" (map acted (take 2 actions)) trace
            `andThen` assertEqual "all of them, where none fails" (Right [], map acted actions) (runState (runningActions (performChange (const False)) actions) []),
    runTest "a COM limit that holds no descriptor to look in is said, and the rest is removed" $
      let reason = "it holds no descriptor"
          actions = [LeaveComLimit OrdinaryPool LaunchLimit reason, RevokeAllRights OrdinaryPool groupSid]
          (result, trace) = runState (runningActions (performChange (== LeaveComLimit OrdinaryPool LaunchLimit reason)) actions) []
          (both, _) = runState (runningActions (performChange (const True)) actions) []
       in assertEqual "what it says" (Right ["looking in MachineLaunchRestriction for the entry that denies the group nixbld: it broke"]) result
            `andThen` assertEqual "all of them taken" (map acted actions) trace
            `andThen` assertEqual "a failure after it says both" (Left "looking in MachineLaunchRestriction for the entry that denies the group nixbld: it broke; taking every right from the group nixbld: it broke") both,
    runTest "a failure says what the run undid" $
      assertEqual "all of it" "x; the changes made to the build accounts were undone" (rolledBack UndoingAccounts "x" [])
        `andThen` assertEqual "some of it" "x; the changes made to the build accounts were undone except that a; b" (rolledBack UndoingAccounts "x" ["a", "b"])
        `andThen` assertEqual "of the system configuration folder" "x; the changes made to the system configuration folder were undone except that a" (rolledBack UndoingConfig "x" ["a"]),
    runTest "a failure of a call to Windows is the text of a message of ours, and names what failed for any other" $
      let missing = mkIOError doesNotExistErrorType "CreateFileW" Nothing (Just "C:\\gone")
       in assertEqual "a message of ours" "plain words" (failureText (userError "plain words"))
            `andThen` assertEqual "the call" True (T.isInfixOf "CreateFileW" (failureText missing))
            `andThen` assertEqual "the path" True (T.isInfixOf "C:\\gone" (failureText missing))
  ]

-- ---------------------------------------------------------------------------
-- The password file's descriptor
-- ---------------------------------------------------------------------------

-- ---------------------------------------------------------------------------
-- The network rule
-- ---------------------------------------------------------------------------

-- | The tests of the plan and the undo of the filters that keep the
-- ordinary pool's group off the network, and of what the engine's state of
-- them says.
networkTests :: [IO Bool]
networkTests =
  [ runTest "an install adds the network rule for the ordinary pool's group after its entries and before its accounts, once, with the principals the socket driver allows, and none for the fixed-output pool" $
      let steps = fromRight [] (installPlan passwordFile (passwordsForPools [(OrdinaryPool, 1), (FixedOutputPool, 1)]) emptySurvey)
          pairs = zip steps (drop 1 steps)
          isOrdinaryComDeny step = case step of
            AddComDeny OrdinaryPool _ _ -> True
            _ -> False
       in assertEqual "once, whole" [AddNetworkRule wholeAddition] [step | step@(AddNetworkRule _) <- steps]
            `andThen` assertEqual "after the last entry of the group" [True] [isOrdinaryComDeny before | (before, AddNetworkRule _) <- pairs]
            `andThen` assertEqual "before the first account" [MakeAccount (ordinarySlot 1) (newPasswordOf (ordinarySlot 1))] [after | (AddNetworkRule _, after) <- pairs]
            `andThen` assertEqual "none without the ordinary pool" [] [step | step@(AddNetworkRule _) <- fromRight [] (installPlan passwordFile (passwordsForPools [(FixedOutputPool, 1)]) emptySurvey)]
            `andThen` assertEqual "the principals are the plan's" driverPrincipals (planPrincipals (Plan Map.empty [] steps)),
    runTest "an install adds exactly the parts the engine lacks and replaces the filters whose principals are stale, and none where the rule is whole and current" $
      let whole = completeRule groupSid driverPrincipals
          planned survey = [addition | AddNetworkRule addition <- fromRight [] (installPlan passwordFile (passwordsFor 1) survey)]
          permit = RuleFilter AcceptV6 PermitOthers
          block = RuleFilter AcceptV6 BlockGroup
          lacking = whole {rsSublayer = False, rsFilters = Map.delete permit (Map.delete block (rsFilters whole))}
          changed = whole {rsFilters = Map.insert (RuleFilter ConnectV4 BlockGroup) FilterChanged (rsFilters whole)}
          stale = RuleFilter ConnectV4 BlockGroup
          withStale = whole {rsFilters = Map.insert stale (FilterStands groupSid otherPrincipals) (rsFilters whole)}
       in assertEqual "whole" [] (planned (installedSurvey [1]))
            `andThen` assertEqual "none of it" [wholeAddition] (planned emptySurvey)
            `andThen` assertEqual "the sub-layer and the pair of a layer" [RuleAddition (RuleParts False True (Set.fromList [permit, block])) Set.empty driverPrincipals] (planned (installedSurvey [1]) {svNetwork = Right lacking})
            `andThen` assertEqual "a filter that was changed is not added over" [] (planned (installedSurvey [1]) {svNetwork = Right changed})
            `andThen` assertEqual "a filter with other principals is replaced" [RuleAddition noParts (Set.singleton stale) driverPrincipals] (planned (installedSurvey [1]) {svNetwork = Right withStale})
            `andThen` assertEqual "every filter, where the driver allows others now" [RuleAddition noParts (Set.fromList allFilters) otherPrincipals] (planned (installedSurvey [1]) {svPrincipals = Right otherPrincipals})
            `andThen` assertEqual "the order of the principals is no change" [] (planned (installedSurvey [1]) {svPrincipals = Right (reverse driverPrincipals)}),
    runTest "an install is refused where the engine cannot be asked, where the principals cannot be read, and where a part of the rule was changed, names another group or has a fault, naming why, and plans nothing" $
      let reason = "the Windows Filtering Platform cannot be asked about nova-nix's network rule"
          unread = "who may open the socket driver cannot be read"
          whole = completeRule groupSid driverPrincipals
          changed = emptyRule {rsFilters = Map.fromList [(RuleFilter ConnectV6 BlockGroup, FilterChanged)]}
          stale = whole {rsFilters = Map.insert (RuleFilter AcceptV4 BlockGroup) (FilterStands groupSid otherPrincipals) (rsFilters whole)}
          refusalsWith rule = refusalsOf (installPlan passwordFile (passwordsFor 1) (installedSurvey [1]) {svNetwork = rule})
          faulty fault = whole {rsFaults = Set.singleton fault}
          counts = [length (filter (T.isSuffixOf "of nova-nix's network rule; 'nova-nix daemon uninstall' removes it") (refusalsWith (Right (faulty (container, fault))))) | container <- [minBound .. maxBound], fault <- [minBound .. maxBound]]
       in assertEqual "no engine" [reason] (refusalsOf (installPlan passwordFile (passwordsFor 1) emptySurvey {svNetwork = Left reason}))
            `andThen` assertEqual "the fixed-output pool alone needs none" True (isRight (installPlan passwordFile (passwordsForPools [(FixedOutputPool, 1)]) emptySurvey {svNetwork = Left reason, svPrincipals = Left unread}))
            `andThen` assertEqual "no principals, for a rule to add" [unread] (refusalsOf (installPlan passwordFile (passwordsFor 1) emptySurvey {svPrincipals = Left unread}))
            `andThen` assertEqual "no principals, for a rule that is there, which they say is current or not" [unread] (refusalsOf (installPlan passwordFile (passwordsFor 1) (installedSurvey [1]) {svPrincipals = Left unread}))
            `andThen` assertEqual "a filter that was changed" True (mentions "outgoing IPv6 connections" (refusalsWith (Right changed)))
            `andThen` assertEqual "another group's, each layer's permit and block" (length allFilters) (length (filter (T.isInfixOf "names the group with the SID") (refusalsWith (Right (completeRule foreignSid driverPrincipals)))))
            `andThen` assertEqual "the group's own" [] (refusalsWith (Right whole))
            `andThen` assertEqual "other principals in one filter are replaced and not refused" [] (refusalsWith (Right stale))
            `andThen` assertEqual "each fault of a container, once, with what to do" (replicate (length counts) 1) counts
            `andThen` assertEqual "the group is not there yet, and filters name a group that is gone" (length allFilters) (length (refusalsOf (installPlan passwordFile (passwordsFor 1) emptySurvey {svNetwork = Right whole})))
            `andThen` assertEqual "nothing is planned" True (isLeft (installPlan passwordFile (passwordsFor 1) emptySurvey {svNetwork = Right changed})),
    runTest "an uninstall removes every part of the rule under its keys, a changed filter too, after the accounts and before the group, and nothing where there is none or the engine cannot be asked" $
      let held = RuleSurvey True True Set.empty (Map.fromList [(RuleFilter ConnectV4 BlockGroup, FilterChanged), (RuleFilter AcceptV6 PermitOthers, FilterStands groupSid driverPrincipals)])
          removals rule = [action | Take action@(RemoveNetworkRule _ _) <- uninstallingActions (installedSurvey [1]) {svNetwork = rule}]
          parts = RuleParts True True (Set.fromList [RuleFilter ConnectV4 BlockGroup, RuleFilter AcceptV6 PermitOthers])
       in assertEqual "what is there" [RemoveNetworkRule (Just groupSid) parts] (removals (Right held))
            `andThen` assertEqual "only a provider" [RemoveNetworkRule (Just groupSid) (RuleParts True False Set.empty)] (removals (Right emptyRule {rsProvider = True}))
            `andThen` assertEqual "a part with a fault is removed too" [RemoveNetworkRule (Just groupSid) (RuleParts True False Set.empty)] (removals (Right emptyRule {rsProvider = True, rsFaults = Set.singleton (RuleProvider, FaultDisabled)}))
            `andThen` assertEqual "none" [] (removals (Right emptyRule))
            `andThen` assertEqual "no engine" [] (removals (Left "the engine cannot be asked"))
            `andThen` assertEqual "after the last account and before the rights" [DeleteAccount (ordinarySlot 2) (accountSid 2), networkRemoval, RevokeAllRights OrdinaryPool groupSid] (let planned = plannedPools (uninstalling (installedSurvey [1, 2])) in drop (length planned - 3) planned)
            `andThen` assertEqual "a rule is removed whoever holds the group's name, and then names no group" (Right (uninstallKept [RemoveNetworkRule Nothing allParts] [])) (uninstallPlan (withGroup (Group foreignSid "made by hand") emptySurvey) {svNetwork = Right (completeRule groupSid driverPrincipals)}),
    runTest "an uninstall is refused where the engine cannot be asked and the network rule may be there, which is where the ordinary pool's group or an account of it is nova-nix's, whether or not the group holds a right, and not where neither is, or the engine answers, or the machine is a domain controller" $
      let reason = "the Windows Filtering Platform cannot be asked about nova-nix's network rule"
          unasked survey = survey {svNetwork = Left reason}
          oneAccount = onPool OrdinaryPool (\surveyed -> surveyed {psAccounts = Map.singleton 1 (ownAccountOf (ordinarySlot 1))}) emptySurvey
          keptByUninstall = afterUninstall (uninstallPlan (installedSurvey [1])) (installedSurvey [1])
       in assertEqual "an installed machine" True (maybe False (T.isInfixOf reason) (uninstallRefusal (unasked (installedSurvey [1]))))
            `andThen` assertEqual "it says what to do" True (maybe False (T.isInfixOf "start the Base Filtering Engine service and run uninstall again") (uninstallRefusal (unasked (installedSurvey [1]))))
            `andThen` assertEqual "a group of ours that holds a right" True (isJust (uninstallRefusal (unasked (withRights [BatchLogon] (withGroup ownGroup emptySurvey)))))
            `andThen` assertEqual "an account of ours with no group" True (isJust (uninstallRefusal (unasked oneAccount)))
            `andThen` assertEqual "a group of ours that holds no right and has no account, since an install undone that could not remove the rule took its rights back, and a policy can take them" True (isJust (uninstallRefusal (unasked (withGroup ownGroup emptySurvey))))
            `andThen` assertEqual "the machine an uninstall that names no store leaves, whose group holds nothing" (Just ownGroup, True) (fmap psGroup (Map.lookup OrdinaryPool (svPools keptByUninstall)), isJust (uninstallRefusal (unasked keptByUninstall)))
            `andThen` assertEqual "a machine with none of it" Nothing (uninstallRefusal (unasked emptySurvey))
            `andThen` assertEqual "a group that is not ours" Nothing (uninstallRefusal (unasked (withRights [BatchLogon] (withGroup (Group foreignSid "made by hand") emptySurvey))))
            `andThen` assertEqual "the fixed-output pool alone" Nothing (uninstallRefusal (unasked (installedPools [(FixedOutputPool, [1])])))
            `andThen` assertEqual "an engine that answers" Nothing (uninstallRefusal (installedSurvey [1]))
            `andThen` assertEqual "a domain controller" Nothing (uninstallRefusal (unasked (installedSurvey [1])) {svDomain = DomainController}),
    runTest "an uninstall is refused where the store it names has a directory that is not there or cannot be read and a group of the build accounts is nova-nix's, and not where none is, or the directory was read, or no store is named, or the machine is a domain controller" $
      let refusal survey = uninstallRefusal survey {svStore = StoreAt storeDirectory Nothing}
          says needle = maybe False (T.isInfixOf needle)
       in assertEqual "it names the directory" True (says "the store's directory /nix/store is not there or cannot be read" (refusal (installedSurvey [1])))
            `andThen` assertEqual "it names both groups, and what shows whether the store has entries for them" True (says "nothing shows whether the store still has entries for the groups nixbld and nixfod, which an uninstall deletes" (refusal (installedBothSurvey [1] [1])))
            `andThen` assertEqual "it names only the group that is nova-nix's" True (says "entries for the group nixbld, which an uninstall deletes" (refusal (installedSurvey [1])) && not (says "nixfod" (refusal (installedSurvey [1]))))
            `andThen` assertEqual "the fixed-output group alone" True (says "entries for the group nixfod, which an uninstall deletes" (refusal (installedPools [(FixedOutputPool, [1])])) && not (says "nixbld" (refusal (installedPools [(FixedOutputPool, [1])]))))
            `andThen` assertEqual "it says what to do" True (says "name the store the service serves, or make an empty directory there if the store is gone, and run uninstall again" (refusal (installedSurvey [1])))
            `andThen` assertEqual "a group with no account" True (isJust (refusal (withGroup ownGroup emptySurvey)))
            `andThen` assertEqual "an account of ours with no group, whose store has no group to name" Nothing (refusal (onPool OrdinaryPool (\surveyed -> surveyed {psAccounts = Map.singleton 1 (ownAccountOf (ordinarySlot 1))}) emptySurvey))
            `andThen` assertEqual "a group that is not ours" Nothing (refusal (withGroup (Group foreignSid "made by hand") emptySurvey))
            `andThen` assertEqual "a machine with none of it" Nothing (refusal emptySurvey)
            `andThen` assertEqual "a directory that was read" Nothing (uninstallRefusal (withStore (Just (storeDirectorySecurity [], False)) (installedSurvey [1])))
            `andThen` assertEqual "no store is named" Nothing (uninstallRefusal (installedSurvey [1]))
            `andThen` assertEqual "a domain controller" Nothing (refusal (installedSurvey [1]) {svDomain = DomainController}),
    runTest "the undo of the step that adds the rule removes what the step made, by the group's SID, and nothing where it made nothing" $
      let made = RuleParts True False (Set.fromList [RuleFilter ConnectV4 PermitOthers, RuleFilter AcceptV4 BlockGroup])
          adding = AddNetworkRule wholeAddition
       in assertEqual "what it made" [Reverse (RemoveNetworkRule (Just groupSid) made)] (undoStep (Just groupSid) (RuleMade made) adding)
            `andThen` assertEqual "no group is known" [Reverse (RemoveNetworkRule Nothing made)] (undoStep Nothing (RuleMade made) adding)
            `andThen` assertEqual "it made nothing" [] (undoStep (Just groupSid) (RuleMade noParts) adding)
            `andThen` assertEqual "it failed having done nothing" [] (undoStep (Just groupSid) Unchanged adding),
    runTest "a step after the rule that fails removes the rule before the group is deleted, and a rule that cannot be removed leaves the group in place" $
      let account = MakeAccount (ordinarySlot 1) (passwordOf 1)
          adding = AddNetworkRule wholeAddition
          steps = [MakeGroup OrdinaryPool, adding, account]
          (result, trace) = runWith Nothing (failingAt account Unchanged) (const False) steps
          (stranded, _) = runWith Nothing (failingAt account Unchanged) (== networkRemoval) steps
       in assertEqual "in that order" [stepped (MakeGroup OrdinaryPool), stepped adding, stepped account, acted networkRemoval, deletedGroup OrdinaryPool groupSid] trace
            `andThen` assertEqual "it failed" True (isLeft result)
            `andThen` assertEqual "the group is left, with its SID" True (either (T.isInfixOf ("the group nixbld (" <> sidText groupSid <> ") was left in place")) (const False) stranded),
    runTest "what is missing and what is there of the rule are what the engine's filters say, and the rule holds for a group where nothing is missing, nothing is at fault and every filter allows what the socket driver does" $
      let whole = completeRule groupSid driverPrincipals
          withFilter filt state = whole {rsFilters = Map.insert filt state (rsFilters whole)}
          gapOf = ruleGap groupSid driverPrincipals
          faultMessages = [gapOf whole {rsFaults = Set.singleton (container, fault)} | container <- [minBound .. maxBound], fault <- [minBound .. maxBound]]
       in assertEqual "an engine with none" allParts (missingParts emptyRule)
            `andThen` assertEqual "none is there" noParts (presentParts emptyRule)
            `andThen` assertEqual "a whole rule lacks none" noParts (missingParts whole)
            `andThen` assertEqual "and has every part" allParts (presentParts whole)
            `andThen` assertEqual "the whole rule is a gap of none" Nothing (gapOf whole)
            `andThen` assertEqual "a missing filter is named" (Just "the block filter for incoming IPv6 connections is missing") (gapOf whole {rsFilters = Map.delete (RuleFilter AcceptV6 BlockGroup) (rsFilters whole)})
            `andThen` assertEqual "a missing bind filter is named" (Just "the permit filter for local IPv4 addresses bound is missing") (gapOf whole {rsFilters = Map.delete (RuleFilter BindV4 PermitOthers) (rsFilters whole)})
            `andThen` assertEqual "a changed filter is named" (Just "the permit filter for outgoing IPv4 connections was changed") (gapOf (withFilter (RuleFilter ConnectV4 PermitOthers) FilterChanged))
            `andThen` assertEqual "a rule that names another group is a gap in each filter" (length allFilters) (length (T.splitOn ", " (fromMaybe "" (gapOf (completeRule foreignSid driverPrincipals)))))
            `andThen` assertEqual "a missing provider and sub-layer are named" (Just "the provider is missing, the sub-layer is missing") (gapOf whole {rsProvider = False, rsSublayer = False})
            `andThen` assertEqual "a filter that allows what the driver no longer does is told" (Just "the block filter for incoming IPv4 connections allows other principals than the socket driver does now") (gapOf (withFilter (RuleFilter AcceptV4 BlockGroup) (FilterStands groupSid otherPrincipals)))
            `andThen` assertEqual "the same rule is a gap where the driver allows others" True (isJust (ruleGap groupSid otherPrincipals whole))
            `andThen` assertEqual "a disabled provider is named" (Just "the provider is disabled, which the filtering platform does at startup to a provider whose service does not start automatically") (gapOf whole {rsFaults = Set.singleton (RuleProvider, FaultDisabled)})
            `andThen` assertEqual "a provider of another service is named" (Just ("the provider does not name the service " <> serviceName)) (gapOf whole {rsFaults = Set.singleton (RuleProvider, FaultService)})
            `andThen` assertEqual "a sub-layer of another weight is named" (Just "the sub-layer does not have the highest weight") (gapOf whole {rsFaults = Set.singleton (RuleSublayer, FaultWeight)})
            `andThen` assertEqual "each fault has a message of its own" (length faultMessages) (Set.size (Set.fromList faultMessages))
            `andThen` assertEqual "no refusal for an engine with none, for a group that is there" [] (ruleRefusals (Just groupSid) emptyRule),
    runTest "the machine's setting that puts Everyone in the token of an anonymous logon is a refusal that names the setting and what to set it to, and no refusal where it is off" $
      let refusal = fromMaybe "" (anonymousGap True)
       in assertEqual "off" Nothing (anonymousGap False)
            `andThen` assertEqual "on is a refusal" True (isJust (anonymousGap True))
            `andThen` assertEqual "it names the setting" True (T.isInfixOf "EveryoneIncludesAnonymous" refusal)
            `andThen` assertEqual "it names the key" True (T.isInfixOf "HKLM\\SYSTEM\\CurrentControlSet\\Control\\Lsa" refusal)
            `andThen` assertEqual "it says what to do" True (T.isInfixOf "set it to 0" refusal),
    runTestM "a part is missing or is there, and never both: the engine's survey is told apart by the parts, whatever state each is in" $
      property $
        QC.forAll anyRuleGen $ \rule ->
          let missing = missingParts rule
              there = presentParts rule
           in QC.conjoin
                [ QC.counterexample "the provider" (partProvider missing /= partProvider there),
                  QC.counterexample "the sub-layer" (partSublayer missing /= partSublayer there),
                  QC.counterexample "the filters are told apart" (Set.disjoint (partFilters missing) (partFilters there)),
                  QC.counterexample "and cover every filter" (partFilters missing <> partFilters there QC.=== Set.fromList allFilters),
                  QC.counterexample "a rule has no gap exactly where nothing is missing, nothing is at fault and every filter is what an install adds for the driver's principals" (isNothing (ruleGap groupSid driverPrincipals rule) == (isNoParts missing && Set.null (rsFaults rule) && standsFor driverPrincipals rule))
                ],
    runTestM "a filter is stale exactly where it stands with principals other than the driver's, whatever their order, and a filter that does not stand is never stale" $
      property $
        QC.forAll ((,) <$> anyRuleGen <*> QC.shuffle driverPrincipals) $ \(rule, reordered) ->
          let wanted = Set.fromList [filt | (filt, state) <- Map.toList (rsFilters rule), isStandingWith otherPrincipals state]
           in QC.conjoin
                [ staleFilters driverPrincipals rule QC.=== wanted,
                  QC.counterexample "the order of the principals is no change" (staleFilters reordered rule QC.=== wanted),
                  QC.counterexample "a rule is not stale for the principals it holds" (staleFilters otherPrincipals rule QC.=== Set.fromList [filt | (filt, state) <- Map.toList (rsFilters rule), isStandingWith driverPrincipals state])
                ],
    runTestM "an install over any state of the rule that is not refused leaves it whole for the group, and installing again adds none" $
      property $
        QC.forAll installedGen $ \survey ->
          case installPlan passwordFile (passwordsFor 1) survey of
            Left refusals -> QC.counterexample (show refusals) False
            Right steps ->
              let installed = applySteps steps survey
               in (svNetwork installed QC.=== Right (completeRule groupSid driverPrincipals))
                    QC..&&. ([step | step@(AddNetworkRule _) <- fromRight [] (installPlan passwordFile (passwordsFor 1) installed)] QC.=== [])
  ]

-- | Whether every filter of the survey is what an install adds for the
-- group of these tests and these principals.
standsFor :: [Sid] -> RuleSurvey -> Bool
standsFor principals = all (== FilterStands groupSid principals) . Map.elems . rsFilters

-- | Whether a filter stands, naming whichever group, with these principals.
isStandingWith :: [Sid] -> FilterState -> Bool
isStandingWith principals state = case state of
  FilterStands _ held -> held == principals
  _ -> False

descriptorTests :: [IO Bool]
descriptorTests =
  [ runTest "the password file is created owned by Administrators, with a protected list that gives SYSTEM and Administrators full control, the service read access, and no one else anything" $
      assertEqual "the descriptor" ("O:S-1-5-32-544D:P(A;;0x1f01ff;;;S-1-5-18)(A;;0x1f01ff;;;S-1-5-32-544)(A;;0x120089;;;" <> sidText novaNixServiceSid <> ")") passwordFileSddl
        `andThen` assertEqual "the owner is named" True (T.isPrefixOf "O:S-1-5-32-544D:P" passwordFileSddl)
        `andThen` assertEqual "Users have no entry" False (T.isInfixOf "S-1-5-32-545" passwordFileSddl)
        `andThen` assertEqual "Everyone has no entry" False (T.isInfixOf "S-1-1-0" passwordFileSddl)
        `andThen` assertEqual "no entry is passed to anything" False (T.isInfixOf "OICI" passwordFileSddl)
  ]

-- ---------------------------------------------------------------------------
-- Where there are no Windows accounts
-- ---------------------------------------------------------------------------

-- | The refusal where there are no Windows accounts: the tests of what it
-- says run on every system but Windows, where making accounts would change
-- the machine.
refusalTests :: [IO Bool]
refusalTests =
  [ runTestM "the build accounts are refused where there are no Windows accounts" $ do
      checked <- checkBuildAccounts defaultPoolSizes "/nix/store" MakesNone Nothing
      made <- makeBuildAccounts (Plan Map.empty [] [])
      removed <- removeBuildAccounts (Uninstall [] [] (GroupsKept []))
      pure $
        assertEqual "check" True (refusedForWindows checked)
          `andThen` assertEqual "make" True (refusedForWindows made)
          `andThen` assertEqual "remove" True (refusedForWindows (either (Left . stopCause) Right removed))
  | Info.os /= windowsOs
  ]
  where
    refusedForWindows :: Either Text a -> Bool
    refusedForWindows = either (T.isInfixOf "Windows") (const False)
    windowsOs = "mingw32"

-- ---------------------------------------------------------------------------
-- Acting as each account
-- ---------------------------------------------------------------------------

-- | The flag CI's step runs the suite with, as an administrator, to run
-- 'buildAccountsLogon'.
buildAccountsLogonFlag :: String
buildAccountsLogonFlag = "--build-accounts-logon"

-- | Read the password file of the store whose directory is the first
-- argument, check that it holds the accounts of the ordinary pool 1 to the
-- number the second gives and those of the fixed-output pool 1 to the
-- number the third gives, each with a password of its own, and log each
-- account on as a batch job with its password, as the service logs a build
-- account on.  Acting as each account, it tries to create a file and a
-- directory in each of the four directories the groups are denied creating
-- in, and in a directory made for the purpose that grants Users those
-- rights, and counts the accounts that were refused with access denied in
-- the first four and not refused in the last.  It reads whether each
-- account's token holds Users.
--
-- A refusal in the four directories comes from a group's entry only
-- where an account outside the groups is let create there, so the same
-- tries are made first as such an account, a batch account made for the
-- purpose that is in Users alone, which the entries do not name.  The run
-- fails unless that account creates a file or a directory in each of the
-- four.  A kind it is refused too, as a standard user is refused a file in
-- the system drive's root, shows nothing of the entry, and is printed.
--
-- It prints each account's results and a count for each, never a
-- password, and exits with status 0 only when the baseline held and every
-- account did all of it.
buildAccountsLogon :: [String] -> IO ()
#if defined(mingw32_HOST_OS)
buildAccountsLogon args = case args of
  [store, ordinary, fixedOutput] | Just ordinaryCount <- readMaybe ordinary, Just fixedOutputCount <- readMaybe fixedOutput -> do
    bytes <- BS.readFile (Accounts.passwordFilePath store)
    case parsePasswordFile bytes of
      Left problem -> putStrLn (buildAccountsLogonFlag <> ": " <> T.unpack problem) >> exitFailure
      Right entries -> do
        denied <- traverse Accounts.denyDirectory allDenyTargets
        public <- Accounts.denyDirectory PublicFolder
        let control = public </> controlName
            slots = map fst entries
            distinct = Set.size (Set.fromList (map (passwordText . snd) entries)) == length entries
        baseline <- probeBaseline denied
        outcomes <- withControl control (mapM (actAs (length denied) (denied <> [control])) entries)
        let total = length entries
            counted label selected = putStrLn (buildAccountsLogonFlag <> ": " <> show (length (filter selected outcomes)) <> "/" <> show total <> " " <> label)
        counted "logged on" loggedOn
        counted "hold Users" holdsUsers
        unless (baselinePassed baseline) exitFailure
        counted "refused creating a file and a directory in the four denied directories" refusedDenied
        counted "created in the directory that grants Users the right" createdControl
        unless (slots == slotsOf [(OrdinaryPool, ordinaryCount), (FixedOutputPool, fixedOutputCount)]) (putStrLn (buildAccountsLogonFlag <> ": the file does not hold the accounts " <> expectedAccounts ordinaryCount fixedOutputCount) >> exitFailure)
        unless distinct (putStrLn (buildAccountsLogonFlag <> ": two accounts have one password") >> exitFailure)
        unless (all passedAll outcomes) exitFailure
  _ -> putStrLn (buildAccountsLogonFlag <> ": expected the store's directory and the number of accounts of each pool") >> exitFailure

-- | Which accounts the password file is to hold, in words.
expectedAccounts :: Int -> Int -> String
expectedAccounts ordinary fixedOutput = T.unpack (slotName (ordinarySlot 1)) <> " to " <> T.unpack (slotName (ordinarySlot ordinary)) <> " and " <> T.unpack (slotName (fixedOutputSlot 1)) <> " to " <> T.unpack (slotName (fixedOutputSlot fixedOutput))

-- | What one account did when it acted.
data Outcome = Outcome
  { loggedOn :: !Bool,
    holdsUsers :: !Bool,
    refusedDenied :: !Bool,
    createdControl :: !Bool
  }

-- | Whether an account did everything it should.
passedAll :: Outcome -> Bool
passedAll outcome = loggedOn outcome && holdsUsers outcome && refusedDenied outcome && createdControl outcome

-- | The name of the directory that grants Users the right to create in
-- it, made in the public profile's folder for the run.
controlName :: FilePath
controlName = "nova-nix-creation-control"

-- | The descriptor of that directory: SYSTEM and Administrators full
-- control, passed on to what is created in it, and Users the rights to
-- create a file and a directory.  Without the passing on, what an account
-- creates there takes the account's default access list, which does not
-- name Administrators, and the run could not remove it before the next
-- account tries the same names.
controlSddl :: String
controlSddl = "D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;;0x6;;;BU)"

-- | @ERROR_ACCESS_DENIED@ (winerror.h), the error a creation that an entry
-- refuses answers.
errorAccessDenied :: CULong
errorAccessDenied = 5

-- | Run an action with the directory that grants Users the right to create
-- in it made at the path, and remove it afterwards.
withControl :: FilePath -> IO a -> IO a
withControl control = bracket_ make (removePathForcibly control)
  where
    make = do
      removePathForcibly control
      code <- withCWString control (withCWString controlSddl . c_directory_with_sddl)
      when (code /= 0) (ioError (userError ("making " <> control <> " failed, error " <> show code)))

-- | The name of the account the probes are made as first, outside the
-- group of the build accounts.
baselineName :: String
baselineName = "nova-nix-baseline"

-- | What the account outside the group did in the denied directories:
-- whether it logged on, and for each directory whether it created a file
-- and a directory there.
data Baseline = Baseline
  { baselineLoggedOn :: !Bool,
    -- | Each denied directory with what the account created in it, a file
    -- and a directory.
    baselineCreated :: ![(FilePath, (Bool, Bool))]
  }

-- | Make the account that is outside the group, a batch account in Users
-- alone, probe the denied directories as it, and remove it, which is also
-- done first, for one an earlier run left.  Only CI's step runs it, on a
-- runner that is thrown away.
probeBaseline :: [FilePath] -> IO Baseline
probeBaseline directories = withCWString baselineName $ \name ->
  bracket_ (removeBaseline name) (removeBaseline name) $
    alloca $ \passwordOut -> alloca $ \failedOut -> do
      made <- c_account_make name passwordOut failedOut
      when (made /= 0) (ioError (userError ("making " <> baselineName <> " failed, error " <> show made)))
      secret <- peek passwordOut
      (code, _, errors) <- probeAs name secret directories `finally` c_local_free secret
      let created = [(directory, (file == 0, folder == 0)) | (directory, (file, folder)) <- zip directories (pairsOf errors)]
          baseline = Baseline (code == 0) created
      putStrLn (baselineName <> ": " <> (if code == 0 then "logged on as a batch job outside the group; created a file and a directory in " <> unwords [directory <> " " <> show (file, folder) | (directory, (file, folder)) <- created] else "logon or probe failed, error " <> show code))
      pure baseline
  where
    pairsOf (file : folder : rest) = (file, folder) : pairsOf rest
    pairsOf _ = []

-- | Remove the baseline account, which is no failure where it is not there.
removeBaseline :: CWString -> IO ()
removeBaseline name = alloca $ \failedOut -> do
  code <- c_account_remove name failedOut
  when (code /= 0) (ioError (userError ("removing " <> baselineName <> " failed, error " <> show code)))

-- | Whether the baseline shows what the run needs it to: the account logged
-- on and created something in every denied directory, so that a refusal of
-- a build account there is the group's entry.  Where it created only one
-- of a file and a directory, the refusal of the other kind is not told
-- from the directory's own.
baselinePassed :: Baseline -> Bool
baselinePassed baseline = baselineLoggedOn baseline && all anywhere (baselineCreated baseline)
  where
    anywhere (_, (file, folder)) = file || folder

-- | Log the account at the name on with the password, act as it in the
-- directories, and give the answer of the logon, whether its token holds
-- Users, and for each directory the error of creating a file and a
-- directory in it, which are 0 where it was made.
probeAs :: CWString -> CWString -> [FilePath] -> IO (CULong, Bool, [CULong])
probeAs name secret directories =
  withMany withCWString directories $ \cDirectories ->
    withArrayLen cDirectories $ \size array ->
      withArray (replicate (2 * size) 0) $ \errorsOut -> alloca $ \memberOut -> do
        answered <- c_batch_creation name secret array (fromIntegral size) errorsOut memberOut
        codes <- peekArray (2 * size) errorsOut
        inUsers <- peek memberOut
        pure (answered, inUsers /= 0, codes)

-- | Log the account on, act as it in the directories, the first of the
-- given count being the ones that are denied, and print and give what it
-- did.
actAs :: Int -> [FilePath] -> (Slot, Password) -> IO Outcome
actAs deniedCount directories (slot, password) = do
  (code, member, errors) <-
    withCWString (T.unpack (slotName slot)) $ \name ->
      withCWString (T.unpack (passwordText password)) $ \secret ->
        probeAs name secret directories
  let (deniedErrors, controlErrors) = splitAt (2 * deniedCount) errors
      outcome =
        Outcome
          { loggedOn = code == 0,
            holdsUsers = code == 0 && member,
            refusedDenied = code == 0 && all (== errorAccessDenied) deniedErrors,
            createdControl = code == 0 && all (== 0) controlErrors
          }
  putStrLn (T.unpack (slotName slot) <> ": " <> (if code == 0 then "logged on as a batch job; token holds Users: " <> show member <> "; creating in the denied directories answered " <> show deniedErrors <> "; in the directory that grants Users the right " <> show controlErrors else "logon or probe failed, error " <> show code))
  pure outcome

-- A logon waits on the security authority, so it is a safe call.
foreign import ccall safe "nova_test_batch_creation"
  c_batch_creation :: CWString -> CWString -> Ptr CWString -> CULong -> Ptr CULong -> Ptr CInt -> IO CULong

foreign import ccall safe "nova_test_directory_with_sddl"
  c_directory_with_sddl :: CWString -> CWString -> IO CULong

-- The account the probes are made as first.
foreign import ccall safe "nova_test_account_make"
  c_account_make :: CWString -> Ptr CWString -> Ptr CString -> IO CULong

foreign import ccall safe "nova_test_account_remove"
  c_account_remove :: CWString -> Ptr CString -> IO CULong

-- Releases the password the call that makes the account allocated.
foreign import ccall unsafe "nova_test_local_free"
  c_local_free :: CWString -> IO ()
#else
buildAccountsLogon _ = exitFailure
#endif

-- ---------------------------------------------------------------------------
-- The walk down to the state directory
-- ---------------------------------------------------------------------------

-- | The flag CI's step runs the suite with to run 'buildAccountsWalk'.
buildAccountsWalkFlag :: String
buildAccountsWalkFlag = "--build-accounts-walk"

-- | Make three trees in the directory the argument names, which must not
-- exist, and read the password file of each as 'Accounts.passwordFileState'
-- does alone, so that what refuses is the walk down to the state directory
-- and not a check of the handover before it:
--
--   * a tree of plain directories, whose file is found;
--   * a tree whose store directory is a junction to a directory that holds
--     the file, which is a link on the walk and is not opened through;
--   * a tree whose state directory is a junction to a directory that holds
--     the file, likewise.
--
-- It then asks the calls that open an entry of a directory and rename a
-- file for names that are not one name of a directory, with a backslash, a
-- slash or a colon in them or none at all, and for the names that are one,
-- which are not refused for it, and makes directories by name: one in a
-- directory, one in a directory just made through its handle, and none
-- where a directory, a file or a junction is.  It also hands stores to the
-- service: one that does not exist, which is made, and ones where a store
-- directory appears after the check or another account owns the directory
-- found, which are refused with nothing changed.
--
-- It prints a line for each check, and exits with status 0 only when every
-- one held.  The directory is removed afterwards, the junctions first, so
-- that nothing is deleted through one.
buildAccountsWalk :: [String] -> IO ()
#if defined(mingw32_HOST_OS)
buildAccountsWalk args = case args of
  [scratch] -> do
    existing <- doesPathExist scratch
    when existing (putStrLn (buildAccountsWalkFlag <> ": " <> scratch <> " exists already") >> exitFailure)
    checks <- (concat <$> sequence [walkChecks scratch, nameChecks scratch, madeDirectoryChecks scratch, storeChecks scratch, realPathChecks scratch, spellingChecks scratch, listingChecks scratch]) `finally` removeWalkTrees scratch
    mapM_ (\(label, held) -> putStrLn (buildAccountsWalkFlag <> ": " <> (if held then "ok " else "FAILED ") <> label)) checks
    unless (all snd checks) exitFailure
  _ -> putStrLn (buildAccountsWalkFlag <> ": expected the directory to make the trees in") >> exitFailure

-- | The directory of the trees whose store directory is a junction, the
-- one of those whose state directory is, and the plain one.
storeLinkTree, stateLinkTree, plainTree :: FilePath -> FilePath
storeLinkTree scratch = scratch </> "store-link"
stateLinkTree scratch = scratch </> "state-link"
plainTree scratch = scratch </> "plain"

-- | The directories a junction of the trees leads to.
storeTarget, stateTarget :: FilePath -> FilePath
storeTarget scratch = scratch </> "store-target"
stateTarget scratch = scratch </> "state-target"

-- | The name the store directory has in each tree.
walkStoreName :: FilePath
walkStoreName = "store"

-- | A password file as an install writes it, for a tree to hold.
walkPasswordFile :: BS.ByteString
walkPasswordFile = renderPasswordFile (entriesOf 1)

-- | Make a directory and the password file in it.
plantPasswordFile :: FilePath -> IO ()
plantPasswordFile directory = do
  createDirectoryIfMissing True directory
  BS.writeFile (directory </> Accounts.passwordFileName) walkPasswordFile

-- | Make a junction at the path that leads to the directory.  @mklink@ is
-- built into cmd, so the command goes through 'Proc.callCommand', which
-- hands cmd the line as it is written: 'Proc.callProcess' escapes an
-- argument's quotes with backslashes, which cmd does not read.
makeJunction :: FilePath -> FilePath -> IO ()
makeJunction link target =
  Proc.callCommand ("mklink /J \"" <> link <> "\" \"" <> target <> "\"")

-- | The junctions of the trees, which are removed as themselves.
junctionsOf :: FilePath -> [FilePath]
junctionsOf scratch = [storeLinkTree scratch </> walkStoreName, Accounts.stateDirectory (stateLinkTree scratch </> walkStoreName), madeTree scratch </> madeLinkName, realLink scratch]

-- | Remove the trees, each junction as itself first.
removeWalkTrees :: FilePath -> IO ()
removeWalkTrees scratch = do
  existing <- filterM doesPathExist (junctionsOf scratch)
  mapM_ removeDirectoryLink existing
  mapM_ removePathForcibly [scratch, rootedRoot scratch, driveStoreDirectory scratch, substRoot scratch, spelledRoot scratch, listingRoot scratch]

-- | What reading the password file of each tree found, and whether it is
-- what the walk is to find.
walkChecks :: FilePath -> IO [(String, Bool)]
walkChecks scratch = do
  let plainStore = plainTree scratch </> walkStoreName
      viaStore = storeLinkTree scratch </> walkStoreName
      viaState = stateLinkTree scratch </> walkStoreName
  plantPasswordFile (Accounts.stateDirectory plainStore)
  plantPasswordFile (Accounts.stateDirectory (storeTarget scratch))
  createDirectoryIfMissing True (storeLinkTree scratch)
  makeJunction viaStore (storeTarget scratch)
  plantPasswordFile (stateTarget scratch)
  createDirectoryIfMissing True viaState
  makeJunction (Accounts.stateDirectory viaState) (stateTarget scratch)
  plain <- Accounts.passwordFileState (Accounts.passwordFilePath plainStore)
  storeLinked <- Accounts.passwordFileState (Accounts.passwordFilePath viaStore)
  stateLinked <- Accounts.passwordFileState (Accounts.passwordFilePath viaState)
  pure
    [ ("a tree of plain directories is walked and its password file found", isPresent plain),
      ("a store directory that is a junction is not opened through", storeLinked == StateNotADirectory),
      ("a state directory that is a junction is not opened through", stateLinked == StateNotADirectory)
    ]
  where
    isPresent state = case state of
      FilePresent _ -> True
      _ -> False

-- | The directory the made-directory checks make in, and the directory its
-- junction leads to.
madeTree, madeTarget :: FilePath -> FilePath
madeTree scratch = scratch </> "made"
madeTarget scratch = scratch </> "made-target"

-- | The names the made-directory checks make, and find taken: a directory
-- made by its name, the outer and the inner directory of a pair, a
-- directory that is there, a file that is there, and a junction.
madeName, outerName, innerName, madeTakenDirectory, madeTakenFile, madeLinkName :: FilePath
madeName = "by-name"
outerName = "outer"
innerName = "inner"
madeTakenDirectory = "taken-directory"
madeTakenFile = "taken-file"
madeLinkName = "link"

-- | The contents of the file the made-directory checks find in the way.
madeFileContents :: BS.ByteString
madeFileContents = "kept"

-- | The descriptor, in SDDL, the made-directory checks give each directory:
-- what an install gives a store's directory where the machine has no build
-- accounts, with the owner Administrators, which an elevated process may
-- assign.
madeSddl :: Text
madeSddl = madeDirectorySddl StoreAccess

-- | What a directory is made for: reading its owner and access list, and its
-- attributes.
madeAccess :: CULong
madeAccess = readControlAccess .|. fileReadAttributes

-- | @READ_CONTROL@ (winnt.h), the right to read an entry's owner and access
-- list.
readControlAccess :: CULong
readControlAccess = 0x20000

-- | What making directories by name finds and does: a directory made in a
-- directory has the owner and access list of the call that made it, one
-- made inside it through its handle too, and a name that a directory, a
-- file or a junction has is refused as taken with nothing changed, nothing
-- made through the junction.
madeDirectoryChecks :: FilePath -> IO [(String, Bool)]
madeDirectoryChecks scratch = do
  let tree = madeTree scratch
  createDirectoryIfMissing True (tree </> madeTakenDirectory)
  BS.writeFile (tree </> madeTakenDirectory </> victimName) madeFileContents
  BS.writeFile (tree </> madeTakenFile) madeFileContents
  createDirectoryIfMissing True (madeTarget scratch)
  makeJunction (tree </> madeLinkName) (madeTarget scratch)
  withNodeAt tree $ \parent -> withDescriptor madeSddl $ \descriptor -> do
    byName <- makeDirectory parent madeName descriptor nodeDescriptor
    nested <- join <$> makeDirectory parent outerName descriptor (\outer -> makeDirectory outer innerName descriptor nodeDescriptor)
    innerThere <- doesDirectoryExist (tree </> outerName </> innerName)
    heldBefore <- withEntry parent readControlAccess madeTakenDirectory nodeDescriptor
    directoryTaken <- makeDirectory parent madeTakenDirectory descriptor (const (pure ()))
    heldAfter <- withEntry parent readControlAccess madeTakenDirectory nodeDescriptor
    contentsKept <- BS.readFile (tree </> madeTakenDirectory </> victimName)
    fileTaken <- makeDirectory parent madeTakenFile descriptor (const (pure ()))
    fileKept <- BS.readFile (tree </> madeTakenFile)
    linkTaken <- makeDirectory parent madeLinkName descriptor (const (pure ()))
    madeThrough <- listDirectory (madeTarget scratch)
    linkStays <- doesDirectoryExist (tree </> madeLinkName)
    pure
      [ ("a directory made by its name has the owner and access list the call gave it", byName `holdsMade` isMade),
        ("a directory made inside one just made, through its handle, has the owner and access list the call gave it", nested `holdsMade` isMade && innerThere),
        ("making a directory where a directory is fails as taken and leaves it as it was", directoryTaken == Left errorAlreadyExists && heldAfter == heldBefore && contentsKept == madeFileContents),
        ("making a directory where a file is fails as taken and leaves it as it was", fileTaken == Left errorAlreadyExists && fileKept == madeFileContents),
        ("making a directory where a junction is fails as taken and makes nothing through it", linkTaken == Left errorAlreadyExists && null madeThrough && linkStays)
      ]
  where
    holdsMade made holds = either (const False) holds made
    isMade bytes = parseSecurityDescriptor bytes == Just (storeDirectorySecurity []) && daclProtected bytes && BS.take 2 (BS.drop controlOffset bytes) == protectedDaclControl

-- | The name of the entry that appears in a root, which holds the store's
-- directory alone.
strayName :: FilePath
strayName = "stray"

-- | The roots of the two stores the checks hand over, each beside the scratch
-- directory so that it is directly in the drive's root: the root that holds
-- a store's directory, and a store directory that is its own root.
rootedRoot, driveStoreDirectory :: FilePath -> FilePath
rootedRoot scratch = scratch <> "-rooted"
driveStoreDirectory scratch = scratch <> "-drive"

-- | The directory above the root of the store the listing checks hand over,
-- beside the scratch directory for the same reason.
listingRoot :: FilePath -> FilePath
listingRoot scratch = scratch <> "-listing"

-- | The root of the store the spelling checks hand over, beside the scratch
-- directory for the same reason, and the name its store's directory has.
spelledRoot :: FilePath -> FilePath
spelledRoot scratch = scratch <> "-spelled"

-- | The name of the spelling checks' store directory, long enough for a
-- short 8.3 name to stand for it.
spelledStoreName :: FilePath
spelledStoreName = "a-store-with-a-long-name"

-- | The short 8.3 names the spelling checks give the root and the store's
-- directory, which no name of the volume's own makes.
shortRootAlias, shortStoreAlias :: FilePath
shortRootAlias = "NVSPLR~1"
shortStoreAlias = "NVSTOR~1"

-- | The directory that stands for the root of a drive in the checks of what a
-- drive's root must let no other account do, which they change the list of.
substRoot :: FilePath -> FilePath
substRoot scratch = scratch <> "-subst"

-- | An account that is none of the user who runs the checks, Administrators,
-- SYSTEM and the service: Users, as an account that made a directory in a
-- drive's root may be.
foreignOwner :: String
foreignOwner = "S-1-5-32-545"

-- | What a handover to the service does where something takes a name it is
-- to make between its check and its write, and where another account owns
-- the directory it finds: where the store's directory appears in a root, or
-- a store directory that is its own root appears in a drive's root, the
-- handover is refused, with advice to inspect what appeared, before it has
-- handed over or made anything; the directory an account that is none of
-- the user, Administrators, SYSTEM and the service owns is refused by the
-- check of the next handover, which an owner Administrators passes.
storeChecks :: FilePath -> IO [(String, Bool)]
storeChecks scratch = do
  mapM_ removePathForcibly [rootedRoot scratch, driveStoreDirectory scratch]
  rooted <- rootedChecks (rootedRoot scratch)
  below <- belowChecks (rootedRoot scratch)
  drive <- driveChecks (driveStoreDirectory scratch)
  pure (rooted <> below <> drive)

-- | Check a handover of the store whose state directory is given and, where
-- the check passes, write it.
handOverNow :: FilePath -> IO (Either String Handed)
handOverNow state = checkHandover ToService state >>= either (pure . Left) (\plan -> handStore plan ToService state)

-- | Whether a handover was refused with a message that holds every text.
refusedSaying :: [String] -> Either String a -> Bool
refusedSaying texts = either (\message -> all (`isInfixOf` message) texts) (const False)

-- | The owner and access list of each path as the system reads them.
securityOf :: [FilePath] -> IO [(Maybe Text, Maybe Dacl)]
securityOf = traverse (\path -> (,) <$> entryOwner path <*> entryDacl path)

-- | Give the node at the path the owner given and an access entry that
-- allows that account the rights given, as an account that made it would
-- hold it.
givenTo :: String -> String -> FilePath -> IO ()
givenTo owner rights path = do
  Proc.callProcess "icacls" [path, "/setowner", "*" <> owner]
  Proc.callProcess "icacls" [path, "/grant", "*" <> owner <> ":" <> rights]

-- | A store whose root holds its directory: made by a handover, which is
-- found to make the store's directory once that is removed.  An entry that
-- appears in the root after that check fails the handover once it has made
-- the store's directory, and the failure names what it made.  Then a store
-- directory, with a file in it, that names the user appears after the check
-- of the store as it was: the handover is refused and has changed none of
-- the node's owner and access list, nor made the state directory in it.
rootedChecks :: FilePath -> IO [(String, Bool)]
rootedChecks root = do
  user <- maybe (ioError (userError "the user the checks run as has no SID")) (pure . T.unpack) =<< processUserSid
  let store = root </> walkStoreName
      state = Accounts.stateDirectory store
      file = store </> victimName
      stray = root </> strayName
  made <- handOverNow state
  removePathForcibly store
  strayed <- checkHandover ToService state
  BS.writeFile stray madeFileContents
  failedLater <- either (pure . Left) (\plan -> handStore plan ToService state) strayed
  keptMade <- traverse doesDirectoryExist [store, state]
  removePathForcibly stray
  removePathForcibly store
  replanned <- checkHandover ToService state
  let describedMaking = either (const []) (take 2 . describeInstall . installOf store) replanned
  createDirectoryIfMissing True store
  BS.writeFile file madeFileContents
  givenTo user "(OI)(CI)F" store
  givenTo user "F" file
  before <- securityOf [store, file]
  collided <- either (pure . Left) (\plan -> handStore plan ToService state) replanned
  after <- securityOf [store, file]
  inside <- listDirectory store
  kept <- BS.readFile file
  -- A store directory that passes the check, which another account's owning it
  -- since refuses before what it holds is handed over.
  removePathForcibly store
  createDirectoryIfMissing True state
  BS.writeFile file madeFileContents
  givenTo user "(OI)(CI)F" store
  givenTo user "F" file
  ownedPlan <- checkHandover ToService state
  Proc.callProcess "icacls" [store, "/setowner", "*" <> foreignOwner]
  ownedBefore <- securityOf [file]
  disowned <- either (pure . Left) (\plan -> handStore plan ToService state) ownedPlan
  ownedAfter <- securityOf [file]
  -- A store's directory missing from its root, which another directory has
  -- taken the place of since the check.
  removePathForcibly store
  swappablePlan <- checkHandover ToService state
  removePathForcibly root
  createDirectoryIfMissing True root
  swapped <- either (pure . Left) (\plan -> handStore plan ToService state) swappablePlan
  madeInSwapped <- doesPathExist store
  pure
    [ ("a store that does not exist is made by a handover, each directory inside the one before", fmap (map (map toLower) . handedMade) made == Right (map (map toLower) [root, store, state])),
      ("a store whose directory is missing from its root is found to make it", fmap planMaking replanned == Right MakesStore),
      ("an install that makes the store's directory and the state directory says it makes each, first", describedMaking == map (("making the directory " <>) . T.pack) [store, state]),
      ("a failure after the install made directories names them, says they stay and belong to the service, and says what hands them back", refusedSaying ["is not the store", "the install made " <> store <> ", " <> state <> " first, which stay and belong to the service now", "nova-nix daemon uninstall --store"] failedLater && keptMade == [True, True]),
      ("a store directory that appears after the check is refused, with advice to inspect it and remove it", refusedSaying ["appeared after the install looked at the store", "inspect it, and remove it if it is not yours"] collided),
      ("a store directory that appears after the check is neither handed over nor given a state directory", before == after && inside == [victimName] && kept == madeFileContents),
      ("a store directory whose owner changed since the check is refused before what it holds is handed over", fmap planMaking ownedPlan == Right MakesNone && refusedSaying ["belongs to " <> foreignOwner] disowned && ownedBefore == ownedAfter),
      ("a root that another directory has replaced since the check is refused before the store's directory is made in it", fmap planMaking swappablePlan == Right MakesStore && refusedSaying ["is not the directory the check of the store entered at that path", "nothing of the store has changed"] swapped && not madeInSwapped)
    ]

-- | The install of the store at the path, with no executable of its own and no
-- build accounts, over the handover plan given, as 'describeInstall' says it.
installOf :: FilePath -> HandoverPlan -> InstallPlan
installOf store plan = InstallPlan "C:\\nova-nix\\nova-nix.exe" store Nothing ServiceNotRunning plan (Plan Map.empty [] [])

-- | A store whose root and store directory are there and whose state
-- directory is not: the handover makes the state directory through the store
-- directory's handle, and where the store directory is gone since the check
-- it is refused with nothing made.  A store directory whose list lets
-- another account delete its entries is refused by the check, naming the
-- account and the right, and accepted again once that is taken away.  Then a
-- state directory, with a pool in it, that another directory has replaced
-- since the check is refused before anything in the pool is touched, and
-- the pool of one that has not is given back, the files that set a slot
-- aside removed through the pool's handle and the rest handed over.
belowChecks :: FilePath -> IO [(String, Bool)]
belowChecks root = do
  let store = root </> walkStoreName
      state = Accounts.stateDirectory store
      pool = userPoolDir state
      aside = pool </> ("slot" <> quarantineSuffix)
      kept = pool </> "kept.txt"
      away = state <> "-away"
      giving = GiveBack pool quarantineSuffix
      handBack plan = handStore plan ToService state
      directoryAside = pool </> ("directory" <> quarantineSuffix)
      linkAside = pool </> ("link" <> quarantineSuffix)
      passwords = Accounts.passwordFilePath store
      staged = passwords <> ".new"
  user <- maybe (ioError (userError "the user the checks run as has no SID")) (pure . T.unpack) =<< processUserSid
  removePathForcibly root
  _ <- handOverNow state
  removePathForcibly state
  stateMissing <- checkHandover ToService state
  stateMade <- either (pure . Left) (\plan -> handStore plan ToService state) stateMissing
  stateThere <- doesDirectoryExist state
  removePathForcibly state
  storeGoing <- checkHandover ToService state
  removePathForcibly store
  storeGone <- either (pure . Left) (\plan -> handStore plan ToService state) storeGoing
  storeRemade <- doesPathExist store
  removePathForcibly root
  _ <- handOverNow state
  Proc.callProcess "icacls" [store, "/grant", "*" <> foreignOwner <> ":(DC)"]
  deletable <- checkHandover ToService state
  Proc.callProcess "icacls" [store, "/remove:g", "*" <> foreignOwner]
  Proc.callProcess "icacls" [store, "/grant", "*" <> foreignOwner <> ":(D)"]
  deletableItself <- checkHandover ToService state
  Proc.callProcess "icacls" [store, "/remove:g", "*" <> foreignOwner]
  mended <- checkHandover ToService state
  -- The files a hand back removes first are not among what it rewrites: the
  -- check that leaves them out counts two nodes fewer than the one that does
  -- not.
  BS.writeFile passwords madeFileContents
  BS.writeFile staged madeFileContents
  backAll <- checkHandover (FromService []) state
  backWithout <- checkHandoverAfterRemoving (FromService []) [passwords, staged] state
  mapM_ removeFile [passwords, staged]
  createDirectoryIfMissing True pool
  BS.writeFile aside madeFileContents
  BS.writeFile kept madeFileContents
  givenTo user "F" aside
  givenTo user "F" kept
  plainPlan <- checkHandover ToService state
  poolPlan <- checkHandoverGivingBack giving state
  asideKept <- doesPathExist aside
  let describedGiving = either (const []) (take 2 . describeInstall . installOf store) poolPlan
      handing = either (const "") (\plan -> "handing " <> describeEntries (planNodes plan) <> " of the store " <> T.pack store <> " to the service") poolPlan
  -- An entry of the user that is no plain allow entry is one a handover
  -- refuses, and the install removes this file before it walks it.
  Proc.callProcess "icacls" [aside, "/deny", "*" <> user <> ":(WD)"]
  refusedPlain <- checkHandover ToService state
  refusedAside <- checkHandoverGivingBack giving state
  givenBack <- either (pure . Left) handBack refusedAside
  asideLeft <- doesPathExist aside
  keptLeft <- doesFileExist kept
  -- A directory under a name the give-back names is no file for the removal,
  -- which removes a directory only where it is empty: the check refuses it,
  -- and so does the pass that writes where one takes the place of a file the
  -- check named.
  createDirectoryIfMissing True directoryAside
  BS.writeFile (directoryAside </> victimName) madeFileContents
  directoryRefused <- checkHandoverGivingBack giving state
  insideKept <- doesFileExist (directoryAside </> victimName)
  removePathForcibly directoryAside
  BS.writeFile aside madeFileContents
  givenTo user "F" aside
  namedFile <- checkHandoverGivingBack giving state
  removeFile aside
  createDirectoryIfMissing True aside
  BS.writeFile (aside </> victimName) madeFileContents
  directoryTook <- either (pure . Left) handBack namedFile
  tookKept <- doesFileExist (aside </> victimName)
  removePathForcibly aside
  -- A file another process holds open without sharing its deletion cannot be
  -- opened for the removal: the check fails naming it, as the pass that
  -- writes does, and passes once the file is let go.
  BS.writeFile aside madeFileContents
  givenTo user "F" aside
  heldOpen <- withFile aside ReadMode (\_ -> try (checkHandoverGivingBack giving state))
  letGo <- checkHandoverGivingBack giving state
  removeFile aside
  -- A link is removed as itself, and what it leads to is left as it is.
  linked <- try (createFileLink kept linkAside) :: IO (Either IOException ())
  linkPlan <- checkHandoverGivingBack giving state
  linkGiven <- either (pure . Left) handBack linkPlan
  linkLeft <- doesPathExist linkAside
  targetLeft <- doesFileExist kept
  BS.writeFile aside madeFileContents
  replacedPlan <- checkHandoverGivingBack giving state
  renameDirectory state away
  createDirectoryIfMissing True pool
  BS.writeFile aside madeFileContents
  replaced <- either (pure . Left) handBack replacedPlan
  strangerLeft <- doesPathExist aside
  originalLeft <- doesPathExist (away </> "userpool" </> ("slot" <> quarantineSuffix))
  pure
    [ ("a state directory missing from a store directory that is there is found to make by itself", fmap planMaking stateMissing == Right MakesState),
      ("a state directory missing from a store directory that is there is made through the store directory's handle", fmap (map (map toLower) . handedMade) stateMade == Right [map toLower state] && stateThere),
      ("a store directory that is gone since the check is refused as gone, with nothing made", fmap planMaking storeGoing == Right MakesState && refusedSaying ["was there when the install looked at the store and is gone", "nothing of the store was changed"] storeGone && not storeRemade),
      ("a store directory that lets another account delete its entries is refused by the check, naming the account, the right and the state directory", refusedSaying [store <> " lets " <> foreignOwner <> " change it, granting FILE_DELETE_CHILD", "and it holds " <> state] deletable),
      ("a store directory that lets another account delete it is refused by the check, naming the account, the right and the state directory, since it can be renamed away with the state directory in it", refusedSaying [store <> " lets " <> foreignOwner <> " change it, granting DELETE", "and it holds " <> state] deletableItself),
      ("a store directory that no longer lets another account delete its entries is accepted by the check again", fmap planMaking mended == Right MakesNone),
      ("a check that leaves out the files a hand back removes first does not count them, and one that does not counts them", fmap planNodes backAll == fmap ((+ 2) . planNodes) backWithout),
      ("a check that gives back names the files that set a slot aside and does not count them, and a check that does not give back counts them", fmap planGivenBack poolPlan == Right [Given aside GivenFile] && fmap planGivenBack plainPlan == Right [] && fmap planNodes poolPlan == fmap (subtract 1 . planNodes) plainPlan),
      ("a check that gives back removes nothing", asideKept),
      ("an install that gives back says it removes each file that sets a slot aside, then how many entries it hands over", describedGiving == ["removing the file " <> T.pack aside <> ", which sets a build account aside", handing]),
      ("a file that sets a slot aside which a handover would refuse is refused by a check that does not give back and passes one that does", refusedSaying [aside, "plain allow entries only"] refusedPlain && isRight refusedAside),
      ("a check that gives back refuses a directory that has the name of a file it would remove, naming it, and removes nothing", refusedSaying [directoryAside, "is a directory"] directoryRefused && insideKept),
      ("a pass that removes the entries a plan names refuses a directory that has taken the name of a file since the check, and leaves it as it is", refusedSaying [aside, "is a directory"] directoryTook && tookKept),
      ("a check that gives back refuses an entry that another process holds open without sharing its deletion, naming it, and passes it once it is let go", either (\problem -> aside `isInfixOf` show (problem :: IOException)) (const False) heldOpen && isRight letGo),
      ("a link that sets a slot aside is named as a link, and removed as itself, with what it leads to left as it is", isRight linked && fmap planGivenBack linkPlan == Right [Given linkAside GivenLink] && fmap (take 1 . describeInstall . installOf store) linkPlan == Right ["removing the link " <> T.pack linkAside <> ", which sets a build account aside"] && isRight linkGiven && not linkLeft && targetLeft),
      ("the slots set aside are given back through the pool's handle, and the rest of the pool is handed over", isRight givenBack && not asideLeft && keptLeft),
      ("a state directory that another directory has replaced since the check is refused before its pool is touched", refusedSaying ["is not the directory the check of the store entered at that path", "nothing of the store has changed"] replaced && strangerLeft && originalLeft)
    ]

-- | A store directory that is its own root, directly in the drive's root:
-- checked while it does not exist, then given a directory, with a file in
-- it, owned by an account that is none of the user, Administrators, SYSTEM
-- and the service, which appears after that check.  The handover is refused
-- and has changed neither; the next check refuses the directory, naming its
-- owner, then, once Administrators own it, the list the drive's root passed
-- down to it, and accepts it once it has a list of its own.  A directory that
-- takes the name's place after that check is refused, and one the install
-- made is accepted by the next.
driveChecks :: FilePath -> IO [(String, Bool)]
driveChecks store = do
  let state = Accounts.stateDirectory store
      file = store </> victimName
  planned <- checkHandover ToService state
  createDirectoryIfMissing True store
  BS.writeFile file madeFileContents
  givenTo foreignOwner "F" file
  Proc.callProcess "icacls" [store, "/setowner", "*" <> foreignOwner]
  before <- securityOf [store, file]
  collided <- either (pure . Left) (\plan -> handStore plan ToService state) planned
  after <- securityOf [store, file]
  inside <- listDirectory store
  strangers <- checkHandover ToService state
  Proc.callProcess "icacls" [store, "/setowner", "*" <> T.unpack (sidText administratorsSid)]
  inherited <- checkHandover ToService state
  Proc.callProcess "icacls" ([store, "/inheritance:r", "/grant:r"] <> map (<> ":(OI)(CI)F") ["*S-1-5-18", "*S-1-5-32-544"] <> ["*S-1-5-32-545:(OI)(CI)RX"])
  administered <- checkHandover ToService state
  removePathForcibly store
  createDirectoryIfMissing True store
  replaced <- either (pure . Left) (\plan -> handStore plan ToService state) administered
  madeInReplaced <- doesPathExist state
  removePathForcibly store
  made <- handOverNow state
  again <- checkHandover ToService state
  pure
    [ ("a store directory missing from a drive root is found to make with its root", fmap planMaking planned == Right MakesRoot),
      ("a store directory that appears in a drive root after the check is refused, with advice to inspect it and remove it", refusedSaying ["appeared after the install looked at the store", "inspect it, and remove it if it is not yours"] collided),
      ("a store directory in a drive root that appears after the check is left as it was, with nothing made in it", before == after && inside == [victimName]),
      ("a store directory that another account owns is refused by the check, naming the account", refusedSaying ["belongs to " <> foreignOwner, "inspect it, and remove it if it is not yours"] strangers),
      ("a store directory that Administrators own is refused by the check for the list the drive's root passed down to it", refusedSaying ["as the handover leaves it", "lets S-1-", "if it holds no store, remove it and the install makes it"] inherited),
      ("a store directory in a drive root that has a list of its own is accepted by the check", fmap planMaking administered == Right MakesState),
      ("a store directory in a drive root that another directory has replaced since the check is refused before anything is made in it", refusedSaying ["is not the directory the check of the store entered at that path", "nothing of the store has changed"] replaced && not madeInReplaced),
      ("a store directory in a drive root that the install made is accepted by the check on a run again", fmap handedMade made == Right [store, state] && fmap planMaking again == Right MakesNone)
    ]

-- | The directory of the checks that a junction leads to, and the junction
-- that leads to it, from which a store's path is walked.
realTarget, realLink :: FilePath -> FilePath
realTarget scratch = scratch </> "real-target"
realLink scratch = scratch </> "real-link"

-- | The name of the root in the directory a junction leads to.
realRootName :: FilePath
realRootName = "root"

-- | What the install holds the path of a store to: that every directory on it,
-- from the drive's root down, is the volume's own, and that it begins with a
-- drive letter.  A drive that no volume has, a drive made by @subst@ and a
-- junction above the root are each refused, in upstream Nix's words for a
-- store behind a symlink, naming what is a link and where it leads, and an
-- extended-length path is refused as given; none makes anything.
realPathChecks :: FilePath -> IO [(String, Bool)]
realPathChecks scratch = do
  let directory = substRoot scratch
      linkedStore = realLink scratch </> realRootName </> walkStoreName
  createDirectoryIfMissing True directory
  createDirectoryIfMissing True (realTarget scratch </> realRootName)
  makeJunction (realLink scratch) (realTarget scratch)
  letter <- freeDriveLetter
  let drive = [letter, ':']
      store = drive <> "\\" <> walkStoreName
      state = Accounts.stateDirectory store
  missing <- checkHandover ToService state
  throughJunction <- checkHandover ToService (Accounts.stateDirectory linkedStore)
  madeThrough <- listDirectory (realTarget scratch </> realRootName)
  stateLinked <- checkHandover ToService (Accounts.stateDirectory (stateLinkTree scratch </> walkStoreName))
  extended <- checkHandover ToService (Accounts.stateDirectory ("\\\\?\\" <> rootedRoot scratch </> walkStoreName))
  substituted <- withSubst drive directory (checkHandover ToService state)
  pure
    [ ("a drive no volume has is refused by the check as a drive that does not exist", refusedSaying ["the drive " <> drive <> " does not exist"] missing),
      ("a drive made by subst is refused by the check as a symlink, in upstream's words, with where it leads", refusedSaying (map (map toLower) ["the path \"" <> drive <> "\\\" is a symlink; this is not allowed for the Nix store and its parent directories", "a drive letter made by subst or net use", "it leads to \"" <> directory <> "\""]) (mapLeft (map toLower) substituted)),
      ("a junction above the store's root is refused by the check as a symlink, naming it, and nothing is made through it", refusedSaying ["the path \"" <> realLink scratch <> "\" is a symlink; this is not allowed for the Nix store and its parent directories"] throughJunction && null madeThrough),
      ("a state directory that is a junction is refused by the check, since the service never opens it through a link", refusedSaying ["is a link, and the service never opens the store's state directory through one"] stateLinked),
      ("an extended-length path is refused by the check as given", refusedSaying ["begins with a drive letter", "\\\\?\\"] extended)
    ]
  where
    mapLeft convert = either (Left . convert) Right

-- | What the install does with the spelling of a store's path.  A store the
-- install made is given short 8.3 names for its root and its directory, as
-- @fsutil file setshortname@ sets them whether or not the volume makes such
-- names, and the check then runs on the store named by its directory's short
-- name, by both short names, and by none: the short names are taken for the
-- long names they stand for, so that a store named by one is found whole and
-- handed over as the same store, and no directory is made under a short
-- name.  A junction on a path keeps its name, so that the check refuses it by
-- that name; a path on a drive no volume has is left as given; and a path
-- with a part that ends in a space or a dot is refused naming the part, with
-- nothing made.
spellingChecks :: FilePath -> IO [(String, Bool)]
spellingChecks scratch = do
  let root = spelledRoot scratch
      store = root </> spelledStoreName
      state = Accounts.stateDirectory store
      shortRoot = takeDrive root </> shortRootAlias
      storeByShortName = root </> shortStoreAlias
      storeByShortNames = shortRoot </> shortStoreAlias
      linked = realLink scratch </> realRootName
      trailing name = scratch </> name </> walkStoreName
      refusedFor name = refusedSaying ["has a part, \"" <> name <> "\"", "ends in a space or a dot"]
  removePathForcibly root
  made <- handOverNow state
  named <- (&&) <$> setShortName store shortStoreAlias <*> setShortName root shortRootAlias
  spelledOnce <- longStorePath storeByShortName
  spelledBoth <- longStorePath storeByShortNames
  found <- checkHandover ToService (Accounts.stateDirectory storeByShortName)
  handed <- handOverNow (Accounts.stateDirectory storeByShortNames)
  entries <- listDirectory root
  keptLink <- longStorePath linked
  letter <- freeDriveLetter
  let absent = [letter] <> ":\\gone\\store"
  noDrive <- longStorePath absent
  endsInSpace <- checkHandover ToService (Accounts.stateDirectory (trailing "a "))
  endsInDots <- checkHandover ToService (Accounts.stateDirectory (trailing "a.."))
  storeEndsInSpace <- checkHandover ToService (Accounts.stateDirectory (scratch </> "store "))
  madeFor <- mapM (doesPathExist . (scratch </>)) ["a", "a ", "a..", "store"]
  pure
    [ ("a store is made, and the volume gives its root and directory short 8.3 names to check it by", isRight made && named),
      ("the short 8.3 names of a store's root and directory are spelled as the long names they stand for", spelledOnce == Right store && spelledBoth == Right store),
      ("a store whose directory is named by its short 8.3 name is found whole by the check, with nothing to make", fmap planMaking found == Right MakesNone),
      ("a store whose directory is named by its short 8.3 names is handed over as the store the long names name, and no directory is made under a short name", fmap handedMade handed == Right [] && entries == [spelledStoreName]),
      ("a junction on a path keeps its name when the path is spelled by the names of its volume", keptLink == Right linked),
      ("a path on a drive no volume has is spelled as it was given", noDrive == Right absent),
      ("a store whose path has a part that ends in a space is refused by the check, naming the part", refusedFor "a " endsInSpace),
      ("a store whose path has a part that ends in two dots is refused by the check, naming the part", refusedFor "a.." endsInDots),
      ("a store whose directory has a name that ends in a space is refused by the check, naming the part, and nothing is made", refusedFor "store " storeEndsInSpace && not (or madeFor))
    ]

-- | What the install holds the directories of a store to be able to list, and
-- what it does to a root that Users cannot.  A store two directories below
-- the drive's root, whose two directories above the root are changeable by
-- administrators alone and grant Users nothing, is refused by the check, which
-- names the first directory Users cannot list, then the second once the first
-- lets them, and found to make its root once both do.  A root without the
-- entry that lets Users list it is found not to be listed, and a handover
-- gives it the entry, rewriting that node alone, which a second handover then
-- leaves as it is.
listingChecks :: FilePath -> IO [(String, Bool)]
listingChecks scratch = do
  let top = listingRoot scratch
      middle = top </> "middle"
      root = middle </> "root"
      store = root </> walkStoreName
      state = Accounts.stateDirectory store
      closedTo dir = do
        Proc.callProcess "icacls" [dir, "/setowner", "*" <> T.unpack (sidText administratorsSid)]
        Proc.callProcess "icacls" ([dir, "/inheritance:r", "/grant:r"] <> map (<> ":(OI)(CI)F") ["*S-1-5-18", "*S-1-5-32-544"])
      listableBy dir = Proc.callProcess "icacls" [dir, "/grant", "*" <> foreignOwner <> ":(RX)"]
      refusedFor dir = refusedSaying [dir <> " grants Everyone, Authenticated Users and Users no right to list it", "give Users read and execute on it"]
  removePathForcibly top
  createDirectoryIfMissing True middle
  mapM_ closedTo [top, middle]
  topClosed <- checkHandover ToService state
  listableBy top
  middleClosed <- checkHandover ToService state
  listableBy middle
  listed <- checkHandover ToService state
  made <- handOverNow state
  rootListed <- storeRootListing store
  Proc.callProcess "icacls" [root, "/remove:g", "*" <> foreignOwner]
  rootClosed <- storeRootListing store
  upgraded <- handOverNow state
  rootUpgraded <- storeRootListing store
  again <- handOverNow state
  pure
    [ ("a directory above the root that the build accounts cannot list is refused by the check, naming it and what to do", refusedFor top topClosed),
      ("the next directory above the root is refused once the first lists, and the refusal names that one", refusedFor middle middleClosed),
      ("a store whose directories above the root all let the build accounts list them is found to make its root", fmap planMaking listed == Right MakesRoot),
      ("a root the install made lists for Users", isRight made && rootListed == UsersListRoot),
      ("a root without the entry that lets Users list it is found not to be listed", rootClosed == UsersCannotListRoot),
      ("a handover gives such a root the entry, rewriting that node alone, and a second handover changes nothing", fmap handedNodes upgraded == Right 1 && rootUpgraded == UsersListRoot && fmap handedNodes again == Right 0)
    ]

-- | Give the directory a short 8.3 name, where the volume allows one to be
-- set, whether or not it makes them of itself, and whether that held.
setShortName :: FilePath -> FilePath -> IO Bool
setShortName path alias = do
  set <- try (Proc.callProcess "fsutil" ["file", "setshortname", path, alias])
  pure (either (const False) (const True) (set :: Either IOException ()))

-- | Run the action with a drive made by @subst@ that leads to the directory
-- given, and remove the drive after it.  Where the action throws, that is
-- what is thrown, and a failure to remove the drive is said on the standard
-- error; where it does not, a failure to remove the drive is thrown, since
-- a drive left behind is one the next run finds taken.  @subst@ takes @/d@
-- as a path where the process library has quoted it, so the drive is
-- removed by a command line.
withSubst :: String -> FilePath -> IO a -> IO a
withSubst drive directory body = do
  Proc.callProcess "subst" [drive, directory]
  result <- body `onException` removeAfterFailure
  removeSubst
  pure result
  where
    removeSubst = Proc.callCommand ("subst " <> drive <> " /d")
    removeAfterFailure = do
      removed <- try removeSubst
      either (\problem -> hPutStrLn stderr (buildAccountsWalkFlag <> ": removing the drive " <> drive <> " failed: " <> show (problem :: IOException))) pure removed

-- | A letter no drive has, from the end of the alphabet, which a drive of
-- the checks is given: one that names no path and that Windows knows no DOS
-- device by, which a drive that is not ready or a mapping that is
-- disconnected still is.
freeDriveLetter :: IO Char
freeDriveLetter = do
  free <- filterM unused (reverse ['T' .. 'Z'])
  case free of
    letter : _ -> pure letter
    [] -> ioError (userError "every drive letter from T to Z is in use")
  where
    unused letter = do
      present <- doesPathExist [letter, ':', '\\']
      known <- isDosDevice [letter, ':']
      pure (not present && not known)

-- | Whether Windows knows a DOS device by the name given, as @C:@ names a
-- drive.
isDosDevice :: String -> IO Bool
isDosDevice name = withCWString name $ \wide -> allocaBytes dosDeviceBufferBytes $ \target -> do
  written <- c_query_dos_device wide target dosDeviceBufferChars
  pure (written /= 0)

-- | The size in wide characters of the buffer that receives the target of a
-- DOS device, and in bytes (two for a character): more than any drive's
-- target needs, since only whether there is one is asked.
dosDeviceBufferChars :: CULong
dosDeviceBufferChars = 512

dosDeviceBufferBytes :: Int
dosDeviceBufferBytes = 1024

foreign import ccall unsafe "QueryDosDeviceW"
  c_query_dos_device :: CWString -> Ptr () -> CULong -> IO CULong

-- | Where a self-relative descriptor holds its control word, and the word
-- the descriptor of a made directory reads back with: self-relative, with a
-- DACL, protected, as SDDL writes @D:P@.  A DACL the system marked as
-- inherited as well would read back @D:PAI@, which a handover to the
-- service does not leave on a directory.
controlOffset :: Int
controlOffset = 2

protectedDaclControl :: BS.ByteString
protectedDaclControl = BS.pack [0x04, 0x90]

-- | @ERROR_ALREADY_EXISTS@ (winerror.h): what making an entry where the
-- name is taken answers.
errorAlreadyExists :: CULong
errorAlreadyExists = 183

-- | The self-relative security descriptor an SDDL text describes, run on by
-- the action and released after it.
withDescriptor :: Text -> (Ptr () -> IO a) -> IO a
withDescriptor sddl action = withCWString (T.unpack sddl) $ \wide -> alloca $ \descriptorOut -> do
  code <- c_descriptor_from_sddl wide descriptorOut
  when (code /= 0) (ioError (userError ("reading the descriptor " <> T.unpack sddl <> " failed, error " <> show code)))
  descriptor <- peek descriptorOut
  action descriptor `finally` void (c_free_memory descriptor)

-- | Make the directory called name in the directory whose handle is given,
-- with the descriptor given, and run the action on the handle of the one
-- made, closing it after; or the error that made none.
makeDirectory :: Ptr () -> FilePath -> Ptr () -> (Ptr () -> IO a) -> IO (Either CULong a)
makeDirectory parent name descriptor action = withCWString name $ \wide -> alloca $ \nodeOut -> alloca $ \failedOut -> do
  code <- c_node_entry parent wide entryCreateDirectory madeAccess descriptor nodeOut failedOut
  if code /= 0
    then pure (Left code)
    else do
      node <- peek nodeOut
      Right <$> (action node `finally` void (c_close_handle node))

-- | The owner and access list of the node whose handle is given, as the
-- bytes of the descriptor the system reads them as.
nodeDescriptor :: Ptr () -> IO BS.ByteString
nodeDescriptor node = alloca $ \descriptorOut -> alloca $ \lengthOut -> alloca $ \failedOut -> do
  code <- c_node_security node descriptorOut lengthOut failedOut
  when (code /= 0) (ioError (userError ("reading a node's descriptor failed, error " <> show code)))
  descriptor <- peek descriptorOut
  size <- peek lengthOut
  BS.packCStringLen (castPtr descriptor, fromIntegral size) `finally` void (c_free_memory descriptor)

-- | @ERROR_FILE_NOT_FOUND@ and @ERROR_INVALID_NAME@ (winerror.h): what the
-- call answers for a name that is not there and for one that is no name of
-- a directory.
errorFileNotFound, errorInvalidName :: CULong
errorFileNotFound = 2
errorInvalidName = 123

-- | @FILE_READ_ATTRIBUTES@ and @DELETE@ (winnt.h), the rights an entry is
-- opened with to be looked at and to be renamed.
fileReadAttributes, deleteAccess :: CULong
fileReadAttributes = 0x80
deleteAccess = 0x10000

-- | @NN_ENTRY_OPEN@ and @NN_ENTRY_CREATE_DIRECTORY@ of nn_winfs.h: open an
-- entry of either kind, and make a directory.
entryOpen, entryCreateDirectory :: CInt
entryOpen = 0
entryCreateDirectory = 3

-- | The name of the file the name checks open and rename, and the name it
-- is renamed to where the name is fit.
victimName, renamedName :: FilePath
victimName = "victim"
renamedName = "renamed"

-- | The names that are no one name of a directory, with what each is.
unfitNames :: [(String, String)]
unfitNames =
  [ ("a backslash", "a\\b"),
    ("a slash", "a/b"),
    ("a colon", "a:b"),
    ("a stream's name", victimName <> ":stream"),
    ("a parent's name and a separator", "..\\victim"),
    ("no name", "")
  ]

-- | What opening and renaming an entry says of names: those that are none
-- of a directory's are @ERROR_INVALID_NAME@ and change nothing, one that is
-- a name and is not there is not found, and one that is a name and is there
-- opens and is renamed.
nameChecks :: FilePath -> IO [(String, Bool)]
nameChecks scratch = do
  let directory = scratch </> "names"
  createDirectoryIfMissing True directory
  BS.writeFile (directory </> victimName) ""
  withNodeAt directory $ \parent -> do
    opened <- traverse (\(what, name) -> (,) what <$> entryError parent fileReadAttributes name) unfitNames
    missing <- entryError parent fileReadAttributes "missing"
    present <- entryError parent fileReadAttributes victimName
    withEntry parent deleteAccess victimName $ \victim -> do
      renamed <- traverse (\(what, name) -> (,) what <$> renameError victim parent name) unfitNames
      stayed <- doesFileExist (directory </> victimName)
      fit <- renameError victim parent renamedName
      moved <- doesFileExist (directory </> renamedName)
      pure
        ( [("opening " <> what <> " is an invalid name", code == errorInvalidName) | (what, code) <- opened]
            <> [ ("opening a name that is not there is not found", missing == errorFileNotFound),
                 ("opening a name that is there opens it", present == 0)
               ]
            <> [("renaming to " <> what <> " is an invalid name", code == errorInvalidName) | (what, code) <- renamed]
            <> [ ("a refused rename leaves the file where it was", stayed),
                 ("renaming to a name of the directory is made", fit == 0 && moved)
               ]
        )

-- | Open the node at a path, run the action on its handle, and close it.
withNodeAt :: FilePath -> (Ptr () -> IO a) -> IO a
withNodeAt path action = withCWString path $ \wide -> alloca $ \nodeOut -> alloca $ \failedOut -> do
  code <- c_node_open wide nodeOut failedOut
  when (code /= 0) (ioError (userError ("opening " <> path <> " failed, error " <> show code)))
  node <- peek nodeOut
  action node `finally` c_close_handle node

-- | Open the entry of a directory's handle by a name with the access, run
-- the action on its handle, and close it.
withEntry :: Ptr () -> CULong -> FilePath -> (Ptr () -> IO a) -> IO a
withEntry parent access name action = withCWString name $ \wide -> alloca $ \nodeOut -> alloca $ \failedOut -> do
  code <- c_node_entry parent wide entryOpen access nullPtr nodeOut failedOut
  when (code /= 0) (ioError (userError ("opening " <> name <> " failed, error " <> show code)))
  node <- peek nodeOut
  action node `finally` c_close_handle node

-- | The error of opening the entry of a directory's handle by a name to
-- look at it, the handle closed where it was opened.
entryError :: Ptr () -> CULong -> String -> IO CULong
entryError parent access name = withCWString name $ \wide -> alloca $ \nodeOut -> alloca $ \failedOut -> do
  code <- c_node_entry parent wide entryOpen access nullPtr nodeOut failedOut
  when (code == 0) (peek nodeOut >>= void . c_close_handle)
  pure code

-- | The error of renaming the file whose handle is given to a name of the
-- directory whose handle is given.
renameError :: Ptr () -> Ptr () -> String -> IO CULong
renameError node directory name = withCWString name $ \wide -> alloca $ \failedOut -> c_node_rename node directory wide failedOut

foreign import ccall safe "nn_node_open"
  c_node_open :: CWString -> Ptr (Ptr ()) -> Ptr CString -> IO CULong

foreign import ccall safe "nn_node_entry"
  c_node_entry :: Ptr () -> CWString -> CInt -> CULong -> Ptr () -> Ptr (Ptr ()) -> Ptr CString -> IO CULong

foreign import ccall safe "nn_node_rename"
  c_node_rename :: Ptr () -> Ptr () -> CWString -> Ptr CString -> IO CULong

foreign import ccall safe "nn_descriptor_from_sddl"
  c_descriptor_from_sddl :: CWString -> Ptr (Ptr ()) -> IO CULong

foreign import ccall safe "nn_node_security"
  c_node_security :: Ptr () -> Ptr (Ptr ()) -> Ptr CULong -> Ptr CString -> IO CULong

-- Releases the memory the two calls above allocate.
foreign import ccall unsafe "LocalFree"
  c_free_memory :: Ptr () -> IO (Ptr ())

-- Releases a handle the calls above opened.
foreign import ccall unsafe "CloseHandle"
  c_close_handle :: Ptr () -> IO CInt
#else
buildAccountsWalk _ = exitFailure
#endif

-- ---------------------------------------------------------------------------
-- The COM limits in a key
-- ---------------------------------------------------------------------------

-- | The flag CI's step runs the suite with to run 'buildAccountsComKey'.
buildAccountsComKeyFlag :: String
buildAccountsComKeyFlag = "--build-accounts-com-key"

-- | Make the key below @HKEY_LOCAL_MACHINE@ that the argument names, which
-- must not exist, and read and write each COM limit's value in it with the
-- calls an install reads and writes the machine's own with, so that the
-- machine's values are never touched.  For each limit:
--
--   * a value that is not there reads as absent, and no policy sets it;
--   * a key that is not there reads as absent and holds no policy value;
--   * a value of another type is told by its type, and counts as set by
--     policy, which takes a value of any type;
--   * the bytes of a security descriptor are written, and read back as
--     they were;
--   * bytes that are no security descriptor are refused, and the value is
--     read back as it was;
--   * bytes that cut a descriptor short, so that its parts lie past them,
--     are refused likewise;
--   * a write to a key that is not there fails and does not make the key.
--
-- It prints a line for each check, and exits with status 0 only when every
-- one held.  The key is deleted afterwards, with everything under it.
buildAccountsComKey :: [String] -> IO ()
#if defined(mingw32_HOST_OS)
buildAccountsComKey args = case args of
  [scratch] -> do
    let key = MachineKey (T.pack scratch)
    existing <- keyExists key
    when existing (putStrLn (buildAccountsComKeyFlag <> ": " <> scratch <> " exists already") >> exitFailure)
    checks <- bracket_ (makeKey key) (deleteKey key) (comKeyChecks key)
    mapM_ (\(label, held) -> putStrLn (buildAccountsComKeyFlag <> ": " <> (if held then "ok " else "FAILED ") <> label)) checks
    unless (all snd checks) exitFailure
  _ -> putStrLn (buildAccountsComKeyFlag <> ": expected the path of the key to make") >> exitFailure

-- | The name of the key below the scratch key that is never made.
missingKeyName :: Text
missingKeyName = "absent"

-- | @REG_SZ@ (winnt.h), the registry type of a text value.
registryText :: Word32
registryText = 1

-- | Bytes that are no security descriptor: fewer than a descriptor's header
-- holds, and as many as it holds of a revision that no descriptor has.
notDescriptors :: [BS.ByteString]
notDescriptors = [BS.pack [1, 2, 3], BS.replicate descriptorHeaderBytes 0xFF]

-- | How many bytes of a descriptor's list 'cutDescriptor' keeps: too few
-- for the list's own header.
keptListBytes :: Int
keptListBytes = 4

-- | A limit's descriptor cut to its header and the start of its list, so
-- that the list the header's offset leads to lies past the bytes.
cutDescriptor :: ComLimit -> BS.ByteString
cutDescriptor limit = BS.take (descriptorHeaderBytes + keptListBytes) (bareLimit limit)

-- | The call a refusal names when it is the check of each part against the
-- bytes given, which is the only check that reads none past them: one that
-- follows the header's offsets refuses some such bytes too, by reading
-- past them first.
boundedCheck :: String
boundedCheck = "RtlValidRelativeSecurityDescriptor"

-- | The key below a key, which no check makes.
missingKeyBelow :: MachineKey -> MachineKey
missingKeyBelow (MachineKey path) = MachineKey (path <> "\\" <> missingKeyName)

-- | What each limit's checks found in the key, as the checks the mode
-- prints, each labelled with the name of the limit's value.
comKeyChecks :: MachineKey -> IO [(String, Bool)]
comKeyChecks key = concat <$> traverse (limitKeyChecks key) allComLimits

-- | The checks of one limit, which run in this order: each leaves the value
-- as the next expects to find it.
limitKeyChecks :: MachineKey -> ComLimit -> IO [(String, Bool)]
limitKeyChecks key limit = do
  let missing = missingKeyBelow key
      descriptor = bareLimit limit
  noValue <- Accounts.readLimit key limit
  noValuePolicy <- Accounts.limitPolicySet key limit
  noKey <- Accounts.readLimit missing limit
  noKeyPolicy <- Accounts.limitPolicySet missing limit
  plantText key limit
  text <- Accounts.readLimit key limit
  textPolicy <- Accounts.limitPolicySet key limit
  Accounts.writeLimit key limit descriptor
  written <- Accounts.readLimit key limit
  refused <- traverse (refuses key limit) notDescriptors
  kept <- Accounts.readLimit key limit
  cut <- refusalOf key limit (cutDescriptor limit)
  keptCut <- Accounts.readLimit key limit
  overreaching <- refusalOf key limit (overreachingLimit limit)
  keptOverreaching <- Accounts.readLimit key limit
  keyWrite <- try (Accounts.writeLimit missing limit descriptor) :: IO (Either IOException ())
  keyMade <- keyExists missing
  pure
    [ (named "a value that is not there reads as absent and is no policy value", noValue == LimitAbsent && not noValuePolicy),
      (named "a key that is not there reads as absent and holds no policy value", noKey == LimitAbsent && not noKeyPolicy),
      (named "a value of another type is told by its type and counts as set by policy", text == LimitOtherType registryText && textPolicy),
      (named "the bytes of a security descriptor are written and read back as they were", written == LimitBytes descriptor),
      (named "bytes that are no security descriptor are refused and leave the value as it was", and refused && kept == written),
      (named "a descriptor whose parts lie past the bytes given is refused by the check within them and leaves the value as it was", boundedRefusal cut && keptCut == written),
      (named "a descriptor whose length fits the bytes given and whose group runs past them is refused by the check within them and leaves the value as it was", boundedRefusal overreaching && keptOverreaching == written),
      (named "a write to a key that is not there fails and does not make the key", isLeft keyWrite && not keyMade)
    ]
  where
    named what = T.unpack (limitValueName limit) <> ": " <> what
    boundedRefusal = maybe False (boundedCheck `isInfixOf`)

-- | Whether writing the bytes as the limit's value in the key is refused.
refuses :: MachineKey -> ComLimit -> BS.ByteString -> IO Bool
refuses key limit bytes = isJust <$> refusalOf key limit bytes

-- | Why writing the bytes as the limit's value in the key is refused, as
-- the failure says it, or 'Nothing' where the write is made.
refusalOf :: MachineKey -> ComLimit -> BS.ByteString -> IO (Maybe String)
refusalOf key limit bytes = either (Just . show) (const Nothing) <$> (try (Accounts.writeLimit key limit bytes) :: IO (Either IOException ()))

-- | Run a call to the registry that answers a Win32 error code, and throw
-- its failure.
checkedKey :: String -> MachineKey -> (CWString -> IO CULong) -> IO ()
checkedKey what (MachineKey path) call = withCWString (T.unpack path) $ \wide -> do
  code <- call wide
  when (code /= 0) (ioError (userError (what <> " " <> T.unpack path <> " failed, error " <> show code)))

-- | Whether the key is there.
keyExists :: MachineKey -> IO Bool
keyExists key = alloca $ \existsOut -> do
  checkedKey "looking for" key (\wide -> c_key_exists wide existsOut)
  (/= 0) <$> peek existsOut

-- | Make the key, which must not be there.
makeKey :: MachineKey -> IO ()
makeKey key = checkedKey "making" key c_key_make

-- | Delete the key and everything under it.
deleteKey :: MachineKey -> IO ()
deleteKey key = checkedKey "deleting" key c_key_delete

-- | Give the key a value of a limit's name that holds a text.
plantText :: MachineKey -> ComLimit -> IO ()
plantText key limit = withCWString (T.unpack (limitValueName limit)) $ \name ->
  checkedKey "planting a text in" key (\wide -> c_key_plant_text wide name)

foreign import ccall unsafe "nova_test_key_exists"
  c_key_exists :: CWString -> Ptr CInt -> IO CULong

foreign import ccall unsafe "nova_test_key_make"
  c_key_make :: CWString -> IO CULong

foreign import ccall unsafe "nova_test_key_plant_text"
  c_key_plant_text :: CWString -> CWString -> IO CULong

foreign import ccall unsafe "nova_test_key_delete"
  c_key_delete :: CWString -> IO CULong
#else
buildAccountsComKey _ = exitFailure
#endif
