{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE CPP #-}

-- | The build accounts that @nova-nix daemon install@ makes on Windows and
-- @nova-nix daemon uninstall@ removes, in two pools ('AccountPool'): a local
-- group, @nixbld@, and the accounts @nixbld1@ to @nixbldN@, each in the
-- group, which run the builds that are not fixed-output, and a local group,
-- @nixfod@, and the accounts @nixfod1@ to @nixfodM@, which run the
-- fixed-output builds, the only ones whose sockets may reach the network.  Each
-- account is the identity one build at a time is to run as: one that is
-- not the service's, and that can change nothing of the store.  What an
-- install makes of one pool it makes of the other.
--
-- == What an install makes
--
-- * The groups @nixbld@ and @nixfod@, each with a comment that marks it as
--   nova-nix's.
--
-- * The accounts, 32 of @nixbld@ by default and as many as
--   @--build-accounts@ says, and 8 of @nixfod@ by default and as many as
--   @--fixed-output-accounts@ says.
--   Each is in its pool's group, has a password that never expires and that it
--   cannot change, has a comment that marks it as nova-nix's, and is kept
--   off the sign-in screen.  Windows puts each account in Users too, and
--   every logon carries Users and Authenticated Users, so a slot's token
--   holds them; the entries below name the groups, which no slot can shed.
--   The accounts are made through the Network Management API, and no
--   command line holds anything of them.
--
-- * A random password for each account, from the system's generator,
--   set when the account is made and kept in one file in the store's state
--   directory ('passwordFilePath').  The file is created with a descriptor
--   that makes Administrators its owner, gives SYSTEM and Administrators
--   full control, the service read access and nobody else anything
--   (@passwordFileSddl@ of "Nix.Store.Access"): the descriptor is the
--   file's from the call that creates it, so no access list other than it
--   has been the file's.  Where the file is is reached through handles
--   ('stateWalk'): the root of the store's handover is opened by its path,
--   and each directory below it down to the state directory is opened as an
--   entry of the one before, as itself, and refused where it is a link or
--   no directory or is not on an NTFS volume.  A directory above the root
--   is not looked behind.  The files of the state directory are opened as
--   entries of it and acted on as themselves, so that a link in the place
--   of one is deleted or refused and is not followed.  The new file is
--   written under a name of its own and is told by its identity, a
--   t'FileIdentity' of the volume's serial number and the file's ID: the
--   rename that puts it in the file's place is made through a handle on it
--   that was found to have that identity and to be a regular file with one
--   name.
--   A file that is there already is trusted only where Administrators own
--   it, the owner the descriptor above gives the file and one that neither
--   the service nor an unelevated process can assign; a file with another
--   owner is not one nova-nix wrote, and an install refuses it without
--   using what it holds.  An uninstall does not read the file.
--   No password is logged, put on a command line or written into a
--   message.
--
-- * Five rights of each group: to log on as a batch job, which a build's
--   logon is, and denials of interactive, network, remote interactive and
--   service logon ('LogonRight').
--
-- * Entries in the access control lists of four directories that every
--   account may create in, which deny the group creating a file or a
--   subdirectory there ('DenyTarget', 'denyMask'), one entry for each
--   group.  Each entry is put first in its list, since one after an entry
--   that allows the group has no effect, and one with only entries that
--   deny before it has, applies to its directory alone and is passed to
--   nothing.  A
--   subdirectory of ProgramData, of @Windows\\Temp@ or of Public keeps the
--   right to create that it inherited for Users from that directory, which
--   an account of the group holds through Users, so the entry covers the
--   directory itself and nothing below it; another directory that grants
--   Users the right to create is not covered either.
--
-- * The system configuration folder, @%ProgramData%\\nix@, in the machine's
--   ProgramData folder as Windows names it: made owned by Administrators
--   with a protected DACL that grants SYSTEM and Administrators full
--   control, Users read and execute, and @OWNER RIGHTS@ read and execute for
--   what it holds (@systemConfigFolderSddl@ of "Nix.Store.Access"), or,
--   where it is there and nothing refuses it, given that owner and DACL,
--   which an undo puts back as it was, the owner too, by enabling the
--   privilege that allows it for that one call.  ProgramData lets every user
--   make a folder in it and own it, so a folder made first by another account
--   could say what the service reads as the machine's settings.  A handle
--   keeps the access it was granted when a node's owner and list change, so
--   an account that could change a folder may hold one that can still change
--   its owner or list, or delete it (adding to a folder is checked against
--   its current list), and one that could write a file may still write it;
--   an install never repairs either.  It keeps a folder only where no
--   account but SYSTEM, Administrators, TrustedInstaller and an
--   administrator owns it or can add to it, and no entry in it is owned by
--   another account, and keeps a @nix.conf@ only as it is, where it has one
--   name and no account but those can change it, and sets a file's owner and
--   list never.  A link, or a file of another kind, in the place of the
--   folder or the @nix.conf@ is refused, and so is what 'configNodeRefusals'
--   of "Nix.Store.Access" finds against what is there, each saying what to
--   do about it: a folder the install does not make is replaced by a new one
--   that only administrators can change, and one the install made that went
--   wrong is made again.  The folders above the system configuration folder
--   are held to the narrower rule the service applies to them, whether an
--   account can replace what they hold.  The @nix.conf@ and each file it
--   includes, in that folder and in the folder @NIX_CONF_DIR@ names for the
--   service, are read by the walk the service reads them by, so that an
--   install does not leave a service that refuses to start; what that cannot
--   know is the access of the service's own account.  All of it is found
--   before the first change of the machine, and the folder again, through the
--   handle that gives it its owner and list, when its step is taken, which is
--   before the service is stopped and the store is handed over
--   ('makeSystemConfig').  An uninstall leaves the folder and the file, which
--   are the machine's settings.
--
-- * One entry for each group in each of the machine's two COM limits, the
--   launch limit and the access limit, that denies the group every COM right
--   the limit knows ("Nix.Daemon.ComLimit").  COM checks both before a server's own
--   access list, so a process of a build account cannot ask WMI to start a
--   process outside the build's job.  Each entry is put ahead of every entry
--   that allows, and every other byte of the value is kept.  A value that is
--   absent, and a value Group Policy sets, which COM reads in place of this
--   one, an install refuses.
--
-- * The rule that keeps the group @nixbld@ off the network
--   ("Nix.Daemon.NetworkRule"): a provider and a sub-layer of the
--   Windows Filtering Platform, and twelve persistent filters in it, a permit
--   and a block at each of six layers, that stop a token that holds the group
--   binding, connecting, accepting and receiving, which the engine keeps
--   across restarts.  Each object carries an access list that lets the
--   service read it, written when the object is made.  The rule is added
--   after the group's entries and before its accounts, in one transaction of
--   the engine, so that it is whole or not there, and a filter that
--   allows other principals than the socket driver does now is replaced in
--   the same transaction.  An uninstall removes the rule after the group's
--   accounts and before the group, so that no account of the group is ever
--   without it.  An install refuses where the engine cannot be opened, so
--   that no account is made that the rule cannot keep off the network, where
--   who may open the socket driver cannot be read, which the filters name,
--   and where a part of the rule was changed, names another group or has a
--   fault ('Nix.Daemon.NetworkRule.ruleRefusals').  The group @nixfod@ has
--   none, and its sockets reach the network, as the fixed-output builds that
--   run as them are to.
--
-- * The store's directory, given the owner Administrators, a protected list
--   with an entry for the group of each pool and the Low label, which is the
--   layout of a store the service makes, whatever the directory had before
--   ('storeDirectorySecurity' of "Nix.Store.Access"), so that a store made
--   before a group or before the label does not refuse a build.  Only the
--   directory is written: a path registered in it stays readable to a slot,
--   which holds Users.  An undo puts the owner, the list and the label back.
--   An uninstall takes the groups' entries and the label off the directory,
--   where it still has exactly what the install gave it; one that has
--   changed since keeps its label, and loses the groups' entries to the
--   hand back of the store, which takes them off every node under the root,
--   the directory and the registered paths among them, before the groups
--   are deleted.
--
-- * Three privileges for the account the service runs as,
--   @SeAssignPrimaryTokenPrivilege@, @SeIncreaseQuotaPrivilege@ and
--   @SeCreateSymbolicLinkPrivilege@ ('ServicePrivilege').  The first two
--   start a process as another account and so let the service run each
--   build as a build account ('startPrivileges'); the third lets the
--   service create a symbolic link, which it does wherever it writes a link
--   into the store: for a path it substitutes or imports that holds one, for
--   an output it copies, for a link of an output whose target it
--   rewrites, and for the output of @builtin:buildenv@.  A service account
--   without it is refused.  The service's token holds the third disabled,
--   which is enough: @CreateSymbolicLinkW@ enables a privilege its caller's
--   token holds for the length of the call, so no code of the service runs
--   with it enabled.  No build account holds it.  They are granted to
--   the account's SID (@novaNixServiceSid@ of "Nix.Store.Access"), which is
--   computed from the service's name, so the grant needs no service to be
--   registered, and only those of them the account lacks.  They are the last
--   step of the build accounts' part of an install, after every part that
--   confines a build account, so that the account never holds them while
--   one is missing.  An undo takes back only what the install granted, and
--   an uninstall takes every right the policy holds for the account, those
--   of other kinds and of other parties too, after the files it removes and
--   before the store is handed back or any part that confines an account
--   goes, whether or not the service is still there.
--
-- A group or an account of these names that nova-nix did not make is never
-- touched: the comment is what says who made one, and an install that finds
-- another's refuses, before it changes anything.  So is a domain controller,
-- whose accounts are the domain's, and a Windows build older than
-- 'minimumWindowsBuild'.  What a step changes it names by the
-- SID of what it found or made: a group or an account made after the
-- machine was looked at is never taken for nova-nix's, and a change or a
-- deletion made later is refused for one whose SID is another's.
--
-- An install over its own accounts sets their passwords again, makes any
-- that are missing and removes those above the count asked for, in each
-- pool.  It writes
-- the new password file under a temporary name first and replaces the old
-- one, a read-only one too, as its last change to the accounts.  A step
-- that fails gives back the password an account had, where the old file
-- held it, and where that cannot be done, or the old file did not hold it,
-- keeps the account's new password in the password file, so that the file
-- holds the password every account has.
--
-- == The password file
--
-- UTF-8 text with one line for each account: its name, a tab, its
-- password, and a line feed.  A name is its group's, @nixbld@ or @nixfod@,
-- and the account's number; a password is printable ASCII with no space.
--
-- > nixbld1<TAB>Aa1!...
-- > nixbld2<TAB>Aa1!...
-- > nixfod1<TAB>Aa1!...
--
-- A password is @Aa1!@ and then 32 random bytes in base64url without
-- padding: the four characters are one of each kind a password policy
-- that asks for complexity counts, so that no policy refuses one.
--
-- == When it goes wrong
--
-- Everything that can refuse is found before the first change
-- ('installPlan'), and each change is a step whose undo is known once it
-- is taken ('stepUndo'), from what the step did ('Effect'): a step that
-- failed has an undo for what it had done by then and no more, so the new
-- password file is deleted only where it was written, and the old one is
-- put back only where it was replaced, and the system configuration folder
-- this run made is kept, empty and protected, so that no other account can
-- make it first, while one that was there has the owner and DACL it had put
-- back, where it still has the ones this run gave it, and the failure says
-- what was not undone.
-- A step that fails undoes itself and every step before it, the last first,
-- and the failure says what could not be undone: a password that was set
-- again and could not be given back, and an account that was removed.  An
-- uninstall removes what an install that stopped left at the new password
-- file's name, a file, a link or a directory, each as itself, then the file,
-- then hands the store back where one is named, which takes the entries of
-- the groups off every node of it, and then removes, for each pool in turn,
-- the entries, the COM entries, the accounts, for the ordinary pool the
-- network rule, and the rights, and last the groups, each already gone being
-- no failure, so that a run again carries on from where one stopped.  A file
-- that cannot be removed stops the run before the store is handed back, since
-- the hand back would put the user who runs the uninstall in the file's
-- access list, and the accounts are removed only after it.  Only a COM limit
-- with no descriptor to look in, and a link or directory at the new password
-- file's name, which holds no password, are reported and passed over.
-- A group is deleted only where a store is named, which the run has handed
-- back before it removes anything of a pool ('GroupsEnd'), so that no node
-- names a group that is gone.  Where no store is named the group stays, with
-- none of its accounts, rights or entries, and the uninstall says what to
-- run ('groupKeptReason'); a run again that names the store hands it back and
-- deletes the group.  An uninstall that names a store whose directory is not
-- there or cannot be read is refused where a group of the build accounts is
-- nova-nix's ('uninstallPlan'), since a store named by mistake would look as
-- if it held no entry for the group.  Where the filtering engine cannot be
-- asked, an uninstall is refused when the ordinary pool's group or one of its
-- accounts is nova-nix's, since the network rule may be there.
-- The rights are all of the group's, those that others gave it too, since
-- the group is then deleted or is kept with none; an install that is undone
-- takes back only the rights it granted.  An uninstall takes every right of
-- the service's account, the account that goes with the service, after the
-- files it removes and before the store is handed back or anything of a pool
-- changes.
module Nix.Daemon.BuildAccounts
  ( -- * Names
    AccountPool (..),
    allPools,
    poolName,
    groupComment,
    accountComment,
    Slot (..),
    slotName,
    parseSlotName,
    SlotCount,
    slotCount,
    parseSlotCount,
    unSlotCount,
    defaultSlotCount,
    defaultFixedOutputSlotCount,
    maxSlotCount,
    PoolSizes (..),
    defaultPoolSizes,
    poolSize,

    -- * Passwords
    Password,
    passwordText,
    passwordFromText,
    passwordFromBytes,
    passwordPrefix,
    passwordRandomBytes,

    -- * The password file
    stateDirectory,
    passwordFileName,
    passwordFilePath,
    stateWalk,
    renderPasswordFile,
    parsePasswordFile,
    FileIdentity (..),

    -- * Rights and denied directories
    LogonRight (..),
    allRights,
    rightName,
    ServicePrivilege (..),
    allServicePrivileges,
    PrivilegePurpose (..),
    privilegePurpose,
    startPrivileges,
    symbolicLinkGap,
    servicePrivilegeName,
    DenyTarget (..),
    allDenyTargets,
    denyMask,
    denyTargetName,
    denyDirectory,

    -- * What is there
    Occupant (..),
    DomainRole (..),
    DirectoryFault (..),
    DenyPlace (..),
    FileFault (..),
    FileState (..),
    Reading (..),
    fileStateOf,
    StagedEntry (..),
    stagedEntryOf,
    ConfigPlaces (..),
    SystemConfig (..),
    StoreDirectory (..),
    PoolSurvey (..),
    Survey (..),
    poolSurvey,
    ourGroups,

    -- * What an install and an uninstall do
    Plan (..),
    Step (..),
    Action (..),
    Change (..),
    Uninstall (..),
    GroupsEnd (..),
    StoreHandBack (..),
    Undo (..),
    Effect (..),
    Progress (..),
    installPlan,
    splitPlan,
    stepUndo,
    uninstallPlan,
    groupKeptReason,
    handBackDropped,
    handBackRemoved,
    uninstallStoreDirectory,
    previewing,
    planPrincipals,
    accountCount,
    describeStep,
    describeChange,
    Described (..),
    describeRemoval,
    describeEntries,

    -- * Carrying a plan out
    Undoing (..),
    HandBackStage (..),
    UninstallStop (..),
    runSteps,
    runUninstall,
    unwind,
    rolledBack,

    -- * On the machine
    addLimitEntry,
    removeLimitEntry,
    minimumWindowsBuild,
    windowsBuildRefusal,
    comLimitsRefusal,
    passwordFileState,
    readLimit,
    writeLimit,
    limitPolicySet,
    Made,
    madeAccounts,
    checkBuildAccounts,
    makeSystemConfig,
    undoConfigMade,
    makeBuildAccounts,
    undoMade,
    AccountsRemoval (..),
    planRemoval,
    removeBuildAccounts,
    failureText,
  )
where

import Control.Exception (IOException, displayException)
import Control.Monad (when)
import Control.Monad.Except (ExceptT (..), runExceptT, withExceptT)
import Control.Monad.State.Strict (State, modify', runState)
import Data.Bifunctor (first)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.Char (isDigit, ord)
import Data.Containers.ListUtils (nubOrd)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word64)
import Nix.Daemon.ComLimit (ComLimit (..), EntryPlace (..), LimitValue (..), MachineKey (..), allComLimits, limitPlace, limitValueName, oleKeyName, policyKeyName)
import Nix.Daemon.NetworkRule (RuleAddition (..), RuleParts, RuleSurvey, isNoAddition, isNoParts, presentParts, ruleAddition, ruleRefusals)
import Nix.Store.Access (ConfigEntry (..), ConfigFound (..), ConfigNode (..), DirSecurity, DroppedGroup (..), HandoverLayout (..), HandoverPlan, SavedSecurity, SavedStore, Sid, StoreMaking (..), administratorsSid, buildersGroupName, configFileName, configNodePath, configNodeRefusals, fileAddFile, fileAddSubdirectory, fixedOutputGroupName, handoverLayout, installedStoreDirectory, sidText, storeDirectorySecurity, systemConfigFolderSecurity, unopenedRefusal)
import Nix.Store.DB (metaDirName)
import qualified NovaCache.Base64 as B64
import System.FilePath (takeDirectory, takeFileName, (</>))
import qualified System.FilePath.Windows as Windows
import System.IO.Error (ioeGetErrorString, isUserError)
#if defined(mingw32_HOST_OS)
import Control.Exception (bracket, onException, throwIO, try)
import Control.Monad (filterM, forM, void)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import Data.Maybe (fromMaybe)
import Data.List (intercalate)
import Data.Word (Word8)
import Foreign.C.String (CString, CWString, peekCString, peekCWString, peekCWStringLen, withCWString)
import Foreign.C.Types (CInt (..), CULong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (advancePtr, allocaArray, lengthArray0, peekArray, withArray)
import Foreign.Marshal.Utils (maybePeek)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import Nix.Daemon.ComLimit (Removal (..), denyEffective, limitsRefusal, oleKey, policyKey, undeny)
import Nix.Daemon.NetworkRule (addRule, afdPrincipals, removeRule, surveyRule)
import Nix.Store.Access (Handed (..), HandoverDirection (..), configAboveRefusal, createSystemConfigFolder, errorFileNotFound, errorPathNotFound, handBackStoreDirectory, handStore, inspectConfigEntry, novaNixServiceSid, passwordFileSddl, protectConfigFolder, readStoreDirectory, resetStoreDirectory, restoreConfigFolder, restoreStoreDirectory, sidFromText)
import Nix.Store.TreeWalk (heldOpenOfStatus)
import Nix.Store.Win32Path (win32FilePath)
import System.Win32.Info (getFullPathName)
import System.Win32.Types (ErrCode, failWith, localFree)
#endif

-- ---------------------------------------------------------------------------
-- Names
-- ---------------------------------------------------------------------------

-- | One of the two sets of build accounts, each with a local group of its
-- own.
data AccountPool
  = -- | The accounts that run a build that is not fixed-output, in the
    -- group @nixbld@ as upstream names its Linux build users' group.
    OrdinaryPool
  | -- | The accounts that run a fixed-output build, in the group @nixfod@:
    -- the only builds that may reach the network.
    FixedOutputPool
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Both pools, in the order an install makes them.
allPools :: [AccountPool]
allPools = [minBound .. maxBound]

-- | The name of a pool's local group, which its accounts' names begin
-- with.
poolName :: AccountPool -> Text
poolName OrdinaryPool = T.pack buildersGroupName
poolName FixedOutputPool = T.pack fixedOutputGroupName

-- | The comment a group made here has, which is how a later run tells it
-- from a group of the same name that someone else made.
groupComment :: Text
groupComment = "nova-nix build accounts"

-- | The comment an account made here has, which is how a later run tells it
-- from an account of the same name that someone else made.
accountComment :: Text
accountComment = "nova-nix build account"

-- | A build account: the pool it is in and its number in the pool.
data Slot = Slot !AccountPool !Int
  deriving (Eq, Ord, Show)

-- | The name of a build account, its pool's group name and its number:
-- @nixbld1@.
slotName :: Slot -> Text
slotName (Slot pool number) = poolName pool <> T.pack (show number)

-- | The build account a name is of, or 'Nothing' for a name that is not one:
-- a pool's group name, in any case, and a number from 1 on that has no
-- leading zero.
parseSlotName :: Text -> Maybe Slot
parseSlotName name = listToMaybe (mapMaybe slotOf allPools)
  where
    slotOf pool = do
      digits <- T.stripPrefix (T.toLower (poolName pool)) (T.toLower name)
      case T.uncons digits of
        Just ('0', _) -> Nothing
        _ -> Slot pool <$> decimalValue digits

-- | How many decimal digits a number is read from at most, which keeps its
-- value in an 'Int'.
decimalDigitsLimit :: Int
decimalDigitsLimit = 9

-- | The base of the numbers a name and a count are written in.
decimalBase :: Int
decimalBase = 10

-- | The value of a text of decimal digits and nothing else, of at most
-- 'decimalDigitsLimit' of them.
decimalValue :: Text -> Maybe Int
decimalValue digits
  | T.null digits || T.length digits > decimalDigitsLimit || not (T.all isDigit digits) = Nothing
  | otherwise = Just (T.foldl' (\total digit -> total * decimalBase + (ord digit - ord '0')) 0 digits)

-- | How many build accounts: at least 1 and at most 'maxSlotCount'.
newtype SlotCount = SlotCount Int
  deriving (Eq, Ord, Show)

-- | A count of accounts, or 'Nothing' for a number out of the range.
slotCount :: Int -> Maybe SlotCount
slotCount wanted
  | wanted >= 1 && wanted <= maxSlotCount = Just (SlotCount wanted)
  | otherwise = Nothing

-- | The count a text of digits names, as the flag given (@--build-accounts@)
-- gives it, or why it is not one.
parseSlotCount :: Text -> Text -> Either Text SlotCount
parseSlotCount flag text = maybe (Left refusal) Right (decimalValue text >>= slotCount)
  where
    refusal = flag <> " takes a whole number from 1 to " <> T.pack (show maxSlotCount) <> ", not '" <> text <> "'"

-- | The count as a number of accounts, which 'slotCount' keeps from 1 to
-- 'maxSlotCount'.
unSlotCount :: SlotCount -> Int
unSlotCount (SlotCount number) = number

-- | The count of @nixbld@ accounts an install makes where it is asked for no
-- other.
defaultSlotCount :: SlotCount
defaultSlotCount = SlotCount defaultSlots

-- | How many @nixbld@ accounts an install makes where it is asked for no
-- other count.
defaultSlots :: Int
defaultSlots = 32

-- | The count of @nixfod@ accounts an install makes where it is asked for no
-- other.
defaultFixedOutputSlotCount :: SlotCount
defaultFixedOutputSlotCount = SlotCount defaultFixedOutputSlots

-- | How many @nixfod@ accounts an install makes where it is asked for no
-- other count: a quarter of the others, since a fixed-output build fetches
-- what it is given, and waits on the network where another build uses the
-- machine's processors.
defaultFixedOutputSlots :: Int
defaultFixedOutputSlots = 8

-- | The most accounts an install makes of a pool, so that a number
-- mistyped does not make thousands of them.
maxSlotCount :: Int
maxSlotCount = 1024

-- | How many accounts each pool has.
data PoolSizes = PoolSizes
  { -- | The accounts of 'OrdinaryPool'.
    ordinarySlots :: !SlotCount,
    -- | The accounts of 'FixedOutputPool'.
    fixedOutputSlots :: !SlotCount
  }
  deriving (Eq, Show)

-- | The sizes an install makes where it is asked for no other.
defaultPoolSizes :: PoolSizes
defaultPoolSizes = PoolSizes defaultSlotCount defaultFixedOutputSlotCount

-- | How many accounts a pool has.
poolSize :: PoolSizes -> AccountPool -> SlotCount
poolSize sizes OrdinaryPool = ordinarySlots sizes
poolSize sizes FixedOutputPool = fixedOutputSlots sizes

-- ---------------------------------------------------------------------------
-- Passwords
-- ---------------------------------------------------------------------------

-- | An account's password.  It shows as nothing, so that a value that
-- reaches a log or a message does not give it away.
newtype Password = Password Text
  deriving (Eq)

instance Show Password where
  show _ = "Password <hidden>"

-- | The characters of a password, for the calls that set it on an account
-- and for the password file: the one way out of a t'Password', which shows
-- as nothing.
passwordText :: Password -> Text
passwordText (Password text) = text

-- | The password a text is, or 'Nothing' for one the password file cannot
-- hold: an empty text, or one with a space, a control character or a
-- character that is not ASCII.
passwordFromText :: Text -> Maybe Password
passwordFromText text
  | T.null text || not (T.all passwordCharacter text) = Nothing
  | otherwise = Just (Password text)

-- | Whether a character may be in a password: printable ASCII and not the
-- space, which no field separator or line end can be mistaken for.
passwordCharacter :: Char -> Bool
passwordCharacter character = character > ' ' && character < '\DEL'

-- | The password the random bytes make: 'passwordPrefix' and the bytes in
-- base64url without padding.
passwordFromBytes :: ByteString -> Password
passwordFromBytes bytes = Password (passwordPrefix <> base64Url bytes)

-- | An upper case letter, a lower case letter, a digit and a symbol, which
-- start each password so that it holds the four kinds of character a
-- password policy that asks for complexity counts, whatever the random
-- bytes after them are.
passwordPrefix :: Text
passwordPrefix = "Aa1!"

-- | How many random bytes a password is made of.
passwordRandomBytes :: Int
passwordRandomBytes = 32

-- | Bytes as base64url text without padding, the alphabet in which @+@ and
-- @\/@ are @-@ and @_@.
base64Url :: ByteString -> Text
base64Url = T.dropWhileEnd (== '=') . T.map urlSafe . B64.encode
  where
    urlSafe '+' = '-'
    urlSafe '/' = '_'
    urlSafe other = other

-- ---------------------------------------------------------------------------
-- The password file
-- ---------------------------------------------------------------------------

-- | The state directory of the store whose directory is given, which the
-- password file is in and which a handover of the store names it by.
stateDirectory :: FilePath -> FilePath
stateDirectory store = store </> metaDirName

-- | The name of the file that holds the accounts' passwords, in the state
-- directory.
passwordFileName :: FilePath
passwordFileName = "build-account-passwords"

-- | Where the password file of the store whose directory is given is.
passwordFilePath :: FilePath -> FilePath
passwordFilePath store = stateDirectory store </> passwordFileName

-- | The name the new password file has in the state directory until it
-- replaces the old one, given the old one's name.
stagedName :: FilePath -> FilePath
stagedName name = name <> ".new"

-- | Where the file staged beside the password file at the path is.
stagedPath :: FilePath -> FilePath
stagedPath file = takeDirectory file </> stagedName (takeFileName file)

-- | How the state directory of the store whose full directory is given is
-- reached: the root of the store's handover, which is opened by its path,
-- and the names of the directories from it to the state directory, each
-- opened as an entry of the one before it.  The root is the store
-- directory's parent, or the store directory itself where that parent is
-- the drive's root, as 'handoverLayout' says, which follows Windows' path
-- rules on every platform.  'Nothing' for a path with no directory below
-- the drive's root.
stateWalk :: FilePath -> Maybe (FilePath, [FilePath])
stateWalk store = do
  layout <- handoverLayout store
  pure (hlRoot layout, [Windows.takeFileName (hlStore layout) | hlRoot layout /= hlStore layout] <> [metaDirName])

-- | The identity of a file, which tells it from every other file of the
-- machine for as long as it exists: the serial number of its volume and
-- its 128-bit file ID as two halves.  It is for comparing, and no more is
-- said of its parts.
data FileIdentity = FileIdentity !Word64 !Word64 !Word64
  deriving (Eq, Show)

-- | The password file for the accounts given: for each, its name
-- ('slotName'), a tab, its password and a line feed, in UTF-8.
renderPasswordFile :: [(Slot, Password)] -> ByteString
renderPasswordFile = TE.encodeUtf8 . foldMap line
  where
    line (slot, Password password) = slotName slot <> "\t" <> password <> "\n"

-- | The accounts a password file holds, or why it is not a password file:
-- text that is not UTF-8, a line that is not an account's name and its
-- password, or an account named twice.  A message never holds a line's
-- text, which has a password in it.
parsePasswordFile :: ByteString -> Either Text [(Slot, Password)]
parsePasswordFile bytes = do
  text <- first (const "the password file is not UTF-8 text") (TE.decodeUtf8' bytes)
  entries <- traverse parseLine (zip [1 :: Int ..] (T.lines text))
  if Set.size (Set.fromList (map fst entries)) == length entries
    then Right entries
    else Left "the password file names an account twice"

-- | One line of a password file, given with its number in the file.
parseLine :: (Int, Text) -> Either Text (Slot, Password)
parseLine (lineNumber, line) = case T.splitOn "\t" line of
  [name, password]
    | Just slot <- parseSlotName name,
      Just secret <- passwordFromText password ->
        Right (slot, secret)
  _ -> Left ("line " <> T.pack (show lineNumber) <> " of the password file is not an account's name and its password, separated by a tab")

-- ---------------------------------------------------------------------------
-- Rights and denied directories
-- ---------------------------------------------------------------------------

-- | A right the group is granted.
data LogonRight
  = -- | To log on as a batch job, which each build's logon is.
    BatchLogon
  | -- | Denial of a logon at the machine's own console.
    DenyInteractiveLogon
  | -- | Denial of a logon over the network.
    DenyNetworkLogon
  | -- | Denial of a logon through Remote Desktop.
    DenyRemoteInteractiveLogon
  | -- | Denial of a logon as a service, which keeps the Service Control
    -- Manager from starting a service as one of the accounts.
    DenyServiceLogon
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every right the group is granted, in the order an install grants them.
allRights :: [LogonRight]
allRights = [minBound .. maxBound]

-- | The name Windows gives a right, as the Local Security Policy spells
-- it.
rightName :: LogonRight -> Text
rightName BatchLogon = "SeBatchLogonRight"
rightName DenyInteractiveLogon = "SeDenyInteractiveLogonRight"
rightName DenyNetworkLogon = "SeDenyNetworkLogonRight"
rightName DenyRemoteInteractiveLogon = "SeDenyRemoteInteractiveLogonRight"
rightName DenyServiceLogon = "SeDenyServiceLogonRight"

-- | A privilege the account the service runs as is granted: one of the two
-- that start a process as another account, which a service that builds as
-- a build account holds, or the one that creates a symbolic link.
data ServicePrivilege
  = -- | @SeAssignPrimaryTokenPrivilege@, to start a process under another
    -- account's token.
    AssignPrimaryToken
  | -- | @SeIncreaseQuotaPrivilege@, which starting a process under another
    -- account's token takes too.
    IncreaseQuota
  | -- | @SeCreateSymbolicLinkPrivilege@, which Windows asks of a process
    -- that creates a symbolic link, so the service holds it, disabled, to
    -- put a link into the store wherever it writes one.  It is no privilege
    -- that starts a build.
    CreateSymbolicLink
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every privilege the service's account is granted, in the order an
-- install grants them.  A service that starts builds as build accounts
-- holds the 'startPrivileges' among them.
allServicePrivileges :: [ServicePrivilege]
allServicePrivileges = [minBound .. maxBound]

-- | What the service's account holds a privilege for.
data PrivilegePurpose
  = -- | Starting a process as another account, which takes both such
    -- privileges ('Nix.Builder.BuildUser.classifyPrivileges').
    StartsProcesses
  | -- | Creating a symbolic link, which the service does to store a path
    -- that holds one.
    CreatesLinks
  deriving (Eq, Show)

-- | What the service's account holds the privilege for.
privilegePurpose :: ServicePrivilege -> PrivilegePurpose
privilegePurpose AssignPrimaryToken = StartsProcesses
privilegePurpose IncreaseQuota = StartsProcesses
privilegePurpose CreateSymbolicLink = CreatesLinks

-- | The privileges that start a process as another account, which a token
-- must hold both of for the service to run a build as a build account: the
-- 'allServicePrivileges' whose purpose is 'StartsProcesses'.
startPrivileges :: [ServicePrivilege]
startPrivileges = filter ((== StartsProcesses) . privilegePurpose) allServicePrivileges

-- | What a running service says where its token lacks the privilege that
-- creates a symbolic link, given the names of the privileges the token holds,
-- or 'Nothing' where it holds it.  A service whose install neither granted
-- it nor registered the service with it lacks it, and @nova-nix daemon
-- install@ does both.
symbolicLinkGap :: [Text] -> Maybe Text
symbolicLinkGap held
  | name `elem` held = Nothing
  | otherwise = Just ("the service's token lacks " <> name <> ", so it cannot store a path that holds a symbolic link; run nova-nix daemon install again, which grants the account the privilege and registers the service with it")
  where
    name = servicePrivilegeName CreateSymbolicLink

-- | The name Windows gives a privilege, as the Local Security Policy spells
-- it.
servicePrivilegeName :: ServicePrivilege -> Text
servicePrivilegeName AssignPrimaryToken = "SeAssignPrimaryTokenPrivilege"
servicePrivilegeName IncreaseQuota = "SeIncreaseQuotaPrivilege"
servicePrivilegeName CreateSymbolicLink = "SeCreateSymbolicLinkPrivilege"

-- | A directory that every account may create in, and in which the group
-- is denied creating.
data DenyTarget
  = -- | The root of the system drive.
    DriveRoot
  | -- | ProgramData, the folder of the data that programs share.
    ProgramData
  | -- | The public profile's folder, @C:\\Users\\Public@.
    PublicFolder
  | -- | The system's temporary directory, below the Windows directory.
    WindowsTemp
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every directory the group is denied creating in, in the order an
-- install does it.
allDenyTargets :: [DenyTarget]
allDenyTargets = [minBound .. maxBound]

-- | The access every directory's entry denies the group: creating a file
-- in it and creating a subdirectory in it.
denyMask :: Word32
denyMask = fileAddFile .|. fileAddSubdirectory

-- | What a directory is called in a message.
denyTargetName :: DenyTarget -> Text
denyTargetName DriveRoot = "the root of the system drive"
denyTargetName ProgramData = "the ProgramData folder"
denyTargetName PublicFolder = "the public profile's folder"
denyTargetName WindowsTemp = "the Windows temporary directory"

-- ---------------------------------------------------------------------------
-- What is there
-- ---------------------------------------------------------------------------

-- | Where in the access list of a directory the entry that denies the group
-- is.
data DenyPlace
  = -- | With only entries that deny before it, where it has effect.
    DenyEffective
  | -- | After an entry that does not deny, where an entry that allows the
    -- group what it denies leaves it without effect.
    DenyShadowed
  deriving (Eq, Show)

-- | What holds a local name: its SID, which is how a later step is sure it
-- changes the same account or group, and its comment, which is how
-- nova-nix's own are known.
data Occupant
  = -- | Nothing does.
    Vacant
  | -- | An account does.
    Account !Sid !Text
  | -- | A group does.
    Group !Sid !Text
  deriving (Eq, Show)

-- | Whether the machine keeps its own accounts.
data DomainRole
  = -- | It is a domain controller, where a local account is a domain's.
    DomainController
  | -- | It is not.
    NotDomainController
  deriving (Eq, Show)

-- | Why a directory cannot have the entry that denies the group.
data DirectoryFault
  = -- | There is no such directory.
    DirectoryMissing
  | -- | There is a file or a link where it should be, which is not opened
    -- through.
    NotADirectory
  deriving (Eq, Show)

-- | Why something at the place the password file goes is not a regular file
-- with one name that the installer can open to read, and to delete as the
-- replacement of it needs.
data FileFault
  = -- | A directory is there.
    FileIsDirectory
  | -- | A link is there, which is acted on and never followed.
    FileIsLink
  | -- | The file has more than one name.
    FileHasSeveralNames
  | -- | The file cannot be opened to read it and delete it, for this Win32
    -- error: one that another process holds open without sharing its
    -- deletion, or whose access list refuses the installer.
    FileNotOpenable !Word32
  deriving (Eq, Show)

-- | What is at the place the password file goes.
data FileState
  = -- | The state directory it is in does not exist.
    StateMissing
  | -- | The state directory, or a directory on the way to it from the root
    -- of the handover, is a file or a link, which is not opened through.
    StateNotADirectory
  | -- | The state directory exists and the file does not.
    FileAbsent
  | -- | The file exists and was read: the accounts and passwords it holds,
    -- or why it is not a file nova-nix wrote.  Passwords are taken from a
    -- file that Administrators own alone.
    FilePresent !(Either Text [(Slot, Password)])
  | -- | A regular file with one name exists and was not read, as a survey
    -- that needs to know only that it can be removed does not read it.  An
    -- install never replaces one, since it does not know what is in it.
    FileUnread
  | -- | Something is there that is not a file to replace.
    FileBlocked !FileFault
  deriving (Eq, Show)

-- | What an inspection of a regular file with one name read of it.
data Reading
  = -- | Nothing: it asked how the file stands and what its identity is, and
    -- the file was not opened to be read.
    Unread
  | -- | The owner of the file, which a file can lack, and the bytes it
    -- holds, both read through one handle.
    Contents !(Maybe Sid) !ByteString
  deriving (Eq, Show)

-- | How the password file stands, given the status @nn_build_file_state@
-- gave (@NN_BUILD_FILE_*@), the Windows error that says why a file cannot
-- be opened or read, and what the inspection read of it; or an error for a
-- status it does not have.  A file that was read is a password file only
-- where Administrators own it, which is the owner of the file an install
-- writes and which neither the service nor an unelevated process can assign;
-- the bytes of a file another account owns are not looked at.
fileStateOf :: Int -> Word32 -> Reading -> Either Text FileState
fileStateOf status detail reading
  | status == statusStateMissing = Right StateMissing
  | status == statusStateNotDirectory = Right StateNotADirectory
  | status == statusAbsent = Right FileAbsent
  | status == statusPresent = Right (presentState reading)
  | status == statusIsDirectory = Right (FileBlocked FileIsDirectory)
  | status == statusIsLink = Right (FileBlocked FileIsLink)
  | status == statusHasNames = Right (FileBlocked FileHasSeveralNames)
  | status == statusNotOpenable = Right (FileBlocked (FileNotOpenable detail))
  | status == statusUnreadable = Right (FilePresent (Left (unreadableReason detail)))
  | otherwise = Left ("nn_build_file_state answered a status it does not have: " <> T.pack (show status))

-- | A regular file with one name, given what was read of it.
presentState :: Reading -> FileState
presentState Unread = FileUnread
presentState (Contents owner bytes) = FilePresent $ case owner of
  Just sid | sid == administratorsSid -> parsePasswordFile bytes
  _ -> Left (ownerReason owner)

-- | Why a file that Administrators do not own is not a password file
-- nova-nix wrote, given its owner where it has one.
ownerReason :: Maybe Sid -> Text
ownerReason (Just sid) = "it is owned by " <> sidText sid <> ", and Administrators own the file an install writes"
ownerReason Nothing = "it has no owner, and Administrators own the file an install writes"

-- | Why a file whose bytes could not be had is not a password file nova-nix
-- wrote, given the Windows error.
unreadableReason :: Word32 -> Text
unreadableReason code
  | code == errorFileTooLarge = "it is longer than a password file is"
  | otherwise = "it could not be read (Windows error " <> T.pack (show code) <> ")"

-- | @ERROR_FILE_TOO_LARGE@ (winerror.h), which @nn_build_file_state@ gives
-- as the reason of a file longer than a password file is.
errorFileTooLarge :: Word32
errorFileTooLarge = 223

-- | The statuses of @nn_build_file_state@ (@NN_BUILD_FILE_STATE_MISSING@ to
-- @NN_BUILD_FILE_UNREADABLE@ of nn_build_accounts.h), in order.
statusStateMissing, statusStateNotDirectory, statusAbsent, statusPresent, statusIsDirectory, statusIsLink, statusHasNames, statusNotOpenable, statusUnreadable :: Int
statusStateMissing = 0
statusStateNotDirectory = 1
statusAbsent = 2
statusPresent = 3
statusIsDirectory = 4
statusIsLink = 5
statusHasNames = 6
statusNotOpenable = 7
statusUnreadable = 8

-- | What is at the name the new password file is written under, which an
-- install that stopped may have left.
data StagedEntry
  = -- | A regular file with one name, which has this identity: a file an
    -- install wrote.
    StagedFile !FileIdentity
  | -- | A link or a directory, which nothing of nova-nix's is and which an
    -- uninstall deletes as itself, never following a link.
    StagedLinkOrDirectory
  deriving (Eq, Show)

-- | The entry at the name the new password file is written under, given how
-- it stands ('fileStateOf') and its identity: a regular file with one name,
-- read or not, or a link or a directory.  'Nothing' where nothing is there,
-- and for what an uninstall leaves, a file with several names or one that
-- cannot be opened.
stagedEntryOf :: FileState -> FileIdentity -> Maybe StagedEntry
stagedEntryOf state identity = case state of
  FilePresent _ -> Just (StagedFile identity)
  FileUnread -> Just (StagedFile identity)
  FileBlocked FileIsLink -> Just StagedLinkOrDirectory
  FileBlocked FileIsDirectory -> Just StagedLinkOrDirectory
  _ -> Nothing

-- | What an install or an uninstall looks at of one pool.
data PoolSurvey = PoolSurvey
  { -- | What holds the group's name.
    psGroup :: !Occupant,
    -- | What holds the name of each account that is there and is named
    -- like a build account of the pool, by number.
    psAccounts :: !(Map Int Occupant),
    -- | The rights the group holds.
    psRights :: !(Set LogonRight),
    -- | The directories whose lists have the entry that denies the group,
    -- and where in the list it is.
    psDenied :: !(Map DenyTarget DenyPlace)
  }
  deriving (Eq, Show)

-- | What an install or an uninstall looks at before it plans.
data Survey = Survey
  { -- | Whether the machine is a domain controller.
    svDomain :: !DomainRole,
    -- | What there is of each pool; a pool not named has nothing.
    svPools :: !(Map AccountPool PoolSurvey),
    -- | The directories that cannot have the entries that deny the groups.
    svFaults :: !(Map DenyTarget DirectoryFault),
    -- | What the registry holds for each COM limit; one not named is
    -- absent, which an install refuses.
    svComLimits :: !(Map ComLimit LimitValue),
    -- | The COM limits that Group Policy sets, which COM reads in place of
    -- the registry's own.
    svComPolicy :: !(Set ComLimit),
    -- | What is at the place the password file goes.
    svFile :: !FileState,
    -- | What an install that stopped left at the name the new password file
    -- is written under, where it left something an uninstall removes.
    svStaged :: !(Maybe StagedEntry),
    -- | The system configuration folder and the @nix.conf@ in it, which an
    -- install looks at and an uninstall does not.
    svConfig :: !SystemConfig,
    -- | The store's directory, which an install looks at to give it the
    -- layout of a service's store and an uninstall to hand it back.
    svStore :: !StoreDirectory,
    -- | What the install makes of the store, found when its handover was
    -- checked: the state directory the password file goes in is missing,
    -- and is no refusal, where the install makes it.  An uninstall makes
    -- nothing.
    svMaking :: !StoreMaking,
    -- | What the filtering engine holds of the network rule, or why it
    -- could not be asked.
    svNetwork :: !(Either Text RuleSurvey),
    -- | The principals the socket driver's access list allows, which the
    -- network rule's filters name, or why they could not be read.
    svPrincipals :: !(Either Text [Sid]),
    -- | The privileges the service's account holds, found by its SID, which
    -- a service that is not registered has too.
    svService :: !(Set ServicePrivilege),
    -- | How many rights of every kind the policy holds for that account,
    -- those that are not these privileges and those another party granted
    -- included.
    svServiceRights :: !Int
  }
  deriving (Eq, Show)

-- | What an install looks at of the store's directory, which it gives the
-- owner, the access list and the label of a store the service makes.
data StoreDirectory
  = -- | Nothing: no store is known, or the run does not look.
    StoreUnplaced
  | -- | The directory at this path, with its owner and access list as
    -- Windows reads them back and whether it carries the Low label, or
    -- 'Nothing' where it is not there or cannot be read.
    StoreAt !FilePath !(Maybe (DirSecurity, Bool))
  deriving (Eq, Show)

-- | What a survey found of a pool: nothing where it did not look at it.
poolSurvey :: AccountPool -> Survey -> PoolSurvey
poolSurvey pool = Map.findWithDefault (PoolSurvey Vacant Map.empty Set.empty Map.empty) pool . svPools

-- | Where an install looks at the system configuration: the folder it makes,
-- and why the service would refuse the files it reads beyond what the install
-- checks of that folder and its @nix.conf@, which the caller finds by the walk
-- the service reads them by.
data ConfigPlaces = ConfigPlaces
  { -- | The folder the install makes, in the machine's ProgramData folder.
    placesFolder :: !FilePath,
    -- | Each reason the service would refuse the system configuration it
    -- reads: a file it includes, and, where @NIX_CONF_DIR@ puts it in another
    -- folder as the service sees the variable, that file and the folders on
    -- the way to it.
    placesRefusals :: ![Text]
  }
  deriving (Eq, Show)

-- | What an install looks at of the system configuration.
data SystemConfig
  = -- | Nothing: the machine has no ProgramData folder to keep it in, or the
    -- run does not look.
    ConfigUnplaced
  | -- | The folder at this path as it stands, the @nix.conf@ in it
    -- ('configFileName') as it stands, and each reason the service would
    -- refuse the folders above the folder, or the file @NIX_CONF_DIR@ names.
    ConfigAt !FilePath !ConfigEntry !ConfigEntry ![Text]
  deriving (Eq, Show)

-- | The SID of the group where it is one nova-nix made.
ourGroup :: Occupant -> Maybe Sid
ourGroup (Group sid comment) | comment == groupComment = Just sid
ourGroup _ = Nothing

-- | The SID of the account where it is one nova-nix made.
ourAccount :: Occupant -> Maybe Sid
ourAccount (Account sid comment) | comment == accountComment = Just sid
ourAccount _ = Nothing

-- | The SID of the group of each pool whose group is one nova-nix made.
ourGroups :: Survey -> Map AccountPool Sid
ourGroups survey = Map.fromList [(pool, sid) | pool <- allPools, Just sid <- [ourGroup (psGroup (poolSurvey pool survey))]]

-- ---------------------------------------------------------------------------
-- What an install and an uninstall do
-- ---------------------------------------------------------------------------

-- | An install's steps and the SID of each group that is there already,
-- which the steps that act on a group are given before one makes it.  The
-- steps of the system configuration are apart from those of the accounts
-- because an install takes them before it stops the service and hands the
-- store over, and the others after.
data Plan = Plan
  { -- | The SID of the group of each pool whose group nova-nix made.
    planGroups :: !(Map AccountPool Sid),
    -- | The steps that make the system configuration folder, in the order
    -- they are taken.
    planConfig :: ![Step],
    -- | The steps of the build accounts, in the order they are taken.
    planSteps :: ![Step]
  }
  deriving (Eq, Show)

-- | One change an install makes.
data Step
  = -- | Write the new password file, for these accounts, under a name of
    -- its own beside the file at this path.
    StagePasswordFile !FilePath ![(Slot, Password)]
  | -- | Make the system configuration folder at this path, which is not
    -- there, with its owner and its protected access list.
    MakeConfigFolder !FilePath
  | -- | Give the system configuration folder at this path, which is there
    -- and which nothing refuses, its owner and its protected access list.
    ProtectConfigFolder !FilePath
  | -- | Give the store's directory at this path, which is there, the owner,
    -- the access list and the label a service's store has for the groups of
    -- the pools, so that it names both groups whatever it named before.
    ResetStoreDirectory !FilePath
  | -- | Make the group of the pool.
    MakeGroup !AccountPool
  | -- | Grant the pool's group these rights.
    GrantRights !AccountPool ![LogonRight]
  | -- | Deny the pool's group creating in a directory, where the directory's list
    -- had the entry that does so at this place, or none.  An entry the list
    -- had behind an entry that does not deny is put first and is not the
    -- install's to take away again.
    AddDeny !AccountPool !DenyTarget !(Maybe DenyPlace)
  | -- | Deny the pool's group every right of a COM limit, by an entry that has
    -- effect, where the limit had the entry at this place.  An entry the
    -- limit had behind an entry that allows is put first and is not the
    -- install's to take away again.
    AddComDeny !AccountPool !ComLimit !EntryPlace
  | -- | Add to the filtering engine the parts of the network rule it lacks,
    -- and replace the filters whose principals are stale, for the group of
    -- the ordinary pool, with the principals the socket driver's access list
    -- allows.  A part that is there is left as it is and is not the
    -- install's to take away again, and neither is a filter it replaced.
    AddNetworkRule !RuleAddition
  | -- | Make this account, with this password.
    MakeAccount !Slot !Password
  | -- | Give this account, whose SID is this and which is nova-nix's, this
    -- password, where the password file at this path held the one it has,
    -- if it did.
    ResetAccount !FilePath !Slot !Sid !Password !(Maybe Password)
  | -- | Remove this account, whose SID is this, which is nova-nix's and is
    -- above the count.
    DropAccount !Slot !Sid
  | -- | Replace the password file at this path, which held these accounts
    -- if it was there, with the one staged beside it.
    ReplacePasswordFile !FilePath !(Maybe [(Slot, Password)])
  | -- | Grant the service's account these privileges, which it lacks.
    GrantServicePrivileges ![ServicePrivilege]
  deriving (Eq, Show)

-- | One change an uninstall makes, or an install makes to undo a step, that
-- leaves the groups of the pools where they are.  Each is no failure for what
-- it removes being gone already.  The deletion of a group is not among them,
-- but a 'Change' of its own, which a run makes only where it has taken the
-- group's entries off the store ('GroupsDeleted') or undoes the making of the
-- group.
data Action
  = -- | Take these rights, and no others, from the group of the pool with
    -- this SID: what an install granted, where the group stays.
    RevokeRights !AccountPool !Sid ![LogonRight]
  | -- | Take every right the group of the pool with this SID holds, those
    -- of others too, so that no right is left on the SID of a group that is
    -- then deleted or kept, and a group that holds none has no network rule
    -- left.  An uninstall takes it after the pool's other actions, and
    -- before its group is deleted.
    RevokeAllRights !AccountPool !Sid
  | -- | Take these privileges, and no others, from the service's account:
    -- what an install granted.
    RevokeServicePrivileges ![ServicePrivilege]
  | -- | Take every right the service's account holds, those of others too,
    -- which an uninstall does as the service and its account go next.  The
    -- account is the one its SID names, which is there whether or not a
    -- service is registered.
    RevokeServiceRights
  | -- | Take away the entry that denies the group of the pool with this SID
    -- creating in a directory.
    RemoveDeny !AccountPool !Sid !DenyTarget
  | -- | Take away the entry that denies the group of the pool with this SID
    -- in a COM limit.
    RemoveComDeny !AccountPool !Sid !ComLimit
  | -- | Leave a COM limit as it is, for this reason, which says what is
    -- left: its value is bytes that are no descriptor to edit, so the entry
    -- that denies the group of the pool, if it has one, cannot be found and
    -- is not taken away.  It is performed as the failure with the reason,
    -- which an uninstall passes over and says at its end.
    LeaveComLimit !AccountPool !ComLimit !Text
  | -- | Remove these parts of the network rule from the filtering engine,
    -- which block the group of the ordinary pool with this SID, where it is
    -- there.
    RemoveNetworkRule !(Maybe Sid) !RuleParts
  | -- | Delete this account, which has this SID.
    DeleteAccount !Slot !Sid
  | -- | Give this account, which has this SID, this password.
    RestorePassword !Slot !Sid !Password
  | -- | Put this password of this account in the password file at this
    -- path, which is made if it is not there.
    KeepPassword !FilePath !Slot !Password
  | -- | Make the password file at this path hold these accounts.
    WritePasswordFile !FilePath ![(Slot, Password)]
  | -- | Delete the file staged beside the password file at this path, which
    -- has this identity, and no other file of its name.
    DeleteStagedFile !FilePath !FileIdentity
  | -- | Delete the link or the directory at the name the new password file
    -- is staged under, beside the password file at this path, as itself.
    DeleteStagedEntry !FilePath
  | -- | Delete the password file at this path.
    DeletePasswordFile !FilePath
  | -- | Put the owner and access list the system configuration folder at
    -- this path had back on it, where it still has those the install gave it.
    RestoreConfigFolder !FilePath !SavedSecurity
  | -- | Put the owner, the access list and the label the store's directory
    -- at this path had back on it, where it still has those the install gave
    -- it for the groups with these SIDs.
    RestoreStoreDirectory !FilePath ![Sid] !SavedStore
  | -- | Take the entries of the groups with these SIDs, which are nova-nix's,
    -- and the label from the store's directory at this path, where it still
    -- has the owner, access list and label the install gave it for them, so
    -- that no entry names a group an uninstall then deletes.
    HandBackStoreDirectory !FilePath ![Sid]
  deriving (Eq, Show)

-- | What a run carries out one at a time: an 'Action', or the deletion of
-- the group of a pool, which an uninstall makes only after the hand back of
-- the store ('GroupsDeleted') and an install makes only to undo the making
-- of the group.
data Change
  = -- | Carry out this action.
    Take !Action
  | -- | Delete the group of the pool, which has this SID.
    DeleteGroup !AccountPool !Sid
  deriving (Eq, Show)

-- | What an uninstall of the build accounts does, given the preview of the
-- hand back of the store it names: nothing is done to a store without one,
-- and a store is handed back only with the preview that found it can be.
-- 'runUninstall' says in what order the parts are done: where a store is
-- named, its files, then the service's rights, then its directory and the
-- store, then the pools, and the groups last; where none is, the service's
-- rights, then the pools; the order of the fields says nothing of it.  What the
-- types hold is that the files and the groups' deletion exist only where a
-- store is named, as parts of a t'StoreHandBack', and that the pools' part,
-- an 'Action' list, cannot hold the deletion of a group, which is a
-- 'Change' of its own and is made only from the groups that a t'StoreHandBack'
-- holds.
data Uninstall preview = Uninstall
  { -- | What is taken of the service's account, which an uninstall does
    -- whether or not a store is named: every right the policy holds for it,
    -- where it holds any.  Windows does not start a service whose account
    -- lacks a privilege its registration names, so these are taken only
    -- after the files, which a run can stop at and leave the service as it
    -- was, and before the store and the pools, which a run that stops in
    -- leaves to be run again.
    uninstallServiceRights :: ![Action],
    -- | What is taken of the pools, each pool's in the order of 'allPools':
    -- the entries that deny its group, its entries in the COM limits, its
    -- accounts, for the ordinary pool the network rule, and every right of
    -- its group.  Its group is not among them: 'uninstallGroups' says what
    -- is done to that.
    uninstallPools :: ![Action],
    -- | What is done to the groups of the pools that are nova-nix's.
    uninstallGroups :: !(GroupsEnd preview)
  }
  deriving (Eq, Show)

-- | What an uninstall does to the groups of the build accounts that are
-- nova-nix's, which is a deletion only after the store is handed back.
data GroupsEnd preview
  = -- | Keeps these groups, each with its pool, since no store is named, and
    -- the store's directory and the paths registered in it may carry entries
    -- for a group, which a deleted group would leave naming nothing.  The
    -- uninstall says each is kept, and why ('groupKeptReason').
    GroupsKept ![(AccountPool, Sid)]
  | -- | Hands the store back, which takes the entries of the groups it
    -- holds off every node of the store, before anything of a pool is taken,
    -- and then deletes those groups, after the rest of the uninstall.
    GroupsDeleted !(StoreHandBack preview)
  deriving (Eq, Show)

-- | The hand back of the store an uninstall names, and the groups it takes
-- the entries of, which the uninstall then deletes.
data StoreHandBack preview = StoreHandBack
  { -- | The path of the store's directory.
    handBackStore :: !FilePath,
    -- | The files removed first: what an install that stopped left at the
    -- name of the new password file, and the password file.  A password file
    -- or a staged file that cannot be removed stops the run before the store
    -- is handed back, since the hand back puts the user who runs the
    -- uninstall in the access list of every node it walks, a file among
    -- them, so that the user's ordinary processes could read the passwords
    -- of accounts that are still there.  A staged link or directory holds no
    -- password, and one that cannot be removed is passed over.
    handBackFiles :: ![Action],
    -- | What is done before the walk of the store, which is the store's
    -- directory taking the groups' entries and the label off in one call
    -- where it has exactly what an install gives it: none, or one action.
    handBackFirst :: ![Action],
    -- | The groups that are nova-nix's, each with its pool, in the order
    -- of 'allPools': the walk takes their entries off every node, and the
    -- uninstall deletes them.
    handBackGroups :: ![(AccountPool, Sid)],
    -- | What the hand back holds to, which a preview of it made: the plan
    -- @checkHandover@ of "Nix.Store.Access" found, for the walk that writes.
    handBackPreview :: !preview
  }
  deriving (Eq, Show)

-- | The groups a hand back of the store takes the entries of, each by the
-- name of its pool, which a refusal says it by, and its SID.
handBackDropped :: StoreHandBack preview -> [DroppedGroup]
handBackDropped store = [DroppedGroup (T.unpack (poolName pool)) sid | (pool, sid) <- handBackGroups store]

-- | The paths of the entries the hand back of the store removes before it
-- walks the store: the password file, and what an install that stopped left
-- at the name of the new one.  A preview of the walk leaves them out, since
-- the walk does not meet them, and so counts what the walk rewrites.
handBackRemoved :: StoreHandBack preview -> [FilePath]
handBackRemoved store = concatMap removedBy (handBackFiles store)
  where
    removedBy (DeleteStagedFile file _) = [stagedPath file]
    removedBy (DeleteStagedEntry file) = [stagedPath file]
    removedBy (DeletePasswordFile file) = [file]
    removedBy _ = []

-- | The path of the store's directory that an uninstall hands back, where it
-- names one.
uninstallStoreDirectory :: Uninstall preview -> Maybe FilePath
uninstallStoreDirectory uninstall = case uninstallGroups uninstall of
  GroupsDeleted store -> Just (handBackStore store)
  GroupsKept _ -> Nothing

-- | Preview the hand back of the store an uninstall names with the function
-- given, which is a preview that finds the store can be handed back or says
-- it cannot, so that the uninstall that holds it has a preview for the
-- hand back it makes.  An uninstall that names no store has none to make.
previewing :: (Applicative f) => (StoreHandBack () -> f preview) -> Uninstall () -> f (Uninstall preview)
previewing preview (Uninstall service pools ending) =
  Uninstall service pools <$> case ending of
    GroupsKept groups -> pure (GroupsKept groups)
    GroupsDeleted store -> (\held -> GroupsDeleted store {handBackPreview = held}) <$> preview store

-- | What undoes a step.
data Undo
  = -- | An action does.
    Reverse !Action
  | -- | Deleting the group of this pool, which has this SID, does.
    ReverseGroup !AccountPool !Sid
  | -- | An action keeps what cannot be put back, and this says what it
    -- kept.
    Retain !Action !Text
  | -- | An action does, and where it fails a second action keeps what is
    -- left, which this says.
    ReverseOrRetain !Action !Action !Text
  | -- | Nothing does, for this reason.
    Irreversible !Text
  deriving (Eq, Show)

-- | What a step did, as far as undoing it needs to know, which a failed
-- step says of the part it had done.
data Effect
  = -- | Nothing that is undone.
    Unchanged
  | -- | A group or an account with this SID was made, or an account with
    -- it was changed or removed.
    Touched !Sid
  | -- | The new password file was written, and has this identity.
    Staged !FileIdentity
  | -- | The entry that denies the group was put first in a directory's
    -- list or a COM limit: written where there was none, or moved from where
    -- it was.
    Denied
  | -- | These parts of the network rule were added to the filtering engine,
    -- where it had none of them.
    RuleMade !RuleParts
  | -- | The staged file was put in the password file's place.
    Replaced
  | -- | The system configuration folder was made.
    ConfigMade
  | -- | The system configuration folder was given its owner and its access
    -- list, and had these before.
    ConfigProtected !SavedSecurity
  | -- | The store's directory was given the owner, the access list and the
    -- label of a service's store, and had these before.
    StoreReset !SavedStore
  | -- | The service's account was granted the privileges the step names.
    Granted
  deriving (Eq, Show)

-- | What the steps taken so far leave for those after them.
data Progress = Progress
  { -- | The SID of the group of each pool whose group is known.
    prGroups :: !(Map AccountPool Sid),
    -- | The identity of the new password file, once it is written.
    prStaged :: !(Maybe FileIdentity)
  }
  deriving (Eq, Show)

-- | The steps of an install, given the path of the password file, the
-- passwords of the accounts it makes and what is there, or each reason it
-- is refused.  The pools it installs are those the passwords are for.  The
-- steps are in the order they are taken: the system configuration folder,
-- which an install makes before it stops the service and hands the store
-- over, so that a node that is not what the survey saw fails the install
-- before the service or the store has changed, the new password file, which
-- can fail for want of room or of rights before anything of the accounts has
-- changed, then for each pool its group, its rights, the entries, each
-- account and the surplus accounts, then the replacement of the old file,
-- and last the grant of the service's privileges it lacks, so that the
-- service holds them only once everything that confines a build account is
-- there.  The accounts are the ones the passwords are for.
installPlan :: FilePath -> Map Slot Password -> Survey -> Either (NonEmpty Text) [Step]
installPlan file passwords survey = case NE.nonEmpty (installRefusals file passwords survey) of
  Just refusals -> Left refusals
  Nothing -> Right (installSteps file passwords survey)

-- | The pools the passwords are for.
pooled :: Map Slot Password -> [AccountPool]
pooled passwords = [pool | pool <- allPools, any (\(Slot owner _) -> owner == pool) (Map.keys passwords)]

-- | Everything that stops an install: a machine whose accounts are a
-- domain's, a group or an account that is not nova-nix's, a directory that
-- cannot have its entry, a place the password file cannot go, and a system
-- configuration that cannot be made the machine's.
installRefusals :: FilePath -> Map Slot Password -> Survey -> [Text]
installRefusals file passwords survey =
  [domainRefusal | svDomain survey == DomainController]
    <> concat [maybeToList (groupRefusal pool (psGroup surveyed)) | pool <- pooled passwords, let surveyed = poolSurvey pool survey]
    <> [refusal | pool <- pooled passwords, (number, occupant) <- Map.toAscList (psAccounts (poolSurvey pool survey)), Map.member (Slot pool number) passwords, refusal <- maybeToList (accountRefusal (Slot pool number) occupant)]
    <> [directoryRefusal target fault | (target, fault) <- Map.toAscList (svFaults survey)]
    <> [policyRefusal limit | limit <- allComLimits, limit `Set.member` svComPolicy survey]
    <> [reason | limit <- allComLimits, Left reason <- [limitPlace limit Nothing (limitValueOf limit survey)]]
    <> fileRefusal file (svMaking survey) (svFile survey)
    <> configRefusals (svConfig survey)
    <> concat [networkRefusals survey | OrdinaryPool `elem` pooled passwords]

-- | Why the network rule cannot be added: the filtering engine cannot be
-- asked, it holds a part of the rule that was changed, that names a group
-- other than the one the install makes or that has a fault, or the
-- principals its filters name cannot be read.
networkRefusals :: Survey -> [Text]
networkRefusals survey = either pure refusals (svNetwork survey)
  where
    refusals rule = ruleRefusals (ourGroup (psGroup (poolSurvey OrdinaryPool survey))) rule <> either pure (const []) (svPrincipals survey)

-- | Why a domain controller is refused.
domainRefusal :: Text
domainRefusal = "this machine is a domain controller, where a local account is an account of the domain, so nova-nix does not make the build accounts here; use a machine that is not one"

-- | Why a pool's group name is taken, or 'Nothing' where it is free or the
-- group is nova-nix's.
groupRefusal :: AccountPool -> Occupant -> Maybe Text
groupRefusal pool occupant = case occupant of
  Account _ _ -> Just ("an account is named " <> name <> ", which the build accounts' group needs the name of; rename or remove it first")
  Group _ comment
    | comment /= groupComment -> Just ("a local group named " <> name <> " exists that nova-nix did not make: its comment is " <> quoted comment <> ", and the groups nova-nix makes have the comment " <> quoted groupComment <> "; rename or remove it first")
  _ -> Nothing
  where
    name = poolName pool

-- | Why the name of an account is taken, or 'Nothing' where it is free or
-- the account is nova-nix's.
accountRefusal :: Slot -> Occupant -> Maybe Text
accountRefusal slot occupant = case occupant of
  Group _ _ -> Just ("a local group is named " <> name <> ", which the build account of that name needs; rename or remove it first")
  Account _ comment
    | comment /= accountComment -> Just ("a local account named " <> name <> " exists that nova-nix did not make: its comment is " <> quoted comment <> ", and the accounts nova-nix makes have the comment " <> quoted accountComment <> "; rename or remove it first")
  _ -> Nothing
  where
    name = slotName slot

-- | A comment in a message.
quoted :: Text -> Text
quoted text = "\"" <> text <> "\""

-- | Why a directory cannot have the entry, given what is wrong with it.
directoryRefusal :: DenyTarget -> DirectoryFault -> Text
directoryRefusal target fault = case fault of
  DirectoryMissing -> denyTargetName target <> " does not exist, and the build accounts are denied creating in it"
  NotADirectory -> denyTargetName target <> " is a file or a link and no directory, and the build accounts are denied creating in it"

-- | What the registry holds for a COM limit, as a survey found it.
limitValueOf :: ComLimit -> Survey -> LimitValue
limitValueOf limit = Map.findWithDefault LimitAbsent limit . svComLimits

-- | Why a COM limit that Group Policy sets is refused: COM reads the
-- policy's value in place of the one an install changes, so an entry put
-- there would deny the groups nothing.
policyRefusal :: ComLimit -> Text
policyRefusal limit = "Group Policy sets " <> limitValueName limit <> " in " <> policyKeyName <> ", which COM reads in place of the one in " <> oleKeyName <> " that the build accounts' groups are to be denied in; remove the policy setting"

-- | Why the password file cannot go where it goes, given its path, what the
-- install makes of the store and what is there, or nothing where it can.  A
-- state directory that is missing is made by the install where it makes any
-- of the store, so it is no refusal then; where the install found it there
-- and it has gone since, it is, as a state directory the install does not
-- make.
fileRefusal :: FilePath -> StoreMaking -> FileState -> [Text]
fileRefusal file making state = case state of
  StateMissing
    | making == MakesNone -> [directory <> " does not exist, and the build accounts' passwords are kept in it; it was there when the install looked at the store, and an install run again makes it"]
    | otherwise -> []
  StateNotADirectory -> [directory <> " is a file or a link and no directory, or a directory above it in the store is a link, and the build accounts' passwords are kept in it; a link is not followed, so remove it and run install again"]
  FileBlocked fault -> [blockedRefusal path fault]
  FilePresent (Left problem) -> [path <> " is not a password file nova-nix wrote (" <> problem <> "), and an install replaces it; move it away first"]
  FilePresent (Right _) -> []
  FileUnread -> [path <> " was not read, and an install does not replace a file it has not read"]
  FileAbsent -> []
  where
    directory = T.pack (takeDirectory file)
    path = T.pack file

-- | Why the thing at the password file's place is not one an install
-- replaces, given the path and what is wrong with it.
blockedRefusal :: Text -> FileFault -> Text
blockedRefusal path fault = case fault of
  FileIsDirectory -> "a directory is at " <> path <> ", where the file of the build accounts' passwords goes"
  FileIsLink -> "a link is at " <> path <> ", where the file of the build accounts' passwords goes, and a link is not followed; remove it first"
  FileHasSeveralNames -> "the file of the build accounts' passwords at " <> path <> " has more than one name, and an install replaces it; remove the other names first"
  FileNotOpenable code -> "the file of the build accounts' passwords at " <> path <> " cannot be opened to read it and delete it (Windows error " <> T.pack (show code) <> "), and an install replaces it; close what has it open first"

-- | Why the system configuration cannot be made the machine's, given what
-- is there: a folder that is a file or a link, a @nix.conf@ that is a link or
-- a folder, an entry that could not be opened to look at it, what
-- 'configNodeRefusals' finds against a folder or a @nix.conf@ that is there,
-- and what the service would refuse above the folder or where @NIX_CONF_DIR@
-- puts the file.  A node that an account other than SYSTEM, Administrators,
-- TrustedInstaller and an administrator owns or can change may hold what that
-- account wrote, or be held open by it still with the right to write a file
-- or to change a folder's owner or list or delete it, so it is replaced and
-- not taken over.
configRefusals :: SystemConfig -> [Text]
configRefusals ConfigUnplaced = []
configRefusals (ConfigAt folder folderEntry fileEntry serving) =
  nubOrd $
    entryRefusals (ConfigFolder folder) "is a file or a link and no folder, and the system configuration is kept in it" folderEntry
      <> entryRefusals (ConfigFile file) "is a link or a folder and no file, and it is the system configuration" fileEntry
      <> serving
  where
    file = folder </> configFileName
    entryRefusals node blocked entry = case entry of
      ConfigBlocked -> [T.pack (configNodePath node) <> " " <> blocked <> "; a link is not followed, so remove it and run install again"]
      ConfigPresent found -> map T.pack (configNodeRefusals node found)
      ConfigUnopened why -> [T.pack (unopenedRefusal node why)]
      ConfigAbsent -> []

-- | The step that makes the system configuration folder where it is not
-- there, or gives it the owner and protected access list it is to have where
-- it is there and has not.  The @nix.conf@ is never changed.
configSteps :: SystemConfig -> [Step]
configSteps ConfigUnplaced = []
configSteps (ConfigAt folder folderEntry _ _) = case folderEntry of
  ConfigAbsent -> [MakeConfigFolder folder]
  ConfigPresent found -> [ProtectConfigFolder folder | cfSecurity found /= systemConfigFolderSecurity]
  ConfigBlocked -> []
  ConfigUnopened _ -> []

-- | The plan of the steps of an install, given the SID of each group that is
-- there: the steps of the system configuration, which come first, and then
-- the rest.
splitPlan :: Map AccountPool Sid -> [Step] -> Plan
splitPlan groups steps = Plan groups config accounts
  where
    (config, accounts) = span isConfigStep steps
    isConfigStep step = case step of
      MakeConfigFolder _ -> True
      ProtectConfigFolder _ -> True
      _ -> False

-- | The steps of an install that nothing refuses.
installSteps :: FilePath -> Map Slot Password -> Survey -> [Step]
installSteps file passwords survey =
  configSteps (svConfig survey)
    <> [StagePasswordFile file (Map.toAscList passwords)]
    <> concatMap poolSteps (pooled passwords)
    <> storeSteps survey (pooled passwords)
    <> [ReplacePasswordFile file previous]
    <> [GrantServicePrivileges missing | not (null missing)]
  where
    missing = [privilege | privilege <- allServicePrivileges, privilege `Set.notMember` svService survey]
    previous = case svFile survey of
      FilePresent (Right entries) -> Just entries
      _ -> Nothing
    held = maybe Map.empty Map.fromList previous
    poolSteps pool =
      [MakeGroup pool | psGroup surveyed == Vacant]
        <> [GrantRights pool missingRights | not (null missingRights)]
        <> [AddDeny pool target before | target <- allDenyTargets, let before = Map.lookup target (psDenied surveyed), before /= Just DenyEffective]
        <> [AddComDeny pool limit place | limit <- allComLimits, Right place <- [limitPlace limit (ourGroup (psGroup surveyed)) (limitValueOf limit survey)], place /= EntryEffective]
        <> [AddNetworkRule addition | pool == OrdinaryPool, Right rule <- [svNetwork survey], Right principals <- [svPrincipals survey], let addition = ruleAddition principals rule, not (isNoAddition addition)]
        <> [accountStep slot password | (slot@(Slot owner _), password) <- Map.toAscList passwords, owner == pool]
        <> [DropAccount (Slot pool number) sid | (number, occupant) <- Map.toAscList (psAccounts surveyed), Slot pool number `Map.notMember` passwords, Just sid <- [ourAccount occupant]]
      where
        surveyed = poolSurvey pool survey
        missingRights = [right | right <- allRights, right `Set.notMember` psRights surveyed]
    accountStep slot@(Slot pool number) password = case Map.lookup number (psAccounts (poolSurvey pool survey)) >>= ourAccount of
      Just sid -> ResetAccount file slot sid password (Map.lookup slot held)
      Nothing -> MakeAccount slot password

-- | The step that gives the store's directory the owner, the access list and
-- the label of a service's store for the groups of the pools, where the
-- directory is there and has not got them: a group the install makes has a
-- SID the directory cannot name yet, so the directory is given them then.  A
-- store made before a group, before the label, or by another account has
-- what it had, and an install gives it what a store the service makes has.
-- A directory the install makes, which is not there to be looked at, is
-- given them the same way once it is made.
storeSteps :: Survey -> [AccountPool] -> [Step]
storeSteps survey installed = case svStore survey of
  StoreAt dir (Just found) | not (stands found) -> [ResetStoreDirectory dir]
  StoreAt dir Nothing | makesStore -> [ResetStoreDirectory dir]
  _ -> []
  where
    groups = ourGroups survey
    stands found = all (`Map.member` groups) installed && found == (storeDirectorySecurity (poolSids groups), True)
    makesStore = svMaking survey `elem` [MakesStore, MakesRoot]

-- | The SIDs of the groups of the pools that are known, in the order of
-- 'allPools', which is the order a store's directory names the groups in.
poolSids :: Map AccountPool Sid -> [Sid]
poolSids groups = [sid | pool <- allPools, Just sid <- [Map.lookup pool groups]]

-- | What puts back what a step changed, given the SID of each group there is
-- for the step to act on, and what the step did: the group or
-- account it made, the account whose password it set again or the account
-- it removed, once it had, the file it wrote, or the file it replaced.  A
-- step that did nothing needs nothing undone, so a name that was taken, a
-- file that was not written, one that was not replaced and an entry that
-- was not written are not undone: an undo removes only what this run made
-- or changed.  The system configuration folder is kept where this run made
-- it, and a folder it gave its owner and access list has the ones it had
-- put back.  An entry that denies the group is removed only where this run
-- wrote it, and not where the list had it already and the run only put it
-- first.  The undo of the new password file names the file it wrote, so that
-- no other file of that name is deleted.
stepUndo :: Map AccountPool Sid -> Effect -> Step -> [Undo]
stepUndo groups effect step = case step of
  StagePasswordFile file _ -> [Reverse (DeleteStagedFile file identity) | Staged identity <- [effect]]
  MakeConfigFolder folder -> [Irreversible (keptConfigFolder folder) | ConfigMade <- [effect]]
  ProtectConfigFolder folder -> [Reverse (RestoreConfigFolder folder before) | ConfigProtected before <- [effect]]
  ResetStoreDirectory dir -> [Reverse (RestoreStoreDirectory dir (poolSids groups) before) | StoreReset before <- [effect]]
  MakeGroup pool -> [ReverseGroup pool sid | Touched sid <- [effect]]
  GrantRights pool rights -> [Reverse (RevokeRights pool sid rights) | sid <- groupOf pool]
  AddDeny pool target before -> case (effect, before) of
    (Denied, Nothing) -> [Reverse (RemoveDeny pool sid target) | sid <- groupOf pool]
    _ -> []
  AddComDeny pool limit before -> case (effect, before) of
    (Denied, EntryMissing) -> [Reverse (RemoveComDeny pool sid limit) | sid <- groupOf pool]
    _ -> []
  AddNetworkRule _ -> [Reverse (RemoveNetworkRule (Map.lookup OrdinaryPool groups) made) | RuleMade made <- [effect], not (isNoParts made)]
  MakeAccount slot _ -> [Reverse (DeleteAccount slot sid) | Touched sid <- [effect]]
  ResetAccount file slot sid password previous -> case (effect, previous) of
    (Touched _, Just before) -> [ReverseOrRetain (RestorePassword slot sid before) (KeepPassword file slot password) (keptPassword file slot)]
    (Touched _, Nothing) -> [Retain (KeepPassword file slot password) (keptPassword file slot)]
    _ -> []
  DropAccount slot _ -> [Irreversible ("the account " <> slotName slot <> " was removed, and is not made again") | Touched _ <- [effect]]
  ReplacePasswordFile file previous -> [Reverse (maybe (DeletePasswordFile file) (WritePasswordFile file) previous) | Replaced <- [effect]]
  GrantServicePrivileges privileges -> [Reverse (RevokeServicePrivileges privileges) | Granted <- [effect]]
  where
    groupOf pool = maybeToList (Map.lookup pool groups)

-- | What is said of the system configuration folder a failed install made,
-- which is kept: it is empty and only administrators can change it, so it
-- holds nothing of the install's and gives no account a place to make it
-- first.
keptConfigFolder :: FilePath -> Text
keptConfigFolder folder = "the folder " <> T.pack folder <> ", which this install made, was kept, empty and protected, so that no other account can make it"

-- | What is said of a password that stays the one the account has, in the
-- password file at the path.
keptPassword :: FilePath -> Slot -> Text
keptPassword file slot = "the password of the account " <> slotName slot <> " was set again, and the new one is in the password file " <> T.pack file

-- | The uninstall of what is there, or why it is refused:
-- what an install that stopped left at the name of the new password file,
-- the file, every right of the service's account, the hand back of the
-- store, and for each pool the entries, the
-- COM entries, the accounts that are nova-nix's, every right of the group,
-- and the group, if it is nova-nix's, deleted or kept, each by the SID it
-- has, and a staged file by the identity it was found to have.  The store is
-- known where the survey names its directory, which is also where the
-- password file is.  Every part of the network rule the engine holds under
-- the rule's keys goes after the ordinary pool's accounts and before its
-- rights, so that no account of the group is left without the rule.  An
-- entry in a COM limit goes where the limit has one that denies the group
-- exactly as an install writes it, and where the limit holds bytes that are
-- no descriptor to edit, which may hold one, the limit is left and said to
-- be.  The group's rights are all taken, those of others too, as the last
-- of the pool's actions, since the group is then deleted, or is kept with
-- none, and a right left on a deleted group's SID would have no group to name
-- it.  The files go first, so that no hand back of the store walks over
-- them, and only where a store is named.  Where the policy holds any right
-- for the service's account, every one of them is taken next, so that the
-- service holds nothing that starts a build as a build account while what
-- confines one is removed, and so that a run that stops at a file, which
-- leaves the store and the accounts as they were, leaves a service that
-- starts; the account is found by its SID, so this is done where the service
-- is already gone.  The store's directory, where it still has exactly the
-- owner, entries and label an install gives it for the groups that are
-- nova-nix's, with or without the entry of the builds' containers'
-- capability ('installedStoreDirectory'), is handed back first
-- ('handBackFirst'),
-- and then the store, which takes the entries of those groups off every node
-- under its root, the registered paths among them, before any of a pool
-- goes.  A group is therefore deleted wherever a store is named, after all of
-- it, and kept, with none of its accounts, rights or entries, where none is,
-- since the store's nodes may still name it: the uninstall says so
-- ('groupKeptReason'), and a run again that names the store hands it back and
-- deletes the group.  What is not nova-nix's is not touched, and on a domain
-- controller, where nothing of nova-nix's was made, only the store is handed
-- back.
uninstallPlan :: Survey -> Either Text (Uninstall ())
uninstallPlan survey = maybe (Right (planned survey)) Left (removalRefusal survey)

-- | The uninstall of a machine that is not refused.
planned :: Survey -> Uninstall ()
planned survey
  | svDomain survey == DomainController = Uninstall [] [] (ending files [])
  | otherwise =
      Uninstall
        { uninstallServiceRights = [RevokeServiceRights | svServiceRights survey > 0],
          uninstallPools = concatMap poolRemoval allPools,
          uninstallGroups = ending files groups
        }
  where
    ending removed owned = case svStore survey of
      StoreAt dir found -> GroupsDeleted (StoreHandBack dir removed (directoryHandBack dir found owned) owned ())
      StoreUnplaced -> GroupsKept owned
    files = case svStore survey of
      StoreAt dir _ ->
        let path = passwordFilePath dir
         in [stagedRemoval path staged | staged <- maybeToList (svStaged survey)] <> [DeletePasswordFile path | removable (svFile survey)]
      StoreUnplaced -> []
    groups = [(pool, sid) | pool <- allPools, Just sid <- [Map.lookup pool (ourGroups survey)]]
    directoryHandBack dir found owned = case found of
      Just (security, True) | not (null owned), installedStoreDirectory (map snd owned) security -> [HandBackStoreDirectory dir (map snd owned)]
      _ -> []
    stagedRemoval path (StagedFile identity) = DeleteStagedFile path identity
    stagedRemoval path StagedLinkOrDirectory = DeleteStagedEntry path
    poolRemoval pool =
      [RemoveDeny pool sid target | sid <- groupSids, target <- allDenyTargets, target `Map.member` psDenied surveyed]
        <> concat [comActions pool sid limit | sid <- groupSids, limit <- allComLimits]
        <> [DeleteAccount (Slot pool number) sid | (number, occupant) <- Map.toAscList (psAccounts surveyed), sid <- maybeToList (ourAccount occupant)]
        <> [RemoveNetworkRule (ourGroup (psGroup surveyed)) parts | pool == OrdinaryPool, Right rule <- [svNetwork survey], let parts = presentParts rule, not (isNoParts parts)]
        <> [RevokeAllRights pool sid | sid <- groupSids]
      where
        surveyed = poolSurvey pool survey
        groupSids = maybeToList (ourGroup (psGroup surveyed))
    comActions pool sid limit = case (limitPlace limit (Just sid) value, value) of
      (Right place, _) | place `elem` [EntryEffective, EntryShadowed] -> [RemoveComDeny pool sid limit]
      (Left reason, LimitBytes _) -> [LeaveComLimit pool limit (reason <> "; an entry that denies the group may be in it")]
      _ -> []
      where
        value = limitValueOf limit survey
    removable state = case state of
      FilePresent _ -> True
      FileUnread -> True
      FileBlocked FileIsDirectory -> False
      FileBlocked _ -> True
      _ -> False

-- | Why an uninstall is refused.  Where a group of the build accounts is
-- nova-nix's and the store it names has a directory that is not there or
-- cannot be read: nothing shows whether the store still names the group, and
-- a store named by mistake looks like that.  Where the filtering engine
-- cannot be asked, which is the one way it removes the network rule: the
-- ordinary pool's group or an account of it is nova-nix's, which an install
-- made after the rule was there, so the rule may be.  That the group holds no
-- right does not show it is not: an install undone that could not remove the
-- rule still took its rights back, and Group Policy can take them.  A machine
-- with neither has no rule to remove, and an engine that is stopped does not
-- stop its uninstall.
removalRefusal :: Survey -> Maybe Text
removalRefusal survey
  | svDomain survey == DomainController = Nothing
  | otherwise = case (svStore survey, svNetwork survey) of
      (StoreAt dir Nothing, _) | not (null owned) -> Just (storeUnreadable dir owned)
      (_, Left reason) | ruleKnown -> Just (reason <> "; start the Base Filtering Engine service and run uninstall again, since the filters of the network rule are removed through it")
      _ -> Nothing
  where
    owned = [pool | pool <- allPools, Map.member pool (ourGroups survey)]
    ordinary = poolSurvey OrdinaryPool survey
    ruleKnown = isJust (ourGroup (psGroup ordinary)) || any (isJust . ourAccount) (Map.elems (psAccounts ordinary))

-- | Why an uninstall is refused for a store whose directory is not there or
-- cannot be read, given the directory and the pools whose groups are
-- nova-nix's, which are the groups it would delete.
storeUnreadable :: FilePath -> [AccountPool] -> Text
storeUnreadable dir pools = "the store's directory " <> T.pack dir <> " is not there or cannot be read, so nothing shows whether the store still has entries for the " <> groupsNamed pools <> ", which an uninstall deletes; name the store the service serves, or make an empty directory there if the store is gone, and run uninstall again"

-- | The groups of these pools, named as a message names them: @group nixbld@
-- for one, @groups nixbld and nixfod@ for more.
groupsNamed :: [AccountPool] -> Text
groupsNamed pools = case pools of
  [_] -> "group " <> names
  _ -> "groups " <> names
  where
    names = T.intercalate " and " (map poolName pools)

-- | The principals the plan's filters of the network rule name, which the
-- install shows, or none where the plan adds no filter.
planPrincipals :: Plan -> [Sid]
planPrincipals plan = concat [raPrincipals addition | AddNetworkRule addition <- planSteps plan]

-- | How many accounts of each pool the steps make or set the password of.
accountCount :: [Step] -> Map AccountPool Int
accountCount steps = Map.fromListWith (+) ([(pool, 1) | MakeAccount (Slot pool _) _ <- steps] <> [(pool, 1) | ResetAccount _ (Slot pool _) _ _ _ <- steps])

-- | What a step is, in a message.
describeStep :: Step -> Text
describeStep (StagePasswordFile file _) = "writing the new password file beside " <> T.pack file
describeStep (MakeConfigFolder folder) = "making the system configuration folder " <> T.pack folder
describeStep (ProtectConfigFolder folder) = "giving the system configuration folder " <> T.pack folder <> " its owner and access list"
describeStep (ResetStoreDirectory dir) = "giving the store's directory " <> T.pack dir <> " the owner, access list and label of a service's store, which name both groups"
describeStep (MakeGroup pool) = "making the group " <> poolName pool
describeStep (GrantRights pool rights) = "granting the group " <> poolName pool <> " the rights " <> T.intercalate ", " (map rightName rights)
describeStep (AddDeny pool target _) = "denying the group " <> poolName pool <> " creating in " <> denyTargetName target
describeStep (AddComDeny pool limit _) = "denying the group " <> poolName pool <> " every right that " <> limitValueName limit <> " limits"
describeStep (AddNetworkRule _) = "adding the filters that keep the group " <> poolName OrdinaryPool <> " off the network"
describeStep (MakeAccount slot _) = "making the account " <> slotName slot
describeStep (ResetAccount _ slot _ _ _) = "setting the password of the account " <> slotName slot
describeStep (DropAccount slot _) = "removing the account " <> slotName slot
describeStep (ReplacePasswordFile file _) = "replacing the password file " <> T.pack file
describeStep (GrantServicePrivileges privileges) = "granting the service's account the privileges " <> T.intercalate ", " (map servicePrivilegeName privileges)

-- | What a change is, in a message.
describeChange :: Change -> Text
describeChange (Take action) = describeAction action
describeChange (DeleteGroup pool _) = "removing the group " <> poolName pool

-- | What an action is, in a message.
describeAction :: Action -> Text
describeAction (RevokeRights pool _ rights) = "taking the rights " <> T.intercalate ", " (map rightName rights) <> " from the group " <> poolName pool
describeAction (RevokeAllRights pool _) = "taking every right from the group " <> poolName pool
describeAction (RevokeServicePrivileges privileges) = "taking the privileges " <> T.intercalate ", " (map servicePrivilegeName privileges) <> " from the service's account"
describeAction RevokeServiceRights = "taking every right from the service's account"
describeAction (RemoveDeny pool _ target) = "removing the entry that denies the group " <> poolName pool <> " creating in " <> denyTargetName target
describeAction (RemoveComDeny pool _ limit) = "removing the entry that denies the group " <> poolName pool <> " in " <> limitValueName limit
describeAction (LeaveComLimit pool limit _) = "looking in " <> limitValueName limit <> " for the entry that denies the group " <> poolName pool
describeAction (RemoveNetworkRule _ _) = "removing the filters that keep the group " <> poolName OrdinaryPool <> " off the network"
describeAction (DeleteAccount slot _) = "removing the account " <> slotName slot
describeAction (RestorePassword slot _ _) = "giving the account " <> slotName slot <> " the password it had"
describeAction (KeepPassword file slot _) = "keeping the password of the account " <> slotName slot <> " in the password file " <> T.pack file
describeAction (WritePasswordFile file _) = "putting back the password file " <> T.pack file
describeAction (DeleteStagedFile file _) = "removing the new password file staged beside " <> T.pack file
describeAction (DeleteStagedEntry file) = "removing the link or directory at " <> T.pack (stagedPath file) <> ", the name of the new password file staged beside " <> T.pack file
describeAction (DeletePasswordFile file) = "removing the password file " <> T.pack file
describeAction (RestoreConfigFolder folder _) = "putting back the owner and access list the system configuration folder " <> T.pack folder <> " had"
describeAction (RestoreStoreDirectory dir _ _) = "putting back the owner, access list and label the store's directory " <> T.pack dir <> " had"
describeAction (HandBackStoreDirectory dir _) = "taking the entries of the build accounts' groups and the label from the store's directory " <> T.pack dir

-- | What a command would do, as messages.
data Described = Described
  { -- | What it would change, one change to a message, in the order it makes
    -- them.
    describedChanges :: ![Text],
    -- | What it would say it left or passed over, which are no change, each
    -- as the message the command gives.
    describedNotes :: ![Text]
  }
  deriving (Eq, Show)

-- | What an uninstall would do, given how many nodes the preview of its hand
-- back of the store found it would rewrite.  The changes and the notes are
-- those of the run itself ('runUninstall'), collected without carrying any
-- out, so the order is the run's own, and a hand back that would rewrite no
-- node is no change.  A look in a COM limit that holds no descriptor to look
-- in changes nothing and is passed over, with the words the run gives.
describeRemoval :: (preview -> Int) -> Uninstall preview -> Described
describeRemoval nodesOf uninstall = Described (reverse changes) notes
  where
    (outcome, changes) = runState (runUninstall record handBack uninstall) []
    notes = either (const []) passedOverAccounts outcome
    record change = case change of
      Take (LeaveComLimit _ _ reason) -> pure (Left reason)
      _ -> noting (describeChange change) >> pure (Right ())
    handBack store = do
      let nodes = nodesOf (handBackPreview store)
      when (nodes > 0) (noting (describeHandBack store nodes))
      pure (Right nodes)
    noting :: Text -> State [Text] ()
    noting line = modify' (line :)

-- | What the hand back of the store of an uninstall is, in a message, given
-- how many nodes it rewrites: the store, and the groups whose entries it takes
-- off them.
describeHandBack :: StoreHandBack preview -> Int -> Text
describeHandBack store nodes = "handing back " <> describeEntries nodes <> " of the store " <> T.pack (handBackStore store) <> groups
  where
    groups = case map fst (handBackGroups store) of
      [] -> ""
      pools -> ", taking the entries of the " <> groupsNamed pools <> " off them"

-- | A count of entries of a store, as a message: @1 entry@, @12 entries@.
describeEntries :: Int -> Text
describeEntries count = T.pack (show count) <> if count == 1 then " entry" else " entries"

-- | Whether a failure of a change leaves the uninstall to go on, and what is
-- said of what was left, to follow the failure.  The look in a COM limit that
-- holds no descriptor does, since no run again could find the entry there,
-- and so does the removal of a link or a directory at the name of the new
-- password file, which holds no password and which the hand back walks as
-- any other node of the store.  Every other change removes what the next one
-- needs found, and the removal of a password file or a staged file stops the
-- run before the store is handed back.
passedOver :: Change -> Maybe Text
passedOver (Take (LeaveComLimit {})) = Just ""
passedOver (Take (DeleteStagedEntry _)) = Just leftToRemove
passedOver _ = Nothing

-- ---------------------------------------------------------------------------
-- Carrying a plan out
-- ---------------------------------------------------------------------------

-- | Take the steps in order with the function that performs one, given
-- what the steps before it left, a t'Progress', and the step, which answers
-- what the step did, as 'stepUndo' says, and how it ended.  The groups are
-- the ones given until a step makes one, and the staged file is the one the
-- step that wrote it did.  Where a step fails, undo it, as far as it had
-- gone, and each step before it ('unwind'), and give the failure and what
-- could not be undone ('rolledBack', worded for what the steps change); the
-- undos of the steps taken, the last first, where none fails.  The function
-- that performs an action is the one that undoes.
runSteps :: (Monad m) => Undoing -> Map AccountPool Sid -> (Progress -> Step -> m (Effect, Either Text ())) -> (Change -> m (Either Text ())) -> [Step] -> m (Either Text [Undo])
runSteps undoing initial perform act = go (Progress initial Nothing) []
  where
    go _ done [] = pure (Right (concat done))
    go progress done (step : rest) = do
      (effect, outcome) <- perform progress step
      let known = Progress (knownGroups progress step effect) (knownStaged progress effect)
          undos = stepUndo (prGroups known) effect step
      case outcome of
        Right () -> go known (undos : done) rest
        Left cause -> do
          leftovers <- unwind act (concat (undos : done))
          pure (Left (rolledBack undoing (describeStep step <> ": " <> cause) leftovers))
    knownGroups progress step effect = case (step, effect) of
      (MakeGroup pool, Touched sid) -> Map.insert pool sid (prGroups progress)
      _ -> prGroups progress
    knownStaged progress effect = case effect of
      Staged identity -> Just identity
      _ -> prStaged progress

-- | Undo, in the order given, with the function that performs an action,
-- and say what could not be undone: an undo that cannot be, and an action
-- that failed.  Every undo is taken whether an earlier one could be or
-- not, except the deletion of a group after an undo that names the group's
-- SID failed: an entry or a right left behind on the SID of a group that is
-- gone would belong to no one, so the group is left in place, and is said to
-- be, with its SID and the failure that is the reason.
unwind :: (Monad m) => (Change -> m (Either Text ())) -> [Undo] -> m [Text]
unwind act = go []
  where
    go _ [] = pure []
    go stranded (undo : rest) = do
      (said, remaining) <- undoOne act stranded undo
      (said <>) <$> go remaining rest

-- | The groups an undo that names their SID failed on, each with the
-- failure, as it is said of the group that is left in place.
type Stranded = [(Sid, Text)]

-- | What is left of one undoing: what cannot be put back, what was kept in
-- its place, and an action that failed, and the groups that are stranded
-- after it.
undoOne :: (Monad m) => (Change -> m (Either Text ())) -> Stranded -> Undo -> m ([Text], Stranded)
undoOne _ stranded (Irreversible reason) = pure ([reason], stranded)
undoOne act stranded (Reverse action) = do
  (problem, remaining) <- undoChange act stranded (Take action)
  pure (maybeToList problem, remaining)
undoOne act stranded (ReverseGroup pool sid) = do
  (problem, remaining) <- undoChange act stranded (DeleteGroup pool sid)
  pure (maybeToList problem, remaining)
undoOne act stranded (Retain action kept) = do
  (problem, remaining) <- undoChange act stranded (Take action)
  pure (maybe [kept] pure problem, remaining)
undoOne act stranded (ReverseOrRetain action fallback kept) = do
  (problem, remaining) <- undoChange act stranded (Take action)
  case problem of
    Nothing -> pure ([], remaining)
    Just said -> do
      (fallenBack, afterFallback) <- undoOne act remaining (Retain fallback kept)
      pure (said : fallenBack, afterFallback)

-- | Take one change of an undo, and say what went wrong with it, if
-- anything, and which groups are stranded after it.  A deletion of a
-- stranded group is not taken.  A change that names a group's SID and
-- fails strands the group, with the first failure that did.
undoChange :: (Monad m) => (Change -> m (Either Text ())) -> Stranded -> Change -> m (Maybe Text, Stranded)
undoChange act stranded change = case change of
  DeleteGroup pool sid | Just reason <- lookup sid stranded -> pure (Just (leftInPlace pool sid reason), stranded)
  _ -> do
    outcome <- act change
    pure $ case outcome of
      Right () -> (Nothing, stranded)
      Left cause -> (Just (describeChange change <> ": " <> cause), strand cause)
  where
    strand cause = case namedGroup change of
      Just sid | isNothing (lookup sid stranded) -> (sid, describeChange change <> " failed: " <> cause) : stranded
      _ -> stranded

-- | The SID of the group a change names: the group itself, and what is
-- kept in its name, its rights, the entries that deny it and the filters
-- that block it.
namedGroup :: Change -> Maybe Sid
namedGroup (DeleteGroup _ sid) = Just sid
namedGroup (Take action) = case action of
  RevokeRights _ sid _ -> Just sid
  RevokeAllRights _ sid -> Just sid
  RevokeServicePrivileges _ -> Nothing
  RevokeServiceRights -> Nothing
  RemoveDeny _ sid _ -> Just sid
  RemoveComDeny _ sid _ -> Just sid
  LeaveComLimit {} -> Nothing
  RemoveNetworkRule sid _ -> sid
  DeleteAccount _ _ -> Nothing
  RestorePassword {} -> Nothing
  KeepPassword {} -> Nothing
  WritePasswordFile _ _ -> Nothing
  DeleteStagedFile _ _ -> Nothing
  DeleteStagedEntry _ -> Nothing
  DeletePasswordFile _ -> Nothing
  RestoreConfigFolder _ _ -> Nothing
  RestoreStoreDirectory {} -> Nothing
  HandBackStoreDirectory {} -> Nothing

-- | What is said of a group an uninstall keeps, as the reason it is kept and
-- what to do to remove it: no store is named, so the store's directory and the
-- registered paths below it may still name the group, and a run that names
-- the store hands it back and removes the group.
groupKeptReason :: Text
groupKeptReason = "no store is named, so the store's directory and the paths registered in it may still have entries for the group, which a deleted group would leave naming nothing; nova-nix daemon uninstall --store DIR hands the store back, takes those entries off, and removes the group"

-- | What an uninstall says of the group of a pool it keeps.
keptGroupNote :: AccountPool -> Text
keptGroupNote pool = "keeping the group " <> poolName pool <> ": " <> groupKeptReason

-- | What is said of a group that is not deleted, given its pool, its SID
-- and the failure that stands in the way.
leftInPlace :: AccountPool -> Sid -> Text -> Text
leftInPlace pool sid reason = "the group " <> poolName pool <> " (" <> sidText sid <> ") was left in place, because " <> reason

-- | Take the changes in order with the function that performs one.  A failure
-- of a change stops the run, which is the failure, with what it was doing and
-- what was passed over before it, and a run again takes the rest, each change
-- being no failure for what it removes being gone already.  A failure of a
-- change that an uninstall passes over ('passedOver') does not stop it: the
-- run goes on, and says it at the end, as what was left, after what was
-- passed over before.
runActions :: (Monad m) => (Change -> m (Either Text ())) -> [Change] -> m (Either Text [Text])
runActions act = go []
  where
    go left [] = pure (Right (reverse left))
    go left (change : rest) = do
      outcome <- act change
      case outcome of
        Right () -> go left rest
        Left cause -> case passedOver change of
          Just after -> go (said change cause <> after : left) rest
          Nothing -> pure (Left (T.intercalate "; " (reverse (said change cause : left))))
    said change cause = describeChange change <> ": " <> cause

-- | How far an uninstall that stopped had gone with the store it names.
data HandBackStage
  = -- | The store it names, if it names one, is as the service had it: it
    -- stopped before the hand back began, or it names no store, so the
    -- service can be started again.
    HandBackNotBegun
  | -- | The hand back had begun, so the store may be the user's, in whole or
    -- in part.
    HandBackBegun
  deriving (Eq, Show)

-- | Why an uninstall stopped.
data UninstallStop = UninstallStop
  { -- | How far it had gone with the store.
    stopStage :: !HandBackStage,
    -- | The failure, as a message.
    stopCause :: !Text
  }
  deriving (Eq, Show)

-- | What is said of a file that cannot be removed, to follow the failure.
closeAndRunAgain :: Text
closeAndRunAgain = "; the file is left in place, so close whatever holds it, or remove it, and run the uninstall again"

-- | What is said of a link or directory at the name of the new password file
-- that could not be removed, to follow the failure: it holds no password and
-- is left for the user to remove.
leftToRemove :: Text
leftToRemove = "; it holds no password and is left in place, so remove it yourself"

-- | Carry out an uninstall with the function that performs a change and the
-- one that hands the store back, and say how many accounts it removed, how
-- many nodes of the store it handed back and what it passed over, or why it
-- stopped.  Where a store is named, its files go first, and a password file
-- or a staged file that cannot be removed stops the run there, before
-- anything of the store changes ('HandBackNotBegun'), with the file and what
-- to do; a staged link or directory that cannot be removed is passed over
-- and said.  Then every right of the service's account is taken, where the
-- run holds any to take, first where no store is named; a failure of that
-- is a failure before the hand back began.  Then the store is handed back,
-- before anything of a pool is taken, and its failure says which store.
-- Then each pool's part, and last the groups the hand back took the entries
-- of, deleted, or said to be kept where no store is named.  A failure stops
-- the run, and a run again carries on.  This is where the order of the parts
-- is, which the fields of t'Uninstall' do not say.
runUninstall ::
  (Monad m) =>
  (Change -> m (Either Text ())) ->
  (StoreHandBack preview -> m (Either Text Int)) ->
  Uninstall preview ->
  m (Either UninstallStop AccountsRemoval)
runUninstall act handBack (Uninstall service pools ending) = runExceptT $ case ending of
  GroupsKept groups -> do
    done <- stopping HandBackNotBegun (runActions act (map Take service <> taken))
    pure (removal 0 (done <> map (keptGroupNote . fst) groups))
  GroupsDeleted store -> do
    kept <- stopping HandBackNotBegun (fmap (first (<> closeAndRunAgain)) (runActions act (map Take (handBackFiles store))))
    _ <- stopping HandBackNotBegun (runActions act (map Take service))
    _ <- stopping HandBackBegun (runActions act (map Take (handBackFirst store)))
    nodes <- ExceptT (handedBack store <$> handBack store)
    done <- stopping HandBackBegun (runActions act (taken <> [DeleteGroup pool sid | (pool, sid) <- handBackGroups store]))
    pure (removal nodes (kept <> done))
  where
    taken = map Take pools
    removal = AccountsRemoval (length [() | DeleteAccount {} <- pools])
    stopping stage = withExceptT (UninstallStop stage) . ExceptT
    handedBack store outcome = case outcome of
      Left cause -> Left (UninstallStop HandBackBegun ("handing back the store " <> T.pack (handBackStore store) <> ": " <> cause))
      Right nodes -> Right nodes

-- | What a run of steps changes, which is what a failure says it undid:
-- the build accounts, or the system configuration folder.  The store handed
-- over and the service stopped are neither, and are said by the install that
-- made them.
data Undoing = UndoingAccounts | UndoingConfig
  deriving (Eq, Show)

-- | A failure, as a message that says the run undid the changes it made to
-- what it changes, given what could not be undone.
rolledBack :: Undoing -> Text -> [Text] -> Text
rolledBack undoing cause [] = cause <> "; the changes made to " <> undone undoing <> " were undone"
rolledBack undoing cause leftovers = cause <> "; the changes made to " <> undone undoing <> " were undone except that " <> T.intercalate "; " leftovers

-- | What a run of steps changes, as a failure names it.
undone :: Undoing -> Text
undone UndoingAccounts = "the build accounts"
undone UndoingConfig = "the system configuration folder"

-- | A failure of a call to Windows as the message it is: a 'userError' is
-- its text alone, which a plain show would wrap, and any other error names
-- the call and what failed.
failureText :: IOException -> Text
failureText problem
  | isUserError problem = T.pack (ioeGetErrorString problem)
  | otherwise = T.pack (displayException problem)

-- ---------------------------------------------------------------------------
-- On the machine
-- ---------------------------------------------------------------------------

-- | What an install made of the build accounts and the system
-- configuration, which a later failure undoes: how many accounts of each
-- pool it made or set the password of, and the undo of each step it took,
-- the last step's first.
data Made = Made !(Map AccountPool Int) ![Undo]

-- | The number of accounts of each pool the install made or set the
-- password of, which its report says.
madeAccounts :: Made -> Map AccountPool Int
madeAccounts (Made counts _) = counts

-- | What an uninstall of the build accounts did.
data AccountsRemoval = AccountsRemoval
  { -- | How many accounts it removed.
    removedAccounts :: !Int,
    -- | How many nodes of the store it rewrote handing it back, none where
    -- it handed none back.
    handedBackNodes :: !Int,
    -- | What it passed over, each as a message: a COM limit whose value is no
    -- descriptor to edit, which may hold the entry that denies the group, and
    -- a group it kept, with the reason and what to do to remove it.
    passedOverAccounts :: ![Text]
  }
  deriving (Eq, Show)

-- | The Windows build the build accounts need at the least: 17763, that of
-- Windows 10 version 1809 and Windows Server 2019, the first whose rename
-- and deletion take the flags that let the password file be replaced and
-- removed with its read-only attribute left as it is.
minimumWindowsBuild :: Word32
minimumWindowsBuild = 17763

-- | Why a Windows build is refused, given its number: it is older than
-- 'minimumWindowsBuild'.  'Nothing' for a build that is not.
windowsBuildRefusal :: Word32 -> Maybe Text
windowsBuildRefusal build
  | build >= minimumWindowsBuild = Nothing
  | otherwise = Just ("the build accounts need Windows 10 version 1809 (build " <> T.pack (show minimumWindowsBuild) <> ") or Windows Server 2019 or a later one, and this is build " <> T.pack (show build))

-- | What is at the place the password file at the path goes, through handles
-- on the directories down to the state directory it is in ('stateWalk'), and
-- what it holds where it is a file: read, with its owner, so that a file
-- that Administrators do not own is told from one nova-nix wrote.  A failure
-- of a call to Windows is thrown as the error it is.
passwordFileState :: FilePath -> IO FileState

-- | Look at the machine and plan an install of this many accounts in each
-- pool for the store whose directory is given, which the install makes
-- as far as the 'StoreMaking' given says (the directories that are not
-- there, which are no refusal: its handover makes them first), or say why it
-- is refused ('installPlan'):
-- a Windows build older than 'minimumWindowsBuild' is, before the machine is
-- looked at further.  The system configuration is looked at where its places
-- are given.  Nothing is changed.  Each account is given a password of
-- its own, which is made here and never leaves the steps.  A failure of a
-- call to Windows is thrown as the error it is.
checkBuildAccounts :: PoolSizes -> FilePath -> StoreMaking -> Maybe ConfigPlaces -> IO (Either Text Plan)

-- | Why the build accounts' group with the SID given is not kept from
-- asking COM to start a server by the machine's COM limits, or 'Nothing'
-- where it is: the entry that denies it has effect in both limits and Group
-- Policy sets neither, as an install leaves them
-- ('Nix.Daemon.ComLimit.limitsRefusal').  The registry is read now, each
-- time, and a registry that cannot be read is a refusal that says so.  POSIX
-- has no COM limits, and refuses nothing.
comLimitsRefusal :: Sid -> IO (Maybe Text)

-- | Take the steps of an install that make the system configuration folder,
-- which an install takes before it stops the service and hands the store
-- over.  A step that fails undoes itself, and the failure says what could not
-- be undone.  The result undoes the folder where a later step fails
-- ('undoConfigMade').
makeSystemConfig :: Plan -> IO (Either Text Made)

-- | Undo what 'makeSystemConfig' changed, after a change made after it failed,
-- and give the failure as one message: the failure and what could not be put
-- back.  A folder it made is kept, empty and protected, and a folder it gave
-- its owner and access list has the ones it had put back.  Where it changed
-- nothing the failure is the message as it is.
undoConfigMade :: Made -> Text -> IO Text

-- | Take the steps of an install that make the build accounts.  A step that
-- fails undoes itself and each before it, and the failure says what could not
-- be undone.
makeBuildAccounts :: Plan -> IO (Either Text Made)

-- | Undo what an install made, after a change made after it failed, and
-- give the failure as one message: the failure, what the caller could not
-- put back, and what could not be undone of the build accounts.
undoMade :: Made -> Text -> [Text] -> IO Text

-- | Look at the machine and plan an uninstall, given the store's directory
-- where it is known ('uninstallPlan'), or say why it is refused.  Nothing is
-- changed, and the password file is not read: the plan needs only that it can
-- be removed, and the passwords stay out of the uninstall's memory.  A
-- failure of a call to Windows is thrown as the error it is.
planRemoval :: Maybe FilePath -> IO (Either Text (Uninstall ()))

-- | Carry out an uninstall that holds the preview of its hand back of the
-- store ('runUninstall'): the hand back is made by @handStore@ of
-- "Nix.Store.Access" with that preview, and the rest by the module's own
-- calls, each failure of a call to Windows being the failure of its step.
removeBuildAccounts :: Uninstall HandoverPlan -> IO (Either UninstallStop AccountsRemoval)

-- | What the registry holds for a COM limit in a key of the local machine:
-- a key or a value that is not there is 'LimitAbsent', and a value that is
-- not binary is told by its type, which the limit's refusal names.  A
-- registry that cannot be read is thrown as the error it is.  The key the
-- machine's limits are in is 'Nix.Daemon.ComLimit.oleKey'.  Windows only:
-- POSIX throws.
readLimit :: MachineKey -> ComLimit -> IO LimitValue

-- | Write a COM limit's value in a key of the local machine, as a binary
-- value.  The bytes are checked to be a security descriptor before anything
-- is changed, and one that is not is refused.  A key that is not there is
-- an error, and is never made.  Windows only: POSIX throws.
writeLimit :: MachineKey -> ComLimit -> ByteString -> IO ()

-- | Whether a key of the local machine holds a value of a COM limit's name,
-- of any type, as Group Policy sets one in
-- 'Nix.Daemon.ComLimit.policyKey'.  A key that is not there holds none.
-- Windows only: POSIX throws.
limitPolicySet :: MachineKey -> ComLimit -> IO Bool

-- | The path of a directory the group is denied creating in.
denyDirectory :: DenyTarget -> IO FilePath

-- | Put the entry that denies the group with the SID every right ahead of
-- every entry that allows in a COM limit, which the value the registry
-- holds now is changed to carry.  A limit with no value is refused, as the
-- install refuses it.  The registry is written as the install does, and
-- 'removeLimitEntry' undoes it.  Windows only: POSIX throws.
addLimitEntry :: ComLimit -> Sid -> IO ()

-- | Take the entry that denies the group with the SID out of a COM limit,
-- writing the value without it; a limit with no value, or none of the
-- entry, is left as it is.  Windows only: POSIX throws.
removeLimitEntry :: ComLimit -> Sid -> IO ()

#if defined(mingw32_HOST_OS)

checkBuildAccounts sizes store making configPlaces = do
  build <- windowsBuild
  case windowsBuildRefusal build of
    Just refusal -> pure (Left refusal)
    Nothing -> do
      passwords <- generatePasswords sizes
      let file = passwordFilePath store
      survey <- surveyMachine IdentityAndContents making (Just novaNixServiceSid) (Map.keys passwords) (Just file) (Just store) configPlaces
      pure (first joinRefusals (splitPlan (ourGroups survey) <$> installPlan file passwords survey))

makeSystemConfig plan = do
  outcome <- runSteps UndoingConfig Map.empty performStep performChangeSafely (planConfig plan)
  pure (Made Map.empty <$> outcome)

undoConfigMade (Made _ undos) cause
  | null undos = pure cause
  | otherwise = rolledBack UndoingConfig cause <$> unwind performChangeSafely undos

makeBuildAccounts plan = do
  outcome <- runSteps UndoingAccounts (planGroups plan) performStep performChangeSafely (planSteps plan)
  pure (Made (accountCount (planSteps plan)) <$> outcome)

undoMade (Made _ undos) cause leftovers = do
  more <- unwind performChangeSafely undos
  pure (rolledBack UndoingAccounts cause (leftovers <> more))

planRemoval store = do
  survey <- surveyMachine IdentityOnly MakesNone Nothing [] (passwordFilePath <$> store) store Nothing
  pure (uninstallPlan survey)

removeBuildAccounts = runUninstall performChangeSafely handingBack
  where
    handingBack store = either Left (fmap handedNodes . first T.pack) <$> attempt (handStore (handBackPreview store) (FromService (handBackDropped store)) (stateDirectory (handBackStore store)))

denyDirectory target = alloca $ \pathOut -> alloca $ \failedOut -> do
  code <- c_directory (directoryNumber target) pathOut failedOut
  when (code /= 0) (failure failedOut code)
  bracket (peek pathOut) (void . localFree) peekCWString

joinRefusals :: NonEmpty Text -> Text
joinRefusals = T.intercalate "; " . NE.toList

-- | An I\/O action, with the I\/O error it throws as a value.
attempt :: IO a -> IO (Either Text a)
attempt action = either (Left . failureText) Right <$> try action

-- | Carry out a change, a failure of a call to Windows being the failure of
-- the change.
performChangeSafely :: Change -> IO (Either Text ())
performChangeSafely (Take action) = attempt (performAction action)
performChangeSafely (DeleteGroup pool sid) = attempt (deleteGroup pool sid)

-- | Give each of the accounts of each pool, as many as its size says, a
-- password of its own.
generatePasswords :: PoolSizes -> IO (Map Slot Password)
generatePasswords sizes = do
  generated <- forM [Slot pool number | pool <- allPools, number <- [1 .. unSlotCount (poolSize sizes pool)]] $ \slot ->
    (,) slot . passwordFromBytes <$> randomBytes passwordRandomBytes
  pure (Map.fromList generated)

-- | Random bytes from the system's generator.
randomBytes :: Int -> IO ByteString
randomBytes size = BSI.create size (\buffer -> checked (c_random buffer (fromIntegral size)))

-- ---------------------------------------------------------------------------
-- Looking at the machine
-- ---------------------------------------------------------------------------

-- | The number of the Windows build this machine runs, which the system
-- answers whatever the manifest of this process names.
windowsBuild :: IO Word32
windowsBuild = alloca $ \buildOut -> do
  checked (c_windows_build buildOut)
  fromIntegral <$> peek buildOut

-- | Look at what an install or an uninstall depends on: whether the machine
-- is a domain controller, for each pool the group, the accounts of the
-- numbers given and every other that is named like one, the group's rights
-- and the directories, then the COM limits and the policy that sets them,
-- and the password file, read or not as the inspection says, and the file
-- staged beside it, where the store is known, and the system configuration
-- where its places are given.  The survey records what an install is to make
-- of the store, as given.  The network rule's access lists are checked
-- against what an install writes for the reader given, an account that may
-- read them, and not where there is none: an uninstall removes the rule
-- whatever its lists are.
surveyMachine :: Inspection -> StoreMaking -> Maybe Sid -> [Slot] -> Maybe FilePath -> Maybe FilePath -> Maybe ConfigPlaces -> IO Survey
surveyMachine inspection making ruleReader slots file store configPlaces = do
  domain <- domainRole
  existing <- existingSlots
  pools <- forM allPools $ \pool -> do
    group <- occupantOf (poolName pool)
    occupied <- forM (Set.toAscList (Set.fromList [number | Slot owner number <- slots <> existing, owner == pool])) $ \number ->
      (,) number <$> occupantOf (slotName (Slot pool number))
    held <- heldRights group
    denied <- forM allDenyTargets $ \target -> (,) target <$> denyState (groupSid group) target
    pure (pool, PoolSurvey group (Map.fromList [(number, occupant) | (number, occupant) <- occupied, occupant /= Vacant]) held (Map.fromList [(target, place) | (target, Right (Just place)) <- denied]), denied)
  limits <- forM allComLimits $ \limit -> (,) limit <$> readLimit oleKey limit
  policy <- filterM (limitPolicySet policyKey) allComLimits
  fileState <- maybe (pure StateMissing) (fileStateBy inspection) file
  staged <- maybe (pure Nothing) stagedEntry file
  config <- maybe (pure ConfigUnplaced) systemConfigOf configPlaces
  storeFound <- maybe (pure StoreUnplaced) (\dir -> StoreAt dir <$> readStoreDirectory dir) store
  network <- surveyRule ruleReader
  principals <- afdPrincipals
  service <- serviceRightsHeld
  pure
    Survey
      { svDomain = domain,
        svPools = Map.fromList [(pool, surveyed) | (pool, surveyed, _) <- pools],
        svFaults = Map.fromList [(target, fault) | (_, _, denied) <- pools, (target, Left fault) <- denied],
        svComLimits = Map.fromList [(limit, value) | (limit, value) <- limits, value /= LimitAbsent],
        svComPolicy = Set.fromList policy,
        svFile = fileState,
        svStaged = staged,
        svConfig = config,
        svStore = storeFound,
        svMaking = making,
        svNetwork = network,
        svPrincipals = principals,
        svService = fst service,
        svServiceRights = snd service
      }

-- | The system configuration folder and the @nix.conf@ in it, each as it
-- stands, with what the service would refuse above the folder and in the
-- files it reads.
systemConfigOf :: ConfigPlaces -> IO SystemConfig
systemConfigOf (ConfigPlaces folder served) = do
  above <- configAboveRefusal folder
  folderEntry <- inspectConfigEntry (ConfigFolder folder)
  fileEntry <- inspectConfigEntry (ConfigFile (folder </> configFileName))
  pure (ConfigAt folder folderEntry fileEntry (map T.pack (maybeToList above) <> served))

groupSid :: Occupant -> Maybe Sid
groupSid (Group sid _) = Just sid
groupSid _ = Nothing

domainRole :: IO DomainRole
domainRole = alloca $ \controllerOut -> do
  checked (c_domain_controller controllerOut)
  controller <- peek controllerOut
  pure (if controller /= 0 then DomainController else NotDomainController)

-- | What holds a local name.
occupantOf :: Text -> IO Occupant
occupantOf name =
  withCWString (T.unpack name) $ \cName -> alloca $ \kindOut -> alloca $ \sidOut -> alloca $ \commentOut -> alloca $ \failedOut -> do
    code <- c_name_info cName kindOut sidOut commentOut failedOut
    when (code /= 0) (failure failedOut code)
    kind <- peek kindOut
    comment <- peek commentOut >>= takeText
    sid <- peek sidOut >>= takeSid
    occupantOfKind kind sid comment

-- | The occupant of the kind @nn_build_name_info@ gives (@NN_BUILD_NAME_*@),
-- its SID and its comment.
occupantOfKind :: CInt -> Maybe Sid -> Text -> IO Occupant
occupantOfKind kind sid comment
  | kind == nameFree = pure Vacant
  | kind == nameUser = maybe missingSid (\found -> pure (Account found comment)) sid
  | kind == nameGroup = maybe missingSid (\found -> pure (Group found comment)) sid
  | otherwise = ioError (userError ("nn_build_name_info answered a kind of name it does not have: " <> show kind))
  where
    missingSid = ioError (userError "nn_build_name_info did not answer the SID of a name that is taken")

-- | The kinds of name @nn_build_name_info@ gives (@NN_BUILD_NAME_FREE@,
-- @NN_BUILD_NAME_USER@ and @NN_BUILD_NAME_GROUP@).
nameFree, nameUser, nameGroup :: CInt
nameFree = 0
nameUser = 1
nameGroup = 2

-- | The text a call gave, which is released, and is empty where it gave
-- none.
takeText :: CWString -> IO Text
takeText pointer
  | pointer == nullPtr = pure T.empty
  | otherwise = bracket (pure pointer) (void . localFree) (fmap T.pack . peekCWString)

-- | The SID a call gave in its string form, which is released, or
-- 'Nothing' where it gave none.
takeSid :: CWString -> IO (Maybe Sid)
takeSid pointer
  | pointer == nullPtr = pure Nothing
  | otherwise = do
      text <- takeText pointer
      maybe (ioError (userError ("Windows gave a SID that is not one: " <> show text))) (pure . Just) (sidFromText text)

withSid :: Sid -> (CWString -> IO a) -> IO a
withSid = withCWString . T.unpack . sidText

-- | The accounts that are named like build accounts, in either pool.
existingSlots :: IO [Slot]
existingSlots = concat <$> forM allPools existingIn
  where
    existingIn pool =
      withCWString (T.unpack (poolName pool)) $ \prefix -> alloca $ \namesOut -> alloca $ \failedOut -> do
        code <- c_account_names prefix namesOut failedOut
        when (code /= 0) (failure failedOut code)
        bracket (peek namesOut) (void . localFree) (fmap (mapMaybe (parseSlotName . T.pack)) . peekMultiString)

-- | The strings of a multi-string: each ends with a NUL and the list with
-- another.
peekMultiString :: CWString -> IO [String]
peekMultiString pointer = do
  units <- lengthArray0 0 pointer
  if units == 0
    then pure []
    else do
      entry <- peekCWStringLen (pointer, units)
      (entry :) <$> peekMultiString (advancePtr pointer (units + 1))

-- | The rights the group holds, none where nothing holds the group's name.
heldRights :: Occupant -> IO (Set LogonRight)
heldRights occupant = case groupSid occupant of
  Nothing -> pure Set.empty
  Just sid -> do
    (mask, _) <- heldMask sid
    pure (Set.fromList [right | right <- allRights, mask .&. rightBit right /= 0])

-- | The privileges the service's account holds and how many rights of every
-- kind it holds, found by its SID, which is there whether or not the
-- service is registered.
serviceRightsHeld :: IO (Set ServicePrivilege, Int)
serviceRightsHeld = do
  (mask, total) <- heldMask novaNixServiceSid
  pure (Set.fromList [privilege | privilege <- allServicePrivileges, mask .&. privilegeBit privilege /= 0], total)

-- | The bits of the rights and privileges the account or group with the SID
-- holds, and how many rights of every kind the policy holds for it, none
-- where the policy knows nothing of it.
heldMask :: Sid -> IO (CULong, Int)
heldMask sid = withSid sid $ \cSid -> alloca $ \heldOut -> alloca $ \totalOut -> alloca $ \failedOut -> do
  code <- c_rights_held cSid heldOut totalOut failedOut
  when (code /= 0) (failure failedOut code)
  held <- peek heldOut
  total <- peek totalOut
  pure (held, fromIntegral total)

-- | The bit of a right in the masks the rights calls take
-- (@NN_BUILD_RIGHT_*@).
rightBit :: LogonRight -> CULong
rightBit BatchLogon = 0x1
rightBit DenyInteractiveLogon = 0x2
rightBit DenyNetworkLogon = 0x4
rightBit DenyRemoteInteractiveLogon = 0x8
rightBit DenyServiceLogon = 0x10

rightMask :: [LogonRight] -> CULong
rightMask = foldr ((.|.) . rightBit) 0

-- | The bit of a privilege in the same masks (@NN_BUILD_PRIVILEGE_*@).
privilegeBit :: ServicePrivilege -> CULong
privilegeBit AssignPrimaryToken = 0x20
privilegeBit IncreaseQuota = 0x40
privilegeBit CreateSymbolicLink = 0x80

privilegeMask :: [ServicePrivilege] -> CULong
privilegeMask = foldr ((.|.) . privilegeBit) 0

-- | The number of a directory in @nn_build_directory@
-- (@NN_BUILD_DIR_*@).
directoryNumber :: DenyTarget -> CInt
directoryNumber DriveRoot = 0
directoryNumber ProgramData = 1
directoryNumber PublicFolder = 2
directoryNumber WindowsTemp = 3

-- | Run an action given the SID of a group that may not be there, as
-- Windows takes one: a null pointer where there is none.
withMaybeSid :: Maybe Sid -> (CWString -> IO a) -> IO a
withMaybeSid = maybe ($ nullPtr) withSid

-- | Where in a directory's list the entry that denies the group is, where
-- it is there, or what is wrong with the directory.  A group that is not
-- there is denied nothing.
denyState :: Maybe Sid -> DenyTarget -> IO (Either DirectoryFault (Maybe DenyPlace))
denyState group target = do
  path <- denyDirectory target
  withCWString path $ \cPath -> withMaybeSid group $ \cSid -> alloca $ \presentOut -> alloca $ \failedOut -> do
    code <- c_deny_present cPath cSid (fromIntegral denyMask) presentOut failedOut
    case code of
      0 -> peek presentOut >>= either (ioError . userError . T.unpack) (pure . Right) . denyPlace
      _
        | code == errorFileNotFound || code == errorPathNotFound -> pure (Left DirectoryMissing)
        | code == errorDirectory -> pure (Left NotADirectory)
        | otherwise -> failure failedOut code

-- | Where the entry is, given the answer of @nn_build_deny_present@
-- (@NN_BUILD_DENY_NONE@, @NN_BUILD_DENY_EFFECTIVE@ and @NN_BUILD_DENY_SHADOWED@),
-- or an error for an answer it does not have.
denyPlace :: CInt -> Either Text (Maybe DenyPlace)
denyPlace answer
  | answer == placeNone = Right Nothing
  | answer == placeEffective = Right (Just DenyEffective)
  | answer == placeShadowed = Right (Just DenyShadowed)
  | otherwise = Left ("nn_build_deny_present answered a place it does not have: " <> T.pack (show answer))
  where
    placeNone = 0
    placeEffective = 1
    placeShadowed = 2

-- | @ERROR_DIRECTORY@ (winerror.h): the path is no directory, or is a link,
-- which is not opened through.
errorDirectory :: ErrCode
errorDirectory = 267

-- | Run a call that takes the state directory of the password file at the
-- path as the walk to it ('stateWalk'): the root of the handover as a path
-- Windows opens, and the names below it joined by backslashes.
withState :: FilePath -> (CWString -> CWString -> IO a) -> IO a
withState file call = do
  store <- getFullPathName (takeDirectory (takeDirectory file))
  (root, below) <- maybe (ioError (userError (store <> " is a drive's root, which is no store directory"))) pure (stateWalk store)
  rootPath <- win32FilePath root
  withCWString rootPath $ \cRoot -> withCWString (intercalate "\\" below) (call cRoot)

passwordFileState = fileStateBy IdentityAndContents

-- | What is at the place the password file at the path goes, as much of it
-- as the inspection asks for.
fileStateBy :: Inspection -> FilePath -> IO FileState
fileStateBy inspection file = fst <$> entryState file (takeFileName file) inspection

-- | What an install that stopped left at the name the new password file is
-- written under, beside the password file at the path.  A file is not read.
stagedEntry :: FilePath -> IO (Maybe StagedEntry)
stagedEntry file = uncurry stagedEntryOf <$> entryState file (stagedName (takeFileName file)) IdentityOnly

-- | How an entry of the state directory of the password file at the path
-- stands, and its identity, where it is a regular file with one name.  A
-- status that is none of the ones there are is an error.
entryState :: FilePath -> FilePath -> Inspection -> IO (FileState, FileIdentity)
entryState file name inspection = do
  (status, detail, content, identity) <- inspectFile file name inspection
  state <- either (ioError . userError . T.unpack) pure (fileStateOf status detail content)
  pure (state, identity)

-- | How much of an entry of the state directory an inspection of it asks
-- for.
data Inspection
  = -- | How it stands and, where it is a regular file with one name, its
    -- identity: the file is not read.
    IdentityOnly
  | -- | Those and, for a regular file with one name, its owner and the bytes
    -- it holds.
    IdentityAndContents

-- | How the entry of the state directory of the password file at the path
-- stands, as @nn_build_file_state@ gives it: the status, the Windows error
-- of an entry that cannot be opened or read, what was read of it where it is
-- a regular file and the inspection asks for that, and its identity.
inspectFile :: FilePath -> FilePath -> Inspection -> IO (Int, Word32, Reading, FileIdentity)
inspectFile file name inspection =
  withState file $ \root below -> withCWString name $ \entry ->
    alloca $ \statusOut -> alloca $ \detailOut -> alloca $ \bytesOut -> alloca $ \lengthOut -> alloca $ \ownerOut -> alloca $ \failedOut -> allocaArray identityParts $ \identityOut -> do
      code <- c_file_state root below entry (readFlag inspection) statusOut detailOut bytesOut lengthOut ownerOut identityOut failedOut
      when (code /= 0) (failure failedOut code)
      status <- peek statusOut
      detail <- peek detailOut
      content <- takeBytes bytesOut lengthOut
      owner <- peek ownerOut >>= takeSid
      identity <- identityFrom identityOut
      pure (fromIntegral status, fromIntegral detail, readingOf inspection owner content, identity)

-- | What an inspection read, given the owner and the bytes the call gave,
-- which are none where it was not to read.
readingOf :: Inspection -> Maybe Sid -> ByteString -> Reading
readingOf IdentityOnly _ _ = Unread
readingOf IdentityAndContents owner content = Contents owner content

-- | The @read@ argument of @nn_build_file_state@ an inspection is.
readFlag :: Inspection -> CInt
readFlag IdentityOnly = 0
readFlag IdentityAndContents = 1

-- | How many 64-bit values an identity is in a call (@NN_BUILD_IDENTITY_PARTS@).
identityParts :: Int
identityParts = 3

-- | The identity a call wrote.
identityFrom :: Ptr Word64 -> IO FileIdentity
identityFrom pointer = do
  parts <- peekArray identityParts pointer
  case parts of
    [volume, low, high] -> pure (FileIdentity volume low high)
    _ -> ioError (userError "an identity does not have three parts")

-- | Run a call that gives the identity of a file, and give it.
withIdentityOut :: (Ptr Word64 -> IO ()) -> IO FileIdentity
withIdentityOut call = allocaArray identityParts $ \pointer -> call pointer >> identityFrom pointer

-- | Run a call that takes the identity of a file it is to act on, or none.
withIdentityIn :: Maybe FileIdentity -> (Ptr Word64 -> IO a) -> IO a
withIdentityIn Nothing call = call nullPtr
withIdentityIn (Just (FileIdentity volume low high)) call = withArray [volume, low, high] call

-- | The bytes a call gave, which are released, or none where it gave none.
takeBytes :: Ptr (Ptr Word8) -> Ptr CULong -> IO ByteString
takeBytes bytesOut lengthOut = do
  bytes <- peek bytesOut
  size <- peek lengthOut
  if bytes == nullPtr
    then pure BS.empty
    else bracket (pure bytes) (void . localFree) (\held -> BS.packCStringLen (castPtr held, fromIntegral size))

-- ---------------------------------------------------------------------------
-- Changing the machine
-- ---------------------------------------------------------------------------

-- | Take one step, given what the steps before it left: what it did, once
-- it had, and how it ended.
performStep :: Progress -> Step -> IO (Effect, Either Text ())
performStep progress step = case step of
  StagePasswordFile file entries -> do
    staged <- attempt (stagePasswordFile file entries)
    pure (either (const Unchanged) Staged staged, void staged)
  MakeConfigFolder folder -> do
    made <- attempt (createSystemConfigFolder folder)
    pure (either (const Unchanged) (const ConfigMade) made, made)
  ProtectConfigFolder folder -> do
    protected <- attempt (protectConfigFolder folder)
    pure (either (const Unchanged) ConfigProtected protected, void protected)
  ResetStoreDirectory dir -> do
    reset <- attempt (resetStoreDirectory dir (poolSids (prGroups progress)))
    pure (either (const Unchanged) StoreReset reset, void reset)
  MakeGroup pool -> do
    made <- attempt (makeGroup pool)
    pure (either (const Unchanged) Touched made, void made)
  GrantRights pool rights -> acting pool $ \sid -> (,) Unchanged <$> attempt (grantRights pool sid rights)
  AddDeny pool target _ -> acting pool $ \sid -> do
    added <- attempt (editDeny c_deny_add sid target)
    pure (either (const Unchanged) (const Denied) added, void added)
  AddComDeny pool limit _ -> acting pool $ \sid -> do
    added <- attempt (addLimitEntry limit sid)
    pure (either (const Unchanged) (const Denied) added, void added)
  AddNetworkRule addition -> acting OrdinaryPool $ \sid -> do
    added <- attempt (addRule sid addition novaNixServiceSid)
    pure (either (const Unchanged) RuleMade added, void added)
  MakeAccount slot@(Slot pool _) password -> acting pool $ \sid -> do
    made <- attempt (makeAccount slot password)
    case made of
      Left cause -> pure (Unchanged, Left cause)
      Right account -> (,) (Touched account) <$> attempt (configureAccount slot account sid)
  ResetAccount _ slot@(Slot pool _) account password _ -> acting pool $ \sid -> do
    verified <- attempt (verifyAccount slot account (Just accountComment))
    set <- either (pure . Left) (const (attempt (setPassword slot password))) verified
    case set of
      Left cause -> pure (Unchanged, Left cause)
      Right () -> (,) (Touched account) <$> attempt (configureAccount slot account sid)
  DropAccount slot account -> do
    removed <- attempt (removeAccount slot account)
    pure (either (const Unchanged) (const (Touched account)) removed, removed)
  ReplacePasswordFile file _ -> case prStaged progress of
    Nothing -> pure (Unchanged, Left "the new password file was not written")
    Just identity -> do
      replaced <- attempt (replacePasswordFile file identity)
      pure (either (const Unchanged) (const Replaced) replaced, replaced)
  GrantServicePrivileges privileges -> do
    granted <- attempt (grantServicePrivileges privileges)
    pure (either (const Unchanged) (const Granted) granted, granted)
  where
    acting pool body = maybe (pure (Unchanged, Left ("the group " <> poolName pool <> " is not known"))) body (Map.lookup pool (prGroups progress))

performAction :: Action -> IO ()
performAction action = case action of
  RevokeRights _ sid rights -> revokeRights sid rights
  RevokeAllRights _ sid -> revokeAllRights sid
  RevokeServicePrivileges privileges -> revokeMask novaNixServiceSid (privilegeMask privileges)
  RevokeServiceRights -> revokeAllRights novaNixServiceSid
  RemoveDeny _ sid target -> editDeny c_deny_remove sid target
  RemoveComDeny _ sid limit -> removeLimitEntry limit sid
  LeaveComLimit _ _ reason -> ioError (userError (T.unpack reason))
  RemoveNetworkRule _ parts -> removeRule parts
  DeleteAccount slot sid -> removeAccount slot sid
  RestorePassword slot sid password -> verifyAccount slot sid Nothing >> setPassword slot password
  KeepPassword file slot password -> keepPassword file slot password
  WritePasswordFile file entries -> writePasswordFile file entries
  DeleteStagedFile file identity -> removeStagedFile file identity
  DeleteStagedEntry file -> removeFileEntry file (stagedName (takeFileName file)) Nothing
  DeletePasswordFile file -> removeFileEntry file (takeFileName file) Nothing
  RestoreConfigFolder folder saved -> restoreConfigFolder folder saved
  RestoreStoreDirectory dir sids saved -> restoreStoreDirectory dir sids saved
  HandBackStoreDirectory dir sids -> handBackStoreDirectory dir sids

-- | Run an action given the name of a pool's group as Windows takes it.
withGroup :: AccountPool -> (CWString -> IO a) -> IO a
withGroup = withCWString . T.unpack . poolName

-- | The errors a call that makes a group or an account answers when the
-- name is taken: @ERROR_ALIAS_EXISTS@ (winerror.h), and @NERR_GroupExists@
-- and @NERR_UserExists@ (lmerr.h).
errorAliasExists, errorGroupExists, errorUserExists :: ErrCode
errorAliasExists = 1379
errorGroupExists = 2223
errorUserExists = 2224

-- | Throw the failure of a call that makes a group or an account and
-- answered the error code: for a name that is taken, that it appeared
-- after nova-nix looked, and was left as it is.
failureToMake :: Text -> Ptr CString -> ErrCode -> IO a
failureToMake what failedOut code
  | code `elem` [errorAliasExists, errorGroupExists, errorUserExists] =
      ioError (userError (T.unpack what <> " appeared after nova-nix looked at the machine, so nothing was made or changed (Windows error " <> show code <> ")"))
  | otherwise = failure failedOut code

makeGroup :: AccountPool -> IO Sid
makeGroup pool =
  withGroup pool $ \group -> withCWString (T.unpack groupComment) $ \comment -> alloca $ \sidOut -> alloca $ \failedOut -> do
    code <- c_group_make group comment sidOut failedOut
    when (code /= 0) (failureToMake ("a group or an account named " <> poolName pool) failedOut code)
    peek sidOut >>= takeSid >>= maybe (ioError (userError "nn_build_group_make did not answer the SID of the group")) pure

deleteGroup :: AccountPool -> Sid -> IO ()
deleteGroup pool sid = withGroup pool $ \group -> withSid sid $ \cSid -> checked (c_group_remove group cSid)

grantRights :: AccountPool -> Sid -> [LogonRight] -> IO ()
grantRights pool sid rights = withGroup pool $ \group -> withSid sid $ \cSid -> checked (c_rights_add group cSid (rightMask rights))

revokeRights :: Sid -> [LogonRight] -> IO ()
revokeRights sid rights = revokeMask sid (rightMask rights)

-- | Take the rights and privileges of a mask from the group or account with
-- the SID, which need not hold them.
revokeMask :: Sid -> CULong -> IO ()
revokeMask sid mask = withSid sid $ \cSid -> checked (c_rights_remove cSid mask)

-- | Grant the service's account the privileges, by its SID, which is there
-- before the service is registered.
grantServicePrivileges :: [ServicePrivilege] -> IO ()
grantServicePrivileges privileges = withSid novaNixServiceSid $ \cSid -> checked (c_rights_grant cSid (privilegeMask privileges))

-- | Take every right of the group with the SID, which an uninstall does
-- as it deletes the group next.
revokeAllRights :: Sid -> IO ()
revokeAllRights sid = withSid sid $ \cSid -> checked (c_rights_remove_all cSid)

-- | Change the entry that denies the group with the SID in a directory's
-- list, with the call that puts it first or the one that takes it away.
editDeny :: (CWString -> CWString -> CULong -> Ptr CString -> IO ErrCode) -> Sid -> DenyTarget -> IO ()
editDeny call sid target = do
  path <- denyDirectory target
  withCWString path $ \cPath -> withSid sid $ \cSid ->
    checked (call cPath cSid (fromIntegral denyMask))

-- | Run an action with the path of a key as the wide string the calls to
-- the registry take.
withKeyPath :: MachineKey -> (CWString -> IO a) -> IO a
withKeyPath (MachineKey path) = withCWString (T.unpack path)

readLimit key limit =
  withKeyPath key $ \keyPath -> withCWString (T.unpack (limitValueName limit)) $ \name -> alloca $ \statusOut -> alloca $ \typeOut -> alloca $ \bytesOut -> alloca $ \lengthOut -> do
    checked (c_com_read keyPath name statusOut typeOut bytesOut lengthOut)
    status <- peek statusOut
    kind <- peek typeOut
    bytes <- takeBytes bytesOut lengthOut
    pure (limitValueFrom status (fromIntegral kind) bytes)

-- | The value a limit has, given the status @nn_build_com_read@ answered,
-- the registry type of a value that is not binary, and the bytes of one
-- that is.
limitValueFrom :: CInt -> Word32 -> ByteString -> LimitValue
limitValueFrom status kind bytes
  | status == comAbsent = LimitAbsent
  | status == comBinary = LimitBytes bytes
  | otherwise = LimitOtherType kind

-- | The statuses of @nn_build_com_read@ (@NN_BUILD_COM_ABSENT@,
-- @NN_BUILD_COM_BINARY@ and @NN_BUILD_COM_OTHER@): no value, a binary one,
-- and one of another registry type.
comAbsent, comBinary :: CInt
comAbsent = 0
comBinary = 1

limitPolicySet key limit =
  withKeyPath key $ \keyPath -> withCWString (T.unpack (limitValueName limit)) $ \name -> alloca $ \presentOut -> do
    checked (c_com_policy keyPath name presentOut)
    (/= 0) <$> peek presentOut

comLimitsRefusal group = do
  surveyed <- try ((,) <$> forM allComLimits (\limit -> (,) limit <$> readLimit oleKey limit) <*> filterM (limitPolicySet policyKey) allComLimits)
  pure $ case surveyed of
    Left problem -> Just ("the machine's COM limits could not be read: " <> T.strip (T.pack (displayException (problem :: IOException))))
    Right (limits, policy) -> limitsRefusal group (\limit -> Map.findWithDefault LimitAbsent limit (Map.fromList limits)) (`elem` policy)

-- | Change a COM limit: what the registry holds now is given to the
-- function, which answers the bytes to write.  The value is read again for
-- each change, so that one made since the machine was looked at is kept.
changeLimit :: ComLimit -> (LimitValue -> Either Text ByteString) -> IO ()
changeLimit limit change = do
  current <- readLimit oleKey limit
  either (ioError . userError . T.unpack) (writeLimit oleKey limit) (change current)

writeLimit key limit bytes =
  withKeyPath key $ \keyPath -> withCWString (T.unpack (limitValueName limit)) $ \name -> BS.useAsCStringLen bytes $ \(held, size) ->
    checked (c_com_write keyPath name (castPtr held) (fromIntegral size))

addLimitEntry limit sid = changeLimit limit (denyEffective limit sid)

removeLimitEntry limit sid = do
  current <- readLimit oleKey limit
  case undeny limit sid current of
    Left reason -> ioError (userError (T.unpack reason))
    Right NothingToRemove -> pure ()
    Right (ReplaceValue bytes) -> writeLimit oleKey limit bytes

-- | Make an account with a password, and its SID, in no group yet.
makeAccount :: Slot -> Password -> IO Sid
makeAccount slot password =
  withCWString (T.unpack (slotName slot)) $ \name ->
    withCWString (T.unpack (passwordText password)) $ \secret ->
      withCWString (T.unpack accountComment) $ \comment -> alloca $ \sidOut -> alloca $ \failedOut -> do
        code <- c_account_make name secret comment sidOut failedOut
        when (code /= 0) (failureToMake ("a local account or group named " <> slotName slot) failedOut code)
        peek sidOut >>= takeSid >>= maybe (ioError (userError "nn_build_account_make did not answer the SID of the account")) pure

-- | Check that an account has the SID, and the comment where one is given.
verifyAccount :: Slot -> Sid -> Maybe Text -> IO ()
verifyAccount slot sid comment =
  withCWString (T.unpack (slotName slot)) $ \name -> withSid sid $ \cSid ->
    maybe ($ nullPtr) (withCWString . T.unpack) comment $ \cComment ->
      checked (c_account_verify name cSid cComment)

setPassword :: Slot -> Password -> IO ()
setPassword slot password =
  withCWString (T.unpack (slotName slot)) $ \name ->
    withCWString (T.unpack (passwordText password)) $ \secret ->
      checked (c_account_password name secret)

-- | Give an account, which has the SID and is nova-nix's, what a build
-- account is besides its password: membership of its pool's group, which
-- has the other SID, a password it cannot change, and a place off the
-- sign-in screen.
configureAccount :: Slot -> Sid -> Sid -> IO ()
configureAccount slot@(Slot pool _) account group =
  withCWString (T.unpack (slotName slot)) $ \name -> withSid account $ \cAccount -> withGroup pool $ \cGroup -> withSid group $ \cGroupSid ->
    checked (c_account_configure name cAccount cGroup cGroupSid)

removeAccount :: Slot -> Sid -> IO ()
removeAccount slot sid =
  withCWString (T.unpack (slotName slot)) $ \name -> withSid sid $ \cSid -> checked (c_account_remove name cSid)

-- | Write the new password file under its own name, beside the one at the
-- path, created with the descriptor that keeps every account but the ones
-- it names from it, and give its identity.
stagePasswordFile :: FilePath -> [(Slot, Password)] -> IO FileIdentity
stagePasswordFile file entries =
  withState file $ \root below -> withCWString (stagedName (takeFileName file)) $ \staged -> withCWString (T.unpack passwordFileSddl) $ \sddl ->
    BS.useAsCStringLen (renderPasswordFile entries) $ \(bytes, size) ->
      withIdentityOut $ \identity ->
        checked (c_file_stage root below staged sddl (castPtr bytes) (fromIntegral size) identity)

-- | Put the staged file, which must be the one with the identity, in the
-- password file's place, replacing it, a read-only file included.
replacePasswordFile :: FilePath -> FileIdentity -> IO ()
replacePasswordFile file identity =
  withState file $ \root below -> withCWString (stagedName (takeFileName file)) $ \staged -> withCWString (takeFileName file) $ \name ->
    withIdentityIn (Just identity) $ \expected ->
      checkedStaged (stagedPath file) (c_file_replace root below staged name expected)

-- | Make the password file hold the accounts: stage them, and replace the
-- file, the staged file removed where that fails.
writePasswordFile :: FilePath -> [(Slot, Password)] -> IO ()
writePasswordFile file entries = do
  identity <- stagePasswordFile file entries
  replacePasswordFile file identity `onException` removeStagedFile file identity

-- | Put the password of an account in the password file, which is made
-- where it is not there, with the other accounts' passwords it holds.
keepPassword :: FilePath -> Slot -> Password -> IO ()
keepPassword file slot password = do
  state <- passwordFileState file
  held <- case state of
    FileAbsent -> pure []
    FilePresent (Right entries) -> pure entries
    _ -> ioError (userError ("the password file " <> file <> " cannot be read, to keep a password in it"))
  writePasswordFile file (Map.toAscList (Map.insert slot password (Map.fromList held)))

-- | Delete the entry of the password file's directory with the name, as
-- itself, whatever it is and a read-only file too, where it is the file
-- with the identity if one is given.
removeFileEntry :: FilePath -> FilePath -> Maybe FileIdentity -> IO ()
removeFileEntry file name expected =
  withState file $ \root below -> withCWString name $ \entry ->
    withIdentityIn expected $ \identity -> checkedStaged (takeDirectory file </> name) (c_file_remove root below entry identity)

-- | Delete the file staged beside the password file at the path, where it
-- is the file with the identity.
removeStagedFile :: FilePath -> FileIdentity -> IO ()
removeStagedFile file identity = removeFileEntry file (stagedName (takeFileName file)) (Just identity)

-- | The error of the calls on a staged file that finds a file that is not the
-- one that was written (@NN_BUILD_NOT_STAGED_FILE@), which is an error of
-- the library's own, read from @cbits\/nn_status.h@, where no other status
-- has its value.
errorNotStaged :: ErrCode
errorNotStaged = c_NN_BUILD_NOT_STAGED_FILE

-- | Run a call on a file that may be a staged one, which answers
-- 'errorNotStaged' where the file it found is not the one that was written,
-- and leaves it alone, as the failure says, and fails with the held-open
-- failure of "Nix.Store.TreeWalk" where another process holds the file open
-- and does not let go of it.
checkedStaged :: FilePath -> (Ptr CString -> IO ErrCode) -> IO ()
checkedStaged path call = alloca $ \failedOut -> do
  code <- call failedOut
  maybe (pure ()) throwIO (heldOpenOfStatus path code)
  when (code == errorNotStaged) (ioError (userError ("the file " <> path <> " is not the one nova-nix wrote, and is left as it is")))
  when (code /= 0) (failure failedOut code)

-- ---------------------------------------------------------------------------
-- Foreign calls
-- ---------------------------------------------------------------------------

-- | Throw the failure of a call that answered the error code, naming the
-- call it says failed and the code, which the system has no message for
-- where the Network Management API made it.
failure :: Ptr CString -> ErrCode -> IO a
failure failedOut code = do
  call <- maybePeek peekCString =<< peek failedOut
  failWith (fromMaybe "nn_build_accounts" call <> " (error " <> show code <> ")") code

-- | Run a call that answers an error code and names the call that failed,
-- throwing its failure.
checked :: (Ptr CString -> IO ErrCode) -> IO ()
checked call = alloca $ \failedOut -> do
  code <- call failedOut
  when (code /= 0) (failure failedOut code)

-- The calls that reach the account database, the security policy or the
-- disk are safe, so they block only the thread that makes them.

foreign import ccall unsafe "nn_build_accounts.h nn_build_random"
  c_random :: Ptr Word8 -> CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_domain_controller"
  c_domain_controller :: Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_windows_build"
  c_windows_build :: Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_name_info"
  c_name_info :: CWString -> Ptr CInt -> Ptr CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_account_names"
  c_account_names :: CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_group_make"
  c_group_make :: CWString -> CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_group_remove"
  c_group_remove :: CWString -> CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_account_make"
  c_account_make :: CWString -> CWString -> CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_account_verify"
  c_account_verify :: CWString -> CWString -> CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_account_password"
  c_account_password :: CWString -> CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_account_configure"
  c_account_configure :: CWString -> CWString -> CWString -> CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_account_remove"
  c_account_remove :: CWString -> CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_rights_held"
  c_rights_held :: CWString -> Ptr CULong -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_rights_add"
  c_rights_add :: CWString -> CWString -> CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_rights_grant"
  c_rights_grant :: CWString -> CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_rights_remove"
  c_rights_remove :: CWString -> CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_rights_remove_all"
  c_rights_remove_all :: CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_directory"
  c_directory :: CInt -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_deny_present"
  c_deny_present :: CWString -> CWString -> CULong -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_deny_add"
  c_deny_add :: CWString -> CWString -> CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_deny_remove"
  c_deny_remove :: CWString -> CWString -> CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_com_read"
  c_com_read :: CWString -> CWString -> Ptr CInt -> Ptr CULong -> Ptr (Ptr Word8) -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_com_write"
  c_com_write :: CWString -> CWString -> Ptr Word8 -> CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_com_policy"
  c_com_policy :: CWString -> CWString -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_file_state"
  c_file_state :: CWString -> CWString -> CWString -> CInt -> Ptr CInt -> Ptr CULong -> Ptr (Ptr Word8) -> Ptr CULong -> Ptr CWString -> Ptr Word64 -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_file_stage"
  c_file_stage :: CWString -> CWString -> CWString -> CWString -> Ptr Word8 -> CULong -> Ptr Word64 -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_file_replace"
  c_file_replace :: CWString -> CWString -> CWString -> CWString -> Ptr Word64 -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_accounts.h nn_build_file_remove"
  c_file_remove :: CWString -> CWString -> CWString -> Ptr Word64 -> Ptr CString -> IO ErrCode

foreign import capi unsafe "nn_build_accounts.h value NN_BUILD_NOT_STAGED_FILE"
  c_NN_BUILD_NOT_STAGED_FILE :: ErrCode

#else

passwordFileState _ = ioError (userError (T.unpack notWindows))

comLimitsRefusal _ = pure Nothing

checkBuildAccounts _ _ _ _ = pure (Left notWindows)

makeSystemConfig _ = pure (Left notWindows)

undoConfigMade _ = pure

makeBuildAccounts _ = pure (Left notWindows)

undoMade _ cause leftovers = pure (rolledBack UndoingAccounts cause leftovers)

planRemoval _ = pure (Right (Uninstall [] [] (GroupsKept [])))

removeBuildAccounts _ = pure (Left (UninstallStop HandBackNotBegun notWindows))

readLimit _ _ = ioError (userError (T.unpack notWindows))

writeLimit _ _ _ = ioError (userError (T.unpack notWindows))

limitPolicySet _ _ = ioError (userError (T.unpack notWindows))

denyDirectory _ = ioError (userError (T.unpack notWindows))

addLimitEntry _ _ = ioError (userError (T.unpack notWindows))

removeLimitEntry _ _ = ioError (userError (T.unpack notWindows))

-- | Why a system with no Windows accounts refuses.
notWindows :: Text
notWindows = "the build accounts are made on Windows only"

#endif
