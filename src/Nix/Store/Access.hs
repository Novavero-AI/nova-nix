{-# LANGUAGE CPP #-}

-- | Who a directory or a lock file the store creates is open to, how it
-- is created that way, and when a directory already there may hold a
-- store or lead to one.
--
-- A store's directory and its state directory are readable by every
-- user and changeable only by the user nova-nix runs as and the
-- system's administrators ('StoreAccess', 'StateAccess').  A directory created on the
-- way to a store, @C:\\nix@ for the platform's store, is changeable by them
-- alone on Windows and listable by every user, and on POSIX as open as a
-- store's directory ('RootAccess'); the directory of the build accounts' pool
-- is theirs alone ('PoolAccess'); a build directory
-- is that user's alone ('OwnerAccess'); and a lock file is the user's,
-- SYSTEM's and the administrators' alone ('createTrustedFile').
--
-- == POSIX
--
-- A mode says so: a store's directories and the parents made for them
-- take the default mode narrowed by the umask, as upstream's
-- @createDirs@ makes them (file-system.cc), and a build directory 0700, as
-- upstream's @createTempDir@ makes its build directories.
--
-- == Windows
--
-- A directory created with no security descriptor takes the access
-- control list its parent passes down, and a drive root passes down
-- modify for Authenticated Users, every signed-in user, so a store made
-- that way under the default @C:\\nix\\store@ would let any of them
-- change, replace or delete store paths and the database, and change a
-- build while it runs.  Each directory is created instead with a
-- protected DACL, one that takes nothing from its parent, in the one
-- CreateDirectoryW call that makes it, so it never exists with the list
-- its parent would pass down.  Every grant is inherited by the files and
-- directories made under it (@OICI@), so a store path or a build's tree
-- is covered too.  A lock file is not: it is created with a protected
-- DACL of its own, in the one CreateFileW call that makes it, which grants
-- the accounts a store directory grants full control and no one else
-- anything, since a lock can be taken through a handle opened only to
-- read.
--
-- A store's directories grant full control to the user nova-nix runs
-- as, SYSTEM and Administrators, and read and execute to Users, naming
-- the user once when it is SYSTEM, each entry inherited by what the
-- directory holds.  nova-nix sets that protected DACL on each store directory
-- it creates, since a store can be wherever @--store@ names.  A build
-- directory grants full control to that user alone.  The user is the process
-- token's, and the owner stays the token's default.  install-nova-nix's
-- @install.ps1@ gives @C:\\nix@ a protected DACL that grants the same
-- accounts the same rights, inherited by what the directory holds
-- (ContainerInherit and ObjectInherit), and writes it again on a @C:\\nix@
-- whose DACL differs, once it has checked that no account but those owns or
-- can change what the directory holds.
--
-- == Build accounts
--
-- Where builds run as build accounts, those of the local groups @nixbld@
-- and @nixfod@, the account nova-nix runs as is the service that keeps the
-- store, and it plays the part of the user above, as a t'StoreAccounts'
-- value says.  The store's directory then grants its entries to itself
-- alone, and each group the right to create files and directories in it
-- and nothing else, so what a build makes there takes its own token's
-- default DACL rather than the store's.  The store's directory carries the Low mandatory label,
-- which a build's token, of Low integrity, needs to create entries in it.
-- Registering a path (@withValidPathDescriptors@, on Windows) gives each
-- of its nodes, in one call, the service as owner, a protected DACL that
-- grants the service, SYSTEM and Administrators full control, Users and
-- the groups read and execute, and the node's owner read-control alone, and
-- no mandatory label ('validPathSddl'), so no build changes a valid path,
-- the build account that made it included.
--
-- Only the service's store has build accounts ('storeAccountsFor'), and a
-- machine on which the service is installed has the groups whoever keeps a
-- store.  A store with no such group in its accounts, a single-user store's
-- whatever the machine holds, has no build accounts to grant: the store's
-- directory passes its entries down as it always has, and a registered
-- path's DACL grants what it would inherit from it, with the user as its
-- owner.  A build directory a slot builds in is given to its logon session
-- ('giveSlotDirectory'): a protected DACL that grants full control to the
-- service, the build's logon session and, where the build runs in one, its
-- container alone, passed down to what the build makes with the Low
-- mandatory label, so no other account, and no other logon of the slot's
-- account, reads or changes the build while it runs.
--
-- A parent created on the way to a store grants full control to the
-- user, SYSTEM and Administrators, passed down, and read and execute to
-- Users on the directory itself alone.  No other user can then rename it
-- and put a store of their own in its place, nothing it holds is opened to
-- other users unless it says so itself, and every user can list it, which
-- the programs of a build need: the C runtime they link finds a directory
-- for @stat@ by listing its parent, which fails where the caller cannot list
-- the parent.  @nova-nix daemon install@ accepts a @C:\\nix@ none of whose
-- entries grants an account it does not trust a right that changes it, and
-- gives it its own DACL, which has that entry for Users where it had none.
-- Every directory above the root, the volume's root included, must let a
-- group every build account's token holds (Everyone, Authenticated Users or
-- Users) list it as well, since a path is looked up by listing each
-- directory on the way to it ('unlistableDirectory').
--
-- nova-nix changes the list of a directory that already exists in one
-- place, the store's directory, which @nova-nix daemon install@ gives the
-- owner, the list and the label above for the groups of the build accounts
-- ('resetStoreDirectory'), so a store made before a group, or before the
-- label, has the layout of one made after, and which @nova-nix daemon
-- uninstall@ takes those entries and the label off again, where it still has
-- what the install gave it ('handBackStoreDirectory').  The install's
-- handover of the store gives each node of a path in it the entry of the
-- builds' containers' capability a registered path has, so that a build in
-- a container reads a path registered before the install
-- ('handoverEntries').  The uninstall's hand back of the store then takes
-- the entries of the groups and of that capability off every node under the
-- root, the store's directory and the registered paths among them, which hold
-- entries for the groups too, before it deletes the groups, so that no node
-- names a group that is gone.  It refuses, before it
-- changes a node, one that has an entry that is no plain allow entry and may
-- name a group, and a store whose directory is a link or not a directory,
-- which a walk of the root does not enter.
-- The next section says when it uses a directory as it is.
--
-- == A directory already there
--
-- On Windows a directory already on the way to a store, the store's
-- directory and its state directory among them, is used only when no
-- account but the user nova-nix runs as, SYSTEM and Administrators can
-- change it: one of them owns it, it has a DACL, and no allow entry of
-- any kind grants another account a right that changes it, an
-- inherit-only entry, which grants nothing on the directory itself,
-- included.  That is install-nova-nix's rule for @C:\\nix@ and what it
-- holds.  A drive root lets every signed-in user create a folder in it,
-- so where the installer never ran another user can make @C:\\nix@
-- first, and as its owner give themselves the right to delete what it
-- holds, move the store aside and put a store and database of their own
-- in its place.
--
-- The root of the volume the store's path begins at is not held to that
-- rule, since it cannot be: its default DACL lets other users create folders
-- in it but not delete or rename one already there, and Windows may own it
-- as TrustedInstaller.
-- Every directory below it is, wherever @--store@ names the store, so a
-- folder made at a drive root that took the root's DACL, which lets other
-- users change what is made in it, is refused.  What an install of a store
-- for the service asks of the volume root is that no account but SYSTEM,
-- Administrators, TrustedInstaller, the service and an administrator can
-- delete or rename an entry of it, change its list or its owner, or own it
-- ('driveRootDistrust'), which the default lists of the system volume of
-- Windows Server 2025 and of a volume freshly formatted there satisfy, since
-- an account that can do any of that can replace the first directory the
-- install makes or keeps there.  A directory
-- is checked before anything is created in it or read from it, since a
-- database another account controls is as dangerous to read as to write.
-- One nova-nix creates passes by construction.  A link is checked as itself
-- and not followed: one another account made is refused, and where one the
-- user made leads is the user's to choose.
--
-- The directory of a store that has no build accounts, a single-user
-- store's whatever the machine holds, that grants the build accounts' group
-- a right that changes it is refused for that entry, which the message
-- names with the command that removes it ('buildersGrantMessage').  A
-- store is built in as build accounts only if its directory carries what
-- 'accessSddl' gives the directory of a store that has them, the group's
-- create grant and the Low label, which a store another account keeps by
-- itself lacks; 'storeSlotsRefusal' says so before a build.
--
-- On POSIX nothing is checked, as upstream checks nothing: there only
-- root can create a directory in @/@.
--
-- == Handing a store to the service
--
-- A store the service keeps ('novaNixServiceSid') is owned by the
-- service and grants it what a single-user store grants its user, so that
-- the service, which runs as no one's user, is the account that writes
-- it.  'handStore' makes a store the user nova-nix runs as keeps the
-- service's, or hands it back, by replacing one account with the other in
-- the owner and the DACL of the store's root and of everything in it
-- ('handoverLayout': the store directory's parent, @C:\\nix@ by default).
-- An administrator that keeps the store beside or in place of that user, as
-- one that uninstalled the service and kept the store does, is replaced with
-- the service too ('administratorsKeeping').
-- A node that names no such account is left as it is, and one that does
-- keeps its other entries, which are written as a protected DACL of its
-- own, the form every one of a store's own directories and registered
-- paths has, so a store already handed over, or one a run stopped
-- partway through, is finished by a run again.  A node the first account
-- owns is given to Administrators, which an elevated administrator may
-- assign, when it is handed to the service, and to the user when it is
-- handed back; a node another account owns keeps its owner.  Only plain
-- allow entries are carried over: a node with a deny, audit, compound,
-- object or callback entry that it would have to rewrite is refused,
-- naming it.  A file with more than one name has one security for all of
-- them, so it is handed over only where every name is in a directory under
-- the root, and refused, naming it, where one is elsewhere.
--
-- A node that a build left is handed back another way: it becomes the user's
-- alone, with full control, whatever its list holds, since a build holds
-- full control of what it makes and can write any list.  A build left the
-- nodes its account owns, and what is below the directory of build
-- directories in the state directory.  A file below that directory that has
-- another name may share its data with a path in use, and becomes the user's
-- with the list a registered path of the user's own store has.  A node a
-- build left loses its mandatory label.
--
-- What a store lacks of its root, its directory and its state directory,
-- each inside the one before, is made by the handover to the service
-- ('StoreMaking'): never the database, which the service makes when it first
-- starts.  Each directory is made by one call that gives it its owner,
-- Administrators, and its protected list ('madeDirectorySddl'), so that it
-- never exists with any other, and those are what a handover leaves on a
-- directory the user who installs made.  A root that is there, and is not
-- the store's directory, is given the entry that lets Users list it where it
-- has none, as the root a handover makes has it ('rootHandoverResult').  The
-- root holds the store's directory alone, since a handover changes all it
-- holds ('rootForeignEntry').  The root may be the folder a volume is mounted
-- in, which keeps the store at its path with its data on another disk: the
-- folder is handed over as itself, and the volume from its root
-- ('mountedVolumeAt').  What is missing is made before anything that is
-- there is handed over, so that a name that something takes between the
-- check and the write fails the install before any node has changed.  No
-- directory above the root is made, and the handover writes none; the
-- install adds the containers' listing entry to each
-- ('changeContainerListing').
-- Each must exist and already be closed to every account but the service,
-- SYSTEM and Administrators, which 'checkHandover' says, since an account
-- that can change one can replace the root.  The volume's root is not one,
-- since any account may create a folder in it, but it must let no account
-- but those, and TrustedInstaller and an administrator, delete or rename an
-- entry of it, change its list or its owner, or own it ('driveRootDistrust'),
-- since an account that can do that can replace the first directory the
-- install makes or keeps there.
-- The root and the state directory must also pass the service's own check of
-- a store ('securityDistrust') as the handover leaves them, so that no
-- handover leaves a store the service refuses.  A store's directory below the
-- root that is there before an install is refused where its list lets an
-- account that is not trusted delete or rename an entry of it, delete it, or
-- change its list or its owner, and where its list cannot be read
-- ('storeDirectoryDistrust').  An entry that only lets an account read it or
-- add to it, one for a group that is gone among them, is no reason to refuse:
-- the install gives the directory the owner, list and label of a service's
-- store itself ('resetStoreDirectory').  Its owner is checked too: it
-- is the user who installs, the service, SYSTEM or Administrators
-- ('storeOwnerDistrust'), since a handover leaves what another account owns in
-- the directory that account's.  A store's directory directly in a drive's
-- root is the root, and any account that may create a folder in a drive's
-- root can make it first, with the list the drive's root passes down, which
-- lets other accounts add entries to it and rename it away, so it must also
-- pass the service's check as the handover leaves it, which refuses that list
-- and accepts the one an earlier install gave it, and an entry for an account
-- that cannot be resolved is refused, naming its SID.
--
-- A node is opened once, with the right to read and to change its
-- attributes' and security's owner and DACL and no right to its data or to
-- delete it, which a process that holds the file open could refuse to
-- share, and everything that is done to it is done through that handle.
-- The DACL is set through the handle by the kernel call that changes the
-- node alone, where the usual call passes the inheritable entries of an
-- access list on to the node's existing children, which a handover writes
-- itself.  A node that refuses the open, for want of one of those rights,
-- is refused to the handover, naming it.  A directory's entries are opened
-- by the file IDs the directory lists, never by a name looked up again, so
-- what is read is what is written even where names change meanwhile; an
-- entry listed and gone when it is opened is passed over.  A link, or any other
-- reparse point, is opened as itself, has its own security handed over,
-- and is never followed.  A volume that is not NTFS is refused, as the
-- file IDs are those of NTFS.  'checkHandover' walks the whole root and
-- writes nothing, working out each node's new descriptor and every
-- refusal, so a refusal comes before the first node changes; 'handStore'
-- then walks it again and writes, the entries of a directory before the
-- directory, and holds to the directories the first walk found.
--
-- The service's own executable must be where only SYSTEM, Administrators
-- and TrustedInstaller can change it, and it and each directory on the way
-- to it readable and runnable by the service or a group its token holds
-- ('checkServiceBinary').
--
-- == The way to a build in a container
--
-- A build in a container finds a path by listing the directory that holds
-- each part of it, as the C runtime's @stat@ and POSIX shells do, so the
-- capability every container holds ('storeCapability') may list each
-- directory on the way to the build: the volume's root, each directory above
-- the store's root, the root, the store's directory, the state directory and
-- the directory that holds the build directories.  Each is given an entry of
-- the capability's own that applies to the directory itself
-- ('containerListing') and grants no right that changes it.  The store's
-- directory and the directory of builds have it from 'accessSddl'.  The
-- install gives it to the others in place ('changeContainerListing'): the
-- directory is opened without following a link, its DACL is read, the entry
-- goes after the ones it has, and the DACL is written back through the handle
-- as the kernel stores it, with nothing passed to what the directory holds
-- ('addContainerListing').  The uninstall takes the exact entry back off the
-- volume's root and the directories above the root
-- ('removeContainerListing'), so that each has the list it had, and the hand
-- back of the store takes the capability's entries off what is under the root.
--
-- == The links a user's roots are
--
-- A link that keeps a path in the service's store is a user's, in a folder
-- whose list may give the service nothing.  The service passes through
-- such a folder, as every service does whose token holds the privilege to,
-- and what it may do with the link is what the list of the link itself
-- says.  So the client that makes the link gives it one entry, for the
-- service to read its attributes and where it leads ('letServiceReadLink'),
-- and changes no list but that one.
--
-- == The system configuration
--
-- The system @nix.conf@ holds settings the service obeys, @trusted-users@
-- among them, so the service uses it, and each file it includes, only where
-- the file, the folder that holds it and the folders above it are such that
-- no account but SYSTEM, Administrators, TrustedInstaller, the service's own
-- account and an administrator can have written what it holds.  Each node
-- must be owned by one of those or by an account that is a member of
-- Administrators, directly or through a group it nests in, which is asked of
-- Windows when a rule would refuse the account and kept as a
-- t'TrustedAccounts' value; an account Windows cannot say of is refused, with
-- the call that failed.  An account that is trusted as an owner is trusted
-- as an entry's account too, since what it can change it can already write.
-- A standard user cannot make a file another account owns, so a file prepared
-- by an account that is no administrator, while it held a handle to write it,
-- is refused whatever its list says.  An administrator's account is trusted as
-- an owner, as the account of an entry and as the account that runs a daemon
-- in a console, so that administrator's processes that are not elevated can
-- change the configuration: User Account Control is not a security boundary.
--
-- The files are read by a walk ('readConfigFileChecked') that opens no path
-- but the one asked for and follows no link.  A path that is not an absolute
-- path on a drive, begins with two separators (a network or device path), or
-- has a part Windows would read as another name, is refused by its text
-- ('walkableConfigPath'), before anything is opened.  The drive's root is
-- opened by its letter, which the system resolves in the device map of the
-- account that opens it, which only that account and administrators can
-- change; a drive the system does not report as fixed is refused.  A drive
-- that does report fixed may be a USB or a virtual disk, so what is trusted
-- of each part is what its owner and list say, and not where it is.  Each part
-- below the root is opened by its one name relative to the handle of the
-- folder before it, a link as the link itself, so that nothing is resolved
-- through a path and a link on the way is met as one and refused.  No account
-- that the rules do not trust can rename or remove a part of the path, since
-- they refuse such an account the right to delete it, or to delete an entry
-- of it.  Each node is checked from its own handle as it is opened, before
-- anything below it is: it is no link, a folder is a folder, the file has one
-- name, and its owner and list pass the rule that holds it.  The file's bytes
-- are read through the handle that was checked, and only once every node has
-- passed, so nothing from a refused file is read, and nothing of it is
-- applied.  The file is held to 'configFileDistrust': no account but those
-- that may own it can change it.  The folder that holds it is held to
-- 'configFolderDistrust', owned and changed, or added to, by those alone, and
-- each folder above it to the narrower rule of 'ancestorDistrust', whether an
-- account can replace what the folder holds, which for a drive's root leaves
-- out the right to delete it, since a root can be neither deleted nor
-- renamed ('driveRootDistrust'): ProgramData lets every account create
-- entries in it and delete none it did not make, which leaves a folder
-- already made in it as it is.  A file that is not there is held to the same
-- rule for the folders on the way as far as they exist.  A file another
-- process holds open without sharing it, or whose oplock the read would
-- break, is refused, naming it, and is not waited for.
--
-- A node's handle keeps the access it was granted when the owner and list
-- change, so an account that could change a file or a folder may hold a handle
-- that outlasts a repair of it: adding to a folder is checked against its
-- current list, so what a handle kept to a folder can still do is change its
-- owner or list, or delete it, and what a handle kept to a file can still do
-- is write it.  A folder or a file another account can change is therefore
-- replaced, never repaired.  @nova-nix daemon install@ makes the folder,
-- @%ProgramData%\\nix@, owned by Administrators with a protected DACL that
-- grants full control to SYSTEM and Administrators, read and execute to
-- Users, and read and execute to @OWNER RIGHTS@ for what it holds
-- ('systemConfigFolderSddl'), and keeps a folder that is there only where it
-- passes 'configFolderDistrust' and holds no entry that another account owns,
-- giving it that owner and DACL through one handle ('protectConfigFolder'),
-- which 'restoreConfigFolder' puts back as it was, the owner too, for which
-- the process enables the privilege that allows an owner it could not assign
-- itself for that one call.  It keeps a @nix.conf@ only as it is, where it has
-- one name and passes 'configFileDistrust', and never sets a file's owner or
-- list ('configNodeRefusals').  It walks the paths the service reads, the
-- @nix.conf@ and each file it includes, in the folder it makes and in the
-- folder @NIX_CONF_DIR@ names for the service, before it changes anything.
-- It cannot know the access of the service's own account, which the walk
-- trusts as an owner, so passing the check does not promise that the service
-- starts.
--
-- == Whether this process can keep a store
--
-- 'probeStoreWriting' says whether a store's state directory can be
-- read and written, as a command that opens the store itself needs.  On
-- POSIX that is the answer @access(2)@ gives.  On Windows the directory
-- must also be granted listing and adding files and directories, which
-- the directory's access control list decides and the read-only attribute
-- does not, and every directory on the way to it must pass the rule
-- above: a store the service that keeps it created is the service's, so
-- no other process may open it directly, an elevated administrator's
-- included, and goes through the service's daemon instead.
module Nix.Store.Access
  ( -- * Who a directory is open to
    DirAccess (..),
    StoreAccounts (..),
    storeAccountsFor,
    SlotIdentity (..),

    -- * Creating a directory
    createDirectoryWith,
    giveSlotDirectory,
    NamePrefix (..),
    createPrivateDirectory,
    createStoreDirectory,
    createStateDirectory,
    createStateSubdirectory,
    checkStateDirectory,

    -- * Creating a file
    createTrustedFile,

    -- * Whether this process can keep a store
    StoreWriting (..),
    probeStoreWriting,

    -- * A directory already there
    storeDirectories,
    stateDirectories,
    DirSecurity (..),
    AclEntry (..),
    Distrust (..),
    distrustWhy,
    parseSecurityDescriptor,
    daclProtected,
    securityDistrust,
    slotOutputDistrust,
    ownedNodeDistrust,
    descriptorDistrust,
    distrustMessage,
    buildersGrantMessage,
    StoreLacks (..),
    storeLacks,
    storeSlotsMessage,
    storeSlotsRefusal,

    -- * A registered path
    ValidNode (..),
    withValidPathDescriptors,
    slotOutputJudge,
    ownedNodeJudge,
    canonicalNodeJudge,
    canonicalNodeDistrust,
    canonicalDistrust,
    namesCanonicalFile,

    -- * Handing a store to the service
    HandoverDirection (..),
    DroppedGroup (..),
    EndedBuilds (..),
    CapabilityChange (..),
    Handover (..),
    handoverFor,
    alsoFrom,
    administratorsKeeping,
    NodePlace (..),
    inStorePath,
    inBuildsDirectory,
    handoverUserRefusal,
    handoverEntries,
    rootHandoverResult,
    rootHandoverSddl,
    RootListing (..),
    storeRootListing,
    rootListingGap,
    unlistableDirectory,
    unlistableRefusal,
    entryMayName,
    entryInherited,
    handoverResult,
    handoverSddl,
    HandoverLayout (..),
    handoverLayout,
    rootForeignEntry,
    RootPlace (..),
    volumeOwnEntry,
    mountedVolumeRoot,
    namesVolumeRoot,
    mountedVolumeAt,
    HandoverPlan,
    planNodes,
    planMaking,
    planGivenBack,
    planTakenFrom,
    Given (..),
    GivenKind (..),
    storeSpellingRefusal,
    spelledAs,
    longStorePath,
    symlinkRefusal,
    rootTrustNames,
    driveRootRefusal,
    storeDirectoryDistrust,
    storeDirectoryRefusal,
    StoreMaking (..),
    storeMaking,
    madeDirectories,
    madeDirectorySddl,
    storeOwnerDistrust,
    Handed (..),
    GiveBack (..),
    checkHandover,
    checkHandoverGivingBack,
    checkHandoverAfterRemoving,
    handStore,
    withWalkPrivileges,
    linkedInside,
    sameDirectory,

    -- * A store its own user keeps
    checkOwnStore,
    OwnStoreCheck (..),
    OwnStoreRefusal (..),
    OwnStorePart (..),
    ownStoreRootProtected,
    protectOwnStoreRoot,
    storeNamesService,

    -- * The service's executable
    binaryDistrust,
    plainFinalPath,
    checkServiceBinary,

    -- * The system configuration
    TrustedAccounts (..),
    Standing (..),
    noTrustedAccounts,
    startingTrust,
    administratorAccounts,
    trustFound,
    ancestorDistrust,
    driveRootDistrust,
    configFolderDistrust,
    configFileDistrust,
    ownerDistrust,
    ConfigPlace (..),
    CheckedFor (..),
    ConfigFileRead (..),
    walkableConfigPath,
    readConfigFileChecked,
    configAboveRefusal,
    FolderOrigin (..),
    ConfigWayNode (..),
    WayProblem (..),
    configWay,
    NodeLink (..),
    NodeShown (..),
    nodeProblem,
    reparseAsLink,
    wayMessage,
    wayPath,
    ConfigNode (..),
    ConfigEntry (..),
    Unopened (..),
    ConfigFound (..),
    configNodePath,
    configFileName,
    configNodeRefusals,
    unopenedRefusal,
    inspectConfigEntry,
    createSystemConfigFolder,
    SavedSecurity,
    noSavedSecurity,
    protectConfigFolder,
    restoreConfigFolder,
    SavedStore,
    noSavedStore,
    storeDirectorySecurity,
    installedStoreDirectory,
    readStoreDirectory,
    resetStoreDirectory,
    restoreStoreDirectory,
    handBackStoreDirectory,
    systemConfigFolderSecurity,

    -- * The list access of a build's container
    containerListing,
    ListingEdit (..),
    addContainerListing,
    removeContainerListing,
    daclDescriptor,
    containerListedAbove,
    containerListedInside,
    ListingWay (..),
    containerListingChanges,
    changeContainerListing,

    -- * The service's reading of a link
    addLinkReading,
    letServiceReadLink,

    -- * The Windows access control list
    Sid,
    sidFromText,
    sidText,
    tokenUserSid,
    sidBytes,
    accessSddl,
    validPathSddl,
    slotDirSddl,
    trustedFileSddl,
    trustedFileEntries,
    passwordFileSddl,
    systemConfigFolderSddl,

    -- * Win32 numbers
    errorFileNotFound,
    errorPathNotFound,
    errorInvalidName,
    fileAddFile,
    fileAddSubdirectory,

    -- * Well-known accounts
    buildersGroupName,
    fixedOutputGroupName,
    localSystemSid,
    administratorsSid,
    everyoneSid,
    serviceSid,
    novaNixServiceSid,
    capabilitySid,
    appContainerSid,
    registryReadCapability,
    internetClientCapability,
    storeCapabilityName,
    storeCapability,
    allRestrictedPackages,
    trustedInstallerSid,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try, tryJust)
import Control.Monad (filterM, guard, when)
import qualified Crypto.Hash as CH
import Data.Bits (complement, shiftL, shiftR, toIntegralSized, (.&.), (.|.))
import qualified Data.ByteArray as BA
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isHexDigit, toLower)
import Data.Containers.ListUtils (nubOrd)
import Data.List (elemIndex, find, intercalate, isPrefixOf, stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Read as TR
import Data.Word (Word16, Word32, Word64, Word8)
import Foreign.Ptr (Ptr)
import Nix.Store.Path (parseStorePathBaseName)
import Numeric (showHex)
import System.FilePath ((</>))
import qualified System.FilePath.Windows as Windows
import System.IO.Error (isAlreadyExistsError)
import System.Random (randomIO)

#if defined(mingw32_HOST_OS)

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, displayException, finally)
import Control.Monad (foldM, forM_, unless, void, (>=>))
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Either (fromRight)
import Data.Foldable (for_, traverse_)
import qualified Data.ByteString.Unsafe as BSU
import Data.List (isSuffixOf, nubBy, partition)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes)
import Data.Void (absurd)
import Foreign.C.String (CString, CWString, peekCString, peekCWString, peekCWStringLen, withCWString)
import Foreign.C.Types (CInt (..), CULong (..))
import Foreign.Marshal.Alloc (alloca, allocaBytesAligned)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Marshal.Utils (copyBytes, maybePeek)
import Foreign.Ptr (castPtr)
import Foreign.Storable (peek)
import Nix.Store.Node
  ( Child (..),
    FileLook (..),
    LastOpen (..),
    Node (..),
    NodeFailure,
    NodeInfo (..),
    NodeOpening (..),
    Volume (..),
    accessDelete,
    accessListDirectory,
    accessReadAttributes,
    accessReadControl,
    accessSynchronize,
    accessWriteDac,
    errorAccessDenied,
    errorAlreadyExists,
    errorInvalidParameter,
    errorSharingViolation,
    failNode,
    failedCall,
    deleteNode,
    isLinkNode,
    nodeCall,
    nodeChildren,
    nodeContents,
    nodeFinalPath,
    nodeInfo,
    nodeLinkParents,
    nodeLinkTarget,
    nodeSecurity,
    nodeVolume,
    setNodeSecurity,
    setNodeTreeDacl,
    tryNodeAtAs,
    withChildNode,
    withChildNodeRead,
    withCreatedDirectory,
    withEntryNode,
    withFileLook,
    withNodeAt,
    withNodeAtAs,
    withNodeAtOpening,
    withWalkEntry,
    withWalkRoot,
  )
import Nix.Store.TreeWalk (TreeKind (..), kindOfAttributes)
import Nix.Store.Win32Path (win32FilePath)
import System.Directory (doesDirectoryExist, doesPathExist)
import System.FilePath (takeDirectory)
import System.IO.Error (alreadyExistsErrorType, catchIOError, ioeSetFileName, isDoesNotExistError, mkIOError, modifyIOError)
import System.Win32.File (getFileAttributes)
import System.Win32.Info (getFullPathName)
import System.Win32.Types (ErrCode, HANDLE, failIf_, failUnlessSuccess, failWith, localFree)

#else

import qualified Foreign.Ptr as Ptr
import System.Directory (createDirectoryIfMissing)
import qualified System.Posix.Directory as Posix
import System.Posix.Files (accessModes, fileAccess, ownerModes, ownerReadMode, ownerWriteMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), closeFd, defaultFileFlags, openFd)

#endif

-- ---------------------------------------------------------------------------
-- Who a directory is open to
-- ---------------------------------------------------------------------------

-- | Who a directory the store creates is open to.
data DirAccess
  = -- | Readable by every user, changeable by the user nova-nix runs as,
    -- SYSTEM and Administrators, and on Windows a directory in which the
    -- build accounts' group, where the machine has one, may create entries
    -- and do nothing else: a store's directory.
    StoreAccess
  | -- | Readable by every user, changeable by the user nova-nix runs as,
    -- SYSTEM and Administrators, and passing that down to all it holds: a
    -- store's state directory.
    StateAccess
  | -- | On Windows changeable by the user nova-nix runs as, SYSTEM and
    -- Administrators alone, and listable by Users: the store's root and a
    -- directory created above it on the way to a store.  The programs of a
    -- build find a directory for @stat@ by listing its parent, so Users
    -- hold read and execute on each of these directories themselves,
    -- passed down to nothing.  On POSIX the mode of a store's directory.
    RootAccess
  | -- | On Windows readable and changeable by the user nova-nix runs as,
    -- SYSTEM and Administrators alone, and on POSIX the mode of a store's
    -- directory: a directory no other account may list, the build
    -- accounts' pool.
    PoolAccess
  | -- | The user nova-nix runs as alone: a build directory.
    OwnerAccess
  | -- | What 'StateAccess' is, and on Windows, where the machine has the
    -- build accounts' groups, listable by the capability the container of
    -- every build holds ('storeCapability') as well, on the directory itself
    -- alone: the directory that holds the build directories.  A build in a
    -- container resolves the path of its directory by listing each directory
    -- on the way to it.
    BuildsAccess
  deriving (Eq, Show)

-- | The accounts a store's directories and registered paths name on
-- Windows, beside SYSTEM, Administrators and Users.
data StoreAccounts = StoreAccounts
  { -- | The account that keeps the store: the one nova-nix runs as, the
    -- user in a single-user store and the service where builds run as
    -- build accounts.
    saService :: !Sid,
    -- | The build accounts' local groups, @nixbld@ and @nixfod@, each
    -- where the machine has it, and none where it has neither, as in a
    -- single-user store.
    saBuilders :: ![Sid]
  }
  deriving (Eq, Show)

-- | The accounts of a store kept by the account given, where the machine
-- has the build accounts' local groups given.  Build accounts are the
-- Windows service's, which runs as a service's virtual account, so the
-- groups are part of the store only where the account is one: a user's own
-- store on a machine the service is installed on has no build accounts to
-- grant, and its directories are as a single-user store's always are.
storeAccountsFor :: Sid -> [Sid] -> StoreAccounts
storeAccountsFor service builders
  | isServiceAccount service = StoreAccounts service builders
  | otherwise = StoreAccounts service []

-- | Whether the SID is a service's virtual account's: five subauthorities
-- after @S-1-5-80@, as 'serviceSid' makes one.
isServiceAccount :: Sid -> Bool
isServiceAccount sid = case T.stripPrefix serviceSidPrefix (sidText sid) of
  Just subauthorities -> length (T.splitOn "-" subauthorities) == serviceSidSubAuthorities
  Nothing -> False

-- | The SIDs that name a build slot's build on Windows.  The slot's
-- account owns what the build makes.  The build's logon session is what a
-- process of the build holds as a group, and what grants a right over the
-- build's files: another logon of the same account, which the system
-- gives no other session's SID, is not let in by it.  A build in a
-- container is let in only where its container is granted too.
data SlotIdentity = SlotIdentity
  { -- | The slot's account.
    siAccount :: !Sid,
    -- | The SID of the logon session the build's token belongs to.
    siLogon :: !Sid,
    -- | The SID of the less privileged AppContainer the build runs in, one
    -- of its own, where it runs in one.
    siContainer :: !(Maybe Sid)
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Creating a directory
-- ---------------------------------------------------------------------------

-- | Create a directory open to whom the access says, failing with an
-- 'System.IO.Error.isAlreadyExistsError' exception when anything already
-- answers to the name, a symlink included, which is not followed.  Its
-- parent must exist.  On POSIX its mode is 0777 for 'StoreAccess',
-- 'StateAccess', 'RootAccess' and 'PoolAccess' and 0700 for 'OwnerAccess', each
-- narrowed by the umask, and the mode of 'StateAccess' for 'BuildsAccess'; on
-- Windows it is created with the protected DACL
-- 'accessSddl' describes for the t'StoreAccounts' of this machine.
createDirectoryWith :: DirAccess -> FilePath -> IO ()
#if defined(mingw32_HOST_OS)
createDirectoryWith access path = do
  accounts <- storeAccounts
  createDirectorySddl path (accessSddl accounts access)
#else
createDirectoryWith access path = Posix.createDirectory path $ case access of
  StoreAccess -> accessModes
  StateAccess -> accessModes
  RootAccess -> accessModes
  PoolAccess -> accessModes
  BuildsAccess -> accessModes
  OwnerAccess -> ownerModes
#endif

-- | Give a build directory, already made and empty, to the build of the
-- slot given, on Windows: the protected DACL 'slotDirSddl' describes for
-- the build's logon session and its container replaces its list and the
-- mandatory label it describes is added, set on the directory itself and
-- not on a link in its place, which is not followed, and its owner stays
-- the service.  On POSIX it does nothing: a build user's directory is given
-- by owner and group.
giveSlotDirectory :: SlotIdentity -> FilePath -> IO ()
#if defined(mingw32_HOST_OS)
giveSlotDirectory slot path = do
  service <- tokenUserSid
  withSddlDescriptor (slotDirSddl service slot) (`setEntrySecurity` path)
#else
giveSlotDirectory _ _ = pure ()
#endif

-- | The start of the name of a directory 'createPrivateDirectory' makes.
-- It has a type of its own so that it cannot be given where the directory
-- the new one goes in is.
newtype NamePrefix = NamePrefix FilePath

-- | Create a directory in the given one, open to the user nova-nix runs as
-- alone ('OwnerAccess'), and give its path.  Its name is the prefix and a
-- random number.  The create fails on a name anything answers to, a
-- symlink included, and another number is tried then, so the directory
-- is one this call made.  The given directory must exist.
createPrivateDirectory :: FilePath -> NamePrefix -> IO FilePath
createPrivateDirectory parent prefix@(NamePrefix start) = do
  number <- randomIO :: IO Word64
  let path = parent </> start <> showHex number ""
  created <- tryJust (guard . isAlreadyExistsError) (createDirectoryWith OwnerAccess path)
  either (const (createPrivateDirectory parent prefix)) (const (pure path)) created

-- | Run an action given the security descriptor a node of a registered
-- path of each kind is given on Windows: the service as its owner and the
-- protected DACL 'validPathSddl' describes for the t'StoreAccounts' of
-- this machine, which no build account may change.  The DACL is each
-- node's own, not one inherited from the path's root, so setting it is the
-- walk's, which does not follow a link and sets it through each node's
-- handle (@Nix.Store.Node.setNodeSecurity@).  The descriptors are released
-- after the action.  POSIX has no descriptors: the action is given a null
-- one for each kind, which nothing there reads.
withValidPathDescriptors :: ((ValidNode -> Ptr ()) -> IO a) -> IO a
#if defined(mingw32_HOST_OS)
withValidPathDescriptors use = do
  accounts <- storeAccounts
  withSddlDescriptor (validPathSddl accounts ValidDirectory) $ \directory ->
    withSddlDescriptor (validPathSddl accounts ValidLeaf) $ \leaf ->
      use $ \node -> case node of
        ValidDirectory -> directory
        ValidLeaf -> leaf
#else
withValidPathDescriptors use = use (const Ptr.nullPtr)
#endif

-- | 'slotOutputDistrust' for the accounts of this machine's store, which
-- are read once: what is wrong with a node of the output of a slot, given
-- the slot and the node's owner and DACL.  POSIX has no slots, and finds
-- nothing wrong.
slotOutputJudge :: IO (SlotIdentity -> DirSecurity -> Maybe Distrust)
#if defined(mingw32_HOST_OS)
slotOutputJudge = slotOutputDistrust <$> storeAccounts
#else
slotOutputJudge = pure (\_ _ -> Nothing)
#endif

-- | 'canonicalNodeDistrust' for the accounts of this machine's store, which
-- are read once.  POSIX has no descriptors, and finds nothing wrong.
canonicalNodeJudge :: IO (ValidNode -> ByteString -> Maybe Distrust)
#if defined(mingw32_HOST_OS)
canonicalNodeJudge = canonicalNodeDistrust <$> storeAccounts
#else
canonicalNodeJudge = pure (\_ _ -> Nothing)
#endif

-- | 'ownedNodeDistrust' for the accounts of this machine's store, which are
-- read once.  POSIX has no accounts to tell apart here, and finds nothing
-- wrong.
ownedNodeJudge :: IO (DirSecurity -> Maybe Distrust)
#if defined(mingw32_HOST_OS)
ownedNodeJudge = ownedNodeDistrust <$> storeAccounts
#else
ownedNodeJudge = pure (const Nothing)
#endif

-- | The kind of node of a registered path, by what its DACL can pass on.
data ValidNode
  = -- | A directory, whose entries pass to what it holds.
    ValidDirectory
  | -- | A file or a link, which holds nothing: Windows keeps no
    -- inheritance flags on such a node's entries, so it is given none.
    ValidLeaf
  deriving (Eq, Show)

-- | Create a store's directory, given its path, where it is missing,
-- with any missing parent of it, as @createDirectoryIfMissing True@
-- does: the directories 'createStateDirectory' creates and checks, less
-- the state directory, for what is written into a store before it is
-- opened.  On POSIX that is all it does.  On Windows the store's
-- directory is open to whom 'StoreAccess' says and each parent to whom
-- 'RootAccess' says, and one already there is refused as
-- 'createStateDirectory' refuses one.
createStoreDirectory :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
createStoreDirectory storeDir = do
  accounts <- storeAccounts
  full <- getFullPathName storeDir
  traverse_ (prepareDirectory accounts full) (storeDirectories full)
#else
createStoreDirectory = createDirectoryIfMissing True
#endif

-- | Create a store's state directory, given its path, where it is
-- missing, with the store directory it is in and any missing parent of
-- that, as @createDirectoryIfMissing True@ does.  On POSIX that is all
-- it does: the modes are the default, narrowed by the umask.  On
-- Windows it takes the directories 'stateDirectories' gives, outermost
-- first.  One that is missing is created, open to whom its access says.
-- One already there, or made by another process before this one could
-- make it, is refused unless it can be trusted with a store
-- ('descriptorDistrust'), with a 'userError' naming it and what is
-- wrong ('distrustMessage'), before anything is created in it; then
-- something other than a directory there fails with an
-- 'System.IO.Error.isAlreadyExistsError' exception naming it.
createStateDirectory :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
createStateDirectory stateDir = do
  accounts <- storeAccounts
  full <- getFullPathName stateDir
  traverse_ (prepareDirectory accounts (takeDirectory full)) (stateDirectories full)
#else
createStateDirectory = createDirectoryIfMissing True
#endif

-- | Create a directory in a store's state directory, given its path,
-- where it is missing, open to whom 'StateAccess' says: the state
-- directory itself must be there ('createStateDirectory').  On Windows one
-- already there is refused unless it can be trusted with a store, as
-- 'createStateDirectory' refuses one; on POSIX it is
-- @createDirectoryIfMissing@, with the default mode narrowed by the umask.
createStateSubdirectory :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
createStateSubdirectory dir = do
  accounts <- storeAccounts
  full <- getFullPathName dir
  prepareDirectory accounts (takeDirectory full) (full, StateAccess)
#else
createStateSubdirectory = createDirectoryIfMissing False
#endif

-- | Refuse a store, given its state directory, before anything is read
-- from it, as 'createStateDirectory' refuses one: on Windows each of the
-- directories it takes that exists must be trusted with a store, and one
-- that does not exist is passed over.  On POSIX it checks nothing.
checkStateDirectory :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
checkStateDirectory stateDir = do
  accounts <- storeAccounts
  distrusted <- distrustedStateDirectory accounts stateDir
  for_ distrusted $ \(dir, store, reason) -> distrustRefusal accounts dir store reason >>= ioError . userError
#else
checkStateDirectory _ = pure ()
#endif

-- | Why the store whose directory is given cannot be built in as build
-- accounts, given the SID of their group, or 'Nothing' where it can: the
-- directory carries what 'accessSddl' gives the directory of a store that
-- has them ('storeLacks'), which only a store that 'nova-nix daemon
-- install' handed to the service does.  An account that holds the
-- privileges to start a build as another account but keeps a store of its
-- own, SYSTEM, LocalService and NetworkService among them, has not, and is
-- told so here, not by a build's failure to create its output.  A
-- directory that cannot be read is a refusal that says so.  POSIX has no
-- such directories, and refuses nothing.
storeSlotsRefusal :: Sid -> FilePath -> IO (Maybe Text)
#if defined(mingw32_HOST_OS)
storeSlotsRefusal group store = catchIOError (refusal <$> storeSecurity store) (pure . Just . unchecked)
  where
    refusal (security, labelledLow) = case storeLacks group security labelledLow of
      [] -> Nothing
      lacks -> Just (storeSlotsMessage store lacks)
    unchecked problem = "the store in " <> T.pack store <> " cannot be checked for builds as build accounts: " <> T.pack (show problem)

-- | The owner and DACL of a directory, as 'storeLacks' reads them, and
-- whether it has the Low mandatory label.  A directory that is not there,
-- or whose descriptor does not parse, has none of it.
storeSecurity :: FilePath -> IO (DirSecurity, Bool)
storeSecurity dir = do
  security <- (>>= parseSecurityDescriptor) <$> entrySecurity dir
  target <- win32FilePath dir
  level <- withCWString target $ \cTarget -> alloca $ \levelOut -> alloca $ \failedOut -> do
    code <- c_nn_entry_integrity cTarget levelOut failedOut
    when (code /= 0) $ do
      call <- maybePeek peekCString =<< peek failedOut
      failWith (fromMaybe "nn_entry_integrity" call) code
    peek levelOut
  pure (fromMaybe (DirSecurity Nothing Nothing) security, level == lowIntegrityLevel)

-- | @SECURITY_MANDATORY_LOW_RID@ (winnt.h): the integrity level of a
-- build slot's token, and the level a directory's mandatory label gives a
-- process of Low integrity the right to create entries in.
lowIntegrityLevel :: CULong
lowIntegrityLevel = 0x1000
#else
storeSlotsRefusal _ _ = pure Nothing
#endif

-- ---------------------------------------------------------------------------
-- Creating a file
-- ---------------------------------------------------------------------------

-- | Create a file that is not there yet open to the accounts trusted with
-- a store alone: on POSIX at 0600, narrowed by the umask, as upstream's
-- @openLockFile@ creates a lock file (pathlocks.cc), leaving a file
-- already there as it is, and on Windows with the protected DACL
-- 'trustedFileSddl' describes for the account nova-nix runs as, in the
-- one call that makes it.  On Windows a file already there that one of
-- those accounts owns is given that DACL too, and an open another
-- process's refuses for sharing is tried again.  The file is opened for
-- writing, sharing reading and writing on Windows, and closed again.
createTrustedFile :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
createTrustedFile path =
  modifyIOError (`ioeSetFileName` path) $ do
    service <- tokenUserSid
    target <- win32FilePath path
    created <-
      withCWString target $ \cTarget ->
        withCWString (T.unpack (trustedFileSddl service)) $ \cSddl ->
          alloca $ \createdOut -> do
            let attempt left = do
                  code <- c_nn_file_create_sddl cTarget cSddl createdOut
                  retried code left
                retried code left
                  | code == 0 = (/= 0) <$> peek createdOut
                  | code == errorSharingViolation && left > 1 = threadDelay createSharingDelayMicros >> attempt (left - 1)
                  | otherwise = failWith "CreateFileW" code
            attempt createSharingAttempts
    unless created (narrowTrustedFile service path)
#else
createTrustedFile path =
  openFd path WriteOnly defaultFileFlags {creat = Just (ownerReadMode .|. ownerWriteMode), cloexec = True} >>= closeFd
#endif

-- | Whether the process can keep the store whose state directory is given
-- (the module header says what that asks).  A directory that does not
-- exist, or one that cannot be examined, is not writable.
data StoreWriting
  = -- | The state directory can be read and written, and on Windows every
    -- directory on the way to it can be trusted.
    StoreWritable
  | -- | It cannot.
    StoreNotWritable
  deriving (Eq, Show)

-- | Whether this process can read and write a store's state directory,
-- given its path, so that a command may open the store itself.  On POSIX
-- it is one @access(2)@ call for reading and writing, as upstream makes
-- on its state directory, so root, whom the call lets through whatever
-- the modes say, is writable.  On Windows the answer is
-- 'StoreWritable' only when the directory's access control list grants
-- this process's token listing and adding files and subdirectories and
-- no existing directory on the way to it is distrusted for this
-- machine's accounts, as 'checkStateDirectory' would refuse the store.
-- An I\/O failure on the way is 'StoreNotWritable', never an exception.
probeStoreWriting :: FilePath -> IO StoreWriting
#if defined(mingw32_HOST_OS)
probeStoreWriting stateDir = either (const StoreNotWritable) writingOf <$> (try allowed :: IO (Either IOException Bool))
  where
    allowed = directoryChangeable stateDir >>= changeable
    changeable True = storeAccounts >>= \accounts -> isNothing <$> distrustedStateDirectory accounts stateDir
    changeable False = pure False
#else
probeStoreWriting stateDir = either (const StoreNotWritable) writingOf <$> (try (fileAccess stateDir readable writable searchable) :: IO (Either IOException Bool))
  where
    -- The modes access(2) is asked about: read and write, not search.
    readable = True
    writable = True
    searchable = False
#endif

-- | 'StoreWritable' for a yes.
writingOf :: Bool -> StoreWriting
writingOf True = StoreWritable
writingOf False = StoreNotWritable

#if defined(mingw32_HOST_OS)

foreign import ccall unsafe "nn_winfs.h nn_token_user_sid"
  c_nn_token_user_sid :: Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_entry_integrity"
  c_nn_entry_integrity :: CWString -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_dir_create_sddl"
  c_nn_dir_create_sddl :: CWString -> CWString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_file_create_sddl"
  c_nn_file_create_sddl :: CWString -> CWString -> Ptr CInt -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_entry_security"
  c_nn_entry_security :: CWString -> Ptr (Ptr ()) -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_dir_access"
  c_nn_dir_access :: CWString -> CULong -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_local_group_sid"
  c_nn_local_group_sid :: CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_descriptor_from_sddl"
  c_nn_descriptor_from_sddl :: CWString -> Ptr (Ptr ()) -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_entry_set_owner_dacl"
  c_nn_entry_set_owner_dacl :: CWString -> Ptr () -> Ptr CString -> IO ErrCode

-- | The accounts this machine's store names: the one this process runs
-- as, and the local groups 'buildersGroupName' and 'fixedOutputGroupName'
-- where there are any and that account is the service's
-- ('storeAccountsFor').
storeAccounts :: IO StoreAccounts
storeAccounts = storeAccountsFor <$> tokenUserSid <*> localGroupSids

-- | The names of the build accounts' local groups.
buildGroupNames :: [String]
buildGroupNames = [buildersGroupName, fixedOutputGroupName]

-- | The SIDs of the build accounts' local groups this machine has, in the
-- order of 'buildGroupNames'.
localGroupSids :: IO [Sid]
localGroupSids = catMaybes <$> traverse localGroupSid buildGroupNames

-- | The SID of the local group the name names on this machine, or
-- 'Nothing' where it has no local group of that name: none at all, or an
-- account of another kind.  A failure names the call that failed.
localGroupSid :: String -> IO (Maybe Sid)
localGroupSid name =
  withCWString name $ \cName -> alloca $ \sidOut -> alloca $ \failedOut -> do
    code <- c_nn_local_group_sid cName sidOut failedOut
    when (code /= 0) $ do
      call <- maybePeek peekCString =<< peek failedOut
      failWith (fromMaybe "nn_local_group_sid" call) code
    traverse readSid =<< maybePeek pure =<< peek sidOut
  where
    readSid sid = (`finally` localFree sid) $ do
      text <- T.pack <$> peekCWString sid
      maybe (ioError (userError ("the group " <> name <> " has a SID that is not one: " <> show text))) pure (sidFromText text)

-- | The name of the build accounts' local group this SID is, where it is
-- one of them.
groupNamed :: Sid -> IO (Maybe String)
groupNamed sid = listToMaybe <$> filterM (fmap (== Just sid) . localGroupSid) buildGroupNames

-- | How many times 'createTrustedFile' tries to create a file while
-- another process holds it open without sharing it, as a scanner reading
-- a new file briefly does, and the microseconds it waits between tries.
createSharingAttempts, createSharingDelayMicros :: Int
createSharingAttempts = 20
createSharingDelayMicros = 100000

-- | Give a file 'createTrustedFile' found already there the DACL it
-- would have been created with, when one of the accounts trusted with
-- the store owns it and its DACL is another.  Only the DACL is written,
-- so the owner stays the account that made the file.  A file another
-- account owns is left as it is: in a store with build accounts, a
-- path's lock file a build account created.
narrowTrustedFile :: Sid -> FilePath -> IO ()
narrowTrustedFile service path = do
  security <- (>>= parseSecurityDescriptor) <$> entrySecurity path
  case security of
    Just (DirSecurity (Just owner) dacl)
      | owner `elem` trustedSids service && dacl /= Just (trustedFileEntries service) ->
          withSddlDescriptor (trustedFileSddl service) (`setEntrySecurity` path)
    _ -> pure ()

-- | Run an action given the security descriptor the SDDL describes,
-- released after it.
withSddlDescriptor :: Text -> (Ptr () -> IO a) -> IO a
withSddlDescriptor sddl inner =
  withCWString (T.unpack sddl) $ \cSddl ->
    alloca $ \descriptorOut -> do
      failUnlessSuccess "ConvertStringSecurityDescriptorToSecurityDescriptorW" (c_nn_descriptor_from_sddl cSddl descriptorOut)
      bracket (peek descriptorOut) (void . localFree) inner

-- | Run an action given the security descriptors the SDDLs describe, in
-- order, all released after it.  Every descriptor is made before the action
-- runs, so a failure to make one is a failure before the action has done
-- anything.
withSddlDescriptors :: [Text] -> ([Ptr ()] -> IO a) -> IO a
withSddlDescriptors [] inner = inner []
withSddlDescriptors (sddl : rest) inner =
  withSddlDescriptor sddl $ \descriptor -> withSddlDescriptors rest (inner . (descriptor :))

-- | Give the node at the path itself, a link not followed, the protected
-- DACL of the security descriptor given, and its owner when it names
-- one.  A failure names the call that failed and the path.
setEntrySecurity :: Ptr () -> FilePath -> IO ()
setEntrySecurity descriptor path =
  modifyIOError (`ioeSetFileName` path) $ do
    target <- win32FilePath path
    withCWString target $ \cTarget -> alloca $ \failedOut -> do
      code <- c_nn_entry_set_owner_dacl cTarget descriptor failedOut
      when (code /= 0) $ do
        call <- maybePeek peekCString =<< peek failedOut
        failWith (fromMaybe "nn_entry_set_owner_dacl" call) code

-- | Create the directory at the path with the protected DACL and owner
-- the SDDL describes, in the one call that makes it, so that it never
-- exists with the list its parent would pass down.  A failure names the
-- path, and one for a name anything already has is an
-- 'System.IO.Error.isAlreadyExistsError' exception.
createDirectorySddl :: FilePath -> Text -> IO ()
createDirectorySddl path sddl =
  modifyIOError (`ioeSetFileName` path) $ do
    target <- win32FilePath path
    withCWString target $ \cTarget ->
      withCWString (T.unpack sddl) $ \cSddl ->
        failUnlessSuccess "CreateDirectory" (c_nn_dir_create_sddl cTarget cSddl)

-- | The first directory on the way to a store that exists and cannot be
-- trusted with it for the accounts given, given the store's state
-- directory, the store's directory it is on the way to and why, or
-- 'Nothing' when every directory that exists can ('checkStateDirectory'
-- refuses a store for the first).
distrustedStateDirectory :: StoreAccounts -> FilePath -> IO (Maybe (FilePath, FilePath, Distrust))
distrustedStateDirectory accounts stateDir = do
  full <- getFullPathName stateDir
  fmap (\(dir, reason) -> (dir, takeDirectory full, reason)) <$> distrustedDirectories accounts (stateDirectories full)

-- | The first of the directories, in order, that exists and cannot be
-- trusted with a store kept by the accounts given, itself or for the volume
-- mounted in it, and why.
distrustedDirectories :: StoreAccounts -> [(FilePath, DirAccess)] -> IO (Maybe (FilePath, Distrust))
distrustedDirectories accounts = firstJust distrusted
  where
    distrusted (dir, access) = do
      own <- (>>= descriptorDistrust accounts access) <$> entrySecurity dir
      fmap ((,) dir) <$> maybe (volumeDistrust accounts access dir) (pure . Just) own

-- | Why the root of the volume mounted in a directory on the way to a store
-- cannot be trusted as the directory itself must be, or 'Nothing' where it
-- can or no volume is mounted there: what is below the directory is in the
-- volume, whose root has a security descriptor of its own.
volumeDistrust :: StoreAccounts -> DirAccess -> FilePath -> IO (Maybe Distrust)
volumeDistrust accounts access dir = mountedVolumeAt dir >>= maybe (pure Nothing) rootDistrust
  where
    rootDistrust volume = fmap (VolumeDistrust volume) . (>>= descriptorDistrust accounts access) <$> entrySecurity volume

-- | The first answer that is not 'Nothing' of an action over a list's
-- elements in order, which runs no action after it.
firstJust :: (a -> IO (Maybe b)) -> [a] -> IO (Maybe b)
firstJust _ [] = pure Nothing
firstJust step (item : rest) = step item >>= maybe (firstJust step rest) (pure . Just)

-- | Whether the directory's access control list grants this process's
-- token listing it and adding files and subdirectories to it, which is
-- what a store's state directory is used for.  The rights are checked
-- against the list and the directory is not opened for them, since an
-- open made for backup intent passes whatever the list says for a token
-- whose backup or restore privilege is enabled, as an administrator's
-- session started over SSH has, and a write does not.  A directory that
-- does not exist, or whose list cannot be read, is a failure.
directoryChangeable :: FilePath -> IO Bool
directoryChangeable dir = do
  target <- win32FilePath dir
  withCWString target $ \cTarget ->
    alloca $ \grantedOut -> alloca $ \failedOut -> do
      code <- c_nn_dir_access cTarget (fileListDirectory .|. fromIntegral (fileAddFile .|. fileAddSubdirectory)) grantedOut failedOut
      case code of
        0 -> (/= 0) <$> peek grantedOut
        _ -> do
          call <- maybePeek peekCString =<< peek failedOut
          failWith (fromMaybe "nn_dir_access" call) code

-- | @FILE_LIST_DIRECTORY@ (winnt.h), the right a directory is opened for
-- to list it.
fileListDirectory :: CULong
fileListDirectory = 0x1

-- | Check a directory on the way to a store, given the machine's
-- accounts and the store's directory, where it exists, with the root of a
-- volume mounted in it, and create it with its access where it does not
-- ('createStateDirectory').
prepareDirectory :: StoreAccounts -> FilePath -> (FilePath, DirAccess) -> IO ()
prepareDirectory accounts store (dir, access) =
  entrySecurity dir >>= maybe (createDirectoryWith access dir `catchIOError` raced) keep
  where
    raced err
      | isAlreadyExistsError err = entrySecurity dir >>= maybe (ioError err) keep
      | otherwise = ioError err
    keep descriptor = do
      refuseUntrusted accounts access store dir descriptor
      present <- doesDirectoryExist dir
      unless present (ioError (mkIOError alreadyExistsErrorType "createDirectory" Nothing (Just dir)))
      volumeDistrust accounts access dir >>= traverse_ (distrustRefusal accounts dir store >=> ioError . userError)

-- | Refuse the store whose directory is given, for the machine's
-- accounts, when the directory on the way to it whose access and
-- security descriptor are given cannot be trusted with it.
refuseUntrusted :: StoreAccounts -> DirAccess -> FilePath -> FilePath -> ByteString -> IO ()
refuseUntrusted accounts access store dir descriptor =
  for_ (descriptorDistrust accounts access descriptor) (\reason -> distrustRefusal accounts dir store reason >>= ioError . userError)

-- | The refusal of a store for a directory on the way to it that cannot be
-- trusted with it, as 'distrustMessage' words it, except where the
-- directory grants the build accounts' group rights to change it in a
-- store that has no build accounts: the group's entry is the cause, and
-- the message names it and the command that removes it
-- ('buildersGrantMessage').  Where the group cannot be looked up, the
-- general message is the answer: the refusal stands whatever is said of it.
distrustRefusal :: StoreAccounts -> FilePath -> FilePath -> Distrust -> IO String
distrustRefusal accounts dir store reason = case reason of
  WritableBy sid | null (saBuilders accounts) -> do
    named <- try (groupNamed sid)
    pure $ case named :: Either IOException (Maybe String) of
      Right (Just group) -> buildersGrantMessage group dir store sid
      _ -> distrustMessage dir store reason
  _ -> pure (distrustMessage dir store reason)

-- | The security descriptor of the entry at the path itself, a link read
-- as itself and not followed, holding its owner and DACL, or 'Nothing'
-- when nothing has the name.  A failure names the call that failed and
-- the path.
entrySecurity :: FilePath -> IO (Maybe ByteString)
entrySecurity path =
  modifyIOError (`ioeSetFileName` path) $ do
    target <- win32FilePath path
    withCWString target $ \cTarget ->
      alloca $ \descriptorOut -> alloca $ \lengthOut -> alloca $ \failedOut -> do
        code <- c_nn_entry_security cTarget descriptorOut lengthOut failedOut
        case code of
          0 -> bracket (peek descriptorOut) (void . localFree) $ \descriptor -> do
            size <- peek lengthOut
            Just <$> BS.packCStringLen (castPtr descriptor, fromIntegral size)
          _
            | code `elem` [errorFileNotFound, errorPathNotFound] -> pure Nothing
            | otherwise -> do
                call <- maybePeek peekCString =<< peek failedOut
                failWith (fromMaybe "nn_entry_security" call) code
#endif

-- | The user this process runs as, its token's user.  A failure names
-- the call that failed, which the shim reports beside its error.
tokenUserSid :: IO Sid
#if defined(mingw32_HOST_OS)
tokenUserSid =
  alloca $ \sidOut -> alloca $ \failedOut -> do
    code <- c_nn_token_user_sid sidOut failedOut
    when (code /= 0) $ do
      call <- maybePeek peekCString =<< peek failedOut
      failWith (fromMaybe "nn_token_user_sid" call) code
    bracket (peek sidOut) (void . localFree) $ \sid -> do
      text <- T.pack <$> peekCWString sid
      maybe (ioError (userError ("the process token's user SID is not a SID: " <> show text))) pure (sidFromText text)
#else
tokenUserSid = ioError (userError "only Windows has process tokens")
#endif

-- ---------------------------------------------------------------------------
-- A directory already there
-- ---------------------------------------------------------------------------

-- | The directories down to a store's directory, given its full path on
-- Windows, outermost first, each with the access it is created with
-- where it is missing: the store's directory with 'StoreAccess', and
-- each parent of it with 'RootAccess'.  The volume root, the drive
-- 'System.FilePath.Windows.splitDrive' gives, is never among them (the
-- module header says why), so a store at a drive root has none.  It
-- follows Windows' path rules on every platform.
storeDirectories :: FilePath -> [(FilePath, DirAccess)]
storeDirectories storeDir = reverse (zip (reverse below) (StoreAccess : repeat RootAccess))
  where
    (root, rest) = Windows.splitDrive storeDir
    below = map (root Windows.</>) (scanl1 (Windows.</>) (Windows.splitDirectories rest))

-- | The directories 'storeDirectories' gives for the store directory a
-- state directory is in, given the state directory's full path on
-- Windows, then the state directory itself, with 'StateAccess'.
stateDirectories :: FilePath -> [(FilePath, DirAccess)]
stateDirectories stateDir = storeDirectories (Windows.takeDirectory stateDir) <> [(stateDir, StateAccess)]

-- | The owner and DACL of a directory, as its security descriptor holds
-- them.
data DirSecurity = DirSecurity
  { -- | The owner, 'Nothing' when the descriptor names none.
    dsOwner :: !(Maybe Sid),
    -- | The DACL's entries in order, 'Nothing' when there is no DACL or
    -- a null one, either of which lets every account do anything.
    dsDacl :: !(Maybe [AclEntry])
  }
  deriving (Eq, Show)

-- | An entry of a DACL, by what it grants.
data AclEntry
  = -- | A plain allow entry (@ACCESS_ALLOWED_ACE_TYPE@) of any inheritance,
    -- an inherit-only entry among them: its flags, the inheritance ones
    -- among them, the rights it grants and the account it grants them to.
    AllowEntry !Word8 !Word32 !Sid
  | -- | An allow entry of another type: a compound, object or callback
    -- entry, which grants its rights to its account only where its type's
    -- further conditions hold, and which nova-nix does not read beyond the
    -- accounts and the rights.  Its type, then what 'AllowEntry' holds,
    -- then the second account a compound entry names, its client, which no
    -- other type has.
    SpecialAllowEntry !Word8 !Word8 !Word32 !Sid !(Maybe Sid)
  | -- | A deny, audit or alarm entry of any kind, which grants nothing: its
    -- flags, and the account it names.
    OtherEntry !Word8 !Sid
  | -- | An entry of any other type, given: one winnt.h numbers after the
    -- callback types, such as a mandatory label, which belongs in a
    -- SACL, or one it does not define.  Its type, then its flags, which
    -- every entry's header holds whatever its layout.
    UnknownEntry !Word8 !Word8
  deriving (Eq, Ord, Show)

-- | Whether an entry may name the account with this SID: an entry of any
-- type that names it, an inherit-only entry and a deny entry among them, a
-- compound entry by either of its two accounts, or an entry of a type
-- nova-nix cannot read, whose account is not known.
entryMayName :: Sid -> AclEntry -> Bool
entryMayName account entry = case entry of
  AllowEntry _ _ sid -> sid == account
  SpecialAllowEntry _ _ _ sid client -> account `elem` (sid : maybeToList client)
  OtherEntry _ sid -> sid == account
  UnknownEntry _ _ -> True

-- | Whether an entry was inherited from the node's parent, which is the
-- entry's own flag (@INHERITED_ACE@, 'inheritedAce'), whatever the entry's
-- type: an inherited entry is removed from the directory it is set on, and
-- not from the node, and from the node by resetting its list where no
-- directory sets it any more.
entryInherited :: AclEntry -> Bool
entryInherited entry = case entry of
  AllowEntry flags _ _ -> flags .&. inheritedAce /= 0
  SpecialAllowEntry _ flags _ _ _ -> flags .&. inheritedAce /= 0
  OtherEntry flags _ -> flags .&. inheritedAce /= 0
  UnknownEntry _ flags -> flags .&. inheritedAce /= 0

-- | Why a directory on the way to a store, or the service's executable
-- and the directories on the way to it, cannot be trusted.
data Distrust
  = -- | Its owner, 'Nothing' for none, is not the user, SYSTEM or
    -- Administrators (for an executable, not SYSTEM, Administrators or
    -- TrustedInstaller).
    OwnedBy !(Maybe Sid)
  | -- | It has no DACL, or a null one.
    NoDacl
  | -- | Its DACL holds an 'UnknownEntry'.
    UnreadableEntry
  | -- | An allow entry grants this account, not the user, SYSTEM or
    -- Administrators, a right that changes the directory.
    WritableBy !Sid
  | -- | Its security descriptor does not parse
    -- ('parseSecurityDescriptor').
    UnreadableDescriptor
  | -- | A volume is mounted in it, whose root, given by the volume's own
    -- name, cannot be trusted, and why.
    VolumeDistrust !FilePath !Distrust
  | -- | An allow entry grants this account, which is none of the service's
    -- executable's owners, these rights that change it ('binaryDistrust').
    ChangeableBy !Sid !Word32
  | -- | An executable, or a directory on the way to it, that no entry grants
    -- reading and running to the service itself, Users, Everyone,
    -- Authenticated Users or SERVICE ('binaryDistrust').
    NotOpenToService
  | -- | The owner of a node of the system configuration is none of the
    -- accounts that may own it, and Windows could not say whether it is a
    -- member of Administrators, which would make it one: the account and
    -- what failed.
    OwnerUnverified !Sid !String
  | -- | An allow entry of a node of the system configuration grants this
    -- account these rights that change it, it is none of the accounts that
    -- may hold them, and Windows could not say whether it is a member of
    -- Administrators, which would make it one: the account, the rights and
    -- what failed.
    GranteeUnverified !Sid !Word32 !String
  | -- | A node a build slot made, whose owner is the slot's account, has no
    -- entry for @OWNER RIGHTS@ that applies to it and grants read control
    -- alone, so its owner holds the right to rewrite its access list
    -- ('slotOutputDistrust').
    OwnerNotLimited
  | -- | The DACL of a node is not protected, or is not the list a
    -- registered path's node of its kind is given ('canonicalNodeDistrust').
    NotValidPathList
  deriving (Eq, Show)

-- | Why a directory with the owner and DACL given, of the access given,
-- cannot be trusted with a store for the accounts given, or 'Nothing'
-- when it can: install-nova-nix's rule, which the module header gives,
-- with the service in the user's place.  One grant to another account
-- is trusted, on the store's directory alone: the build accounts'
-- group's, and the capability's of the containers builds run in
-- ('storeCapability'), to create entries in it and nothing more, applying
-- to the directory itself and passed to nothing it holds, as 'accessSddl'
-- writes it.  Of the entries that fail the rule, the first is named.
securityDistrust :: StoreAccounts -> DirAccess -> DirSecurity -> Maybe Distrust
securityDistrust accounts access (DirSecurity owner dacl)
  | not (maybe False trusted owner) = Just (OwnedBy owner)
  | otherwise = maybe (Just NoDacl) (listToMaybe . mapMaybe (entryDistrust trusted buildersCreating)) dacl
  where
    trusted sid = sid `elem` [saService accounts, localSystemSid, administratorsSid]
    buildersCreating flags rights sid =
      access == StoreAccess
        && (sid `elem` saBuilders accounts || (sid == storeCapability && not (null (saBuilders accounts))))
        && rights .&. complement createOnly == 0
        && flags .&. passingDown == 0

-- | Why a node of the output of a build that ran as the slot given cannot
-- be taken as the build's own, or 'Nothing' when it can: the slot's
-- account owns it, and its DACL grants a right that changes it (writing,
-- appending, deleting, changing its DACL or its owner, in an entry that
-- applies to it or that it passes down) to no account but the build's
-- logon session, its container where it ran in one, the service, SYSTEM
-- and Administrators.  The slot's
-- account is not among them: a process of the account that is not of the
-- build holds none of the others, and an entry that grants it a right
-- would let it change what the build made after the build ended.  A node
-- another account owns may be a link to a file the build had no business
-- changing, and one another account can write may have been changed after
-- the build ended.  Of the entries that fail the rule, the first is
-- named.
--
-- @CREATOR OWNER@ is never another account's: it is a placeholder the
-- system replaces with the creator's SID in what a directory passes down,
-- and grants nothing on the node that holds it.  @OWNER RIGHTS@ stands for
-- the node's owner, which is the slot's account here, so an entry for it
-- that grants a right that changes the node grants it to the slot's
-- account and is refused as that entry is.  A node's owner holds the right
-- to read and to rewrite its access list whatever the list grants, unless
-- an entry for @OWNER RIGHTS@ that applies to the node, not one that is
-- inherit-only, takes the place of those rights: so a node with none that
-- grants read control alone, as the one the token's default DACL gives, is
-- refused ('OwnerNotLimited') where nothing else is wrong with it.  The
-- node's mandatory label is no part of what is read, so a label a build of
-- Low integrity left on it does not count.
slotOutputDistrust :: StoreAccounts -> SlotIdentity -> DirSecurity -> Maybe Distrust
slotOutputDistrust accounts slot (DirSecurity owner dacl)
  | owner /= Just (siAccount slot) = Just (OwnedBy owner)
  | otherwise = case dacl of
      Nothing -> Just NoDacl
      Just entries
        | Just refused <- listToMaybe (mapMaybe (entryDistrust trusted (\_ _ _ -> False)) entries) -> Just refused
        | any limitsOwner entries -> Nothing
        | otherwise -> Just OwnerNotLimited
  where
    trusted sid = sid `elem` ([siLogon slot, saService accounts, localSystemSid, administratorsSid, creatorOwnerSid] <> maybeToList (siContainer slot))
    limitsOwner entry = case entry of
      AllowEntry flags rights sid -> sid == ownerRightsSid && flags .&. inheritOnlyAce == 0 && rights == readControl
      _ -> False

-- | Why a node that 'Nix.Store.Metadata.canonicalizeOutput' made canonical
-- is not as it left it, given the node's kind and its security descriptor
-- as bytes, or 'Nothing' when it is: the service owns it, and its DACL is
-- protected and holds the entries 'validPathSddl' gives a node of that kind,
-- in that order, and no others.  A build account that held a node open from
-- the build can still change it where it was granted the right to, so a
-- node that was made canonical is read again before anything is taken from
-- it, and a node made or changed since fails here.
canonicalNodeDistrust :: StoreAccounts -> ValidNode -> ByteString -> Maybe Distrust
canonicalNodeDistrust accounts node descriptor = case parseSecurityDescriptor descriptor of
  Nothing -> Just UnreadableDescriptor
  Just security -> canonicalDistrust accounts node (daclProtected descriptor) security

-- | 'canonicalNodeDistrust' of the owner and DACL a descriptor holds, given
-- whether its DACL is protected ('daclProtected').
canonicalDistrust :: StoreAccounts -> ValidNode -> Bool -> DirSecurity -> Maybe Distrust
canonicalDistrust accounts node protected (DirSecurity owner dacl)
  | owner /= Just (saService accounts) = Just (OwnedBy owner)
  | not protected || dacl /= Just (map grantEntry (validPathGrants accounts node)) = Just NotValidPathList
  | otherwise = Nothing

-- | Whether a node is another name of a file that
-- 'Nix.Store.Metadata.canonicalizeOutput' made canonical, given the
-- identities of the files it made so, the node's own identity, and what
-- 'canonicalNodeDistrust' finds wrong with the node: it has one of those
-- identities, and its owner and DACL are as they were left.  The identity
-- alone is not enough, since a file system may give that of a file deleted
-- meanwhile to a new one.
namesCanonicalFile :: (Ord identity) => Set identity -> identity -> Maybe Distrust -> Bool
namesCanonicalFile canonical identity distrust = Set.member identity canonical && isNothing distrust

-- | Why a node of a tree at a store path that no registration vouches for
-- cannot be taken as the service's own, or 'Nothing' when it can: the
-- service, SYSTEM or Administrators own it, and its DACL grants a right
-- that changes it to no account but those.  A build slot can make a node
-- there under any DACL it likes, or link one it may not change into the
-- tree, and a node that holds up here is one no slot has a hand in.
ownedNodeDistrust :: StoreAccounts -> DirSecurity -> Maybe Distrust
ownedNodeDistrust accounts = securityDistrust accounts StateAccess

-- | Why an entry of a DACL cannot be trusted, given which accounts may
-- change the node and which grants to others are let through nevertheless,
-- by the entry's flags, rights and account: an entry that cannot be read,
-- or an allow entry that grants another account a right that changes it.
entryDistrust :: (Sid -> Bool) -> (Word8 -> Word32 -> Sid -> Bool) -> AclEntry -> Maybe Distrust
entryDistrust trusted letThrough entry = case entry of
  AllowEntry flags rights sid -> allowDistrust flags rights sid
  SpecialAllowEntry _ flags rights sid _ -> allowDistrust flags rights sid
  OtherEntry _ _ -> Nothing
  UnknownEntry _ _ -> Just UnreadableEntry
  where
    allowDistrust flags rights sid
      | rights .&. changeRights == 0 || trusted sid || letThrough flags rights sid = Nothing
      | otherwise = Just (WritableBy sid)

-- | 'securityDistrust' of a security descriptor given as bytes, or
-- 'UnreadableDescriptor' when they are not one.
descriptorDistrust :: StoreAccounts -> DirAccess -> ByteString -> Maybe Distrust
descriptorDistrust accounts access = maybe (Just UnreadableDescriptor) (securityDistrust accounts access) . parseSecurityDescriptor

-- | @OBJECT_INHERIT_ACE@, @CONTAINER_INHERIT_ACE@ and @INHERIT_ONLY_ACE@
-- (winnt.h), the flags of an entry that passes to what a directory holds.
passingDown :: Word8
passingDown = 0x1 .|. 0x2 .|. 0x8

-- | The refusal of a store, given its directory second, for a directory
-- on the way to it, given first, that cannot be trusted with it, in
-- install-nova-nix's words where it has them.  A directory that the service
-- ('novaNixServiceSid') owns or may change is the service's store, or on the
-- way to it, and is never to be moved aside: the message says how to use the
-- store and how to take it back.
distrustMessage :: FilePath -> FilePath -> Distrust -> String
distrustMessage dir store reason
  | keptByService reason =
      dir <> " is kept by the nova-nix service, so the store in " <> store <> " is not opened directly; use it through the service, with --store daemon, or take it back as an administrator with: nova-nix daemon uninstall --store \"" <> store <> "\""
  | otherwise =
      dir <> " " <> distrustWhy "you, SYSTEM or Administrators" reason <> ", so the store in " <> store <> " cannot be trusted; " <> advice
  where
    keptByService distrust = case distrust of
      OwnedBy owner -> owner == Just novaNixServiceSid
      WritableBy grantee -> grantee == novaNixServiceSid
      VolumeDistrust _ root -> keptByService root
      _ -> False
    -- A volume's root cannot be moved aside.
    advice = case reason of
      VolumeDistrust _ _ -> "let no account but you, SYSTEM and Administrators own or change the volume's root"
      _ -> "move " <> dir <> " aside and let nova-nix or install-nova-nix create it"

-- | The refusal of a single-user store whose directory carries a build
-- accounts' group's entry, as the directory of a store the service keeps
-- does, given the group's name, the directory, the store's directory and
-- the group's SID.  The entry is the one thing wrong with it, so the
-- message names it and the command that removes it, and the directory is
-- not moved aside.
buildersGrantMessage :: String -> FilePath -> FilePath -> Sid -> String
buildersGrantMessage name dir store group =
  dir <> " grants the group " <> name <> " (" <> sid <> ") rights to change it, which a store kept by one user does not take, so the store in " <> store <> " cannot be trusted; remove the entry and leave the rest as it is: icacls \"" <> dir <> "\" /remove:g *" <> sid
  where
    sid = T.unpack (sidText group)

-- | What a store's directory lacks of what 'accessSddl' gives the directory
-- of a store that has build accounts, which is what slots are taken for.
data StoreLacks
  = -- | No allow entry that applies to the directory itself and not to what
    -- it holds gives the build accounts' group the right to add files and
    -- subdirectories, so a build cannot create its output there.
    LacksCreateGrant
  | -- | No such entry gives the capability of the containers builds run in
    -- ('storeCapability') that right, so a build in a container cannot
    -- create its output there.
    LacksContainerGrant
  | -- | The directory does not have the Low mandatory label, so a build of
    -- Low integrity cannot create entries in it, whatever its access list
    -- says.
    LacksLowLabel
  deriving (Eq, Show)

-- | What the directory of a store lacks for builds as slots, given the SID
-- of the build accounts' group, the directory's security descriptor and
-- whether it has the Low mandatory label: nothing when it was handed to
-- the service as 'accessSddl' writes it.
storeLacks :: Sid -> DirSecurity -> Bool -> [StoreLacks]
storeLacks group (DirSecurity _ dacl) labelledLow =
  [LacksCreateGrant | not (grants group)] <> [LacksContainerGrant | not (grants storeCapability)] <> [LacksLowLabel | not labelledLow]
  where
    grants grantee = maybe False (any (creates grantee)) dacl
    creates grantee entry = case entry of
      AllowEntry flags rights sid -> sid == grantee && rights .&. addEntries == addEntries && flags .&. inheritOnlyAce == 0
      _ -> False

-- | @FILE_ADD_FILE@ and @FILE_ADD_SUBDIRECTORY@ (winnt.h): adding a file to
-- a directory and a subdirectory to it, which a build does to create its
-- output.
addEntries :: Word32
addEntries = 0x2 .|. 0x4

-- | Why a build is refused as a slot for a store whose directory, given,
-- lacks what is given.
storeSlotsMessage :: FilePath -> [StoreLacks] -> Text
storeSlotsMessage store lacks =
  "the store in " <> T.pack store <> " was not handed to a service by 'nova-nix daemon install', so it cannot be built in as build accounts: it " <> T.intercalate " and " (map lacking lacks) <> "; a store another account keeps by itself, as one that SYSTEM, LocalService or NetworkService keeps, has none of that"
  where
    lacking LacksCreateGrant = "gives the build accounts' group no right to create files and directories in it"
    lacking LacksContainerGrant = "gives the containers builds run in no right to create files and directories in it"
    lacking LacksLowLabel = "does not have the Low mandatory label that lets a build of Low integrity create entries in it"

-- | What is wrong with a directory or file that 'Distrust' says, to
-- follow its path, given the accounts that may own it, as the phrase that
-- follows "not to".
distrustWhy :: String -> Distrust -> String
distrustWhy trusted reason = case reason of
  OwnedBy owner -> "belongs to " <> maybe "no one" (T.unpack . sidText) owner <> ", not to " <> trusted
  NoDacl -> noDaclNode
  UnreadableEntry -> "carries an access entry of a kind nova-nix cannot read"
  WritableBy sid -> "lets " <> T.unpack (sidText sid) <> " change it"
  UnreadableDescriptor -> unreadableNode
  VolumeDistrust volume why -> "is the folder a volume is mounted in, whose root, " <> volume <> ", " <> distrustWhy trusted why
  ChangeableBy sid rights -> "lets " <> T.unpack (sidText sid) <> " change it, granting " <> intercalate ", " (namedRights changeRightNames rights)
  NotOpenToService -> "is not open for reading and running to the service: no entry grants it to the service itself, Users, Everyone, Authenticated Users or SERVICE"
  OwnerUnverified owner why -> "belongs to " <> T.unpack (sidText owner) <> ", and whether that account is a member of Administrators could not be found out (" <> why <> "), so it is not known to be " <> trusted
  GranteeUnverified sid rights why -> "lets " <> T.unpack (sidText sid) <> " change it, granting " <> intercalate ", " (namedRights changeRightNames rights) <> ", and whether that account is a member of Administrators could not be found out (" <> why <> "), so it is not known to be " <> trusted
  OwnerNotLimited -> "leaves its owner the right to change its access list, as no entry for OWNER RIGHTS that applies to it grants read control alone"
  NotValidPathList -> "has an access list that is not the protected one a registered path's node is given"

-- | The rights that let an account change a directory, install-nova-nix's
-- write rights (winnt.h).  The generic two are among them because an
-- inherit-only entry can hold them in place of the rights they map to
-- once inherited.
changeRights :: Word32
changeRights = foldl' (.|.) 0 (map fst changeRightNames)

-- | The rights of 'changeRights' that replace what a directory holds:
-- deleting an entry of it, deleting it, changing its list and its owner,
-- which a right to everything includes.  Adding an entry to it does not.
replaceRights :: Word32
replaceRights = foldl' (.|.) 0 [fileDeleteChild, deleteRight, writeDac, writeOwner, genericAll]

-- | The rights of 'changeRights', each with its name in winnt.h.
changeRightNames :: [(Word32, String)]
changeRightNames =
  [ (fileAddFile, "FILE_WRITE_DATA"), -- on a directory, adding a file
    (fileAddSubdirectory, "FILE_APPEND_DATA"), -- on a directory, adding a subdirectory
    (fileWriteEa, "FILE_WRITE_EA"),
    (fileDeleteChild, "FILE_DELETE_CHILD"),
    (fileWriteAttributes, "FILE_WRITE_ATTRIBUTES"),
    (deleteRight, "DELETE"),
    (writeDac, "WRITE_DAC"),
    (writeOwner, "WRITE_OWNER"),
    (genericAll, "GENERIC_ALL"),
    (genericWrite, "GENERIC_WRITE")
  ]

-- | @FILE_WRITE_EA@, @FILE_DELETE_CHILD@, @FILE_WRITE_ATTRIBUTES@ and
-- @DELETE@ (winnt.h).
fileWriteEa, fileDeleteChild, fileWriteAttributes, deleteRight :: Word32
fileWriteEa = 0x10
fileDeleteChild = 0x40
fileWriteAttributes = 0x100
deleteRight = 0x10000

-- | @GENERIC_ALL@ and @GENERIC_WRITE@ (winnt.h).
genericAll, genericWrite :: Word32
genericAll = 0x10000000
genericWrite = 0x40000000

-- | The names, from a table of rights, of those a mask holds.
namedRights :: [(Word32, String)] -> Word32 -> [String]
namedRights table mask = [name | (right, name) <- table, mask .&. right /= 0]

-- | @WRITE_DAC@ and @WRITE_OWNER@ (winnt.h): changing a node's access
-- list and its owner.
writeDac, writeOwner :: Word32
writeDac = 0x40000
writeOwner = 0x80000

-- | The owner and DACL a self-relative security descriptor holds, the
-- form GetSecurityInfo returns one in, or 'Nothing' when the bytes are
-- not one.  The descriptor starts with its revision, its control flags
-- at byte 2, and the offsets of its owner at 4 and its DACL at 16, an
-- offset of 0 for one it does not hold; the DACL is there only when the
-- flags say so, and a DACL that is there at offset 0 is a null one.
-- Every entry of the DACL is read, as Windows keeps it.
parseSecurityDescriptor :: ByteString -> Maybe DirSecurity
parseSecurityDescriptor bytes = do
  revision <- byteAt 0 bytes
  control <- word16At 2 bytes
  ownerOffset <- word32At 4 bytes
  daclOffset <- word32At 16 bytes
  guard (revision == descriptorRevision && control .&. selfRelative /= 0)
  owner <- partAt ownerOffset sidIn
  dacl <- if control .&. daclPresent == 0 then Just Nothing else partAt daclOffset aclEntriesIn
  pure (DirSecurity owner dacl)
  where
    partAt offset parse
      | offset == 0 = Just Nothing
      | otherwise = Just <$> parse (BS.drop (fromIntegral offset) bytes)

-- | The SID the bytes start with: its revision, 1, the count of its
-- subauthorities, its identifier authority in six bytes, the most
-- significant first, then each subauthority in four, the least
-- significant first.  It is written as ConvertSidToStringSidW writes it,
-- so a SID 'sidFromText' does not accept is no SID here either.
sidIn :: ByteString -> Maybe Sid
sidIn bytes = do
  revision <- byteAt 0 bytes
  count <- byteAt 1 bytes
  guard (revision == sidRevision)
  authority <- foldl' (\value byte -> value * 256 + toInteger byte) 0 <$> traverse (`byteAt` bytes) [2 .. sidHeaderSize - 1]
  subauthorities <- traverse (\index -> word32At (sidHeaderSize + 4 * index) bytes) [0 .. fromIntegral count - 1]
  sidFromText (sidRevisionPrefix <> authorityText authority <> foldMap (("-" <>) . T.pack . show) subauthorities)
  where
    authorityText value
      | value < fieldLimit = T.pack (show value)
      | otherwise = "0x" <> T.justifyRight wideAuthorityDigits '0' (T.pack (showHex value ""))

-- | The bytes a security descriptor holds a SID as, the form 'sidIn'
-- reads: its revision, 1, the count of its subauthorities, its identifier
-- authority in six bytes, the most significant first, then each
-- subauthority in four, the least significant first.  A t'Sid' is made
-- only by 'sidFromText' and the constants of this module, whose text is
-- the form this reads.
sidBytes :: Sid -> ByteString
sidBytes (Sid text) = BS.pack (sidRevision : fromIntegral (length subauthorities) : authorityBytes <> concatMap subauthorityToBytes subauthorities)
  where
    (authority, subauthorities) = case T.splitOn "-" (T.drop (T.length sidRevisionPrefix) text) of
      first : rest -> (numberOf first, map numberOf rest)
      [] -> (0, [])
    numberOf field = case T.stripPrefix "0x" field of
      Just digits -> T.foldl' (\value digit -> value * hexBase + digitValue digit) 0 digits
      Nothing -> T.foldl' (\value digit -> value * decimalBase + digitValue digit) 0 field
    digitValue digit = maybe 0 toInteger (elemIndex (toLower digit) hexDigits)
    authorityBytes = [fromIntegral (authority `shiftR` (bitsPerByte * index)) | index <- [authorityByteCount - 1, authorityByteCount - 2 .. 0]]
    subauthorityToBytes value = [fromIntegral (value `shiftR` (bitsPerByte * index)) | index <- [0 .. subauthorityBytes - 1]]
    hexDigits = "0123456789abcdef" :: String
    hexBase = 16
    decimalBase = 10
    authorityByteCount = sidHeaderSize - 2

-- | The entries of the ACL the bytes start with: its header gives its
-- size at byte 2 and its count of entries at 4, and the entries follow
-- it, each led by its type and, at its byte 2, its own size.  An entry
-- that runs past the ACL, or an ACL past the bytes, is not one.
aclEntriesIn :: ByteString -> Maybe [AclEntry]
aclEntriesIn bytes = aclEntryBytes bytes >>= traverse entryIn

-- | The entries of the ACL the bytes start with, each as the bytes it is
-- stored in, in their order ('aclEntriesIn' says what an ACL is).
aclEntryBytes :: ByteString -> Maybe [ByteString]
aclEntryBytes bytes = do
  size <- fromIntegral <$> word16At 2 bytes
  count <- fromIntegral <$> word16At 4 bytes
  guard (size >= aclHeaderSize && BS.length bytes >= size)
  entriesIn count (BS.drop aclHeaderSize (BS.take size bytes))
  where
    entriesIn :: Int -> ByteString -> Maybe [ByteString]
    entriesIn count rest
      | count <= 0 = Just []
      | otherwise = do
          size <- fromIntegral <$> word16At 2 rest
          guard (size >= aceHeaderSize && BS.length rest >= size)
          (BS.take size rest :) <$> entriesIn (count - 1) (BS.drop size rest)

-- | An entry of a DACL, given its bytes: one of a type winnt.h lays out
-- has its access mask after its header and a SID after that, where its
-- layout says.
entryIn :: ByteString -> Maybe AclEntry
entryIn entry = do
  kind <- byteAt 0 entry
  flags <- byteAt 1 entry
  case entryLayout kind of
    Nothing -> Just (UnknownEntry kind flags)
    Just layout -> do
      rights <- word32At aceHeaderSize entry
      sidStart <- sidOffset layout
      sid <- sidIn (BS.drop sidStart entry)
      client <- case layout of
        CompoundLayout -> Just <$> (byteAt (sidStart + 1) entry >>= \count -> sidIn (BS.drop (sidStart + sidHeaderSize + subauthorityBytes * fromIntegral count) entry))
        _ -> Just Nothing
      Just (entryOf kind flags rights sid client)
  where
    entryOf kind flags rights sid client
      | kind == accessAllowedType = AllowEntry flags rights sid
      | kind `elem` allowTypes = SpecialAllowEntry kind flags rights sid client
      | otherwise = OtherEntry flags sid
    sidOffset layout = case layout of
      CommonLayout -> Just 8
      CompoundLayout -> Just 12
      -- The flags, after the mask, say which of the two object type
      -- GUIDs come before the SID.
      ObjectLayout -> do
        flags <- word32At 8 entry
        let present flag = flags .&. flag /= 0
        Just (12 + guidSize * length (filter present [aceObjectTypePresent, aceInheritedObjectTypePresent]))

-- | Where an entry's SID starts, by the structure winnt.h lays its type
-- out as.
data EntryLayout
  = -- | @ACCESS_ALLOWED_ACE@: the SID after the mask.
    CommonLayout
  | -- | @ACCESS_ALLOWED_COMPOUND_ACE@: the SID after the mask, the
    -- compound type and a reserved field.
    CompoundLayout
  | -- | @ACCESS_ALLOWED_OBJECT_ACE@: the SID after the mask, the flags
    -- and the object type GUIDs the flags say are there.
    ObjectLayout

-- | The layout of an entry of the type given, for each type winnt.h
-- defines for a DACL; 'Nothing' for any other.
entryLayout :: Word8 -> Maybe EntryLayout
entryLayout kind
  | kind `elem` commonTypes = Just CommonLayout
  | kind == compoundType = Just CompoundLayout
  | kind `elem` objectTypes = Just ObjectLayout
  | otherwise = Nothing

-- | The entry types winnt.h lays out as @ACCESS_ALLOWED_ACE@: allow,
-- deny, audit and alarm (0 to 3), and their callback forms (9, 10, 13
-- and 14).
commonTypes :: [Word8]
commonTypes = [0x0, 0x1, 0x2, 0x3, 0x9, 0xA, 0xD, 0xE]

-- | @ACCESS_ALLOWED_COMPOUND_ACE_TYPE@ (winnt.h).
compoundType :: Word8
compoundType = 0x4

-- | The object entry types (winnt.h): allow, deny, audit and alarm (5 to
-- 8), and their callback forms (11, 12, 15 and 16).
objectTypes :: [Word8]
objectTypes = [0x5, 0x6, 0x7, 0x8, 0xB, 0xC, 0xF, 0x10]

-- | The allow types among them: @ACCESS_ALLOWED_ACE_TYPE@, the compound
-- type, @ACCESS_ALLOWED_OBJECT_ACE_TYPE@ and the callback forms of the
-- first and the last.
allowTypes :: [Word8]
allowTypes = [accessAllowedType, compoundType, 0x5, 0x9, 0xB]

-- | @ACCESS_ALLOWED_ACE_TYPE@ (winnt.h), the plain allow entry.
accessAllowedType :: Word8
accessAllowedType = 0x0

-- | @SECURITY_DESCRIPTOR_REVISION@ (winnt.h).
descriptorRevision :: Word8
descriptorRevision = 1

-- | Whether a self-relative security descriptor's DACL is protected: set
-- on the node itself and so passing nothing on from the directory above it.
-- A descriptor whose bytes are too short to say is not.
daclProtected :: ByteString -> Bool
daclProtected bytes = maybe False (\control -> control .&. daclProtectedFlag /= 0) (word16At 2 bytes)

-- | @SE_SELF_RELATIVE@, @SE_DACL_PRESENT@ and @SE_DACL_PROTECTED@
-- (winnt.h), the control flags saying the descriptor holds offsets, that
-- it has a DACL, and that the DACL inherits nothing.
selfRelative, daclPresent, daclProtectedFlag :: Word16
selfRelative = 0x8000
daclPresent = 0x4
daclProtectedFlag = 0x1000

-- | @SID_REVISION@ (winnt.h).
sidRevision :: Word8
sidRevision = 1

-- | The bytes of a SID before its subauthorities: its revision, its
-- count and its identifier authority.
sidHeaderSize :: Int
sidHeaderSize = 8

-- | The size of an ACL's header and of an entry's header (winnt.h's
-- @ACL@ and @ACE_HEADER@).
aclHeaderSize, aceHeaderSize :: Int
aclHeaderSize = 8
aceHeaderSize = 4

-- | The size of a GUID, and @ACE_OBJECT_TYPE_PRESENT@ and
-- @ACE_INHERITED_OBJECT_TYPE_PRESENT@ (winnt.h), the flags saying an
-- object entry holds one for its object type and one for its inherited
-- object type.
guidSize :: Int
guidSize = 16

aceObjectTypePresent, aceInheritedObjectTypePresent :: Word32
aceObjectTypePresent = 0x1
aceInheritedObjectTypePresent = 0x2

-- | The byte, and the 16-bit and 32-bit little-endian words, at an
-- offset into the bytes, or 'Nothing' past their end.
byteAt :: Int -> ByteString -> Maybe Word8
byteAt offset bytes = BS.indexMaybe bytes offset

word16At :: Int -> ByteString -> Maybe Word16
word16At offset bytes = do
  low <- byteAt offset bytes
  high <- byteAt (offset + 1) bytes
  Just (fromIntegral low .|. fromIntegral high `shiftL` 8)

word32At :: Int -> ByteString -> Maybe Word32
word32At offset bytes = do
  low <- word16At offset bytes
  high <- word16At (offset + 2) bytes
  Just (fromIntegral low .|. fromIntegral high `shiftL` 16)

-- ---------------------------------------------------------------------------
-- Handing a store to the service
-- ---------------------------------------------------------------------------

-- | Which way a store is handed: from the user nova-nix runs as to the
-- service ('novaNixServiceSid'), or back.
data HandoverDirection
  = -- | The service keeps the store in the user's place.
    ToService
  | -- | The user keeps the store in the service's place, after the builds
    -- have ended as given.
    FromService !EndedBuilds
  deriving (Eq, Show)

-- | What an uninstall ends of the builds, which a hand back of the store is
-- told.
data EndedBuilds = EndedBuilds
  { -- | The groups it deletes, whose entries are taken off every node, so
    -- that no node names a group that is gone.
    endedGroups :: ![DroppedGroup],
    -- | The build accounts it deletes, whose nodes become the user's alone.
    endedAccounts :: ![Sid],
    -- | The name of the directory of build directories in the state
    -- directory, what is below which becomes the user's alone, where there
    -- is one to hand back.
    endedBuildsDirectory :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | A group a hand back of a store takes the entries of off every node: its
-- name, which a refusal says it by, and its SID, which an entry names it by.
data DroppedGroup = DroppedGroup
  { -- | The group's name.
    droppedName :: !String,
    -- | The group's SID.
    droppedSid :: !Sid
  }
  deriving (Eq, Show)

-- | What a handover does with the entry that lets the builds' containers
-- read a path of the store, which grants read and execute to the
-- capability every build's container holds ('storeCapability').
data CapabilityChange
  = -- | Each node of a path in the store that has no such entry is given
    -- it, as a path the service registers has it ('validPathSddl'), so
    -- that a build in a container reads a path registered before the
    -- service kept the store.
    CapabilityGiven
  | -- | The entry is taken off every node, so that a store handed back
    -- carries none.
    CapabilityTakenOff
  deriving (Eq, Show)

-- | The accounts one hand over of a store is between: the ones that
-- keep it, the one that is to, and who owns the nodes the first owned.
data Handover = Handover
  { -- | The accounts that keep the store now: each is replaced.
    hoFrom :: ![Sid],
    -- | The account that is to keep it.
    hoTo :: !Sid,
    -- | The owner of a node one of the first accounts owns: an account the
    -- one that hands the store over may assign.
    hoOwner :: !Sid,
    -- | What has ended of the builds: nothing on a handover to the service.
    hoEnded :: !EndedBuilds,
    -- | What it does with the entry of the builds' containers' capability.
    hoCapability :: !CapabilityChange
  }
  deriving (Eq, Show)

-- | Where a node a handover rewrites stands under the store's root.
data NodePlace
  = -- | In one of the paths of the store, as a directory or as a file or a
    -- link.
    InStorePath !ValidNode
  | -- | Below the directory of build directories ('inBuildsDirectory'), which
    -- only a hand back tells apart.
    LeftByBuild !ValidNode
  | -- | A file or a link below the directory of build directories that has
    -- other names, any of which may be in a path of the store.
    LeftSharedFile
  | -- | Anywhere else: the root, the store's directory, its state
    -- directory and what else that holds.
    OutsideStorePaths
  deriving (Eq, Show)

-- | Whether the node at the path is in one of the paths of the store whose
-- handover has the layout given: an entry of the store's directory whose
-- name is a store path's, or a node under one.  Names compare without
-- regard to case, as Windows compares them.  A handover opens no
-- database, so a path is told by its name, and an entry whose name is a
-- store path's and that is not registered is taken as one: the entry of the
-- containers' capability it is given lets a build's container read only
-- what the build's account may.
inStorePath :: HandoverLayout -> FilePath -> Bool
inStorePath layout path = case componentsBelow (hlStore layout) path of
  Just (entry : _) -> isJust (parseStorePathBaseName (T.pack entry))
  _ -> False

-- | Whether the node at the path is below the directory of the name given in
-- the state directory given, that directory itself not among what is below
-- it.  Names compare as 'inStorePath' compares them.
inBuildsDirectory :: FilePath -> FilePath -> FilePath -> Bool
inBuildsDirectory state name path = maybe False (not . null) (componentsBelow (state Windows.</> name) path)

-- | The names of the path below the directory given, none for the directory
-- itself, or 'Nothing' where the path is not in it.  Names compare without
-- regard to case, as Windows compares them.
componentsBelow :: FilePath -> FilePath -> Maybe [FilePath]
componentsBelow top path = go (Windows.splitDirectories top) (Windows.splitDirectories path)
  where
    go [] rest = Just rest
    go (dir : dirs) (part : parts)
      | map toLower dir == map toLower part = go dirs parts
    go _ _ = Nothing

-- | The hand over a direction is, for the user nova-nix runs as.  To the
-- service, the user's nodes become Administrators', which a token that
-- holds the group enabled for ownership may assign to any node it can
-- change, where the service's SID is one only a process with the restore
-- privilege may assign.  Back, the service's nodes become the user's, who
-- may always assign themselves.  A node another account owns keeps its
-- owner, but for what a build left, which becomes the user's alone
-- ('handoverResult').  Back, the entries of the groups named are dropped as
-- well.  To the service, each node of a path in the store is given the entry
-- of the builds' containers' capability, whether or not the machine has the
-- build accounts' groups yet, since an install makes them; back, that entry is
-- taken off every node.
handoverFor :: HandoverDirection -> Sid -> Handover
handoverFor ToService user = Handover {hoFrom = [user], hoTo = novaNixServiceSid, hoOwner = administratorsSid, hoEnded = EndedBuilds [] [] Nothing, hoCapability = CapabilityGiven}
handoverFor (FromService ended) user = Handover {hoFrom = [novaNixServiceSid], hoTo = user, hoOwner = user, hoEnded = ended, hoCapability = CapabilityTakenOff}

-- | The handover, which also replaces the accounts given, as it does the one
-- it was made for.
alsoFrom :: [Sid] -> Handover -> Handover
alsoFrom others handover = handover {hoFrom = hoFrom handover <> others}

-- | The administrators, besides the user who installs, whom a handover to the
-- service replaces with the service, given the lookup of an account, that
-- user, and the security of the root, the store's directory and the state
-- directory: the accounts an entry of one of those grants a right that changes
-- it.  A hand back leaves the entries of the administrator who ran it on every
-- node, and the service refuses a store that has them, so another
-- administrator can install over that store only where they are replaced too.
-- An account that is no administrator is not among these, and the store is
-- refused for its entry.
administratorsKeeping :: (Monad m) => (Sid -> m Standing) -> Sid -> [DirSecurity] -> m [Sid]
administratorsKeeping ask user securities = filterM (fmap (== AdministratorAccount) . ask) (nubOrd (concatMap changing securities))
  where
    changing security = [sid | entry <- fromMaybe [] (dsDacl security), Just (_, rights, sid) <- [allowOf entry], rights .&. changeRights /= 0, sid `notElem` user : trustedSids novaNixServiceSid]

-- | Why a handover is refused to the account that runs it, or 'Nothing'
-- for one it is made for: SYSTEM, Administrators and the service are
-- accounts a store already trusts and a handover never replaces, so one
-- run as any of them would replace the account it hands the store over
-- from with itself.
handoverUserRefusal :: Sid -> Maybe String
handoverUserRefusal user
  | user `elem` trustedSids novaNixServiceSid = Just ("this runs as " <> T.unpack (sidText user) <> ", an account every store already trusts, whose entries a handover would replace; run it as the user whose store it is")
  | otherwise = Nothing

-- | The entries a DACL of a node at the place given holds once each account
-- that is replaced is the one that replaces it, the entries of the groups
-- that are dropped are gone, and the entry of the builds' containers'
-- capability is given or taken off as the handover says ('CapabilityChange'),
-- in their order, a given entry last, an entry that then repeats an earlier
-- one dropped, and none of them marked inherited, since the DACL they are
-- written in is protected.  'Nothing' when one of them is not a plain allow
-- entry: a deny, audit, alarm, compound, object, callback or unknown entry is
-- not carried over, since its type and conditions are not kept.
handoverEntries :: Handover -> NodePlace -> [AclEntry] -> Maybe [AclEntry]
handoverEntries handover place = fmap (withCapability . nubOrd . map replaced . filter (not . dropped)) . traverse allowed
  where
    allowed entry = case entry of
      AllowEntry flags rights sid -> Just (AllowEntry (flags .&. complement inheritedAce) rights sid)
      _ -> Nothing
    dropped entry = case entry of
      AllowEntry _ _ sid -> sid `elem` map droppedSid (endedGroups (hoEnded handover)) || (hoCapability handover == CapabilityTakenOff && sid == storeCapability)
      _ -> False
    replaced entry = case entry of
      AllowEntry flags rights sid
        | sid `elem` hoFrom handover -> AllowEntry flags rights (hoTo handover)
      _ -> entry
    withCapability entries = entries <> [grantEntry (Grant (validInheritance node) readAndExecute storeCapability) | node <- maybeToList (capabilityGiven handover place entries)]

-- | The kind of node a handover gives the entry of the builds' containers'
-- capability, where it gives one at the place given, with these entries,
-- that entry: a node of a path in the store that has no plain allow entry
-- for it, on a handover that gives it.
capabilityGiven :: Handover -> NodePlace -> [AclEntry] -> Maybe ValidNode
capabilityGiven handover place entries = case (hoCapability handover, place) of
  (CapabilityGiven, InStorePath node) | not (any grantsCapability entries) -> Just node
  _ -> Nothing

-- | Whether a handover takes the entry of the builds' containers'
-- capability off a node with these entries: one that has a plain allow entry
-- for it, on a handover that takes it off.
takesCapability :: Handover -> [AclEntry] -> Bool
takesCapability handover entries = hoCapability handover == CapabilityTakenOff && any grantsCapability entries

-- | Whether an entry is a plain allow entry for the builds' containers'
-- capability.
grantsCapability :: AclEntry -> Bool
grantsCapability entry = case entry of
  AllowEntry _ _ sid -> sid == storeCapability
  _ -> False

-- | The owner and DACL a node at the place given is to have once the
-- accounts are handed over, or 'Nothing' when it names none that is replaced
-- as its owner or in its DACL, no entry of it may name a group that is
-- dropped, and the entry of the builds' containers' capability is neither
-- given to it nor taken off it, so there is nothing to change.  It is the DACL
-- of the node with the account that is to keep the store in place of each that
-- is replaced and without the entries of the groups that are dropped, and its
-- owner only where that is one that is replaced ('hoOwner').  A reason, to
-- follow the node's path, where the node cannot be carried over: it has no
-- DACL, or an entry that 'handoverEntries' does not carry, which is the
-- group's where the entry may name a group that is dropped, since the group is
-- deleted and the entry is not carried to name nothing.
--
-- A node that a build left is never refused and is judged by none of that,
-- since nothing of its list is read: it is to have the owner 'hoOwner' and
-- one entry, full control for 'hoTo', passed down from a directory whose
-- kind its place says and on the node alone otherwise, and there is nothing
-- to change where it has them.  It is a node an account of 'endedAccounts'
-- owns, or one at 'LeftByBuild' or 'LeftSharedFile'.  A file at
-- 'LeftSharedFile' may share its data with a path in use, so it is to have
-- instead the entries a registered path of the store of 'hoTo' has where the
-- store has no build accounts, whoever owns it.
handoverResult :: Handover -> NodePlace -> DirSecurity -> Either String (Maybe DirSecurity)
handoverResult handover place security@(DirSecurity owner dacl)
  | Just inheritance <- leftInheritance handover place owner =
      let grants = case place of
            LeftSharedFile -> validPathGrants (StoreAccounts (hoTo handover) []) ValidLeaf
            _ -> [Grant inheritance fileAllAccess (hoTo handover)]
          left = DirSecurity (Just (hoOwner handover)) (Just (map grantEntry grants))
       in Right (if security == left then Nothing else Just left)
  | not (ownsNode || namesAccount || capabilityChanges) = Right Nothing
  | otherwise = case dacl of
      Nothing -> Left noDaclNode
      Just entries -> case handoverEntries handover place entries of
        Just carried -> Right (Just (DirSecurity newOwner (Just carried)))
        Nothing -> Left (maybe uncarriableNode (groupEntryNode (endedGroups (hoEnded handover))) (listToMaybe (groupEntriesOf handover entries)))
  where
    ownsNode = maybe False (`elem` hoFrom handover) owner
    namesAccount = maybe False (any names) dacl
    capabilityChanges = maybe False (\entries -> isJust (capabilityGiven handover place entries) || takesCapability handover entries) dacl
    names entry = namesFrom entry || namesDropped handover entry
    namesFrom entry = case entry of
      AllowEntry _ _ sid -> sid `elem` hoFrom handover
      SpecialAllowEntry _ _ _ sid client -> any (`elem` hoFrom handover) (sid : maybeToList client)
      _ -> False
    newOwner
      | ownsNode = Just (hoOwner handover)
      | otherwise = owner

-- | How the entry of a node a build left is passed on, given its place and
-- owner, or 'Nothing' for a node no build left: one below the directory of
-- build directories, or one that an account that is deleted owns, which
-- passes nothing on outside the paths of the store, where its kind is not
-- known.
leftInheritance :: Handover -> NodePlace -> Maybe Sid -> Maybe Inheritance
leftInheritance handover place owner = case place of
  LeftByBuild node -> Just (validInheritance node)
  LeftSharedFile -> Just ItselfAlone
  InStorePath node | accountOwns -> Just (validInheritance node)
  OutsideStorePaths | accountOwns -> Just ItselfAlone
  _ -> Nothing
  where
    accountOwns = any (`elem` endedAccounts (hoEnded handover)) owner

-- | The security descriptor, in SDDL, written for the result given of a node
-- at the place given, whose owner and DACL were the first: 'resultSddl', and
-- for a node a build left no mandatory label, since with one, a process of
-- Low integrity that runs as the user could still write there.
writtenSddl :: Handover -> NodePlace -> DirSecurity -> DirSecurity -> Either String Text
writtenSddl handover place security result = (<> label) <$> resultSddl security result
  where
    label = maybe "" (const noLabel) (leftInheritance handover place (dsOwner security))

-- | Whether an entry may name a group the handover drops.
namesDropped :: Handover -> AclEntry -> Bool
namesDropped handover entry = any ((`entryMayName` entry) . droppedSid) (endedGroups (hoEnded handover))

-- | The entries that are no plain allow entry and may name a group the
-- handover drops, which no handover carries, in their order.
groupEntriesOf :: Handover -> [AclEntry] -> [AclEntry]
groupEntriesOf handover = filter (\entry -> namesDropped handover entry && not (isPlainAllow entry))
  where
    isPlainAllow entry = case entry of
      AllowEntry {} -> True
      _ -> False

-- | The security descriptor, in SDDL, a node at the place given is to have
-- once the accounts are handed over ('handoverResult'), or 'Nothing' when
-- there is nothing to change: its DACL, protected, and its owner only where
-- that changes, and for a node a build left no mandatory label.  A reason, to
-- follow the node's path, where the node cannot be carried over.
handoverSddl :: Handover -> NodePlace -> DirSecurity -> Either String (Maybe Text)
handoverSddl handover place security = handoverResult handover place security >>= traverse (writtenSddl handover place security)

-- | What a handover leaves on the store's root: what 'handoverResult' says
-- of any node and, where no entry of the root lets Users list it, the entry
-- 'RootAccess' grants them, as the root an install makes has it from its
-- first moment.  Without it the programs of a build cannot resolve a path
-- below the root.
-- A root that has to be rewritten for it and holds an entry that is no plain
-- allow entry is refused, as any node the handover would have to rewrite is.
-- It is the result for the root of a handover to the service alone: a hand
-- back leaves the entry where it is, as it leaves every entry that names
-- neither account.
rootHandoverResult :: Handover -> DirSecurity -> Either String (Maybe DirSecurity)
rootHandoverResult handover security = do
  swapped <- handoverResult handover OutsideStorePaths security
  let carried = fromMaybe security swapped
  case dsDacl carried of
    Just entries
      | not (listsDirectory entries) -> do
          kept <- maybe (Left uncarriableNode) Right (handoverEntries handover OutsideStorePaths entries)
          Right (Just carried {dsDacl = Just (kept <> [grantEntry rootListing])})
    _ -> Right swapped

-- | 'handoverSddl' for the store's root, which 'rootHandoverResult' leaves
-- as it says.
rootHandoverSddl :: Handover -> DirSecurity -> Either String (Maybe Text)
rootHandoverSddl handover security = rootHandoverResult handover security >>= traverse (resultSddl security)

-- | What a running service lacks where Users cannot list the root of its
-- store, given the store's directory and what 'storeRootListing' found, or
-- 'Nothing' where they can.  A service whose install gave the root no entry
-- for Users has such a root, and @nova-nix daemon install@ gives it the
-- entry.
rootListingGap :: FilePath -> RootListing -> Maybe Text
rootListingGap store listing = case (listing, handoverLayout store) of
  (UsersListRoot, _) -> Nothing
  (UsersCannotListRoot, root) -> Just ("Users cannot list " <> T.pack (maybe store hlRoot root) <> ", the root of the store " <> T.pack store <> ", so the programs of a build cannot resolve a path below it; run nova-nix daemon install again, which gives Users read and execute on it")

-- | Whether an access list lets Users list the directory it is on: an allow
-- entry for Users that grants read and execute and applies to the directory
-- itself, which an entry that is only inherited by what it holds does not,
-- and no deny entry for Users that applies to it.
listsDirectory :: [AclEntry] -> Bool
listsDirectory = listsFor [usersSid]

-- | Whether an access list lets the accounts that hold the groups list the
-- directory it is on: an allow entry for one of the groups that grants read
-- and execute and applies to the directory itself, and no deny entry that
-- applies to it and names one of them.  A deny entry is read as denying
-- listing whatever rights it names, since the entry keeps none, so that a
-- directory is never taken as listable on the strength of an allow entry
-- that a deny entry of the same account may override.
listsFor :: [Sid] -> [AclEntry] -> Bool
listsFor groups entries = any allowsListing entries && not (any deniesListing entries)
  where
    allowsListing entry = case entry of
      AllowEntry flags rights sid -> sid `elem` groups && rights .&. readAndExecute == readAndExecute && flags .&. inheritOnlyAce == 0
      _ -> False
    deniesListing entry = case entry of
      OtherEntry flags sid -> sid `elem` groups && flags .&. inheritOnlyAce == 0
      _ -> False

-- | The groups the token of every build account holds: Everyone,
-- Authenticated Users and Users.  A directory that lets one of them list it
-- can be listed by a build's programs.
buildAccountGroups :: [Sid]
buildAccountGroups = [everyoneSid, authenticatedUsersSid, usersSid]

-- | Whether the build accounts can list a directory whose security is given:
-- one with no access list lets every account, and one with a list does where
-- an entry lets one of 'buildAccountGroups' list it.
listableByBuildAccounts :: DirSecurity -> Bool
listableByBuildAccounts security = maybe True (listsFor buildAccountGroups) (dsDacl security)

-- | The first of the directories, each given with its security, that the
-- build accounts cannot list ('listableByBuildAccounts'), which a build's
-- programs need of every directory on the way to a path in the store: they
-- find a directory by listing the one above it.
unlistableDirectory :: [(FilePath, DirSecurity)] -> Maybe FilePath
unlistableDirectory = fmap fst . find (not . listableByBuildAccounts . snd)

-- | The refusal of a store whose directory above the root, given first, the
-- build accounts cannot list, naming the root it is above and what to do.
unlistableRefusal :: FilePath -> FilePath -> String
unlistableRefusal dir root =
  dir <> " grants Everyone, Authenticated Users and Users no right to list it, and it is above " <> root <> ", which the service is to keep: the programs of a build find each directory on the way to a path in the store by listing the one above it, so no build could resolve a path there; give Users read and execute on it, keeping it changeable by administrators alone"

-- | The security descriptor, in SDDL, of a node's result once it is handed
-- over, given the security it had: its DACL, protected, and its owner only
-- where that changes.  A reason where the DACL is missing or holds an entry
-- that is no plain allow entry.
resultSddl :: DirSecurity -> DirSecurity -> Either String Text
resultSddl _ (DirSecurity _ Nothing) = Left noDaclNode
resultSddl (DirSecurity owner _) (DirSecurity newOwner (Just entries)) = case traverse entrySddl entries of
  Just grants -> Right (ownerSddl <> protectedDacl <> mconcat grants)
  Nothing -> Left uncarriableNode
  where
    ownerSddl
      | newOwner /= owner = maybe "" (("O:" <>) . sidText) newOwner
      | otherwise = ""

-- | An allow entry as SDDL writes it, its flags as the letters SDDL gives
-- the inheritance bits, or 'Nothing' for an entry of another kind.
entrySddl :: AclEntry -> Maybe Text
entrySddl entry = case entry of
  AllowEntry flags rights sid -> Just ("(A;" <> aceFlagsSddl flags <> ";0x" <> T.pack (showHex rights "") <> ";;;" <> sidText sid <> ")")
  _ -> Nothing

-- | The letters SDDL writes an entry's inheritance flags as.
aceFlagsSddl :: Word8 -> Text
aceFlagsSddl flags = T.concat [letters | (bit, letters) <- inheritanceLetters, flags .&. bit /= 0]

-- | @OBJECT_INHERIT_ACE@, @CONTAINER_INHERIT_ACE@,
-- @NO_PROPAGATE_INHERIT_ACE@ and @INHERIT_ONLY_ACE@ (winnt.h), with the
-- letters SDDL writes them as.
inheritanceLetters :: [(Word8, Text)]
inheritanceLetters = [(0x1, "OI"), (0x2, "CI"), (0x4, "NP"), (0x8, "IO")]

-- | @INHERITED_ACE@ (winnt.h): the entry came from the node's parent.
inheritedAce :: Word8
inheritedAce = 0x10

-- | What a node's security descriptor is when it cannot be read as the
-- owner and DACL it holds, as a refusal says it.
unreadableNode :: String
unreadableNode = "has a security descriptor nova-nix cannot read"

-- | What a node with no DACL is, as a refusal says it, to follow the
-- node's path.
noDaclNode :: String
noDaclNode = "has no DACL, which lets every account change it"

-- | What a node with an access entry that is not a plain allow entry is
-- to a handover, as a refusal says it, to follow the node's path.
uncarriableNode :: String
uncarriableNode = "carries an access entry of a kind nova-nix cannot carry over, as it carries plain allow entries only"

-- | What a node's refusal says of an entry that is no plain allow entry and
-- may name a group a hand back drops, to follow the node's path, given the
-- groups and the entry: the group or groups it names, and how it is removed.
-- An entry that denies is removed with @icacls /remove:d@, which leaves every
-- other kind of entry where it is, and which removes no entry the node
-- inherited: that goes from the directory it is set on, or, where none sets
-- it any more (a node moved in, or a directory changed without passing the
-- change down), from the node with @icacls /reset@, which replaces its list
-- with what its directory passes down.
groupEntryNode :: [DroppedGroup] -> AclEntry -> String
groupEntryNode groups entry = "carries " <> what <> ", which the uninstall deletes; " <> how <> ", and run the uninstall again"
  where
    named = intercalate " or " [droppedName group | group <- groups, entryMayName (droppedSid group) entry]
    what = case entry of
      UnknownEntry _ _ -> "an access entry nova-nix cannot read, which may name the group " <> named
      _ -> "an access entry that is no plain allow entry and names the group " <> named
    how
      | entryInherited entry = "the entry is inherited, so remove it from the directory above that sets it" <> removal <> ", or, where no directory above sets it, run icacls on this node with /reset"
      | otherwise = "remove that entry" <> removal
    removal = case entry of
      OtherEntry _ _ -> ", which icacls /remove:d does where it denies the group"
      _ -> ""

-- | The directories a handover of a store is made of.
data HandoverLayout = HandoverLayout
  { -- | The directories above the root, below the drive's root,
    -- outermost first.  None is written; each must already be closed to
    -- every account but the service, SYSTEM and Administrators.
    hlAbove :: ![FilePath],
    -- | The root: the directory the handover walks, and changes with all
    -- it holds.
    hlRoot :: !FilePath,
    -- | The store's directory: the root, or the one directory the root
    -- holds.
    hlStore :: !FilePath
  }
  deriving (Eq, Show)

-- | The layout of the handover of the store whose directory is given, in
-- full: its root is the store directory's parent, @C:\\nix@ for the
-- default store, which the installer and nova-nix make for the store and
-- is the store's own, and the store directory itself where that parent
-- is the drive's root, which is no directory to hand over.  'Nothing' for
-- a path with no directory below the drive's root, the drive's root
-- itself.  It follows Windows' path rules on every platform.
handoverLayout :: FilePath -> Maybe HandoverLayout
handoverLayout store = case reverse (map fst (storeDirectories store)) of
  [] -> Nothing
  [only] -> Just (HandoverLayout [] only only)
  deepest : parent : above -> Just (HandoverLayout (reverse above) parent deepest)

-- | The first of the entries a store's root holds that is not the store's
-- directory, which the root may hold alone: a handover changes everything
-- under the root, so a root with another entry in it would hand that over
-- too.  Names compare without regard to case, as Windows compares them.
-- A root that is the store directory holds the store, and no entry of it
-- is foreign.
rootForeignEntry :: HandoverLayout -> [FilePath] -> Maybe FilePath
rootForeignEntry layout entries
  | hlRoot layout == hlStore layout = Nothing
  | otherwise = find (not . sameName storeName) entries
  where
    storeName = Windows.takeFileName (hlStore layout)
    sameName first second = map toLower first == map toLower second

-- | What a handover's root is.
data RootPlace
  = -- | A directory of its own.
    OwnDirectory
  | -- | The root of the volume mounted in the folder at the root's path.
    VolumeRoot
  deriving (Eq, Show)

-- | Whether an entry of a handover's root is System Volume Information, which
-- Windows keeps in every volume's root for itself and closes to every account
-- but SYSTEM, so a handover neither enters it nor changes it.
volumeOwnEntry :: RootPlace -> FilePath -> Bool
volumeOwnEntry place name = case place of
  OwnDirectory -> False
  VolumeRoot -> map toLower name == "system volume information"

-- | The root of the volume mounted in a folder, by the volume's own name,
-- given where the folder's reparse data leads (@nodeLinkTarget@)
-- and the volume the mount manager reports mounted there.  A junction carries
-- the same reparse tag and leads to a directory's path, which an account that
-- can change a directory above it can replace.  The two must name one volume:
-- the system looks the name in the reparse data up among an account's own
-- device names first, so that name alone proves nothing.
mountedVolumeRoot :: FilePath -> FilePath -> Maybe FilePath
mountedVolumeRoot target volume = do
  name <- stripPrefix "\\\\?\\" volume
  volume <$ guard (map toLower name == map toLower target)

-- | Whether a link leads to a volume's root by the volume's own name, as a
-- volume's mount point does, and not to a directory on the volume, which a
-- junction may name the same way.
namesVolumeRoot :: FilePath -> Bool
namesVolumeRoot target = "volume{" `isPrefixOf` map toLower target && dropWhile (/= '}') target == "}\\"

-- | Whether two spellings are one directory, as Windows compares them:
-- without regard to case, to the separators used, or to a separator
-- ending the path.  Two spellings of one directory that differ in any
-- other way, as a link does, are two.
sameDirectory :: FilePath -> FilePath -> Bool
sameDirectory first second = directoryKey first == directoryKey second

-- | A directory's path as 'sameDirectory' compares it: spellings of one
-- directory that differ only in case, in the separators used or in a
-- separator ending the path have one key.
directoryKey :: FilePath -> FilePath
directoryKey = map toLower . Windows.dropTrailingPathSeparator . Windows.normalise

-- | What an install of a store for the service makes of it, because it is
-- not there: the directories of a store lie one inside the next (the root,
-- the store's directory, the state directory), and what is missing is
-- everything from the first one that is.  The database is no directory
-- and is not made: the service makes it when it first starts.
data StoreMaking
  = -- | Every directory is there.
    MakesNone
  | -- | The state directory is missing.
    MakesState
  | -- | The store's directory is missing, and the state directory in it.
    MakesStore
  | -- | The root is missing, and what is in it: where the root is the
    -- store's directory, that directory and the state directory, and
    -- otherwise the store's directory and the state directory too.
    MakesRoot
  deriving (Eq, Show)

-- | What an install makes of the store with this layout and this state
-- directory, given whether a path has an entry (a link counting as the
-- entry it is, which nothing is made through), or the first directory
-- above the root that is missing: an install makes the root and what is in
-- it, and no directory above it, since an account that can change one can
-- replace the root.
storeMaking :: HandoverLayout -> FilePath -> (FilePath -> Bool) -> Either FilePath StoreMaking
storeMaking layout state exists
  | exists root = Right missing
  | otherwise = maybe (Right MakesRoot) Left (find (not . exists) (hlAbove layout))
  where
    root = hlRoot layout
    store = hlStore layout
    missing
      | root /= store, not (exists store) = MakesStore
      | not (exists state) = MakesState
      | otherwise = MakesNone

-- | The directories an install makes for a store of this layout and this
-- state directory, as 'storeMaking' says, each with the access it is
-- made with, outermost first: the root, only where it is not the store's
-- directory, with 'RootAccess'; the store's directory with 'StoreAccess';
-- and the state directory with 'StateAccess'.
madeDirectories :: HandoverLayout -> FilePath -> StoreMaking -> [(FilePath, DirAccess)]
madeDirectories layout state making = case making of
  MakesNone -> []
  MakesState -> [stateEntry]
  MakesStore -> [storeEntry, stateEntry]
  MakesRoot -> [(hlRoot layout, RootAccess) | hlRoot layout /= hlStore layout] <> [storeEntry, stateEntry]
  where
    storeEntry = (hlStore layout, StoreAccess)
    stateEntry = (state, StateAccess)

-- | The accounts the directories of a store the service keeps name before
-- it has any build account: the service, and no group.
serviceAlone :: StoreAccounts
serviceAlone = StoreAccounts novaNixServiceSid []

-- | The descriptor, in SDDL, an install gives a directory it makes for the
-- service: the owner Administrators, which an elevated administrator may
-- assign where the service's SID is one only a process with the restore
-- privilege may, and the protected list 'accessSddl' writes for the access
-- given, with the service as the account that keeps it.  It is what a
-- handover to the service leaves on a directory the user who installs made
-- as the same access, byte for byte, so a store made here and one handed
-- over are alike.  The store's directory is given its groups, and the label,
-- afterwards ('resetStoreDirectory'), once the groups exist.
madeDirectorySddl :: DirAccess -> Text
madeDirectorySddl access = "O:" <> sidText administratorsSid <> accessSddl serviceAlone access

-- | Why the owner of the store's directory is not one a handover takes the
-- directory from, or 'Nothing' when it is: the user who installs, the
-- service, SYSTEM or Administrators, given that user.  A handover rewrites
-- what the user owns and leaves what another account owns that account's,
-- so a directory another account owns may hold what it put there, which
-- the service would then keep as that account's.  The directory an install
-- makes is owned by Administrators, so it passes.
storeOwnerDistrust :: Sid -> DirSecurity -> Maybe Distrust
storeOwnerDistrust user (DirSecurity owner _)
  | maybe False (`elem` [user, novaNixServiceSid, localSystemSid, administratorsSid]) owner = Nothing
  | otherwise = Just (OwnedBy owner)

-- | What a read-only pass over a store found, which the pass that writes
-- holds to: how many nodes it would rewrite, which directories the root
-- holds, the file ID of each of the root, the store's directory and the
-- state directory that it found there, what is to be made of the store, the
-- give-back the pass was made with, and which entries it removes in place of
-- handing them over.
data HandoverPlan
  = HandoverPlan
      -- | The nodes the pass would rewrite.
      !Int
      -- | The record numbers of the root and of every directory below it
      -- that the pass entered.
      !(Set Word64)
      -- | The record number of each of the root, the store's directory and
      -- the state directory that the pass entered, by the directory's key
      -- ('directoryKey'): the pass that writes holds each to its own.
      !(Map FilePath Word64)
      -- | What the pass would make of the store.
      !StoreMaking
      -- | The give-back the pass was made with, which the pass that writes
      -- removes the entries of.
      !(Maybe GiveBack)
      -- | The entries the pass would remove in place of handing them over,
      -- which are those the give-back names, in the order it found them: none
      -- for a pass with no give-back.
      ![Given]
      -- | The administrators, besides the user who installs, whom the pass
      -- would replace with the service: none for a handover back.
      ![Sid]
  deriving (Eq, Show)

-- | An entry a give-back removes in place of handing it over, as the pass
-- that looked at it found it.
data Given = Given
  { -- | The path of the entry.
    givenPath :: !FilePath,
    -- | What the entry is.
    givenKind :: !GivenKind
  }
  deriving (Eq, Show)

-- | What an entry that a give-back removes is.  A directory is none of
-- them: the pass refuses one, since what a give-back removes are files.
data GivenKind
  = -- | A file.
    GivenFile
  | -- | A link, which is removed as itself and not what it leads to.
    GivenLink
  deriving (Eq, Show)

-- | How many nodes the pass that found a plan would rewrite, which are
-- not the entries it would give back.
planNodes :: HandoverPlan -> Int
planNodes (HandoverPlan nodes _ _ _ _ _ _) = nodes

-- | What the pass that found a plan would make of the store.
planMaking :: HandoverPlan -> StoreMaking
planMaking (HandoverPlan _ _ _ making _ _ _) = making

-- | The entries the pass that found a plan would remove in place of handing
-- them over, each with what it is.
planGivenBack :: HandoverPlan -> [Given]
planGivenBack (HandoverPlan _ _ _ _ _ given _) = given

-- | The administrators, besides the user who installs, whom the pass that
-- found a plan would replace with the service ('administratorsKeeping').
planTakenFrom :: HandoverPlan -> [Sid]
planTakenFrom (HandoverPlan _ _ _ _ _ _ others) = others

-- | Why the install of a store refuses the spelling of its path, or
-- 'Nothing' for a path that begins with a drive letter and a separator, as
-- @C:\\nix\\store@ does, and whose parts each end in neither a space nor a
-- dot.  The store's path and every directory above it must be the volume's
-- own, with no link on the way ('symlinkRefusal'), which is held on a path
-- of a drive letter, component by component from the drive's root; a
-- network path (@\\\\host\\share@), an extended-length path (@\\\\?\\@) and a
-- device path (@\\\\.\\@) are refused whole, as given and before it is
-- canonicalised.  A part that ends in a space or a dot is refused, naming
-- it: Windows drops either from the end of the last part of a path and, but
-- for a single dot, keeps it in the others, so a check of the path up to that
-- part and an open of the path through it would look at different
-- directories, and the install makes a directory by the name it is given.
storeSpellingRefusal :: FilePath -> Maybe String
storeSpellingRefusal path = case path of
  letter : ':' : separator : _
    | isAsciiLower letter || isAsciiUpper letter, Windows.isPathSeparator separator -> droppedEnd <$> find endsInDropped (Windows.splitDirectories (Windows.dropDrive path))
  _ -> Just (path <> " is not a path that begins with a drive letter, as C:\\nix\\store does; a store reached by a network path (\\\\host\\share), an extended-length path (\\\\?\\) or a device path (\\\\.\\) is refused, since the store and its parent directories may not be links, and nova-nix holds that on a path of a drive letter, which it walks from the drive's root")
  where
    endsInDropped part = not (isRelativePart part) && any (`elem` droppedAtEnd) (take 1 (reverse part))
    droppedEnd part = path <> " has a part, \"" <> part <> "\", that ends in a space or a dot; Windows drops either from the end of the last part of a path and, but for a single dot, keeps it in the others, so a check of the path up to that part and an open of the path through it would look at different directories; rename the directory, or use a path whose parts end in neither"

-- | The characters Windows drops from the end of the last part of a path.
droppedAtEnd :: String
droppedAtEnd = " ."

-- | Whether a part of a path is @.@ or @..@, which names no directory but
-- the one it is in or the one above.
isRelativePart :: FilePath -> Bool
isRelativePart part = part == "." || part == ".."

-- | The path with the name of each directory of it that exists replaced by
-- the name the lookup gives it, given the lookup: the name the directory at
-- a path has on its volume, or 'Nothing' where there is none.  Each
-- directory is asked at the path the names before it make, from the drive's
-- root, which is not asked.  A part that is @.@ or @..@ is kept as it is,
-- and what follows a directory that does not exist is kept as given, since
-- nothing is there to name it.
spelledAs :: (Monad m) => (FilePath -> m (Maybe FilePath)) -> FilePath -> m FilePath
spelledAs nameOf path = descend (Windows.takeDrive path) (Windows.splitDirectories (Windows.dropDrive path))
  where
    descend built [] = pure built
    descend built (part : rest)
      | isRelativePart part = descend (Windows.combine built part) rest
      | otherwise = do
          found <- nameOf (Windows.combine built part)
          case found of
            Just name -> descend (Windows.combine built name) rest
            Nothing -> pure (foldl' Windows.combine (Windows.combine built part) rest)

-- | The refusal of a path of the store that is a link, given the path and
-- where it leads where that is known: upstream Nix's, which refuses a store
-- whose path or any parent directory is a symlink, and then what nova-nix
-- counts as one on Windows, which upstream's rule meets in a symlink alone.
-- A path is quoted as upstream's @PathFmt@ quotes it.
symlinkRefusal :: FilePath -> Maybe FilePath -> String
symlinkRefusal path leadsTo = "the path \"" <> path <> "\" is a symlink; this is not allowed for the Nix store and its parent directories (nova-nix counts a junction, a volume mount point and a drive letter made by subst or net use as a symlink" <> maybe "" (\target -> "; it leads to \"" <> target <> "\"") leadsTo <> ")"

-- | The accounts the install of a store trusts with the drive's root and
-- with a store's directory it did not make, as a refusal names them: the
-- service's own account, SYSTEM, Administrators, TrustedInstaller, and each
-- account that is a member of Administrators ('driveRootDistrust',
-- 'storeDirectoryDistrust').
rootTrustNames :: String
rootTrustNames = "SYSTEM, Administrators, TrustedInstaller, the service's own account NT SERVICE\\nova-nix or an account that is a member of Administrators"

-- | The refusal of the drive's root that 'driveRootDistrust' finds a reason
-- against, given the layout of the store, the accounts trusted and the
-- root's owner and list: an account that can delete or rename an entry of a
-- drive's root, or change its list or its owner, can replace the first
-- directory the install makes or keeps there.
driveRootRefusal :: HandoverLayout -> TrustedAccounts -> DirSecurity -> Maybe String
driveRootRefusal layout trust security = refusal <$> driveRootDistrust trust security
  where
    drive = Windows.takeDrive (hlRoot layout)
    firstBelow = fromMaybe (hlRoot layout) (listToMaybe (hlAbove layout))
    refusal reason = drive <> " " <> distrustWhy rootTrustNames reason <> ", and it holds " <> firstBelow <> ", which the service is to keep: an account that can delete or rename an entry of a drive's root, or change its list or its owner, can replace what the install makes or keeps there, and only " <> rootTrustNames <> " may; make the drive's root changeable by them alone, or keep the store on a drive whose root is"

-- | Why the list of a store's directory that the install did not make, below
-- the root, lets an account replace what it holds, the state directory
-- among it, or 'Nothing': no account but the ones 'rootTrustNames' says is
-- granted the right to delete or rename an entry of it, to delete the
-- directory itself, to change its list or its owner, or everything.  A
-- directory that holds an entry cannot be deleted, but one that an account
-- has the right to delete can be renamed, into a directory that account can
-- add an entry to, and the state directory goes with it.  The owner is held
-- to 'storeOwnerDistrust', and the rest of the list is left as it is, since
-- an install replaces it.
storeDirectoryDistrust :: TrustedAccounts -> DirSecurity -> Maybe Distrust
storeDirectoryDistrust trust (DirSecurity _ dacl) = configEntriesDistrust trust appliesHere replaceRights dacl

-- | The refusal of the store's directory that 'storeDirectoryDistrust' finds
-- a reason against, given the store's directory, its state directory, the
-- accounts trusted and the directory's owner and list.
storeDirectoryRefusal :: FilePath -> FilePath -> TrustedAccounts -> DirSecurity -> Maybe String
storeDirectoryRefusal store state trust security = refusal <$> storeDirectoryDistrust trust security
  where
    refusal reason = store <> " " <> distrustWhy rootTrustNames reason <> ", and it holds " <> state <> ", which the service is to keep: an account that can delete or rename an entry of the store's directory, delete the directory, or change its list or its owner, can replace what the service keeps in it, and only " <> rootTrustNames <> " may; remove that entry from its access list first"

-- | What 'handStore' did: how many nodes it rewrote, and the directories
-- it made, outermost first.
data Handed = Handed
  { -- | The nodes it rewrote.
    handedNodes :: !Int,
    -- | The directories it made, by path.
    handedMade :: ![FilePath]
  }
  deriving (Eq, Show)

-- | Whether every directory that holds a name of a file is among the
-- directories of the root, each given by its whole file reference number,
-- the count of the times its record was reused included, so that a
-- directory whose record has been reused is another directory.  A file
-- has one security for all its names, so handing it over would hand over
-- a name outside the root too.
linkedInside :: Set Word64 -> [Word64] -> Bool
linkedInside directories = all (`Set.member` directories)

-- | Whether the store whose state directory is given can be handed over
-- in the direction given, and what a pass that hands it over holds to, or
-- why it cannot.  Nothing is written: every node under the store's root
-- is read and its new descriptor, and each reason a node cannot be carried
-- over, worked out first, so that a refusal comes before the first node
-- changes.  The store is the state directory's parent, and the root is
-- the store's parent ('handoverLayout').
--
-- A handover to the service finds what of the store is not there, which it
-- makes ('StoreMaking', 'planMaking'): the root, the store's directory and
-- the state directory, each inside the one before.  What is there is held
-- to what follows.  Every directory above the root must exist, since none
-- is made, and be closed to every account but the service, SYSTEM and
-- Administrators already, since none is changed; where the root is to be
-- made, its parent must be a plain directory, not a link, on an NTFS
-- volume.  The root holds nothing but the store's directory
-- ('rootForeignEntry'); and the root, where it is not the store's
-- directory, and the state directory pass the service's own check of a
-- store ('securityDistrust') as the handover leaves them, so that an
-- install cannot succeed with a store the service then refuses, a store's
-- directory below the root aside, which an install rewrites: a store's
-- directory that is the root passes it too.  What an install makes passes
-- that check by construction ('madeDirectorySddl').  The store's directory,
-- where the install did not make it, must be owned by the user who installs,
-- the service, SYSTEM or Administrators ('storeOwnerDistrust'), and the
-- drive's root must let no other account replace an entry of it
-- ('driveRootDistrust').  A handover back of a root that does not exist hands
-- nothing back.  Every node must be open
-- to the process for reading and changing its owner and DACL, a file with
-- more than one name must have every name under the root, and the volume
-- must be NTFS, whose file IDs a directory's entries are opened by.  A
-- handover back that drops groups also refuses a node with an entry that is
-- no plain allow entry and may name one of them, but for a node that a build
-- left ('handoverResult').  Either direction is refused to an account no
-- handover is made for ('handoverUserRefusal').  A failure to read a node is
-- thrown, naming it.  On POSIX nothing is handed over, so nothing is refused.
checkHandover :: HandoverDirection -> FilePath -> IO (Either String HandoverPlan)

-- | 'checkHandover' of a handover to the service that also gives back the
-- entries t'GiveBack' names, which 'handStore' removes as the plan says: the
-- entries that end as the give-back says are not walked, since the pass that
-- writes removes them before it walks their directory, so they are not among
-- the nodes the plan counts and what the plan holds the pass to, and the plan
-- names them ('planGivenBack'), each with what it is.  Each is opened for the
-- removal, as the pass that writes opens it, and none is removed: a
-- directory, which the removal does not remove, is refused naming it, and an
-- entry that cannot be opened for the removal (one that another process
-- holds open without sharing its deletion) fails the check naming it, as it
-- fails the pass that writes.  A store whose only refusal is an entry the
-- pass would remove is not refused.  On POSIX nothing is handed over, so
-- nothing is refused.
checkHandoverGivingBack :: GiveBack -> FilePath -> IO (Either String HandoverPlan)

-- | 'checkHandover' of a handover that leaves out of the walk the entries at
-- the paths given, which the caller removes before it hands the store over,
-- so that what the plan counts is what the handover rewrites once they are
-- gone.  Nothing is opened or removed for them: the check does not find an
-- entry that cannot be removed, which the caller finds when it removes it.
-- On POSIX nothing is handed over, so nothing is refused.
checkHandoverAfterRemoving :: HandoverDirection -> [FilePath] -> FilePath -> IO (Either String HandoverPlan)

-- | Hand over the store whose state directory is given, in the direction
-- given (the module header says what it does to each node, and a handover
-- back also takes the entries of its groups off each), holding to the plan
-- 'checkHandover' made of it, and say how many nodes it rewrote (0 for a
-- store already handed over, so a second run changes nothing) and which
-- directories it made.  The user is the one nova-nix runs as, and its
-- process must hold the rights to change every node: an elevated
-- administrator's does.  A node that cannot be carried over, and a file
-- with a name in a directory the plan did not find under the root, fail the
-- run naming the node, and a node that cannot be written throws; the nodes
-- below it are handed over already, and a run again finishes them.
--
-- The root must be one of the directories the plan's walk entered, by its
-- file ID, so that a path that names another directory since the check is
-- refused before anything is made or changed.
--
-- What the plan says is missing is made before what is there is handed
-- over, each directory inside the one before, through the handle of the
-- directory that holds it, with the owner and the access list it keeps
-- ('madeDirectorySddl') given by the call that makes it, so that it never
-- exists with any other, and the handover leaves it as it is.  The first is
-- made through a handle opened once: the root's own, the store's directory
-- as the root's entry, or the root's parent opened by its path, and no
-- path is looked up after that.  A name that something has taken since the
-- check, a link included, fails the run before any node has changed,
-- naming it and leaving it as it is, with nothing made in it, and the
-- message says to inspect it and remove it if it is not the user's.  A
-- failure after a directory was made, of a later one or of a node, names
-- the directories made, which stay, are the service's now, and are handed
-- back by @nova-nix daemon uninstall --store@.
--
-- A plan that 'checkHandoverGivingBack' made also has the pass remove the
-- entries its give-back names, each through the handle of the directory that
-- holds it, once the walk has entered that directory below the root, the
-- store's directory and the state directory, each held to the directory the
-- plan found, so that no path is followed and nothing outside the store is
-- removed.  They go before the rest of their directory is handed over.  An
-- entry that cannot be removed fails the run naming it, the nodes handed over
-- before it staying handed over, as a node that cannot be written does, and a
-- directory in the place of one is refused, as the check refuses it.  On
-- POSIX it does nothing.
handStore :: HandoverPlan -> HandoverDirection -> FilePath -> IO (Either String Handed)

-- | Entries a handover to the service removes in place of handing them over:
-- those of the directory at the path whose names end as given, which the
-- handover walks.  The build accounts' pool holds the files that set a slot
-- aside, which an install gives back this way ('checkHandoverGivingBack').
data GiveBack = GiveBack
  { -- | The directory whose entries are removed.
    giveBackDirectory :: !FilePath,
    -- | What ends the name of each entry removed.
    giveBackSuffix :: !String
  }
  deriving (Eq, Show)

-- | Run the action with SeBackupPrivilege and SeRestorePrivilege enabled on
-- the process token, put back as they were found however it ends.  A
-- privilege the account does not hold is left as it is.  The action is the
-- only one of this process that opens nodes: the privileges are the
-- process's, and the install and the uninstall that walk a store run on one
-- thread.  Where they cannot be put back the process is left with them
-- enabled, which is said as an error once the action has ended.  On POSIX
-- the action alone.
withWalkPrivileges :: IO a -> IO a

-- | The path with each directory of it that exists spelled as its volume
-- spells it ('spelledAs'): a short 8.3 name, as @NIX-ST~1@ is for
-- @nix-store@, becomes the long name it stands for, and a name takes the case
-- its directory has, so that a store reached by any spelling of its path has
-- one layout and one registration, and the names in it are the ones a listing
-- of its root shows.  Each directory is opened as itself, so that no link is
-- followed, and one that is a link is spelled as the link is named, which the
-- check of the store's path then refuses.  'Left' is why a directory that
-- exists could not be asked its name, naming the path.  On POSIX the path as
-- given.
longStorePath :: FilePath -> IO (Either String FilePath)

-- | Whether Users can list the root of a store.
data RootListing
  = -- | An entry of the root's access list lets Users list it ('listsDirectory'),
    -- or the root has no access list.
    UsersListRoot
  | -- | No entry does, or the root cannot be found or read.
    UsersCannotListRoot
  deriving (Eq, Show)

-- | Whether Users can list the root of the store whose directory is given,
-- full: the directory that holds it, which a handover to the service leaves
-- with the entry that lets Users list it ('rootHandoverResult'), or the
-- store's directory itself where that is in a drive's root.  The root's access
-- list is read as Windows keeps it, inherited entries included.  On POSIX
-- every store's directory is open as its mode says, and Users can.
storeRootListing :: FilePath -> IO RootListing

-- | The root of the volume mounted in the folder at the path
-- ('mountedVolumeRoot'), or 'Nothing' where none is, or nothing is there.  On
-- POSIX no store is handed over, and there is none.
mountedVolumeAt :: FilePath -> IO (Maybe FilePath)

-- | The part of a store that 'checkOwnStore' refuses, which says what puts it
-- right.
data OwnStorePart
  = -- | The root, or a node below it, where no volume is mounted there.
    OwnRoot
  | -- | The folder a volume is mounted in.
    MountFolder
  | -- | The root of the volume mounted at the store's root, or a node on it.
    OnVolume
  | -- | The volume mounted at the store's root is at another path too.
    VolumeElsewhere
  | -- | What could not be read.
    Unchecked
  deriving (Eq, Show)

-- | Why 'checkOwnStore' refuses a store, naming the node.
data OwnStoreRefusal = OwnStoreRefusal
  { -- | The part that is refused.
    refusedPart :: !OwnStorePart,
    -- | What is wrong with it.
    refusedWhy :: !String
  }
  deriving (Eq, Show)

-- | What 'checkOwnStore' answers.
data OwnStoreCheck
  = -- | Nothing is at the root, so there is no store to judge.
    NoRootThere
  | -- | The store is this user's alone to keep or remove.
    OwnStore
  | NotOwnStore !OwnStoreRefusal
  deriving (Eq, Show)

-- | Whether the store whose directory is given is this user's alone to keep
-- or remove, or has nothing at its root, the directory that holds the
-- store's.  It is this user's where the root, the store's directory and every
-- node below the root are owned by this user, SYSTEM or Administrators and
-- grant no other account a change, but for the entry by which @nixbld@
-- creates entries in the store's directory
-- ('securityDistrust').  The root and the store's directory are directories
-- of their own, though the root may be the folder a volume is mounted in,
-- which is then the volume's one path.  Links are judged as themselves and
-- not followed.  A node that cannot be read is a reason to refuse it too.  On
-- POSIX nothing is checked, and the answer is 'OwnStore'.
checkOwnStore :: FilePath -> IO OwnStoreCheck

-- | Whether the root of the store whose directory is given, and the root of
-- a volume mounted there, have the protected DACL of a store its own user
-- keeps: full control for that user, SYSTEM and Administrators and read and
-- execute for Users, all passed down, in any order, and no other entry.  On
-- POSIX there is no list to write, and they do.
ownStoreRootProtected :: FilePath -> IO Bool

-- | Write the DACL 'ownStoreRootProtected' looks for to the root of the
-- store whose directory is given, given the root of the volume that
-- 'mountedVolumeAt' found there.  The owner stays.  With no volume, the root,
-- which has to be a directory of its own, passes the entries on to what it
-- holds.  With one, the volume's root and then the folder are each written
-- alone, since a volume's root holds a folder Windows closes to every account
-- but SYSTEM, and nothing is written unless the folder still leads to that
-- volume.  On POSIX it does nothing.
protectOwnStoreRoot :: Maybe FilePath -> FilePath -> IO ()

-- | Whether the DACL of the root of the store whose directory is given names
-- the service @nova-nix@, as a handover to it leaves it.  A root that is not
-- there names nothing, and so does every one on POSIX.
storeNamesService :: FilePath -> IO Bool

#if defined(mingw32_HOST_OS)

checkOwnStore storeDir = do
  accounts <- StoreAccounts <$> tokenUserSid <*> (maybeToList <$> localGroupSid buildersGroupName)
  either unreadable id <$> (try (walkOwnStore accounts storeDir) :: IO (Either IOException OwnStoreCheck))
  where
    unreadable failure = NotOwnStore (OwnStoreRefusal Unchecked (storeDir <> " cannot be checked: " <> displayException failure))

ownStoreRootProtected storeDir = do
  wanted <- map grantEntry . (`accessGrants` StateAccess) <$> ownRootAccounts
  let root = takeDirectory storeDir
      protected path = maybe False (matches wanted) <$> entrySecurity path
  mounted <- mountedVolumeAt root
  and <$> traverse protected (root : maybeToList mounted)
  where
    matches wanted descriptor =
      daclProtected descriptor && case dsDacl =<< parseSecurityDescriptor descriptor of
        Just entries -> length entries == length wanted && all (`elem` entries) wanted
        Nothing -> False

protectOwnStoreRoot mounted storeDir = do
  accounts <- ownRootAccounts
  withSddlDescriptor (accessSddl accounts StateAccess) $ \descriptor ->
    withNodeAtAs writing root $ \folder -> case mounted of
      Nothing -> do
        ofItsOwn root folder root
        setNodeTreeDacl root folder descriptor
      Just volume -> do
        leads <- volumeLedToBy root folder
        unless (leads == Just volume) $
          ioError (userError (volume <> " is no longer mounted at " <> root <> ", and nothing was written"))
        withNodeAtAs writing volume $ \top -> do
          ofItsOwn volume top ("the root of the volume mounted at " <> root)
          setNodeSecurity volume top descriptor
        setNodeSecurity root folder descriptor
  where
    root = takeDirectory storeDir
    writing = accessReadControl .|. accessWriteDac .|. accessReadAttributes
    ofItsOwn path node named = do
      kind <- kindOfAttributes . niAttributes <$> nodeInfo path node
      unless (kind == TreeDirectory) $
        ioError (userError (named <> " is not a directory of its own"))

-- | The accounts of a store its own user keeps, which has no build accounts
-- to grant at its root.
ownRootAccounts :: IO StoreAccounts
ownRootAccounts = (`StoreAccounts` []) <$> tokenUserSid

storeNamesService storeDir = do
  security <- (>>= parseSecurityDescriptor) <$> entrySecurity (takeDirectory storeDir)
  pure (maybe False (any (entryMayName novaNixServiceSid)) (dsDacl =<< security))

-- | 'checkOwnStore' for the accounts given, with its failures to read thrown.
walkOwnStore :: StoreAccounts -> FilePath -> IO OwnStoreCheck
walkOwnStore accounts storeDir = do
  -- The root itself is asked for, so that a link that leads nowhere is there.
  there <- (True <$ getFileAttributes root) `catchIOError` \failure -> if isDoesNotExistError failure then pure False else ioError failure
  if there
    then maybe OwnStore NotOwnStore <$> firstRefusal
    else pure NoRootThere
  where
    firstRefusal = do
      mounted <- mountedVolumeAt root
      atRoot <- rootItself (isJust mounted)
      case (atRoot, mounted) of
        (Just refused, _) -> at (if isJust mounted then MountFolder else OwnRoot) (pure (Just refused))
        (Nothing, Nothing) -> at OwnRoot (withNodeAtAs (listing True) root (below Nothing root))
        (Nothing, Just volume) -> do
          onVolume <- at OnVolume . withNodeAtAs (listing True) volume $ \node ->
            judged StateAccess ("the root of the volume mounted at " <> root) node
              >>= maybe (below (Just volumeSystemFolder) root node) (pure . Just)
          -- The volume's other paths come last, since what its root holds is
          -- put right through one of them.
          maybe (at VolumeElsewhere (elsewhere volume)) (pure . Just) onVolume
    at part = fmap (fmap (OwnStoreRefusal part))
    elsewhere volume = do
      others <- filter (not . sameDirectory root) <$> volumePaths volume
      pure $
        if null others
          then Nothing
          else Just ("the volume mounted at " <> root <> " is also at " <> intercalate ", " others)
    root = takeDirectory storeDir
    storeName = Windows.takeFileName storeDir
    -- The root, opened as itself: a directory of its own, or the folder a
    -- volume is mounted in.
    rootItself isVolumeFolder =
      withNodeAtAs (accessReadControl .|. accessReadAttributes) root $ \node -> do
        kind <- kindOfAttributes . niAttributes <$> nodeInfo root node
        if kind == TreeDirectory || isVolumeFolder && kind == TreeLink
          then judged StateAccess root node
          else pure (Just (root <> " is not a directory of its own"))
    judged access path node = do
      descriptor <- nodeSecurity path node
      pure (fmap (\why -> path <> " " <> distrustWhy "you, SYSTEM or Administrators" why) (descriptorDistrust accounts access descriptor))
    -- The nodes below the top, which holds the store's directory.  What
    -- Windows keeps in the root of every volume is closed to every account
    -- but SYSTEM and is no part of the store.
    below skipped top node = nodeChildren top node >>= firstJust (within True top node) . filter (not . windowsOwn)
      where
        windowsOwn child = Just (childName child) == skipped && kindOfAttributes (childAttributes child) == TreeDirectory
    within atTop parent parentNode child = do
      let path = parent </> childName child
          directory = kindOfAttributes (childAttributes child) == TreeDirectory
          atStore = atTop && sameDirectory (childName child) storeName
      opened <- withEntryNode parentNode (childName child) (listing directory) $ \node -> do
        kind <- kindOfAttributes . niAttributes <$> nodeInfo path node
        own <- judged (if atStore then StoreAccess else StateAccess) path node
        case own of
          Just refused -> pure (Just refused)
          Nothing
            | atStore && kind /= TreeDirectory -> pure (Just (path <> " is not a directory of its own"))
            | kind == TreeDirectory -> nodeChildren path node >>= firstJust (within False path node)
            | otherwise -> pure Nothing
      case opened of
        Right found -> pure found
        Left failure@(_, code)
          -- An entry removed since it was listed is nothing to refuse.
          | code `elem` [errorFileNotFound, errorPathNotFound] -> pure Nothing
          | otherwise -> failNode path failure
    listing directory =
      accessReadControl .|. accessReadAttributes .|. accessSynchronize .|. (if directory then accessListDirectory else 0)

-- | The folder Windows keeps in the root of every volume.
volumeSystemFolder :: FilePath
volumeSystemFolder = "System Volume Information"

-- | The paths a volume is at, given by its own name: its drive letter and
-- the folders it is mounted in.
volumePaths :: FilePath -> IO [FilePath]
volumePaths volume =
  withCWString volume $ \cVolume ->
    allocaArray volumePathUnits $ \buffer ->
      alloca $ \neededOut -> do
        answered <- c_GetVolumePathNamesForVolumeNameW cVolume buffer (fromIntegral volumePathUnits) neededOut
        failIf_ (== 0) "GetVolumePathNamesForVolumeNameW" (pure answered)
        needed <- peek neededOut
        filter (not . null) . splitOnNul <$> peekCWStringLen (buffer, fromIntegral needed)
  where
    splitOnNul text = case break (== '\0') text of
      (first, []) -> [first]
      (first, _ : rest) -> first : splitOnNul rest

-- | The room for the paths of a volume, in wide characters: the most a
-- single path has.
volumePathUnits :: Int
volumePathUnits = 32768

foreign import ccall unsafe "windows.h GetVolumePathNamesForVolumeNameW"
  c_GetVolumePathNamesForVolumeNameW :: CWString -> CWString -> CULong -> Ptr CULong -> IO CInt

longStorePath path = either (Left . failed) Right <$> try (spelledAs volumeName path)
  where
    failed :: IOException -> String
    failed problem = "the names of the directories of " <> path <> " cannot be read: " <> displayException problem

storeRootListing store = case handoverLayout store of
  Nothing -> pure UsersCannotListRoot
  Just layout -> do
    let root = hlRoot layout
    volume <- mountedVolumeAt root
    maybe UsersCannotListRoot listingOf . (>>= parseSecurityDescriptor) <$> entrySecurity (fromMaybe root volume)
  where
    listingOf security
      | maybe True listsDirectory (dsDacl security) = UsersListRoot
      | otherwise = UsersCannotListRoot

foreign import ccall safe "nn_winfs.h nn_mount_point_volume"
  c_nn_mount_point_volume :: CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

mountedVolumeAt folder =
  tryNodeAtAs accessReadAttributes folder (volumeLedToBy folder) >>= either unopened pure
  where
    unopened failure@(_, code)
      | code `elem` [errorFileNotFound, errorPathNotFound] = pure Nothing
      | otherwise = failNode folder failure

-- | 'mountedVolumeAt' of the folder whose node is given.
volumeLedToBy :: FilePath -> Node -> IO (Maybe FilePath)
volumeLedToBy folder node = do
  linked <- nodeIsLink folder node
  case linked of
    NodeIsNoLink -> pure Nothing
    NodeIsLink -> do
      leadsTo <- nodeLinkTarget folder node
      if namesVolumeRoot leadsTo
        then mountedVolumeRoot leadsTo <$> mountManagerVolume folder
        else pure Nothing

-- | The volume the mount manager says is mounted in the folder, by the
-- volume's name.  It fails for a folder that is none of its mount points.
mountManagerVolume :: FilePath -> IO FilePath
mountManagerVolume folder = do
  full <- Windows.addTrailingPathSeparator <$> getFullPathName folder
  withCWString full $ \cFolder -> alloca $ \volumeOut -> alloca $ \failedOut -> do
    code <- c_nn_mount_point_volume cFolder volumeOut failedOut
    when (code /= 0) $ do
      call <- maybePeek peekCString =<< peek failedOut
      modifyIOError (`ioeSetFileName` folder) (failWith (fromMaybe "nn_mount_point_volume" call) code)
    bracket (peek volumeOut) (void . localFree) peekCWString

-- | The name a directory has on its volume, asked of the directory opened as
-- itself, a link too, or 'Nothing' where nothing is at the path.
volumeName :: FilePath -> IO (Maybe FilePath)
volumeName candidate = do
  found <- try (withNodeAtAs accessReadAttributes candidate (nodeFinalPath candidate))
  case found of
    Right final -> pure (Just (Windows.takeFileName (shownFinalPath final)))
    Left problem
      | isDoesNotExistError problem -> pure Nothing
      | otherwise -> ioError problem

-- | What a node's refusal says a file with a name outside the root is,
-- to follow the file's path.
linkedOutsideNode :: String
linkedOutsideNode = "has another name outside the root, and its security is one for every name, so handing it over would hand over that name too; remove the other name first"

checkHandover direction stateDir = runExceptT (fst <$> handoverPass (Preview Nothing []) direction stateDir)

checkHandoverGivingBack giveBack stateDir = runExceptT (fst <$> handoverPass (Preview (Just giveBack) []) ToService stateDir)

checkHandoverAfterRemoving direction removed stateDir = runExceptT (fst <$> handoverPass (Preview Nothing removed) direction stateDir)

handStore plan direction stateDir = handedBy <$> runExceptT (handoverPass (Apply plan) direction stateDir)

-- | What a pass that writes did, from what it answered.
handedBy :: Either String (HandoverPlan, [FilePath]) -> Either String Handed
handedBy = fmap (\(done, made) -> Handed (planNodes done) made)

-- | Whether a pass over the store writes what it works out.
data Pass
  = -- | It reads every node and writes none.  It leaves out of the walk the
    -- entries the give-back names, which a pass that writes removes, and
    -- the entries at the paths given, which the caller removes before the
    -- pass that writes.
    Preview !(Maybe GiveBack) ![FilePath]
  | -- | It writes each node that is to change, and holds to what a preview
    -- found, the give-back it was made with included.
    Apply !HandoverPlan

-- | The give-back a pass is made with: the one a preview is given, and the
-- one the plan a pass that writes holds to was made with, so that no pass
-- that writes has a give-back other than its plan's.
passGiveBack :: Pass -> Maybe GiveBack
passGiveBack (Preview giving _) = giving
passGiveBack (Apply (HandoverPlan _ _ _ _ giving _ _)) = giving

-- | The paths of the entries the caller removes before the pass that
-- writes, which a preview leaves out of the walk and a pass that writes
-- meets only if they are still there.
passRemovedFirst :: Pass -> [FilePath]
passRemovedFirst (Preview _ removed) = removed
passRemovedFirst (Apply _) = []

-- | What a walk over a store works from.
data Env = Env
  { envPass :: !Pass,
    envHandover :: !Handover,
    envLayout :: !HandoverLayout,
    -- | The store's state directory.
    envState :: !FilePath,
    -- | The directories the service checks before it serves a store, each
    -- with the access it requires of it, which a preview for the service
    -- checks as the handover leaves them; none otherwise.
    envServiceChecks :: ![(FilePath, DirAccess)],
    -- | The accounts those checks are made for.
    envAccounts :: !StoreAccounts,
    -- | The user who installs, where the store's directory is held to the
    -- owner 'storeOwnerDistrust' says, which is a handover to the service;
    -- none for a handover back, which takes the directory whoever owns it.
    envInstaller :: !(Maybe Sid),
    -- | What the root is, which the walk finds when it opens it.
    envRoot :: !RootPlace
  }

-- | What a walk over a part of the store found.
data Walk = Walk
  { -- | The nodes it rewrote, or on a preview would have.
    wkNodes :: !Int,
    -- | The file reference number of each directory it entered.
    wkDirectories :: !(Set Word64),
    -- | The file reference number of each of the root, the store's directory
    -- and the state directory it entered, by the directory's key, and of the
    -- root of a volume mounted in the root by the volume's name.
    wkHeld :: !(Map FilePath Word64),
    -- | The files it found with more than one name, with the file
    -- reference number of the directory each name is in, where it could
    -- not yet tell whether every one is under the root.
    wkLinked :: ![(FilePath, [Word64])],
    -- | The entries it removed in place of handing them over, or on a
    -- preview would have.
    wkGivenBack :: ![Given]
  }

instance Semigroup Walk where
  first <> second = Walk (wkNodes first + wkNodes second) (wkDirectories first <> wkDirectories second) (wkHeld first <> wkHeld second) (wkLinked first <> wkLinked second) (wkGivenBack first <> wkGivenBack second)

instance Monoid Walk where
  mempty = Walk 0 Set.empty Map.empty [] []

-- | One pass of a handover: the account that runs it, the layout of the
-- store, the path of the store, the directories above its root, what is made
-- of what the store lacks, where the pass writes, and the walk below the
-- root.  The path of the state directory is given the names its volume spells
-- its directories with ('longStorePath') before the layout is made of it, so
-- that the names of the store's directories are the ones a listing of the
-- root shows.
handoverPass :: Pass -> HandoverDirection -> FilePath -> ExceptT String IO (HandoverPlan, [FilePath])
handoverPass pass direction stateDir = do
  user <- liftIO tokenUserSid
  forM_ (handoverUserRefusal user) throwError
  given <- liftIO (getFullPathName stateDir)
  state <- ExceptT (longStorePath given)
  let store = takeDirectory state
  layout <- maybe (throwError (store <> " is a drive's root, which is no store directory to hand over")) pure (handoverLayout store)
  case direction of
    ToService -> do
      realStorePath layout state
      making <- storeMakingOf pass layout state
      closedAbove layout
      closedDriveRoot layout
      listableAbove layout
      closedStoreDirectory layout state
      others <- case pass of
        Preview _ _ -> liftIO (keepingAdministrators user layout state)
        Apply plan -> pure (planTakenFrom plan)
      builders <- liftIO localGroupSids
      let checks = case pass of
            Preview _ _ -> serviceChecks layout state
            Apply _ -> []
          env = Env pass (alsoFrom others (handoverFor direction user)) layout state checks (storeAccountsFor novaNixServiceSid builders) (Just user) OwnDirectory
          missing = madeDirectories layout state making
      (walked, made) <- case making of
        MakesRoot -> makeRoot env missing
        MakesStore -> walkStore env (BelowRoot missing)
        MakesState
          | hlRoot layout == hlStore layout -> walkStore env (BelowRoot missing)
          | otherwise -> walkStore env (BelowStore missing)
        MakesNone -> walkStore env BelowNothing
      pure (planOf walked making others, made)
    FromService _ -> do
      rootThere <- liftIO (doesPathExist (hlRoot layout))
      if rootThere
        then do
          (walked, _) <- walkStore (Env pass (handoverFor direction user) layout state [] serviceAlone Nothing OwnDirectory) BelowNothing
          pure (planOf walked MakesNone [], [])
        else pure (HandoverPlan 0 Set.empty Map.empty MakesNone (passGiveBack pass) [] [], [])
  where
    planOf walked making = HandoverPlan (wkNodes walked) (wkDirectories walked) (wkHeld walked) making (passGiveBack pass) (wkGivenBack walked)

-- | 'administratorsKeeping' of the store with the layout and the state
-- directory given.  A directory that is missing, which the install makes, and
-- one whose security descriptor does not parse, which the walk refuses, name no
-- account here.
keepingAdministrators :: Sid -> HandoverLayout -> FilePath -> IO [Sid]
keepingAdministrators user layout state = do
  found <- traverse entrySecurity (nubBy sameDirectory [hlRoot layout, hlStore layout, state])
  administratorsKeeping accountStanding user (mapMaybe (>>= parseSecurityDescriptor) found)

-- | What is made of the store: what the plan of a pass that writes says,
-- and for a preview what is missing of it, each directory looked at as
-- itself, a link as the link it is, so that an entry a link names is there
-- whatever it leads to and is refused where it is walked.  Where the root is
-- missing, so is everything in it, and a directory above it that is missing
-- is refused.
storeMakingOf :: Pass -> HandoverLayout -> FilePath -> ExceptT String IO StoreMaking
storeMakingOf (Apply plan) _ _ = pure (planMaking plan)
storeMakingOf (Preview _ _) layout state = do
  present <- liftIO (Set.fromList <$> filterM (fmap isJust . entrySecurity) (hlAbove layout <> [hlRoot layout, hlStore layout, state]))
  either (throwError . missingAbove) pure (storeMaking layout state (`Set.member` present))
  where
    missingAbove dir = dir <> " does not exist, and it is above " <> hlRoot layout <> ", the store's root, which an install makes: an install makes no directory above the root, since an account that can change one can replace the root; make " <> dir <> " first, changeable by administrators alone"

-- | The directories a handover to the service checks against what the
-- service requires of a store, by path, given the layout of the handover and
-- the store's state directory: the root and the state directory, each with
-- the access the service requires of it ('storeDirectories',
-- 'stateDirectories'), the root as a store's directory where it is the
-- store's directory, which stands directly in a drive's root.  The store's
-- directory below a root is not among them: it is an entry of a root that
-- only the service, SYSTEM and Administrators can change, so an account that
-- is none of them did not make it, and an install replaces its owner and
-- list ('resetStoreDirectory'), so what it holds now does not decide whether
-- the service accepts the store; only whether an account can replace what it
-- holds does ('closedStoreDirectory').  A store's directory in a drive's root
-- is the root, and any account that may create a folder in a drive's root can
-- make it, with the list the drive's root passes down, which lets other
-- accounts add entries to it and rename it away; it is held to the list the
-- handover leaves.
serviceChecks :: HandoverLayout -> FilePath -> [(FilePath, DirAccess)]
serviceChecks layout state = [(hlRoot layout, rootAccess), (state, StateAccess)]
  where
    rootAccess
      | hlRoot layout == hlStore layout = StoreAccess
      | otherwise = RootAccess

-- | Fail where a directory above the root of a handover could be changed
-- by an account other than the service, SYSTEM and Administrators, which
-- could then replace the root.  Those are the directories the service's
-- own check of a store accepts above it.
closedAbove :: HandoverLayout -> ExceptT String IO ()
closedAbove layout = do
  found <- liftIO (distrustedDirectories serviceAlone [(dir, RootAccess) | dir <- hlAbove layout])
  forM_ found $ \(dir, reason) ->
    throwError (dir <> " " <> distrustWhy "the service, SYSTEM or Administrators" reason <> ", and it is above " <> hlRoot layout <> ", which the service is to keep: a handover changes no directory above the root, and an account that can change one can replace the root; make it changeable by administrators alone, keeping Users' read and execute, first")

-- | Fail where a directory from the volume's root down to the root's parent
-- grants the build accounts no right to list it ('unlistableDirectory'): a
-- store installs cleanly under such a directory and then no build can
-- resolve a path in it.  A directory that does not exist is passed over, as
-- 'storeMakingOf' refuses it.
listableAbove :: HandoverLayout -> ExceptT String IO ()
listableAbove layout = do
  found <- liftIO (traverse withSecurity (Windows.takeDrive (hlRoot layout) : hlAbove layout))
  secured <- either (throwError . (<> " " <> unreadableNode)) pure (sequence (catMaybes found))
  forM_ (unlistableDirectory secured) (throwError . (`unlistableRefusal` hlRoot layout))
  where
    withSecurity dir = fmap (\bytes -> maybe (Left dir) (Right . (,) dir) (parseSecurityDescriptor bytes)) <$> entrySecurity dir

-- | Fail where the path of the store is not the volume's own: the spelling
-- is no path of a drive letter ('storeSpellingRefusal'), the drive does not
-- exist, the drive letter is not the root of a volume but a drive made by
-- @subst@ or a mapped network drive, or a directory on the way, from the
-- drive's root to the store's directory, is a link, a junction or a volume
-- mount point.  Upstream Nix refuses a store whose path or a parent
-- directory is a symlink, and nova-nix counts what plays a symlink's part
-- here as one ('symlinkRefusal'), but for a root that is the folder a volume
-- is mounted in ('mountedVolumeAt'), as upstream keeps the macOS store on a
-- volume mounted at @\/nix@.  The store's directory itself cannot be one,
-- since Windows keeps a folder of its own in every volume's root.  The
-- drive's root is asked for its final path, which for a drive that is a
-- volume's root is the drive's own and for
-- a drive made by @subst@ or @net use@ is where it leads, and each directory
-- below it is opened as itself and asked whether it is a link.  Both are read
-- from what the system reports of the node and not from the device names a
-- path is resolved through, so that a reparse point that names another place
-- is found whatever made it: a symlink, a junction or a volume mount point;
-- a reparse point of another kind names none, and is none here.  A
-- directory is not compared with its final path, which spells it in full
-- where the path given may use a short name.  A directory that does not
-- exist is passed over: what is below it is missing too, and an install
-- makes no directory above the root.  The state directory is held to the
-- same, since the service never opens it through a link.
realStorePath :: HandoverLayout -> FilePath -> ExceptT String IO ()
realStorePath layout state = do
  forM_ (storeSpellingRefusal (hlStore layout)) throwError
  present <- liftIO (isJust <$> entrySecurity drive)
  unless present (throwError (missingDrive drive))
  final <- liftIO (finalPath drive)
  unless (either (const False) (sameDirectory drive) (plainFinalPath final)) (throwError (symlinkRefusal drive (Just (shownFinalPath final))))
  mounted <- liftIO (mountedVolumeAt (hlRoot layout))
  mapM_ (notALink (\leadsTo dir -> symlinkRefusal dir leadsTo)) (nubBy sameDirectory (hlAbove layout <> [hlRoot layout | isNothing mounted] <> [hlStore layout]))
  notALink (\_ dir -> dir <> " is a link, and the service never opens the store's state directory through one; remove the link, and the install makes the directory") state
  where
    drive = Windows.takeDrive (hlRoot layout)
    notALink :: (Maybe FilePath -> FilePath -> String) -> FilePath -> ExceptT String IO ()
    notALink refusal dir = do
      found <- liftIO (try (withNodeAtAs accessReadAttributes dir (nodeIsLink dir)))
      case found of
        Right NodeIsLink -> do
          leads <- liftIO (try (finalPath dir))
          throwError (refusal (either (const Nothing :: IOException -> Maybe FilePath) (Just . shownFinalPath) leads) dir)
        Right NodeIsNoLink -> pure ()
        Left problem
          | isDoesNotExistError problem -> pure ()
          | otherwise -> liftIO (ioError problem)

-- | Why a drive is refused that no volume has.
missingDrive :: FilePath -> String
missingDrive drive = "the drive " <> take 2 drive <> " does not exist"

-- | A final path as it is shown in a refusal: without the @\\\\?\\@ prefix
-- the system spells it with, and a network share as @\\\\host\\share@.
shownFinalPath :: FilePath -> FilePath
shownFinalPath final = case stripPrefix "\\\\?\\" final of
  Just rest -> maybe rest ("\\\\" <>) (stripPrefix "UNC\\" rest)
  Nothing -> final

-- | Fail where the root of the drive the store is on lets an account other
-- than the ones 'rootTrustNames' says delete or rename an entry of it,
-- change its list or its owner, or own it: the drive's root is not closed to
-- every account by default, since any may create a folder in it, and the
-- install does not close it, but one that can replace an entry of it can
-- replace the first directory the install makes or keeps there, and
-- everything in it.  The rule is 'driveRootDistrust', which the system
-- configuration's walk holds the drive's root to as well.
closedDriveRoot :: HandoverLayout -> ExceptT String IO ()
closedDriveRoot layout = do
  found <- liftIO (entrySecurity drive)
  security <- maybe (throwError (missingDrive drive)) pure found
  parsed <- maybe (throwError (drive <> " " <> unreadableNode)) pure (parseSecurityDescriptor security)
  trust <- liftIO (trustFound accountStanding (`driveRootDistrust` parsed) noTrustedAccounts)
  forM_ (driveRootRefusal layout trust parsed) throwError
  where
    drive = Windows.takeDrive (hlRoot layout)

-- | Fail where the store's directory, below the root, is there and its list
-- lets an account other than the ones 'rootTrustNames' says delete or rename
-- an entry of it, or change its list or its owner
-- ('storeDirectoryDistrust'): such an account can replace the state directory
-- in it, which the service keeps, before the install hands the store over.
-- A store's directory that is the root is held to the list a handover leaves
-- instead ('serviceChecks'), and one that is missing is made by the install.
closedStoreDirectory :: HandoverLayout -> FilePath -> ExceptT String IO ()
closedStoreDirectory layout state = when (hlRoot layout /= hlStore layout) $ do
  found <- liftIO (entrySecurity store)
  forM_ found $ \bytes -> do
    security <- maybe (throwError (store <> " " <> unreadableNode)) pure (parseSecurityDescriptor bytes)
    trust <- liftIO (trustFound accountStanding (`storeDirectoryDistrust` security) noTrustedAccounts)
    forM_ (storeDirectoryRefusal store state trust security) throwError
  where
    store = hlStore layout

-- | What a walk of a store makes below the root it opens, from what the plan
-- found missing: never the root itself, which is made in its parent
-- ('makeRoot').
data Below
  = -- | Nothing: the store is whole, or is handed back.
    BelowNothing
  | -- | These directories, the first in the root: the store's directory and
    -- the state directory in it, or the state directory alone where the
    -- root is the store's directory.
    BelowRoot ![(FilePath, DirAccess)]
  | -- | These directories, the first in the store's directory, an entry of
    -- the root: the state directory.
    BelowStore ![(FilePath, DirAccess)]

-- | Walk the tree below the root of the layout, which must be a directory
-- on an NTFS volume, after making what the store lacks below it
-- ('makeBelow'), handing each node over, the entries of a directory before
-- it, and say what was found, and which directories were made.  What is
-- made names the service, so the walk leaves it as it is.  A node is opened
-- once and everything is done through its handle; a directory's entries are
-- opened by the file IDs it lists them with and by no name.
--
-- A build can close a tree to every account, the administrator who installs
-- among them, with an access list that grants the build's own account
-- alone.  The walk runs with the backup and restore privileges enabled
-- ('withWalkPrivileges'), which every open of a node is made to use, so that
-- such a tree is opened, read and handed over like any other; every refusal
-- the walk makes (a link, a file with a name outside the root, a node the
-- handover cannot carry) is made of the node once it is open, so it holds
-- for a node opened that way as for any other.  Where the account holds
-- neither privilege the walk goes on as its rights allow.
--
-- Where the root is the folder a volume is mounted in, the walk goes down from
-- the volume's root, opened by the volume's name and held to the one the plan
-- found by it, and the folder is handed over as itself after that.
walkStore :: Env -> Below -> ExceptT String IO (Walk, [FilePath])
walkStore env below = ExceptT . withWalkPrivileges $ do
  mounted <- mountedVolumeAt root
  case mounted of
    Just volume | root /= hlStore layout -> withNodeAt root $ \folder -> withNodeAt volume $ \node -> runExceptT $ do
      info <- liftIO (nodeInfo volume node)
      (walk, made) <- onVolume volume $ do
        holdToPlan env volume info
        walkFrom env {envRoot = VolumeRoot} below node
      own <- keepingMade layout made (handoverNode env root OutsideStorePaths folder)
      pure (walk <> nodesWalk own <> mempty {wkHeld = Map.singleton (directoryKey volume) (niId info)}, made)
    _ -> withNodeAt root (runExceptT . walkFrom env below)
  where
    layout = envLayout env
    root = hlRoot layout
    onVolume volume = withExceptT (<> " (the volume mounted at " <> root <> " has its root at " <> volume <> ")")

-- | 'walkStore' from the root, open as given.
walkFrom :: Env -> Below -> Node -> ExceptT String IO (Walk, [FilePath])
walkFrom env below node = do
  info <- liftIO (nodeInfo root node)
  case nodeKind (niAttributes info) of
    LeafNode -> throwError (root <> " is not a directory, or is a link, which a handover does not follow")
    DirectoryNode -> pure ()
  volume <- liftIO (nodeVolume root node)
  forM_ (volumeRefusal root volume) throwError
  holdToPlan env root info
  vetStoreOwner env root node
  made <- makeBelow env node below
  walk <- keepingMade layout made (visit env root node)
  forM_ (find (not . linkedInside (wkDirectories walk) . snd) (wkLinked walk)) $ \(file, _) ->
    throwError (file <> " " <> linkedOutsideNode)
  pure (walk, made)
  where
    layout = envLayout env
    root = hlRoot layout

withWalkPrivileges = bracket enable restore . const
  where
    enable = alloca $ \heldOut -> do
      failUnlessSuccess "nn_walk_privileges_enable" (c_nn_walk_privileges_enable heldOut)
      peek heldOut
    restore held = alloca $ \failedOut -> do
      code <- c_nn_walk_privileges_restore held failedOut
      when (code /= 0) $ do
        call <- failedCall "AdjustTokenPrivileges" failedOut
        ioError . userError $
          "the backup and restore privileges could not be put back as they were found (" <> call <> " failed with Win32 error " <> show code <> "), and stay enabled in this process"

foreign import ccall unsafe "nn_winfs.h nn_walk_privileges_enable"
  c_nn_walk_privileges_enable :: Ptr (Ptr ()) -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_walk_privileges_restore"
  c_nn_walk_privileges_restore :: Ptr () -> Ptr CString -> IO ErrCode

-- | On a pass that writes, refuse the directory at the path, whose node has
-- the information given, unless its whole file reference number is the one
-- the check recorded for that path, which a path that names another
-- directory since the check does not have.  The path is one of the root, the
-- store's directory and the state directory ('heldDirectories'), and nothing
-- has been made or changed in the directory yet, wherever this is asked.  A
-- preview is not held to anything.
holdToPlan :: Env -> FilePath -> NodeInfo -> ExceptT String IO ()
holdToPlan env path info = case envPass env of
  Preview _ _ -> pure ()
  Apply (HandoverPlan _ _ held _ _ _ _)
    | Map.lookup (directoryKey path) held == Just (niId info) -> pure ()
    | otherwise -> throwError (path <> " is not the directory the check of the store entered at that path, so another directory has the name since, and nothing of the store has changed; inspect it, and run the command again")

-- | The directories a pass that writes holds to the file ID the check found
-- for each: the root, the store's directory and the state directory, which
-- the install keeps and makes nothing through that is not one of them.
heldDirectories :: Env -> [FilePath]
heldDirectories env = nubBy sameDirectory [hlRoot layout, hlStore layout, envState env]
  where
    layout = envLayout env

-- | Whether the directory at the path is one of 'heldDirectories'.
isHeld :: Env -> FilePath -> Bool
isHeld env path = any (sameDirectory path) (heldDirectories env)

-- | A walk that entered the directory at the path, which is one of
-- 'heldDirectories' or none, with the file ID the node shows.
heldWalk :: Env -> FilePath -> NodeInfo -> Walk
heldWalk env path info
  | isHeld env path = mempty {wkHeld = Map.singleton (directoryKey path) (niId info)}
  | otherwise = mempty

-- | On a pass that writes for the service, hold the entries of the directory
-- at the path, given what it lists, that are among 'heldDirectories' to the
-- file ID the check recorded for each, before any entry of the directory is
-- visited, so that no node below it is written while another directory has
-- the name of one the install keeps.  An entry the check did not find is
-- one this pass has made, or is refused.  An entry the check found and that
-- is gone is refused.
holdChildren :: Env -> FilePath -> [Child] -> ExceptT String IO ()
holdChildren env path children = case envPass env of
  Apply (HandoverPlan _ _ held making _ _ _) | isJust (envInstaller env) ->
    forM_ (filter (sameDirectory path . Windows.takeDirectory) (heldDirectories env)) $ \heldPath -> do
      let named = find (sameName (Windows.takeFileName heldPath) . childName) children
      case (Map.lookup (directoryKey heldPath) held, named) of
        (Just recorded, Just child)
          | childId child == recorded -> pure ()
          | otherwise -> throwError (heldPath <> " is not the directory the check of the store entered at that path, so another directory has the name since, and nothing of the store has changed; inspect it, and run the command again")
        (Just _, Nothing) -> throwError (heldPath <> " was there when the install looked at the store and is gone, so nothing of the store was changed; run the install again")
        (Nothing, Just _)
          | not (any (sameDirectory heldPath . fst) (madeDirectories (envLayout env) (envState env) making)) -> throwError (heldPath <> " appeared after the install looked at the store, so nothing of the store was changed; inspect it, and remove it if it is not yours, before running the install again")
        _ -> pure ()
  _ -> pure ()
  where
    sameName first second = map toLower first == map toLower second

-- | The entries of the directory at the path, which is open as given and
-- listed as given, that the give-back names, each opened for the removal
-- ('removeRights') through the directory's handle: a pass that writes removes
-- each, and a pass that reads removes none and finds what it would find.
-- Answer the entries left, which the pass walks, and the entries given
-- back, or on a preview that would be, each with what it is.  A directory
-- the give-back does not name loses none.  An entry that is gone when it is
-- opened is passed over and not named, one that cannot be opened for the
-- removal, or cannot be removed, fails the run naming it, and a directory
-- is refused, since the removal is of files and links.
givingBack :: Env -> FilePath -> Node -> [Child] -> ExceptT String IO ([Child], [Given])
givingBack env path node children = case passGiveBack (envPass env) of
  Just giving | sameDirectory path (giveBackDirectory giving) -> do
    let (named, kept) = partition ((giveBackSuffix giving `isSuffixOf`) . childName) children
    given <- traverse (giveEntry . childName) named
    pure (kept, catMaybes given)
  _ -> pure (children, [])
  where
    giveEntry :: FilePath -> ExceptT String IO (Maybe Given)
    giveEntry name = do
      let entry = path </> name
      opened <- liftIO (withEntryNode node name removeRights (removable entry))
      case opened of
        Right (Left refusal) -> throwError refusal
        Right (Right kind) -> pure (Just (Given entry kind))
        Left failure@(_, code)
          | code `elem` entryGone || code == errorPathNotFound -> pure Nothing
          | otherwise -> liftIO (failNode entry failure)
    -- What the entry is, or why a directory is refused, which is left as it
    -- is; a pass that writes removes the rest through the handle it was
    -- opened with.
    removable entry opened = do
      info <- nodeInfo entry opened
      case kindOfAttributes (niAttributes info) of
        TreeDirectory -> pure (Left (entry <> " " <> giveBackDirectoryRefusal))
        TreeLink -> Right GivenLink <$ removeIfWriting entry opened
        TreeFile -> Right GivenFile <$ removeIfWriting entry opened
    removeIfWriting entry opened = case envPass env of
      Preview _ _ -> pure ()
      Apply _ -> deleteNode entry opened

-- | Why a pass refuses a directory where a give-back finds an entry to
-- remove, after the entry's path.
giveBackDirectoryRefusal :: String
giveBackDirectoryRefusal = "is a directory, and a handover that gives back entries removes files and links, not a directory; inspect it, and remove it if it is not the user's, and run the command again"

-- | The entries of the directory at the path that the caller removes before
-- the pass that writes, which a preview does not walk.
withoutRemovedFirst :: Env -> FilePath -> [Child] -> [Child]
withoutRemovedFirst env path = filter (not . removed . childName)
  where
    removed name = any (sameDirectory (path </> name)) (passRemovedFirst (envPass env))

-- | What an entry that is removed is opened for: to delete it, and to read its
-- attributes, which say what it is and which the removal asks about.
removeRights :: Word32
removeRights = accessDelete .|. accessReadAttributes

-- | Make what the store lacks below the root, whose handle is given, before
-- anything is handed over, so that a name that something took since the
-- check fails the install while nothing has changed: the store's directory
-- and the state directory in it, or the state directory alone, in the
-- root, or in the store's directory, which is the root's entry, opened by
-- its name through the root's handle, and which a pass that writes holds to
-- the directories the preview found.  A preview opens the store's
-- directory and makes none.
makeBelow :: Env -> Node -> Below -> ExceptT String IO [FilePath]
makeBelow env root below = case below of
  BelowNothing -> pure []
  BelowRoot directories -> makeIn env root directories
  BelowStore directories -> do
    opened <- liftIO (withEntryNode root (Windows.takeFileName store) (accessReadAttributes .|. accessReadControl) (runExceptT . inStore directories))
    case opened of
      Right done -> either throwError pure done
      Left failure@(_, code)
        | code `elem` [errorFileNotFound, errorPathNotFound] -> throwError (store <> " was there when the install looked at the store and is gone, so nothing of the store was changed; run the install again, which makes it")
        | otherwise -> liftIO (failNode store failure)
  where
    store = hlStore (envLayout env)
    inStore directories node = do
      info <- liftIO (nodeInfo store node)
      case nodeKind (niAttributes info) of
        LeafNode -> throwError (store <> " is not a directory, or is a link, which an install does not make anything through")
        DirectoryNode -> pure ()
      holdToPlan env store info
      vetStoreOwner env store node
      makeIn env node directories

-- | Make the directories given on a pass that writes, each inside the one
-- before, the first inside the directory whose handle is given, and say
-- which were made, outermost first.  Each is made by its own name, with the
-- owner and access list it keeps ('madeDirectorySddl') from its first
-- moment, and every descriptor is made before the first directory, so that
-- no directory is made and a later one's descriptor then fails.  A preview
-- makes none.
makeIn :: Env -> Node -> [(FilePath, DirAccess)] -> ExceptT String IO [FilePath]
makeIn env parent directories = case envPass env of
  Preview _ _ -> pure []
  Apply _ -> ExceptT $
    withSddlDescriptors (map (madeDirectorySddl . snd) directories) $ \descriptors ->
      runExceptT (makeEach env parent (zip (map fst directories) descriptors) [])

-- | Make the directories given, each with the descriptor beside it, each
-- inside the handle the call that made the one before returned, and say
-- which were made, outermost first, given the ones already made in reverse.
-- A name that is taken is refused as one that appeared since the install
-- looked ('appeared').
makeEach :: Env -> Node -> [(FilePath, Ptr ())] -> [FilePath] -> ExceptT String IO [FilePath]
makeEach _ _ [] madeSoFar = pure (reverse madeSoFar)
makeEach env parent ((path, descriptor) : rest) madeSoFar = do
  attempted <- liftIO $
    withCreatedDirectory parent (Windows.takeFileName path) descriptor madeRights (\node -> runExceptT (makeEach env node rest (path : madeSoFar)))
  case attempted of
    Right done -> either throwError pure done
    Left failure@(_, code)
      | code == errorAlreadyExists -> throwError (appeared (envLayout env) path (reverse madeSoFar))
      | otherwise -> failMaking (envLayout env) path failure (reverse madeSoFar)

-- | The rights a directory an install makes is held open for: reading its
-- attributes, which is no right the next directory is made with, since that
-- is checked against the directory's own access list.
madeRights :: Word32
madeRights = accessReadAttributes

-- | Why an install stops at a directory it made nothing in because the name
-- is taken, given the layout of the store, its path and the directories made
-- before it, outermost first.
appeared :: HandoverLayout -> FilePath -> [FilePath] -> String
appeared layout path madeBefore = path <> " appeared after the install looked at the store, so " <> consequence <> "; inspect it, and remove it if it is not yours, before running the install again" <> keptNote layout madeBefore
  where
    consequence
      | null madeBefore = "nothing of the store was changed"
      | otherwise = "nothing is made in it"

-- | Fail the make of a directory with the error of the call that failed,
-- where the install made directories before it: the error as text, with
-- what 'keptNote' says of them.  Where it made none, the error is thrown as
-- it is.
failMaking :: HandoverLayout -> FilePath -> NodeFailure -> [FilePath] -> ExceptT String IO a
failMaking _ path failure [] = liftIO (failNode path failure)
failMaking layout path failure madeBefore = do
  thrown <- liftIO (try (failNode path failure))
  either (\problem -> throwError (displayException (problem :: IOException) <> keptNote layout madeBefore)) absurd thrown

-- | Run the rest of a pass after it made directories: a refusal of it, or an
-- error it throws, says that the directories stay ('keptNote').  Where none
-- was made it is run as it is.
keepingMade :: HandoverLayout -> [FilePath] -> ExceptT String IO a -> ExceptT String IO a
keepingMade _ [] rest = rest
keepingMade layout made rest = ExceptT $ do
  outcome <- try (runExceptT rest)
  pure $ case outcome of
    Right (Right done) -> Right done
    Right (Left refusal) -> Left (refusal <> keptNote layout made)
    Left problem -> Left (displayException (problem :: IOException) <> keptNote layout made)

-- | What a failure after the install made directories adds, given the layout
-- of the store and the directories made, outermost first: they stay, they
-- belong to the service now, and the command that hands them back.
keptNote :: HandoverLayout -> [FilePath] -> String
keptNote _ [] = ""
keptNote layout made = "; the install made " <> intercalate ", " made <> " first, which stay and belong to the service now, and nova-nix daemon uninstall --store \"" <> hlStore layout <> "\" hands them back"

-- | Make the store's root and what is in it, the directories given, where
-- the root is missing, in the root's parent, opened once by its path: a
-- directory that is no link, on an NTFS volume.  The root is made inside it,
-- and each directory after that inside the one before.  A preview opens the
-- parent and makes nothing.
makeRoot :: Env -> [(FilePath, DirAccess)] -> ExceptT String IO (Walk, [FilePath])
makeRoot env directories = ExceptT . withNodeAtAs accessReadAttributes parent $ \node -> runExceptT $ do
  info <- liftIO (nodeInfo parent node)
  case nodeKind (niAttributes info) of
    LeafNode -> throwError (parent <> " is not a directory, or is a link, which an install does not make anything through, and the store's root is to be made in it; keep the store in a directory that is no link")
    DirectoryNode -> pure ()
  volume <- liftIO (nodeVolume parent node)
  forM_ (volumeRefusal parent volume) throwError
  made <- makeIn env node directories
  pure (mempty, made)
  where
    parent = takeDirectory (hlRoot (envLayout env))

-- | Why a handover is refused for the root on the volume given, or
-- 'Nothing' for a local NTFS volume.
volumeRefusal :: FilePath -> Volume -> Maybe String
volumeRefusal root volume = case volume of
  NtfsVolume -> Nothing
  ReFsVolume -> Just (root <> " is on a ReFS volume, as a Dev Drive is, whose 128-bit file IDs a handover cannot open a directory's entries by; keep the store on an NTFS volume")
  RemoteVolume -> Just (root <> " is on a remote volume, a share of a file server, whose file system a handover cannot tell and whose server decides who may open what; keep the store on a local NTFS volume")
  OtherVolume -> Just (root <> " is not on an NTFS volume, whose file IDs a handover opens a directory's entries by")

-- | What a node is to a walk.
data NodeKind
  = -- | A directory, whose entries the walk visits.
    DirectoryNode
  | -- | A file, a link, or any other reparse point, which the walk does not
    -- enter: what a link leads to is not the store's.  Its own security
    -- is handed over.
    LeafNode

-- | What a node with the attributes given is.
nodeKind :: Word32 -> NodeKind
nodeKind attributes = case kindOfAttributes attributes of
  TreeDirectory -> DirectoryNode
  TreeFile -> LeafNode
  TreeLink -> LeafNode

-- | Hand over the node at the path, which is open as given, and what is
-- under it, and say what was found.
visit :: Env -> FilePath -> Node -> ExceptT String IO Walk
visit env path node = do
  info <- liftIO (nodeInfo path node)
  case nodeKind (niAttributes info) of
    LeafNode -> do
      forM_ (linkedStoreRefusal env path) throwError
      linked <- linkedNames env path node info
      own <- handoverNode env path (leafPlace info) node
      pure (linked <> nodesWalk own)
    DirectoryNode -> do
      vetStoreOwner env path node
      listed <- filter (not . ownedByVolume) <$> liftIO (nodeChildren path node)
      (children, given) <- givingBack env path node (withoutRemovedFirst env path listed)
      vetRoot env path children
      refuseGroupEntries env path (placeOf ValidDirectory) node
      holdChildren env path children
      visited <- traverse (visitChild env path node) children
      confirmGone path node [child | Vanished child <- visited]
      own <- handoverNode env path (placeOf ValidDirectory) node
      pure (mconcat [walked | Visited walked <- visited] <> nodesWalk own <> directoryWalk (niId info) <> heldWalk env path info <> givenBackWalk given)
  where
    ownedByVolume child = path == hlRoot (envLayout env) && volumeOwnEntry (envRoot env) (childName child)
    placeOf kind
      | any (\name -> inBuildsDirectory (envState env) name path) (endedBuildsDirectory (hoEnded (envHandover env))) = LeftByBuild kind
      | inStorePath (envLayout env) path = InStorePath kind
      | otherwise = OutsideStorePaths
    leafPlace info = case placeOf ValidLeaf of
      LeftByBuild _ | hasOtherNames info -> LeftSharedFile
      place -> place

-- | Refuse a directory that a hand back of the store drops groups from, as
-- 'handoverNode' would refuse it, before the entries it holds are visited.
-- An entry that is no plain allow entry and names a group is then refused
-- on the directory it is set on, and not on what the directory holds, which
-- inherited a copy of it: the entry is removed there, and not from the
-- copies.  An entry that a node refuses as inherited is then one the root
-- inherited from above the store, or one a directory below no longer sets
-- (a node moved in, or a parent changed without passing the change down),
-- which its message says how to remove.  A hand over that drops no group
-- refuses a node only once what it holds is handed over.
refuseGroupEntries :: Env -> FilePath -> NodePlace -> Node -> ExceptT String IO ()
refuseGroupEntries env path place node = unless (null (endedGroups (hoEnded (envHandover env)))) $ do
  security <- nodeDescriptor path node
  either (refuseNode path) (const (pure ())) (handoverResult (envHandover env) place security)

-- | The owner and access list of the node at the path, which is open as
-- given.
nodeDescriptor :: FilePath -> Node -> ExceptT String IO DirSecurity
nodeDescriptor path node = do
  bytes <- liftIO (nodeSecurity path node)
  maybe (throwError (path <> " " <> unreadableNode)) pure (parseSecurityDescriptor bytes)

-- | Refuse the node at the path for the reason given, naming it.
refuseNode :: FilePath -> String -> ExceptT String IO a
refuseNode path reason = throwError (path <> " " <> reason)

-- | Why the store's directory, which is a leaf to the walk, is refused: where
-- the handover drops the entries of groups, a store directory that is a link
-- or not a directory has nothing under it that the walk enters, so the
-- entries of the store's own nodes would stay, and name a group that is gone.
-- The root, where it is the store's directory, is refused by 'walkStore'.
linkedStoreRefusal :: Env -> FilePath -> Maybe String
linkedStoreRefusal env path
  | not (null (endedGroups (hoEnded (envHandover env)))) && sameDirectory path (hlStore (envLayout env)) = Just (path <> " is a link, or not a directory, so the entries of the groups the uninstall deletes cannot be taken off the store through it; name the directory the link leads to, which is the store's own")
  | otherwise = Nothing

-- | A walk that rewrote the number of nodes given.
nodesWalk :: Int -> Walk
nodesWalk count = mempty {wkNodes = count}

-- | A walk that gave back the entries given.
givenBackWalk :: [Given] -> Walk
givenBackWalk given = mempty {wkGivenBack = given}

-- | A walk that entered the directory with the file ID given.
directoryWalk :: Word64 -> Walk
directoryWalk identifier = mempty {wkDirectories = Set.singleton identifier}

-- | A walk that found the file at the path, which has a name in each of
-- the directories with the file reference numbers given.
linkedWalk :: FilePath -> [Word64] -> Walk
linkedWalk path parents = mempty {wkLinked = [(path, parents)]}

-- | Whether a node is a file with more than one name.
hasOtherNames :: NodeInfo -> Bool
hasOtherNames info = niNames info > 1

-- | Where the other names of a file with more than one are.  A preview
-- notes them, to compare with the directories it finds in all; the pass
-- that writes holds to the directories the preview found, and refuses a
-- file with a name anywhere else, naming it.
linkedNames :: Env -> FilePath -> Node -> NodeInfo -> ExceptT String IO Walk
linkedNames env path node info
  | not (hasOtherNames info) = pure mempty
  | otherwise = do
      parents <- liftIO (nodeLinkParents path node)
      -- Windows may list fewer names than a file has, none at all where
      -- memory runs short, so a file whose names are not all listed is
      -- refused, as its unlisted names cannot be checked.
      when (length parents /= fromIntegral (niNames info)) $
        throwError (path <> " has " <> show (niNames info) <> " names and Windows listed " <> show (length parents) <> ", so not every name can be checked to be under the root")
      case envPass env of
        Preview _ _ -> pure (linkedWalk path parents)
        Apply (HandoverPlan _ directories _ _ _ _ _) -> do
          unless (linkedInside directories parents) (throwError (path <> " " <> linkedOutsideNode))
          pure mempty

-- | Refuse a root that holds an entry other than the store's directory,
-- given the root's entries, as 'rootForeignEntry' says.
vetRoot :: Env -> FilePath -> [Child] -> ExceptT String IO ()
vetRoot env path children
  | path /= hlRoot layout = pure ()
  | otherwise = forM_ (rootForeignEntry layout (map childName children)) $ \entry ->
      throwError (path </> entry <> " is not the store, and " <> path <> " holds the store's directory alone, since a handover changes everything under it; move " <> entry <> " out of " <> path <> " first")
  where
    layout = envLayout env

-- | What 'visitChild' found: the walk of an entry, or an entry that was
-- listed and is gone when it is opened.
data Visited
  = -- | The walk of the entry.
    Visited !Walk
  | -- | The entry could not be opened by its file ID, which may mean it is
    -- gone.
    Vanished !Child

-- | 'visit' of an entry of the directory at the path, opened through the
-- directory's handle.  An entry that is gone when it is opened is passed
-- back as vanished, for the directory to confirm ('confirmGone'), and one it
-- is refused is a refusal.
visitChild :: Env -> FilePath -> Node -> Child -> ExceptT String IO Visited
visitChild env parent parentNode child = do
  opened <- liftIO (withChildNode parentNode child (runExceptT . visit env path))
  case opened of
    Right walked -> either throwError (pure . Visited) walked
    Left (called, code)
      | code `elem` entryGone -> pure (Vanished child)
      | code == errorAccessDenied -> throwError (path <> " cannot be opened: access is denied")
      | otherwise -> liftIO (modifyIOError (`ioeSetFileName` path) (failWith called code))
  where
    path = parent </> childName child

-- | Confirm that the entries of the directory at the path, open as given,
-- that could not be opened by their file IDs are gone, by listing the
-- directory once more, and refuse where one is still listed: the open then
-- failed for another reason, and the entry is not known to be gone.
confirmGone :: FilePath -> Node -> [Child] -> ExceptT String IO ()
confirmGone _ _ [] = pure ()
confirmGone parent parentNode vanished = do
  listed <- liftIO (nodeChildren parent parentNode)
  let stillListed = Set.fromList (map childId listed)
  forM_ (find ((`Set.member` stillListed) . childId) vanished) $ \child ->
    throwError (parent </> childName child <> " is listed by its directory and cannot be opened by its file ID, so it is not known to be gone")

-- | The errors opening an entry by its file ID answers when it is no
-- longer there: @ERROR_FILE_NOT_FOUND@, and @ERROR_INVALID_PARAMETER@ for
-- an ID no file has any more.  The second is also what a call answers for a
-- request it finds malformed, so neither shows the entry is gone alone: the
-- directory is listed again, and an entry it still lists is a refusal.
entryGone :: [ErrCode]
entryGone = [errorFileNotFound, errorInvalidParameter]

-- | Hand over the one node at the path, at the place given and open as
-- given: 1 where 'nodeResult' says it is to change, and was, or on a preview
-- would be, rewritten, 0 where it did not.  A node that cannot be carried
-- over ('handoverResult') is refused, naming it, and so is one the service
-- would refuse as the handover leaves it, where the preview is of a handover
-- to the service and the node is one of the directories the service checks.
handoverNode :: Env -> FilePath -> NodePlace -> Node -> ExceptT String IO Int
handoverNode env path place node = do
  security <- nodeDescriptor path node
  changed <- either (refuseNode path) pure (nodeResult env path place security)
  forM_ (watchedAccess env path) $ \access ->
    forM_ (securityDistrust (envAccounts env) access (fromMaybe security changed)) (throwError . serviceRefusal access path)
  case (envPass env, changed) of
    (Apply _, Just result) -> do
      sddl <- either (refuseNode path) pure (writtenSddl (envHandover env) place security result)
      liftIO (withSddlDescriptor sddl (setNodeSecurity path node))
    _ -> pure ()
  pure (maybe 0 (const 1) changed)

-- | The owner and DACL the node at the path, at the place given, is to have
-- once handed over, or 'Nothing' where there is nothing to change:
-- 'handoverResult', and for the root of a store a handover to the service,
-- which the installer's account marks ('envInstaller'), makes,
-- 'rootHandoverResult'.  A root that is the store's directory is a store's
-- directory, which has an entry for Users as 'StoreAccess' grants it.
nodeResult :: Env -> FilePath -> NodePlace -> DirSecurity -> Either String (Maybe DirSecurity)
nodeResult env path place security
  | isJust (envInstaller env), hlRoot layout /= hlStore layout, sameDirectory path (hlRoot layout) = rootHandoverResult (envHandover env) security
  | otherwise = handoverResult (envHandover env) place security
  where
    layout = envLayout env

-- | Refuse the store's directory where its owner is not one a handover takes
-- it from ('storeOwnerDistrust'); any other directory, and a handover back,
-- is passed.  It is asked before anything is made in the directory, where
-- the store's directory is the root or an entry of it that a directory is
-- made in, and as the walk enters it, before anything it holds is handed
-- over.
vetStoreOwner :: Env -> FilePath -> Node -> ExceptT String IO ()
vetStoreOwner env path node =
  forM_ (envInstaller env) $ \installer ->
    when (sameDirectory path (hlStore (envLayout env))) $ do
      security <- nodeDescriptor path node
      forM_ (storeOwnerDistrust installer security) (throwError . storeOwnerRefusal path)

-- | The access the service requires of the directory at the path, where
-- it is one the service checks.
watchedAccess :: Env -> FilePath -> Maybe DirAccess
watchedAccess env path = snd <$> find (sameDirectory path . fst) (envServiceChecks env)

-- | The refusal of a directory the service would refuse once handed over,
-- given the access it requires of it, its path and why.  A store's directory
-- is one only where it stands in a drive's root, and takes the list the
-- root passes down unless it is given its own.
serviceRefusal :: DirAccess -> FilePath -> Distrust -> String
serviceRefusal access path reason =
  path <> " " <> distrustWhy "the service, SYSTEM or Administrators" reason <> " as the handover leaves it, and the service refuses a store whose directories any other account can change; " <> remedy
  where
    remedy
      | access == StoreAccess = "a store's directory in a drive's root has the list the root passes down unless it is given its own, which lets other accounts add entries to it and rename it away: if it holds no store, remove it and the install makes it, and otherwise give it a protected list that only the service, SYSTEM and Administrators can change"
      | otherwise = "correct that first"

-- | The refusal of a store's directory whose owner a handover does not take
-- it from, given its path and why.
storeOwnerRefusal :: FilePath -> Distrust -> String
storeOwnerRefusal path reason =
  path <> " " <> distrustWhy "the user who installs, the service, SYSTEM or Administrators" reason <> ", so it may hold what that account put there, which a handover leaves that account's; inspect it, and remove it if it is not yours, or take ownership of it and of what it holds first, and run the install again"

-- | Whether a node is a link, which names another place and is never
-- followed: a reparse point of a kind that does.
nodeIsLink :: FilePath -> Node -> IO NodeLink
nodeIsLink path node = (\link -> if link then NodeIsLink else NodeIsNoLink) <$> isLinkNode path node

#else

longStorePath = pure . Right

storeRootListing _ = pure UsersListRoot

mountedVolumeAt _ = pure Nothing

checkOwnStore _ = pure OwnStore

ownStoreRootProtected _ = pure True

protectOwnStoreRoot _ _ = pure ()

storeNamesService _ = pure False

checkHandover _ _ = pure (Right (HandoverPlan 0 Set.empty Map.empty MakesNone Nothing [] []))

checkHandoverGivingBack _ = checkHandover ToService

checkHandoverAfterRemoving direction _ = checkHandover direction

handStore _ _ _ = pure (Right (Handed 0 []))

withWalkPrivileges = id

#endif

-- ---------------------------------------------------------------------------
-- The service's executable
-- ---------------------------------------------------------------------------

-- | The accounts that may own the service's executable and the directories
-- on the way to it, and change them: SYSTEM, Administrators and
-- TrustedInstaller, which owns Program Files and what Windows installs.
binaryOwners :: [Sid]
binaryOwners = [localSystemSid, administratorsSid, trustedInstallerSid]

-- | The virtual account of the Windows Modules Installer service, which
-- owns most of what Windows installs.
trustedInstallerSid :: Sid
trustedInstallerSid = serviceSid "TrustedInstaller"

-- | Why a file or a directory on the way to it cannot be trusted to be
-- the service's executable, or 'Nothing' when it can: it is owned by
-- SYSTEM, Administrators or TrustedInstaller; it has a DACL; no account
-- but those three is granted a right that changes it by an entry that
-- applies to it (an inherit-only entry applies only to what it holds); and
-- an entry that applies to it grants reading and running it to the
-- service, or to a group its token holds (Users, Everyone, Authenticated
-- Users or SERVICE).  An account that could change the executable, or a
-- directory on its way, could replace the program that a service runs
-- with the right to hand out the store.
binaryDistrust :: DirSecurity -> Maybe Distrust
binaryDistrust security = changeDistrust changeRights security <|> openingDistrust security

-- | Why a directory above the one that holds what the service reads cannot
-- be trusted to leave it where it is, or 'Nothing' when it can: it is owned
-- by SYSTEM, Administrators, TrustedInstaller or an administrator, it has a
-- DACL, and no account but those and its owner is granted a right that
-- replaces what the directory holds ('replaceRights') by an entry that
-- applies to it.  An account that can only add entries to the directory, as
-- Users can to ProgramData, cannot put another folder in the place of one
-- already made there, which 'binaryDistrust' would refuse.  What matters of
-- such a directory is whether an account can replace what it holds, since a
-- handle kept to a file below it does not outlast the file's own replacement
-- while a handle with the right to change the directory's owner or list does.
ancestorDistrust :: TrustedAccounts -> DirSecurity -> Maybe Distrust
ancestorDistrust trust = configDistrust trust appliesHere replaceRights

-- | 'ancestorDistrust' for the root of a drive, which can be neither deleted
-- nor renamed, so that the right to delete it replaces nothing it holds and
-- is not counted.
driveRootDistrust :: TrustedAccounts -> DirSecurity -> Maybe Distrust
driveRootDistrust trust = configDistrust trust appliesHere (replaceRights .&. complement deleteRight)

-- | Why a folder of the system configuration cannot be trusted, or 'Nothing'
-- when it can: it is owned by SYSTEM, Administrators, TrustedInstaller or an
-- administrator, it has a DACL, and no allow entry of any kind grants an
-- account other than those a right that changes it or adds to it, an
-- inherit-only entry included.  An entry that only applies to what the
-- folder holds still decides who owns and can change what is made in it, a
-- file written there later among them.  A template for the creator of an
-- entry (CREATOR OWNER and CREATOR GROUP) that only applies to what the
-- folder holds grants nothing by itself: who can add an entry is what the
-- rule asks.
configFolderDistrust :: TrustedAccounts -> DirSecurity -> Maybe Distrust
configFolderDistrust trust = configDistrust trust (const True) changeRights

-- | Why a file of the system configuration cannot be trusted, or 'Nothing'
-- when it can: it has a DACL; it is owned by SYSTEM, Administrators,
-- TrustedInstaller or an administrator; and no allow entry that applies to it
-- grants a right that changes it to an account other than those.  Whoever
-- can change the system configuration can write it whatever its list says,
-- so an owner that is an administrator adds nothing by a handle it kept; a
-- standard user cannot make a file another account owns, so a file that an
-- account that is no administrator prepared, and held open with the right to
-- write it, is refused whatever its list says now.  The rule holds a file as
-- it is, and 'configNodeRefusals' says it is replaced, never repaired.
configFileDistrust :: TrustedAccounts -> DirSecurity -> Maybe Distrust
configFileDistrust trust = configDistrust trust appliesHere changeRights

-- | What Windows said of an account that was asked whether it is a member
-- of the local Administrators group.
data Standing
  = -- | It is, directly or through a group it nests in.
    AdministratorAccount
  | -- | It is not.
    OrdinaryAccount
  | -- | Windows could not say, as for an account of a domain it cannot
    -- reach: what failed.
    UnaskedAccount !String
  deriving (Eq, Show)

-- | The accounts, other than SYSTEM, Administrators, TrustedInstaller and the
-- service's own, that the rules for the system configuration let own a node
-- and hold a right to change it: the account that runs a daemon's check
-- ('ForDaemon'), since what it can change it can already write, and each
-- account found to be a member of Administrators.  An account is asked about
-- when a rule would refuse it ('trustFound'), once, and what Windows said is
-- kept, so that an owner Windows could not be asked of is refused for that.
data TrustedAccounts = TrustedAccounts
  { -- | The account that runs a daemon's check, none for an install's.
    taSelf :: !(Maybe Sid),
    -- | The accounts asked about, and what was found of each.
    taAsked :: ![(Sid, Standing)]
  }
  deriving (Eq, Show)

-- | No account but SYSTEM, Administrators, TrustedInstaller and the service's
-- own is trusted.
noTrustedAccounts :: TrustedAccounts
noTrustedAccounts = TrustedAccounts Nothing []

-- | The accounts a check trusts before it asks Windows about any, given the
-- account the process runs as: that account for a daemon, and none for an
-- install, which trusts only what the service will.
startingTrust :: CheckedFor -> Sid -> TrustedAccounts
startingTrust checkedFor running = case checkedFor of
  ForDaemon -> TrustedAccounts (Just running) []
  ForInstall -> noTrustedAccounts

-- | These accounts are administrators, as found by a lookup.
administratorAccounts :: [Sid] -> TrustedAccounts
administratorAccounts accounts = TrustedAccounts Nothing [(account, AdministratorAccount) | account <- accounts]

-- | The accounts that may own a node of the system configuration and hold a
-- right to change it whoever runs the check: SYSTEM, Administrators and
-- TrustedInstaller, and the service's own account, which is the one the
-- service checks as and which an install, run as the administrator who
-- installs, checks for.
configOwners :: [Sid]
configOwners = binaryOwners <> [novaNixServiceSid]

-- | Whether an account may own a node of the system configuration and hold a
-- right to change it.
ownsConfig :: TrustedAccounts -> Sid -> Bool
ownsConfig trust sid = sid `elem` configOwners || Just sid == taSelf trust || lookup sid (taAsked trust) == Just AdministratorAccount

-- | What Windows could not say of an account, where it was asked and could
-- not say.
unaskedWhy :: TrustedAccounts -> Sid -> Maybe String
unaskedWhy trust sid = case lookup sid (taAsked trust) of
  Just (UnaskedAccount why) -> Just why
  _ -> Nothing

-- | The rule of the system configuration: the owner is one that
-- 'ownsConfig' says, and no entry the predicate counts grants a right of the
-- mask to an account that 'ownsConfig' does not say, or to the owner by the
-- name @OWNER RIGHTS@ with a plain entry.  An entry of a kind nova-nix cannot
-- read is refused, since what it grants is not known.
configDistrust :: TrustedAccounts -> (Word8 -> Bool) -> Word32 -> DirSecurity -> Maybe Distrust
configDistrust trust applies rights (DirSecurity owner dacl) = case owner of
  Just sid | ownsConfig trust sid -> configEntriesDistrust trust applies rights dacl
  Just sid | Just why <- unaskedWhy trust sid -> Just (OwnerUnverified sid why)
  _ -> Just (OwnedBy owner)

-- | The entries of the rule of the system configuration, which 'configDistrust'
-- holds with the owner: no entry the predicate counts grants a right of the
-- mask to an account that 'ownsConfig' does not say, or to the owner by the
-- name @OWNER RIGHTS@ with a plain entry, and an account that was asked
-- about and could not be told is named as such.
configEntriesDistrust :: TrustedAccounts -> (Word8 -> Bool) -> Word32 -> Maybe [AclEntry] -> Maybe Distrust
configEntriesDistrust trust applies rights dacl = unverifiedGrantee <$> entriesDistrust (configEntryTrusted trust) applies rights dacl
  where
    unverifiedGrantee reason = case reason of
      ChangeableBy sid granted | Just why <- unaskedWhy trust sid -> GranteeUnverified sid granted why
      _ -> reason

-- | Whether an entry grants its account what an owner who is trusted is
-- trusted with: the accounts 'ownsConfig' says, and the owner by the name
-- @OWNER RIGHTS@, where the entry is a plain allow entry.
configEntryTrusted :: TrustedAccounts -> AclEntry -> Sid -> Bool
configEntryTrusted trust entry sid = ownsConfig trust sid || (isPlain && sid == ownerRightsSid)
  where
    isPlain = case entry of
      AllowEntry {} -> True
      _ -> False

-- | The account a refusal is about, which a lookup can still clear: the owner
-- or the account an entry grants a right to.
distrustAccount :: Distrust -> Maybe Sid
distrustAccount reason = case reason of
  OwnedBy owner -> owner
  ChangeableBy sid _ -> Just sid
  WritableBy sid -> Just sid
  _ -> Nothing

-- | The trusted accounts after asking, through the lookup given, about each
-- account the rule refuses a node for, until the rule refuses for an account
-- already asked about or for none: an account that turns out to be an
-- administrator is not refused for, and the next one is asked about.
trustFound :: (Monad m) => (Sid -> m Standing) -> (TrustedAccounts -> Maybe Distrust) -> TrustedAccounts -> m TrustedAccounts
trustFound ask rule trust = case rule trust >>= distrustAccount of
  Just sid | isNothing (lookup sid (taAsked trust)) && Just sid /= taSelf trust && sid `notElem` configOwners -> do
    standing <- ask sid
    trustFound ask rule trust {taAsked = (sid, standing) : taAsked trust}
  _ -> pure trust

-- | Why a node is not owned by SYSTEM, Administrators or TrustedInstaller,
-- or does not have a DACL, or lets an account other than those three
-- have a right of the mask given by an entry that applies to it.  An entry
-- of a kind nova-nix cannot read is refused, since what it grants is not
-- known.
changeDistrust :: Word32 -> DirSecurity -> Maybe Distrust
changeDistrust rights security@(DirSecurity _ dacl) = ownerDistrust security <|> entriesDistrust binaryTrusted appliesHere rights dacl

-- | Whether an entry grants its account what SYSTEM, Administrators and
-- TrustedInstaller alone are trusted with.
binaryTrusted :: AclEntry -> Sid -> Bool
binaryTrusted _ sid = sid `elem` binaryOwners

-- | Why the entries of a DACL let an account the predicate does not trust
-- have a right of the mask given: the first entry that does, from those the
-- second predicate counts, or that there is no DACL, or an entry nova-nix
-- cannot read.  An entry for CREATOR OWNER or CREATOR GROUP that is
-- inherit-only is a template for the entries made in a folder, which gives
-- no account a right until one is made, and is passed over.
entriesDistrust :: (AclEntry -> Sid -> Bool) -> (Word8 -> Bool) -> Word32 -> Maybe [AclEntry] -> Maybe Distrust
entriesDistrust trusted applies rights = maybe (Just NoDacl) (listToMaybe . mapMaybe changing)
  where
    changing entry = case entry of
      UnknownEntry _ _ -> Just UnreadableEntry
      _ -> do
        (flags, granted, sid) <- allowOf entry
        guard (applies flags && granted .&. rights /= 0 && not (trusted entry sid) && not (creatorTemplate flags sid))
        Just (ChangeableBy sid (granted .&. rights))
    creatorTemplate flags sid = not (appliesHere flags) && sid `elem` [creatorOwnerSid, creatorGroupSid]

-- | Why the owner of a node is not one that may own what the service trusts:
-- SYSTEM, Administrators or TrustedInstaller, or 'Nothing' when it is.  An
-- owner can change who may write the node, so an account that owns a file
-- may have written it whatever its list says now.
ownerDistrust :: DirSecurity -> Maybe Distrust
ownerDistrust (DirSecurity owner _)
  | maybe False (`elem` binaryOwners) owner = Nothing
  | otherwise = Just (OwnedBy owner)

-- | Why no entry of the DACL grants the service reading and running the
-- node, or 'Nothing' when one does.
openingDistrust :: DirSecurity -> Maybe Distrust
openingDistrust (DirSecurity _ dacl)
  | maybe False (any opening) dacl = Nothing
  | otherwise = Just NotOpenToService
  where
    opening entry = case allowOf entry of
      Just (flags, rights, sid) ->
        appliesHere flags && sid `elem` binaryReaders && mapGeneric rights .&. readAndRun == readAndRun
      Nothing -> False

-- | Whether an entry with these flags applies to the node it is on, as an
-- inherit-only entry does not.
appliesHere :: Word8 -> Bool
appliesHere flags = flags .&. inheritOnlyAce == 0

-- | The accounts whose entry lets the service read and run its executable:
-- the service itself, and the groups its token holds, which are Users,
-- Everyone, Authenticated Users and SERVICE.
binaryReaders :: [Sid]
binaryReaders = [novaNixServiceSid, usersSid, everyoneSid, authenticatedUsersSid, serviceGroupSid]

-- | The flags, rights and account of an allow entry of either kind.
allowOf :: AclEntry -> Maybe (Word8, Word32, Sid)
allowOf entry = case entry of
  AllowEntry flags rights sid -> Just (flags, rights, sid)
  SpecialAllowEntry _ flags rights sid _ -> Just (flags, rights, sid)
  _ -> Nothing

-- | @INHERIT_ONLY_ACE@ (winnt.h): the entry applies to what the node
-- holds and not to the node.
inheritOnlyAce :: Word8
inheritOnlyAce = 0x8

-- | @FILE_READ_DATA@ (listing a directory) and @FILE_EXECUTE@ (running a
-- file, traversing a directory) (winnt.h): what the service needs of its
-- executable and each directory on the way to it.
readAndRun :: Word32
readAndRun = 0x1 .|. 0x20

-- | The rights a mask holds with its generic bits mapped to the file
-- rights they stand for (winnt.h's @GENERIC_READ@, @GENERIC_EXECUTE@ and
-- @GENERIC_ALL@, and their file mappings).
mapGeneric :: Word32 -> Word32
mapGeneric rights = foldl' (.|.) rights [mapped | (generic, mapped) <- genericMappings, rights .&. generic /= 0]
  where
    genericMappings = [(0x80000000, 0x120089), (0x20000000, 0x1200A0), (genericAll, fileAllAccess)]

-- | A final path as the system spells it, with the @\\\\?\\@ prefix, as an
-- ordinary path; or why it is not one a program can be trusted from: it
-- is on a network share.
plainFinalPath :: FilePath -> Either String FilePath
plainFinalPath path = case stripPrefix "\\\\?\\" path of
  Nothing -> Right path
  Just rest -> case stripPrefix "UNC\\" rest of
    Just _ -> Left "is on a network share"
    Nothing -> Right rest

-- | Whether the executable at the path, and each directory on the way to
-- it, can be trusted to be what the service runs ('binaryDistrust'): the
-- path that was checked, or the refusal, in nova-nix's words, naming what
-- cannot and why, and telling where to install nova-nix.  The path is
-- resolved first to the file it names, every link on the way followed, and
-- the final path is the one checked and the one answered, so a link
-- cannot stand in for a trusted place and what is checked is what is run.
-- The drive's root is not checked, as it is not for a store
-- ('storeDirectories').  On POSIX there is no service, so nothing is
-- refused.
checkServiceBinary :: FilePath -> IO (Either String FilePath)

#if defined(mingw32_HOST_OS)

checkServiceBinary executable = do
  final <- finalPath executable
  case plainFinalPath final of
    Left why -> pure (Left (binaryMessage final why installAdvice))
    Right path -> do
      untrusted <- firstJust (distrustedBy binaryDistrust) (map fst (storeDirectories path))
      pure (maybe (Right path) (Left . binaryRefusal) untrusted)

-- | The accounts that may own the service's executable, and the directories
-- on the way to it, as a refusal names them.
binaryOwnerNames :: String
binaryOwnerNames = "SYSTEM, Administrators or TrustedInstaller"

-- | The refusal of the executable, or a directory on the way to it, that
-- cannot be trusted, given it and why.
binaryRefusal :: (FilePath, Distrust) -> String
binaryRefusal (node, reason) = binaryMessage node (distrustWhy binaryOwnerNames reason) advice
  where
    advice = case reason of
      OwnedBy _ -> ownerAdvice
      _ -> installAdvice

-- | The refusal of the executable, or a directory on the way to it, at
-- the path, for the reason given, and what to do about it.
binaryMessage :: FilePath -> String -> String -> String
binaryMessage path why advice =
  path <> " " <> why <> ", so it cannot be trusted as the program the service runs; " <> advice

-- | Where to install nova-nix to be the service's program.
installAdvice :: String
installAdvice = "install nova-nix where only administrators can change it, such as under Program Files, and run daemon install from there"

-- | What to do about an owner that is none of the accounts that may own
-- the service's program.  A folder an administrator makes can be owned by
-- that administrator's own account, one under Program Files too.
ownerAdvice :: String
ownerAdvice = "a path the program is run from must be owned by " <> binaryOwnerNames <> ", since its owner can change who may write it, and a folder an elevated administrator makes, one under Program Files included, can be owned by that administrator's own account instead; make Administrators its owner, or install nova-nix in a folder they own, and run daemon install from there"

-- | Why the file or directory at the path cannot be trusted by the rule
-- given, if it cannot, as the service's executable or its configuration
-- cannot.  A node that is not there, or whose descriptor cannot be read,
-- is distrusted.
distrustedBy :: (DirSecurity -> Maybe Distrust) -> FilePath -> IO (Maybe (FilePath, Distrust))
distrustedBy rule node = do
  descriptor <- entrySecurity node
  pure ((,) node <$> maybe (Just UnreadableDescriptor) (maybe (Just UnreadableDescriptor) rule . parseSecurityDescriptor) descriptor)

foreign import ccall unsafe "nn_winfs.h nn_final_path"
  c_nn_final_path :: CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

-- | The final path of the file at the path, every link on the way and the
-- last followed, with its drive and the @\\\\?\\@ prefix.
finalPath :: FilePath -> IO FilePath
finalPath path =
  modifyIOError (`ioeSetFileName` path) $ do
    target <- win32FilePath path
    withCWString target $ \cTarget -> alloca $ \finalOut -> alloca $ \failedOut -> do
      code <- c_nn_final_path cTarget finalOut failedOut
      when (code /= 0) $ do
        called <- maybePeek peekCString =<< peek failedOut
        failWith (fromMaybe "nn_final_path" called) code
      bracket (peek finalOut) (void . localFree) peekCWString

#else

checkServiceBinary = pure . Right

#endif

-- ---------------------------------------------------------------------------
-- The system configuration
-- ---------------------------------------------------------------------------

-- | The name of the system configuration file in its folder.
configFileName :: FilePath
configFileName = "nix.conf"

-- | A node of the system configuration an install looks at.
data ConfigNode
  = -- | The folder, at this path.
    ConfigFolder !FilePath
  | -- | The file in the folder, at this path.
    ConfigFile !FilePath
  deriving (Eq, Show)

-- | The path of a node.
configNodePath :: ConfigNode -> FilePath
configNodePath (ConfigFolder path) = path
configNodePath (ConfigFile path) = path

-- | What is at the place of a node of the system configuration.
data ConfigEntry
  = -- | Nothing has the name.
    ConfigAbsent
  | -- | An entry of the node's kind, a directory for the folder and a file
    -- for the file, and what a handle open to it shows of it.
    ConfigPresent !ConfigFound
  | -- | An entry of another kind, or a link, which is never opened through.
    ConfigBlocked
  | -- | An entry that could not be opened to look at it, and why.
    ConfigUnopened !Unopened
  deriving (Eq, Show)

-- | Why an entry of the system configuration could not be opened to look at
-- it.
data Unopened
  = -- | Another process holds it open without sharing it.
    HeldOpen
  | -- | Access to it is denied to the account that looks.
    AccessDenied
  deriving (Eq, Show)

-- | Why an install refuses an entry it could not open, and what to do about
-- that: what holds it open is closed, or it is replaced as any entry that
-- cannot be checked is.
unopenedRefusal :: ConfigNode -> Unopened -> String
unopenedRefusal node why = configNodePath node <> " " <> reason <> ", so it cannot be checked; " <> advice
  where
    reason = case why of
      HeldOpen -> "is held open by another process that does not share it"
      AccessDenied -> "cannot be opened to read its owner and access list, as access to it is denied"
    advice = case (why, node) of
      (HeldOpen, _) -> "close what holds it open, and run install again"
      (AccessDenied, ConfigFile _) -> replaceFile
      (AccessDenied, ConfigFolder _) -> replaceFolder

-- | What a handle open to a node of the system configuration shows of it,
-- which is all an install holds a node to.
data ConfigFound = ConfigFound
  { -- | The owner and DACL.
    cfSecurity :: !DirSecurity,
    -- | The number of names the file has, a folder's being one.
    cfNames :: !Word32,
    -- | For a folder, each entry in it other than the system configuration
    -- file, by its path, with its owner, or 'Nothing' where it has none or
    -- could not be opened to read it.  Empty for a file.
    cfNeighbours :: ![(FilePath, Maybe Sid)],
    -- | The accounts the lookup found to be members of Administrators, which
    -- may own the node and the entries of a folder besides the accounts every
    -- check trusts.  An install's check trusts no account as the one that
    -- runs it.
    cfTrusted :: !TrustedAccounts
  }
  deriving (Eq, Show)

-- | The accounts that may own a node of the system configuration, as a
-- refusal names them.
configOwnerNames :: String
configOwnerNames = "SYSTEM, Administrators, TrustedInstaller or a member of Administrators"

-- | Why an install does not keep a node of the system configuration it
-- found, or an empty list where it keeps it.  An account that can change a
-- node may hold it open still, with the right to write a file or to change a
-- folder's owner or list or delete it, and a handle opened before the owner
-- and list change keeps the access it was granted, so changing them would
-- make what that account can write the machine's settings, which the service
-- obeys.  Adding to a folder is checked against its current list, so a held
-- handle gives no right to that.  An install therefore never sets a
-- file's owner or list: it keeps a file only where it has one name and passes
-- 'configFileDistrust' as it is, and it keeps a folder only where it passes
-- 'configFolderDistrust' and holds no entry owned by an account other than
-- SYSTEM, Administrators, TrustedInstaller, the service's own account and an
-- administrator, giving it then the one owner and list of the folder
-- ('protectConfigFolder'), which no other account can change.  Each refusal
-- says to replace the node.
configNodeRefusals :: ConfigNode -> ConfigFound -> [String]
configNodeRefusals node found = case node of
  ConfigFile file ->
    [file <> " " <> namesReason (cfNames found) <> "; " <> replaceFile | cfNames found > 1]
      <> [file <> " " <> distrustReason why <> ", so an account other than " <> configOwnerNames <> " may have written it, or may still hold it open to write it, which the service would obey as the machine's settings; " <> replaceFile | Just why <- [configFileDistrust trust security]]
  ConfigFolder folder ->
    [folder <> " " <> distrustReason why <> ", so another account may have made it, or may still hold a handle to it with the right to change its owner or list, or to delete it; " <> replaceFolder | Just why <- [configFolderDistrust trust security]]
      <> [neighbourRefusal entry entryOwner | (entry, entryOwner) <- cfNeighbours found, not (ownedByTrusted entryOwner)]
  where
    security = cfSecurity found
    trust = cfTrusted found
    ownedByTrusted = maybe False (ownsConfig trust)
    neighbourRefusal entry entryOwner = case entryOwner of
      Nothing -> entry <> ", whose owner could not be read, is in the folder the service reads the machine's settings from; " <> replaceFolder
      Just owner -> entry <> " belongs to " <> T.unpack (sidText owner) <> ", not to " <> configOwnerNames <> ", and it is in the folder the service reads the machine's settings from; " <> replaceFolder

-- | Why a file with several names is refused: its owner and list are the
-- file's whichever name opens it, so an account that can change another folder
-- one of its names is in reaches it.
namesReason :: Word32 -> String
namesReason names = "has " <> show names <> " names, and its access list is the file's whichever name opens it, so an account that can change another folder may reach it"

-- | What to do about a file of the system configuration that cannot be
-- trusted: the file is replaced, which no handle held open earlier can write.
replaceFile :: String
replaceFile = "replace it: read it, delete it, and write the settings in a new file as an administrator"

-- | What to do about the folder of the system configuration that nova-nix
-- daemon install makes, where it cannot be trusted.
replaceFolder :: String
replaceFolder = "move the folder away, make it again (nova-nix daemon install makes %ProgramData%\\nix), and write nix.conf anew in it or copy the settings into a new file there; a file moved in keeps the owner and access list it had"

-- | What to do about a folder that @nova-nix daemon install@ does not make,
-- the one a file of the system configuration is in, where it cannot be
-- trusted: the folder is replaced as a file is, since a handle that an account
-- kept to the file, or to the folder, survives a repair of the folder's owner
-- or list, and what is written in a new folder is out of that account's reach.
replaceElsewhere :: ConfigPlace -> String
replaceElsewhere place = "replace the folder: make a new one that only administrators can change, write " <> what <> " anew in it, and " <> pointing
  where
    (what, pointing) = case place of
      SystemConfigFile -> ("nix.conf", "point NIX_CONF_DIR at it")
      IncludedConfigFile -> ("the included file", "point the include at it")

-- | What to do about a folder above the one a file of the system
-- configuration is in, which only a handle with the right to change its owner
-- or list, or to delete it, outlasts a repair of, whose owner is not one that
-- may own it.
mendOwner :: String
mendOwner = "change its owner to " <> configOwnerNames

-- | What to do about a folder above the one a file of the system
-- configuration is in whose access list lets an account replace what it holds.
mendAboveAccess :: String
mendAboveAccess = "fix its access list so that no account but " <> configOwnerNames <> " can replace what it holds"

-- | The rule 'configFolderDistrust', 'configFileDistrust' and
-- 'ancestorDistrust' word a refusal by, to follow a path.
distrustReason :: Distrust -> String
distrustReason = distrustWhy configOwnerNames

-- | Whether the folder that holds a file of the system configuration is the
-- one @nova-nix daemon install@ makes, which a refusal says to make again, or
-- another, which install cannot make, so a refusal says what must be true of
-- it.
data FolderOrigin = MadeByInstall | MadeElsewhere
  deriving (Eq, Show)

-- | A node on the way to the system configuration file, by the rule that
-- holds it.
data ConfigWayNode
  = -- | A folder above the one that holds the file, the drive's root among
    -- them: it must not let an account replace what it holds
    -- ('ancestorDistrust'), but may let them add entries to it, as
    -- ProgramData does.
    WayAbove !FilePath
  | -- | The folder that holds the file: no account but SYSTEM,
    -- Administrators, TrustedInstaller and an administrator may own it, and
    -- none but those and its owner may change it or add to it
    -- ('configFolderDistrust').
    WayFolder !FolderOrigin !FilePath
  | -- | The file itself ('configFileDistrust'), which has one name.
    WayFile !FilePath
  deriving (Eq, Show)

-- | The path of a node of the way.
wayPath :: ConfigWayNode -> FilePath
wayPath (WayAbove path) = path
wayPath (WayFolder _ path) = path
wayPath (WayFile path) = path

-- | Why a node of the way cannot be trusted, or 'Nothing' where it can, by
-- the rule that holds it.
wayRule :: TrustedAccounts -> ConfigWayNode -> DirSecurity -> Maybe Distrust
wayRule trust (WayAbove path)
  | Windows.isDrive path = driveRootDistrust trust
  | otherwise = ancestorDistrust trust
wayRule trust (WayFolder _ _) = configFolderDistrust trust
wayRule trust (WayFile _) = configFileDistrust trust

-- | The nodes on the way from a drive's root to the system configuration
-- file at a full path on Windows, the outermost first: each folder above
-- the file's, then its folder, then the file.  A file directly in a drive's
-- root has that root for its folder, and a path with no drive, or the
-- drive's root itself, has no way.  The folder that holds the file is the one
-- install makes where it is the path given, which is compared without regard
-- to case.  A path whose root is not a drive letter and a separator, as a
-- network or device path's is not, has no way, since the walk opens only a
-- drive's root and 'walkableConfigPath' refuses the rest by its text first.
-- It follows Windows' path rules on every platform.
configWay :: Maybe FilePath -> FilePath -> Maybe [ConfigWayNode]
configWay installed path = case reverse (root : below) of
  file : folder : above | isDriveRoot root -> Just (map WayAbove (reverse above) <> [WayFolder (originOf folder) folder, WayFile file])
  _ -> Nothing
  where
    (root, rest) = Windows.splitDrive path
    below = map (root Windows.</>) (scanl1 (Windows.</>) (Windows.splitDirectories rest))
    originOf folder
      | any (Windows.equalFilePath folder) installed = MadeByInstall
      | otherwise = MadeElsewhere
    isDriveRoot drive = case drive of
      [letter, ':', separator] -> isAsciiLetter letter && Windows.isPathSeparator separator
      _ -> False

-- | Why a node of the way cannot be trusted.
data WayProblem
  = -- | The owner or access list is not one the rule allows.
    WayDistrust !Distrust
  | -- | It is a link, which is opened as itself and never followed.
    WayLink
  | -- | It is a file where a folder is needed.
    WayNotFolder
  | -- | It is no longer there.
    WayGone
  | -- | Another process holds it open, without sharing it or by an oplock
    -- the open would break, so it cannot be read now.
    WayBusy
  | -- | Access to it is denied to the account that looks, so it cannot be
    -- checked.
    WayDenied
  | -- | The file has this many names, more than one.
    WayNames !Word32
  | -- | The system does not report the drive as fixed: it is a network,
    -- removable, optical or RAM drive, or there is none.
    WayNotLocal
  deriving (Eq, Show)

-- | What a file of the system configuration is to be trusted as: the system
-- file itself, or a file that it includes.
data ConfigPlace = SystemConfigFile | IncludedConfigFile
  deriving (Eq, Show)

-- | Whom a check of the system configuration is made for.  A daemon, the
-- service or one run in a console, trusts the account it runs as, since what
-- that account can change it can already write.  An install trusts what the
-- service will trust and nothing more, and never the account that runs it as
-- such: the service does not trust that account, so an install that did would
-- pass a configuration the service then refuses.
data CheckedFor = ForDaemon | ForInstall
  deriving (Eq, Show)

-- | What a file of the system configuration cannot be trusted as, where it
-- cannot be, to follow its path.
trustedAs :: ConfigPlace -> String
trustedAs place = case place of
  SystemConfigFile -> "as the system configuration the service reads"
  IncludedConfigFile -> "as part of the system configuration the service reads"

-- | The refusal of a file of the system configuration, given its place and
-- path, the node of the way that is the reason and why: the node, what is
-- wrong with it, and what to do about that.  A file, or the folder install
-- makes, that cannot be trusted is replaced, since a handle held open can
-- write what it holds; another folder on the way is told what must be true of
-- it, and a folder above is told to have its list fixed.
wayMessage :: ConfigPlace -> FilePath -> ConfigWayNode -> WayProblem -> String
wayMessage place file node problem = wayPath node <> " " <> what <> ", so " <> file <> " cannot be trusted " <> trustedAs place <> "; " <> advice
  where
    what = case problem of
      WayDistrust reason -> distrustReason reason
      WayLink -> "is a link, which is not followed"
      WayNotFolder -> "is a file where a folder is needed"
      WayGone -> "is not there"
      WayBusy -> "cannot be read, since another process holds it open"
      WayDenied -> "cannot be opened to read its owner and access list, as access to it is denied"
      WayNames names -> namesReason names
      WayNotLocal -> "is on a drive the system does not report as fixed"
    advice = case (problem, node) of
      (WayDistrust (OwnedBy _), WayAbove _) -> mendOwner
      (WayDistrust (OwnerUnverified _ _), WayAbove _) -> mendOwner
      (WayDistrust _, WayAbove _) -> mendAboveAccess
      (WayDistrust _, WayFolder MadeElsewhere _) -> replaceElsewhere place
      (WayDistrust _, WayFolder MadeByInstall _) -> replaceFolder
      (WayDistrust _, WayFile _) -> replaceFile
      (WayNames _, _) -> replaceFile
      (WayLink, _) -> "keep the system configuration in the folder or file itself, with no link on the way"
      (WayNotFolder, _) -> "keep the system configuration in a folder"
      (WayGone, _) -> "start the service again once the system configuration is where it is read from"
      (WayBusy, _) -> "close what holds it open, and start the service again"
      (WayDenied, _) -> "let the account the service runs as read its owner and access list"
      (WayNotLocal, _) -> "keep the system configuration on a fixed drive"

-- | @FILE_ATTRIBUTE_DIRECTORY@ and @FILE_ATTRIBUTE_REPARSE_POINT@ (winnt.h):
-- a directory, and a link or any other reparse point.
attributeDirectory, attributeReparsePoint :: Word32
attributeDirectory = 0x10
attributeReparsePoint = 0x400

-- | Whether a node is a link, which names another place and is never
-- followed, or not: a reparse point of another kind is the file or folder
-- itself.
data NodeLink = NodeIsLink | NodeIsNoLink
  deriving (Eq, Show)

-- | A node's attributes with the reparse bit set for a link, which names
-- another place, and cleared for any other kind of reparse point, which is
-- the file or folder itself.
reparseAsLink :: NodeLink -> Word32 -> Word32
reparseAsLink link attributes = case link of
  NodeIsLink -> attributes
  NodeIsNoLink -> attributes .&. complement attributeReparsePoint

-- | What a handle open to a node of the way shows of it.
data NodeShown = NodeShown
  { -- | Its attributes, with the reparse bit set for a link alone
    -- ('reparseAsLink').
    shownAttributes :: !Word32,
    -- | The number of names it has.
    shownNames :: !Word32,
    -- | Its owner and DACL, or 'Nothing' where the descriptor could not be
    -- read.
    shownSecurity :: !(Maybe DirSecurity)
  }
  deriving (Eq, Show)

-- | Why a node of the way cannot be trusted, given what its handle shows of
-- it, or 'Nothing' where it can: it is no link, a folder is a directory, the
-- file has one name, and the rule that holds it ('wayRule') passes it.  A
-- directory in the place of the file is no file to trust, and is left to the
-- caller to say what it is.
nodeProblem :: TrustedAccounts -> ConfigWayNode -> NodeShown -> Maybe WayProblem
nodeProblem trust node (NodeShown attributes names security)
  | attributes .&. attributeReparsePoint /= 0 = Just WayLink
  | wantsFolder && attributes .&. attributeDirectory == 0 = Just WayNotFolder
  | isFile && attributes .&. attributeDirectory /= 0 = Nothing
  | isFile && names > 1 = Just (WayNames names)
  | otherwise = WayDistrust <$> maybe (Just UnreadableDescriptor) (wayRule trust node) security
  where
    isFile = case node of
      WayFile _ -> True
      _ -> False
    wantsFolder = not isFile

-- | A file of the system configuration read through the handle a walk to it
-- opened, or why it was not read.
data ConfigFileRead
  = -- | The bytes the file held when the handle that was checked was read.
    ConfigFileRead !ByteString
  | -- | Nothing has the name, and each folder on the way that exists passes
    -- its rule.
    ConfigFileGone
  | -- | A directory has the name, which no file is read from.
    ConfigFileNotAFile
  | -- | The service cannot trust the file, a folder on the way to it, or the
    -- path it was named by, and why.  Nothing of it was read.
    ConfigFileRefused !String
  | -- | The platform checks nothing, so the file is read as any other is.
    ConfigFileUnchecked
  deriving (Eq, Show)

-- | A path of the system configuration as the walk to it takes it, the
-- absolute path of a drive in the form @X:\\a\\b@, or why it cannot be walked,
-- from its text alone: a path that begins with two separators, which is a
-- network or device path, a path with no drive or with only the drive's
-- current folder, or a part that is no name Windows takes as it is written
-- (one with a character no name has, or that ends in a dot or a space, which
-- Windows would drop).  A @\\\\?\\@ prefix is taken off and forward slashes are
-- accepted.  Empty and @.@ parts are removed, and a @..@ part removes the part
-- before it, none at the root, by text, as @GetFullPathName@ does, and
-- opens nothing: the walk opens the path that is left, one name at a time.  A
-- name such as @NUL@ is no device here, since each part is opened as an entry
-- of the folder before it.
walkableConfigPath :: FilePath -> Either String FilePath
walkableConfigPath given
  | Just literal <- stripPrefix "\\\\?\\" given, isDrivePath literal = onDrive literal
  | isDrivePath given = onDrive given
  | length (takeWhile isSeparator given) >= 2 = Left "is a network or device path, and the system configuration is read from a drive"
  | otherwise = Left "is not an absolute path on a drive"
  where
    isSeparator c = c == '\\' || c == '/'
    isDrivePath path = case path of
      letter : ':' : separator : _ -> isAsciiLetter letter && isSeparator separator
      _ -> False
    onDrive path = case path of
      letter : _ : _ : rest -> do
        names <- traverse entryName (reverse (foldl' resolve [] (splitParts rest)))
        Right (letter : ':' : '\\' : intercalate "\\" names)
      _ -> Left "is not an absolute path on a drive"
    splitParts text = case break isSeparator text of
      (part, []) -> [part]
      (part, _ : more) -> part : splitParts more
    resolve names part
      | null part || part == "." = names
      | part == ".." = drop 1 names
      | otherwise = part : names
    entryName name
      | any (`elem` entryNameForbidden) name || any (< ' ') name = Left ("has " <> show name <> " in it, which is no name of a file or folder")
      | endsDroppedByWindows name = Left ("has " <> show name <> " in it, which Windows reads without its trailing dot or space")
      | otherwise = Right name
    endsDroppedByWindows name = case reverse name of
      final : _ -> final == ' ' || final == '.'
      [] -> False

-- | Whether a character is a letter a drive is named by.
isAsciiLetter :: Char -> Bool
isAsciiLetter c = isAsciiLower c || isAsciiUpper c

-- | The characters no name of a file or folder holds besides the separators.
entryNameForbidden :: [Char]
entryNameForbidden = "<>:\"|?*"

-- | Read a file of the system configuration, for a daemon or for an install
-- ('CheckedFor'), and say whether the service can trust it, by a walk that
-- opens each part of the path from its drive's root, each through the handle
-- of the folder before it.  Nothing outside the path is opened: each part is
-- opened by its one name, a link as the link itself, which its attributes
-- then give away and which is refused, and the path is refused by its text
-- where it is a network or device path, before anything is opened, and by a
-- query of the drive's type where the drive is not reported as fixed.  Each
-- part is checked as it is opened, through its own handle, and nothing below
-- a part that fails is opened: the drive's root by 'driveRootDistrust' and
-- each folder above the file's folder by 'ancestorDistrust', the folder that
-- holds the file by 'configFolderDistrust', and the file by
-- 'configFileDistrust' and having one name; the file's bytes are read
-- through its handle only once all of that passes, so that what is checked
-- is what is read, and nothing from a refused file is read.  No account the
-- rules do not trust can rename a part of the path meanwhile, since they
-- refuse it the right to delete the part or an entry of it.  The account
-- that runs the check where it is a daemon's, and the service's own account,
-- are trusted as an owner and as an account that holds a right, and each
-- other account a rule would refuse is asked whether it is a member of
-- Administrators.  The check an install makes ('ForInstall') trusts what the
-- service will and never the account that runs the install as such.  The
-- path of the folder @nova-nix daemon install@ makes, where the machine has
-- one, tells a refusal of that folder from one of another.  A file that
-- another process holds open without sharing it, or whose oplock the read
-- would break, is refused, naming it, and is not waited for.  On POSIX there
-- is no such service, and nothing is checked.
readConfigFileChecked :: CheckedFor -> ConfigPlace -> Maybe FilePath -> FilePath -> IO ConfigFileRead

-- | Why the service refuses the folders above the system configuration
-- folder at the path, the drive's root included, where it does, as it says it
-- of the @nix.conf@ in that folder: the first of them from the root in that
-- an account other than those that may own the system configuration can
-- replace what it holds of, as far as they exist, by the same walk.  On POSIX
-- it is never.
configAboveRefusal :: FilePath -> IO (Maybe String)

-- | What is at the place of a node of the system configuration, itself and
-- not through a link: nothing, an entry of the node's kind with what a
-- handle shows of it, something else, or an entry that could not be opened to
-- look at.  The folder is opened by its path with the access its step needs
-- ('protectConfigFolder').  The file is opened, for reading its owner and
-- list alone since an install never changes it, by its name relative to the
-- handle of its folder, which a walk from the drive's root opened and checked
-- on the way, so that no path is followed to it: where a part of that way is
-- refused or is not there, the file is not looked at and nothing is there,
-- since the part that fails is refused by its own entry and by
-- 'configAboveRefusal'.  Any other failure names the call that failed and the
-- path.  On POSIX the system configuration is not kept in a folder of its own,
-- and nothing is there.
inspectConfigEntry :: ConfigNode -> IO ConfigEntry

-- | Make the system configuration folder at the path, which is not there,
-- with the owner and the protected DACL 'systemConfigFolderSddl' describes,
-- in the one call that makes it, and then open it without following a link
-- and check that it is a directory owned by Administrators before it is
-- used.  The folder's parent must exist, and a name anything already has
-- fails with an 'System.IO.Error.isAlreadyExistsError' exception, so that a
-- folder made after the install looked is never taken for the install's.  A
-- name that is not the folder just made, since another has replaced it, is a
-- user error, and it is left as it is.  On POSIX it does nothing.
createSystemConfigFolder :: FilePath -> IO ()

-- | A node's owner and DACL as they were read, with the flags that say
-- whether the list takes entries from the folder above, to put them back.
-- Only 'protectConfigFolder' makes one, so it holds a descriptor Windows wrote.
newtype SavedSecurity = SavedSecurity ByteString
  deriving (Eq, Show)

-- | No owner and list: what 'protectConfigFolder' answers where there is none
-- to keep, as on POSIX, and putting it back changes nothing.
noSavedSecurity :: SavedSecurity
noSavedSecurity = SavedSecurity BS.empty

-- | Give the system configuration folder at the path, which is there, the
-- owner and the protected DACL 'systemConfigFolderSddl' describes, keeping
-- what it holds, and answer the owner and list it had.  The folder is opened
-- once, without following a link, and what it shows is held to
-- 'configNodeRefusals' through that handle before its security is set through
-- it, so that a folder swapped since the install looked is refused as it
-- would have been.  The folder is the one install makes, at the place Windows
-- names for ProgramData, and its folders above are checked by the walk
-- ('configAboveRefusal') before.  No entry of the list is passed on to what
-- the folder holds, whose inherited entries Windows freezes as its own.  A
-- refusal is a user error naming the folder.  On POSIX it does nothing.
protectConfigFolder :: FilePath -> IO SavedSecurity

-- | Put back the owner and DACL a folder had before 'protectConfigFolder'
-- gave it those of the system configuration folder, exactly, flags included,
-- the owner too where it is one the process could not assign itself, such as
-- SYSTEM, for which the process enables the privilege that allows it for that
-- one call.  A folder that no longer has the owner and list
-- 'protectConfigFolder' gave it is left as it is, and is said to have changed.
-- On POSIX it does nothing.
restoreConfigFolder :: FilePath -> SavedSecurity -> IO ()

-- | A store directory's owner and DACL as they were read, and whether it
-- carried the Low mandatory label, to put them back after
-- 'resetStoreDirectory'.  Only that makes one, so it holds a descriptor
-- Windows wrote.  The label is kept by its level alone: a directory that
-- had the Low level keeps the label the reset wrote, and one that had no
-- label or another level has it taken away.
data SavedStore = SavedStore !SavedSecurity !Bool
  deriving (Eq, Show)

-- | No owner and list: what 'resetStoreDirectory' answers where there is
-- none to keep, as on POSIX, and putting it back changes nothing.
noSavedStore :: SavedStore
noSavedStore = SavedStore noSavedSecurity False

-- | The owner and DACL a store's directory has once 'resetStoreDirectory'
-- has written it for these build accounts' groups, in the order the
-- install finds their local groups, as Windows reads them back
-- ('parseSecurityDescriptor'): Administrators as the owner, and the entries
-- 'accessSddl' gives the directory of a service's store that has these
-- groups.
storeDirectorySecurity :: [Sid] -> DirSecurity
storeDirectorySecurity builders = DirSecurity (Just administratorsSid) (Just (map grantEntry (accessGrants (storeAccountsFor novaNixServiceSid builders) StoreAccess)))

-- | Whether a store's directory has the owner and DACL an install gives it
-- for these build accounts' groups ('storeDirectorySecurity'), or those
-- without the entry of the builds' containers' capability, as a store
-- handed to a service that lacks that grant has them: the service refuses
-- to build in such a store ('storeLacks'), and an uninstall hands its
-- directory back as it does the other, so that no entry for a deleted group
-- and no Low label is left on it.
installedStoreDirectory :: [Sid] -> DirSecurity -> Bool
installedStoreDirectory builders found = found `elem` [given, withoutCapability given]
  where
    given = storeDirectorySecurity builders
    withoutCapability (DirSecurity owner dacl) = DirSecurity owner (filter (not . grantsCapability) <$> dacl)

-- | What a store's directory has now: its owner and DACL as Windows reads
-- them back and whether it carries the Low mandatory label, or 'Nothing'
-- where there is no such directory or it cannot be read.  On POSIX it is
-- 'Nothing'.
readStoreDirectory :: FilePath -> IO (Maybe (DirSecurity, Bool))

-- | Give the store's directory, which is there, the owner and the protected
-- DACL and the Low label that 'storeDirectorySecurity' describes for these
-- build accounts' groups, in one call through a handle opened without
-- following a link, and answer what it had.  The entries of other accounts
-- and a label it had are replaced, as a store's directory the service makes
-- has exactly these, so that a store made before a group, or before the
-- label, has the layout of one made after.  Nothing is passed on to what the
-- directory holds.  A link, or a node that is no directory, is a user error
-- naming it.  On POSIX it does nothing.
resetStoreDirectory :: FilePath -> [Sid] -> IO SavedStore

-- | Put back the owner, the DACL and the label a store's directory had
-- before 'resetStoreDirectory' wrote it for these build accounts' groups,
-- the owner too where it is one the process could not assign itself, for
-- which the process enables the privilege that allows it for that one call.
-- A directory that no longer has what 'resetStoreDirectory' gave it is left
-- as it is, and the failure says it has changed.  On POSIX it does nothing.
restoreStoreDirectory :: FilePath -> [Sid] -> SavedStore -> IO ()

-- | Take from a store's directory the entries of the build accounts' groups
-- with these SIDs, the entry of the builds' containers' capability and the
-- Low label, which 'resetStoreDirectory' gave it for them, so that it is
-- the directory of a store that names no group: the owner Administrators
-- and the entries of the service, SYSTEM, Administrators and Users.  A
-- directory with what 'resetStoreDirectory' gave it for these groups, or
-- that without the capability's entry ('installedStoreDirectory'), is
-- handed back, and one with anything else is left as it is, and the failure
-- says it has changed.  Nothing is passed on to what the directory
-- holds.  On POSIX it does nothing.
handBackStoreDirectory :: FilePath -> [Sid] -> IO ()

#if defined(mingw32_HOST_OS)

readConfigFileChecked checkedFor place installed given = case walkableConfigPath given of
  Left why -> pure (ConfigFileRefused (given <> " " <> why <> ", so it cannot be trusted " <> trustedAs place))
  Right full -> case configWay installed full >>= walkSteps of
    Nothing -> pure (ConfigFileRefused (full <> " is not a file in a folder on a drive, so it cannot be trusted " <> trustedAs place))
    Just steps -> do
      outcome <- try (walkWay checkedFor place full steps ReadsData (readFileOf full))
      pure $ case outcome of
        Left err -> ConfigFileRefused (full <> " could not be checked (" <> show (err :: IOException) <> "), so it cannot be trusted " <> trustedAs place)
        Right (WayRefused refusal) -> ConfigFileRefused refusal
        Right WayEndedAt -> ConfigFileGone
        Right (WayArrived result) -> result

configAboveRefusal folder = case walkableConfigPath (folder </> configFileName) of
  Left why -> pure (Just (folder <> " " <> why <> ", so " <> configFileName <> " in it cannot be trusted " <> trustedAs SystemConfigFile))
  Right full -> case configWay Nothing full of
    Just nodes | Just steps <- walkSteps (filter isAbove nodes) -> do
      outcome <- try (walkWay ForInstall SystemConfigFile full steps ReadsNothing (\_ _ -> pure ()))
      pure $ case outcome of
        Left err -> Just (full <> " could not be checked (" <> show (err :: IOException) <> "), so it cannot be trusted " <> trustedAs SystemConfigFile)
        Right (WayRefused refusal) -> Just refusal
        Right _ -> Nothing
    _ -> pure Nothing
  where
    isAbove node = case node of
      WayAbove _ -> True
      _ -> False

-- | The file a walk arrived at, which passed its rule: its bytes, read
-- through its handle, or that it is a directory.
readFileOf :: FilePath -> Node -> NodeShown -> IO ConfigFileRead
readFileOf full handle shown
  | shownAttributes shown .&. attributeDirectory /= 0 = pure ConfigFileNotAFile
  | otherwise = ConfigFileRead <$> nodeContents full handle

-- | The first part of a walk: the drive's root, with the letter it is
-- opened by.
data WalkRoot = WalkRoot !Char !ConfigWayNode

-- | A part of a walk below the root: the name it is opened by in the folder
-- before it.
data WalkEntry = WalkEntry !FilePath !ConfigWayNode

-- | The parts of a walk, from the nodes of a way: the drive's root, which
-- comes first, and the entries below it; or 'Nothing' where the nodes do not
-- begin with a drive's root.
walkSteps :: [ConfigWayNode] -> Maybe (WalkRoot, [WalkEntry])
walkSteps nodes = case nodes of
  root : rest | letter : _ <- wayPath root -> Just (WalkRoot letter root, map entryOf rest)
  _ -> Nothing
  where
    entryOf node = WalkEntry (Windows.takeFileName (wayPath node)) node

-- | What a walk came to: a part of the way cannot be trusted, and why; a part
-- is not there, so nothing below it is either, and every part above it passed;
-- or every part passed, and what the action did with the last.
data WayEnd a = WayRefused !String | WayEndedAt | WayArrived !a

-- | Walk the nodes of a way to the file at the full path, from the drive's
-- root: open each part through the handle of the one before it
-- ('withWalkRoot', 'withWalkEntry'), check it by the rule that holds it
-- through its own handle, and open the next only where it passes; the last is
-- opened as the last open says, and the action runs on it with what its
-- handle shows of it, while every folder above it is held open.
walkWay :: CheckedFor -> ConfigPlace -> FilePath -> (WalkRoot, [WalkEntry]) -> LastOpen -> (Node -> NodeShown -> IO a) -> IO (WayEnd a)
walkWay checkedFor place full (WalkRoot letter rootNode, entries) reach action = do
  start <- startingTrust checkedFor <$> tokenUserSid
  let checking node handle onPassed = do
        shown <- shownBy (wayPath node) handle
        trust <- trustFor start node shown
        case nodeProblem trust node shown of
          Just problem -> pure (WayRefused (wayMessage place full node problem))
          Nothing -> onPassed shown
      continuing handle shown rest = case rest of
        [] -> WayArrived <$> action handle shown
        entry : more -> below handle (entry :| more)
      below parent (WalkEntry name node :| rest) = do
        opening <- withWalkEntry parent name (if null rest then reach else ReadsNothing) $ \handle ->
          checking node handle $ \shown -> continuing handle shown rest
        pure (ended node opening)
  opening <- withWalkRoot letter $ \handle -> checking rootNode handle $ \shown -> continuing handle shown entries
  pure (ended rootNode opening)
  where
    ended node opening = case opening of
      NodeOpened end -> end
      NodeAbsent -> WayEndedAt
      NodeBusy -> WayRefused (wayMessage place full node WayBusy)
      NodeDenied -> WayRefused (wayMessage place full node WayDenied)
      NodeLinked -> WayRefused (wayMessage place full node WayLink)
      NodeNotLocal -> WayRefused (wayMessage place full node WayNotLocal)

-- | The accounts the rule of a node trusts: those the check starts with
-- ('startingTrust'), and each account asked about that the rule would refuse
-- the node for, until it refuses for none left to ask about.
trustFor :: TrustedAccounts -> ConfigWayNode -> NodeShown -> IO TrustedAccounts
trustFor start node shown = case shownSecurity shown of
  Nothing -> pure start
  Just security -> trustFound accountStanding (\trust -> wayRule trust node security) start

foreign import ccall safe "nn_winfs.h nn_account_is_administrator"
  c_nn_account_is_administrator :: CWString -> Ptr CInt -> Ptr CString -> IO ErrCode

-- | What Windows says of an account: whether it is a member of Administrators,
-- as it computes the groups of a logon of it, or that it could not say, which
-- is no yes.
accountStanding :: Sid -> IO Standing
accountStanding sid =
  withCWString (T.unpack (sidText sid)) $ \cSid -> alloca $ \memberOut -> alloca $ \failedOut -> do
    code <- c_nn_account_is_administrator cSid memberOut failedOut
    if code /= 0
      then (\called -> UnaskedAccount (called <> " failed with Win32 error " <> show code)) <$> failedCall "nn_account_is_administrator" failedOut
      else (\member -> if member /= 0 then AdministratorAccount else OrdinaryAccount) <$> peek memberOut

foreign import ccall unsafe "nn_winfs.h nn_paths_equal"
  c_nn_paths_equal :: CWString -> CWString -> Ptr CInt -> Ptr CString -> IO ErrCode

-- | Whether two names are spelled alike without regard to case, as Windows
-- compares the names of a volume's entries.
namesEqual :: String -> String -> IO Bool
namesEqual left right =
  withCWString left $ \cLeft -> withCWString right $ \cRight -> alloca $ \equalOut -> alloca $ \failedOut -> do
    code <- c_nn_paths_equal cLeft cRight equalOut failedOut
    when (code /= 0) $ do
      called <- failedCall "nn_paths_equal" failedOut
      failWith called code
    (/= 0) <$> peek equalOut

-- | What a handle open to a node shows of it: its attributes with the reparse
-- bit for a link alone, the number of its names, and its owner and DACL.
shownBy :: FilePath -> Node -> IO NodeShown
shownBy path node = do
  info <- nodeInfo path node
  link <- nodeIsLink path node
  descriptor <- nodeSecurity path node
  pure (NodeShown (reparseAsLink link (niAttributes info)) (niNames info) (parseSecurityDescriptor descriptor))

inspectConfigEntry node = case node of
  ConfigFolder path -> withNodeAtOpening path (foundThrough node) >>= settleFolder
  ConfigFile path -> inspectConfigFile path
  where
    settleFolder opening = pure $ case opening of
      NodeAbsent -> ConfigAbsent
      NodeBusy -> ConfigUnopened HeldOpen
      NodeDenied -> ConfigUnopened AccessDenied
      NodeLinked -> ConfigBlocked
      NodeNotLocal -> ConfigBlocked
      NodeOpened found -> maybe ConfigBlocked ConfigPresent found

-- | The system configuration file at the path, looked at through the handle
-- of its folder at the end of a walk that checks each part of the way to it.
inspectConfigFile :: FilePath -> IO ConfigEntry
inspectConfigFile file = case walkableConfigPath file >>= note . configWay Nothing of
  Right (name, steps) -> do
    reached <- walkWay ForInstall SystemConfigFile file steps ReadsNothing (\folder _ -> settle <$> withFileLook file folder name (foundThrough (ConfigFile file)))
    pure $ case reached of
      WayArrived entry -> entry
      _ -> ConfigAbsent
  Left _ -> pure ConfigAbsent
  where
    note way = case way of
      Just nodes | WayFile named : folderWay <- reverse nodes, Just steps <- walkSteps (reverse folderWay) -> Right (Windows.takeFileName named, steps)
      _ -> Left "has no folder on a drive"
    settle looked = case looked of
      FileAbsent -> ConfigAbsent
      FileDenied -> ConfigUnopened AccessDenied
      FileLooked found -> maybe ConfigBlocked ConfigPresent found

-- | What a handle open to the node of the system configuration at its path
-- shows of it, or 'Nothing' where it is a link or not of the node's kind.
foundThrough :: ConfigNode -> Node -> IO (Maybe ConfigFound)
foundThrough node handle = do
  shown <- shownBy path handle
  if blocked (shownAttributes shown) then pure Nothing else Just <$> found shown
  where
    path = configNodePath node
    fits attributes = case node of
      ConfigFolder _ -> attributes .&. attributeDirectory /= 0
      ConfigFile _ -> attributes .&. attributeDirectory == 0
    blocked attributes = attributes .&. attributeReparsePoint /= 0 || not (fits attributes)
    found shown = do
      security <- maybe (ioError (userError (path <> " " <> unreadableNode))) pure (shownSecurity shown)
      neighbours <- case node of
        ConfigFolder _ -> folderNeighbours path handle
        ConfigFile _ -> pure []
      let nodeRule trust = case node of
            ConfigFolder _ -> configFolderDistrust trust security
            ConfigFile _ -> configFileDistrust trust security
      trust <- trustFound accountStanding nodeRule noTrustedAccounts >>= askedAbout (mapMaybe snd neighbours)
      pure (ConfigFound security (shownNames shown) neighbours trust)

-- | The trusted accounts with each of the accounts given asked about that
-- they do not already trust or know, so that the rule for the entries of a
-- folder, which lists them all, says of each.
askedAbout :: [Sid] -> TrustedAccounts -> IO TrustedAccounts
askedAbout accounts trust = foldM learn trust accounts
  where
    learn known sid
      | ownsConfig known sid || isJust (lookup sid (taAsked known)) = pure known
      | otherwise = (\standing -> known {taAsked = (sid, standing) : taAsked known}) <$> accountStanding sid

-- | Each entry of the folder other than the system configuration file, by
-- its path, with its owner, which is read through a handle opened by the file
-- ID the folder listed, for reading alone, so that it is the entry that was
-- listed and any account that may look at it can be asked.  An entry that
-- cannot be opened has no owner here.  The system file is named without
-- regard to case, as the volume names its entries.
folderNeighbours :: FilePath -> Node -> IO [(FilePath, Maybe Sid)]
folderNeighbours folder handle = do
  children <- nodeChildren folder handle
  others <- filterM (fmap not . namesEqual configFileName . childName) children
  traverse owned others
  where
    owned child = do
      let entry = folder </> childName child
      owner <- withChildNodeRead handle child (\node -> (\bytes -> parseSecurityDescriptor bytes >>= dsOwner) <$> nodeSecurity entry node)
      pure (entry, fromRight Nothing owner)

-- | The size to which a copy of a saved security descriptor is aligned: a
-- descriptor's access control list is read as 16-bit words and its
-- identifiers as 32-bit ones, so 8 is aligned for either.
descriptorAlignment :: Int
descriptorAlignment = 8

createSystemConfigFolder path = do
  createDirectorySddl path systemConfigFolderSddl
  withNodeAt path $ \handle -> do
    found <- foundThrough (ConfigFolder path) handle
    case found of
      Nothing -> ioError (userError (path <> " is not the folder that was just made, since it is a link or not a folder; it is left as it is"))
      Just seen
        | dsOwner (cfSecurity seen) /= Just administratorsSid -> ioError (userError (path <> " is not the folder that was just made, since another account owns it; it is left as it is"))
        | otherwise -> pure ()

foreign import ccall safe "nn_winfs.h nn_node_restore_security"
  c_nn_node_restore_security :: HANDLE -> Ptr () -> CULong -> Ptr CString -> IO ErrCode

protectConfigFolder path = withNodeAt path $ \handle -> do
  found <- foundThrough (ConfigFolder path) handle
  case found of
    Nothing -> ioError (userError (path <> " is a link, or not a folder, and is not given the owner and access list of the system configuration folder"))
    Just seen -> case configNodeRefusals (ConfigFolder path) seen of
      [] -> do
        before <- nodeSecurity path handle
        withSddlDescriptor systemConfigFolderSddl (setNodeSecurity path handle)
        pure (SavedSecurity before)
      refusal : _ -> ioError (userError refusal)

restoreConfigFolder path (SavedSecurity saved)
  | BS.null saved = pure ()
  | otherwise = withNodeAt path $ \handle@(Node raw) -> do
      now <- parseSecurityDescriptor <$> nodeSecurity path handle
      if now == Just systemConfigFolderSecurity
        then putBackSecurity path raw saved
        else ioError (userError (path <> " no longer has the owner and access list the install gave it, so its old ones are not put back"))

-- | Put the owner and DACL of a descriptor 'nodeSecurity' read back on the
-- node whose handle is given, flags included, or the DACL alone where the
-- descriptor names no owner.  The call waits for another process that holds
-- an oplock on the node as long as 'setNodeSecurity' does.
putBackSecurity :: FilePath -> HANDLE -> ByteString -> IO ()
putBackSecurity path raw saved = BSU.unsafeUseAsCStringLen saved $ \(source, size) -> case toIntegralSized size of
  Nothing -> ioError (userError (path <> " has a saved owner and access list too long to put back"))
  Just wanted -> allocaBytesAligned size descriptorAlignment $ \copy -> do
    copyBytes copy (castPtr source) size
    nodeCall path "nn_node_restore_security" (c_nn_node_restore_security raw copy wanted)

foreign import ccall unsafe "nn_winfs.h nn_node_clear_label"
  c_nn_node_clear_label :: HANDLE -> Ptr CString -> IO ErrCode

readStoreDirectory dir = either (const Nothing) Just <$> (try (storeSecurity dir) :: IO (Either IOException (DirSecurity, Bool)))

resetStoreDirectory dir builders = withNodeAt dir $ \handle -> do
  info <- nodeInfo dir handle
  case nodeKind (niAttributes info) of
    LeafNode -> ioError (userError (dir <> " is a link, or not a directory, and is not given the owner and access list of a store's directory"))
    DirectoryNode -> do
      (_, labelled) <- storeSecurity dir
      before <- nodeSecurity dir handle
      withSddlDescriptor (storeDirectorySddl builders) (setNodeSecurity dir handle)
      pure (SavedStore (SavedSecurity before) labelled)

restoreStoreDirectory dir builders (SavedStore (SavedSecurity saved) labelled)
  | BS.null saved = pure ()
  | otherwise = whereGiven dir builders "its old ones are not put back" $ \(Node raw) -> do
      putBackSecurity dir raw saved
      unless labelled (nodeCall dir "nn_node_clear_label" (c_nn_node_clear_label raw))

handBackStoreDirectory dir builders = whereGiven dir builders "it is not handed back" $ \handle@(Node raw) -> do
  withSddlDescriptor (storeDirectorySddl []) (setNodeSecurity dir handle)
  nodeCall dir "nn_node_clear_label" (c_nn_node_clear_label raw)

containerListingChanges way dirs = runExceptT (concat <$> traverse changing dirs)
  where
    changing dir = ExceptT (fmap (\changes -> [dir | changes]) <$> listingOnDirectory way ListingPreview dir)

changeContainerListing way dirs = runExceptT (traverse_ (\dir -> ExceptT (fmap (const ()) <$> listingOnDirectory way ListingApply dir)) dirs)

-- | Whether a pass over a directory writes its change or only finds it.
data ListingPass
  = -- | It writes nothing.
    ListingPreview
  | -- | It writes the change.
    ListingApply
  deriving (Eq, Show)

-- | Change the list of the directory at the path as the way given says and
-- the pass given allows, and answer whether the list changes, or why it
-- cannot be: the directory is opened once, for the rights to read its
-- attributes and its list and to change the list, and what is read is what
-- is written, with the flags of the list and every entry of it as they were.  A directory that is not
-- there does not change, except that one an install gave the entry to as it
-- looked is a failure of the install.
listingOnDirectory :: ListingWay -> ListingPass -> FilePath -> IO (Either String Bool)
listingOnDirectory way pass dir = do
  opened <- try (withNodeAtAs (accessReadAttributes .|. accessReadControl .|. writeDac) dir through)
  pure $ case opened of
    Right outcome -> outcome
    Left failure
      | isDoesNotExistError failure -> notThere
      | otherwise -> Left (dir <> ": " <> displayException (failure :: IOException))
  where
    notThere
      | way == GivingListing && pass == ListingApply = Left (dir <> " is not there, though it was when the install looked")
      | otherwise = Right False
    edit = case way of
      GivingListing -> addContainerListing
      TakingListingOff -> removeContainerListing
    through handle = do
      info <- nodeInfo dir handle
      case nodeKind (niAttributes info) of
        LeafNode -> pure (Left (dir <> " is a link, or not a directory, so the containers of a build cannot be given the right to list it"))
        DirectoryNode -> editNodeList edit pass dir handle

-- | Change the list of an open node as the function given says and the pass
-- given allows, and answer whether the list changes, or why it cannot be:
-- what is read through the handle is what is written, with the flags of the
-- list and every other entry of it as they were.
editNodeList :: (ByteString -> Either String ListingEdit) -> ListingPass -> FilePath -> Node -> IO (Either String Bool)
editNodeList edit pass path handle@(Node raw) = do
  descriptor <- nodeSecurity path handle
  case edit descriptor of
    Left reason -> pure (Left (path <> " " <> reason))
    Right ListingKept -> pure (Right False)
    Right (ListingWritten written) -> do
      when (pass == ListingApply) (putBackSecurity path raw written)
      pure (Right True)

letServiceReadLink link = either unread void <$> try (tryNodeAtAs (accessReadAttributes .|. accessReadControl .|. writeDac) link through >>= either (failNode link) pure)
  where
    unread :: IOException -> Either String ()
    unread = Left . displayException
    through handle = do
      volume <- nodeVolume link handle
      isLink <- isLinkNode link handle
      case volume of
        RemoteVolume -> pure (Left (link <> " is on a share of a file server, which the service opens as the computer and not as you"))
        _
          | isLink -> editNodeList addLinkReading ListingApply link handle
          | otherwise -> pure (Left (link <> " is not a link"))

-- | Run an action on the store's directory, open without following a link,
-- where it still has the owner and access list 'resetStoreDirectory' gave
-- it for these groups, with or without the entry of the builds' containers'
-- capability ('installedStoreDirectory'), and fail, saying what is not done,
-- where it has not.
whereGiven :: FilePath -> [Sid] -> String -> (Node -> IO ()) -> IO ()
whereGiven dir builders notDone use = withNodeAt dir $ \handle -> do
  now <- parseSecurityDescriptor <$> nodeSecurity dir handle
  if maybe False (installedStoreDirectory builders) now
    then use handle
    else ioError (userError (dir <> " no longer has the owner and access list the install gave it, so " <> notDone))

-- | The descriptor, in SDDL, 'resetStoreDirectory' gives a store's directory
-- for these build accounts' groups: the owner Administrators, and what
-- 'accessSddl' writes for a service's store that has them.
storeDirectorySddl :: [Sid] -> Text
storeDirectorySddl builders = "O:" <> sidText administratorsSid <> accessSddl (storeAccountsFor novaNixServiceSid builders) StoreAccess

#else

readConfigFileChecked _ _ _ _ = pure ConfigFileUnchecked

configAboveRefusal _ = pure Nothing

inspectConfigEntry _ = pure ConfigAbsent

createSystemConfigFolder _ = pure ()

protectConfigFolder _ = pure noSavedSecurity

restoreConfigFolder _ _ = pure ()

readStoreDirectory _ = pure Nothing

resetStoreDirectory _ _ = pure noSavedStore

restoreStoreDirectory _ _ _ = pure ()

handBackStoreDirectory _ _ = pure ()

containerListingChanges _ _ = pure (Right [])

changeContainerListing _ _ = pure (Right ())

letServiceReadLink _ = pure (Right ())

#endif

-- ---------------------------------------------------------------------------
-- The list access of a build's container
-- ---------------------------------------------------------------------------

-- | The rights the capability every build's container holds
-- ('storeCapability') is given on each directory on the way to the
-- directory a build runs in, which are to list it and nothing else:
-- @FILE_LIST_DIRECTORY@, @FILE_READ_ATTRIBUTES@ and @SYNCHRONIZE@ (winnt.h).
-- The programs of a build look up each part of a path by listing the
-- directory that holds it, and a container that may not list that directory
-- fails the lookup, and the program with it.  A container holds the
-- capability and not the group of all containers, which a less privileged
-- container is not in, so what the account's own entries grant is not
-- enough.
containerListing :: Word32
containerListing = 0x1 .|. 0x80 .|. 0x100000

-- | The grant that gives the capability 'containerListing': an entry that
-- applies to the directory itself and is passed to nothing it holds, as an
-- entry of its own beside any other the capability has there.
containerListingGrant :: Grant
containerListingGrant = Grant ItselfAlone containerListing storeCapability

-- | A grant as the bytes an ACL holds it as: an @ACCESS_ALLOWED_ACE@
-- (winnt.h), which is its header, its access mask and the account's SID.  A
-- SID is a few dozen bytes, so the size fits the entry's 16-bit field.
grantBytes :: Grant -> ByteString
grantBytes (Grant inheritance rights sid) = BS.concat [BS.pack [accessAllowedType, inheritanceFlags inheritance], littleEndian16 (fromIntegral size), littleEndian32 rights, account]
  where
    account = sidBytes sid
    size = aceHeaderSize + accessMaskBytes + BS.length account

-- | The size of the access mask of an entry (winnt.h's @ACCESS_MASK@).
accessMaskBytes :: Int
accessMaskBytes = 4

-- | A 16-bit and a 32-bit number as the bytes a descriptor holds it as, the
-- least significant first.
littleEndian16 :: Word16 -> ByteString
littleEndian16 value = BS.pack [fromIntegral (value `shiftR` shiftBits) | shiftBits <- [0, bitsPerByte]]

littleEndian32 :: Word32 -> ByteString
littleEndian32 value = BS.pack [fromIntegral (value `shiftR` shiftBits) | shiftBits <- [0, bitsPerByte, 2 * bitsPerByte, 3 * bitsPerByte]]

-- | Bits in a byte.
bitsPerByte :: Int
bitsPerByte = 8

-- | Whether an entry gives a grant's account the grant's rights on the node
-- it is on: an allow entry for the account that grants them all and applies
-- to the node itself, which an entry that only what a directory holds
-- inherits does not.
givesOnNode :: Grant -> AclEntry -> Bool
givesOnNode (Grant _ rights account) entry = case entry of
  AllowEntry flags given sid -> sid == account && given .&. rights == rights && flags .&. inheritOnlyAce == 0
  _ -> False

-- | What the list of a node is changed to by adding an entry
-- ('addContainerListing', 'addLinkReading') or taking one off
-- ('removeContainerListing').
data ListingEdit
  = -- | Nothing: the list is as it is asked to be.
    ListingKept
  | -- | The security descriptor to write to it, as bytes: a descriptor of
    -- the list alone, which leaves the owner as it is, with every entry
    -- the list held as it was, and the list protected where it was.
    ListingWritten !ByteString
  deriving (Eq, Show)

-- | Give the containers list access on a directory whose security
-- descriptor is given in the self-relative form the kernel reads it in: an
-- entry that gives their capability the rights 'containerListing' on the
-- directory itself is put after the entries the list holds of its own and
-- before the ones it inherited, as Windows orders a list, none of which
-- changes, where no entry of the list already lets the containers list the
-- directory.  A reason, to follow the directory's path, where the bytes are
-- no descriptor, or the directory has no list, which a new entry would turn
-- from a list that lets every account in into one that lets only the
-- accounts it names.
addContainerListing :: ByteString -> Either String ListingEdit
addContainerListing = addGrant containerListingGrant

-- | Add a grant to the list of a node, given its descriptor, as
-- 'addContainerListing' says.
addGrant :: Grant -> ByteString -> Either String ListingEdit
addGrant grant = editDacl $ \entries ->
  if any (maybe False (givesOnNode grant) . entryIn) entries
    then Nothing
    else
      let (explicit, inherited) = break (maybe False entryInherited . entryIn) entries
       in Just (explicit <> [grantBytes grant] <> inherited)

-- | Take the access 'addContainerListing' gives off a directory whose
-- security descriptor is given: every entry that is exactly the one it
-- puts there, and no other, so that an entry for the capability that
-- something else made, and every entry of an account, stay where they are.
-- A reason as 'addContainerListing' gives one.
removeContainerListing :: ByteString -> Either String ListingEdit
removeContainerListing = editDacl $ \entries ->
  if listing `elem` entries
    then Just (filter (/= listing) entries)
    else Nothing
  where
    listing = grantBytes containerListingGrant

-- | Change the entries of the list of a self-relative security descriptor,
-- which are given as the bytes they are stored in, with the function given,
-- or 'Nothing' for no change.  The descriptor written has the list alone and
-- the control flags that say it is protected or inherited, so that it puts
-- the list back as it was with the change.
editDacl :: ([ByteString] -> Maybe [ByteString]) -> ByteString -> Either String ListingEdit
editDacl change descriptor = do
  revision <- maybe (Left unreadableNode) Right (byteAt 0 descriptor)
  control <- maybe (Left unreadableNode) Right (word16At 2 descriptor)
  offset <- maybe (Left unreadableNode) Right (word32At 16 descriptor)
  when (revision /= descriptorRevision || control .&. selfRelative == 0) (Left unreadableNode)
  when (control .&. daclPresent == 0 || offset == 0) (Left noDaclNode)
  let acl = BS.drop (fromIntegral offset) descriptor
  aclRevision <- maybe (Left unreadableNode) Right (byteAt 0 acl)
  entries <- maybe (Left unreadableNode) Right (aclEntryBytes acl)
  case change entries of
    Nothing -> Right ListingKept
    Just changed -> ListingWritten <$> maybe (Left listTooLong) Right (daclDescriptor (control .&. daclKept) aclRevision changed)
  where
    daclKept = daclProtectedFlag .|. daclAutoInherited

-- | What a list that would not fit an ACL, whose size is a 16-bit number, is,
-- as a refusal says it.
listTooLong :: String
listTooLong = "has an access list too long for one more entry"

-- | @SE_DACL_AUTO_INHERITED@ (winnt.h): the list holds entries it took
-- from the directory above.
daclAutoInherited :: Word16
daclAutoInherited = 0x400

-- | A self-relative security descriptor that holds an ACL of the revision
-- and entries given and nothing else, with the control flags given beside
-- the two that say it is self-relative and has a list, or 'Nothing' where
-- the entries are too many or too long for an ACL.
daclDescriptor :: Word16 -> Word8 -> [ByteString] -> Maybe ByteString
daclDescriptor control revision entries = do
  aclSize <- toIntegralSized (aclHeaderSize + sum (map BS.length entries))
  count <- toIntegralSized (length entries)
  let acl = BS.concat ([BS.pack [revision, 0], littleEndian16 aclSize, littleEndian16 count, littleEndian16 0] <> entries)
  pure (BS.concat [BS.pack [descriptorRevision, 0], littleEndian16 (selfRelative .|. daclPresent .|. control), BS.replicate (3 * descriptorOffsetBytes) 0, littleEndian32 descriptorHeaderSize, acl])

-- | The size of a self-relative descriptor's header, which holds the offsets
-- of its owner, group, system access list and DACL, and of one offset.
descriptorHeaderSize :: Word32
descriptorHeaderSize = 20

descriptorOffsetBytes :: Int
descriptorOffsetBytes = 4

-- | The directories above a store's root that hold the entry that lets the
-- containers list them, from the root of the store's volume down to the
-- directory that holds the root, outermost first.  Each is there before an
-- install and is changed in place, nothing else of it, and an uninstall
-- takes the entry off it again.
containerListedAbove :: HandoverLayout -> [FilePath]
containerListedAbove layout = Windows.takeDrive (hlRoot layout) : hlAbove layout

-- | The directories of a store that hold the entry that lets the containers
-- list them, which the install gives where it hands the store over: the
-- root, where it is not the store's directory, whose list 'accessSddl' gives
-- it, and the state directory.  The hand back of the store takes the entry
-- off each of them with every other node's.
containerListedInside :: HandoverLayout -> FilePath -> [FilePath]
containerListedInside layout state = [hlRoot layout | hlRoot layout /= hlStore layout] <> [state]

-- | Whether the entry is given or taken off.
data ListingWay
  = -- | Given where no entry of the list lets the containers list.
    GivingListing
  | -- | Taken off where the list holds it.
    TakingListingOff
  deriving (Eq, Show)

-- | The directories among those given, in their order, whose list the way
-- given would change, or why one cannot be changed: nothing is written.
-- Each directory is opened without following a link, for the right to read
-- and the right to change its list, so that a directory whose list the
-- process may not change is refused before the install changes anything.  A
-- directory that is not there has no list to change and is not among them.  A
-- link, or a node that is no directory, and a list nova-nix cannot read or
-- that is no list, are refused, naming the directory.  On POSIX nothing is
-- changed.
containerListingChanges :: ListingWay -> [FilePath] -> IO (Either String [FilePath])

-- | Give the containers list access on each directory given, or take it off,
-- where the list says so ('containerListingChanges'), each directory opened
-- once and its list read and written through that handle, no entry of it
-- changing but the one.  It stops at the first it cannot change, naming it,
-- and the ones before stay changed.  On POSIX it does nothing.
changeContainerListing :: ListingWay -> [FilePath] -> IO (Either String ())

-- ---------------------------------------------------------------------------
-- The service's reading of a link
-- ---------------------------------------------------------------------------

-- | What the service ('novaNixServiceSid') is given on a link that keeps a
-- path in its store: @FILE_READ_ATTRIBUTES@ and @SYNCHRONIZE@ (winnt.h), with
-- which a link is opened as itself and where it leads is read, and nothing
-- else.
linkReadingGrant :: Grant
linkReadingGrant = Grant ItselfAlone (0x80 .|. 0x100000) novaNixServiceSid

-- | Give the service the right to read a link whose security descriptor is
-- given: its attributes and where it leads.  The entry goes where
-- 'addContainerListing' puts its own, where no entry of the list gives the
-- service that already, and a reason is as it gives one.  A link with no
-- DACL, or a null one, is left as it is, since every account may read it.
addLinkReading :: ByteString -> Either String ListingEdit
addLinkReading descriptor
  | openToAll = Right ListingKept
  | otherwise = addGrant linkReadingGrant descriptor
  where
    openToAll = maybe False (isNothing . dsDacl) (parseSecurityDescriptor descriptor)

-- | Let the service read a link ('addLinkReading'), or say why it is not let,
-- naming the link.  The link is opened once, as itself, and its list read and
-- written through that handle, so nothing changes of the folder it is in or of
-- what it leads to.  Anything but a link is refused, and so is a link on a
-- share of a file server, a mapped drive's among them: the service goes to
-- the server as the computer, so an entry for its account does nothing there.
-- On POSIX it does nothing.
letServiceReadLink :: FilePath -> IO (Either String ())

-- ---------------------------------------------------------------------------
-- Win32 numbers
-- ---------------------------------------------------------------------------

-- | @ERROR_FILE_NOT_FOUND@ and @ERROR_PATH_NOT_FOUND@ (winerror.h), the
-- errors CreateFileW gives when nothing has the name, or a directory on
-- the way to it is missing.
errorFileNotFound, errorPathNotFound :: Word32
errorFileNotFound = 2
errorPathNotFound = 3

-- | @ERROR_INVALID_NAME@ (winerror.h), the error CreateFileW gives for a
-- path holding a name Windows cannot hold, such as one ending in a
-- colon.
errorInvalidName :: Word32
errorInvalidName = 123

-- | @FILE_ADD_FILE@ and @FILE_ADD_SUBDIRECTORY@ (winnt.h), the rights to
-- create a file in a directory and to create a directory in it.
fileAddFile, fileAddSubdirectory :: Word32
fileAddFile = 0x2
fileAddSubdirectory = 0x4

-- ---------------------------------------------------------------------------
-- The Windows access control list
-- ---------------------------------------------------------------------------

-- | A security identifier in the string form ConvertSidToStringSidW
-- writes: @S-1-5-18@ for SYSTEM.  'sidFromText' is the one way to make
-- one, so the text 'accessSddl' writes as an entry's trustee is a SID
-- and nothing more.
newtype Sid = Sid Text
  deriving (Show)

-- | Two SIDs are equal when they name one account.  Only an authority of
-- 2^32 or more has two spellings, its hexadecimal digits in either case,
-- and which case ConvertSidToStringSidW writes them in is undocumented.
instance Eq Sid where
  Sid a == Sid b = T.toLower a == T.toLower b

-- | The order of the texts without regard to case, so that two SIDs compare
-- as equal where they are equal.
instance Ord Sid where
  compare (Sid a) (Sid b) = compare (T.toLower a) (T.toLower b)

-- | A SID from its string form, @S-R-I-S...@: @S@, the revision, which is
-- 1, the identifier authority and one to fifteen subauthorities, joined
-- by @-@.  The authority is a decimal below 2^32, or @0x@ and twelve
-- hexadecimal digits for one of 2^32 or more, and each subauthority a
-- decimal below 2^32, as ConvertSidToStringSidW writes them.  A decimal
-- has no leading zero, so a SID whose authority is below 2^32, SYSTEM's
-- among them, has the one spelling 'accessSddl' compares the user's
-- with.  Anything else, any other character included, is 'Nothing'.
sidFromText :: Text -> Maybe Sid
sidFromText text = do
  rest <- T.stripPrefix sidRevisionPrefix text
  case T.splitOn "-" rest of
    authority : subauthorities@(_ : _)
      | validAuthority authority,
        length subauthorities <= maxSubAuthorities,
        all (canonicalDecimalBelow fieldLimit) subauthorities ->
          Just (Sid text)
    _ -> Nothing
  where
    validAuthority authority =
      canonicalDecimalBelow fieldLimit authority || maybe False wideAuthority (T.stripPrefix "0x" authority)
    -- The form ConvertSidToStringSidW takes only for an authority whose
    -- top 16 of 48 bits are not all zero.
    wideAuthority digits =
      T.length digits == wideAuthorityDigits && T.all isHexDigit digits && T.any (/= '0') (T.take wideHighDigits digits)

-- | A SID's string form, as 'sidFromText' took it.
sidText :: Sid -> Text
sidText (Sid text) = text

-- | Whether text is a decimal below the limit, spelled with no sign,
-- space or leading zero.
canonicalDecimalBelow :: Integer -> Text -> Bool
canonicalDecimalBelow limit digits = case T.uncons digits of
  Just ('0', more) -> T.null more
  Just _
    | T.all isDigit digits, Right (value, unread) <- TR.decimal digits -> T.null unread && value < limit
  _ -> False

-- | A SID's string form up to its identifier authority: @S@ and the
-- revision, @SID_REVISION@ (winnt.h).
sidRevisionPrefix :: Text
sidRevisionPrefix = "S-1-"

-- | @SID_MAX_SUB_AUTHORITIES@ (winnt.h).
maxSubAuthorities :: Int
maxSubAuthorities = 15

-- | The bound of a subauthority, a 32-bit value, and of an authority
-- written in decimal.
fieldLimit :: Integer
fieldLimit = 2 ^ (32 :: Int)

-- | The hexadecimal digits of a 48-bit authority, and of its top 16
-- bits.
wideAuthorityDigits, wideHighDigits :: Int
wideAuthorityDigits = 12
wideHighDigits = 4

-- | The security descriptor, in SDDL, that a directory of the given
-- access is created with on Windows, for the given accounts: a protected
-- DACL (@D:P@) of allow entries.  'StateAccess' grants full control to
-- the service, SYSTEM and Administrators and read and execute to Users,
-- in that order, naming the service once when it is SYSTEM itself, each
-- inherited by files and directories below (@OICI@), as install-nova-nix
-- grants them on @C:\\nix@.  'StoreAccess' grants the same where the
-- accounts have no build accounts' group, so a single-user store is as it
-- always was.  Where they have one, each of those entries applies to the
-- store's directory alone, so what a build makes there takes its token's
-- own default DACL rather than one passed down, and the group, and the
-- capability the container of every build holds ('storeCapability'), each
-- get the right to create files and directories there and nothing else, and
-- the capability the right to list the directory ('containerListing') in an
-- entry of its own, which the check of a store's directory
-- ('securityDistrust') lets through as it does any entry that grants no right
-- that changes the directory.  The
-- directory itself, and nothing it holds, has the Low mandatory label
-- (@S:(ML;;NW;;;LW)@), which lets a process of Low integrity create
-- entries in it that the DACL lets it create.
-- 'RootAccess' grants full control to the service, SYSTEM and Administrators,
-- passed down, and read and execute to Users on the directory itself alone
-- (no inheritance flags), which lists it and passes nothing to what it
-- holds.  'PoolAccess' grants the service, SYSTEM and Administrators what
-- 'RootAccess' does and nothing to Users, 'OwnerAccess' grants full
-- control to the service alone, and 'BuildsAccess' grants what 'StateAccess'
-- does and, where there are build accounts' groups, the right to list the
-- directory to the capability the container of every build holds.
accessSddl :: StoreAccounts -> DirAccess -> Text
accessSddl accounts access = protectedDacl <> foldMap grantSddl (accessGrants accounts access) <> label
  where
    label
      | access == StoreAccess, not (null (saBuilders accounts)) = lowLabelItself
      | otherwise = ""

-- | The security descriptor, in SDDL, that a node of a path of the kind
-- given is given when the path is registered, on Windows: the service as
-- its owner, and a protected DACL of allow entries that grants full
-- control to the service, SYSTEM and Administrators, read and execute to
-- Users and the build accounts' group where there is one, and read
-- access to its own DACL alone to its owner (@OWNER RIGHTS@), which
-- takes the place of the rights an owner otherwise has whatever the DACL
-- says.  Where there is a group, read and execute go to the capability the
-- container of every build holds too ('storeCapability'), since a build in
-- a container reads a path only where both its account and its container
-- are granted.  A directory's entries are inherited below (@OICI@), and a file's
-- or a link's carry no inheritance flags, which Windows would not keep on
-- them.  A build account that made a node, and owns it where the service
-- has not taken it, can then change nothing of it.  The descriptor ends
-- with a system access list that holds no entry, which written with the
-- owner and the DACL, in one call, takes away the Low mandatory label a
-- node a build made carries, so that there is no moment at which a path's
-- node is readable by Users and still labelled.
validPathSddl :: StoreAccounts -> ValidNode -> Text
validPathSddl accounts node =
  "O:" <> sidText (saService accounts) <> protectedDacl <> foldMap grantSddl (validPathGrants accounts node) <> noLabel

-- | The grants of the DACL of a node of a registered path of the kind given
-- ('validPathSddl'), in the order the DACL holds them.
validPathGrants :: StoreAccounts -> ValidNode -> [Grant]
validPathGrants accounts node =
  map (Grant inheritance fileAllAccess) (trustedAccounts accounts)
    <> [Grant inheritance readAndExecute usersSid]
    <> [Grant inheritance readAndExecute builders | builders <- saBuilders accounts]
    <> [Grant inheritance readAndExecute storeCapability | not (null (saBuilders accounts))]
    <> [Grant inheritance readControl ownerRightsSid]
  where
    inheritance = validInheritance node

-- | How a registered path's node passes its entries on: a directory's to
-- what it holds, and a file's or a link's not at all.
validInheritance :: ValidNode -> Inheritance
validInheritance node = case node of
  ValidDirectory -> PassedDown
  ValidLeaf -> ItselfAlone

-- | The security descriptor, in SDDL, that a build directory is given when
-- a slot is to build in it, for the account nova-nix runs as and the
-- slot's build: a protected DACL (@D:P@) that grants full control to the
-- service, then to the build's logon session and then to its container
-- where it runs in one, and read control alone to OWNER RIGHTS, each
-- inherited by what is made below (@OICI@), and nothing to anyone else,
-- SYSTEM, Administrators and the slot's account included, and the Low
-- mandatory label, which the directory and what is
-- made below it carry ('lowLabelPassedDown'), which a process of Low
-- integrity needs to write there.  What the build makes is owned by the
-- slot's account, whose owner's right to rewrite an access list holds
-- unless an entry for OWNER RIGHTS is there, so that entry is what keeps
-- another logon of the account from changing the lists of what the build
-- makes while it runs, and from reading it.  The directory names no owner,
-- which stays the service's.
slotDirSddl :: Sid -> SlotIdentity -> Text
slotDirSddl service slot = protectedDacl <> foldMap grantSddl grants <> lowLabelPassedDown
  where
    grants =
      [Grant PassedDown fileAllAccess service, Grant PassedDown fileAllAccess (siLogon slot)]
        <> [Grant PassedDown fileAllAccess container | container <- maybeToList (siContainer slot)]
        <> [Grant PassedDown readControl ownerRightsSid]

-- | The security descriptor, in SDDL, that a file 'createTrustedFile'
-- makes is created with on Windows, for the account nova-nix runs as: a
-- protected DACL that grants full control to that account, SYSTEM and
-- Administrators, as a store directory does ('trustedSids'), and nothing
-- to anyone else, with no inheritance flags, which Windows would not keep
-- on a file.
trustedFileSddl :: Sid -> Text
trustedFileSddl service = protectedDacl <> foldMap grantSddl (trustedFileGrants service)

-- | Each entry of the DACL 'trustedFileSddl' describes.
trustedFileGrants :: Sid -> [Grant]
trustedFileGrants = map (Grant ItselfAlone fileAllAccess) . trustedSids

-- | The entries of the DACL 'trustedFileSddl' describes, as Windows reads
-- them back ('parseSecurityDescriptor').
trustedFileEntries :: Sid -> [AclEntry]
trustedFileEntries = map grantEntry . trustedFileGrants

-- | The security descriptor, in SDDL, that the file holding the build
-- accounts' passwords is created with on Windows: owned by Administrators,
-- with a protected DACL that grants full control to SYSTEM and
-- Administrators, read access to the service ('novaNixServiceSid'), and
-- nothing to any other account, with no inheritance flags, which Windows
-- would not keep on a file.  The owner is named because a file with none
-- is owned by its creator, whose own account would then keep the owner's
-- implicit right to change the list; an elevated token holds
-- Administrators as a group it may own objects as, so Windows accepts it.
passwordFileSddl :: Text
passwordFileSddl =
  "O:"
    <> sidText administratorsSid
    <> protectedDacl
    <> foldMap
      grantSddl
      [ Grant ItselfAlone fileAllAccess localSystemSid,
        Grant ItselfAlone fileAllAccess administratorsSid,
        Grant ItselfAlone fileGenericRead novaNixServiceSid
      ]

-- | The security descriptor, in SDDL, that the system configuration folder
-- is made with on Windows, and that a folder an install keeps is given:
-- owned by Administrators, with a protected DACL that grants full control to
-- SYSTEM and Administrators and read and execute to Users, each passed down
-- to what the folder holds, and read and execute to @OWNER RIGHTS@, passed
-- down and applying to what the folder holds alone.  The owner is named
-- because a folder with none is owned by its creator, whose own account
-- would keep the owner's right to change the list; an elevated token holds
-- Administrators as a group it may own objects as, so Windows accepts it.
-- The @OWNER RIGHTS@ entry is what a file an administrator writes in the
-- folder inherits: it stops an administrator's processes that are not
-- elevated, which own the file as that administrator's own account, from
-- re-permissioning it.
systemConfigFolderSddl :: Text
systemConfigFolderSddl = "O:" <> sidText administratorsSid <> protectedDacl <> foldMap grantSddl configGrants

-- | The owner and DACL the folder has when it has the descriptor
-- 'systemConfigFolderSddl' describes, as Windows reads them back
-- ('parseSecurityDescriptor').
systemConfigFolderSecurity :: DirSecurity
systemConfigFolderSecurity = DirSecurity (Just administratorsSid) (Just (map grantEntry configGrants))

-- | Each entry of the DACL of the system configuration folder.
configGrants :: [Grant]
configGrants =
  [ Grant PassedDown fileAllAccess localSystemSid,
    Grant PassedDown fileAllAccess administratorsSid,
    Grant PassedDown readAndExecute usersSid,
    Grant PassedToChildren readAndExecute ownerRightsSid
  ]

-- | One allow entry of a DACL nova-nix writes: whether it is passed to
-- what a directory holds, the rights, and the account it grants them to.
data Grant = Grant !Inheritance !Word32 !Sid

-- | Whether an entry is passed to the files and directories below, as
-- well as applying to the directory itself, or passed to them and applying
-- to the directory not at all, or applies to the directory alone.
data Inheritance = PassedDown | PassedToChildren | ItselfAlone

-- | Each entry a directory of the given access is created with.
accessGrants :: StoreAccounts -> DirAccess -> [Grant]
accessGrants accounts access = case access of
  StoreAccess
    | null (saBuilders accounts) -> stateGrants
    | otherwise -> map (Grant ItselfAlone fileAllAccess) trusted <> [Grant ItselfAlone readAndExecute usersSid] <> map (Grant ItselfAlone createOnly) (saBuilders accounts <> [storeCapability]) <> [containerListingGrant]
  StateAccess -> stateGrants
  BuildsAccess -> stateGrants <> [containerListingGrant | not (null (saBuilders accounts))]
  RootAccess -> map (Grant PassedDown fileAllAccess) trusted <> [rootListing]
  PoolAccess -> map (Grant PassedDown fileAllAccess) trusted
  OwnerAccess -> [Grant PassedDown fileAllAccess (saService accounts)]
  where
    trusted = trustedAccounts accounts
    stateGrants = map (Grant PassedDown fileAllAccess) trusted <> [Grant PassedDown readAndExecute usersSid]

-- | The entry 'RootAccess' grants Users: read and execute on the directory
-- itself, passed to nothing it holds.  It lets every account list the
-- directory, which resolving a path below it takes, and not change it.
rootListing :: Grant
rootListing = Grant ItselfAlone readAndExecute usersSid

-- | The accounts the installer trusts with a store, the service in the
-- user's place: the service, named once when it is SYSTEM itself,
-- SYSTEM and Administrators.
trustedAccounts :: StoreAccounts -> [Sid]
trustedAccounts = trustedSids . saService

-- | The accounts trusted with a store kept by the account given: it,
-- named once when it is SYSTEM itself, SYSTEM and Administrators.
trustedSids :: Sid -> [Sid]
trustedSids service = [service | service /= localSystemSid] <> [localSystemSid, administratorsSid]

-- | An allow entry (@A@) in SDDL, its flags @OICI@ when it is passed
-- down, the installer's @ContainerInherit, ObjectInherit@ with no
-- propagation flags, and none when it applies to the directory itself
-- alone.  Its object and inherited-object type fields stay empty: they
-- apply to directory-service objects, not to files.
grantSddl :: Grant -> Text
grantSddl (Grant inheritance rights sid) = "(A;" <> flags <> ";0x" <> T.pack (showHex rights "") <> ";;;" <> sidText sid <> ")"
  where
    flags = case inheritance of
      PassedDown -> "OICI"
      PassedToChildren -> "OICIIO"
      ItselfAlone -> ""

-- | A grant as the DACL entry Windows reads back for it: an allow entry
-- passed to files and directories (@OBJECT_INHERIT_ACE@ and
-- @CONTAINER_INHERIT_ACE@), that and applying to what is passed to alone
-- (@INHERIT_ONLY_ACE@), or to nothing.
grantEntry :: Grant -> AclEntry
grantEntry (Grant inheritance rights sid) = AllowEntry (inheritanceFlags inheritance) rights sid

-- | The flags of an entry that is passed on so.
inheritanceFlags :: Inheritance -> Word8
inheritanceFlags inheritance = case inheritance of
  PassedDown -> 0x3
  PassedToChildren -> 0x3 .|. inheritOnlyAce
  ItselfAlone -> 0

-- | SDDL's DACL (@D:@), protected (@P@): it takes no entry from the
-- parent, as the installer's @SetAccessRuleProtection($true, $false)@
-- makes its own.
protectedDacl :: Text
protectedDacl = "D:P"

-- | SDDL's system access list (@S:@) holding one mandatory label entry
-- (@ML@) that gives a node the Low integrity level (@LW@) and the policy
-- that a process of lower integrity may not write it (@NW@): applying to
-- the node alone, which is how a store's directory is labelled, so that
-- a process of Low integrity can create entries in it, which are then
-- labelled by the system as its own and are cleared by canonicalization,
-- and, passed to files and directories below (@OICI@), how a build
-- directory is, so that what a build makes there is its to write.
lowLabelItself, lowLabelPassedDown :: Text
lowLabelItself = "S:(ML;;NW;;;LW)"
lowLabelPassedDown = "S:(ML;OICI;NW;;;LW)"

-- | SDDL's system access list (@S:@) with no entry: written as the label
-- alone, it leaves the node with no mandatory label.
noLabel :: Text
noLabel = "S:"

-- | The rights to create files and directories in a directory and
-- nothing else: @FILE_ADD_FILE@, @FILE_ADD_SUBDIRECTORY@,
-- @FILE_TRAVERSE@, @FILE_READ_ATTRIBUTES@ and @SYNCHRONIZE@ (winnt.h).
createOnly :: Word32
createOnly = 0x2 .|. 0x4 .|. 0x20 .|. 0x80 .|. 0x100000

-- | @READ_CONTROL@ (winnt.h): reading a node's security descriptor.
readControl :: Word32
readControl = 0x20000

-- | @FILE_ALL_ACCESS@ (winnt.h), .NET's @FileSystemRights.FullControl@.
fileAllAccess :: Word32
fileAllAccess = 0x1F01FF

-- | @FILE_GENERIC_READ@ (winnt.h): reading a file's data, attributes and
-- security descriptor, which .NET calls @FileSystemRights.Read@ with the
-- @Synchronize@ right it adds to every allow entry it writes.
fileGenericRead :: Word32
fileGenericRead = 0x120089

-- | @FILE_GENERIC_READ | FILE_GENERIC_EXECUTE@ (winnt.h): .NET's
-- @FileSystemRights.ReadAndExecute@ with the @Synchronize@ right .NET
-- adds to every allow entry it writes.
readAndExecute :: Word32
readAndExecute = 0x1200A9

-- | SYSTEM, the installer's @LocalSystemSid@.
localSystemSid :: Sid
localSystemSid = Sid "S-1-5-18"

-- | The SID of the virtual account a service of this name runs as,
-- @NT SERVICE\\NAME@.  Windows derives it from the name alone: the name
-- in upper case, as UTF-16, is hashed with SHA-1, and each of the five
-- 4-byte groups of the digest, as a little-endian unsigned integer, is a
-- subauthority of @S-1-5-80@.  It is known before the service is
-- installed, though Windows resolves the name only once it is.  The
-- upper-casing is that of ASCII names, which services have.
serviceSid :: Text -> Sid
serviceSid name = Sid (serviceSidPrefix <> T.intercalate "-" (map (T.pack . show) subauthorities))
  where
    digest = BA.convert (CH.hash (TE.encodeUtf16LE (T.toUpper name)) :: CH.Digest CH.SHA1) :: ByteString
    subauthorities = [littleEndian (BS.take subauthorityBytes (BS.drop (index * subauthorityBytes) digest)) | index <- [0 .. serviceSidSubAuthorities - 1]]

-- | An unsigned integer from its bytes, the least significant first.
littleEndian :: ByteString -> Word32
littleEndian = BS.foldr' (\byte acc -> acc `shiftL` bitsPerByte .|. fromIntegral byte) 0

-- | What a service's SID starts with, and how many subauthorities follow.
serviceSidPrefix :: Text
serviceSidPrefix = "S-1-5-80-"

serviceSidSubAuthorities, subauthorityBytes :: Int
serviceSidSubAuthorities = 5
subauthorityBytes = 4

-- | The virtual account @NT SERVICE\\nova-nix@, which the Windows service
-- the daemon is to run as will run as.
novaNixServiceSid :: Sid
novaNixServiceSid = serviceSid "nova-nix"

-- | The SID Windows derives for a capability of this name, as
-- @DeriveCapabilitySidsFromName@ answers it: @S-1-15-3-1024-@ and eight
-- subauthorities, the SHA-256 digest of the name in upper case as UTF-16,
-- four bytes each, the least significant first.
capabilitySid :: Text -> Sid
capabilitySid name = Sid (capabilitySidPrefix <> subauthoritiesText capabilitySubAuthorities (T.toUpper name))

-- | The SID Windows derives for an AppContainer of this name, as
-- @DeriveAppContainerSidFromAppContainerName@ answers it for a name in
-- lower case, which is the case nova-nix gives the names of its containers:
-- @S-1-15-2-@ and seven subauthorities, the first 28 bytes of the SHA-256
-- digest of the name as UTF-16, four bytes each, the least significant
-- first.
appContainerSid :: Text -> Sid
appContainerSid name = Sid (appContainerSidPrefix <> subauthoritiesText appContainerSubAuthorities name)

-- | The first subauthorities of the SHA-256 digest of a name as UTF-16, as
-- text, each four bytes, the least significant first.
subauthoritiesText :: Int -> Text -> Text
subauthoritiesText count name = T.intercalate "-" (map (T.pack . show) subauthorities)
  where
    digest = BA.convert (CH.hash (TE.encodeUtf16LE name) :: CH.Digest CH.SHA256) :: ByteString
    subauthorities = [littleEndian (BS.take subauthorityBytes (BS.drop (index * subauthorityBytes) digest)) | index <- [0 .. count - 1]]

-- | What a capability's SID derived from its name starts with, and how many
-- subauthorities follow.
capabilitySidPrefix :: Text
capabilitySidPrefix = "S-1-15-3-1024-"

capabilitySubAuthorities :: Int
capabilitySubAuthorities = 8

-- | What an AppContainer's SID starts with, and how many subauthorities
-- follow.
appContainerSidPrefix :: Text
appContainerSidPrefix = "S-1-15-2-"

appContainerSubAuthorities :: Int
appContainerSubAuthorities = 7

-- | The capability @registryRead@, which a process in a less privileged
-- AppContainer needs to start a child process or a 32-bit image.
registryReadCapability :: Sid
registryReadCapability = capabilitySid "registryRead"

-- | The capability @internetClient@, @SECURITY_CAPABILITY_INTERNET_CLIENT@
-- (winnt.h), which lets a process in an AppContainer make outbound
-- connections and resolve names; a container without it has no socket at
-- all.
internetClientCapability :: Sid
internetClientCapability = Sid "S-1-15-3-1"

-- | nova-nix's own capability, @novaNixStore@, which the container of every
-- build holds and which a store the service keeps grants the right to read
-- its paths and to create entries in its directory: an access check of an
-- AppContainer's token passes only where both the account and the
-- container are granted, and a less privileged container has no other
-- grant there.
storeCapability :: Sid
storeCapability = capabilitySid storeCapabilityName

-- | The name 'storeCapability' is derived from, which the C that gives the
-- capability access to the devices derives the same SID from
-- (@cbits\/nn_devices.h@).
storeCapabilityName :: Text
storeCapabilityName = "novaNixStore"

-- | The group ALL RESTRICTED APPLICATION PACKAGES (@S-1-15-2-2@), which the
-- token of a less privileged AppContainer holds, and which the lists of
-- Windows 11 build 26300 grant the access to the null device and the mount
-- point manager that the container of a build needs.
allRestrictedPackages :: Sid
allRestrictedPackages = Sid "S-1-15-2-2"

-- | The name of the local group of the build accounts that run a build
-- that is not fixed-output, as upstream names its Linux build users'
-- group.
buildersGroupName :: String
buildersGroupName = "nixbld"

-- | The name of the local group of the build accounts that run a
-- fixed-output build, the only builds that may reach the network.
fixedOutputGroupName :: String
fixedOutputGroupName = "nixfod"

-- | The local Administrators group, the installer's
-- @BuiltinAdministratorsSid@.
administratorsSid :: Sid
administratorsSid = Sid "S-1-5-32-544"

-- | The local Users group, the installer's @BuiltinUsersSid@.
usersSid :: Sid
usersSid = Sid "S-1-5-32-545"

-- | CREATOR OWNER and CREATOR GROUP, whose inheritable entries stand for the
-- account that makes an entry in the folder they are in.
creatorOwnerSid, creatorGroupSid :: Sid
creatorOwnerSid = Sid "S-1-3-0"
creatorGroupSid = Sid "S-1-3-1"

-- | Everyone, which every token holds.
everyoneSid :: Sid
everyoneSid = Sid "S-1-1-0"

-- | Authenticated Users, which every token of an account that signed in
-- holds, a service's among them.
authenticatedUsersSid :: Sid
authenticatedUsersSid = Sid "S-1-5-11"

-- | SERVICE, the group every service's token holds.
serviceGroupSid :: Sid
serviceGroupSid = Sid "S-1-5-6"

-- | @OWNER RIGHTS@, the SID whose entry stands for an object's owner in
-- place of the rights its owner otherwise holds.
ownerRightsSid :: Sid
ownerRightsSid = Sid "S-1-3-4"
