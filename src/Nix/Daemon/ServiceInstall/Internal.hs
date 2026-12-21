-- | What an install's and an uninstall's checks found, with the constructors
-- of the records that hold it.  Importing this module is an assertion: a
-- value built here is taken as what the checks found, and
-- @carryOutInstall@ and @carryOutUninstall@ of "Nix.Daemon.ServiceInstall"
-- make the changes it says without making the checks again.  A change that
-- finds the machine other than the plan says refuses where it can tell: the
-- handover of the store holds each directory to the file ID the check
-- entered, and the step that makes the system configuration folder looks at
-- the folder again through the handle it changes.  Production code imports
-- this module in "Nix.Daemon.ServiceInstall" alone, which makes a plan only
-- from its checks (@planInstall@ and @planUninstall@) and exports its types
-- without their constructors, so that no caller changes what was checked.
-- Tests may construct fixtures freely.
module Nix.Daemon.ServiceInstall.Internal
  ( InstallPlan (..),
    UninstallPlan (..),
    EventSource (..),
    ServiceState (..),
  )
where

import Nix.Builder.Devices (Device)
import Nix.Daemon.BuildAccounts (Plan, Uninstall)
import Nix.Store.Access (HandoverPlan)

-- | What an install's checks found, which its changes carry out.
data InstallPlan = InstallPlan
  { -- | The path of the executable the service is registered to run, as
    -- the check of the executable gave it.
    ipExecutable :: !FilePath,
    -- | The directory of the store the service is registered for, with each
    -- directory of its path that exists spelled as its volume spells it.
    ipStore :: !FilePath,
    -- | The command line the service is registered with, where it is.
    ipRegistered :: !(Maybe String),
    -- | Whether the service is running, which it is not where none is
    -- registered.
    ipState :: !ServiceState,
    -- | What holds the handover of the store to what its check found: the
    -- nodes it rewrites, the directories it makes and the entries it gives
    -- back.
    ipHandover :: !HandoverPlan,
    -- | The directories whose access lists the install gives the containers
    -- builds run in the right to list: those of the way to the store that
    -- lack it, and the ones the install makes.
    ipListing :: ![FilePath],
    -- | The steps of the system configuration and of the build accounts.
    ipAccounts :: !Plan,
    -- | The command line the devices service is registered with, where it
    -- is.
    ipDevices :: !(Maybe String)
  }
  deriving (Eq, Show)

-- | What an uninstall's checks found, which its changes carry out.
data UninstallPlan = UninstallPlan
  { -- | The command line the service is registered with, where it is.
    upRegistered :: !(Maybe String),
    -- | Whether the service is running, which it is not where none is
    -- registered.
    upState :: !ServiceState,
    -- | The store the uninstall hands back, where one is named or the service
    -- names one, as its volume spells it.
    upTarget :: !(Maybe FilePath),
    -- | Whether the Event Log source the service writes under is registered.
    upSource :: !EventSource,
    -- | What the uninstall changes of the build accounts and the store, with
    -- the preview of the hand back that holds it.
    upRemoval :: !(Uninstall HandoverPlan),
    -- | The directories above the store's root that hold the entry that lets
    -- the containers builds run in list them, which the uninstall takes off.
    upListed :: ![FilePath],
    -- | The command line the devices service is registered with, where it
    -- is.
    upDevices :: !(Maybe String),
    -- | The devices whose access lists hold an entry for nova-nix's store
    -- capability, which the uninstall takes off.
    upDeviceEntries :: ![Device]
  }
  deriving (Eq, Show)

-- | Whether the Event Log source the service writes under is registered.
data EventSource
  = -- | It is, and an uninstall removes it.
    SourceRegistered
  | -- | It is not, and an uninstall has nothing to remove.
    SourceAbsent
  deriving (Eq, Show)

-- | Whether the service is running.
data ServiceState
  = -- | It is not stopped: it is running, or starting or stopping, so that a
    -- stop of it has something to wait for.
    ServiceRunning
  | -- | It is stopped, or there is none, and a stop of it changes nothing.
    ServiceNotRunning
  deriving (Eq, Show)
