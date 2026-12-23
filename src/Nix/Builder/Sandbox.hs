-- | What the build sandbox is, worked out without IO: its settings, whether
-- a build is sandboxed, which network it gets, the plan the
-- @nova-nix-sandbox@ helper carries out, the chroot it carries it out in
-- on Linux, the profile it applies on macOS, and the helper's report of a
-- step that failed.
--
-- == The sandbox
--
-- On Linux a sandboxed build runs in fresh user, mount, PID, IPC and UTS
-- namespaces, and a network namespace of its own unless it is
-- fixed-output, with a chroot that holds its inputs, as upstream's
-- @LocalDerivationGoal@ builds one (local-derivation-goal.cc at 2.24.9,
-- called LDG here).  Where @pasta-path@ names a program, a fixed-output
-- build gets a network namespace of its own too, which that program,
-- @pasta@, connects to the host's network ('NetworkNamespace').  On macOS
-- it runs under a profile of macOS's sandbox that lets it read its inputs
-- and write its outputs and build directory, as upstream's
-- @DarwinDerivationBuilder@ applies one
-- (darwin-derivation-builder.cc at 2.36.0, over
-- @UnixDerivationBuilderImpl@ in unix-derivation-builder.cc there).  The
-- work is split three ways: this module decides and plans;
-- "Nix.Builder.Sandbox.Spawn" makes the chroot's skeleton, looks at the
-- paths a profile names, probes the system and runs the helper; and the
-- helper, a C program of its own, carries the plan out.  The helper's core
-- (@sandbox\/nova-nix-sandbox.c@) reads the plan and reports a failed step
-- as it does on every OS, and links the backend for its OS
-- ('SandboxBackend'), which makes the sandbox: on Linux
-- (@sandbox\/linux.c@) the namespaces, the mounts and the root, between
-- the namespaces' creation and the builder's exec, where the process
-- library runs nothing; on macOS (@sandbox\/darwin.c@) the profile,
-- applied in the builder's process just before its exec.  The helper's
-- Windows backend (@sandbox\/windows.c@) starts the builder as a build
-- slot's account, whose token it is handed, in the less privileged
-- AppContainer that token is of where the build is sandboxed, on the window
-- station of that token's logon, attached to a pseudoconsole, in a job that
-- lets no process break away, and ends the slot's processes before and
-- after the build, as a t'WindowsPlan' says.  A process that holds the
-- privileges that start a process as another account, the service, runs
-- every builder it spawns as a build slot's account, through it, whatever
-- @sandbox@ says, and @sandbox@ says whether the slot's build runs in a
-- container ('slotContainment'), as it says on Linux whether a build user's
-- build runs in namespaces; a helper that cannot be run fails the build
-- ('slotBuildRefusal').  Where its configuration names no build users it
-- builds as itself, and takes a sandbox to be unavailable
-- ('NoBuildAccounts').  Any other process on Windows builds where it
-- always has, and probes the helper only when @sandbox@ asks for a
-- sandbox.
--
-- == The protocol
--
-- The helper is spawned with an empty environment, so its dynamic loader
-- reads none of the variables a derivation sets; the builder's
-- environment travels in the plan, which the helper reads ('renderPlan')
-- on its standard input: a version line, a line holding the length of the
-- rest, then tokens, each its length, a colon, its bytes and a NUL.
-- Standard input stays open after the plan, and its end kills the build.
-- It is a pipe, but on Linux a Unix socket, on which the helper sends one
-- message back, the builder for nova-nix to end should the helper be
-- killed.  On its standard output the helper writes at most one record,
-- @STAGE ERRNO INDEX@, for a step that failed ('parseStatus').  On Linux
-- the builder's start closes that output; on macOS the helper alone writes
-- it, relaying a failed step the builder's process reports and reporting a
-- failure to watch the build log, which can come after the builder ran.
-- The stage names here and in the helper are one list.  On standard
-- error, the build log, the helper writes one line once the builder's
-- sandbox is set up, the last step before the builder runs
-- ('sandboxReadyLine'), where a build's clocks start; what it writes there
-- before that line is no line of the build log ('SandboxSetup'), but for
-- @pasta@'s own ('pastaLine').  No record and that line mean the builder
-- ran.
module Nix.Builder.Sandbox
  ( -- * Settings
    SandboxMode (..),
    sandboxSettingName,
    parseSandboxMode,
    renderSandboxMode,
    SandboxFallback (..),
    DropGroups (..),
    SandboxPath (..),
    PathPresence (..),
    parseSandboxPaths,
    ViolationLog (..),
    SandboxConfig (..),
    defaultSandboxConfig,

    -- * The backends
    SandboxBackend (..),
    hostSandboxBackend,
    backendFallback,
    darwinSandboxPaths,
    darwinImpureHostPrefixes,

    -- * The decision
    SandboxUse (..),
    sandboxUse,
    Network (..),
    buildNetwork,
    NetworkNamespace (..),
    PastaHost (..),
    TunDevice (..),
    HostIpv6 (..),
    networkNamespace,
    pastaArguments,
    pastaResolvConf,
    resolvConfPath,
    SlotContainment (..),
    slotContainment,
    ClientTrust (..),
    slotSandboxUse,
    LocalNetworking (..),
    DarwinOptions (..),
    darwinOptions,

    -- * The plan
    sandboxUid,
    sandboxGid,
    rootRefusal,
    BuilderIds (..),
    PlanInputs (..),
    SandboxPlan (..),
    Bind (..),
    BindAccess (..),
    SourceResolution (..),
    sandboxPlan,
    planVersionLine,
    renderPlan,

    -- * The macOS profile
    DarwinPathInputs (..),
    DarwinPath (..),
    DarwinPaths (..),
    darwinPathsInSandbox,
    darwinPathTarget,
    PathFound (..),
    ProfileFilter (..),
    profileFilter,
    DarwinProfile (..),
    darwinProfile,

    -- * The macOS plan
    DarwinPlan (..),
    darwinParameters,
    renderDarwinPlan,

    -- * The Windows plan
    WindowsPlan (..),
    renderWindowsPlan,
    windowsSetupFailureMessage,
    windowsHelperOutcome,

    -- * The chroot
    SkeletonEntry (..),
    chrootSkeleton,
    passwdFile,
    groupFile,

    -- * What the helper reports
    SetupStage (..),
    setupStageName,
    DarwinStage (..),
    darwinStageName,
    WindowsStage (..),
    windowsStageName,
    ProbeStage (..),
    probeStageName,
    StatusRecord (..),
    parseStatus,
    Unavailability (..),
    unavailabilityCause,
    unavailableMessage,
    slotBuildRefusal,
    BuilderKind (..),
    stopsBuilder,
    setupFailureMessage,
    darwinSetupFailureMessage,
    fallbackWarning,
    setupContext,
    protectionFailureMessage,
    errnoDescription,
    errnoSuffix,
    HelperOutcome (..),
    helperOutcome,
    sandboxReadyLine,
    pastaLine,
    pastaLinePrefix,
    SandboxSetup (..),
    setupEndedMessage,
  )
where

import Data.Bool (bool)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Either (partitionEithers)
import Data.Int (Int32)
import Data.List (find, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word64)
import Foreign.C.Error (Errno (..), eNOENT, eNOTDIR, ePERM, errnoToIOError)
import GHC.IO.Exception (IOException (ioe_description))
import Nix.Builder.Protection (NewPrivileges (..), Personality (..), ProtectionStep (..), Protections (..), SyscallFilter (..))
import Nix.Derivation (Derivation, fixedOutput)
import Nix.Derivation.Options (derivationAttrs, derivationBoolAttr, derivationStringAttr, derivationStringsAttr)
import Nix.Store.Access (Sid, sidText)
import Nix.Store.Path (StorePath, defaultStoreDir, storePathToText)
import System.Exit (ExitCode)
import qualified System.Info
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- Settings
-- ---------------------------------------------------------------------------

-- | Upstream's @sandbox@ setting (@sandboxMode@ in globals.hh at 2.24.9,
-- local-settings.hh from 2.34.9).
data SandboxMode
  = -- | Every build is sandboxed, and @__noChroot@ is an error.
    SandboxEnabled
  | -- | A build is sandboxed unless it is fixed-output or sets
    -- @__noChroot@.
    SandboxRelaxed
  | -- | No build is sandboxed.
    SandboxDisabled
  deriving (Eq, Show)

-- | The setting's own name, which its value errors name whatever alias set
-- it.
sandboxSettingName :: ByteString
sandboxSettingName = "sandbox"

-- | Upstream's @BaseSetting\<SandboxMode\>::parse@ (globals.cc):
-- @true@, @relaxed@ or @false@, and nothing else, not even the other
-- Boolean spellings.
parseSandboxMode :: ByteString -> Either Text SandboxMode
parseSandboxMode value = case value of
  "true" -> Right SandboxEnabled
  "relaxed" -> Right SandboxRelaxed
  "false" -> Right SandboxDisabled
  _ -> Left ("option '" <> TE.decodeUtf8Lenient sandboxSettingName <> "' has invalid value '" <> TE.decodeUtf8Lenient value <> "'")

-- | The spelling of a mode that 'parseSandboxMode' reads back, as
-- upstream writes the setting's value.
renderSandboxMode :: SandboxMode -> ByteString
renderSandboxMode mode = case mode of
  SandboxEnabled -> "true"
  SandboxRelaxed -> "relaxed"
  SandboxDisabled -> "false"

-- | Upstream's @sandbox-fallback@: what a sandboxed build does on a Linux
-- system that cannot make the namespaces ('backendFallback').
data SandboxFallback
  = -- | Build unsandboxed, upstream's default.
    FallBackUnsandboxed
  | -- | Fail the build.
    RefuseUnsandboxed
  deriving (Eq, Show)

-- | Upstream's @require-drop-supplementary-groups@: whether a build fails
-- when the invoking user's supplementary groups cannot be dropped.
data DropGroups
  = -- | Fail, upstream's default for root.
    RequireDropGroups
  | -- | Keep them and go on, upstream's default for anyone else.
    TolerateKeptGroups
  deriving (Eq, Show)

-- | Whether a path a bind names must exist.
data PathPresence
  = RequiredPath
  | -- | A missing source is passed over, as a @sandbox-paths@ entry ending
    -- in @?@ is.
    OptionalPath
  deriving (Eq, Show)

-- | One @sandbox-paths@ entry: the path in the sandbox and the host path
-- bound there, both bytes as the setting holds them.
data SandboxPath = SandboxPath
  { spTarget :: !ByteString,
    spSource :: !ByteString,
    spPresence :: !PathPresence
  }
  deriving (Eq, Show)

-- | Upstream's reading of @sandbox-paths@ (@startBuilder@ in LDG): in the
-- set's order, an empty entry skipped, a trailing @?@ making the source
-- optional, and @target=source@ split at the first @=@, a bare path binding
-- itself.  A later entry for a target replaces an earlier one
-- ('sandboxPlan').
parseSandboxPaths :: Set ByteString -> [SandboxPath]
parseSandboxPaths = concatMap entry . Set.toAscList
  where
    entry raw = case BS8.unsnoc raw of
      Nothing -> []
      Just (rest, '?') -> placed rest OptionalPath
      Just _ -> placed raw RequiredPath
    placed text presence = case BS8.break (== '=') text of
      (target, rest) | Just (_, source) <- BS8.uncons rest -> [SandboxPath target source presence]
      _ -> [SandboxPath text text presence]

-- | Upstream's @darwin-log-sandbox-violations@: whether macOS's sandbox
-- logs what a build's profile refuses.
data ViolationLog
  = -- | Refusals go unlogged, upstream's default.
    ViolationsUnlogged
  | -- | Refusals go to the system log.
    ViolationsLogged
  deriving (Eq, Show)

-- | How builds are sandboxed: the settings, and where the helper is.
data SandboxConfig = SandboxConfig
  { scMode :: !SandboxMode,
    scFallback :: !SandboxFallback,
    -- | The @sandbox-paths@ entries, read ('parseSandboxPaths').
    scPaths :: ![SandboxPath],
    -- | Upstream's @sandbox-build-dir@: where the builder sees its build
    -- directory on Linux.
    scBuildDir :: !ByteString,
    -- | Upstream's @sandbox-dev-shm-size@: the size of the tmpfs at
    -- @\/dev\/shm@, in mount(8)'s @size@ syntax.
    scDevShmSize :: !ByteString,
    scDropGroups :: !DropGroups,
    -- | Upstream's @allowed-impure-host-deps@: the host paths at or
    -- beneath which a derivation's @__impureHostDeps@ may name one, on
    -- macOS.
    scAllowedImpureHostDeps :: !(Set ByteString),
    scViolationLog :: !ViolationLog,
    -- | Upstream's @ssl-cert-file@: the CA bundle a fixed-output build in
    -- the Linux sandbox sees at @\/etc\/ssl\/certs\/ca-certificates.crt@,
    -- when there is one.
    scCaFile :: !(Maybe ByteString),
    -- | The @pasta-path@ setting: the @pasta@ program through which a
    -- fixed-output build in the Linux sandbox reaches the network from a
    -- namespace of its own, when it names one ('networkNamespace').
    scPastaPath :: !(Maybe ByteString),
    -- | Where the @nova-nix-sandbox@ helper is, when it was found.
    scHelper :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | No build sandboxed, upstream's defaults where they are the same on
-- every OS (fallback on, @\/build@, half of memory for @\/dev\/shm@,
-- refusals unlogged, no @pasta@), and the plainest value of each default
-- that depends on the OS, on whether the process is root, or on what only
-- IO can find: no paths, kept groups tolerated, no impure host paths
-- allowed, and no CA bundle or helper.
defaultSandboxConfig :: SandboxConfig
defaultSandboxConfig =
  SandboxConfig
    { scMode = SandboxDisabled,
      scFallback = FallBackUnsandboxed,
      scPaths = [],
      scBuildDir = "/build",
      scDevShmSize = "50%",
      scDropGroups = TolerateKeptGroups,
      scAllowedImpureHostDeps = Set.empty,
      scViolationLog = ViolationsUnlogged,
      scCaFile = Nothing,
      scPastaPath = Nothing,
      scHelper = Nothing
    }

-- ---------------------------------------------------------------------------
-- The backends
-- ---------------------------------------------------------------------------

-- | The sandbox an OS makes, as the helper's backend for that OS makes it
-- (@sandbox\/linux.c@, @sandbox\/darwin.c@, @sandbox\/windows.c@).  Each
-- holds a build to rules of its own.
data SandboxBackend
  = -- | Namespaces, and a chroot of the build's inputs.
    LinuxBackend
  | -- | A profile macOS's sandbox holds the builder to.
    DarwinBackend
  | -- | A build slot's account, a job and a pseudoconsole, and a less
    -- privileged AppContainer for a sandboxed build.
    WindowsBackend
  deriving (Eq, Show)

-- | The backend for the OS nova-nix was built for, where the helper has
-- one.
hostSandboxBackend :: Maybe SandboxBackend
hostSandboxBackend = case System.Info.os of
  "linux" -> Just LinuxBackend
  "darwin" -> Just DarwinBackend
  "mingw32" -> Just WindowsBackend
  _ -> Nothing

-- | What a sandboxed build does where the sandbox cannot be made, under
-- the given backend: upstream reads @sandbox-fallback@ on Linux alone, and
-- on macOS a sandbox that cannot be made fails the build
-- (@makeDerivationBuilder@ in unix-derivation-builder.cc at 2.36.0).
backendFallback :: Maybe SandboxBackend -> SandboxFallback -> SandboxFallback
backendFallback backend fallback = case backend of
  Just DarwinBackend -> RefuseUnsandboxed
  _ -> fallback

-- | The @sandbox-paths@ a macOS build sees by default: upstream's macOS
-- defaults (globals.cc at 2.36.0), the system's frameworks, libraries and
-- shells, without its temporary directories @\/private\/tmp@ and
-- @\/private\/var\/tmp@.  Those hold the invoking user's files and
-- sockets, where upstream's build user owns nothing.  Undo when builds run
-- as build users of their own, under a daemon.
darwinSandboxPaths :: Set ByteString
darwinSandboxPaths =
  Set.fromList
    [ "/System/Library/Frameworks",
      "/System/Library/PrivateFrameworks",
      "/bin/sh",
      "/bin/bash",
      "/usr/lib"
    ]

-- | The @allowed-impure-host-deps@ prefixes on macOS by default, upstream's
-- (globals.cc at 2.36.0).  A path beneath @\/dev@ a derivation names this
-- way is refused if it is a terminal ('darwinProfile').
darwinImpureHostPrefixes :: Set ByteString
darwinImpureHostPrefixes = Set.fromList ["/System/Library", "/usr/lib", "/dev", "/bin/sh"]

-- ---------------------------------------------------------------------------
-- The decision
-- ---------------------------------------------------------------------------

-- | Whether a build is sandboxed, and if it is, which network it gets.
data SandboxUse = Sandboxed !Network | Unsandboxed
  deriving (Eq, Show)

-- | The network a sandboxed build gets.
data Network
  = -- | On Linux a namespace of its own, holding only a loopback
    -- interface; on macOS no network, but the loopback one a derivation
    -- asks for ('LocalNetworking').
    PrivateNetwork
  | -- | The host's: on Linux through its namespace, or from one of the
    -- build's own through @pasta@ ('NetworkNamespace').
    HostNetwork
  deriving (Eq, Show)

-- | A fixed-output derivation reaches the host's network, as upstream Nix
-- leaves it unsandboxed; every other build gets a private one
-- ('PrivateNetwork').
-- 'fixedOutput' is the rule the @impureEnvVars@ carve-out follows too.
buildNetwork :: Derivation -> Network
buildNetwork drv = case fixedOutput drv of
  Just _ -> HostNetwork
  Nothing -> PrivateNetwork

-- | The network namespace a build in the Linux sandbox runs in.
data NetworkNamespace
  = -- | One of its own, holding only a loopback interface, which the
    -- helper brings up: a build that does not reach the network.
    LoopbackNamespace
  | -- | The host's: a fixed-output build where @pasta-path@ names no
    -- program, as upstream's, which reaches whatever the host's
    -- namespace holds, the host's abstract Unix sockets among them.
    HostNamespace
  | -- | One of its own, which @pasta@, the program given, connects to the
    -- host's network ('pastaArguments'): a fixed-output build where
    -- @pasta-path@ names that program and the host has the TUN device.
    -- The build reaches the host's network as a process of the user
    -- @pasta@ runs as does, through the sockets @pasta@ opens for it, the
    -- host's loopback among it ('pastaArguments'), and not what the host's
    -- namespace holds besides, its abstract Unix sockets among it.  It
    -- has IPv6 where the host does.
    PastaNamespace !ByteString !HostIpv6
  | -- | One of its own with no interface up: a fixed-output build where
    -- @pasta-path@ names a program but the host has no TUN device for
    -- it, so the build reaches no network at all.
    UnconnectedNamespace
  deriving (Eq, Show)

-- | Whether the host has the TUN device, @\/dev\/net\/tun@, with which
-- @pasta@ gives a namespace its interface.
data TunDevice = TunDeviceFound | TunDeviceMissing
  deriving (Eq, Show)

-- | Whether the host's kernel has IPv6, which one started without it, as
-- some hardened hosts are, gives no namespace either.
data HostIpv6 = HostIpv6Found | HostIpv6Missing
  deriving (Eq, Show)

-- | What the host has for @pasta@ when @pasta-path@ names a program: the
-- program, as the helper runs it, whether the host has the TUN device, and
-- whether it has IPv6.
data PastaHost = PastaHost
  { phProgram :: !ByteString,
    phTunDevice :: !TunDevice,
    phIpv6 :: !HostIpv6
  }
  deriving (Eq, Show)

-- | The namespace a sandboxed Linux build on a network runs in, given what
-- the host has for @pasta@ when @pasta-path@ names a program.  A build
-- that does not reach the network gets a namespace of its own whatever
-- the setting says, and a fixed-output one the host's when the setting
-- names no program.  Otherwise it gets one of its own: connected through
-- @pasta@ where the host has the TUN device, else unconnected, since a
-- fixed-output build under @pasta-path@ never shares the host's
-- namespace, where it would reach what @pasta-path@ is set to keep from
-- it.
networkNamespace :: Network -> Maybe PastaHost -> NetworkNamespace
networkNamespace network pasta = case (network, pasta) of
  (PrivateNetwork, _) -> LoopbackNamespace
  (HostNetwork, Nothing) -> HostNamespace
  (HostNetwork, Just host) -> case phTunDevice host of
    TunDeviceFound -> PastaNamespace (phProgram host) (phIpv6 host)
    TunDeviceMissing -> UnconnectedNamespace

-- | The address of the gateway of a build that @pasta@ connects, to which
-- it sends its DNS queries, and the build's own address, for IPv4 and for
-- IPv6: link-local for IPv4, which no router forwards, and for IPv6 the
-- same addresses mapped into a prefix chosen at random, which no host's
-- network is likely to use.
pastaGatewayV4, pastaAddressV4, pastaGatewayV6, pastaAddressV6 :: ByteString
pastaGatewayV4 = "169.254.1.1"
pastaAddressV4 = "169.254.1.2"
pastaGatewayV6 = "64:ff9b:1:4b8e:472e:a5c8:a9fe:0101"
pastaAddressV6 = "64:ff9b:1:4b8e:472e:a5c8:a9fe:0102"

-- | The arguments the helper runs @pasta@ with after its program: quietly,
-- in the foreground, configuring the namespace's interface, @eth0@, with
-- the build's addresses and gateways, and the DNS queries sent to a
-- gateway forwarded to the host's resolver.  On a host without IPv6 it is
-- told to do without, since it fails where it cannot set an IPv6 address
-- it is given.  The helper adds the rest:
-- @pasta@'s standard error, a pipe the helper reads, as where @pasta@
-- writes its process ID once it has configured the interface, which ends
-- its setup, and the namespaces, the network namespace by its path in the
-- @\/proc@ directory of a process of the helper's that it keeps in the
-- build's namespaces, and the user namespace as @pasta@'s standard output,
-- since @pasta@ opens that one before it has joined any, when a build user
-- may not open another process's in a namespace root made.  @pasta@ ends
-- on its own once that process has ended, so the helper ends it by ending
-- that process, and signals @pasta@ only where it has not ended a few
-- seconds later, since an AppArmor profile that confines @pasta@ may
-- refuse the helper the signal.  Everything else is @pasta@'s defaults:
-- the build reaches the host's loopback at its gateway, a port a host
-- process listens on is forwarded from the build's loopback to the host's
-- (@-T auto@ and @-U auto@), and a port the builder listens on is bound on
-- every address of the host, on all its interfaces, and forwarded to the
-- build (@-t auto@ and @-u auto@).
pastaArguments :: HostIpv6 -> [ByteString]
pastaArguments ipv6 =
  [ "--quiet",
    "--foreground",
    "--config-net",
    "--gateway",
    pastaGatewayV4,
    "--address",
    pastaAddressV4,
    "--netmask",
    "16",
    "--dns-forward",
    pastaGatewayV4
  ]
    ++ ( case ipv6 of
           HostIpv6Found -> ["--gateway", pastaGatewayV6, "--address", pastaAddressV6, "--dns-forward", pastaGatewayV6]
           HostIpv6Missing -> ["--ipv4-only"]
       )
    ++ ["--ns-ifname", "eth0"]

-- | The @\/etc\/resolv.conf@ a build that @pasta@ connects sees, given the
-- host's: the host's with its nameserver lines, each a line that starts
-- with @nameserver@ and a space or a tab, as the resolver reads one,
-- replaced by the gateways @pasta@ forwards DNS queries from, the IPv6 one
-- where the host has IPv6, since the host's nameservers may be addresses
-- only the host reaches, such as its own loopback.
pastaResolvConf :: HostIpv6 -> ByteString -> ByteString
pastaResolvConf ipv6 host =
  BS8.unlines (filter (not . nameserverLine) (BS8.lines host))
    <> BS.concat ["nameserver " <> gateway <> "\n" | gateway <- pastaGatewayV4 : [pastaGatewayV6 | ipv6 == HostIpv6Found]]
  where
    nameserverLine line = case BS8.uncons <$> BS.stripPrefix "nameserver" line of
      Just (Just (separator, _)) -> separator == ' ' || separator == '\t'
      _ -> False

-- | Upstream's choice of a sandboxed build (@tryLocalBuild@ in LDG,
-- @makeDerivationBuilder@ in unix-derivation-builder.cc at 2.36.0), for
-- the derivation at a @.drv@ path, built where the given backend makes
-- the sandbox.  Under @sandbox = true@ every build is sandboxed, a
-- derivation setting @__noChroot@ is refused, and on macOS so is one
-- setting @__sandboxProfile@; under @relaxed@ one that is fixed-output or
-- sets @__noChroot@ is not sandboxed.
sandboxUse :: Maybe SandboxBackend -> SandboxMode -> StorePath -> Derivation -> Either Text SandboxUse
sandboxUse backend mode drvPath drv = case mode of
  SandboxDisabled -> Right Unsandboxed
  SandboxEnabled -> do
    attrs <- derivationAttrs drvPath drv
    noChroot <- derivationBoolAttr drvPath noChrootAttr False attrs
    profile <- case backend of
      Just DarwinBackend -> derivationStringAttr drvPath sandboxProfileAttr attrs
      _ -> Right Nothing
    case (noChroot, profile) of
      (True, _) -> Left ("derivation '" <> shownDrvPath <> "' has '" <> noChrootAttr <> "' set, but that's not allowed when 'sandbox' is 'true'")
      (False, Just text)
        | not (BS.null text) -> Left ("derivation '" <> shownDrvPath <> "' specifies a sandbox profile, but this is only allowed when 'sandbox' is 'relaxed'")
      _ -> Right (Sandboxed (buildNetwork drv))
  SandboxRelaxed -> do
    noChroot <- noChrootSet
    pure $ case (fixedOutput drv, noChroot) of
      (Nothing, False) -> Sandboxed PrivateNetwork
      _ -> Unsandboxed
  where
    noChrootSet = derivationAttrs drvPath drv >>= derivationBoolAttr drvPath noChrootAttr False
    shownDrvPath = storePathToText defaultStoreDir drvPath

-- | What a Windows build that runs as a build slot runs in besides the
-- slot's account, its token's Low integrity level and its job: the sandbox
-- on Windows, as namespaces are on Linux.
data SlotContainment
  = -- | A less privileged AppContainer of its own, made from the slot's
    -- logon, which reaches the network only where it is the host's
    -- ('HostNetwork'), and then as a client alone.
    Contained !Network
  | -- | No container: only the slot's account, its token and its job hold
    -- the build.
    Uncontained
  deriving (Eq, Show)

-- | Where a Windows slot's build runs, given upstream's choice of whether it
-- is sandboxed ('sandboxUse'): a sandboxed build in a container of its own,
-- on the network it is given, and an unsandboxed one in none, as upstream
-- runs a build it does not sandbox as its build user alone.
slotContainment :: SandboxUse -> SlotContainment
slotContainment use = case use of
  Sandboxed network -> Contained network
  Unsandboxed -> Uncontained

-- | Whom a build runs for, as far as @sandbox@ reads differently for one.
data ClientTrust
  = -- | A client the daemon trusts, or the user a process builds for itself.
    TrustedClient
  | -- | A client the daemon does not trust.
    UntrustedClient
  deriving (Eq, Show)

-- | 'sandboxUse' for a build that runs as a Windows build slot, where
-- @sandbox = relaxed@ reads as @true@ for a client the daemon does not
-- trust: its fixed-output build runs in a container with the host's
-- network, as under @true@, and a derivation of it that sets @__noChroot@ is
-- refused, in upstream's words for @true@.  Upstream's relaxed lets a
-- derivation take its own build out of the sandbox, which on Windows a
-- client the daemon does not trust would use to leave the container its
-- build is held to.  A trusted client, and every other setting, decide as
-- 'sandboxUse' decides.
slotSandboxUse :: ClientTrust -> Maybe SandboxBackend -> SandboxMode -> StorePath -> Derivation -> Either Text SandboxUse
slotSandboxUse trust backend mode = sandboxUse backend $ case (trust, mode) of
  (UntrustedClient, SandboxRelaxed) -> SandboxEnabled
  _ -> mode

-- | The attribute a derivation asks to build outside the sandbox with.
noChrootAttr :: Text
noChrootAttr = "__noChroot"

-- | The attributes a derivation asks the macOS sandbox for things with
-- (@derivationOptionsFromStructuredAttrs@ in derivation-options.cc at
-- 2.36.0).
sandboxProfileAttr, impureHostDepsAttr, localNetworkingAttr :: Text
sandboxProfileAttr = "__sandboxProfile"
impureHostDepsAttr = "__impureHostDeps"
localNetworkingAttr = "__darwinAllowLocalNetworking"

-- | Whether a macOS build may use the loopback network, which its
-- profile otherwise refuses a build that is not fixed-output.
data LocalNetworking = LocalNetworkingDenied | LocalNetworkingAllowed
  deriving (Eq, Show)

-- | What a derivation asks of the macOS sandbox: upstream's
-- @additionalSandboxProfile@, @impureHostDeps@ and @allowLocalNetworking@
-- (@derivationOptionsFromStructuredAttrs@ in derivation-options.cc at
-- 2.36.0).
data DarwinOptions = DarwinOptions
  { -- | @__sandboxProfile@: profile text the build's profile holds after
    -- its own rules, with only the build's mark after it.
    doExtraProfile :: !ByteString,
    -- | @__impureHostDeps@: host paths the build may read, each beneath
    -- an @allowed-impure-host-deps@ entry.
    doImpureHostDeps :: !(Set ByteString),
    -- | @__darwinAllowLocalNetworking@.
    doLocalNetworking :: !LocalNetworking
  }
  deriving (Eq, Show)

-- | A derivation's t'DarwinOptions', for the derivation at a @.drv@ path:
-- none of them when it sets none.
darwinOptions :: StorePath -> Derivation -> Either Text DarwinOptions
darwinOptions drvPath drv = do
  attrs <- derivationAttrs drvPath drv
  profile <- derivationStringAttr drvPath sandboxProfileAttr attrs
  deps <- derivationStringsAttr drvPath impureHostDepsAttr attrs
  local <- derivationBoolAttr drvPath localNetworkingAttr False attrs
  pure
    DarwinOptions
      { doExtraProfile = fromMaybe "" profile,
        doImpureHostDeps = maybe Set.empty Set.fromList deps,
        doLocalNetworking = bool LocalNetworkingDenied LocalNetworkingAllowed local
      }

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | The ids a build runs as in its user namespace, which upstream uses
-- when it has no build users (@sandboxUid@ and @sandboxGid@ in
-- local-derivation-goal.hh at 2.24.9, linux-derivation-builder.cc at
-- 2.36.0).
sandboxUid, sandboxGid :: Word32
sandboxUid = 1000
sandboxGid = 100

-- | Why a sandboxed build is refused when nova-nix runs as root with no
-- build users ("Nix.Builder.BuildUser"): its builder would map to root on
-- the host and own every file root owns there.  Upstream builds so; nova-nix
-- refuses, and a fallback to an unsandboxed build would be no answer to
-- that, so this refusal stands whatever @sandbox-fallback@ says.
rootRefusal :: Text
rootRefusal = "a sandboxed build as root needs build users: set 'build-users-group' to a group of build users, run nova-nix as a user other than root, or pass '--no-sandbox' to build without the sandbox"

-- | The ids a builder runs as outside its sandbox: a build user's, or the
-- invoking user's.  On Linux the sandbox's own ('sandboxUid',
-- 'sandboxGid') map to them, as upstream maps them.
data BuilderIds = BuilderIds
  { builderUid :: !Word32,
    builderGid :: !Word32
  }
  deriving (Eq, Show)

-- | What a sandboxed build's plan is made from.  Paths are bytes; each
-- input path is where the builder sees it, which is where it is on disk.
data PlanInputs = PlanInputs
  { -- | The chroot's root on disk.
    piRoot :: !ByteString,
    -- | The store directory.
    piStoreDir :: !ByteString,
    -- | The build directory as the builder sees it ('scBuildDir').
    piBuildDirSeen :: !ByteString,
    -- | The build directory on disk.
    piBuildDirOnDisk :: !ByteString,
    -- | The closure of the build's inputs, upstream's @inputPaths@.
    piInputs :: ![ByteString],
    -- | The @sandbox-paths@ entries.
    piSandboxPaths :: ![SandboxPath],
    -- | The closure of the entries whose source is in the store.
    piSandboxClosure :: ![ByteString],
    -- | Each output as the builder sees it.
    piOutputs :: ![ByteString],
    -- | The builder's environment, as @NAME=VALUE@ entries.
    piEnvironment :: ![ByteString],
    piNamespace :: !NetworkNamespace,
    piCaFile :: !(Maybe ByteString),
    piDevShmSize :: !ByteString,
    piDropGroups :: !DropGroups,
    piProtections :: !Protections,
    -- | Whom the builder runs as outside the sandbox.
    piBuilderIds :: !BuilderIds
  }
  deriving (Eq, Show)

-- | Whether the builder may write through a bind.
data BindAccess = ReadOnlyBind | ReadWriteBind
  deriving (Eq, Show)

-- | Whether the helper resolves a source's symlinks before it binds it, as
-- upstream's @canonPath(path, true)@ does for the device nodes and host
-- files it adds (@runChild@ in LDG).
data SourceResolution = SourceAsGiven | SourceResolved
  deriving (Eq, Show)

-- | A host path bound into the chroot.
data Bind = Bind
  { bindTarget :: !ByteString,
    bindSource :: !ByteString,
    bindAccess :: !BindAccess,
    bindPresence :: !PathPresence,
    bindResolution :: !SourceResolution
  }
  deriving (Eq, Show)

-- | What the helper does for one build on Linux.
data SandboxPlan = SandboxPlan
  { planRoot :: !ByteString,
    planBuildDir :: !ByteString,
    planDevShmSize :: !ByteString,
    planNamespace :: !NetworkNamespace,
    planDropGroups :: !DropGroups,
    planProtections :: !Protections,
    planBuilderIds :: !BuilderIds,
    -- | In the order they are made, which is the targets' sorted order,
    -- as upstream walks its @pathsInChroot@ map, so a directory is bound
    -- before anything bound beneath it.
    planBinds :: ![Bind],
    -- | The builder's environment, as @NAME=VALUE@ entries, which the
    -- helper passes to the builder's @execve@ and never takes as its own.
    planEnvironment :: ![ByteString]
  }
  deriving (Eq, Show)

-- | The device nodes a build sees when nothing binds @\/dev@ whole
-- (@runChild@ in LDG).  @\/dev\/kvm@ joins them upstream only for a store
-- with the @kvm@ system feature, which nova-nix has no setting for.
deviceNodes :: [ByteString]
deviceNodes = ["/dev/full", "/dev/null", "/dev/random", "/dev/tty", "/dev/urandom", "/dev/zero"]

-- | The host files a fixed-output build sees, where they exist
-- (@runChild@ in LDG), but for @\/etc\/resolv.conf@ in a namespace @pasta@
-- connects, which the chroot holds a copy of ('pastaResolvConf').
hostNetworkFiles :: [ByteString]
hostNetworkFiles = [resolvConfPath, "/etc/services", "/etc/hosts"]

-- | Where a build, and the host, find the resolver's configuration, which
-- a build that @pasta@ connects sees rewritten ('pastaResolvConf').
resolvConfPath :: ByteString
resolvConfPath = "/etc/resolv.conf"

-- | Where a fixed-output build sees the CA bundle (@runChild@ in LDG).
caBundleTarget :: ByteString
caBundleTarget = "/etc/ssl/certs/ca-certificates.crt"

-- | The path a build sees its whole @\/dev@ at when an entry binds it.
devDir :: ByteString
devDir = "/dev"

-- | The binds of a sandboxed build, built up as upstream builds
-- @pathsInChroot@ (@startBuilder@ and @runChild@ in LDG): the @sandbox-paths@
-- entries, a later one for a target replacing an earlier; the build
-- directory; the closure of the entries in the store; the input closure;
-- then no output.  Then, without replacing an entry already there, the
-- device nodes unless @\/dev@ is bound whole, and for a fixed-output
-- build the host's network files and the CA bundle, each optional, but for
-- @\/etc\/resolv.conf@ in a namespace @pasta@ connects, which the chroot's
-- skeleton holds ('chrootSkeleton').
--
-- Every host path is bound read-only, the build directory alone writable,
-- where upstream binds them plainly: the builder runs as the
-- invoking user, so a writable bind would let a build change a valid store
-- path, the bundled shell later builds run, an @--exec-wrapper@ launcher,
-- or any file of the user's a @sandbox-paths@ entry names.  A bind is
-- read-only through every mount beneath its source, which a recursive bind
-- brings along.  A device node stays usable on a read-only mount.  Outside
-- the plan the helper binds two host paths writable: where the kernel will
-- not mount a devpts of the sandbox's own, it binds the host's
-- @\/dev\/pts@ and @\/dev\/ptmx@ instead, as upstream does.
--
-- A build directory that holds the store directory is upstream's error
-- (@startBuilder@ in LDG).  A target that is not absolute, or has a @..@
-- component, is refused, since joined to the chroot's root it names a path
-- outside it; upstream joins its targets as they are (@runChild@ in LDG).
sandboxPlan :: PlanInputs -> Either Text SandboxPlan
sandboxPlan inputs
  | piBuildDirSeen inputs `BS.isPrefixOf` piStoreDir inputs = Left "`sandbox-build-dir` must not contain the storeDir"
  | Just target <- find leavesRoot (piBuildDirSeen inputs : map spTarget (piSandboxPaths inputs)) = Left (outsideSandboxMessage target)
  | otherwise =
      Right
        SandboxPlan
          { planRoot = piRoot inputs,
            planBuildDir = piBuildDirSeen inputs,
            planDevShmSize = piDevShmSize inputs,
            planNamespace = piNamespace inputs,
            planDropGroups = piDropGroups inputs,
            planProtections = piProtections inputs,
            planBuilderIds = piBuilderIds inputs,
            planBinds = [Bind target source access presence resolution | (target, Entry source access presence resolution) <- Map.toAscList withHostPaths],
            planEnvironment = piEnvironment inputs
          }
  where
    configured = foldl' (\m sp -> Map.insert (spTarget sp) (Entry (spSource sp) ReadOnlyBind (spPresence sp) SourceAsGiven) m) Map.empty (piSandboxPaths inputs)
    withBuildDir = Map.insert (piBuildDirSeen inputs) (Entry (piBuildDirOnDisk inputs) ReadWriteBind RequiredPath SourceAsGiven) configured
    withStore = foldl' (\m p -> Map.insert p (Entry p ReadOnlyBind RequiredPath SourceAsGiven) m) withBuildDir (piSandboxClosure inputs ++ piInputs inputs)
    withoutOutputs = foldl' (flip Map.delete) withStore (piOutputs inputs)
    devices
      | Map.member devDir withoutOutputs = []
      | otherwise = [(node, Entry node ReadOnlyBind RequiredPath SourceResolved) | node <- deviceNodes]
    networkFiles = case piNamespace inputs of
      LoopbackNamespace -> []
      PastaNamespace _ _ -> hostFiles (filter (/= resolvConfPath) hostNetworkFiles)
      HostNamespace -> hostFiles hostNetworkFiles
      UnconnectedNamespace -> hostFiles hostNetworkFiles
    hostFiles files =
      [(file, Entry file ReadOnlyBind OptionalPath SourceResolved) | file <- files]
        ++ [(caBundleTarget, Entry caFile ReadOnlyBind OptionalPath SourceResolved) | Just caFile <- [piCaFile inputs], not (BS.null caFile)]
    withHostPaths = foldl' (\m (target, entry) -> Map.insertWith keepExisting target entry m) withoutOutputs (devices ++ networkFiles)
    keepExisting _ existing = existing

-- | A bind before it has a target, as the map holds it.
data Entry = Entry !ByteString !BindAccess !PathPresence !SourceResolution

-- | Whether a target names no path in the sandbox: it is not absolute, or
-- has a @..@ component.
leavesRoot :: ByteString -> Bool
leavesRoot target = not ("/" `BS.isPrefixOf` target) || ".." `elem` BS8.split '/' target

-- | The refusal of a sandbox target that names no path in the sandbox:
-- one 'leavesRoot' finds on Linux, or a relative one on macOS.
outsideSandboxMessage :: ByteString -> Text
outsideSandboxMessage target = "the sandbox path '" <> TE.decodeUtf8Lenient target <> "' is not an absolute path without a '..' component, so it names no path in the sandbox"

-- | The first line of a plan, which names the version of its format and of
-- the channels around it.  The helper refuses any other.
planVersionLine :: ByteString
planVersionLine = "nova-nix-sandbox-plan 9\n"

-- | A plan as the helper reads it, given its tokens: the version line, a
-- line holding the length in bytes of the rest, then each token, its
-- length in decimal, a colon, its bytes and a NUL.  A token's length says
-- where it ends, so no bytes in a field, a NUL among them, can end it
-- early or start another; the helper, which uses each token as a C
-- string, refuses one that holds a NUL.  The plan's length lets the
-- helper read it and leave its standard input open behind it.
framePlan :: [ByteString] -> ByteString
framePlan tokens = planVersionLine <> BS8.pack (show (BS.length body)) <> "\n" <> body
  where
    body = foldMap token tokens
    token bytes = BS8.pack (show (BS.length bytes)) <> ":" <> bytes <> "\0"

-- | A Linux plan as the helper reads it ('framePlan'): the backend, then
-- each key and its values in one fixed order.  A network that @pasta@
-- connects is followed by @pasta@, the count of @pasta@'s command line
-- and that line, its program then 'pastaArguments'.  A bind is its
-- target, its source and its flags: @-@ for none, else @r@ (read-only),
-- @o@ (optional) and @c@ (resolve the source's symlinks).  An @env@ token
-- is one entry of the builder's environment.
renderPlan :: SandboxPlan -> ByteString
renderPlan plan =
  framePlan
    ( concat
        [ ["backend", "linux"],
          ["root", planRoot plan],
          ["build-dir", planBuildDir plan],
          ["dev-shm-size", planDevShmSize plan],
          ["sandbox-uid", BS8.pack (show sandboxUid)],
          ["sandbox-gid", BS8.pack (show sandboxGid)],
          ["host-uid", BS8.pack (show (builderUid (planBuilderIds plan)))],
          ["host-gid", BS8.pack (show (builderGid (planBuilderIds plan)))],
          namespaceTokens (planNamespace plan),
          ["drop-groups", dropGroupsToken (planDropGroups plan)],
          ["system-calls", syscallFilterToken (prSyscallFilter (planProtections plan))],
          ["new-privileges", newPrivilegesToken (prNewPrivileges (planProtections plan))],
          ["personality", personalityToken (prPersonality (planProtections plan))]
        ]
        ++ concatMap bindTokens (planBinds plan)
        ++ concatMap (\entry -> ["env", entry]) (planEnvironment plan)
    )
  where
    namespaceTokens namespace = case namespace of
      LoopbackNamespace -> ["network", "private"]
      HostNamespace -> ["network", "host"]
      UnconnectedNamespace -> ["network", "unconnected"]
      PastaNamespace program ipv6 ->
        let commandLine = program : pastaArguments ipv6
         in ["network", "pasta", "pasta", BS8.pack (show (length commandLine))] ++ commandLine
    dropGroupsToken groups = case groups of
      RequireDropGroups -> "require"
      TolerateKeptGroups -> "tolerate"
    syscallFilterToken syscalls = case syscalls of
      SyscallsFiltered -> "filtered"
      SyscallsUnfiltered -> "any"
    newPrivilegesToken privileges = case privileges of
      NewPrivilegesRefused -> "refused"
      NewPrivilegesAllowed -> "allowed"
    personalityToken personality = case personality of
      OwnPersonality -> "own"
      Linux32Personality -> "linux32"
    bindTokens bind = ["bind", bindTarget bind, bindSource bind, bindFlags bind]
    bindFlags bind = case flagLetters bind of
      "" -> "-"
      letters -> letters
    flagLetters bind =
      BS8.pack
        ( ['r' | bindAccess bind == ReadOnlyBind]
            ++ ['o' | bindPresence bind == OptionalPath]
            ++ ['c' | bindResolution bind == SourceResolved]
        )

-- ---------------------------------------------------------------------------
-- The chroot
-- ---------------------------------------------------------------------------

-- | What the chroot holds before the helper binds anything into it, each
-- path as the builder sees it.
data SkeletonEntry
  = -- | A directory, and its mode.
    SkeletonDir !ByteString !Word32
  | -- | The store directory, writable by its owner and its group and
    -- sticky, whose group is the build users' when the build runs as one,
    -- as upstream's is, so the builder can write its outputs there.
    SkeletonStoreDir !ByteString
  | -- | A file, and its contents.
    SkeletonFile !ByteString !ByteString
  | -- | A symlink, and its target.
    SkeletonLink !ByteString !ByteString
  deriving (Eq, Show)

-- | Upstream's chroot before the binds (@startBuilder@ in LDG): a
-- writable @\/tmp@, @\/etc@ with the build user's @passwd@ and @group@ and,
-- for a build with a network of its own, @hosts@, or for a fixed-output
-- one @nsswitch.conf@, and in a namespace @pasta@ connects the host's
-- @resolv.conf@, given where the host has one, with @pasta@'s nameservers
-- ('pastaResolvConf'); the store directory ('SkeletonStoreDir');
-- @\/proc@; and unless @\/dev@ is bound whole, @\/dev\/shm@, @\/dev\/pts@
-- and the links into @\/proc\/self\/fd@ (@runChild@ in LDG).  A
-- directory above the store directory is created with the default mode.
-- The helper gives @\/etc@ upstream's mode, 0555, once its binds are in
-- place.
chrootSkeleton :: ByteString -> ByteString -> NetworkNamespace -> Maybe ByteString -> [SandboxPath] -> [SkeletonEntry]
chrootSkeleton storeDir buildDirSeen namespace hostResolvConf paths =
  [SkeletonDir "/tmp" stickyWritable, SkeletonDir "/etc" plainDir, SkeletonFile "/etc/passwd" (passwdFile buildDirSeen), SkeletonFile "/etc/group" groupFile]
    ++ networkFile
    ++ [SkeletonStoreDir storeDir, SkeletonDir "/proc" plainDir]
    ++ devEntries
  where
    networkFile = case namespace of
      LoopbackNamespace -> [SkeletonFile "/etc/hosts" "127.0.0.1 localhost\n::1 localhost\n"]
      PastaNamespace _ ipv6 -> nsswitch : [SkeletonFile resolvConfPath (pastaResolvConf ipv6 conf) | Just conf <- [hostResolvConf]]
      HostNamespace -> [nsswitch]
      UnconnectedNamespace -> [nsswitch]
    nsswitch = SkeletonFile "/etc/nsswitch.conf" "hosts: files dns\nservices: files\n"
    devEntries
      | any ((== devDir) . spTarget) paths = []
      | otherwise =
          [ SkeletonDir devDir plainDir,
            SkeletonDir "/dev/shm" plainDir,
            SkeletonDir "/dev/pts" plainDir,
            SkeletonLink "/dev/fd" "/proc/self/fd",
            SkeletonLink "/dev/stdin" "/proc/self/fd/0",
            SkeletonLink "/dev/stdout" "/proc/self/fd/1",
            SkeletonLink "/dev/stderr" "/proc/self/fd/2"
          ]
    stickyWritable = 0o1777
    plainDir = 0o755

-- | Upstream's @\/etc\/passwd@ for a build (@startBuilder@ in LDG), whose
-- home is the build directory as the builder sees it.
passwdFile :: ByteString -> ByteString
passwdFile home =
  BS.concat
    [ "root:x:0:0:Nix build user:",
      home,
      ":/noshell\n",
      "nixbld:x:",
      BS8.pack (show sandboxUid),
      ":",
      BS8.pack (show sandboxGid),
      ":Nix build user:",
      home,
      ":/noshell\n",
      "nobody:x:65534:65534:Nobody:/:/noshell\n"
    ]

-- | Upstream's @\/etc\/group@ for a build (@startBuilder@ in LDG).
groupFile :: ByteString
groupFile = BS.concat ["root:x:0:\n", "nixbld:!:", BS8.pack (show sandboxGid), ":\n", "nogroup:x:65534:\n"]

-- ---------------------------------------------------------------------------
-- The macOS profile
-- ---------------------------------------------------------------------------

-- | A host path a macOS build may read and run, as upstream's
-- @pathsInChroot@ holds one (@DarwinDerivationBuilder::setUser@): where
-- the build sees it, where
-- it is on the host, and whether it may be missing.  The profile names
-- the path the build sees, which must be where it is.
data DarwinPath = DarwinPath
  { darwinTarget :: !ByteString,
    darwinSource :: !ByteString,
    darwinPresence :: !PathPresence
  }
  deriving (Eq, Show)

-- | What a macOS build's paths are made from, each as bytes.  A profile
-- matches a path as the kernel resolves it, so the store directory and
-- the build directory are given resolved as well as as the builder sees
-- them, and the inputs and the closure are given beneath the resolved
-- store directory.
data DarwinPathInputs = DarwinPathInputs
  { -- | The @.drv@ path, which a refused impure path names.
    dpiDrvPath :: !StorePath,
    dpiStoreDir :: !ByteString,
    dpiRealStoreDir :: !ByteString,
    dpiBuildDir :: !ByteString,
    dpiRealBuildDir :: !ByteString,
    -- | The @sandbox-paths@ entries.
    dpiSandboxPaths :: ![SandboxPath],
    -- | The closure of the entries whose source is in the store.
    dpiSandboxClosure :: ![ByteString],
    -- | The derivation's @__impureHostDeps@.
    dpiImpureHostDeps :: !(Set ByteString),
    -- | @allowed-impure-host-deps@.
    dpiAllowedImpureHostDeps :: !(Set ByteString),
    -- | The closure of the build's inputs, upstream's @inputPaths@.
    dpiInputs :: ![ByteString]
  }
  deriving (Eq, Show)

-- | A macOS build's paths: each it may read and run, in the targets'
-- sorted order, and the directories above them it may read.
data DarwinPaths = DarwinPaths
  { dpPaths :: ![DarwinPath],
    dpAncestry :: ![ByteString]
  }
  deriving (Eq, Show)

-- | The paths of a macOS build, built up as upstream builds them
-- (@DerivationBuildingGoal::buildLocally@,
-- @UnixDerivationBuilderImpl::getPathsInSandbox@ and
-- @DarwinDerivationBuilder::setUser@ at 2.36.0): the @sandbox-paths@
-- entries, a later one for a target
-- replacing an earlier; the closure of the entries in the store; the
-- build directory; each @__impureHostDeps@ path, which may be missing;
-- then the input closure.
--
-- The ancestry is every directory above a path but an input, and the
-- store directory with every directory above it but the root, read
-- before the inputs join, which share it.  The store directory and the
-- build directory count both as the builder sees them and as they
-- resolve, so a build can follow a link on its way to either.
--
-- An impure path is refused, in upstream's words, unless it is an entry
-- of @allowed-impure-host-deps@ or beneath one, each compared once its
-- @.@ and @..@ components are resolved.  A @sandbox-paths@ target that is
-- not absolute is refused, in the words the Linux sandbox refuses it
-- with, where upstream loops forever looking for the root above it.
darwinPathsInSandbox :: DarwinPathInputs -> Either Text DarwinPaths
darwinPathsInSandbox inputs
  | Just target <- find (not . ("/" `BS.isPrefixOf`)) (map spTarget (dpiSandboxPaths inputs)) = Left (outsideSandboxMessage target)
  | otherwise = do
      impure <- traverse allowedImpure (Set.toAscList (dpiImpureHostDeps inputs))
      let configured = foldl' (\m sp -> Map.insert (spTarget sp) (DarwinPath (spTarget sp) (spSource sp) (spPresence sp)) m) Map.empty (dpiSandboxPaths inputs)
          withClosure = foldl' (\m p -> Map.insert p (itself RequiredPath p) m) configured (dpiSandboxClosure inputs)
          withBuildDir = Map.insert (dpiRealBuildDir inputs) (itself RequiredPath (dpiRealBuildDir inputs)) withClosure
          withImpure = foldl' (\m p -> Map.insert p (itself OptionalPath p) m) withBuildDir impure
          withInputs = foldl' (\m p -> Map.insert p (itself RequiredPath p) m) withImpure (dpiInputs inputs)
          ancestry =
            Set.fromList (concatMap pathParents (dpiBuildDir inputs : Map.keys withImpure))
              <> Set.fromList (concatMap selfAndParents [dpiStoreDir inputs, dpiRealStoreDir inputs])
      Right (DarwinPaths (Map.elems withInputs) (Set.toAscList ancestry))
  where
    itself presence path = DarwinPath path path presence
    allowedImpure dep = do
      canonical <- canonicalPath dep
      let search [] = Left ("derivation '" <> storePathToText defaultStoreDir (dpiDrvPath inputs) <> "' requested impure path '" <> TE.decodeUtf8Lenient dep <> "', but it was not in allowed-impure-host-deps")
          search (prefix : rest) = do
            allowed <- canonicalPath prefix
            case dirOrInDir canonical allowed of
              True -> Right dep
              False -> search rest
      search (Set.toAscList (dpiAllowedImpureHostDeps inputs))
    selfAndParents path
      | path == "/" = []
      | otherwise = path : selfAndParents (parentDir path)

-- | Every directory above an absolute path, the root included, as
-- upstream walks @parent_path@ up to it (@DarwinDerivationBuilder::setUser@).
pathParents :: ByteString -> [ByteString]
pathParents path
  | path == "/" = []
  | otherwise = let up = parentDir path in up : pathParents up

-- | @std::filesystem::path::parent_path@ of an absolute path: the path
-- without its last component, or the root above a top-level one.  A path
-- with a trailing slash has an empty last component, so its parent is
-- the path without the slash.
parentDir :: ByteString -> ByteString
parentDir path = case BS8.dropWhileEnd (== '/') (fst (BS8.breakEnd (== '/') path)) of
  "" -> "/"
  dir -> dir

-- | Upstream's @canonPath@ without resolving links
-- (file-system.cc and file-path-impl.hh at 2.36.0): an absolute
-- path with its empty and @.@ components dropped and each @..@ taking
-- the component before it away, the root's staying.
canonicalPath :: ByteString -> Either Text ByteString
canonicalPath path
  | BS.null path = Left "cannot canonicalise an empty path"
  | not ("/" `BS.isPrefixOf` path) = Left ("not an absolute path: \"" <> TE.decodeUtf8Lenient path <> "\"")
  | otherwise = Right ("/" <> BS.intercalate "/" (reverse (foldl' step [] (BS8.split '/' path))))
  where
    step kept component = case component of
      "" -> kept
      "." -> kept
      ".." -> drop 1 kept
      _ -> component : kept

-- | Upstream's @isDirOrInDir@ (file-system.cc at 2.36.0) for two
-- canonical paths: the same path, or one whose components start with all
-- of the other's.
dirOrInDir :: ByteString -> ByteString -> Bool
dirOrInDir path dir = path == dir || (length dirParts < length pathParts && dirParts `isPrefixOf` pathParts)
  where
    pathParts = components path
    dirParts = components dir
    components = filter (not . BS.null) . BS8.split '/'

-- | The one path the profile can name for an entry, its target, which
-- upstream's refuses unless the entry's source is the same path
-- (@DarwinDerivationBuilder::setUser@).
darwinPathTarget :: DarwinPath -> Either Text ByteString
darwinPathTarget path
  | darwinTarget path == darwinSource path = Right (darwinTarget path)
  | otherwise = Left (setupContext <> "can't map " <> quoted (darwinTarget path) <> " to " <> quoted (darwinSource path) <> ": mismatched impure paths not supported on Darwin")
  where
    quoted bytes = "\"" <> TE.decodeUtf8Lenient bytes <> "\""

-- | What @lstat@ found at a path.
data PathFound
  = FoundDirectory
  | -- | A file, a link or anything else that is not a directory.
    FoundOther
  | -- | Nothing could be found, with the @errno@ that said why.
    LstatFailed !Int
  deriving (Eq, Show)

-- | How the profile names a host path: a directory with everything
-- beneath it, or the one node at the path (@DarwinDerivationBuilder::setUser@).
data ProfileFilter = Subpath !ByteString | Literal !ByteString
  deriving (Eq, Show)

-- | What an entry adds to the profile, given what @lstat@ found at its
-- target, as upstream decides it (@DarwinDerivationBuilder::setUser@,
-- with @maybeLstat@ in unix/file-system.cc at 2.36.0): nothing for a
-- missing entry that
-- may be missing; for a missing one that may not, upstream's error, whose
-- quote is never closed as upstream's format leaves it; and for any other
-- failure, @maybeLstat@'s.  A path is missing when @lstat@ says @ENOENT@
-- or @ENOTDIR@.
profileFilter :: DarwinPath -> PathFound -> Either Text (Maybe ProfileFilter)
profileFilter path found = case found of
  FoundDirectory -> Right (Just (Subpath target))
  FoundOther -> Right (Just (Literal target))
  LstatFailed number
    | Errno (fromIntegral number) `notElem` [eNOENT, eNOTDIR] -> Left (setupContext <> "getting status of \"" <> shown <> "\"" <> errnoSuffix number)
    | darwinPresence path == OptionalPath -> Right Nothing
    | otherwise -> Left (setupContext <> "getting attributes of required path '" <> shown <> errnoSuffix number)
  where
    target = darwinTarget path
    shown = TE.decodeUtf8Lenient target

-- | What a macOS build's profile is made from.
data DarwinProfile = DarwinProfile
  { dprViolationLog :: !ViolationLog,
    dprNetwork :: !Network,
    -- | The store directory, resolved.
    dprStoreDir :: !ByteString,
    -- | The paths the outputs are written to, resolved.
    dprOutputs :: ![ByteString],
    -- | The paths the build reads and runs ('darwinPathsInSandbox'), each
    -- as 'profileFilter' names it.
    dprPaths :: ![ProfileFilter],
    dprAncestry :: ![ByteString],
    -- | The derivation's @__sandboxProfile@.
    dprExtra :: !ByteString
  }
  deriving (Eq, Show)

-- | A macOS build's profile, nova-nix's own text written to upstream
-- Nix's rules: everything is denied unless an allow form here allows it,
-- and what is refused is logged only under 'ViolationsLogged'.  The build
-- may write its outputs and its build directory ('profileBase'); a
-- fixed-output build reaches the network ('profileNetwork'); the inputs
-- and every other path ('darwinPathsInSandbox') may be read and run; and
-- each directory of the ancestry may be read, so a path to them resolves.
-- The terminals are refused after every rule that could allow one
-- ('profileTerminals'), the derivation's own text follows, and the build's
-- mark ('profileMark') comes last.
--
-- macOS compiles the path filters of one operation into one table of at
-- most 64 KiB, however many forms hold them, so the paths in the store
-- are grouped by the first byte of their name, their hash's, each group
-- behind a prefix filter of its own, which gets a table of its own, as
-- upstream groups them; the prefix holds every path of its group, so it
-- allows nothing more.  Every other path is in one form of its own.
--
-- A later rule for an operation overrides an earlier one for it, so
-- writes beneath the store directory are denied after the scratch rule,
-- and the build directory, which nova-nix keeps in the store, and the
-- outputs are allowed again after the denial.  The allowing rule names
-- @file-write*@, since one for the wider @file*@ does not override a
-- denial of @file-write*@.
--
-- Upstream allows writes to the inputs and paths too, under build users
-- who own none of them.  nova-nix's builder runs as the invoking user,
-- who owns the store and the files a @sandbox-paths@ entry may name, so
-- this profile lets the build read and run them alone, as the Linux
-- sandbox binds every host path read-only.  A path is written in a
-- string escaped for the profile's reader ('profileString'), as upstream
-- escapes it.  An allow form of paths is never written with no path,
-- which would allow its operations everywhere.
darwinProfile :: DarwinProfile -> ByteString
darwinProfile profile =
  BS.concat
    [ "(version 1)\n",
      denyDefault,
      profileBase,
      networkRules,
      storeRules,
      section "The outputs the build writes." "file-read* file-write* process-exec" (map Subpath (dprOutputs profile)),
      section "The host paths the build reads and runs." readAndRun otherPaths,
      bucketForms,
      section "The directories above them, so a path to them resolves." "file-read*" (map Literal (dprAncestry profile)),
      profileTerminals,
      endLine (dprExtra profile),
      profileMark
    ]
  where
    denyDefault = case dprViolationLog profile of
      ViolationsUnlogged -> "(deny default (with no-log))\n"
      ViolationsLogged -> "(deny default)\n"
    networkRules = case dprNetwork profile of
      PrivateNetwork -> ""
      HostNetwork -> profileNetwork
    readAndRun = "file-read* process-exec"
    storePrefix = dprStoreDir profile <> "/"
    -- A store path's bucket is the first byte of its name, its hash's.
    bucketOf pathFilter = BS.uncons =<< BS.stripPrefix storePrefix (filterPath pathFilter)
    (storePaths, otherPaths) = partitionEithers [maybe (Right pathFilter) (\(byte, _) -> Left (byte, pathFilter)) (bucketOf pathFilter) | pathFilter <- dprPaths profile]
    buckets = Map.toAscList (Map.fromListWith (flip (++)) [(byte, [pathFilter]) | (byte, pathFilter) <- storePaths])
    bucketForms = case buckets of
      [] -> ""
      _ -> "; The store paths the build reads and runs, a form for each first\n; character of their hash.\n" <> foldMap bucketForm buckets
    bucketForm (byte, filters) =
      BS.concat
        [ "(allow " <> readAndRun <> "\n",
          "\t(require-all\n",
          "\t\t(prefix " <> profileString (BS.snoc storePrefix byte) <> ")\n",
          "\t\t(require-any\n",
          foldMap (\pathFilter -> "\t\t" <> filterLine pathFilter) filters,
          "\t\t)))\n"
        ]
    storeRules =
      BS8.unlines
        [ "; The store, which no rule above opens to writes, and the build",
          "; directory within it, opened again.",
          "(deny file-write* (subpath " <> profileString (dprStoreDir profile) <> "))",
          "(allow file-read* file-write* process-exec network-outbound network-inbound (subpath (param \"_NIX_BUILD_TOP\")))"
        ]

-- | A comment, then an allow form of the operations over the filters, one
-- to a line, or nothing for no filter.
section :: ByteString -> ByteString -> [ProfileFilter] -> ByteString
section _ _ [] = ""
section text operations filters = "; " <> text <> "\n(allow " <> operations <> "\n" <> foldMap filterLine filters <> ")\n"

-- | The path a filter names.
filterPath :: ProfileFilter -> ByteString
filterPath pathFilter = case pathFilter of
  Subpath path -> path
  Literal path -> path

-- | A filter's line in an allow form.
filterLine :: ProfileFilter -> ByteString
filterLine profileFilterValue = case profileFilterValue of
  Subpath path -> "\t(subpath " <> profileString path <> ")\n"
  Literal path -> "\t(literal " <> profileString path <> ")\n"

-- | A string of the profile's language holding these bytes: a backslash
-- and a double quote are escaped with a backslash, as its reader takes
-- them.
profileString :: ByteString -> ByteString
profileString bytes = "\"" <> BS.concatMap escape bytes <> "\""
  where
    escape byte
      | byte == backslash || byte == doubleQuote = BS.pack [backslash, byte]
      | otherwise = BS.singleton byte
    backslash = 0x5c
    doubleQuote = 0x22

-- | The rules every macOS build's profile holds, after its default
-- refusal: the scratch space, starting processes and signalling the build's
-- own, the standard devices, the system files programs read and local
-- networking on request, as upstream Nix's profile allows them.  The
-- parameters are the helper's ('darwinParameters').  @TMPDIR@ is defined as
-- upstream's profile defines it, for a derivation's own text to use.
--
-- Three of upstream's rules are left out, since each reaches the
-- invoking user's own resources, which upstream's build user cannot:
-- writes, programs and Unix sockets in the temporary directory nova-nix
-- runs with, where the user's live sockets and files are
-- ('darwinParameters'); pseudo-terminals, through which a build would
-- read and write the user's terminals ('profileTerminals'); and POSIX
-- shared memory and System V's shared memory and semaphores, through
-- which it would attach the user's own, named or keyed as they are (a
-- PostgreSQL server's System V segment, for one).  POSIX semaphores,
-- which Python's multiprocessing takes, are kept, though a build can open
-- one of the user's by name too.  Undo each when builds run as build
-- users of their own, under a daemon, whose resources are theirs alone.
--
-- Two exposures no rule closes while the builder runs as the invoking
-- user, which build users would: a build may still create System V
-- segments and semaphores, which no rule refuses, though it can neither
-- attach, use nor remove one, so each it creates outlives the build,
-- counts against the system's limit of them (@kern.sysv.shmmni@
-- segments), and may hold a key one of the user's programs wants; and a
-- build may read the command lines of the user's other processes
-- (@KERN_PROCARGS2@), which neither @sysctl-read@ nor
-- @process-info*@ rules reach, where the kernel refuses a build user
-- another user's.
profileBase :: ByteString
profileBase =
  BS8.unlines
    [ "; Scratch space: /tmp itself and the build's own directory, where the",
      "; build may also use Unix sockets.",
      "(define TMPDIR (param \"_GLOBAL_TMP_DIR\"))",
      "(allow file* process-exec network-outbound network-inbound",
      "\t(literal \"/tmp\")",
      "\t(subpath (param \"_NIX_BUILD_TOP\")))",
      "; Processes: the build may start them and signal its own, and may",
      "; make no file setuid or setgid.",
      "(allow process-fork)",
      "(allow signal (target same-sandbox))",
      "(deny file-write-setugid)",
      "; System information, POSIX semaphores, sockets, and user and group",
      "; lookups.",
      "(allow sysctl-read)",
      "(allow ipc-posix-sem)",
      "(allow system-socket)",
      "(allow mach-lookup (global-name \"com.apple.system.opendirectoryd.libinfo\"))",
      "; Devices: the standard ones and DTrace's helper.",
      "(allow file*",
      "\t(literal \"/dev/null\")",
      "\t(literal \"/dev/zero\")",
      "\t(literal \"/dev/random\")",
      "\t(literal \"/dev/urandom\")",
      "\t(literal \"/dev/tty\")",
      "\t(literal \"/dev/stdin\")",
      "\t(literal \"/dev/stdout\")",
      "\t(literal \"/dev/stderr\")",
      "\t(subpath \"/dev/fd\")",
      "\t(literal \"/dev/dtracehelper\"))",
      "; The shell /bin/sh selects.",
      "(allow file* (literal \"/private/var/select/sh\"))",
      "; System files programs read: the system's version, time zones,",
      "; locales, and Rosetta, which runs a program built for the other",
      "; architecture.",
      "(allow file-read*",
      "\t(literal \"/System/Library/CoreServices/SystemVersion.plist\")",
      "\t(literal \"/System/Library/CoreServices/SystemVersionCompat.plist\")",
      "\t(subpath \"/usr/share/zoneinfo\")",
      "\t(subpath \"/usr/share/locale\")",
      "\t(subpath \"/Library/Apple/usr/libexec/oah\")",
      "\t(subpath \"/System/Library/Apple/usr/libexec/oah\")",
      "\t(subpath \"/System/Library/LaunchDaemons/com.apple.oahd.plist\")",
      "\t(subpath \"/Library/Apple/System/Library/LaunchDaemons/com.apple.oahd.plist\"))",
      "; The attributes of /dev, and of /etc and /var, links a path through",
      "; them follows.",
      "(allow file-read-metadata",
      "\t(literal \"/dev\")",
      "\t(literal \"/etc\")",
      "\t(literal \"/var\")",
      "\t(literal \"/private/var/tmp\"))",
      "; Loopback networking, with the name lookups it takes, for a build",
      "; that asks for it.",
      "(if (param \"_ALLOW_LOCAL_NETWORKING\")",
      "    (begin",
      "      (allow network* (remote ip \"localhost:*\"))",
      "      (allow network-inbound (local ip \"*:*\"))",
      "      (allow file-read-metadata",
      "\t(literal \"/etc/resolv.conf\")",
      "\t(literal \"/private/etc/resolv.conf\")",
      "\t(literal \"/etc/hosts\"))",
      "      (allow file-read*",
      "\t(literal \"/private/var/run/resolv.conf\")",
      "\t(literal \"/private/etc/hosts\"))",
      "      (allow network-outbound (remote unix-socket (path-literal \"/private/var/run/mDNSResponder\")))))"
    ]

-- | The build's mark, by which the helper finds the build's processes to
-- end them: a Mach service name the profile allows and one it refuses,
-- each random and made by the helper for this build alone.  No service
-- holds either name, so the first grants nothing.  Under @sandbox = true@
-- nothing else is in the profile, and no process of the build can change
-- its sandbox, so the mark holds.  Under @relaxed@ the rules come after a
-- derivation's own text, and text that would swallow them leaves a
-- profile macOS's sandbox refuses, but that text can redefine the
-- profile's own forms (@param@, @allow@, @deny@) and so drop the mark,
-- leaving its processes to outlive the build; @relaxed@ trusts the
-- derivation as it does one that asks for no sandbox at all.  Undo with
-- the helper's sweep, when builds run as build users of their own, under
-- a daemon.
profileMark :: ByteString
profileMark =
  BS8.unlines
    [ "; The build's mark, which the helper finds its processes by.",
      "(allow mach-lookup (global-name (param \"_NOVA_NIX_BUILD_TOKEN\")))",
      "(deny mach-lookup (global-name (param \"_NOVA_NIX_BUILD_DECOY\")))"
    ]

-- | Text with a newline at its end, unless it is empty or has one, so
-- what follows it starts a line of its own rather than ending a comment.
endLine :: ByteString -> ByteString
endLine text
  | BS.null text || "\n" `BS.isSuffixOf` text = text
  | otherwise = text <> "\n"

-- | The refusal of the terminals, after every rule that could allow one:
-- a terminal's device is the invoking user's, as the console's is, and
-- an @__impureHostDeps@ path @\/dev@, which the profile lets a build read
-- beneath, would let it read what the user types there.  No earlier rule
-- lets a build write beneath @\/dev@ but to its standard devices, and
-- opening @\/dev\/ptmx@ takes writing as well as reading, so the deny's
-- write half, and its line for @\/dev\/ptmx@, refuse nothing today; they
-- keep the terminals refused should an earlier rule widen.
-- @\/dev\/tty@, a process's controlling terminal, stays allowed, since a
-- builder leads a session with none.  Undo when builds run as build users
-- of their own, under a daemon.
profileTerminals :: ByteString
profileTerminals =
  BS8.unlines
    [ "; Terminals, which are the user's.",
      "(deny file-read* file-write*",
      "\t(literal \"/dev/ptmx\")",
      "\t(regex #\"^/dev/pty\")",
      "\t(regex #\"^/dev/tty.\")",
      "\t(literal \"/dev/console\"))"
    ]

-- | The rules a fixed-output build's profile adds: any network, name
-- lookups, and the certificate checks of trustd.  They allow what upstream
-- Nix's profile for a build with network access allows, which a fetch needs
-- to resolve a host and check its certificate.
profileNetwork :: ByteString
profileNetwork =
  BS8.unlines
    [ "; The network, for a fixed-output build, with name lookups and",
      "; certificate checks.",
      "(allow network* (local ip) (remote ip))",
      "(allow file-read-metadata",
      "\t(literal \"/etc/resolv.conf\")",
      "\t(literal \"/private/etc/resolv.conf\"))",
      "(allow file-read* (literal \"/private/var/run/resolv.conf\"))",
      "(allow network-outbound (remote unix-socket (path-literal \"/private/var/run/mDNSResponder\")))",
      "(allow mach-lookup",
      "\t(global-name \"com.apple.SystemConfiguration.DNSConfiguration\")",
      "\t(global-name \"com.apple.trustd\")",
      "\t(global-name \"com.apple.trustd.agent\"))"
    ]

-- ---------------------------------------------------------------------------
-- The macOS plan
-- ---------------------------------------------------------------------------

-- | What the helper does for one build on macOS.
data DarwinPlan = DarwinPlan
  { -- | The build directory, resolved as the profile names it, where the
    -- builder starts.
    darwinPlanBuildDir :: !ByteString,
    darwinPlanProfile :: !ByteString,
    -- | The build user the builder runs as, or nothing for the invoking
    -- user.
    darwinPlanBuildUser :: !(Maybe BuilderIds),
    -- | The values of the parameters the profile reads, by name.
    darwinPlanParameters :: ![(ByteString, ByteString)],
    -- | The builder's environment, as @NAME=VALUE@ entries.
    darwinPlanEnvironment :: ![ByteString]
  }
  deriving (Eq, Show)

-- | The parameters a macOS build's profile reads, as upstream names them
-- (@DarwinDerivationBuilder::setUser@), given the build directory and the
-- directory the build may keep temporary files in, both resolved:
-- @_NIX_BUILD_TOP@, the build directory; @_GLOBAL_TMP_DIR@, the
-- temporary directory, without trailing slashes, which a subpath filter
-- does not match through; and @_ALLOW_LOCAL_NETWORKING@ for a derivation
-- that asks for it.
--
-- Upstream's temporary directory is the one Nix runs with, @TMPDIR@ or
-- @\/tmp@, where its build user owns nothing, and so is a build's here
-- when it runs as a build user.  A builder run as the invoking user,
-- whose live Unix sockets and files are there, is given its build
-- directory in its place, which its @TMPDIR@ names already.
darwinParameters :: ByteString -> ByteString -> LocalNetworking -> [(ByteString, ByteString)]
darwinParameters buildDir tmpDir local =
  [("_NIX_BUILD_TOP", buildDir), ("_GLOBAL_TMP_DIR", BS8.dropWhileEnd (== '/') tmpDir)]
    ++ [("_ALLOW_LOCAL_NETWORKING", "1") | local == LocalNetworkingAllowed]

-- | A macOS plan as the helper reads it ('framePlan'): the backend, the
-- build directory, the profile and the build user's ids, @-@ for each when
-- the builder runs as the invoking user, then each parameter's name and
-- value, then the builder's environment.
renderDarwinPlan :: DarwinPlan -> ByteString
renderDarwinPlan plan =
  framePlan
    ( concat
        [ ["backend", "darwin"],
          ["build-dir", darwinPlanBuildDir plan],
          ["profile", darwinPlanProfile plan],
          ["build-uid", maybe noBuildUser (BS8.pack . show . builderUid) (darwinPlanBuildUser plan)],
          ["build-gid", maybe noBuildUser (BS8.pack . show . builderGid) (darwinPlanBuildUser plan)]
        ]
        ++ concat [["param", name, value] | (name, value) <- darwinPlanParameters plan]
        ++ concatMap (\entry -> ["env", entry]) (darwinPlanEnvironment plan)
    )
  where
    noBuildUser = "-"

-- ---------------------------------------------------------------------------
-- The Windows plan
-- ---------------------------------------------------------------------------

-- | What the helper does for one build on Windows (@sandbox\/windows.c@):
-- start the builder as a build slot's account, from the token the
-- process that starts the helper hands it, in the less privileged
-- AppContainer that token is of where the plan names one, with its image
-- opened as the token's, on the window station of that token's logon,
-- attached to a pseudoconsole the helper owns, and in a job that lets none
-- of its processes break away and caps each one's memory where the plan
-- names a cap, ending every process of the slot's account before the
-- builder starts and after the build.
data WindowsPlan = WindowsPlan
  { -- | The directory the builder starts in.
    windowsPlanBuildDir :: !ByteString,
    -- | The value of the helper's handle to the slot account's primary
    -- token, which the process that starts the helper duplicates into it
    -- after it is started and before it writes the plan: no handle is
    -- inherited.  The helper takes 1 to 2^31 - 1, the values a handle
    -- has.
    windowsPlanToken :: !Word32,
    -- | The slot's account, whose token that must be, and whose
    -- processes the helper ends before and after the build.
    windowsPlanSlot :: !Sid,
    -- | The builder's command line as @CreateProcess@ reads one: its
    -- program, and each argument quoted as the builder expects to read
    -- it, which a builder that parses its own command line, @cmd.exe@,
    -- expects unquoted ('Nix.Builder.builderCommandLine').  The helper
    -- takes it as UTF-8 and not empty.
    windowsPlanCommandLine :: !ByteString,
    -- | The SID of the less privileged AppContainer the token is of, which
    -- the helper takes in its @S-1-15-2-@ form and starts the builder in;
    -- none for a token of no container, which the helper refuses to be of
    -- one.
    windowsPlanContainer :: !(Maybe Sid),
    -- | The most memory each process of the build may commit, in bytes,
    -- which the helper takes above 0; none puts no limit on a process, as
    -- upstream puts none.
    windowsPlanMemoryCap :: !(Maybe Word64),
    -- | The builder's environment, as @NAME=VALUE@ entries, which the
    -- helper takes as UTF-8, and none of them empty.
    windowsPlanEnvironment :: ![ByteString]
  }
  deriving (Eq, Show)

-- | A Windows plan as the helper reads it ('framePlan'): the backend, the
-- build directory, the token's handle, the slot's SID, the command line,
-- the container, or @-@ for none, and the memory cap where there is one,
-- then the builder's environment.
renderWindowsPlan :: WindowsPlan -> ByteString
renderWindowsPlan plan =
  framePlan
    ( concat
        [ ["backend", "windows"],
          ["build-dir", windowsPlanBuildDir plan],
          ["token", BS8.pack (show (windowsPlanToken plan))],
          ["slot-sid", TE.encodeUtf8 (sidText (windowsPlanSlot plan))],
          ["command-line", windowsPlanCommandLine plan],
          ["container", maybe noContainer (TE.encodeUtf8 . sidText) (windowsPlanContainer plan)],
          foldMap (\cap -> ["memory-cap", BS8.pack (show cap)]) (windowsPlanMemoryCap plan)
        ]
        ++ concatMap (\entry -> ["env", entry]) (windowsPlanEnvironment plan)
    )

-- | What a Windows plan names for its container where the builder runs in
-- none.
noContainer :: ByteString
noContainer = "-"

-- | A failed Windows setup step, as 'setupFailureMessage' reports a Linux
-- one, with the Win32 error code the helper's record carries (the plan's
-- stage carries an errno), given the directory the builder starts in and
-- the program the helper executes.  The record of processes that remain
-- after the build is no setup step, and is worded without the setup's
-- context.  The sweep records with the error 0 say a process of the slot's
-- account was running when no build of it was, and was ended.  The record
-- of a listing of the processes that failed before the build is a setup step
-- like another.
windowsSetupFailureMessage :: ByteString -> ByteString -> StatusRecord WindowsStage -> Text
windowsSetupFailureMessage buildDir program record =
  context <> case recordStage record of
    WindowsStageInit -> win "the sandbox helper cannot limit the directories it loads libraries from"
    WindowsStagePlan -> sys "the sandbox helper cannot read its plan"
    WindowsStagePrivileges -> win "the sandbox helper cannot enable or disable the privileges that start a build as a build account"
    WindowsStageToken -> win "the sandbox helper was not given the build account's token"
    WindowsStageSlotSid -> win "the sandbox helper cannot read the build account's SID"
    WindowsStageTokenUser -> win "the token the sandbox helper was given is not the build account's"
    WindowsStageTokenIntegrity -> win "the token the sandbox helper was given does not run at the Low integrity level"
    WindowsStageTokenContainer -> win "the token the sandbox helper was given is not of the container its plan names"
    WindowsStageSweep
      | recordErrno record == 0 -> "the build account had a process running before the build" <> process <> ", which the sandbox helper ended"
      | otherwise -> win "the sandbox helper cannot end the build account's processes"
    WindowsStageProcessList -> win "the sandbox helper cannot list the build account's processes"
    WindowsStageStation -> win "creating the build's window station"
    WindowsStageDesktop -> win "creating the build's desktop"
    WindowsStageStationAccess -> win "closing the build's window station to creating a desktop"
    WindowsStageStdin -> win "opening 'NUL'"
    WindowsStageLog -> win "preparing the pipe the builder writes its log to"
    WindowsStageConsole -> win "creating the builder's console"
    WindowsStageJob -> win "creating the build's job"
    WindowsStageEnvironment -> win "preparing the builder's environment"
    WindowsStageBuildDir -> win ("changing into \"" <> TE.decodeUtf8Lenient buildDir <> "\"")
    WindowsStageCommandLine -> win "preparing the builder's command line"
    WindowsStageAttributes -> win "preparing the builder's start"
    WindowsStageImpersonate -> win "opening the builder's program as the build account"
    WindowsStageExec -> win ("executing '" <> TE.decodeUtf8Lenient program <> "'")
    WindowsStageRevert -> win "ending the sandbox helper's impersonation of the build account"
    WindowsStageAssign -> win "assigning the builder to the build's job"
    WindowsStageLifeline -> win "starting the sandbox helper's watch on its plan"
    WindowsStageContainer -> win "the builder's token is not of the less privileged container its plan names"
    WindowsStageReady -> win "writing to the build log"
    WindowsStageResume -> win "starting the builder"
    WindowsStageSurvivors
      | recordErrno record == 0 -> "the build account had a process running after the build" <> process <> ", started outside the build's job, which the sandbox helper ended"
      | otherwise -> win ("the build account's processes could not all be ended after the build" <> survivor)
  where
    -- A build that has ended is not one being set up.
    context
      | recordStage record == WindowsStageSurvivors = ""
      | otherwise = setupContext
    sys message = message <> errnoSuffix (recordErrno record)
    win message = message <> " (Windows error " <> T.pack (show (recordErrno record)) <> ")"
    survivor = maybe "" (\pid -> ": process " <> T.pack (show pid) <> " remains") (recordIndex record)
    process = maybe "" (\pid -> " (process " <> T.pack (show pid) <> ")") (recordIndex record)

-- | 'helperOutcome' for a Windows run, given the directory the builder
-- starts in and the program the helper executes.  A program that cannot be
-- executed is a setup that did not finish, with the Win32 error that says
-- why, where the other backends read the code as an @errno@ and write it
-- to the build log.  The records of the sweeps that end the slot's
-- processes are not setups that did not finish: one before the build says
-- the slot cannot be built in ('SlotRefused'), and one after it says
-- processes of the slot remain ('ProcessesRemain').  A listing of the
-- processes that failed before the build is a setup that did not finish,
-- which says nothing of the slot.
windowsHelperOutcome :: ByteString -> ByteString -> Either Text () -> SandboxSetup -> ExitCode -> ByteString -> HelperOutcome
windowsHelperOutcome buildDir program delivered setup exitCode status = case parseStatus windowsStageName status of
  Right (Just record)
    | recordStage record == WindowsStageSurvivors -> ProcessesRemain (failure record)
    | recordStage record == WindowsStageSweep -> SlotRefused (failure record)
  _ -> case helperOutcome WindowsStageExec windowsStageName (windowsSetupFailureMessage buildDir program) delivered setup exitCode status of
    ProgramNotExecuted code -> SetupIncomplete (failure (StatusRecord WindowsStageExec code Nothing))
    outcome -> outcome
  where
    failure = withSetupLines setup . windowsSetupFailureMessage buildDir program

-- ---------------------------------------------------------------------------
-- What the helper reports
-- ---------------------------------------------------------------------------

-- | A step of @nova-nix-sandbox run@ that can fail on Linux.
data SetupStage
  = StageStdout
  | StageSigchld
  | StagePlan
  | StageStdin
  | StageSetgroups
  | StageSync
  | StageSignals
  | StageClone
  | StageUidMap
  | StageSetgroupsDeny
  | StageGidMap
  | StagePidfd
  | StageHandover
  | -- | Opening the build's network namespace, for @pasta@.
    StagePastaNetns
  | -- | Opening the build's user namespace, for @pasta@.
    StagePastaUserns
  | StagePastaPipe
  | StagePastaFork
  | -- | Making @pasta@'s command line, the plan's with what the helper
    -- adds.
    StagePastaArguments
  | -- | Giving @pasta@ the descriptors it starts with: @\/dev\/null@, the
    -- build's user namespace and the pipe the helper reads.
    StagePastaDescriptors
  | -- | The steps of a helper that is root: @pasta@ runs as the build's
    -- ids, keeping the two capabilities it joins the build's user
    -- namespace with, which root owns.
    StagePastaKeepCaps
  | StagePastaSetgid
  | StagePastaSetuid
  | StagePastaCapabilities
  | StagePastaAmbient
  | StagePastaDeathSignal
  | StagePastaExec
  | -- | Reading what @pasta@ writes before its setup ends.
    StagePastaRead
  | -- | @pasta@ exited before it configured the build's interface, the
    -- record's index its exit status.
    StagePastaExit
  | -- | @pasta@ was killed before it configured the build's interface,
    -- the record's index the signal.
    StagePastaSignal
  | -- | @pasta@ closed its standard error before it configured the build's
    -- interface, and did not end.
    StagePastaUnended
  | -- | The process the helper keeps in the build's namespaces for @pasta@
    -- to join could not join its user namespace.
    StagePastaHolderUserns
  | -- | That process could not join the build's network namespace.
    StagePastaHolderNetns
  | -- | That process could not take the build's ids there.
    StagePastaHolderIds
  | -- | That process could not give up its capabilities there.
    StagePastaHolderCapabilities
  | -- | That process could not make itself dumpable, which @pasta@'s look
    -- at its namespace takes.
    StagePastaHolderDumpable
  | -- | That process could not set the signal it dies by with the helper.
    StagePastaHolderDeathSignal
  | -- | Reading that process's report of how its steps went.
    StagePastaHolderRead
  | -- | That process was not in place within the seconds the record's
    -- index gives, and was killed.
    StagePastaHolderTimeout
  | -- | That process exited before it was in place, the record's index
    -- its exit status.
    StagePastaHolderExit
  | -- | That process was killed before it was in place, the record's index
    -- the signal.
    StagePastaHolderSignal
  | -- | @pasta@ had not configured the build's interface within the
    -- seconds the record's index gives, and was killed.
    StagePastaTimeout
  | StageRelease
  | StagePdeathsig
  | StageSetsid
  | StageLoopbackSocket
  | StageLoopback
  | StageHostname
  | StageDomainname
  | StagePrivate
  | StageBindRoot
  | StageBindSource
  | StageBindTarget
  | StageBind
  | StageRemount
  | StageProc
  | StageDevShm
  | StageDevpts
  | StageEtc
  | StageChdirRoot
  | StageRealRoot
  | StagePivot
  | StageChroot
  | StageUmount
  | StageRmdir
  | StageNoNewPrivs
  | StageNoFilter
  | StageFilter
  | StageRuleset
  | StageLandlock
  | StagePersonality
  | StageSetgid
  | StageSetuid
  | StageChdir
  | StageKeyring
  | -- | Writing on the build log that the sandbox is set up
    -- ('sandboxReadyLine').
    StageReady
  | StageExec
  deriving (Eq, Show, Enum, Bounded)

-- | The token the helper writes for a stage.
setupStageName :: SetupStage -> ByteString
setupStageName stage = case stage of
  StageStdout -> "stdout"
  StageSigchld -> "sigchld"
  StagePlan -> "plan"
  StageStdin -> "stdin"
  StageSetgroups -> "setgroups"
  StageSync -> "sync"
  StageSignals -> "signals"
  StageClone -> "clone"
  StageUidMap -> "uid-map"
  StageSetgroupsDeny -> "setgroups-deny"
  StageGidMap -> "gid-map"
  StagePidfd -> "pidfd"
  StageHandover -> "handover"
  StagePastaNetns -> "pasta-netns"
  StagePastaUserns -> "pasta-userns"
  StagePastaPipe -> "pasta-pipe"
  StagePastaFork -> "pasta-fork"
  StagePastaArguments -> "pasta-arguments"
  StagePastaDescriptors -> "pasta-fds"
  StagePastaKeepCaps -> "pasta-keepcaps"
  StagePastaSetgid -> "pasta-setgid"
  StagePastaSetuid -> "pasta-setuid"
  StagePastaCapabilities -> "pasta-capset"
  StagePastaAmbient -> "pasta-ambient"
  StagePastaDeathSignal -> "pasta-pdeathsig"
  StagePastaExec -> "pasta-exec"
  StagePastaRead -> "pasta-read"
  StagePastaExit -> "pasta-exit"
  StagePastaSignal -> "pasta-signal"
  StagePastaUnended -> "pasta-unended"
  StagePastaHolderUserns -> "pasta-holder-userns"
  StagePastaHolderNetns -> "pasta-holder-netns"
  StagePastaHolderIds -> "pasta-holder-ids"
  StagePastaHolderCapabilities -> "pasta-holder-capset"
  StagePastaHolderDumpable -> "pasta-holder-dumpable"
  StagePastaHolderDeathSignal -> "pasta-holder-pdeathsig"
  StagePastaHolderRead -> "pasta-holder-read"
  StagePastaHolderTimeout -> "pasta-holder-timeout"
  StagePastaHolderExit -> "pasta-holder-exit"
  StagePastaHolderSignal -> "pasta-holder-signal"
  StagePastaTimeout -> "pasta-timeout"
  StageRelease -> "release"
  StagePdeathsig -> "pdeathsig"
  StageSetsid -> "setsid"
  StageLoopbackSocket -> "loopback-socket"
  StageLoopback -> "loopback"
  StageHostname -> "hostname"
  StageDomainname -> "domainname"
  StagePrivate -> "private"
  StageBindRoot -> "bind-root"
  StageBindSource -> "bind-source"
  StageBindTarget -> "bind-target"
  StageBind -> "bind"
  StageRemount -> "remount"
  StageProc -> "proc"
  StageDevShm -> "dev-shm"
  StageDevpts -> "devpts"
  StageEtc -> "etc"
  StageChdirRoot -> "chdir-root"
  StageRealRoot -> "real-root"
  StagePivot -> "pivot"
  StageChroot -> "chroot"
  StageUmount -> "umount"
  StageRmdir -> "rmdir"
  StageNoNewPrivs -> "no-new-privs"
  StageNoFilter -> "no-filter"
  StageFilter -> "filter"
  StageRuleset -> "ruleset"
  StageLandlock -> "landlock"
  StagePersonality -> "personality"
  StageSetgid -> "setgid"
  StageSetuid -> "setuid"
  StageChdir -> "chdir"
  StageKeyring -> "keyring"
  StageReady -> "ready"
  StageExec -> "exec"

-- | A step of @nova-nix-sandbox run@ that can fail on Windows, whose
-- record carries the Win32 error code of the call that failed, but for
-- the plan's, which carries an errno value as on every OS.
data WindowsStage
  = -- | Limiting the directories the helper loads libraries from, before it
    -- reads anything.
    WindowsStageInit
  | WindowsStagePlan
  | -- | Enabling or disabling the privileges that start a process as another
    -- account.
    WindowsStagePrivileges
  | -- | The plan's token: a handle this process holds, to a primary
    -- token.
    WindowsStageToken
  | WindowsStageSlotSid
  | -- | The token's user is not the plan's slot.
    WindowsStageTokenUser
  | -- | The token does not run at the Low integrity level.
    WindowsStageTokenIntegrity
  | -- | The token is not of the AppContainer the plan names, or is of one
    -- where the plan names none.
    WindowsStageTokenContainer
  | -- | Ending the processes running as the slot's account before the
    -- builder starts.  The record's index is the process that could not
    -- be ended, and a sweep that outlasts its wait carries
    -- @ERROR_TIMEOUT@.  A record with the error 0 says a process was
    -- running and was ended: the builder is not started either way, and the
    -- slot is set aside.
    WindowsStageSweep
  | -- | Listing the processes of the machine, to end those running as the
    -- slot's account before the builder starts.  The listing says nothing
    -- of the slot, which is not set aside: the build fails as it does for
    -- any step that could not be made.
    WindowsStageProcessList
  | -- | Making the window station of the logon of a container's build.
    WindowsStageStation
  | -- | Making the default desktop of that station.
    WindowsStageDesktop
  | -- | Taking the right to make a desktop from the station's access list
    -- once the desktop is made.
    WindowsStageStationAccess
  | -- | Opening NUL, the builder's standard input.
    WindowsStageStdin
  | -- | Copying the build log for the builder to inherit.
    WindowsStageLog
  | WindowsStageConsole
  | WindowsStageJob
  | WindowsStageEnvironment
  | WindowsStageBuildDir
  | WindowsStageCommandLine
  | -- | The list of the handles and the pseudoconsole the builder starts
    -- with.
    WindowsStageAttributes
  | -- | Impersonating the slot, whose access the builder's image is
    -- opened with.
    WindowsStageImpersonate
  | WindowsStageExec
  | -- | Ending the impersonation once the builder is started.
    WindowsStageRevert
  | -- | Assigning the builder to the build's job.
    WindowsStageAssign
  | -- | Starting the thread that watches the lifeline.
    WindowsStageLifeline
  | -- | The builder's own token, read before it runs, is not of the less
    -- privileged AppContainer the plan names, or cannot be read.  The
    -- builder is ended.
    WindowsStageContainer
  | -- | Writing on the build log that the sandbox is set up
    -- ('sandboxReadyLine').
    WindowsStageReady
  | WindowsStageResume
  | -- | Ending the processes running as the slot's account once the build
    -- has ended.  Written for a process that was running, since the
    -- build's job held none, which was started outside it, and for one that
    -- could not be ended or outlasted the wait: the record's index is that
    -- process, a sweep that outlasts its wait carries @ERROR_TIMEOUT@, and
    -- a process that was ended carries the error 0.
    WindowsStageSurvivors
  deriving (Eq, Show, Enum, Bounded)

-- | The token the helper writes for a Windows stage.
windowsStageName :: WindowsStage -> ByteString
windowsStageName stage = case stage of
  WindowsStageInit -> "init"
  WindowsStagePlan -> "plan"
  WindowsStagePrivileges -> "privileges"
  WindowsStageToken -> "token"
  WindowsStageSlotSid -> "slot-sid"
  WindowsStageTokenUser -> "token-user"
  WindowsStageTokenIntegrity -> "token-integrity"
  WindowsStageTokenContainer -> "token-container"
  WindowsStageSweep -> "sweep"
  WindowsStageProcessList -> "process-list"
  WindowsStageStation -> "station"
  WindowsStageDesktop -> "desktop"
  WindowsStageStationAccess -> "station-access"
  WindowsStageStdin -> "stdin"
  WindowsStageLog -> "log"
  WindowsStageConsole -> "console"
  WindowsStageJob -> "job"
  WindowsStageEnvironment -> "environment"
  WindowsStageBuildDir -> "build-dir"
  WindowsStageCommandLine -> "command-line"
  WindowsStageAttributes -> "attributes"
  WindowsStageImpersonate -> "impersonate"
  WindowsStageExec -> "exec"
  WindowsStageRevert -> "revert"
  WindowsStageAssign -> "assign"
  WindowsStageLifeline -> "lifeline"
  WindowsStageContainer -> "container"
  WindowsStageReady -> "ready"
  WindowsStageResume -> "resume"
  WindowsStageSurvivors -> "survivors"

-- | A check of @nova-nix-sandbox probe@ that can fail.
data ProbeStage
  = ProbeSigchld
  | ProbeUsernsMissing
  | ProbeUsernsMax
  | ProbeUsernsClone
  | ProbeUserns
  | ProbeAppArmor
  | ProbeMountns
  | ProbeProcRemount
  | -- | macOS's sandbox refused the probe's profile.
    ProbeSandbox
  | -- | The privileges that start a process as another account could
    -- not be enabled and disabled again, on Windows.
    ProbePrivileges
  | -- | The directories the helper loads libraries from could not be
    -- limited, on Windows.
    ProbeInit
  deriving (Eq, Show, Enum, Bounded)

-- | The token the helper writes for a probe check.
probeStageName :: ProbeStage -> ByteString
probeStageName stage = case stage of
  ProbeSigchld -> "sigchld"
  ProbeUsernsMissing -> "userns-missing"
  ProbeUsernsMax -> "userns-max"
  ProbeUsernsClone -> "userns-clone"
  ProbeUserns -> "userns"
  ProbeAppArmor -> "apparmor"
  ProbeMountns -> "mountns"
  ProbeProcRemount -> "proc-remount"
  ProbeSandbox -> "sandbox"
  ProbePrivileges -> "privileges"
  ProbeInit -> "init"

-- | The helper's report of a step that failed: the step, the @errno@ it
-- failed with (0 for none), and the plan entry or process it concerns.
data StatusRecord stage = StatusRecord
  { recordStage :: !stage,
    recordErrno :: !Int,
    recordIndex :: !(Maybe Int)
  }
  deriving (Eq, Show)

-- | Read what the helper wrote on its status output: nothing, which means
-- it did not fail, or one record.  Anything else is the refusal of a
-- status that cannot be read, since a helper that wrote something it
-- should not have has not run as this module expects.
parseStatus :: (Enum stage, Bounded stage) => (stage -> ByteString) -> ByteString -> Either Text (Maybe (StatusRecord stage))
parseStatus stageName bytes
  | BS.null bytes = Right Nothing
  | otherwise = case BS8.lines bytes of
      [line]
        | "\n" `BS.isSuffixOf` bytes,
          [name, errnoText, indexText] <- BS8.split ' ' line -> do
            stage <- maybe (Left unreadable) Right (lookup name named)
            number <- maybe (Left unreadable) Right (decimal errnoText)
            index <- maybe (Left unreadable) Right (indexOf indexText)
            Right (Just (StatusRecord stage number index))
      _ -> Left unreadable
  where
    named = [(stageName stage, stage) | stage <- [minBound .. maxBound]]
    unreadable = "the sandbox helper wrote a status that cannot be read: '" <> TE.decodeUtf8Lenient bytes <> "'"
    -- A record's numbers are an errno and an index, so one past a 32-bit
    -- int is no record the helper writes, and not read as a wrapped Int.
    decimal text
      | not (BS.null text), BS8.all (`elem` ['0' .. '9']) text = readMaybe (BS8.unpack text) >>= inRecordRange
      | otherwise = Nothing
    inRecordRange :: Integer -> Maybe Int
    inRecordRange number
      | number <= toInteger (maxBound :: Int32) = Just (fromInteger number)
      | otherwise = Nothing
    indexOf text
      | text == "-1" = Just Nothing
      | otherwise = Just <$> decimal text

-- | Why a sandboxed build cannot run in a sandbox on this system.
data Unavailability
  = -- | The platform has no sandbox nova-nix can make.
    PlatformUnsupported
  | -- | The helper was not found.
    HelperNotFound
  | -- | The helper could not be run, for the reason given.
    HelperUnrunnable !Text
  | -- | A check of the probe failed.
    ProbeFailed !(StatusRecord ProbeStage)
  | -- | The probe's report could not be read.
    ProbeUnreadable !Text
  | -- | The helper, or a directory on the way to it, is one an account
    -- other than SYSTEM, Administrators or TrustedInstaller could change,
    -- for the reason given, so a process that would run the helper with
    -- the privileges that start a build as another account does not.
    HelperDistrusted !Text
  | -- | A process that holds those privileges has no build users to take
    -- a build account from: @build-users-group@ names none.
    NoBuildAccounts
  deriving (Eq, Show)

-- | The cause, in a line, in upstream Nix's words where its probe logs
-- the same cause (at debug level); a cause that names nova-nix or its
-- helper is nova-nix's own.
unavailabilityCause :: Unavailability -> Text
unavailabilityCause cause = case cause of
  PlatformUnsupported -> "sandboxing builds is not supported on this platform"
  HelperNotFound -> "the sandbox helper 'nova-nix-sandbox' was not found beside nova-nix"
  HelperUnrunnable reason -> "the sandbox helper could not be run: " <> reason
  ProbeUnreadable reason -> reason
  HelperDistrusted reason -> "the sandbox helper cannot be trusted with the privileges that start a build as a build account: " <> reason
  NoBuildAccounts -> "'build-users-group' names no group, so there is no build account to run a sandboxed build as"
  ProbeFailed record -> case recordStage record of
    ProbeSigchld -> "the sandbox helper cannot reset SIGCHLD" <> errnoSuffix (recordErrno record)
    ProbeUsernsMissing -> "'/proc/self/ns/user' does not exist; your kernel was likely built without CONFIG_USER_NS=y"
    ProbeUsernsMax -> "user namespaces appear to be disabled; check '/proc/sys/user/max_user_namespaces'"
    ProbeUsernsClone -> "user namespaces appear to be disabled; check '/proc/sys/kernel/unprivileged_userns_clone'"
    ProbeUserns -> "user namespaces do not work on this system" <> errnoSuffix (recordErrno record)
    ProbeAppArmor -> "AppArmor restricts unprivileged user namespaces ('/proc/sys/kernel/apparmor_restrict_unprivileged_userns' is 1), and no AppArmor profile lets nova-nix-sandbox use them"
    ProbeMountns -> "mount namespaces do not work on this system" <> errnoSuffix (recordErrno record)
    ProbeProcRemount -> "PID namespaces do not work on this system: cannot remount /proc"
    ProbeSandbox -> "macOS's sandbox refuses a profile from nova-nix's process, as it refuses one from a process already in a sandbox"
    ProbePrivileges -> "the sandbox helper cannot enable and disable SeAssignPrimaryTokenPrivilege and SeIncreaseQuotaPrivilege, which start a build as a build account"
    ProbeInit -> "the sandbox helper cannot limit the directories it loads libraries from"

-- | Upstream's refusal of a sandboxed build on a system without the
-- namespaces, with @sandbox-fallback@ off (@tryLocalBuild@ in LDG,
-- @makeDerivationBuilder@ in unix-derivation-builder.cc at 2.36.0), or
-- for a cause upstream has no probe for, that cause.  Under the macOS
-- backend a failed probe is upstream's refusal of a profile macOS's
-- sandbox would not take (@DarwinDerivationBuilder::setUser@), which fails
-- the build whatever @sandbox-fallback@ says ('backendFallback').
unavailableMessage :: Maybe SandboxBackend -> Unavailability -> Text
unavailableMessage backend cause = case (backend, cause) of
  (Just DarwinBackend, ProbeFailed _) -> profileRefused
  (Just DarwinBackend, ProbeUnreadable _) -> profileRefused
  (Just WindowsBackend, _) -> ownCause
  (_, ProbeFailed _) -> namespacesUnsupported
  (_, ProbeUnreadable _) -> namespacesUnsupported
  _ -> ownCause
  where
    profileRefused = setupContext <> "failed to configure sandbox"
    ownCause = unavailabilityCause cause <> "; use '--no-sandbox' to disable sandboxing"
    namespacesUnsupported = "this system does not support the kernel namespaces that are required for sandboxing; use '--no-sandbox' to disable sandboxing"

-- | Why a build that runs as a build slot's account is refused where the
-- sandbox helper cannot be run, which is how the slot's builder is
-- started: the cause, with nothing about falling back to a build outside
-- the sandbox, which a build slot never does.
slotBuildRefusal :: Unavailability -> Text
slotBuildRefusal cause = "builds run as a build account, which needs the sandbox helper, and " <> unavailabilityCause cause

-- | What a build's builder is, as far as the sandbox is concerned.
data BuilderKind
  = -- | A program, which the helper starts in the sandbox.
    ProgramBuilder
  | -- | A builtin, which runs in nova-nix's own process and never through
    -- the helper.
    BuiltinBuilder
  deriving (Eq, Show)

-- | Whether the sandbox being unavailable stops a builder of the kind.
-- Upstream decides the sandbox from the system alone, for a builtin as for
-- a program, so what the probe finds of the system's namespaces, or of
-- macOS's sandbox, holds for a builtin too.  A helper that cannot be found
-- or run, or that is not trusted to be run, says nothing of the system,
-- and a builtin never runs through it; nor does a builtin run as a build
-- account.
stopsBuilder :: BuilderKind -> Unavailability -> Bool
stopsBuilder kind cause = case (kind, cause) of
  (BuiltinBuilder, HelperNotFound) -> False
  (BuiltinBuilder, HelperUnrunnable _) -> False
  (BuiltinBuilder, HelperDistrusted _) -> False
  (BuiltinBuilder, NoBuildAccounts) -> False
  _ -> True

-- | The one warning a process prints when its builds fall back to running
-- unsandboxed, without the @warning: @ lead a logger gives it
-- ('Nix.Logger.logWarning').  Where the probe finds that a Linux system
-- cannot make the namespaces, the only system and the only cause upstream
-- falls back on, it is upstream's: it names the setting that lets a build
-- fall back, and the two ways to silence the warning, and does not say why
-- the namespaces are unavailable.  Any other fallback is nova-nix's own,
-- which upstream does not make, and the warning names the cause.
fallbackWarning :: Maybe SandboxBackend -> Unavailability -> Text
fallbackWarning backend cause = case (backend, cause) of
  (Just LinuxBackend, ProbeFailed _) -> namespacesUnavailable
  (Just LinuxBackend, ProbeUnreadable _) -> namespacesUnavailable
  _ -> "building without a sandbox, since " <> unavailabilityCause cause
  where
    namespacesUnavailable = "auto-disabling sandboxing because the prerequisite namespaces are not available and 'sandbox-fallback' is enabled; use '--no-sandbox' or specify 'sandbox = false' setting to silence this warning"

-- | A failed setup step: the words of the @SysError@ upstream's
-- @startBuilder@ or @runChild@ throws for the step (LDG), with errno's
-- text after them, behind the line of context upstream adds to a failure
-- from the child (@startBuilder@ in LDG).  Upstream prints that context as a
-- trace line and then the error after an @error:@ of its own; here the two
-- are one line.  The plan names the bind an index points at, the host
-- directory bound as the build directory and the @pasta@ program, and the
-- program is the one the helper executes.  A step of starting @pasta@ is
-- in the words upstream's spawning of a program uses.
setupFailureMessage :: SandboxPlan -> ByteString -> StatusRecord SetupStage -> Text
setupFailureMessage plan program record =
  setupContext <> case recordStage record of
    StageStdout -> sys "cannot dup stderr into stdout"
    StageSigchld -> sys "resetting SIGCHLD"
    StagePlan -> sys "the sandbox helper cannot read its plan"
    StageStdin -> sys "cannot open '/dev/null'"
    StageSetgroups
      | Errno (fromIntegral (recordErrno record)) == ePERM -> "setgroups failed. Set the require-drop-supplementary-groups option to false to skip this step."
      | otherwise -> sys "setgroups failed"
    StageSync -> sys "creating pipe"
    StageSignals -> sys "setting signal handlers"
    StageClone -> "unable to start build process"
    StageUidMap -> sys ("opening file '" <> procFile "uid_map" <> "'")
    StageSetgroupsDeny -> sys ("opening file '" <> procFile "setgroups" <> "'")
    StageGidMap -> sys ("opening file '" <> procFile "gid_map" <> "'")
    StagePidfd -> sys "opening a pidfd for the build process"
    StageHandover -> sys "handing over the build process"
    StagePastaNetns -> sys "failed to open netns"
    StagePastaUserns -> sys "failed to open userns"
    StagePastaPipe -> sys "creating pipe"
    StagePastaFork -> sys "unable to fork"
    StagePastaArguments -> sys ("making the command line of " <> pastaProgram)
    StagePastaDescriptors -> sys ("giving " <> pastaProgram <> " its descriptors")
    StagePastaKeepCaps -> sys "setting keep-caps failed"
    StagePastaSetgid -> sys "setgid failed"
    StagePastaSetuid -> sys "setuid failed"
    StagePastaCapabilities -> sys "couldn't set capabilities"
    StagePastaAmbient -> sys "couldn't set ambient caps"
    StagePastaDeathSignal -> sys "setting death signal"
    StagePastaExec -> sys ("executing " <> pastaProgram)
    StagePastaRead -> sys ("reading from " <> pastaProgram)
    StagePastaExit -> "program " <> pastaProgram <> " failed with exit code " <> indexText
    StagePastaSignal -> "program " <> pastaProgram <> " failed due to signal " <> indexText
    StagePastaUnended -> "program " <> pastaProgram <> " closed its standard error before it configured the build's network, and did not end"
    StagePastaHolderUserns -> sys ("joining the build's user namespace, for " <> pastaProgram)
    StagePastaHolderNetns -> sys ("joining the build's network namespace, for " <> pastaProgram)
    StagePastaHolderIds -> sys ("taking the build's ids in its namespaces, for " <> pastaProgram)
    StagePastaHolderCapabilities -> sys ("giving up its capabilities in the build's namespaces, for " <> pastaProgram)
    StagePastaHolderDumpable -> sys ("making itself dumpable in the build's namespaces, for " <> pastaProgram)
    StagePastaHolderDeathSignal -> sys ("setting its death signal in the build's namespaces, for " <> pastaProgram)
    StagePastaHolderRead -> sys ("waiting for " <> holder)
    StagePastaHolderTimeout -> holder <> " was not in place within " <> indexText <> " seconds"
    StagePastaHolderExit -> holder <> " exited with code " <> indexText <> " before it was in place"
    StagePastaHolderSignal -> holder <> " was killed by signal " <> indexText <> " before it was in place"
    StagePastaTimeout -> "program " <> pastaProgram <> " did not configure the build's network within " <> indexText <> " seconds"
    StageRelease -> sys "writing to the build process"
    StagePdeathsig -> sys "setting death signal"
    StageSetsid -> sys "creating a new session"
    StageLoopbackSocket -> sys "cannot open IP socket"
    StageLoopback -> sys "cannot set loopback interface flags"
    StageHostname -> sys "cannot set host name"
    StageDomainname -> sys "cannot set domain name"
    StagePrivate -> sys "unable to make '/' private"
    StageBindRoot -> sys ("unable to bind mount '" <> shown (planRoot plan) <> "'")
    StageBindSource -> sys ("getting attributes of path '" <> maybe "" (shown . bindSource) bind <> "'")
    StageBindTarget -> sys ("creating directory '" <> inRoot (maybe "" bindTarget bind) <> "'")
    StageBind -> sys ("bind mount from '" <> maybe "" (shown . bindSource) bind <> "' to '" <> inRoot (maybe "" bindTarget bind) <> "' failed")
    StageRemount -> sys ("cannot remount '" <> inRoot (maybe "" bindTarget bind) <> "' read-only")
    StageProc -> sys "mounting /proc"
    StageDevShm -> sys "mounting /dev/shm"
    StageDevpts -> sys "mounting /dev/pts"
    StageEtc -> sys ("setting permissions on '" <> inRoot "/etc" <> "'")
    StageChdirRoot -> sys ("cannot change directory to '" <> shown (planRoot plan) <> "'")
    StageRealRoot -> sys "cannot create real-root directory"
    StagePivot -> sys ("cannot pivot old root directory onto '" <> inRoot "/real-root" <> "'")
    StageChroot -> sys ("cannot change root directory to '" <> shown (planRoot plan) <> "'")
    StageUmount -> sys "cannot unmount real root filesystem"
    StageRmdir -> sys "cannot remove real-root directory"
    StageNoNewPrivs -> protection NoNewPrivilegesStep
    StageNoFilter -> protection NoFilterStep
    StageFilter -> protection FilterStep
    StageRuleset -> protection RulesetStep
    StageLandlock -> protection LandlockStep
    StagePersonality -> protection PersonalityStep
    StageSetgid -> sys "setgid failed"
    StageSetuid -> sys "setuid failed"
    StageChdir -> sys ("changing into '" <> shown hostBuildDir <> "'")
    StageKeyring -> sys "unable to join a new session keyring"
    StageReady -> sys readyWriteFailure
    StageExec -> sys ("executing '" <> shown program <> "'")
  where
    sys message = message <> errnoSuffix (recordErrno record)
    bind = recordIndex record >>= \index -> lookup index (zip [0 ..] (planBinds plan))
    -- Upstream names the build directory on the host there (@runChild@ in
    -- LDG).
    hostBuildDir = maybe (planBuildDir plan) bindSource (find ((== planBuildDir plan) . bindTarget) (planBinds plan))
    protection step = protectionFailureMessage step (recordErrno record)
    procFile name = "/proc/" <> maybe "" (T.pack . show) (recordIndex record) <> "/" <> name
    indexText = maybe "" (T.pack . show) (recordIndex record)
    -- The program as upstream's error for a program names one, quoted.
    pastaProgram = case planNamespace plan of
      PastaNamespace pasta _ -> "'" <> shown pasta <> "'"
      _ -> "pasta"
    -- The process the helper keeps in the build's namespaces for pasta.
    holder = "the process that holds the build's namespaces for " <> pastaProgram
    inRoot path = shown (planRoot plan <> path)
    shown = TE.decodeUtf8Lenient

-- | A protection that could not be put on a builder, with the @errno@ it
-- failed with, in upstream's words.
protectionFailureMessage :: ProtectionStep -> Int -> Text
protectionFailureMessage step number = case step of
  NoNewPrivilegesStep -> sys "failed to set PR_SET_NO_NEW_PRIVS"
  NoFilterStep -> "seccomp is not supported on this platform; you can bypass this error by setting the option 'filter-syscalls' to false, but note that untrusted builds can then create setuid binaries!"
  FilterStep -> sys "unable to load seccomp BPF program"
  RulesetStep -> sys "failed to create a landlock ruleset"
  LandlockStep -> sys "failed to apply landlock"
  PersonalityStep -> sys "cannot set 32-bit personality"
  where
    sys message = message <> errnoSuffix number

-- | The line of context upstream puts before a failure of the builder's
-- process before its exec (@LocalDerivationGoal::startBuilder@ at 2.24.9,
-- @UnixDerivationBuilderImpl::processSandboxSetupMessages@ at 2.36.0).
setupContext :: Text
setupContext = "while setting up the build environment: "

-- | A step of @nova-nix-sandbox run@ that can fail on macOS.
data DarwinStage
  = DarwinStageStdout
  | DarwinStageSigchld
  | DarwinStagePlan
  | DarwinStageStdin
  | DarwinStageLog
  | DarwinStageLogMode
  | DarwinStageReport
  | DarwinStageLogWatch
  | DarwinStageRelay
  | DarwinStageOutput
  | DarwinStageSweep
  | DarwinStageSignals
  | DarwinStageFork
  | DarwinStageSetsid
  | DarwinStageChdir
  | DarwinStageSetgroups
  | DarwinStageSetgid
  | DarwinStageSetuid
  | -- | Writing on the build log that the sandbox is set up
    -- ('sandboxReadyLine').
    DarwinStageReady
  | DarwinStageExec
  deriving (Eq, Show, Enum, Bounded)

-- | The token the helper writes for a macOS stage.
darwinStageName :: DarwinStage -> ByteString
darwinStageName stage = case stage of
  DarwinStageStdout -> "stdout"
  DarwinStageSigchld -> "sigchld"
  DarwinStagePlan -> "plan"
  DarwinStageStdin -> "stdin"
  DarwinStageLog -> "log"
  DarwinStageLogMode -> "logmode"
  DarwinStageReport -> "report"
  DarwinStageLogWatch -> "logwatch"
  DarwinStageRelay -> "relay"
  DarwinStageOutput -> "output"
  DarwinStageSweep -> "sweep"
  DarwinStageSignals -> "signals"
  DarwinStageFork -> "fork"
  DarwinStageSetsid -> "setsid"
  DarwinStageChdir -> "chdir"
  DarwinStageSetgroups -> "setgroups"
  DarwinStageSetgid -> "setgid"
  DarwinStageSetuid -> "setuid"
  DarwinStageReady -> "ready"
  DarwinStageExec -> "exec"

-- | A failed macOS setup step, as 'setupFailureMessage' reports a Linux
-- one, in the words of upstream Nix's errors, given the plan and the
-- program the helper executes.  A profile macOS's sandbox refuses is no
-- step reported here: the builder's process writes upstream's line for it
-- to the build log and exits, as upstream's child does, and the build fails
-- for a helper that ended before the sandbox was set up
-- ('setupEndedMessage').  A failure to watch the build log goes on the
-- status channel, since the log it could not watch cannot carry it: before
-- the builder starts when the log cannot be watched at all, as
-- @\/dev\/null@ cannot, or once the build has ended when watching it fails
-- during the build, and then only when the builder's process reported no
-- failed step of its own, which the helper relays, so the channel holds
-- one record at most.  A failure to read that report is the helper's own.
darwinSetupFailureMessage :: DarwinPlan -> ByteString -> StatusRecord DarwinStage -> Text
darwinSetupFailureMessage plan program record = case recordStage record of
  DarwinStageStdout -> setup (sys "cannot dup stderr into stdout")
  DarwinStageSigchld -> setup (sys "resetting SIGCHLD")
  DarwinStagePlan -> setup (sys "the sandbox helper cannot read its plan")
  DarwinStageStdin -> setup (sys "opening '/dev/null'")
  DarwinStageLog -> setup (sys "preparing the pipe the builder writes its log to")
  DarwinStageLogMode -> setup (sys "making writes to the build log non-blocking")
  DarwinStageReport -> setup (sys "creating pipe")
  DarwinStageLogWatch -> sys "the sandbox helper cannot watch the build log, which must be pollable (a pipe or a regular file, not /dev/null)"
  DarwinStageRelay -> sys "the sandbox helper cannot read the builder's report of its setup"
  DarwinStageOutput -> setup (sys "redirecting the builder's output to its log pipe")
  DarwinStageSweep -> setup (sys "the sandbox helper cannot prepare to end the build's processes")
  DarwinStageSignals -> setup (sys "setting signal handlers")
  DarwinStageFork -> setup (sys "unable to fork")
  DarwinStageSetsid -> setup (sys "creating a new session")
  DarwinStageChdir -> setup (sys ("changing into \"" <> TE.decodeUtf8Lenient (darwinPlanBuildDir plan) <> "\""))
  DarwinStageSetgroups -> setup (sys "cannot set supplementary groups of build user")
  DarwinStageSetgid -> setup (sys "setgid failed")
  DarwinStageSetuid -> setup (sys "setuid failed")
  DarwinStageReady -> setup (sys readyWriteFailure)
  DarwinStageExec -> setup (sys ("executing '" <> TE.decodeUtf8Lenient program <> "'"))
  where
    setup = (setupContext <>)
    sys message = message <> errnoSuffix (recordErrno record)

-- | What the helper's run of a builder came to.
data HelperOutcome
  = -- | The sandbox was made and the builder ran, and the helper exited
    -- so: as the builder did, or with a failure of its own after it.
    BuilderRan !ExitCode
  | -- | The sandbox was made, and the builder's program could not be
    -- executed in it, for the reason the @errno@ gives.  Upstream's child
    -- is past its setup by then, so it writes why to the build log and
    -- exits, as the builder it was to start does.
    ProgramNotExecuted !Int
  | -- | The sandbox was not made, for the reason given.
    SetupIncomplete !Text
  | -- | The helper ended before it said the sandbox was set up, with no
    -- failed step reported, exiting as given, after writing the lines
    -- given on the build log ('setupEndedMessage').
    SetupEnded !ExitCode ![ByteString]
  | -- | The builder ran, and a process of the build user's it left could
    -- not be ended, for the reason given.  Only Windows' helper says so:
    -- its slot's account is then not given to another build.
    ProcessesRemain !Text
  | -- | The builder was not started, because the slot's account had a
    -- process running before the build or the sweep for one failed, for the
    -- reason given.  Only Windows' helper says so: its slot's account is
    -- not given to another build, and this build is given another slot.
    SlotRefused !Text
  deriving (Eq, Show)

-- | Read a run of the helper, given the stage of its backend that
-- executes the builder's program, the backend's stage names and its report
-- of a failed step ('setupFailureMessage', 'darwinSetupFailureMessage'),
-- whether the plan reached it, what the build log said of the sandbox, how
-- it exited and what it wrote on its status output.  A record is the step
-- that failed, which is the builder's program not being executed when it is
-- the stage that executes it.  With none, the exit is the builder's, which
-- the helper relays, or the helper's own failure after the builder ran,
-- its reason in the build log; unless the plan never reached it, when the
-- helper ended before it could report anything, or the log ended before
-- the helper said the sandbox was set up, when the builder never ran.  A
-- setup that failed gives the lines the helper wrote before it did
-- ('withSetupLines').
helperOutcome :: (Enum stage, Bounded stage, Eq stage) => stage -> (stage -> ByteString) -> (StatusRecord stage -> Text) -> Either Text () -> SandboxSetup -> ExitCode -> ByteString -> HelperOutcome
helperOutcome execStage stageName failureMessage delivered setup exitCode status = case parseStatus stageName status of
  Left unreadable -> incomplete unreadable
  Right (Just record)
    | recordStage record == execStage -> ProgramNotExecuted (recordErrno record)
    | otherwise -> incomplete (failureMessage record)
  Right Nothing -> case (delivered, setup) of
    (Left failure, _) -> incomplete ("the sandbox helper ended before it read its plan: " <> failure)
    (Right (), SetupUnfinished written) -> SetupEnded exitCode written
    (Right (), SandboxReady) -> BuilderRan exitCode
  where
    incomplete = SetupIncomplete . withSetupLines setup

-- | Why a sandbox was not made, with the lines the helper wrote before it
-- failed, which say more than the step it reports: what @pasta@ said
-- before it exited, or what a Windows builder's token was.  They are
-- joined as upstream joins them where its child ends with no error
-- reported ('setupEndedMessage').
withSetupLines :: SandboxSetup -> Text -> Text
withSetupLines setup reason = case setup of
  SetupUnfinished written | not (null written) -> reason <> " (" <> previousMessages written <> ")"
  _ -> reason

-- | The lines a sandbox's setup wrote, as upstream's error gives them.
previousMessages :: [ByteString] -> Text
previousMessages written = "previous messages: " <> T.intercalate "|" (map TE.decodeUtf8Lenient written)

-- | The line the helper writes on the build log once the builder's sandbox
-- is set up, as the last step before the builder runs, without its line
-- feed.  A build's clocks start as it is read, as upstream's start once its
-- child has set the sandbox up and said so on its log, and the line is not
-- one of the build log's ("Nix.Builder.Log").  The helper writes it as
-- @READY_LINE@.
sandboxReadyLine :: ByteString
sandboxReadyLine = "\STX"

-- | Whether a line the helper wrote as it set the sandbox up is @pasta@'s
-- own.  @pasta@ runs with @--quiet@ ('pastaArguments'), so what it writes
-- is a warning or an error, and a build that runs all the same logs it:
-- its network may lack what the line names.
pastaLine :: ByteString -> Bool
pastaLine = BS.isPrefixOf pastaLinePrefix

-- | What the helper writes before each line it copies from @pasta@, as
-- @pasta_log_prefix@.
pastaLinePrefix :: ByteString
pastaLinePrefix = "pasta: "

-- | What the build log said of the builder's sandbox.  The lines the
-- helper writes before 'sandboxReadyLine' are not the build log's: upstream
-- logs them only at debug verbosity, which nova-nix does not have, and
-- keeps them for its error should its child end before the line.
-- @pasta@'s lines alone are logged once the sandbox is set up
-- ('pastaLine').
data SandboxSetup
  = -- | That it is set up: the log held 'sandboxReadyLine'.
    SandboxReady
  | -- | Nothing: the log ended first, after the lines given, oldest first.
    SetupUnfinished ![ByteString]
  deriving (Eq, Show)

-- | Upstream's error for a builder's process that ends before it says its
-- sandbox is set up, with no failed step reported, given the derivation as
-- the error names it, how the process ended in upstream's words, or
-- nothing where it exited with 0, and the lines it wrote before.
-- Upstream's read of the next line fails at the end of the log, under the
-- context the rest gives, which is here on one line with it, as
-- 'setupContext' is with its error.
setupEndedMessage :: Text -> Maybe Text -> [ByteString] -> Text
setupEndedMessage drv ended written =
  "while waiting for the build environment for '"
    <> drv
    <> "' to initialize ("
    <> fromMaybe "no status" ended
    <> ", "
    <> previousMessages written
    <> "): unexpected EOF reading a line"

-- | Upstream's words for a write of its ready line that fails, to which
-- the @errno@ is added.
readyWriteFailure :: Text
readyWriteFailure = "write of 2 bytes"

-- | The system's text for an @errno@, as an error that names one gives it.
errnoDescription :: Int -> Text
errnoDescription number = T.pack (ioe_description (errnoToIOError "" (Errno (fromIntegral number)) Nothing Nothing))

-- | @": "@ and the system's text for an @errno@, as upstream's @SysError@
-- appends it, or nothing for none.
errnoSuffix :: Int -> Text
errnoSuffix 0 = ""
errnoSuffix number = ": " <> errnoDescription number
