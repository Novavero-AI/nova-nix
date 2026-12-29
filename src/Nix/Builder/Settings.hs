-- | The build configuration a store's settings give: the caches its
-- substituters and trusted keys name, what a failed substitute leads to,
-- whether a derivation's @allowSubstitutes@ is heeded, how many times a
-- download is tried, the cores a builder is told of, how builds are
-- sandboxed, whom they run as, the systems they run for, the keys their
-- outputs are signed with, what a failed build keeps and how many lines of
-- its log its report shows, whether the store optimises each path it adds,
-- and how long a builder may run and go silent, each with upstream's
-- default where no setting gives it.
--
-- The defaults that take the machine to find ('machineDefaults') are
-- found once, and what settings give is then pure
-- ('settingsBuildConfig'), so a daemon gives each operation the
-- configuration its connection's settings give without looking again.
-- The command line applies its flags to the settings first, as
-- upstream's flags set settings.
module Nix.Builder.Settings
  ( MachineDefaults (..),
    UserPool (..),
    machineDefaults,
    helperCandidates,
    helperBeside,
    bundledFolder,
    settingsBuildConfig,
    settingsBuildUsers,
    configToCaches,
    settingsFallback,
    settingsAutoOptimise,
    settingsSubstitutes,
    settingsTransferPolicy,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (filterM, mfilter)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import Nix.Builder (BuildConfig (..), defaultBuildConfig, tunDevicePath)
import Nix.Builder.BuildDir (FailedBuilds (..))
import Nix.Builder.BuildUser (BuildUsers (NoBuildUsers), ProcessPrivilege (..), buildUsersFor, buildUsersSupported, defaultBuildUsersGroup, processPrivilege, userPoolDir)
import qualified Nix.Builder.Cores as Cores
import Nix.Builder.Protection (NewPrivileges (..), SyscallFilter (..))
import Nix.Builder.Sandbox (DropGroups (..), SandboxConfig (..), SandboxFallback (..), SandboxMode (..), ViolationLog (..), darwinImpureHostPrefixes, darwinSandboxPaths, parseSandboxPaths)
import Nix.Builder.Sandbox.Spawn (bytesFilePath, filePathBytes)
import Nix.Builder.Timeout (BuildTimeouts (..))
import Nix.Config (DefaultUse (..), NixConfig (..), StringSetValue (..))
import Nix.Derivation (Platform, currentPlatform, extraPlatforms, platformToText, textToPlatform)
import Nix.Environment (EnvLookup (..), lookupEnvBytes)
import Nix.Http (Jitter (..), TransferPolicy (..))
import Nix.Http.Timeout (TransferTimeouts (..))
import Nix.Realise (Fallback (..), SubstitutesSetting (..))
import Nix.StateDir (readSystemStateDirectoryBytes)
import Nix.Store.DB (metaDirName)
import Nix.Store.Handle (AutoOptimise (..))
import Nix.Store.Path (StoreDir (..))
import Nix.Substituter (CacheConfig (..), OpeningScope, RequireSigs (..))
import Paths_nova_nix (getBinDir)
import System.Directory (doesFileExist, doesPathExist, exeExtension)
import System.Environment (getExecutablePath)
import System.FilePath (takeDirectory, (<.>), (</>))
import System.IO (IOMode (ReadWriteMode), withBinaryFile)
import System.IO.Error (catchIOError)
import qualified System.Info

-- ---------------------------------------------------------------------------
-- The configuration
-- ---------------------------------------------------------------------------

-- | The defaults a build's settings fall back on that only the machine
-- can tell.
data MachineDefaults = MachineDefaults
  { -- | Upstream's default for @cores@, which a @cores@ of 0 gives as
    -- well: the limit of the process's cgroup, which upstream reads on
    -- Linux alone, else the hardware thread count.
    mdCores :: !Word32,
    -- | Upstream's default for @extra-platforms@ ('extraPlatforms').
    mdExtraPlatforms :: !(Set Platform),
    -- | The sandbox helper: beside the executable, as a release archive
    -- and a @cabal install@ put it, or in Cabal's install directory, but
    -- for a process that can start a build as another account, which runs
    -- only the helper beside its own executable ('helperCandidates').
    mdSandboxHelper :: !(Maybe FilePath),
    -- | The @sandbox-paths@ a release archive's bundled shell gives: the
    -- shell as @\/bin\/sh@ on Linux, where the archive carries one.
    mdSandboxShell :: !(Set BS.ByteString),
    -- | The @pasta-path@ default: the @pasta@ a release archive carries,
    -- where this machine has the device it runs on ('bundledPasta').
    mdPasta :: !(Maybe BS.ByteString),
    -- | Whether the process can start a build as another account: root on
    -- Linux and macOS, a process that holds the two privileges that start
    -- a process as another account on Windows.  It builds as
    -- @build-users-group@'s members and, on POSIX, turns
    -- @require-drop-supplementary-groups@ on by default.
    mdPrivilege :: !ProcessPrivilege,
    -- | Where the user pool is, where this system has build users and so
    -- a pool; otherwise none.
    mdUserPool :: !(Maybe UserPool),
    -- | Upstream's @ssl-cert-file@ default: @NIX_SSL_CERT_FILE@, else
    -- @SSL_CERT_FILE@, when not empty, else the first of upstream's
    -- bundle paths that exists.
    mdCaFile :: !(Maybe BS.ByteString)
  }
  deriving (Eq, Show)

-- | Where the user pool of build users is.
data UserPool
  = -- | In the system state directory ("Nix.StateDir"), which upstream's
    -- daemon shares: this directory, @userpool@ in it ('userPoolDir').
    InSystemState !FilePath
  | -- | In the state directory of the store whose builds take from it,
    -- which only a store's directory gives, where the build slots'
    -- password file is: Windows, whose pool no other program shares.
    InStoreState
  deriving (Eq, Show)

-- | Find the machine's defaults, its cgroup read through the reader
-- given, or why the system state directory the user pool is in cannot be
-- read.  Only a system with build users has a pool, and only one whose
-- pool is in the system state directory reads it.
machineDefaults :: Cores.ReadKernelFile IO -> IO (Either Text MachineDefaults)
machineDefaults readKernelFile = runExceptT $ do
  userPool <- userPoolDirectory
  liftIO $ do
    privilege <- processPrivilege
    exeDir <- takeDirectory <$> getExecutablePath
    binDir <- getBinDir
    MachineDefaults
      <$> (Cores.defaultCores <$> cgroupLimit <*> Cores.hardwareConcurrency)
      <*> (Set.fromList . extraPlatforms currentPlatform <$> Cores.readMachine)
      <*> (listToMaybe <$> filterM doesFileExist (helperCandidates privilege exeDir binDir))
      <*> bundledSandboxShell exeDir
      <*> bundledPasta exeDir
      <*> pure privilege
      <*> pure userPool
      <*> defaultSslCertFile
  where
    userPoolDirectory
      | System.Info.os == "mingw32" = pure (Just InStoreState)
      | buildUsersSupported = do
          stateDir <- ExceptT readSystemStateDirectoryBytes
          Just . InSystemState . userPoolDir <$> liftIO (bytesFilePath stateDir)
      | otherwise = pure Nothing
    cgroupLimit
      | System.Info.os == "linux" = Cores.cgroupCoreLimit readKernelFile
      | otherwise = pure Nothing

-- | The build configuration settings give a store's builds on a machine,
-- their runs opening the caches they ask in the given scope
-- ('OpeningScope').  Nothing here chooses the scope, so each caller must:
-- a command or a daemon connection that makes many runs gives every run
-- the one @OpeningsShared@ cell they share, and a caller that makes a
-- single run, a test among them, gives @OpeningsPerRun@.
settingsBuildConfig :: MachineDefaults -> OpeningScope -> NixConfig -> StoreDir -> BuildConfig
settingsBuildConfig defaults scope config storeDir =
  (defaultBuildConfig storeDir)
    { bcCaches = configToCaches config,
      bcFallback = settingsFallback config,
      bcSubstitutes = settingsSubstitutes config,
      bcSubstitutionJobs = ncMaxSubstitutionJobs config,
      bcTransferPolicy = settingsTransferPolicy config,
      bcCores = settingsCores defaults config,
      bcExtraPlatforms = settingsExtraPlatforms defaults config,
      bcSandbox = sandboxConfig defaults config,
      bcSyscallFilter = if ncFilterSyscalls config then SyscallsFiltered else SyscallsUnfiltered,
      bcNewPrivileges = if ncAllowNewPrivileges config then NewPrivilegesAllowed else NewPrivilegesRefused,
      bcBuildUsers = settingsBuildUsers defaults config storeDir,
      bcSecretKeyFiles = ncSecretKeyFiles config,
      bcFailedBuilds = if ncKeepFailed config then KeepFailed else RemoveFailed,
      bcAutoOptimise = settingsAutoOptimise config,
      bcLogLines = ncLogLines config,
      bcTimeouts = BuildTimeouts (ncBuildTimeout config) (ncMaxSilentTime config),
      bcExperimentalFeatures = ncExperimentalFeatures config,
      bcCacheOpenings = scope
    }

-- | Whom the builds of a store run as on a machine, as settings give it:
-- the members of the build users' group that the pool, where the machine
-- has one, holds the locks of.
settingsBuildUsers :: MachineDefaults -> NixConfig -> StoreDir -> BuildUsers
settingsBuildUsers defaults config storeDir =
  maybe NoBuildUsers (\pool -> buildUsersFor privilege (poolDirectory pool) (fromMaybe (defaultBuildUsersGroup privilege) (ncBuildUsersGroup config))) (mdUserPool defaults)
  where
    privilege = mdPrivilege defaults
    poolDirectory pool = case pool of
      InSystemState directory -> directory
      InStoreState -> userPoolDir (unStoreDir storeDir </> metaDirName)

-- | The systems besides its own whose builders the machine runs: the
-- machine's, which @extra-extra-platforms@ adds to and @extra-platforms@
-- replaces.  A system that is not UTF-8 is no derivation's.
settingsExtraPlatforms :: MachineDefaults -> NixConfig -> Set Platform
settingsExtraPlatforms defaults config =
  Set.fromList (mapMaybe platform (Set.toAscList (withDefault machines (ncExtraPlatforms config))))
  where
    machines = Set.map (TE.encodeUtf8 . platformToText) (mdExtraPlatforms defaults)
    platform = either (const Nothing) (Just . textToPlatform) . TE.decodeUtf8'

-- | The strings of a set setting, its default among them unless a plain
-- assignment replaced it.
withDefault :: Set BS.ByteString -> StringSetValue -> Set BS.ByteString
withDefault fallback setting = case ssvDefault setting of
  KeepsDefault -> Set.union fallback (ssvStrings setting)
  ReplacesDefault -> ssvStrings setting

-- | The cores a builder is told of: the configured @cores@, or the
-- machine's default where it is 0 or nothing sets it, as upstream's
-- builder reads a 0 when it builds.
settingsCores :: MachineDefaults -> NixConfig -> Word32
settingsCores defaults config
  | Just count <- ncCores config, count > 0 = count
  | otherwise = mdCores defaults

-- | What a failed substitute leads to: a build from source under
-- @fallback@.
settingsFallback :: NixConfig -> Fallback
settingsFallback config
  | ncFallback config = BuildFromSource
  | otherwise = NoFallback

-- | Whether the store optimises each path it adds: under
-- @auto-optimise-store@.
settingsAutoOptimise :: NixConfig -> AutoOptimise
settingsAutoOptimise config
  | ncAutoOptimiseStore config = OptimisesAdded
  | otherwise = LeavesAdded

-- | Whether a derivation's outputs may be substituted: none under
-- @substitute = false@, whatever @always-allow-substitutes@ says, as
-- upstream asks @substitute@ first; otherwise as the derivation's
-- @allowSubstitutes@ attribute says, unless @always-allow-substitutes@
-- allows every derivation.
settingsSubstitutes :: NixConfig -> SubstitutesSetting
settingsSubstitutes config
  | not (ncSubstitute config) = NoSubstitutes
  | ncAlwaysAllowSubstitutes config = AlwaysAllowSubstitutes
  | otherwise = HeedAllowSubstitutes

-- | How each download and upload is tried: the attempts, the waits
-- before each retry and the timeouts the file transfer settings give, as
-- upstream's one set of them governs every transfer.
settingsTransferPolicy :: NixConfig -> TransferPolicy
settingsTransferPolicy config =
  TransferPolicy
    { tpAttempts = ncDownloadAttempts config,
      tpDelayMs = ncRetryDelayMs config,
      tpRateLimitedDelayMs = ncRateLimitedDelayMs config,
      tpMaxDelayMs = ncMaxRetryDelayMs config,
      tpJitter = if ncRetryJitter config then Jittered else Unjittered,
      tpTimeouts = TransferTimeouts (ncConnectTimeout config) (ncStalledDownloadTimeout config)
    }

-- ---------------------------------------------------------------------------
-- Caches
-- ---------------------------------------------------------------------------

-- | The caches the settings name.  One t'CacheConfig' per substituter,
-- by its URL as configured, each carrying the whole trusted-key set, the
-- secret key files whose public keys are trusted too, and
-- @require-sigs@: upstream's keys are not bound to a substituter, so a
-- narinfo from any cache is accepted by any trusted key.  A substituter
-- with no trusted key anywhere is not refused here (it accepts nothing at
-- the signature gate), as upstream's @substituters@ and
-- @trusted-public-keys@ are independent.
--
-- Under @substitute = false@ there is none, as upstream's worker gives a
-- substitution no substituter then; a derivation's outputs start no
-- substitution at all ('settingsSubstitutes').
--
-- A substituter listed again is dropped and the first listing keeps its
-- place, as upstream drops one it already has before it opens them, so a
-- cache is not asked a second time for a path it failed to deliver.  Two
-- listings are one when they are spelled alike.  Upstream compares them
-- once parsed, so spellings that differ only in percent-escapes, the
-- order of a query's parameters, a fragment or a port's leading zeros are
-- one substituter there and two here; one with a trailing slash and one
-- without are two in both.
configToCaches :: NixConfig -> [CacheConfig]
configToCaches config
  | not (ncSubstitute config) = []
  | otherwise =
      [ CacheConfig
          { ccUrl = url,
            ccPublicKeys = ncTrustedPublicKeys config,
            ccSecretKeyFiles = ncSecretKeyFiles config,
            ccRequireSigs = if ncRequireSigs config then RequireSigs else AcceptUnsigned
          }
      | url <- nubOrd (ncSubstituters config)
      ]

-- ---------------------------------------------------------------------------
-- The sandbox
-- ---------------------------------------------------------------------------

-- | How builds are sandboxed: the settings, with upstream's defaults
-- where one is unset.  @sandbox@ is on by default on Linux, and on Windows
-- for a process that can start a build as another account
-- ('platformSandboxMode').
-- @sandbox-paths@ keeps a release archive's bundled shell, and macOS's
-- system paths ('darwinSandboxPaths'), unless a plain assignment replaces
-- it, as upstream's default names the shell a package was built with and
-- those paths; @allowed-impure-host-deps@ keeps upstream's macOS prefixes
-- the same way.  @require-drop-supplementary-groups@ is on for root.
-- @pasta-path@ is the bundled @pasta@ unless it is set, and names no
-- program when it is set empty.
sandboxConfig :: MachineDefaults -> NixConfig -> SandboxConfig
sandboxConfig defaults config =
  SandboxConfig
    { scMode = fromMaybe (platformSandboxMode (mdPrivilege defaults)) (ncSandbox config),
      scFallback = if ncSandboxFallback config then FallBackUnsandboxed else RefuseUnsandboxed,
      scPaths = parseSandboxPaths (withDefault (Set.union (mdSandboxShell defaults) platformSandboxPaths) (ncSandboxPaths config)),
      scBuildDir = ncSandboxBuildDir config,
      scDevShmSize = ncSandboxDevShmSize config,
      scDropGroups = if fromMaybe (mdPrivilege defaults == RunsAsRoot) (ncRequireDropSupplementaryGroups config) then RequireDropGroups else TolerateKeptGroups,
      scAllowedImpureHostDeps = withDefault platformImpureHostPrefixes (ncAllowedImpureHostDeps config),
      scViolationLog = if ncDarwinLogSandboxViolations config then ViolationsLogged else ViolationsUnlogged,
      scCaFile = ncSslCertFile config <|> mdCaFile defaults,
      scPastaPath = mfilter (not . BS.null) (ncPastaPath config <|> mdPasta defaults),
      scHelper = mdSandboxHelper defaults
    }

-- | The default for @sandbox@ on this platform, given what the process may
-- do about the accounts builds run as: upstream's, on Linux, where every
-- process has the sandbox, and on Windows for a process that can start a
-- build as another account, whose builds run as build slots in a container
-- ("Nix.Builder.Sandbox"), as upstream's Linux root's run as build users
-- in namespaces.  Any other Windows process has no sandbox to give, so the
-- setting is off for it, as it is on macOS, where upstream turns it off.
platformSandboxMode :: ProcessPrivilege -> SandboxMode
platformSandboxMode privilege
  | System.Info.os == "linux" = SandboxEnabled
  | System.Info.os == "mingw32", privilege == CanStartAsAccount = SandboxEnabled
  | otherwise = SandboxDisabled

-- | The @sandbox-paths@ default beside a sandbox shell: on macOS the
-- system paths a build reads ('darwinSandboxPaths'), and elsewhere
-- nothing.
platformSandboxPaths :: Set BS.ByteString
platformSandboxPaths
  | System.Info.os == "darwin" = darwinSandboxPaths
  | otherwise = Set.empty

-- | Upstream's @allowed-impure-host-deps@ default: on macOS, the prefixes
-- a derivation's @__impureHostDeps@ may name a path beneath
-- ('darwinImpureHostPrefixes'), and elsewhere none.
platformImpureHostPrefixes :: Set BS.ByteString
platformImpureHostPrefixes
  | System.Info.os == "darwin" = darwinImpureHostPrefixes
  | otherwise = Set.empty

-- | The sandbox helper's file name, with the executable extension the
-- platform gives a program (@.exe@ on Windows).
sandboxHelperName :: FilePath
sandboxHelperName = "nova-nix-sandbox" <.> exeExtension

-- | Where the sandbox helper may be, in the order a process looks, given
-- what it may do ('ProcessPrivilege'), the directory of its own
-- executable and Cabal's install directory.  A process that can start a
-- build as another account runs only the helper beside its own
-- executable, and not one in Cabal's install directory, since it runs the
-- helper with the privileges that start a process as a build account;
-- @Nix.Builder.trustedAvailability@ checks that helper, and each
-- directory on its path, before it is run.  Any other process looks in
-- Cabal's directory after its own.
helperCandidates :: ProcessPrivilege -> FilePath -> FilePath -> [FilePath]
helperCandidates privilege exeDir binDir = case privilege of
  CanStartAsAccount -> [beside]
  RunsAsRoot -> [beside, installed]
  HoldsOneStartPrivilege -> [beside, installed]
  RunsUnprivileged -> [beside, installed]
  where
    beside = helperBeside exeDir
    installed = binDir </> sandboxHelperName

-- | The sandbox helper beside an executable, given the directory it is in:
-- the only place a process that can start a build as another account runs
-- it from ('helperCandidates'), so the place an install that gives the
-- service that ability checks.
helperBeside :: FilePath -> FilePath
helperBeside exeDir = exeDir </> sandboxHelperName

-- | The folder a release archive for Linux carries its programs in, given the
-- directory of nova-nix's own executable: @libexec\/nova-nix@ beside the
-- directory holding the executable.
bundledFolder :: FilePath -> FilePath
bundledFolder exeDir = takeDirectory exeDir </> "libexec" </> "nova-nix"

-- | A program a release archive for Linux carries for its sandbox, given
-- the directory of nova-nix's own executable and the program's name: in
-- 'bundledFolder'.
-- 'Nothing' where the archive carries none, and on any other system.
bundledProgram :: FilePath -> FilePath -> IO (Maybe BS.ByteString)
bundledProgram exeDir name
  | System.Info.os /= "linux" = pure Nothing
  | otherwise = do
      let program = bundledFolder exeDir </> name
      present <- doesFileExist program
      traverse filePathBytes (if present then Just program else Nothing)

-- | The @sandbox-paths@ default: a release archive's bundled shell as
-- @\/bin\/sh@ on Linux, where the archive carries one, and otherwise
-- nothing, upstream's default for a Nix built without a sandbox shell.
bundledSandboxShell :: FilePath -> IO (Set BS.ByteString)
bundledSandboxShell exeDir = maybe Set.empty (Set.singleton . ("/bin/sh=" <>)) <$> bundledProgram exeDir "sh"

-- | The @pasta-path@ default: a release archive's bundled @pasta@, where
-- the TUN device a build's network runs through opens.  A machine without
-- the device, as many containers are, or whose kernel has no driver for it,
-- keeps the host's network for a fixed-output build, which would otherwise
-- have none.  A path that is not there is not opened, since that would make
-- a file at it.
bundledPasta :: FilePath -> IO (Maybe BS.ByteString)
bundledPasta exeDir = bundledProgram exeDir "pasta" >>= maybe (pure Nothing) whereTunOpens
  where
    whereTunOpens program = do
      there <- doesPathExist tunDevicePath
      if there
        then (Just program <$ withBinaryFile tunDevicePath ReadWriteMode (const (pure ()))) `catchIOError` const (pure Nothing)
        else pure Nothing

-- | Upstream's @ssl-cert-file@ default: @NIX_SSL_CERT_FILE@ when it is
-- set, else @SSL_CERT_FILE@, when the value is not empty; else the first
-- of upstream's bundle paths that exists.
defaultSslCertFile :: IO (Maybe BS.ByteString)
defaultSslCertFile = do
  nixVariable <- lookupEnvBytes "NIX_SSL_CERT_FILE"
  plainVariable <- lookupEnvBytes "SSL_CERT_FILE"
  case (variableValue nixVariable, variableValue plainVariable) of
    (Just named, _) | not (BS.null named) -> pure (Just named)
    (Just _, _) -> firstBundle
    (Nothing, Just named) | not (BS.null named) -> pure (Just named)
    _ -> firstBundle
  where
    variableValue found = case found of
      EnvValue value -> Just value
      _ -> Nothing
    firstBundle = do
      present <- filterM doesFileExist sslCertFileDefaults
      traverse filePathBytes (listToMaybe present)

-- | Upstream's bundle paths, in the order it tries them.
sslCertFileDefaults :: [FilePath]
sslCertFileDefaults = ["/etc/ssl/certs/ca-certificates.crt", "/nix/var/nix/profiles/default/etc/ssl/certs/ca-bundle.crt"]
