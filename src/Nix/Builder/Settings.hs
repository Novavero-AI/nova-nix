-- | The build configuration a store's settings give: the caches its
-- substituters and trusted keys name, what a failed substitute leads to,
-- whether a derivation's @allowSubstitutes@ is heeded, how many times a
-- download is tried, the cores a builder is told of, how builds are
-- sandboxed, whom they run as, the systems they run for, the keys their
-- outputs are signed with, what a failed build keeps and how many lines of
-- its log its report shows, each with upstream's default where no setting
-- gives it.
--
-- The defaults that take the machine to find ('machineDefaults') are
-- found once, and what settings give is then pure
-- ('settingsBuildConfig'), so a daemon gives each operation the
-- configuration its connection's settings give without looking again.
-- The command line applies its flags to the settings first, as
-- upstream's flags set settings.
module Nix.Builder.Settings
  ( MachineDefaults (..),
    machineDefaults,
    settingsBuildConfig,
    configToCaches,
    settingsFallback,
    settingsSubstitutes,
    settingsFetchRetry,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (IOException)
import qualified Control.Exception
import Control.Monad (filterM)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word32)
import Nix.Builder (BuildConfig (..), defaultBuildConfig)
import Nix.Builder.BuildDir (FailedBuilds (..))
import Nix.Builder.BuildUser (BuildUsers (NoBuildUsers), ProcessPrivilege (..), buildUsersFor, buildUsersSupported, defaultBuildUsersGroup, processPrivilege, userPoolDir)
import qualified Nix.Builder.Cores as Cores
import Nix.Builder.Protection (NewPrivileges (..), SyscallFilter (..))
import Nix.Builder.Sandbox (DropGroups (..), SandboxConfig (..), SandboxFallback (..), SandboxMode (..), ViolationLog (..), darwinImpureHostPrefixes, darwinSandboxPaths, parseSandboxPaths)
import Nix.Builder.Sandbox.Spawn (bytesFilePath, filePathBytes)
import Nix.Config (DefaultUse (..), NixConfig (..), StringSetValue (..))
import Nix.Derivation (Platform, currentPlatform, extraPlatforms, platformToText, textToPlatform)
import Nix.Environment (EnvLookup (..), lookupEnvBytes)
import Nix.Http (FetchRetryPolicy (..), Jitter (..))
import Nix.Realise (Fallback (..), SubstitutesSetting (..))
import Nix.StateDir (readSystemStateDirectoryBytes)
import Nix.Store.Path (StoreDir)
import Nix.Substituter (CacheConfig (..), OpeningScope, RequireSigs (..))
import Paths_nova_nix (getBinDir)
import System.Directory (doesFileExist)
import System.Environment (getExecutablePath)
import System.FilePath (takeDirectory, (</>))
import qualified System.IO as IO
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
    -- | Upstream's default for @system-features@ at 2.36.0
    -- (@getDefaultSystemFeatures@ in globals.cc): always
    -- @nixos-test@, @benchmark@ and @big-parallel@; on Linux also
    -- @uid-range@, and @kvm@ where this machine has @\/dev\/kvm@
    -- readable and writable.  (Upstream's Darwin default adds
    -- @apple-virt@ where the hardware supports virtualization, which
    -- takes an IOReg query nova-nix does not yet make.)
    mdSystemFeatures :: !(Set Text),
    -- | The sandbox helper: beside the executable, as a release archive
    -- and a @cabal install@ put it, or in Cabal's install directory.
    mdSandboxHelper :: !(Maybe FilePath),
    -- | The @sandbox-paths@ a release archive's bundled shell gives: the
    -- shell as @\/bin\/sh@ on Linux, where the archive carries one.
    mdSandboxShell :: !(Set BS.ByteString),
    -- | Whether the process runs as root, which builds as
    -- @build-users-group@'s members and turns
    -- @require-drop-supplementary-groups@ on by default.
    mdPrivilege :: !ProcessPrivilege,
    -- | The user pool's directory ('userPoolDir'), in the system state
    -- directory, where this system has build users and so a pool;
    -- otherwise none.
    mdUserPool :: !(Maybe FilePath),
    -- | Upstream's @ssl-cert-file@ default: @NIX_SSL_CERT_FILE@, else
    -- @SSL_CERT_FILE@, when not empty, else the first of upstream's
    -- bundle paths that exists.
    mdCaFile :: !(Maybe BS.ByteString)
  }
  deriving (Eq, Show)

-- | Find the machine's defaults, its cgroup read through the reader
-- given, or why the system state directory the user pool is in cannot be
-- read.  Only a system with build users has a pool, so only there is the
-- state directory read.
machineDefaults :: Cores.ReadKernelFile IO -> IO (Either Text MachineDefaults)
machineDefaults readKernelFile = runExceptT $ do
  userPool <- userPoolDirectory
  liftIO $ do
    exeDir <- takeDirectory <$> getExecutablePath
    binDir <- getBinDir
    MachineDefaults
      <$> (Cores.defaultCores <$> cgroupLimit <*> Cores.hardwareConcurrency)
      <*> (Set.fromList . extraPlatforms currentPlatform <$> Cores.readMachine)
      <*> defaultSystemFeatures
      <*> (listToMaybe <$> filterM doesFileExist [exeDir </> sandboxHelperName, binDir </> sandboxHelperName])
      <*> bundledSandboxShell exeDir
      <*> processPrivilege
      <*> pure userPool
      <*> defaultSslCertFile
  where
    userPoolDirectory
      | buildUsersSupported = do
          stateDir <- ExceptT readSystemStateDirectoryBytes
          Just . userPoolDir <$> liftIO (bytesFilePath stateDir)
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
      bcFetchRetry = settingsFetchRetry config,
      bcCores = settingsCores defaults config,
      bcExtraPlatforms = settingsExtraPlatforms defaults config,
      bcSystemFeatures = settingsSystemFeatures defaults config,
      bcMaxJobs = ncMaxJobs config,
      bcSandbox = sandboxConfig defaults config,
      bcSyscallFilter = if ncFilterSyscalls config then SyscallsFiltered else SyscallsUnfiltered,
      bcNewPrivileges = if ncAllowNewPrivileges config then NewPrivilegesAllowed else NewPrivilegesRefused,
      bcBuildUsers = maybe NoBuildUsers (\pool -> buildUsersFor privilege pool (fromMaybe (defaultBuildUsersGroup privilege) (ncBuildUsersGroup config))) (mdUserPool defaults),
      bcSecretKeyFiles = ncSecretKeyFiles config,
      bcFailedBuilds = if ncKeepFailed config then KeepFailed else RemoveFailed,
      bcLogLines = ncLogLines config,
      bcExperimentalFeatures = ncExperimentalFeatures config,
      bcCacheOpenings = scope
    }
  where
    privilege = mdPrivilege defaults

-- | The systems besides its own whose builders the machine runs: the
-- machine's, which @extra-extra-platforms@ adds to and @extra-platforms@
-- replaces.  A system that is not UTF-8 is no derivation's.
settingsExtraPlatforms :: MachineDefaults -> NixConfig -> Set Platform
settingsExtraPlatforms defaults config =
  Set.fromList (mapMaybe platform (Set.toAscList (withDefault machines (ncExtraPlatforms config))))
  where
    machines = Set.map (TE.encodeUtf8 . platformToText) (mdExtraPlatforms defaults)
    platform = either (const Nothing) (Just . textToPlatform) . TE.decodeUtf8'

-- | The features this machine advertises to a derivation's
-- @requiredSystemFeatures@: the machine's defaults, which
-- @extra-system-features@ adds to and @system-features@ replaces, and
-- in both cases the configured value is merged with the default per
-- 'StringSetValue'.  A feature whose bytes are not UTF-8 is read as
-- Latin-1, so no feature is dropped for an unreadable byte.
settingsSystemFeatures :: MachineDefaults -> NixConfig -> Set Text
settingsSystemFeatures defaults config =
  Set.map (TE.decodeUtf8With lenientDecode) (withDefault machines (ncSystemFeatures config))
  where
    machines = Set.map TE.encodeUtf8 (mdSystemFeatures defaults)

-- | Upstream's default for @system-features@ at 2.36.0
-- (@getDefaultSystemFeatures@ in globals.cc): always @nixos-test@,
-- @benchmark@ and @big-parallel@; on Linux also @uid-range@, and
-- @kvm@ where @\/dev\/kvm@ is readable and writable; on Darwin
-- @apple-virt@ where the hardware supports virtualization (a Fork:
-- the IOReg query upstream makes is not yet ported).
defaultSystemFeatures :: IO (Set Text)
defaultSystemFeatures = do
  let always = ["nixos-test", "benchmark", "big-parallel"] :: [Text]
      linuxExtra = ["uid-range"] :: [Text]
  linuxPart <-
    if System.Info.os == "linux"
      then do
        kvm <- kvmAccessible
        pure (linuxExtra <> ["kvm" | kvm])
      else pure []
  pure (Set.fromList (always <> linuxPart))

-- | Whether @\/dev\/kvm@ opens for reading and writing, as upstream's
-- @access(\"/dev/kvm\", R_OK | W_OK)@ answers.  A path that opens is
-- closed at once; a path that does not open is @False@, whatever the
-- error.  Safe on hosts that have no @\/dev\/kvm@: the open fails and
-- the exception is caught.
kvmAccessible :: IO Bool
kvmAccessible = either (const False) (const True) <$> try opened
  where
    opened = IO.openFile "/dev/kvm" IO.ReadWriteMode >>= IO.hClose
    try :: IO a -> IO (Either IOException a)
    try = Control.Exception.try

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

-- | How each download and upload is tried: the attempts and the waits
-- before each retry the file transfer settings give, as upstream's one set
-- of them governs every transfer.
settingsFetchRetry :: NixConfig -> FetchRetryPolicy
settingsFetchRetry config =
  FetchRetryPolicy
    { frpAttempts = ncDownloadAttempts config,
      frpDelayMs = ncRetryDelayMs config,
      frpRateLimitedDelayMs = ncRateLimitedDelayMs config,
      frpMaxDelayMs = ncMaxRetryDelayMs config,
      frpJitter = if ncRetryJitter config then Jittered else Unjittered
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
-- where one is unset.  @sandbox@ is on by default on Linux alone.
-- @sandbox-paths@ keeps a release archive's bundled shell, and macOS's
-- system paths ('darwinSandboxPaths'), unless a plain assignment replaces
-- it, as upstream's default names the shell a package was built with and
-- those paths; @allowed-impure-host-deps@ keeps upstream's macOS prefixes
-- the same way.  @require-drop-supplementary-groups@ is on for root.
sandboxConfig :: MachineDefaults -> NixConfig -> SandboxConfig
sandboxConfig defaults config =
  SandboxConfig
    { scMode = fromMaybe platformSandboxMode (ncSandbox config),
      scFallback = if ncSandboxFallback config then FallBackUnsandboxed else RefuseUnsandboxed,
      scPaths = parseSandboxPaths (withDefault (Set.union (mdSandboxShell defaults) platformSandboxPaths) (ncSandboxPaths config)),
      scBuildDir = ncSandboxBuildDir config,
      scDevShmSize = ncSandboxDevShmSize config,
      scDropGroups = if fromMaybe (mdPrivilege defaults == RunsAsRoot) (ncRequireDropSupplementaryGroups config) then RequireDropGroups else TolerateKeptGroups,
      scAllowedImpureHostDeps = withDefault platformImpureHostPrefixes (ncAllowedImpureHostDeps config),
      scViolationLog = if ncDarwinLogSandboxViolations config then ViolationsLogged else ViolationsUnlogged,
      scCaFile = ncSslCertFile config <|> mdCaFile defaults,
      scHelper = mdSandboxHelper defaults
    }

-- | Upstream's default for @sandbox@ on this platform.
platformSandboxMode :: SandboxMode
platformSandboxMode
  | System.Info.os == "linux" = SandboxEnabled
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

-- | The sandbox helper's file name.
sandboxHelperName :: FilePath
sandboxHelperName = "nova-nix-sandbox"

-- | Where a release archive keeps the shell a sandboxed build sees as
-- @\/bin\/sh@, relative to the directory holding @bin@.
bundledShellSubpath :: FilePath
bundledShellSubpath = "libexec" </> "nova-nix" </> "sh"

-- | The @sandbox-paths@ default: a release archive's bundled shell as
-- @\/bin\/sh@ on Linux, where the archive carries one, and otherwise
-- nothing, upstream's default for a Nix built without a sandbox shell.
bundledSandboxShell :: FilePath -> IO (Set BS.ByteString)
bundledSandboxShell exeDir
  | System.Info.os /= "linux" = pure Set.empty
  | otherwise = do
      let shell = takeDirectory exeDir </> bundledShellSubpath
      present <- doesFileExist shell
      Set.fromList <$> traverse (fmap ("/bin/sh=" <>) . filePathBytes) [shell | present]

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
