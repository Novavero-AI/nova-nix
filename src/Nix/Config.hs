{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | Nix configuration: the @nix.conf@ / @NIX_CONFIG@ settings that decide
-- which binary caches a machine substitutes from, which public keys it
-- trusts, whether a failed substitute builds from source (@fallback@),
-- whether a derivation may forbid substitutes
-- (@always-allow-substitutes@), how many cores a builder is told it may
-- use (@cores@), how deep function calls may nest, how far an evaluation
-- may reach (@restrict-eval@, @pure-eval@, @allowed-uris@), where
-- @\<name\>@ is looked up (@nix-path@), the tokens a private repository is
-- fetched with (@access-tokens@), whether @builtins.traceVerbose@
-- traces (@trace-verbose@), whether a path
-- reader may build what its argument's context names
-- (@allow-import-from-derivation@, @trace-import-from-derivation@),
-- whether a dirty Git work tree is fetched, and warned of (@allow-dirty@,
-- @warn-dirty@), whether a forge's archive of a commit is trusted to be
-- that commit's (@trust-tarballs-from-git-forges@), how
-- builds are sandboxed (@sandbox@ and the settings beside it, macOS's
-- @allowed-impure-host-deps@ and @darwin-log-sandbox-violations@ among
-- them), which systems' builders the machine runs (@extra-platforms@),
-- whom builds run as when nova-nix runs as root
-- (@build-users-group@), what a build that fails leaves (@keep-failed@),
-- whether the store hard-links the files of each path it adds to the
-- identical files it holds (@auto-optimise-store@),
-- where the link to the default profile is
-- (@use-xdg-base-directories@), the prompt of a @develop@ shell
-- (@bash-prompt@ and its prefix and suffix), which experimental features
-- are on (@experimental-features@), who may connect to the daemon and
-- what it lets them do (@trusted-users@, @allowed-users@,
-- @build-users-group@, @trusted-substituters@), how many paths are
-- substituted at once (@max-substitution-jobs@, also named
-- @substitution-max-jobs@), how many times a
-- download or upload is tried (@filetransfer-retry-attempts@, also
-- named @download-attempts@), how long it waits before each retry
-- (@filetransfer-retry-delay@ and the settings beside it), how long it
-- waits for its connection and how long it may stall
-- (@connect-timeout@, @stalled-download-timeout@), how long a
-- fetch's download is kept for the fetch before the server is asked about
-- it (@tarball-ttl@), how many lines of a failed build's log its report
-- shows (@log-lines@), how long a builder may run and go silent
-- (@timeout@, @max-silent-time@), and which store a command uses
-- (@store@).
--
-- == The format
--
-- One @name = value@ assignment per line.  A @#@ truncates the rest of the
-- line (a comment).  A list value is whitespace separated.  An @include@
-- or @!include@ line splices another file in at that position: the path
-- is resolved against the directory of the file being parsed, and the two
-- forms differ only in that @!include@ goes on without a file that cannot
-- be read.  These are the rules upstream's @parseConfigFiles@ applies
-- (@config.cc@ at 2.24.9: comment truncation, no line continuation,
-- whitespace tokenizing, inline include expansion), matched here.  A
-- Boolean value is one of @true@, @yes@, @1@, @false@, @no@, @0@
-- (upstream's @BaseSetting\<bool\>::parse@), and any other spelling is
-- an error.  An integer value is upstream's too ('parseUnsignedSetting'):
-- decimal digits, an optional leading @+@, and an optional binary unit
-- suffix (@K@, @M@, @G@, @T@); a number of seconds, which upstream holds
-- in a @time_t@, may have a @-@ ('parseSecondsSetting').
--
-- == Bytes
--
-- A source is bytes until a setting takes a value from it, as upstream's
-- @std::string@ is.  A line splits into tokens on upstream's separators
-- alone (space, tab, CR, LF), not on every Unicode space; a comment, and
-- the value of a setting this layer does not model, are never decoded;
-- and an include target reaches the open as the bytes the line holds
-- ("Nix.HostPath"), so a target with no UTF-8 reading names the file it
-- names on disk.  A Boolean or integer setting compares the value's bytes
-- with what it accepts, so a byte with no UTF-8 reading there is
-- upstream's own invalid-value error.  A list setting's tokens are
-- decoded strictly where upstream keeps them as bytes, because everything
-- downstream holds them as text (a substituter's URL, a key matched
-- against a narinfo's signatures, a URI prefix matched against the
-- evaluator's URIs).  A token that is not UTF-8 is refused rather than
-- spelled with U+FFFD, which would name a different cache, key or URI.
-- The daemon's lists of users stay bytes, as upstream keeps them, since
-- they are matched against the names the system gives in bytes.
--
-- == Where the files are
--
-- Upstream's @loadConfFile@ (@globals.cc@) reads, weakest first: the system
-- file @$NIX_CONF_DIR\/nix.conf@, by default under the platform's
-- machine-wide config directory (@\/etc\/nix@ where upstream runs), the
-- directory having to be absolute and being collapsed lexically as the
-- @Settings@ constructor runs it through @canonPath@; the user files,
-- which are @$NIX_USER_CONF_FILES@ when that is set and otherwise
-- @nix\/nix.conf@ under the XDG config home and then under each
-- @XDG_CONFIG_DIRS@ entry, applied back to front so the first listed wins;
-- then @NIX_CONFIG@.  'configFilePaths' computes that order from the
-- environment and the platform's directories, which the caller looks up
-- (the defaults that differ by platform, the cache and its key and the
-- trusted users, are the ones 'defaultNixConfigFor' takes a 'Host' for),
-- and 'loadConfig' reads and folds it.
--
-- == Precedence
--
-- Sources are folded weakest first, so a later source overrides an earlier
-- one.  A plain assignment REPLACES the accumulated value; an @extra-@
-- prefixed assignment APPENDS to a list or a set.  An @extra-@ on a Boolean or a
-- scalar names no setting (upstream appends only to an appendable
-- setting, so @extra-max-call-depth@ is an unknown name) and is ignored
-- like any unknown name.  'loadConfig' folds over the built-in default
-- ('defaultNixConfig') the files, in the order the caller lists them, then
-- @NIX_CONFIG@, which overrides every file, as upstream Nix orders them.
-- The command line is not a source here: the CLI applies its flags over
-- the resolved settings.  Nor is @NIX_PATH@, which replaces whatever the
-- sources gave @nix-path@ ("Nix.SearchPath").
--
-- == Settings a source set
--
-- A client of a daemon sends the daemon the store settings a source set
-- and none it left at their defaults.  Only the settings this module
-- reads can be sent: a store setting it does not read (@builders@ and
-- @http-connections@, for example) is not sent whatever a source says.
-- The fold records which settings an assignment named
-- ('assignedSettings', through 'loadConfigAssigned'), each by its own
-- name whatever alias or @extra-@ spelling set it; 'storeSettingOverrides'
-- writes those that belong to the store as @nix.conf@ spells them, each
-- with the value the fold gave it, a default that an @extra-@ assignment
-- added to included.  A command-line flag that sets a store setting is
-- recorded as the assignment it stands for, each record joined to the
-- sources' ('Semigroup').
--
-- == Security
--
-- @trusted-public-keys@ decides which signatures a substituted path is
-- accepted under.  The precedence is therefore load bearing: a source that
-- REPLACES the trusted set where it should APPEND, or an @extra-@ that is
-- mishandled, silently widens what the machine trusts.  The fold here is
-- pure and total so the whole rule set can be tested directly, and the
-- include expander is written over a file-reading effect
-- ('ReadConfigFile') for the same reason.
--
-- One deliberate divergence: upstream silently drops an @include@ whose
-- file exists but cannot be read (its own TODO questions that).  Here a
-- required include that cannot be read is an error, because the only
-- thing @include@ promises over @!include@ is to fail when the file is
-- unusable, and an include is where a site narrows the substituter or
-- trusted-key set; dropping it leaves the wider set in force.  The reader
-- therefore reports which of the two happened ('ConfigReadFailure'), so a
-- missing include is reported in upstream's words and an unreadable one
-- in its own.
module Nix.Config
  ( -- * Resolved settings
    NixConfig (..),
    defaultNixConfig,
    defaultNixConfigFor,
    StringSetValue (..),
    DefaultUse (..),
    dirtyTrees,

    -- * Where the files are
    ConfigLocations (..),
    configFilePaths,
    systemConfigFile,
    flakeRegistryPaths,
    nixConfFileName,
    nixConfDirName,

    -- * Sources and includes
    ConfigSource (..),
    nixConfigSourceName,
    ConfigReadFailure (..),
    ReadConfigFile,
    loadConfig,
    loadConfigAssigned,
    loadConfigAssignedWith,
    expandConfigSource,

    -- * The system file as the daemon service reads it
    CheckedFile (..),
    CheckedSources (..),
    CheckedReaders (..),
    checkedSystemSources,

    -- * Settings a source set
    AssignedSettings (..),
    assignedSettings,
    isAssigned,
    allowImportFromDerivationKey,
    storeSettingOverrides,

    -- * Parsing and folding
    ConfigLine (..),
    IncludeMode (..),
    ConfigAssignment (..),
    parseConfigLines,
    collapsedAbsolutePath,
    parseUnsignedSetting,
    parseSecondsSetting,
    parseSecondsFlag,
    applyAssignment,
    applyWithWarnings,
    resolveConfig,
    resolveConfigWarnings,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (mfilter, when, zipWithM)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError)
import Control.Monad.State.Strict (StateT, execStateT, get, put)
import Control.Monad.Trans (lift)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord, toUpper)
import Data.Either (rights)
import Data.Int (Int64)
import Data.List (dropWhileEnd, intercalate, partition)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word64)
import Foreign.C.Types (CULong)
import Nix.Builder.Log (defaultLogLines)
import Nix.Builder.Sandbox (SandboxMode, parseSandboxMode, renderSandboxMode)
import Nix.Eval.CallDepth (defaultMaxCallDepth)
import Nix.Eval.Policy (DirtyTrees (..))
import Nix.ExperimentalFeature (FeatureSet, addFeatures, featureEnabled, featureName, featureSetWarnings, flakesFeature, noFeatures, parseFeatures, replaceFeatures)
import Nix.Fetch.AccessToken (AccessTokens, parseAccessTokens)
import Nix.Fetch.Cache (defaultTarballTtl)
import Nix.Host (Host (..), currentHost)
import Nix.HostPath (asciiPath, hostPathFromBytes, hostPathText)
import Nix.Http (defaultDownloadAttempts, defaultMaxRetryDelayMs, defaultRateLimitedDelayMs, defaultRetryDelayMs)
import Nix.Http.Timeout (defaultConnectTimeout, defaultStalledDownloadTimeout)
import Nix.Tokens (tokens)
import qualified System.Info
import System.OsPath (OsChar, OsPath, OsString, (</>))
import qualified System.OsPath as OP

-- ---------------------------------------------------------------------------
-- Settings
-- ---------------------------------------------------------------------------

-- | The subset of Nix settings that this layer resolves.  The lists are
-- ordered (upstream's @substituters@, @trusted-public-keys@ and
-- @allowed-uris@ are each a @Strings@); order is preserved on write, though
-- it does not affect key acceptance (any trusted key is enough) or URI
-- admission (any prefix is enough).
data NixConfig = NixConfig
  { ncSubstituters :: ![Text],
    ncTrustedPublicKeys :: ![Text],
    -- | Upstream's @secret-key-files@: files of secret keys, as bytes,
    -- whose keys sign each output a build registers and each path a check
    -- finds the same that is not ultimately trusted already, and whose
    -- public halves are trusted beside @trusted-public-keys@.
    ncSecretKeyFiles :: ![ByteString],
    -- | Upstream's @require-sigs@: a path copied into the store that is
    -- not content-addressed must be signed by a trusted key.
    ncRequireSigs :: !Bool,
    -- | Upstream @fallback@: build from source when a substitute fails.
    ncFallback :: !Bool,
    -- | Upstream's @substitute@: whether anything is substituted.  When it
    -- is false every missing path is built, as upstream's worker then
    -- has no substituter.
    ncSubstitute :: !Bool,
    -- | Upstream @always-allow-substitutes@: substitute a derivation
    -- whatever its @allowSubstitutes@ attribute says.
    ncAlwaysAllowSubstitutes :: !Bool,
    -- | Upstream's @cores@, what a builder's @NIX_BUILD_CORES@ says, when
    -- a source sets it.  Its default, which a 0 gives as well, is the
    -- machine's ("Nix.Builder.Cores"), which only IO can find, so unset
    -- is 'Nothing' rather than a number.
    ncCores :: !(Maybe Word32),
    -- | Upstream's @max-call-depth@: how many frames of call depth, calls
    -- and the steps of a walk over a value ("Nix.Eval.CallDepth"), may be
    -- active around a new one before evaluation refuses it.
    ncMaxCallDepth :: !Word32,
    -- | URI prefixes a fetch may reach under @restrict-eval@.
    ncAllowedUris :: ![Text],
    -- | Upstream's @nix-path@: the entries of the lookup path a source
    -- gave, each a whitespace-separated token and kept as bytes, as the
    -- search path's entries are.  @NIX_PATH@ and the command line apply
    -- over it ("Nix.SearchPath").
    ncNixPath :: ![ByteString],
    -- | Upstream's @access-tokens@: the tokens GitHub, GitLab and SourceHut
    -- are asked for a repository with.
    ncAccessTokens :: !AccessTokens,
    -- | Upstream @restrict-eval@.
    ncRestrictEval :: !Bool,
    -- | Upstream @pure-eval@.
    ncPureEval :: !Bool,
    -- | Upstream @trace-verbose@.
    ncTraceVerbose :: !Bool,
    -- | Upstream @allow-import-from-derivation@.
    ncAllowImportFromDerivation :: !Bool,
    -- | Upstream @trace-import-from-derivation@.
    ncTraceImportFromDerivation :: !Bool,
    -- | Upstream @allow-dirty@.
    ncAllowDirty :: !Bool,
    -- | Upstream @warn-dirty@.
    ncWarnDirty :: !Bool,
    -- | Upstream @allow-dirty-locks@: whether a lock file may hold an input
    -- that a NAR hash checks but that is not locked, as a dirty work tree is.
    ncAllowDirtyLocks :: !Bool,
    -- | Upstream @commit-lock-file-summary@: the summary of the commit of a
    -- lock file, empty for one that says what was done.
    ncCommitLockFileSummary :: !ByteString,
    -- | Upstream @trust-tarballs-from-git-forges@.
    ncTrustTarballsFromGitForges :: !Bool,
    -- | Upstream's @sandbox@, when a source sets it.  Its default is
    -- @true@ on Linux and @false@ elsewhere, the caller's to apply.
    ncSandbox :: !(Maybe SandboxMode),
    -- | Upstream @sandbox-fallback@.
    ncSandboxFallback :: !Bool,
    -- | Upstream @sandbox-paths@, as bytes.
    ncSandboxPaths :: !StringSetValue,
    -- | Upstream @sandbox-build-dir@.
    ncSandboxBuildDir :: !ByteString,
    -- | Upstream @sandbox-dev-shm-size@.
    ncSandboxDevShmSize :: !ByteString,
    -- | Upstream's @require-drop-supplementary-groups@, when a source sets
    -- it.  Its default is whether the process runs as root, which only IO
    -- can find.
    ncRequireDropSupplementaryGroups :: !(Maybe Bool),
    -- | Upstream @filter-syscalls@.
    ncFilterSyscalls :: !Bool,
    -- | Upstream @allow-new-privileges@.
    ncAllowNewPrivileges :: !Bool,
    -- | @pasta-path@, when a source sets it: the @pasta@ program through
    -- which a sandboxed fixed-output build on Linux reaches the network
    -- from a network namespace of its own, empty for none.  Its default is
    -- the one installed with nova-nix, which only IO can find.
    ncPastaPath :: !(Maybe ByteString),
    -- | Upstream's @ssl-cert-file@, when a source sets it.  Its default
    -- comes from the environment and the files there are, which only IO
    -- can find.
    ncSslCertFile :: !(Maybe ByteString),
    -- | Upstream's @build-users-group@, when a source sets it: the group
    -- whose members builds run as, and whose members may not connect to
    -- the daemon.  Its default is @nixbld@ for root and empty otherwise,
    -- which only IO can tell apart ("Nix.Builder.BuildUser").
    ncBuildUsersGroup :: !(Maybe ByteString),
    -- | Upstream's @store@, as @--store@ spells it, when a source sets it:
    -- the store commands use.  Its default is @$NIX_REMOTE@ and then
    -- @auto@, which only the environment can tell.
    ncStore :: !(Maybe ByteString),
    -- | Upstream @use-xdg-base-directories@: the link to the default
    -- profile is in the state directory, not the home.
    ncUseXdgBaseDirectories :: !Bool,
    -- | Upstream's @bash-prompt@: a @develop@ shell's prompt in place of
    -- the user's, none when empty.
    ncBashPrompt :: !ByteString,
    -- | Upstream's @bash-prompt-prefix@: text before that prompt.
    ncBashPromptPrefix :: !ByteString,
    -- | Upstream's @bash-prompt-suffix@: text after it.
    ncBashPromptSuffix :: !ByteString,
    -- | Upstream's @flake-registry@: the global flake registry, by a URL
    -- or an absolute path, none when empty
    -- ('Nix.Flake.Registry.globalRegistrySource').
    ncFlakeRegistry :: !ByteString,
    -- | Upstream's @use-registries@: whether a flake reference is looked up in
    -- the flake registries.
    ncUseRegistries :: !Bool,
    -- | Upstream's @accept-flake-config@: whether the settings a flake asks
    -- for are used without asking ("Nix.Flake.Settings").
    ncAcceptFlakeConfig :: !Bool,
    -- | Upstream's @allowed-impure-host-deps@, as bytes.  Its default is
    -- macOS's alone, the caller's to apply.
    ncAllowedImpureHostDeps :: !StringSetValue,
    -- | Upstream's @darwin-log-sandbox-violations@.
    ncDarwinLogSandboxViolations :: !Bool,
    -- | Upstream's @extra-platforms@: the systems besides its own whose
    -- builders the machine runs, as bytes.  Its default is the machine's
    -- ('Nix.Derivation.extraPlatforms'), the caller's to apply.
    ncExtraPlatforms :: !StringSetValue,
    -- | Upstream's @keep-failed@: a build that fails keeps its directory,
    -- and a check its rebuild of an output that differs.
    ncKeepFailed :: !Bool,
    -- | Upstream's @auto-optimise-store@: each path the store adds has its
    -- files hard-linked to the identical files it holds
    -- ("Nix.Store.Optimise").
    ncAutoOptimiseStore :: !Bool,
    -- | Upstream's @experimental-features@, with the warnings its values
    -- gave, which the caller reports.
    ncExperimentalFeatures :: !FeatureSet,
    -- | Upstream's @trusted-users@: the users, and with @\@@ the groups,
    -- the daemon trusts, as bytes, as the system names them.  Its default
    -- is upstream's @root@, and on Windows, which has no root, the
    -- machine's administrators.
    ncTrustedUsers :: ![ByteString],
    -- | Upstream's @allowed-users@: the users, and with @\@@ the groups,
    -- who may connect to the daemon, @*@ for everyone, as bytes.
    ncAllowedUsers :: ![ByteString],
    -- | Upstream's @trusted-substituters@: substituters a client the
    -- daemon does not trust may ask for.
    ncTrustedSubstituters :: ![Text],
    -- | Upstream's @max-substitution-jobs@: how many paths are substituted
    -- at once, where 0 counts as 1.
    ncMaxSubstitutionJobs :: !Word32,
    -- | Upstream's @filetransfer-retry-attempts@: how many times one
    -- download or upload is tried before it fails.
    ncDownloadAttempts :: !Word32,
    -- | Upstream's @filetransfer-retry-delay@: the milliseconds before the
    -- first retry of a transfer, doubled for each later one.
    ncRetryDelayMs :: !Word32,
    -- | Upstream's @filetransfer-retry-delay-rate-limited@: the same after
    -- a 429 or a 503.
    ncRateLimitedDelayMs :: !Word32,
    -- | Upstream's @filetransfer-retry-max-delay@: the most milliseconds
    -- the doubling reaches.
    ncMaxRetryDelayMs :: !Word32,
    -- | Upstream's @filetransfer-retry-jitter@: whether a retry waits a
    -- random time up to the delay.
    ncRetryJitter :: !Bool,
    -- | Upstream's @connect-timeout@: the seconds a transfer's connection
    -- may take to be made, in the C @unsigned long@ upstream holds it in.
    ncConnectTimeout :: !CULong,
    -- | Upstream's @stalled-download-timeout@: the seconds a transfer may
    -- move less than a byte a second, in the same type.
    ncStalledDownloadTimeout :: !CULong,
    -- | Upstream's @tarball-ttl@: how many seconds a fetch's download is
    -- kept for the fetch, with no request.  A fetch with no hash asks the
    -- cache every time, and @builtins.fetchurl@ or @builtins.fetchTarball@
    -- with a hash only when its store path is absent.
    ncTarballTtl :: !Word32,
    -- | Upstream's @log-lines@: how many of the last lines of a failed
    -- build's log its report shows, which upstream holds in a @size_t@.
    ncLogLines :: !Word64,
    -- | Upstream's @timeout@, also named @build-timeout@: how many seconds
    -- a builder may run before it is killed, 0 for no limit
    -- ("Nix.Builder.Timeout").
    ncBuildTimeout :: !Int64,
    -- | Upstream's @max-silent-time@, also named @build-max-silent-time@:
    -- how many seconds a builder may write nothing to its log before it is
    -- killed, 0 for no limit.
    ncMaxSilentTime :: !Int64
  }
  deriving (Eq, Show)

-- | A set of strings whose default is the caller's: upstream's
-- @sandbox-paths@ defaults to the sandbox shell a binary was built with,
-- which is where it was installed, and on macOS to system paths, as its
-- @allowed-impure-host-deps@ does, and its @extra-platforms@ to the
-- systems the machine runs.  An @extra-@ assignment adds to the default,
-- and a plain one replaces it.
data StringSetValue = StringSetValue
  { ssvDefault :: !DefaultUse,
    ssvStrings :: !(Set ByteString)
  }
  deriving (Eq, Show)

-- | Whether a t'StringSetValue' keeps its default beside its own strings.
data DefaultUse = KeepsDefault | ReplacesDefault
  deriving (Eq, Show)

-- | The baseline the fold starts from on the host this binary runs on
-- ('defaultNixConfigFor' 'currentHost').
defaultNixConfig :: NixConfig
defaultNixConfig = defaultNixConfigFor currentHost

-- | The baseline the fold starts from on a host: the host's binary cache
-- and its key, no secret key files, signatures required, no fallback,
-- @allowSubstitutes@ heeded, @cores@ unset so that the
-- machine's default applies, upstream's call-depth ceiling, no allowed
-- URIs, no @nix-path@ entries, no access tokens, both evaluation modes
-- off, @trace-verbose@ off, an import from derivation allowed and not
-- traced, a dirty work tree fetched and warned of, upstream's sandbox
-- settings,
-- those whose defaults take the platform or IO unset or kept for the
-- caller, the default profile's link in the home, the three prompt
-- settings empty, as upstream's are, nothing kept of a build that
-- fails, no path optimised as it is added, upstream's number of download
-- attempts, and no limit on how long a builder runs or goes silent.
--
-- The host is an argument so that each host's defaults can be computed on
-- any other.  A plain assignment of @substituters@ or
-- @trusted-public-keys@ replaces the host's default and an @extra-@
-- assignment adds to it, as upstream's do, so @substituters =@ with no
-- value substitutes from nothing.  Upstream's defaults are cache.nixos.org
-- and its key, and a Posix host has them as they are.  On Windows the
-- default is cache.novavero.ai, which holds the Windows packages nova-pkgs
-- publishes, and its key, with nothing else listed.
defaultNixConfigFor :: Host -> NixConfig
defaultNixConfigFor host =
  NixConfig
    { ncSubstituters = [defaultSubstituter host],
      ncTrustedPublicKeys = [defaultTrustedKey host],
      ncSecretKeyFiles = [],
      ncRequireSigs = True,
      ncFallback = False,
      ncSubstitute = True,
      ncAlwaysAllowSubstitutes = False,
      ncCores = Nothing,
      ncMaxCallDepth = defaultMaxCallDepth,
      ncAllowedUris = [],
      ncNixPath = [],
      ncAccessTokens = mempty,
      ncRestrictEval = False,
      ncPureEval = False,
      ncTraceVerbose = False,
      ncAllowImportFromDerivation = True,
      ncTraceImportFromDerivation = False,
      ncAllowDirty = True,
      ncWarnDirty = True,
      ncAllowDirtyLocks = False,
      ncCommitLockFileSummary = "",
      ncTrustTarballsFromGitForges = True,
      ncSandbox = Nothing,
      ncSandboxFallback = True,
      ncSandboxPaths = StringSetValue KeepsDefault Set.empty,
      ncSandboxBuildDir = "/build",
      ncSandboxDevShmSize = "50%",
      ncRequireDropSupplementaryGroups = Nothing,
      ncFilterSyscalls = True,
      ncAllowNewPrivileges = False,
      ncPastaPath = Nothing,
      ncSslCertFile = Nothing,
      ncBuildUsersGroup = Nothing,
      ncStore = Nothing,
      ncUseXdgBaseDirectories = False,
      ncBashPrompt = "",
      ncBashPromptPrefix = "",
      ncBashPromptSuffix = "",
      ncFlakeRegistry = defaultFlakeRegistry,
      ncUseRegistries = True,
      ncAcceptFlakeConfig = False,
      ncAllowedImpureHostDeps = StringSetValue KeepsDefault Set.empty,
      ncDarwinLogSandboxViolations = False,
      ncExtraPlatforms = StringSetValue KeepsDefault Set.empty,
      ncKeepFailed = False,
      ncAutoOptimiseStore = False,
      ncExperimentalFeatures = noFeatures,
      ncTrustedUsers = defaultTrustedUsers host,
      ncAllowedUsers = ["*"],
      ncTrustedSubstituters = [],
      ncMaxSubstitutionJobs = defaultSubstitutionJobs,
      ncDownloadAttempts = defaultDownloadAttempts,
      ncRetryDelayMs = defaultRetryDelayMs,
      ncRateLimitedDelayMs = defaultRateLimitedDelayMs,
      ncMaxRetryDelayMs = defaultMaxRetryDelayMs,
      ncRetryJitter = True,
      ncConnectTimeout = defaultConnectTimeout,
      ncStalledDownloadTimeout = defaultStalledDownloadTimeout,
      ncTarballTtl = defaultTarballTtl,
      ncLogLines = defaultLogLines,
      ncBuildTimeout = noTimeLimit,
      ncMaxSilentTime = noTimeLimit
    }

-- | Upstream's default for @max-substitution-jobs@.
defaultSubstitutionJobs :: Word32
defaultSubstitutionJobs = 16

-- | Upstream's default for @timeout@ and @max-silent-time@: no limit.
noTimeLimit :: Int64
noTimeLimit = 0

-- | The default of @substituters@: upstream's, spelled as it spells it
-- (with the trailing slash), on a Posix host, and the Windows cache on
-- Windows.
defaultSubstituter :: Host -> Text
defaultSubstituter PosixHost = upstreamSubstituter
defaultSubstituter WindowsHost = windowsSubstituter

-- | The default of @trusted-public-keys@: the key the host's default
-- substituter signs with.
defaultTrustedKey :: Host -> Text
defaultTrustedKey PosixHost = upstreamTrustedKey
defaultTrustedKey WindowsHost = windowsTrustedKey

-- | Upstream's default @substituters@ entry.
upstreamSubstituter :: Text
upstreamSubstituter = "https://cache.nixos.org/"

-- | Upstream's default @trusted-public-keys@ entry.
upstreamTrustedKey :: Text
upstreamTrustedKey = "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="

-- | The Windows counterpart of upstream's default @substituters@ entry.
windowsSubstituter :: Text
windowsSubstituter = "https://cache.novavero.ai"

-- | The key the Windows cache signs with.
windowsTrustedKey :: Text
windowsTrustedKey = "cache.novavero.ai-1:9gQ7tLWMM+2tdC9H5sKMJltDIPfD7X2GWlZe8Aa8hHQ="

-- | The default of @trusted-users@: upstream's @root@, and on Windows,
-- which has no root, the machine's administrators, the group of SID
-- @S-1-5-32-544@ that only an elevated administrator's token enables.
-- The group is named by its SID, which no name a domain or a user could
-- take stands in for.
defaultTrustedUsers :: Host -> [ByteString]
defaultTrustedUsers PosixHost = ["root"]
defaultTrustedUsers WindowsHost = ["@S-1-5-32-544"]

-- | What @allow-dirty@ and @warn-dirty@ together make of a dirty Git work
-- tree.
dirtyTrees :: NixConfig -> DirtyTrees
dirtyTrees config
  | not (ncAllowDirty config) = RefuseDirtyTrees
  | ncWarnDirty config = WarnOfDirtyTrees
  | otherwise = AllowDirtyTrees

-- ---------------------------------------------------------------------------
-- Where the files are
-- ---------------------------------------------------------------------------

-- | The environment that decides which files are read.  The three
-- variables are carried raw, as the bytes 'Nix.Environment.lookupEnvBytes'
-- returns, because upstream reads them differently: an empty
-- @NIX_CONF_DIR@ is unset (@getEnvNonEmpty@), while an empty
-- @NIX_USER_CONF_FILES@ is set and names no files at all, and an empty
-- @NIX_CONFIG_HOME@ is set and names the working directory.  The directories arrive resolved, since the
-- platform defaults behind them (where the machine-wide config directory
-- is, what the XDG config home and dirs fall back to) are the caller's to
-- look up.
data ConfigLocations = ConfigLocations
  { -- | @NIX_CONF_DIR@.
    clConfDir :: !(Maybe ByteString),
    -- | The platform's machine-wide config directory, where the system
    -- file is unless @NIX_CONF_DIR@ moves it; 'Nothing' on a platform
    -- that names none, and then there is no system file to read.
    clSystemConfDir :: !(Maybe OsPath),
    -- | @NIX_USER_CONF_FILES@.
    clUserConfFiles :: !(Maybe ByteString),
    -- | @NIX_CONFIG_HOME@.
    clNixConfigHome :: !(Maybe ByteString),
    -- | The XDG config home.
    clConfigHome :: !OsPath,
    -- | The XDG config dirs, first entry strongest.
    clConfigDirs :: ![OsPath]
  }
  deriving (Eq, Show)

-- | The config files to read, weakest first: the system file, under
-- @NIX_CONF_DIR@ when that is set and non-empty and otherwise under the
-- platform's machine-wide directory (no file at all when the platform has
-- none); then the user files in reverse of the order upstream lists them,
-- since @loadConfFile@ walks @nixUserConfFiles@ back to front
-- (globals.cc) so that the first listed, the config home, wins.  The
-- config home's file is in @NIX_CONFIG_HOME@ itself when that is set,
-- as upstream 2.36.0's @getConfigDir@ reads it (users.cc), and otherwise
-- in @nix@ under the XDG config home; an empty @NIX_CONFIG_HOME@ is set,
-- since upstream reads it with @getEnvOs@, and names @nix.conf@ in the
-- working directory, as @std::filesystem@ joins an empty path.  The system
-- directory goes through 'canonicalAbsolutePath', as upstream's @Settings@
-- constructor runs it through @canonPath@ (globals.cc): a relative one is
-- refused, and @.@ and @..@ in it collapse, so the file is named canonically
-- wherever it is reported and its includes resolve against the collapsed
-- directory.  The user files are read as named; upstream canonicalizes none
-- of them.  @NIX_USER_CONF_FILES@ replaces the XDG list outright, in its own
-- order.  It is split on the platform's list separator with empty entries
-- dropped as upstream's tokenizer drops them; upstream splits on @:@ on every
-- platform, which cannot carry a Windows drive letter, so @;@ is honoured
-- there as it is for @PATH@ and @XDG_CONFIG_DIRS@.
configFilePaths :: ConfigLocations -> Either Text [OsPath]
configFilePaths locations = do
  systemFile <- systemConfigFile locations
  userFiles <- case clUserConfFiles locations of
    Just listed -> splitListVar <$> variablePath listed
    Nothing -> do
      home <- userConfigDir locations
      pure (map (</> nixConfFileName) (home : map (</> nixConfDirName) (clConfigDirs locations)))
  pure (maybeToList systemFile ++ reverse userFiles)

-- | The system file, the first of 'configFilePaths', or none where the
-- platform names no system directory.
systemConfigFile :: ConfigLocations -> Either Text (Maybe OsPath)
systemConfigFile locations = fmap (</> nixConfFileName) <$> systemConfigDir locations

-- | The flake registry files upstream reads (registry.cc at 2.36.0): the
-- user's, @registry.json@ in the directory the config home's @nix.conf@ is
-- in, and the system's, @registry.json@ in the system directory, none
-- when there is none ('configFilePaths').  @NIX_USER_CONF_FILES@ moves
-- neither.
flakeRegistryPaths :: ConfigLocations -> Either Text (OsPath, Maybe OsPath)
flakeRegistryPaths locations = do
  systemDir <- systemConfigDir locations
  home <- userConfigDir locations
  pure (home </> registryFileName, (</> registryFileName) <$> systemDir)
  where
    registryFileName = asciiPath "registry.json"

-- | The system directory, under @NIX_CONF_DIR@ when that is set and not
-- empty and otherwise the platform's, canonical ('configFilePaths'), or
-- none when the platform has none.
systemConfigDir :: ConfigLocations -> Either Text (Maybe OsPath)
systemConfigDir locations = do
  confDir <- traverse variablePath (mfilter (not . BS.null) (clConfDir locations))
  traverse canonicalAbsolutePath (confDir <|> clSystemConfDir locations)

-- | The directory of the user's own configuration: @NIX_CONFIG_HOME@ when
-- it is set, and otherwise @nix@ under the XDG config home
-- ('configFilePaths').
userConfigDir :: ConfigLocations -> Either Text OsPath
userConfigDir locations = maybe (pure (clConfigHome locations </> nixConfDirName)) variablePath (clNixConfigHome locations)

-- | A variable's bytes as a host path, or upstream's refusal of bytes
-- that spell none.
variablePath :: ByteString -> Either Text OsPath
variablePath bytes = maybe (Left (noHostSpelling bytes)) Right (hostPathFromBytes bytes)

-- | Split a path-list variable on the platform's list separator, dropping
-- empty entries.
splitListVar :: OsString -> [OsPath]
splitListVar = map OP.pack . filter (not . null) . splitOn . OP.unpack
  where
    splitOn units = case break (== OP.searchPathSeparator) units of
      (item, []) -> [item]
      (item, _ : rest) -> item : splitOn rest

-- | The file name every source directory is read under.
nixConfFileName :: OsPath
nixConfFileName = asciiPath "nix.conf"

-- | The directory @nix.conf@ sits in beneath a config directory: @nix@
-- under each XDG directory (@getUserConfigFiles@) and under @sysconfdir@
-- for the system file (libstore's meson.build at 2.24.9).
nixConfDirName :: OsPath
nixConfDirName = asciiPath "nix"

-- ---------------------------------------------------------------------------
-- Sources and includes
-- ---------------------------------------------------------------------------

-- | One source of config text and the name it is reported under: a file's
-- path, or 'nixConfigSourceName' for the environment variable.  The name
-- also anchors relative includes, so a source that is not a file cannot
-- include relatively; upstream passes the literal @NIX_CONFIG@ as the
-- path and its @canonPath@ refuses the @.\/x@ that results.
data ConfigSource = ConfigSource
  { csName :: !OsPath,
    csText :: !ByteString
  }
  deriving (Eq, Show)

-- | The name upstream applies the @NIX_CONFIG@ text under.
nixConfigSourceName :: OsPath
nixConfigSourceName = asciiPath "NIX_CONFIG"

-- | Why a file could not be read: there is nothing at the path, or there
-- is and it cannot be read (a directory, a permission refusal).  Upstream
-- tells the two apart with @pathExists@ before @readFile@; here the
-- distinction decides only how a failed @include@ is reported.
data ConfigReadFailure = ConfigFileMissing | ConfigFileUnreadable
  deriving (Eq, Show)

-- | How the expander reads a file: its bytes, or why it could not be
-- read.  A function so the expander runs over an in-memory map in tests
-- and over the filesystem in the CLI.
type ReadConfigFile m = OsPath -> m (Either ConfigReadFailure ByteString)

-- | Read, expand and fold the whole configuration: the files at the given
-- paths, weakest first (one that cannot be read is simply absent, as
-- upstream's @applyConfigFile@ treats a @SystemError@), then the
-- @NIX_CONFIG@ bytes when the variable is set.  A file that is read and
-- does not expand is an error, never treated as absent.
loadConfig :: (Monad m) => ReadConfigFile m -> [OsPath] -> Maybe ByteString -> m (Either Text NixConfig)
loadConfig readConfigFile paths nixConfigText = fmap fst . snd <$> loadConfigAssigned readConfigFile paths nixConfigText

-- | 'loadConfig', which settings the sources set, and the warnings
-- applying them gave ('resolveConfigWarnings'), those given before a
-- refusal included, in upstream's order: each source is expanded and
-- applied before the next is read, its experimental features before its
-- other settings, as upstream's @applyConfig@ applies a file and its
-- includes.
loadConfigAssigned :: (Monad m) => ReadConfigFile m -> [OsPath] -> Maybe ByteString -> m ([Text], Either Text (NixConfig, AssignedSettings))
loadConfigAssigned readConfigFile = loadConfigAssignedWith (const readConfigFile)

-- | 'loadConfigAssigned' where each source reads its own file and the files
-- it includes through the reader the source's name is given: the path of a
-- file source, or 'nixConfigSourceName' for @NIX_CONFIG@.  The daemon service
-- reads the system file and what it includes only through the files it
-- checked, and the other sources as any file is read.
loadConfigAssignedWith :: (Monad m) => (OsPath -> ReadConfigFile m) -> [OsPath] -> Maybe ByteString -> m ([Text], Either Text (NixConfig, AssignedSettings))
loadConfigAssignedWith readerFor paths nixConfigText = do
  fileSources <- rights <$> traverse readSource paths
  applySources [] (defaultNixConfig, assignedSettings []) (fileSources ++ maybeToList (ConfigSource nixConfigSourceName <$> nixConfigText))
  where
    readSource path = fmap (ConfigSource path) <$> readerFor path path
    applySources said loaded [] = pure (said, Right loaded)
    applySources said (config, assigned) (source@(ConfigSource name _) : rest) =
      expandConfigSource (readerFor name) source >>= \case
        Left refusal -> pure (said, Left refusal)
        Right expanded ->
          let ordered = uncurry (++) (partition setsFeatures expanded)
           in case applyWithWarnings config ordered of
                (warned, Left refusal) -> pure (said ++ warned, Left refusal)
                (warned, Right applied) -> applySources (said ++ warned) (applied, assigned <> assignedSettings ordered) rest
    setsFeatures (ConfigAssignment name _) = fmap fst (resolveName name) == Just FeaturesSetting

-- | Expand one source into its assignments, every include spliced in at
-- its line, as upstream's @parseConfigFiles@ pushes an included file's
-- pairs into the same list.  An include whose resolved path is already
-- being expanded is refused: upstream recurses until the stack overflows,
-- and no cycle can mean anything.
expandConfigSource :: (Monad m) => ReadConfigFile m -> ConfigSource -> m (Either Text [ConfigAssignment])
expandConfigSource readConfigFile = runExceptT . expandWithin readConfigFile []

-- | Expand one source beneath the names of the files including it.
expandWithin :: (Monad m) => ReadConfigFile m -> [OsPath] -> ConfigSource -> ExceptT Text m [ConfigAssignment]
expandWithin readConfigFile ancestors (ConfigSource name text) = do
  parsed <- liftEither (parseConfigLines currentHost name text)
  concat <$> traverse (expandLine readConfigFile (name :| ancestors)) parsed

-- | Expand one line of the file at the chain's head: an assignment is
-- itself; an include is the included file, expanded beneath the chain.
-- A target with no host spelling (bytes that are not UTF-8, on Windows)
-- names no file that can exist, so @!include@ goes on without it as it
-- does without a missing file.
expandLine :: (Monad m) => ReadConfigFile m -> NonEmpty OsPath -> ConfigLine -> ExceptT Text m [ConfigAssignment]
expandLine _ _ (LineAssignment assignment) = pure [assignment]
expandLine readConfigFile chain@(from :| _) (LineInclude mode target) =
  case (hostPathFromBytes target, mode) of
    (Nothing, IncludeOptional) -> pure []
    (Nothing, IncludeRequired) -> throwError (includeUnspellable target from)
    (Just targetPath, _) -> do
      path <- liftEither (resolveIncludePath from targetPath)
      when (path `elem` chain) (throwError (includeCycle path from))
      contents <- lift (readConfigFile path)
      case (contents, mode) of
        (Right text, _) -> expandWithin readConfigFile (NE.toList chain) (ConfigSource path text)
        (Left _, IncludeOptional) -> pure []
        (Left failure, IncludeRequired) -> throwError (includeFailed failure path from)

-- | Where an include points: the target joined under the including
-- file's directory (an absolute target stands alone), then collapsed
-- through 'canonicalAbsolutePath', as upstream's @absPath@ then
-- @canonPath@ do.  A result that is still relative is refused: the
-- including source has no directory, which is the case for @NIX_CONFIG@
-- and for a user file named relatively.
resolveIncludePath :: OsPath -> OsPath -> Either Text OsPath
resolveIncludePath from target = canonicalAbsolutePath (OP.takeDirectory from </> target)

-- | An absolute native path collapsed lexically ('collapsedAbsolutePath'),
-- or upstream's own complaint for a relative one.
canonicalAbsolutePath :: OsPath -> Either Text OsPath
canonicalAbsolutePath path =
  maybe (Left (configErrorPrefix <> "not an absolute path: '" <> hostPathText path <> "'")) Right (collapsedAbsolutePath path)

-- | An absolute native path collapsed lexically as upstream's path
-- canonicalisation collapses one ('collapseUnits'), and 'Nothing' for a
-- relative one.  The drive 'OP.splitDrive' finds (the POSIX root, a
-- Windows drive letter or UNC server) is kept as spelled, and the path
-- beneath it collapses from the drive's last separator on, so a UNC root
-- survives rather than folding to the current drive.
collapsedAbsolutePath :: OsPath -> Maybe OsPath
collapsedAbsolutePath path
  | OP.isAbsolute path = Just (OP.pack (root ++ collapseUnits (lastSeparator ++ OP.unpack below)))
  | otherwise = Nothing
  where
    (drive, below) = OP.splitDrive path
    driveUnits = OP.unpack drive
    root = dropWhileEnd OP.isPathSeparator driveUnits
    lastSeparator = take 1 (takeWhile OP.isPathSeparator (reverse driveUnits))

-- | Upstream's lexical collapse, over a native path's units: @.@ drops,
-- @..@ pops a real predecessor (at a root it drops, in a relative path it
-- stays), repeated separators fold to one, and an empty result is @.@.
-- The same rule 'Nix.Eval.CanonPath.canonPath' applies to path values,
-- which are text; a native path here is bytes, which text cannot hold.
-- The separator is the platform's when the path spells one with it and
-- @/@ otherwise, as there.
collapseUnits :: [OsChar] -> [OsChar]
collapseUnits units
  | rooted = separator : joined
  | null resolved = [dotUnit]
  | otherwise = joined
  where
    rooted = any OP.isPathSeparator (take 1 units)
    segments = filter (not . null) (splitOnSeparators units)
    resolved = reverse (foldl' (collapseStep rooted) [] segments)
    separator = if OP.pathSeparator `elem` units then OP.pathSeparator else slashUnit
    joined = intercalate [separator] resolved

-- | One segment of the collapse fold; the accumulator holds resolved
-- segments in reverse.
collapseStep :: Bool -> [[OsChar]] -> [OsChar] -> [[OsChar]]
collapseStep rooted acc segment
  | segment == [dotUnit] = acc
  | segment == parent = case acc of
      [] -> [parent | not rooted]
      (top : rest)
        | top == parent -> parent : acc
        | otherwise -> rest
  | otherwise = segment : acc
  where
    parent = [dotUnit, dotUnit]

splitOnSeparators :: [OsChar] -> [[OsChar]]
splitOnSeparators units = case break OP.isPathSeparator units of
  (segment, []) -> [segment]
  (segment, _ : rest) -> segment : splitOnSeparators rest

dotUnit, slashUnit :: OsChar
dotUnit = OP.unsafeFromChar '.'
slashUnit = OP.unsafeFromChar '/'

includeFailed :: ConfigReadFailure -> OsPath -> OsPath -> Text
includeFailed failure path from =
  configErrorPrefix <> "file '" <> hostPathText path <> "' included from '" <> hostPathText from <> "' " <> reason
  where
    reason = case failure of
      ConfigFileMissing -> "not found"
      ConfigFileUnreadable -> "cannot be read"

includeCycle :: OsPath -> OsPath -> Text
includeCycle path from =
  configErrorPrefix <> "file '" <> hostPathText path <> "' included from '" <> hostPathText from <> "' is already being included (include cycle)"

includeUnspellable :: ByteString -> OsPath -> Text
includeUnspellable target from =
  configErrorPrefix <> "file '" <> shownBytes target <> "' included from '" <> hostPathText from <> "' " <> noWindowsSpelling

-- | The refusal of a path variable with no host spelling.  Unreachable
-- while the environment reaches this module as "Nix.Environment" reads
-- it, which spells a Windows value as UTF-8.
noHostSpelling :: ByteString -> Text
noHostSpelling bytes = configErrorPrefix <> "path '" <> shownBytes bytes <> "' " <> noWindowsSpelling

noWindowsSpelling :: Text
noWindowsSpelling = "is not valid UTF-8, so it names no Windows file"

-- ---------------------------------------------------------------------------
-- The system file as the daemon service reads it
-- ---------------------------------------------------------------------------

-- | A config file as the daemon service reads it.
data CheckedFile
  = -- | The bytes the checked handle gave, whose file and the folders on the
    -- way to it the service can trust.
    CheckedBytes !ByteString
  | -- | Nothing was read: the path names no file, or no file can be read
    -- from it.
    CheckedUnread !ConfigReadFailure
  | -- | The service cannot trust the file, a folder on the way to it, or the
    -- path, and this says why.  Nothing of the file was read, so what it holds
    -- is never parsed.
    CheckedRefused !Text
  deriving (Eq, Show)

-- | The system file and each file it includes, as they were read, and why
-- the daemon service must refuse any of them.
data CheckedSources = CheckedSources
  { -- | What each file gave, by its path.  The settings are applied from
    -- these bytes and the files are not read again, so a file that changes
    -- meanwhile is not what is applied and what was checked apart.  A file
    -- that was refused is unreadable here, and so is not followed.
    checkedFiles :: !(Map OsPath (Either ConfigReadFailure ByteString)),
    -- | Why each file that cannot be trusted cannot, in the order the files
    -- were read: the system file first, and each file it includes where its
    -- line was.
    checkedRefusals :: ![Text]
  }
  deriving (Eq, Show)

-- | The files read so far, by path, and the order they were read in, last
-- first.
data Reading = Reading !(Map OsPath CheckedFile) ![OsPath]

-- | How the daemon service reads its files: the system file, and a file
-- that file includes.  Each gives a file's bytes only where it can be
-- trusted, and why it cannot where it cannot.
data CheckedReaders m = CheckedReaders
  { -- | Reads the system file.
    readSystemFile :: OsPath -> m CheckedFile,
    -- | Reads a file the system file includes, directly or through another.
    readIncludedFile :: OsPath -> m CheckedFile
  }

-- | What a source can read from a checked file: its bytes, or that there are
-- none to read.
checkedResult :: CheckedFile -> Either ConfigReadFailure ByteString
checkedResult file = case file of
  CheckedBytes bytes -> Right bytes
  CheckedUnread failure -> Left failure
  CheckedRefused _ -> Left ConfigFileUnreadable

-- | Why a checked file cannot be trusted, where it cannot.
checkedRefusal :: CheckedFile -> Maybe Text
checkedRefusal file = case file of
  CheckedRefused why -> Just why
  _ -> Nothing

-- | Read the system file and each file it includes through the readers
-- given, each file once, the include expander following the system file's
-- lines.  The result holds what was read and every refusal a reader gave.
checkedSystemSources :: (Monad m) => CheckedReaders m -> OsPath -> m CheckedSources
checkedSystemSources readers system = do
  top <- readSystemFile readers system
  let start = Reading (Map.singleton system top) [system]
  Reading files order <- case checkedResult top of
    Left _ -> pure start
    Right bytes -> execStateT (expandConfigSource (readIncluded (readIncludedFile readers)) (ConfigSource system bytes)) start
  pure (CheckedSources (Map.map checkedResult files) (reverse (mapMaybe (\path -> Map.lookup path files >>= checkedRefusal) order)))

-- | Read an included file through the reader given, unless an earlier read
-- has it, and keep what it gave.
readIncluded :: (Monad m) => (OsPath -> m CheckedFile) -> ReadConfigFile (StateT Reading m)
readIncluded readChecked path = do
  Reading files order <- get
  case Map.lookup path files of
    Just known -> pure (checkedResult known)
    Nothing -> do
      fresh <- lift (readChecked path)
      put (Reading (Map.insert path fresh files) (path : order))
      pure (checkedResult fresh)

-- ---------------------------------------------------------------------------
-- Parsing
-- ---------------------------------------------------------------------------

-- | One line of a config source after comment truncation: an assignment,
-- or an include directive and the bytes of the path it names.
data ConfigLine
  = LineAssignment !ConfigAssignment
  | LineInclude !IncludeMode !ByteString
  deriving (Eq, Show)

-- | @include@ fails when its file cannot be read; @!include@ goes on
-- without it.  That is the only difference between the two directives.
data IncludeMode = IncludeRequired | IncludeOptional
  deriving (Eq, Show)

-- | One parsed @name = value@ assignment, before its name is resolved
-- against the known settings and aliases.  The value is its tokens
-- joined by single spaces, as upstream joins them.
data ConfigAssignment = ConfigAssignment
  { caName :: !ByteString,
    caValue :: !ByteString
  }
  deriving (Eq, Show)

-- | Parse one source's bytes into its lines.  Comments and blank lines
-- drop out; a malformed line (fewer than @name =@, a missing @=@,
-- or an include with other than exactly one path) is a loud error rather
-- than a silent skip, as upstream Nix makes it - a typo in a
-- security-relevant file must not pass for an empty setting.  The error
-- quotes the line as upstream does, comment-truncated and otherwise
-- verbatim, leading whitespace included.  A source with @access-tokens@ in
-- its text or its name may hold a token on any line, since its writer may
-- have left the setting's name out or gone on with its value on the next
-- line, so there the error gives the line's number in place of the line.
--
-- A line whose value goes on to set @access-tokens@ is two settings folded
-- into one, and is malformed too.  Upstream takes the rest of the line for
-- the first setting's value, which would be quoted where it is not valid,
-- and would send the token to a daemon or a server among the first
-- setting's words where it is.
--
-- On 'WindowsHost' a UTF-8 byte order mark that starts the source, as some
-- programs of Windows write one, is no part of its first line.  On
-- 'PosixHost' it is, as upstream reads it.
parseConfigLines :: Host -> OsPath -> ByteString -> Either Text [ConfigLine]
parseConfigLines host name text = catMaybes <$> zipWithM parseLine [1 ..] (map (BS8.takeWhile (/= commentChar)) (BS8.lines unmarked))
  where
    unmarked = case host of
      WindowsHost -> fromMaybe text (BS.stripPrefix utf8Mark text)
      PosixHost -> text
    -- Read past the zero bytes of a source written as UTF-16, which is a
    -- syntax error.
    mayHoldTokens = any (accessTokensKey `BS.isInfixOf`) [TE.encodeUtf8 (hostPathText name), BS.filter (/= 0) text]
    setsTokens word = BS8.takeWhile (/= '=') word `elem` [accessTokensKey, extraPrefix <> accessTokensKey]
    parseLine :: Int -> ByteString -> Either Text (Maybe ConfigLine)
    parseLine number line = case tokens line of
      [] -> Right Nothing
      [directive, target]
        | directive == includeDirective -> Right (Just (LineInclude IncludeRequired target))
        | directive == bangIncludeDirective -> Right (Just (LineInclude IncludeOptional target))
      (directive : _)
        | directive == includeDirective || directive == bangIncludeDirective -> syntaxError number line
      (key : eq : valueTokens)
        | eq == assignEq, setsTokens key || not (any setsTokens valueTokens) -> Right (Just (LineAssignment (ConfigAssignment key (BS.intercalate valueSeparator valueTokens))))
      _ -> syntaxError number line
    syntaxError number line
      | mayHoldTokens = Left (configErrorPrefix <> "syntax error in configuration line " <> T.pack (show number) <> " of '" <> hostPathText name <> "', which is not shown since a line there may hold an access token")
      | otherwise = Left (configErrorPrefix <> "syntax error in configuration line '" <> shownBytes line <> "' in '" <> hostPathText name <> "'")

-- | Parse an unsigned integer setting the way upstream parses one of an
-- @unsigned int@, an @unsigned long@ or a @size_t@: decimal digits with
-- an optional leading @+@, then an optional binary unit letter, @K@, @M@,
-- @G@ or @T@ in either case, multiplying by 1024 to that power.  Anything
-- else (a minus sign, a fraction, hex, a number past the type) is
-- upstream's @UsageError@, worded as it words it, with no source label:
-- upstream names the setting alone, and the value may have come from
-- @NIX_CONFIG@ rather than a file.  One divergence: upstream computes the
-- unit product in 64 bits and narrows it silently, so @5G@ is accepted
-- there as 1073741824 for an @unsigned int@, and a product past 64 bits
-- wraps; here it is refused like any other value outside the range, since
-- a ceiling that cannot mean what it says must not quietly become another
-- number.
parseUnsignedSetting :: (Integral n) => ByteString -> ByteString -> Either Text n
parseUnsignedSetting name value =
  maybe (Left (invalidValue name value)) Right (withUnit (fromMaybe value (BS.stripPrefix plusSign value)) >>= narrowed)

-- | Parse a number of seconds the way upstream parses a setting it holds
-- in a @time_t@, @timeout@ and @max-silent-time@: as
-- 'parseUnsignedSetting' parses an unsigned one, with a @-@ taken where a
-- @+@ is, so a negative number is a limit that has passed by the time a
-- builder starts ("Nix.Builder.Timeout").  Digits past 64 bits are refused
-- there as here.  The divergence 'parseUnsignedSetting' makes holds too:
-- upstream multiplies by the unit in 64 unsigned bits and narrows the
-- product, so @8589934592G@ wraps to the most negative @time_t@ there, a
-- limit passed at once, and is refused here.
parseSecondsSetting :: ByteString -> ByteString -> Either Text Int64
parseSecondsSetting name value = maybe (Left (invalidValue name value)) Right (signed >>= narrowed)
  where
    signed = case BS8.uncons value of
      Just ('-', magnitude) -> negate <$> withUnit magnitude
      Just ('+', magnitude) -> withUnit magnitude
      _ -> withUnit value

-- | The seconds a flag of upstream's that sets a setting of seconds gives
-- it, @--max-silent-time@ and @--timeout@, named by the setting: the flag
-- takes an unsigned number of 64 bits, with an optional @+@ and unit
-- letter, refusing another letter as an invalid unit specifier and
-- anything else as no integer, in upstream's words, and the setting then
-- takes the number as an assignment would ('parseSecondsSetting').  A
-- product of the number and its unit past 64 bits, which upstream's flag
-- wraps, is refused by the setting.
parseSecondsFlag :: ByteString -> ByteString -> Either Text Int64
parseSecondsFlag name value = do
  (number, multiplier) <- case BS8.unsnoc value of
    Just (digits, unit)
      | isAsciiUpper unit || isAsciiLower unit ->
          maybe (Left ("invalid unit specifier '" <> T.singleton (toUpper unit) <> "'")) (Right . (,) digits) (unitMultiplier unit)
    _ -> Right (value, 1)
  magnitude <- maybe (Left ("'" <> shownBytes number <> "' is not an integer")) Right (decimalInteger (fromMaybe number (BS.stripPrefix plusSign number)) >>= narrowed)
  parseSecondsSetting name (BS8.pack (show (toInteger (magnitude :: Word64) * multiplier)))

-- | Upstream's refusal of a value a setting cannot take, which names the
-- setting alone.
invalidValue :: ByteString -> ByteString -> Text
invalidValue name value = "setting '" <> shownBytes name <> "' has invalid value '" <> shownBytes value <> "'"

-- | A run of decimal digits with an optional unit letter after it, as the
-- number it makes; anything else is 'Nothing'.
withUnit :: ByteString -> Maybe Integer
withUnit text = case BS8.unsnoc text of
  Just (digits, unit) | Just multiplier <- unitMultiplier unit -> (* multiplier) <$> decimalInteger digits
  _ -> decimalInteger text

-- | A number as the type it is parsed for, where it is within the type.
narrowed :: (Integral n) => Integer -> Maybe n
narrowed n
  | toInteger fitted == n = Just fitted
  | otherwise = Nothing
  where
    fitted = fromInteger n

-- | A whole run of decimal digits as an 'Integer'; anything else, the
-- empty run included, is 'Nothing'.
decimalInteger :: ByteString -> Maybe Integer
decimalInteger digits
  | not (BS.null digits) && BS8.all isDigit digits = Just (BS8.foldl' step 0 digits)
  | otherwise = Nothing
  where
    step acc digit = acc * 10 + toInteger (ord digit - ord '0')

-- | Upstream's binary unit letters.
unitMultiplier :: Char -> Maybe Integer
unitMultiplier unit = case toUpper unit of
  'K' -> Just (unitBase ^ (1 :: Int))
  'M' -> Just (unitBase ^ (2 :: Int))
  'G' -> Just (unitBase ^ (3 :: Int))
  'T' -> Just (unitBase ^ (4 :: Int))
  _ -> Nothing

unitBase :: Integer
unitBase = 1024

-- ---------------------------------------------------------------------------
-- Applying
-- ---------------------------------------------------------------------------

-- | Apply one assignment to the accumulated config.  The name is resolved
-- through the aliases (@binary-caches@ -> @substituters@,
-- @binary-cache-public-keys@ -> @trusted-public-keys@,
-- @trusted-binary-caches@ -> @trusted-substituters@,
-- @build-fallback@ -> @fallback@, @build-cores@ -> @cores@,
-- @build-use-chroot@ and @build-use-sandbox@ -> @sandbox@,
-- @build-chroot-dirs@ and @build-sandbox-paths@ -> @sandbox-paths@,
-- @substitution-max-jobs@ -> @max-substitution-jobs@,
-- @download-attempts@ -> @filetransfer-retry-attempts@,
-- @build-timeout@ -> @timeout@,
-- @build-max-silent-time@ -> @max-silent-time@) and the
-- @extra-@ prefix (append rather than replace, list and set settings
-- only).  A name
-- outside the known set is ignored, not an error: upstream warns and
-- continues, and refusing every unknown key would reject a config that
-- also carries settings this layer does not model.  A value that does
-- not parse for its setting is an error, as it is in upstream Nix:
-- @pure-eval = ture@ must not pass for off.
applyAssignment :: NixConfig -> ConfigAssignment -> Either Text NixConfig
applyAssignment config (ConfigAssignment name value) =
  case resolveName name of
    Nothing -> Right config
    Just (ListSetting field, mode) ->
      (\items -> setList field (combine mode (getList field config) items) config) <$> listItems field value
    Just (WordsSetting field, mode) ->
      Right (setWords field (combine mode (getWords field config) (tokens value)) config)
    -- Upstream's Boolean and integer errors name the setting by its own
    -- name, not the alias it was set through (@BaseSetting\<T\>::parse@
    -- throws with @name@, the setting's, which @Config::set@ reaches
    -- through an alias's entry, config.cc at 2.24.9).
    Just (BoolSetting field, _) ->
      (\flag -> setBool field flag config) <$> parseBool (boolFieldKey field) value
    Just (ScalarSetting field, _) ->
      (\number -> setScalar field number config) <$> parseUnsignedSetting (scalarFieldKey field) value
    Just (SizeSetting field, _) ->
      (\size -> setSize field size config) <$> parseUnsignedSetting (sizeFieldKey field) value
    Just (LongSetting field, _) ->
      (\number -> setLong field number config) <$> parseUnsignedSetting (longFieldKey field) value
    Just (SecondsSetting field, _) ->
      (\seconds -> setSeconds field seconds config) <$> parseSecondsSetting (secondsFieldKey field) value
    Just (ModeSetting, _) ->
      (\mode -> config {ncSandbox = Just mode}) <$> parseSandboxMode value
    Just (BytesSetting field, _) -> Right (setBytes field value config)
    Just (StringSetSetting field, mode) ->
      Right (setStringSet field (combineStrings mode (getStringSet field config) (Set.fromList (tokens value))) config)
    Just (AccessTokensSetting, mode) ->
      Right (config {ncAccessTokens = combineTokens mode (ncAccessTokens config) (parseAccessTokens (tokens value))})
    Just (FeaturesSetting, mode) ->
      Right (config {ncExperimentalFeatures = combineFeatures mode (ncExperimentalFeatures config) (parseFeatures value)})
  where
    combine ReplaceMode _ new = new
    combine AppendMode old new = old ++ new
    -- Upstream's @StringSet@ setting: a plain assignment replaces the
    -- set, the default included, and @extra-@ adds to it
    -- (its @parse@ and @appendOrSet@ in config.cc at 2.24.9,
    -- configuration.cc at 2.36.0).
    combineStrings ReplaceMode _ new = StringSetValue ReplacesDefault new
    combineStrings AppendMode old new = old {ssvStrings = Set.union (ssvStrings old) new}
    -- A plain assignment replaces the tokens and @extra-@ adds to them, a
    -- token set for a place already there standing, as upstream has it.
    combineTokens ReplaceMode _ new = new
    combineTokens AppendMode old new = old <> new
    -- Upstream's set of features: a plain assignment replaces it and
    -- @extra-@ adds to it (@appendOrSet@ in configuration.cc at 2.36.0).
    combineFeatures ReplaceMode = replaceFeatures
    combineFeatures AppendMode = addFeatures

-- | A list value's tokens as text, split as upstream's @Strings@ setting
-- splits it, or the refusal of a token that is not UTF-8 (see the module
-- header's Bytes section).  The refusal names the setting as upstream's
-- value errors do, by its own name rather than an alias or an @extra-@
-- spelling.
listItems :: ListField -> ByteString -> Either Text [Text]
listItems field value = maybe (Left refusal) Right (traverse decoded (tokens value))
  where
    decoded = either (const Nothing) Just . TE.decodeUtf8'
    refusal = "setting '" <> shownBytes (listFieldKey field) <> "' has invalid value '" <> shownBytes value <> "': not valid UTF-8"

-- | Which setting a name targets, once the @extra-@ prefix and the aliases
-- are resolved, and whether it replaces or appends.  A name that is a
-- setting's own is that setting, @extra-platforms@ among them, as upstream
-- takes the prefix off only a name it does not know (@Config::set@).
-- @extra-@ composes with a list or a set only: upstream looks the base
-- name up and appends when the setting is appendable, and a Boolean or a
-- scalar is not.
resolveName :: ByteString -> Maybe (Setting, ApplyMode)
resolveName name = case baseSetting name of
  Just setting -> Just (setting, ReplaceMode)
  Nothing -> case baseSetting =<< BS.stripPrefix extraPrefix name of
    Just setting@(ListSetting _) -> Just (setting, AppendMode)
    Just setting@(WordsSetting _) -> Just (setting, AppendMode)
    Just setting@(StringSetSetting _) -> Just (setting, AppendMode)
    Just AccessTokensSetting -> Just (AccessTokensSetting, AppendMode)
    Just FeaturesSetting -> Just (FeaturesSetting, AppendMode)
    _ -> Nothing
  where
    baseSetting n
      | n == substitutersKey || n == substitutersAlias = Just (ListSetting SubstitutersField)
      | n == trustedKeysKey || n == trustedKeysAlias = Just (ListSetting TrustedKeysField)
      | n == secretKeyFilesKey = Just (WordsSetting SecretKeyFilesField)
      | n == requireSigsKey = Just (BoolSetting RequireSigsField)
      | n == trustedUsersKey = Just (WordsSetting TrustedUsersField)
      | n == allowedUsersKey = Just (WordsSetting AllowedUsersField)
      | n == trustedSubstitutersKey || n == trustedSubstitutersAlias = Just (ListSetting TrustedSubstitutersField)
      | n == allowedUrisKey = Just (ListSetting AllowedUrisField)
      | n == nixPathKey = Just (WordsSetting NixPathField)
      | n == fallbackKey || n == fallbackAlias = Just (BoolSetting FallbackField)
      | n == substituteKey || n == substituteAlias = Just (BoolSetting SubstituteField)
      | n == alwaysAllowSubstitutesKey = Just (BoolSetting AlwaysAllowSubstitutesField)
      | n == restrictEvalKey = Just (BoolSetting RestrictEvalField)
      | n == pureEvalKey = Just (BoolSetting PureEvalField)
      | n == traceVerboseKey = Just (BoolSetting TraceVerboseField)
      | n == useRegistriesKey = Just (BoolSetting UseRegistriesField)
      | n == allowImportFromDerivationKey = Just (BoolSetting AllowImportFromDerivationField)
      | n == traceImportFromDerivationKey = Just (BoolSetting TraceImportFromDerivationField)
      | n == allowDirtyKey = Just (BoolSetting AllowDirtyField)
      | n == warnDirtyKey = Just (BoolSetting WarnDirtyField)
      | n == allowDirtyLocksKey = Just (BoolSetting AllowDirtyLocksField)
      | n == commitLockFileSummaryKey || n == commitLockFileSummaryAlias = Just (BytesSetting CommitLockFileSummaryField)
      | n == trustTarballsFromGitForgesKey = Just (BoolSetting TrustTarballsFromGitForgesField)
      | n == maxCallDepthKey = Just (ScalarSetting MaxCallDepthField)
      | n == coresKey || n == coresAlias = Just (ScalarSetting CoresField)
      | n == substitutionJobsKey || n == substitutionJobsAlias = Just (ScalarSetting SubstitutionJobsField)
      | n == downloadAttemptsKey || n == downloadAttemptsAlias = Just (ScalarSetting DownloadAttemptsField)
      | n == tarballTtlKey = Just (ScalarSetting TarballTtlField)
      | n == retryDelayKey = Just (ScalarSetting RetryDelayField)
      | n == rateLimitedDelayKey = Just (ScalarSetting RateLimitedDelayField)
      | n == maxRetryDelayKey = Just (ScalarSetting MaxRetryDelayField)
      | n == retryJitterKey = Just (BoolSetting RetryJitterField)
      | n == logLinesKey = Just (SizeSetting LogLinesField)
      | n == connectTimeoutKey = Just (LongSetting ConnectTimeoutField)
      | n == stalledDownloadTimeoutKey = Just (LongSetting StalledDownloadTimeoutField)
      | n == buildTimeoutKey || n == buildTimeoutAlias = Just (SecondsSetting BuildTimeoutField)
      | n == maxSilentTimeKey || n == maxSilentTimeAlias = Just (SecondsSetting MaxSilentTimeField)
      | n == sandboxKey || n `elem` sandboxAliases = Just ModeSetting
      | n == sandboxFallbackKey = Just (BoolSetting SandboxFallbackField)
      | n == sandboxPathsKey || n `elem` sandboxPathsAliases = Just (StringSetSetting SandboxPathsField)
      | n == allowedImpureHostDepsKey = Just (StringSetSetting AllowedImpureHostDepsField)
      | n == extraPlatformsKey = Just (StringSetSetting ExtraPlatformsField)
      | n == darwinLogSandboxViolationsKey = Just (BoolSetting DarwinLogSandboxViolationsField)
      | n == keepFailedKey = Just (BoolSetting KeepFailedField)
      | n == autoOptimiseStoreKey = Just (BoolSetting AutoOptimiseStoreField)
      | n == sandboxBuildDirKey = Just (BytesSetting SandboxBuildDirField)
      | n == sandboxDevShmSizeKey = Just (BytesSetting SandboxDevShmSizeField)
      | n == requireDropGroupsKey = Just (BoolSetting RequireDropGroupsField)
      | n == filterSyscallsKey = Just (BoolSetting FilterSyscallsField)
      | n == allowNewPrivilegesKey = Just (BoolSetting AllowNewPrivilegesField)
      | n == sslCertFileKey = Just (BytesSetting SslCertFileField)
      | n == pastaPathKey = Just (BytesSetting PastaPathField)
      | n == buildUsersGroupKey = Just (BytesSetting BuildUsersGroupField)
      | n == storeKey = Just (BytesSetting StoreField)
      | n == useXdgBaseDirectoriesKey = Just (BoolSetting UseXdgBaseDirectoriesField)
      | n == acceptFlakeConfigKey = Just (BoolSetting AcceptFlakeConfigField)
      | n == bashPromptKey = Just (BytesSetting BashPromptField)
      | n == bashPromptPrefixKey = Just (BytesSetting BashPromptPrefixField)
      | n == bashPromptSuffixKey = Just (BytesSetting BashPromptSuffixField)
      | n == flakeRegistryKey = Just (BytesSetting FlakeRegistryField)
      | n == accessTokensKey = Just AccessTokensSetting
      | n == experimentalFeaturesKey = Just FeaturesSetting
      | otherwise = Nothing

-- | A setting this layer resolves, by the shape of its value: a list of
-- text, a list of tokens kept as bytes, a Boolean, an unsigned integer
-- of 32 bits, a size of 64, a C @unsigned long@, as wide as the system
-- makes one, a number of seconds, @sandbox@'s mode, a string kept as
-- bytes, a set of strings, @access-tokens@' tokens, or
-- @experimental-features@' set of features.
data Setting
  = ListSetting !ListField
  | WordsSetting !WordsField
  | BoolSetting !BoolField
  | ScalarSetting !ScalarField
  | SizeSetting !SizeField
  | LongSetting !LongField
  | SecondsSetting !SecondsField
  | ModeSetting
  | BytesSetting !BytesField
  | StringSetSetting !StringSetField
  | AccessTokensSetting
  | FeaturesSetting
  deriving (Eq, Show)

-- | The settings whose value is a set of strings, kept as bytes.
data StringSetField = SandboxPathsField | AllowedImpureHostDepsField | ExtraPlatformsField
  deriving (Eq, Show)

-- | The list settings.
data ListField
  = SubstitutersField
  | TrustedKeysField
  | AllowedUrisField
  | TrustedSubstitutersField
  deriving (Eq, Show)

-- | The settings whose value is a list of tokens kept as bytes: user and
-- group names, which the system spells in bytes, the files of secret
-- keys, and the entries of the lookup path.
data WordsField = TrustedUsersField | AllowedUsersField | SecretKeyFilesField | NixPathField
  deriving (Eq, Show)

-- | The Boolean settings.
data BoolField
  = FallbackField
  | SubstituteField
  | AlwaysAllowSubstitutesField
  | RestrictEvalField
  | PureEvalField
  | TraceVerboseField
  | UseRegistriesField
  | AllowImportFromDerivationField
  | TraceImportFromDerivationField
  | AllowDirtyField
  | WarnDirtyField
  | AllowDirtyLocksField
  | TrustTarballsFromGitForgesField
  | SandboxFallbackField
  | RequireDropGroupsField
  | FilterSyscallsField
  | AllowNewPrivilegesField
  | UseXdgBaseDirectoriesField
  | AcceptFlakeConfigField
  | DarwinLogSandboxViolationsField
  | KeepFailedField
  | AutoOptimiseStoreField
  | RequireSigsField
  | RetryJitterField
  deriving (Eq, Show)

-- | The settings whose value is a string, kept as bytes.
data BytesField
  = SandboxBuildDirField
  | SandboxDevShmSizeField
  | SslCertFileField
  | PastaPathField
  | BuildUsersGroupField
  | StoreField
  | BashPromptField
  | BashPromptPrefixField
  | BashPromptSuffixField
  | FlakeRegistryField
  | CommitLockFileSummaryField
  deriving (Eq, Show)

-- | The scalar settings, which only ever replace.
data ScalarField = MaxCallDepthField | CoresField | SubstitutionJobsField | DownloadAttemptsField | TarballTtlField | RetryDelayField | RateLimitedDelayField | MaxRetryDelayField
  deriving (Eq, Show)

-- | The size settings, upstream's @size_t@ ones, which only ever replace.
data SizeField = LogLinesField
  deriving (Eq, Show)

-- | The settings upstream holds in an @unsigned long@, which only ever
-- replace.
data LongField = ConnectTimeoutField | StalledDownloadTimeoutField
  deriving (Eq, Show)

-- | The settings of seconds, upstream's @time_t@ ones, which only ever
-- replace.
data SecondsField = BuildTimeoutField | MaxSilentTimeField
  deriving (Eq, Show)

-- | Whether an assignment replaces the accumulated value or appends to it.
data ApplyMode = ReplaceMode | AppendMode
  deriving (Eq, Show)

getList :: ListField -> NixConfig -> [Text]
getList SubstitutersField = ncSubstituters
getList TrustedKeysField = ncTrustedPublicKeys
getList AllowedUrisField = ncAllowedUris
getList TrustedSubstitutersField = ncTrustedSubstituters

setList :: ListField -> [Text] -> NixConfig -> NixConfig
setList SubstitutersField v config = config {ncSubstituters = v}
setList TrustedKeysField v config = config {ncTrustedPublicKeys = v}
setList AllowedUrisField v config = config {ncAllowedUris = v}
setList TrustedSubstitutersField v config = config {ncTrustedSubstituters = v}

getWords :: WordsField -> NixConfig -> [ByteString]
getWords TrustedUsersField = ncTrustedUsers
getWords AllowedUsersField = ncAllowedUsers
getWords SecretKeyFilesField = ncSecretKeyFiles
getWords NixPathField = ncNixPath

setWords :: WordsField -> [ByteString] -> NixConfig -> NixConfig
setWords TrustedUsersField v config = config {ncTrustedUsers = v}
setWords AllowedUsersField v config = config {ncAllowedUsers = v}
setWords SecretKeyFilesField v config = config {ncSecretKeyFiles = v}
setWords NixPathField v config = config {ncNixPath = v}

wordsFieldKey :: WordsField -> ByteString
wordsFieldKey TrustedUsersField = trustedUsersKey
wordsFieldKey AllowedUsersField = allowedUsersKey
wordsFieldKey SecretKeyFilesField = secretKeyFilesKey
wordsFieldKey NixPathField = nixPathKey

bytesFieldKey :: BytesField -> ByteString
bytesFieldKey SandboxBuildDirField = sandboxBuildDirKey
bytesFieldKey SandboxDevShmSizeField = sandboxDevShmSizeKey
bytesFieldKey SslCertFileField = sslCertFileKey
bytesFieldKey PastaPathField = pastaPathKey
bytesFieldKey BuildUsersGroupField = buildUsersGroupKey
bytesFieldKey StoreField = storeKey
bytesFieldKey BashPromptField = bashPromptKey
bytesFieldKey BashPromptPrefixField = bashPromptPrefixKey
bytesFieldKey BashPromptSuffixField = bashPromptSuffixKey
bytesFieldKey FlakeRegistryField = flakeRegistryKey
bytesFieldKey CommitLockFileSummaryField = commitLockFileSummaryKey

stringSetFieldKey :: StringSetField -> ByteString
stringSetFieldKey SandboxPathsField = sandboxPathsKey
stringSetFieldKey AllowedImpureHostDepsField = allowedImpureHostDepsKey
stringSetFieldKey ExtraPlatformsField = extraPlatformsKey

listFieldKey :: ListField -> ByteString
listFieldKey SubstitutersField = substitutersKey
listFieldKey TrustedKeysField = trustedKeysKey
listFieldKey AllowedUrisField = allowedUrisKey
listFieldKey TrustedSubstitutersField = trustedSubstitutersKey

-- | What a scalar setting holds, none for one no source has set whose
-- default only IO can find.
getScalar :: ScalarField -> NixConfig -> Maybe Word32
getScalar MaxCallDepthField = Just . ncMaxCallDepth
getScalar CoresField = ncCores
getScalar SubstitutionJobsField = Just . ncMaxSubstitutionJobs
getScalar DownloadAttemptsField = Just . ncDownloadAttempts
getScalar TarballTtlField = Just . ncTarballTtl
getScalar RetryDelayField = Just . ncRetryDelayMs
getScalar RateLimitedDelayField = Just . ncRateLimitedDelayMs
getScalar MaxRetryDelayField = Just . ncMaxRetryDelayMs

setScalar :: ScalarField -> Word32 -> NixConfig -> NixConfig
setScalar MaxCallDepthField v config = config {ncMaxCallDepth = v}
setScalar CoresField v config = config {ncCores = Just v}
setScalar SubstitutionJobsField v config = config {ncMaxSubstitutionJobs = v}
setScalar DownloadAttemptsField v config = config {ncDownloadAttempts = v}
setScalar TarballTtlField v config = config {ncTarballTtl = v}
setScalar RetryDelayField v config = config {ncRetryDelayMs = v}
setScalar RateLimitedDelayField v config = config {ncRateLimitedDelayMs = v}
setScalar MaxRetryDelayField v config = config {ncMaxRetryDelayMs = v}

-- | What a size setting holds.
getSize :: SizeField -> NixConfig -> Word64
getSize LogLinesField = ncLogLines

setSize :: SizeField -> Word64 -> NixConfig -> NixConfig
setSize LogLinesField v config = config {ncLogLines = v}

-- | What an @unsigned long@ setting holds.
getLong :: LongField -> NixConfig -> CULong
getLong ConnectTimeoutField = ncConnectTimeout
getLong StalledDownloadTimeoutField = ncStalledDownloadTimeout

setLong :: LongField -> CULong -> NixConfig -> NixConfig
setLong ConnectTimeoutField v config = config {ncConnectTimeout = v}
setLong StalledDownloadTimeoutField v config = config {ncStalledDownloadTimeout = v}

scalarFieldKey :: ScalarField -> ByteString
scalarFieldKey MaxCallDepthField = maxCallDepthKey
scalarFieldKey CoresField = coresKey
scalarFieldKey SubstitutionJobsField = substitutionJobsKey
scalarFieldKey DownloadAttemptsField = downloadAttemptsKey
scalarFieldKey TarballTtlField = tarballTtlKey
scalarFieldKey RetryDelayField = retryDelayKey
scalarFieldKey RateLimitedDelayField = rateLimitedDelayKey
scalarFieldKey MaxRetryDelayField = maxRetryDelayKey

sizeFieldKey :: SizeField -> ByteString
sizeFieldKey LogLinesField = logLinesKey

longFieldKey :: LongField -> ByteString
longFieldKey ConnectTimeoutField = connectTimeoutKey
longFieldKey StalledDownloadTimeoutField = stalledDownloadTimeoutKey

-- | What a setting of seconds holds.
getSeconds :: SecondsField -> NixConfig -> Int64
getSeconds BuildTimeoutField = ncBuildTimeout
getSeconds MaxSilentTimeField = ncMaxSilentTime

setSeconds :: SecondsField -> Int64 -> NixConfig -> NixConfig
setSeconds BuildTimeoutField v config = config {ncBuildTimeout = v}
setSeconds MaxSilentTimeField v config = config {ncMaxSilentTime = v}

secondsFieldKey :: SecondsField -> ByteString
secondsFieldKey BuildTimeoutField = buildTimeoutKey
secondsFieldKey MaxSilentTimeField = maxSilentTimeKey

boolFieldKey :: BoolField -> ByteString
boolFieldKey FallbackField = fallbackKey
boolFieldKey SubstituteField = substituteKey
boolFieldKey AlwaysAllowSubstitutesField = alwaysAllowSubstitutesKey
boolFieldKey RestrictEvalField = restrictEvalKey
boolFieldKey PureEvalField = pureEvalKey
boolFieldKey TraceVerboseField = traceVerboseKey
boolFieldKey UseRegistriesField = useRegistriesKey
boolFieldKey AllowImportFromDerivationField = allowImportFromDerivationKey
boolFieldKey TraceImportFromDerivationField = traceImportFromDerivationKey
boolFieldKey AllowDirtyField = allowDirtyKey
boolFieldKey WarnDirtyField = warnDirtyKey
boolFieldKey AllowDirtyLocksField = allowDirtyLocksKey
boolFieldKey TrustTarballsFromGitForgesField = trustTarballsFromGitForgesKey
boolFieldKey SandboxFallbackField = sandboxFallbackKey
boolFieldKey RequireDropGroupsField = requireDropGroupsKey
boolFieldKey FilterSyscallsField = filterSyscallsKey
boolFieldKey AllowNewPrivilegesField = allowNewPrivilegesKey
boolFieldKey UseXdgBaseDirectoriesField = useXdgBaseDirectoriesKey
boolFieldKey AcceptFlakeConfigField = acceptFlakeConfigKey
boolFieldKey DarwinLogSandboxViolationsField = darwinLogSandboxViolationsKey
boolFieldKey KeepFailedField = keepFailedKey
boolFieldKey AutoOptimiseStoreField = autoOptimiseStoreKey
boolFieldKey RetryJitterField = retryJitterKey
boolFieldKey RequireSigsField = requireSigsKey

-- | What a Boolean setting holds, none for one whose default only IO can
-- find while no source has set it.
getBool :: BoolField -> NixConfig -> Maybe Bool
getBool FallbackField = Just . ncFallback
getBool SubstituteField = Just . ncSubstitute
getBool AlwaysAllowSubstitutesField = Just . ncAlwaysAllowSubstitutes
getBool RestrictEvalField = Just . ncRestrictEval
getBool PureEvalField = Just . ncPureEval
getBool TraceVerboseField = Just . ncTraceVerbose
getBool UseRegistriesField = Just . ncUseRegistries
getBool AllowImportFromDerivationField = Just . ncAllowImportFromDerivation
getBool TraceImportFromDerivationField = Just . ncTraceImportFromDerivation
getBool AllowDirtyField = Just . ncAllowDirty
getBool WarnDirtyField = Just . ncWarnDirty
getBool AllowDirtyLocksField = Just . ncAllowDirtyLocks
getBool TrustTarballsFromGitForgesField = Just . ncTrustTarballsFromGitForges
getBool SandboxFallbackField = Just . ncSandboxFallback
getBool RequireDropGroupsField = ncRequireDropSupplementaryGroups
getBool FilterSyscallsField = Just . ncFilterSyscalls
getBool AllowNewPrivilegesField = Just . ncAllowNewPrivileges
getBool UseXdgBaseDirectoriesField = Just . ncUseXdgBaseDirectories
getBool AcceptFlakeConfigField = Just . ncAcceptFlakeConfig
getBool DarwinLogSandboxViolationsField = Just . ncDarwinLogSandboxViolations
getBool KeepFailedField = Just . ncKeepFailed
getBool AutoOptimiseStoreField = Just . ncAutoOptimiseStore
getBool RetryJitterField = Just . ncRetryJitter
getBool RequireSigsField = Just . ncRequireSigs

setBool :: BoolField -> Bool -> NixConfig -> NixConfig
setBool FallbackField v config = config {ncFallback = v}
setBool SubstituteField v config = config {ncSubstitute = v}
setBool AlwaysAllowSubstitutesField v config = config {ncAlwaysAllowSubstitutes = v}
setBool RestrictEvalField v config = config {ncRestrictEval = v}
setBool PureEvalField v config = config {ncPureEval = v}
setBool TraceVerboseField v config = config {ncTraceVerbose = v}
setBool UseRegistriesField v config = config {ncUseRegistries = v}
setBool AllowImportFromDerivationField v config = config {ncAllowImportFromDerivation = v}
setBool TraceImportFromDerivationField v config = config {ncTraceImportFromDerivation = v}
setBool AllowDirtyField v config = config {ncAllowDirty = v}
setBool WarnDirtyField v config = config {ncWarnDirty = v}
setBool AllowDirtyLocksField v config = config {ncAllowDirtyLocks = v}
setBool TrustTarballsFromGitForgesField v config = config {ncTrustTarballsFromGitForges = v}
setBool SandboxFallbackField v config = config {ncSandboxFallback = v}
setBool RequireDropGroupsField v config = config {ncRequireDropSupplementaryGroups = Just v}
setBool FilterSyscallsField v config = config {ncFilterSyscalls = v}
setBool AllowNewPrivilegesField v config = config {ncAllowNewPrivileges = v}
setBool UseXdgBaseDirectoriesField v config = config {ncUseXdgBaseDirectories = v}
setBool AcceptFlakeConfigField v config = config {ncAcceptFlakeConfig = v}
setBool DarwinLogSandboxViolationsField v config = config {ncDarwinLogSandboxViolations = v}
setBool KeepFailedField v config = config {ncKeepFailed = v}
setBool AutoOptimiseStoreField v config = config {ncAutoOptimiseStore = v}
setBool RetryJitterField v config = config {ncRetryJitter = v}
setBool RequireSigsField v config = config {ncRequireSigs = v}

getStringSet :: StringSetField -> NixConfig -> StringSetValue
getStringSet SandboxPathsField = ncSandboxPaths
getStringSet AllowedImpureHostDepsField = ncAllowedImpureHostDeps
getStringSet ExtraPlatformsField = ncExtraPlatforms

setStringSet :: StringSetField -> StringSetValue -> NixConfig -> NixConfig
setStringSet SandboxPathsField v config = config {ncSandboxPaths = v}
setStringSet AllowedImpureHostDepsField v config = config {ncAllowedImpureHostDeps = v}
setStringSet ExtraPlatformsField v config = config {ncExtraPlatforms = v}

-- | What a string setting holds, none for one no source has set whose
-- default only IO can find.
getBytes :: BytesField -> NixConfig -> Maybe ByteString
getBytes SandboxBuildDirField = Just . ncSandboxBuildDir
getBytes SandboxDevShmSizeField = Just . ncSandboxDevShmSize
getBytes SslCertFileField = ncSslCertFile
getBytes PastaPathField = ncPastaPath
getBytes BuildUsersGroupField = ncBuildUsersGroup
getBytes StoreField = ncStore
getBytes BashPromptField = Just . ncBashPrompt
getBytes BashPromptPrefixField = Just . ncBashPromptPrefix
getBytes BashPromptSuffixField = Just . ncBashPromptSuffix
getBytes FlakeRegistryField = Just . ncFlakeRegistry
getBytes CommitLockFileSummaryField = Just . ncCommitLockFileSummary

-- | Upstream's @Setting\<std::string\>@: the value as it reads, its tokens
-- joined by single spaces.
setBytes :: BytesField -> ByteString -> NixConfig -> NixConfig
setBytes SandboxBuildDirField v config = config {ncSandboxBuildDir = v}
setBytes SandboxDevShmSizeField v config = config {ncSandboxDevShmSize = v}
setBytes SslCertFileField v config = config {ncSslCertFile = Just v}
setBytes PastaPathField v config = config {ncPastaPath = Just v}
setBytes BuildUsersGroupField v config = config {ncBuildUsersGroup = Just v}
setBytes StoreField v config = config {ncStore = Just v}
setBytes BashPromptField v config = config {ncBashPrompt = v}
setBytes BashPromptPrefixField v config = config {ncBashPromptPrefix = v}
setBytes BashPromptSuffixField v config = config {ncBashPromptSuffix = v}
setBytes FlakeRegistryField v config = config {ncFlakeRegistry = v}
setBytes CommitLockFileSummaryField v config = config {ncCommitLockFileSummary = v}

-- | Upstream's Boolean spellings (@BaseSetting\<bool\>::parse@): anything
-- else is an error with upstream's wording, which names the setting alone,
-- as 'parseUnsignedSetting' does.
parseBool :: ByteString -> ByteString -> Either Text Bool
parseBool name value
  | value `elem` trueSpellings = Right True
  | value `elem` falseSpellings = Right False
  | otherwise = Left ("Boolean setting '" <> shownBytes name <> "' has invalid value '" <> shownBytes value <> "'")

trueSpellings, falseSpellings :: [ByteString]
trueSpellings = [canonicalTrue, "yes", "1"]
falseSpellings = [canonicalFalse, "no", "0"]

-- | The spellings upstream writes a Boolean setting's value in.
canonicalTrue, canonicalFalse :: ByteString
canonicalTrue = "true"
canonicalFalse = "false"

-- | Fold expanded assignments onto the default config, weakest first.
-- The caller orders them so the strongest source's assignments are last
-- (and so win).  A value a setting cannot take aborts the fold, as
-- upstream's @UsageError@ does.
resolveConfig :: [ConfigAssignment] -> Either Text NixConfig
resolveConfig = snd . resolveConfigWarnings

-- | 'resolveConfig', and the warnings upstream's @BaseSetting::set@ gives
-- as it applies each assignment, those before a refusal included: an
-- @experimental-features@ value's names it does not know, and a setting
-- an experimental feature gates, which is ignored when the feature is
-- not enabled by the assignments before it.
resolveConfigWarnings :: [ConfigAssignment] -> ([Text], Either Text NixConfig)
resolveConfigWarnings = applyWithWarnings defaultNixConfig

-- | Apply assignments onto a configuration in order, with the warnings
-- each gives ('resolveConfigWarnings').  The settings a feature gates so
-- far are those of the flake registries, of lock files and of what a flake
-- asks for, which @flakes@ gates.
applyWithWarnings :: NixConfig -> [ConfigAssignment] -> ([Text], Either Text NixConfig)
applyWithWarnings config [] = ([], Right config)
applyWithWarnings config (assignment@(ConfigAssignment name value) : rest) = case resolveName name of
  Just (setting, _)
    | Just key <- ofFlakes setting,
      not (featureEnabled flakesFeature (ncExperimentalFeatures config)) ->
        continue [ignored key flakesFeature] (Right config)
  Just (FeaturesSetting, _) -> continue (featureSetWarnings (parseFeatures value)) (applyAssignment config assignment)
  _ -> continue [] (applyAssignment config assignment)
  where
    continue said (Left refusal) = (said, Left refusal)
    continue said (Right applied) = first (said ++) (applyWithWarnings applied rest)
    ofFlakes = \case
      BytesSetting FlakeRegistryField -> Just flakeRegistryKey
      BytesSetting CommitLockFileSummaryField -> Just commitLockFileSummaryKey
      BoolSetting UseRegistriesField -> Just useRegistriesKey
      BoolSetting AllowDirtyLocksField -> Just allowDirtyLocksKey
      BoolSetting AcceptFlakeConfigField -> Just acceptFlakeConfigKey
      _ -> Nothing
    ignored key feature = "Ignoring setting '" <> TE.decodeUtf8 key <> "' because experimental feature '" <> featureName feature <> "' is not enabled"

-- ---------------------------------------------------------------------------
-- Settings a source set
-- ---------------------------------------------------------------------------

-- | The settings any source set, each by its own name (the name an alias
-- or an @extra-@ spelling resolves to).  Upstream's client sends a daemon
-- the settings that were set and none left at their defaults, so this is
-- what tells them apart.
newtype AssignedSettings = AssignedSettings (Set ByteString)
  deriving (Eq, Show)

-- | The records of two sets of assignments as the record of both.
instance Semigroup AssignedSettings where
  AssignedSettings earlier <> AssignedSettings later = AssignedSettings (Set.union earlier later)

-- | The settings a list of assignments sets.  An alias or an @extra-@
-- spelling counts as the setting itself, and a name this layer does not
-- know sets nothing.
assignedSettings :: [ConfigAssignment] -> AssignedSettings
assignedSettings assignments =
  AssignedSettings (Set.fromList [settingKey setting | ConfigAssignment name _ <- assignments, Just (setting, _) <- [resolveName name]])

-- | Whether the assignments set a setting, given by the setting's own name.
isAssigned :: ByteString -> AssignedSettings -> Bool
isAssigned key (AssignedSettings keys) = key `Set.member` keys

-- | The overrides a client sends a daemon: each setting a source set that
-- upstream's client sends from its store library or its file transfer,
-- under its own name and written as @nix.conf@ spells its value, so that
-- a daemon reads it back as the assignment it came from.  Only the
-- settings this module reads are sent: a store setting it does not read
-- (@builders@ and @http-connections@, for example) is not, whatever a
-- source says.  Left out too are the settings the @SetOptions@ message
-- carries as fields of its own, the ones upstream's client does not send
-- from its other configuration objects (the evaluator's, a command's, the
-- daemon command's), a setting upstream declares only on other systems
-- than the one this runs on (@sandbox-dev-shm-size@ on Linux alone, for
-- example), and a setting whose value only IO can find that no source
-- gave one.
--
-- A list is sent in full under its own name, as it resolved: upstream's
-- client sends a daemon the default and then the entries an @extra-@
-- assignment added to it, none merged and none dropped, and the
-- configuration holds the default ('defaultNixConfigFor'), so a list that
-- only @extra-@ assignments built, or whose @extra-@ assignments added
-- nothing, is sent with the host's defaults before its entries.  A
-- daemon at its defaults then keeps its default cache, cache.nixos.org on
-- Linux and macOS, and an untrusted client's added cache that the daemon
-- trusts passes the daemon's filter, which takes the plain @substituters@
-- name from such a client and refuses its @extra-@ spelling.
--
-- A set that keeps its default beside its own strings is sent as an
-- @extra-@ assignment of those strings alone, and not at all when it holds
-- none: its default (the sandbox shell the binary was built with, the
-- system paths of macOS, the systems the machine runs) is not held here,
-- so the default is the daemon's to apply.
storeSettingOverrides :: AssignedSettings -> NixConfig -> Map ByteString ByteString
storeSettingOverrides (AssignedSettings assigned) config =
  Map.fromList (mapMaybe override (Set.toAscList assigned))
  where
    override key = do
      (setting, _) <- resolveName key
      case carriage setting of
        Sent declared
          | declaredOn System.Info.os declared -> overrideOf config setting
          | otherwise -> Nothing
        InOptions -> Nothing
        ClientsOwn -> Nothing

-- | The name and value of a setting's override, if it has one.
overrideOf :: NixConfig -> Setting -> Maybe (ByteString, ByteString)
overrideOf config setting = case setting of
  ListSetting field -> Just (key, joinTokens (map TE.encodeUtf8 (getList field config)))
  WordsSetting field -> Just (key, joinTokens (getWords field config))
  BoolSetting field -> named (spellBool <$> getBool field config)
  ScalarSetting field -> named (spellNumber <$> getScalar field config)
  SizeSetting field -> named (Just (spellNumber (getSize field config)))
  LongSetting field -> named (Just (spellNumber (getLong field config)))
  SecondsSetting field -> named (Just (spellNumber (getSeconds field config)))
  ModeSetting -> named (renderSandboxMode <$> ncSandbox config)
  BytesSetting field -> named (getBytes field config)
  StringSetSetting field -> stringSetOverride key (getStringSet field config)
  AccessTokensSetting -> Nothing
  FeaturesSetting -> Nothing
  where
    key = settingKey setting
    named = fmap (key,)

-- | A set as an override: replacing the default, under the
-- setting's own name, and adding to it, under its @extra-@ name.
stringSetOverride :: ByteString -> StringSetValue -> Maybe (ByteString, ByteString)
stringSetOverride key (StringSetValue use strings) = case use of
  ReplacesDefault -> Just (key, joinTokens (Set.toAscList strings))
  KeepsDefault
    | Set.null strings -> Nothing
    | otherwise -> Just (extraPrefix <> key, joinTokens (Set.toAscList strings))

-- | The tokens of a value as upstream's @Strings@ and @StringSet@ settings
-- write them.
joinTokens :: [ByteString] -> ByteString
joinTokens = BS.intercalate valueSeparator

spellBool :: Bool -> ByteString
spellBool True = canonicalTrue
spellBool False = canonicalFalse

spellNumber :: (Show n) => n -> ByteString
spellNumber = BS8.pack . show

-- | How a setting reaches a daemon from a client.  Every setting this
-- module reads has one, so a setting added to it is classified before it
-- compiles ('carriage').
data Carriage
  = -- | As an override, from the systems upstream declares it on: a
    -- setting of upstream's store library or its file transfer.
    Sent !Declared
  | -- | As a field of the @SetOptions@ message, where upstream's client
    -- takes it out of its overrides: keep-failed, fallback, cores and
    -- substitute.
    InOptions
  | -- | Not at all: the client's own.  These are the settings of
    -- upstream's other configuration objects (the evaluator's, which says
    -- how deep calls nest, what an evaluation may reach, where a lookup
    -- path finds a file and whether an import from a derivation builds
    -- and traces; the fetchers', where the global flake registry is, how
    -- long a download is fresh, what becomes of a dirty work tree and the
    -- access tokens, which no daemon is told; the @develop@ command's
    -- prompt; the daemon command's, who it trusts and who may connect),
    -- and the two its client takes out of its overrides because they are
    -- its own: @experimental-features@, which a daemon ignores from a
    -- client, and @use-xdg-base-directories@, which places the client's
    -- default profile.  The @store@ setting is the client's own as well:
    -- what a daemon is sent for it depends on the command's flag and on
    -- @NIX_REMOTE@, which this module does not see, so the client sends it
    -- itself (@storeOverride@ in "Nix.Daemon.StoreChoice").
    ClientsOwn

-- | The systems upstream declares a setting on, by the names
-- 'System.Info.os' gives them.  Its client has the setting, and so sends
-- it, on those alone.
data Declared
  = -- | Every system.
    EverySystem
  | -- | Only these.
    OnlySystems ![String]
  | -- | Every system but these.
    EverySystemBut ![String]

-- | Whether a setting is declared on a system.
declaredOn :: String -> Declared -> Bool
declaredOn _ EverySystem = True
declaredOn os (OnlySystems systems) = os `elem` systems
declaredOn os (EverySystemBut systems) = os `notElem` systems

-- | The names 'System.Info.os' gives the systems a setting is declared
-- on or off.
linuxOs, freeBsdOs, darwinOs, windowsOs :: String
linuxOs = "linux"
freeBsdOs = "freebsd"
darwinOs = "darwin"
windowsOs = "mingw32"

-- | How a setting is carried, by an exhaustive match over each kind of
-- setting.
carriage :: Setting -> Carriage
carriage setting = case setting of
  ListSetting field -> listCarriage field
  WordsSetting field -> wordsCarriage field
  BoolSetting field -> boolCarriage field
  ScalarSetting field -> scalarCarriage field
  SizeSetting field -> sizeCarriage field
  LongSetting field -> longCarriage field
  SecondsSetting field -> secondsCarriage field
  ModeSetting -> everySystem
  BytesSetting field -> bytesCarriage field
  StringSetSetting field -> stringSetCarriage field
  AccessTokensSetting -> ClientsOwn
  FeaturesSetting -> ClientsOwn

-- | A setting of the store library or the file transfer, declared on every
-- system.
everySystem :: Carriage
everySystem = Sent EverySystem

listCarriage :: ListField -> Carriage
listCarriage SubstitutersField = everySystem
listCarriage TrustedKeysField = everySystem
listCarriage AllowedUrisField = ClientsOwn
listCarriage TrustedSubstitutersField = everySystem

wordsCarriage :: WordsField -> Carriage
wordsCarriage TrustedUsersField = ClientsOwn
wordsCarriage AllowedUsersField = ClientsOwn
wordsCarriage SecretKeyFilesField = everySystem
wordsCarriage NixPathField = ClientsOwn

-- | Upstream declares @require-drop-supplementary-groups@ on every system
-- but Windows, @filter-syscalls@ and @allow-new-privileges@ on Linux alone,
-- and @darwin-log-sandbox-violations@ on macOS alone.
boolCarriage :: BoolField -> Carriage
boolCarriage FallbackField = InOptions
boolCarriage SubstituteField = InOptions
boolCarriage AlwaysAllowSubstitutesField = everySystem
boolCarriage RestrictEvalField = ClientsOwn
boolCarriage PureEvalField = ClientsOwn
boolCarriage TraceVerboseField = ClientsOwn
boolCarriage UseRegistriesField = ClientsOwn
boolCarriage AllowImportFromDerivationField = ClientsOwn
boolCarriage TraceImportFromDerivationField = ClientsOwn
boolCarriage AllowDirtyField = ClientsOwn
boolCarriage WarnDirtyField = ClientsOwn
boolCarriage AllowDirtyLocksField = ClientsOwn
boolCarriage TrustTarballsFromGitForgesField = ClientsOwn
boolCarriage SandboxFallbackField = everySystem
boolCarriage RequireDropGroupsField = Sent (EverySystemBut [windowsOs])
boolCarriage FilterSyscallsField = Sent (OnlySystems [linuxOs])
boolCarriage AllowNewPrivilegesField = Sent (OnlySystems [linuxOs])
boolCarriage UseXdgBaseDirectoriesField = ClientsOwn
boolCarriage AcceptFlakeConfigField = ClientsOwn
boolCarriage DarwinLogSandboxViolationsField = Sent (OnlySystems [darwinOs])
boolCarriage KeepFailedField = InOptions
boolCarriage AutoOptimiseStoreField = everySystem
boolCarriage RetryJitterField = everySystem
boolCarriage RequireSigsField = everySystem

scalarCarriage :: ScalarField -> Carriage
scalarCarriage MaxCallDepthField = ClientsOwn
scalarCarriage CoresField = InOptions
scalarCarriage SubstitutionJobsField = everySystem
scalarCarriage DownloadAttemptsField = everySystem
scalarCarriage TarballTtlField = ClientsOwn
scalarCarriage RetryDelayField = everySystem
scalarCarriage RateLimitedDelayField = everySystem
scalarCarriage MaxRetryDelayField = everySystem

-- | How a size setting is carried.
sizeCarriage :: SizeField -> Carriage
sizeCarriage LogLinesField = everySystem

-- | How an @unsigned long@ setting is carried: both are the file
-- transfer's.
longCarriage :: LongField -> Carriage
longCarriage ConnectTimeoutField = everySystem
longCarriage StalledDownloadTimeoutField = everySystem

-- | How a setting of seconds is carried: @max-silent-time@ as a field of
-- the @SetOptions@ message, which upstream's client takes out of its
-- overrides, and @timeout@ as an override.
secondsCarriage :: SecondsField -> Carriage
secondsCarriage BuildTimeoutField = everySystem
secondsCarriage MaxSilentTimeField = InOptions

-- | Upstream declares @sandbox-build-dir@ on Linux and FreeBSD and
-- @sandbox-dev-shm-size@ on Linux alone.  @pasta-path@, which only the
-- Linux sandbox reads, is declared on Linux alone, so only a Linux client
-- sends it.  A Windows daemon builds as the accounts of the group its own
-- configuration names and ignores a client's @build-users-group@, so a
-- Windows client does not send it.
bytesCarriage :: BytesField -> Carriage
bytesCarriage SandboxBuildDirField = Sent (OnlySystems [linuxOs, freeBsdOs])
bytesCarriage SandboxDevShmSizeField = Sent (OnlySystems [linuxOs])
bytesCarriage SslCertFileField = everySystem
bytesCarriage PastaPathField = Sent (OnlySystems [linuxOs])
bytesCarriage BuildUsersGroupField = Sent (EverySystemBut [windowsOs])
bytesCarriage StoreField = ClientsOwn
bytesCarriage BashPromptField = ClientsOwn
bytesCarriage BashPromptPrefixField = ClientsOwn
bytesCarriage BashPromptSuffixField = ClientsOwn
bytesCarriage FlakeRegistryField = ClientsOwn
bytesCarriage CommitLockFileSummaryField = ClientsOwn

stringSetCarriage :: StringSetField -> Carriage
stringSetCarriage SandboxPathsField = everySystem
stringSetCarriage AllowedImpureHostDepsField = everySystem
stringSetCarriage ExtraPlatformsField = everySystem

-- | The name a setting is known by, which an alias and an @extra-@
-- spelling both resolve to.
settingKey :: Setting -> ByteString
settingKey setting = case setting of
  ListSetting field -> listFieldKey field
  WordsSetting field -> wordsFieldKey field
  BoolSetting field -> boolFieldKey field
  ScalarSetting field -> scalarFieldKey field
  SizeSetting field -> sizeFieldKey field
  LongSetting field -> longFieldKey field
  SecondsSetting field -> secondsFieldKey field
  ModeSetting -> sandboxKey
  BytesSetting field -> bytesFieldKey field
  StringSetSetting field -> stringSetFieldKey field
  AccessTokensSetting -> accessTokensKey
  FeaturesSetting -> experimentalFeaturesKey

-- ---------------------------------------------------------------------------
-- Messages
-- ---------------------------------------------------------------------------

-- | Bytes from a source as a message quotes them, for display only: their
-- UTF-8 reading, with U+FFFD where it fails.  Upstream writes the bytes
-- themselves; a message here is text.
shownBytes :: ByteString -> Text
shownBytes = TE.decodeUtf8Lenient

-- | What every error about the files themselves opens with (a syntax
-- error, a failed include, a path that is not absolute): the format's
-- name.  A setting's value error carries none, as upstream's does not.
configErrorPrefix :: Text
configErrorPrefix = "nix.conf: "

-- ---------------------------------------------------------------------------
-- Setting names and syntax
-- ---------------------------------------------------------------------------

substitutersKey, substitutersAlias :: ByteString
substitutersKey = "substituters"
substitutersAlias = "binary-caches"

trustedKeysKey, trustedKeysAlias :: ByteString
trustedKeysKey = "trusted-public-keys"
trustedKeysAlias = "binary-cache-public-keys"

-- | The settings that decide what a path copied into the store must be
-- signed by, beside @trusted-public-keys@.
secretKeyFilesKey, requireSigsKey :: ByteString
secretKeyFilesKey = "secret-key-files"
requireSigsKey = "require-sigs"

fallbackKey, fallbackAlias :: ByteString
fallbackKey = "fallback"
fallbackAlias = "build-fallback"

substituteKey, substituteAlias :: ByteString
substituteKey = "substitute"
substituteAlias = "build-use-substitutes"

coresKey, coresAlias :: ByteString
coresKey = "cores"
coresAlias = "build-cores"

logLinesKey :: ByteString
logLinesKey = "log-lines"

-- | The limits on a builder's time, each with its older name.
buildTimeoutKey, buildTimeoutAlias, maxSilentTimeKey, maxSilentTimeAlias :: ByteString
buildTimeoutKey = "timeout"
buildTimeoutAlias = "build-timeout"
maxSilentTimeKey = "max-silent-time"
maxSilentTimeAlias = "build-max-silent-time"

tarballTtlKey :: ByteString
tarballTtlKey = "tarball-ttl"

substitutionJobsKey, substitutionJobsAlias :: ByteString
substitutionJobsKey = "max-substitution-jobs"
substitutionJobsAlias = "substitution-max-jobs"

downloadAttemptsKey, downloadAttemptsAlias :: ByteString
downloadAttemptsKey = "filetransfer-retry-attempts"
downloadAttemptsAlias = "download-attempts"

-- | The settings of a transfer's wait before a retry, which upstream adds
-- at 2.36.0 (filetransfer.hh).
retryDelayKey, rateLimitedDelayKey, maxRetryDelayKey, retryJitterKey :: ByteString
retryDelayKey = "filetransfer-retry-delay"
rateLimitedDelayKey = "filetransfer-retry-delay-rate-limited"
maxRetryDelayKey = "filetransfer-retry-max-delay"
retryJitterKey = "filetransfer-retry-jitter"

-- | The settings of how long a transfer waits.
connectTimeoutKey, stalledDownloadTimeoutKey :: ByteString
connectTimeoutKey = "connect-timeout"
stalledDownloadTimeoutKey = "stalled-download-timeout"

-- | The name of the setting that says whether evaluation may build what a
-- path it reads needs, as 'isAssigned' takes it.
allowImportFromDerivationKey :: ByteString
allowImportFromDerivationKey = "allow-import-from-derivation"

allowedUrisKey, alwaysAllowSubstitutesKey, maxCallDepthKey, nixPathKey, pureEvalKey, restrictEvalKey, traceImportFromDerivationKey, traceVerboseKey :: ByteString
allowedUrisKey = "allowed-uris"
nixPathKey = "nix-path"
alwaysAllowSubstitutesKey = "always-allow-substitutes"
maxCallDepthKey = "max-call-depth"
pureEvalKey = "pure-eval"
restrictEvalKey = "restrict-eval"
traceImportFromDerivationKey = "trace-import-from-derivation"
traceVerboseKey = "trace-verbose"

-- | The settings of a dirty Git work tree's fetch.
allowDirtyKey, warnDirtyKey :: ByteString
allowDirtyKey = "allow-dirty"
warnDirtyKey = "warn-dirty"

-- | The settings of a flake's lock file.
allowDirtyLocksKey, commitLockFileSummaryKey, commitLockFileSummaryAlias :: ByteString
allowDirtyLocksKey = "allow-dirty-locks"
commitLockFileSummaryKey = "commit-lock-file-summary"
commitLockFileSummaryAlias = "commit-lockfile-summary"

-- | Whether a forge's archive of a commit is trusted to be that commit's.
trustTarballsFromGitForgesKey :: ByteString
trustTarballsFromGitForgesKey = "trust-tarballs-from-git-forges"

sandboxKey, sandboxFallbackKey, sandboxPathsKey, sandboxBuildDirKey, sandboxDevShmSizeKey, requireDropGroupsKey, sslCertFileKey :: ByteString
sandboxKey = "sandbox"
sandboxFallbackKey = "sandbox-fallback"
sandboxPathsKey = "sandbox-paths"
sandboxBuildDirKey = "sandbox-build-dir"
sandboxDevShmSizeKey = "sandbox-dev-shm-size"
requireDropGroupsKey = "require-drop-supplementary-groups"
sslCertFileKey = "ssl-cert-file"

-- | The settings of what a Linux builder is held to besides its sandbox
-- ("Nix.Builder.Protection").
filterSyscallsKey, allowNewPrivilegesKey :: ByteString
filterSyscallsKey = "filter-syscalls"
allowNewPrivilegesKey = "allow-new-privileges"

-- | The setting naming the program through which a fixed-output build in
-- the Linux sandbox reaches the network ("Nix.Builder.Sandbox").
pastaPathKey :: ByteString
pastaPathKey = "pasta-path"

useXdgBaseDirectoriesKey :: ByteString
useXdgBaseDirectoriesKey = "use-xdg-base-directories"

-- | Upstream's name for the group whose members builds run as.
buildUsersGroupKey :: ByteString
buildUsersGroupKey = "build-users-group"

-- | Upstream's name for the setting that names the store commands use.
storeKey :: ByteString
storeKey = "store"

-- | The daemon's settings: who it trusts and who may connect, and the
-- substituters an untrusted client may ask for, with that setting's older
-- name.
trustedUsersKey, allowedUsersKey, trustedSubstitutersKey, trustedSubstitutersAlias :: ByteString
trustedUsersKey = "trusted-users"
allowedUsersKey = "allowed-users"
trustedSubstitutersKey = "trusted-substituters"
trustedSubstitutersAlias = "trusted-binary-caches"

-- | The settings of a @develop@ shell's prompt (@DevelopSettings@ in
-- develop.cc).
bashPromptKey, bashPromptPrefixKey, bashPromptSuffixKey :: ByteString
bashPromptKey = "bash-prompt"
bashPromptPrefixKey = "bash-prompt-prefix"
bashPromptSuffixKey = "bash-prompt-suffix"

-- | The setting naming the global flake registry, one of libfetchers'
-- settings (fetch-settings.hh at 2.36.0), which the @flakes@ feature
-- gates.
flakeRegistryKey :: ByteString
flakeRegistryKey = "flake-registry"

useRegistriesKey :: ByteString
useRegistriesKey = "use-registries"

-- | Whether the settings a flake asks for are used without asking.
acceptFlakeConfigKey :: ByteString
acceptFlakeConfigKey = "accept-flake-config"

-- | Upstream's default @flake-registry@ (2.24.14 and 2.36.0).
defaultFlakeRegistry :: ByteString
defaultFlakeRegistry = "https://channels.nixos.org/flake-registry.json"

allowedImpureHostDepsKey, darwinLogSandboxViolationsKey :: ByteString
allowedImpureHostDepsKey = "allowed-impure-host-deps"
darwinLogSandboxViolationsKey = "darwin-log-sandbox-violations"

extraPlatformsKey :: ByteString
extraPlatformsKey = "extra-platforms"

-- | The setting of the tokens a private repository is fetched with.
accessTokensKey :: ByteString
accessTokensKey = "access-tokens"

experimentalFeaturesKey :: ByteString
experimentalFeaturesKey = "experimental-features"

-- | The setting for what a build that fails leaves, which upstream gives no
-- other name.
keepFailedKey :: ByteString
keepFailedKey = "keep-failed"

-- | The setting for whether the store optimises each path it adds, which
-- upstream gives no other name.
autoOptimiseStoreKey :: ByteString
autoOptimiseStoreKey = "auto-optimise-store"

-- | Upstream's older names for @sandbox@ and @sandbox-paths@
-- (the aliases of @sandboxMode@ and @sandboxPaths@ in globals.hh at
-- 2.24.9, local-settings.hh from 2.34.9).
sandboxAliases, sandboxPathsAliases :: [ByteString]
sandboxAliases = ["build-use-chroot", "build-use-sandbox"]
sandboxPathsAliases = ["build-chroot-dirs", "build-sandbox-paths"]

extraPrefix :: ByteString
extraPrefix = "extra-"

assignEq :: ByteString
assignEq = "="

plusSign :: ByteString
plusSign = "+"

includeDirective, bangIncludeDirective :: ByteString
includeDirective = "include"
bangIncludeDirective = "!include"

commentChar :: Char
commentChar = '#'

-- | The byte order mark of a text in UTF-8.
utf8Mark :: ByteString
utf8Mark = "\xEF\xBB\xBF"

-- | What a value's tokens are joined with, as upstream's
-- @concatStringsSep(" ", ...)@ joins them.
valueSeparator :: ByteString
valueSeparator = " "
