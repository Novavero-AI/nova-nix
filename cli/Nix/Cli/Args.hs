{-# LANGUAGE LambdaCase #-}

-- | The command line's grammar: the argument vector parsed into the
-- command to run and the flags that shape it.
--
-- What each command and flag means is documented in "Nix.Cli.Reference",
-- which @--help@ prints.  The test suite checks every flag that reference
-- lists against this parser: each command listed for a flag accepts it,
-- and the flag takes the values its entry names, and none when it names
-- none.  The parser also accepts some flags where they have no effect,
-- such as @--strict@ before @build@, which the reference does not list.
module Nix.Cli.Args
  ( CliOpts (..),
    Command (..),
    PcCommand (..),
    RegistryCommand (..),
    OutputKind (..),
    ValueOutput (..),
    storeFlagOf,
    Target (..),
    Source (..),
    Attribute (..),
    namesFlake,
    commandTarget,
    PurityFlag (..),
    flakeByDefault,
    evaluatesPurelyByDefault,
    AutoArg (..),
    OutLink (..),
    outLinkFor,
    numberedLink,
    unsuffixedOutput,
    outputSelector,
    DevelopArgs (..),
    DevEnvFormat (..),
    TrustFormat (..),
    ShownDerivations (..),
    InitArgs (..),
    PushArgs (..),
    StoreAddArgs (..),
    StoreGcMode (..),
    ProfileSelection (..),
    PackageSelection (..),
    PackageMatcher (..),
    UpgradeUse (..),
    ListFormat (..),
    JsonLayout (..),
    parseArgs,
    parseArgsMatching,
    commandQuestion,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (unless, (<=<))
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Int (Int64)
import Data.List (intercalate, isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import Nix.Builder.Sandbox (SandboxMode (..))
import Nix.Cli.Flake (FlakeCommand, evaluatesOutputs, flakeArgument, flakeCommands, flakeLocker)
import Nix.Cli.JsonLayout (JsonLayout (..), layoutFlag)
import Nix.Cli.Locking (LockFlag, Locker (UsesFlake), lockFlag)
import Nix.Cli.RegistryFlag (RegistryFlag, registryFlag)
import Nix.Cli.Self.Plan (Audience (..), Confirmation (..), DaemonPart (..), EncryptAsked (..), Scope (..), StoreFate (..), StorePart (..))
import qualified Nix.Config as Config
import Nix.Daemon.Listen (TrustOverride (..))
import Nix.Daemon.Protocol (ContentAddressMethod (..))
import Nix.Daemon.StoreChoice (StoreFlag (..))
import Nix.Develop.Shell (EnvironmentBase (..), NameMatching, nameMatchingFor, sameVariable)
import Nix.Eval.Print (XmlLocations (..))
import Nix.Flake.Registry (RegistryEntry)
import Nix.Hash (FileIngestionMethod (..), parseHashAlgo, sha256Algo)
import Nix.Host (currentHost)
import Nix.Init (Overwrite (..))
import Nix.Pc.Compare (HandChanges (..))
import Nix.Profile.Generation (Changes (..))
import Nix.Refusal (Refusal)
import Nix.SearchPath (NixPathFlag (..))
import Nix.Store.Import (SourceMethod (..), parseSourceMethod)
import Text.Read (readMaybe)

-- | Parsed CLI options.
data CliOpts = CliOpts
  { -- | The @-I@ and @--include@ entries, as the command line spells
    -- them: their bytes are taken where the search path is built, so a
    -- byte with no UTF-8 reading names what it names.
    optIncludes :: ![String],
    -- | The flags that set the @nix-path@ setting, @--nix-path@ and
    -- @--extra-nix-path@, in the order given, each value as the command
    -- line spells it.
    optNixPathFlags :: ![NixPathFlag String],
    -- | @--arg@ and @--argstr@: what a function the target evaluates to
    -- is called with, by name as the command line spells it.  A later
    -- flag for a name replaces an earlier one, as upstream's
    -- @insert_or_assign@ does (in the @--arg@ and @--argstr@ handlers of the
    -- @MixEvalArgs@ constructor, common-eval-args.cc).
    optAutoArgs :: !(Map String AutoArg),
    optStrict :: !Bool,
    -- | What @eval@ prints the value as: the last of @--aterm@, @--raw@,
    -- @--xml@ and @--json@ given.
    optOutput :: !OutputKind,
    -- | Whether @--xml@ writes the source position of an attribute and
    -- of a function: on, unless @--no-location@ is given.
    optLocations :: !XmlLocations,
    -- | The store the command uses, as @--store@ spells it: @auto@,
    -- @daemon@, @unix:\/\/PATH@, @local@ or a store directory.  It
    -- overrides the @store@ setting and @NIX_REMOTE@, and is read as the
    -- store by the commands that open it ("Nix.Daemon.StoreChoice").
    optStore :: !(Maybe FilePath),
    -- | Binary cache URL to substitute from before building.
    optSubstituter :: !(Maybe String),
    -- | A public key (@name:base64@) trusted for every substituter's
    -- signatures, the configured ones included.
    optTrustedKey :: !(Maybe String),
    -- | @SYSTEM=PATH@ launchers for derivations this machine cannot execute
    -- directly, e.g. @x86_64-windows=/path/to/wine@.
    optExecWrappers :: ![String],
    -- | @--restrict-eval@: upstream's restrict-eval, turned on for this run.
    optRestrictEval :: !Bool,
    -- | The last of @--pure-eval@ and @--impure@ given: each assigns
    -- upstream's pure-eval as it is read, so the later one stands.
    optPurity :: !PurityFlag,
    -- | @--accept-flake-config@ or @--no-accept-flake-config@, the last
    -- given: upstream's @accept-flake-config@ on this run.
    optAcceptFlakeConfig :: !(Maybe Bool),
    -- | The flags that say how a flake is locked, in the order given.
    optLockFlags :: ![LockFlag],
    -- | The flags that map flakes to others, in the order given.
    optRegistryFlags :: ![RegistryFlag],
    -- | The registry entries those flags come to: none as the command line is
    -- parsed, since reading them takes the disk, and for a flake's inputs a
    -- fetch ("Command.Registries").
    optRegistryEntries :: ![RegistryEntry],
    -- | @--trace-verbose@: upstream's trace-verbose, turned on for this run.
    optTraceVerbose :: !Bool,
    -- | @--no-allow-import-from-derivation@: upstream's
    -- allow-import-from-derivation, turned off for this run.
    optNoAllowImportFromDerivation :: !Bool,
    -- | @--fallback@: upstream's fallback, turned on for this run.
    optFallback :: !Bool,
    -- | @--keep-failed@ or @-K@: upstream's keep-failed, turned on for this
    -- run.
    optKeepFailed :: !Bool,
    -- | @--check@: the build checks its derivation, as @nix-build --check@
    -- does.
    optCheck :: !Bool,
    -- | @--read-write-mode@: @eval@ writes what evaluation makes to the
    -- store and builds or substitutes what a path's context names, as
    -- @nix-instantiate --eval --read-write-mode@ does; without it, eval
    -- realises those with every substitution refused.
    optReadWriteMode :: !Bool,
    -- | @--sandbox@, @--no-sandbox@ or @--relaxed-sandbox@, the last given:
    -- upstream's @sandbox@ on this run.
    optSandbox :: !(Maybe SandboxMode),
    -- | @--substitute@ or @--no-substitute@, the last given: upstream's
    -- @substitute@ on this run.
    optSubstitute :: !(Maybe Bool),
    -- | The seconds the last @--timeout@ given sets upstream's @timeout@ to
    -- on this run ('Config.parseSecondsFlag').
    optTimeout :: !(Maybe Int64),
    -- | The seconds the last @--max-silent-time@ given sets upstream's
    -- @max-silent-time@ to on this run.
    optMaxSilentTime :: !(Maybe Int64),
    -- | Each @--extra-experimental-features@ value, in order: features
    -- turned on for this run beside those the configuration turns on.
    optExtraExperimentalFeatures :: ![String],
    optCommand :: !Command
  }
  deriving (Eq, Show)

-- | What @eval@ prints: the last of @--aterm@, @--raw@, @--xml@ and
-- @--json@ given, or the value.
data OutputKind
  = -- | The value, as the 'ValueOutput' says.
    OutputValue !ValueOutput
  | -- | @--aterm@: the @.drv@ ATerm of the derivation the value is, in
    -- place of the value.
    OutputAterm
  deriving (Eq, Show)

-- | What @eval@ prints a value as.
data ValueOutput
  = -- | The value as @nix-instantiate --eval@ prints it.
    AsPrinted
  | -- | @--raw@: the value as a string, with no newline after it.
    AsRaw
  | -- | @--xml@: the value as an XML document.
    AsXml
  | -- | @--json@: the value as JSON.
    AsJson
  deriving (Eq, Show)

-- | The command an invocation runs.
data Command
  = -- | @eval@: evaluate the target and print its value, or under
    -- @--aterm@ the ATerm of the derivation it evaluates to.
    CmdEval !Target
  | -- | @build@: build the target's derivation and link its output as the
    -- link says.  With @--dry-run@ it says what it would build and
    -- download, and does neither.
    CmdBuild !Target !OutLink !Changes
  | -- | @bundle@: build the target's derivation and make a folder of its
    -- output that runs without a store, at the path when one is given.
    CmdBundle !Target !(Maybe FilePath)
  | -- | @instantiate@: write the target's derivations to the store and
    -- print their @.drv@ paths, each linked from a root the path after
    -- @--add-root@ names, as the command line spells it, when one is given.
    CmdInstantiate !Target !(Maybe FilePath)
  | -- | @develop@: start a shell with the build environment of the
    -- target's derivation.
    CmdDevelop !Target !DevelopArgs
  | -- | @print-dev-env@: print that environment, with JSON laid out as
    -- the layout says.
    CmdPrintDevEnv !Target !DevEnvFormat !JsonLayout
  | -- | @trust@: report what the closure of the target's derivation relies
    -- on, in the format given, with JSON laid out as the layout says.
    CmdTrust !Target !TrustFormat !JsonLayout
  | -- | @derivation show@: print the derivations the selection names, for
    -- the target's derivation, as JSON laid out as the layout says.
    CmdDerivationShow !Target !ShownDerivations !JsonLayout
  | -- | @flake@: what is asked of a flake itself.
    CmdFlake !FlakeCommand
  | CmdPush !PushArgs
  | -- | @store add@: add the file system object at a path to the store, as
    -- the arguments say, or the refusal of the first flag value that is
    -- not valid, which ends the command line there, as upstream refuses a
    -- value as it reads the flag.  Some of its words depend on the
    -- experimental features a configuration enables ('Refusal').
    CmdStoreAdd !(Either Refusal StoreAddArgs)
  | -- | @store add-fixed@: add the file system object at each path given,
    -- as the command line spells it, under its base name, as the path the
    -- algorithm given, as the command line spells it, makes of its bytes,
    -- or under @--recursive@ of its NAR.
    CmdStoreAddFixed !FileIngestionMethod !String ![String]
  | CmdStoreDelete ![String]
  | -- | @store gc@: collect, or with a flag only list.
    CmdStoreGc !StoreGcMode
  | -- | @store optimise@: hard-link the identical files of the store.
    CmdStoreOptimise
  | -- | @profile add@: add the target's derivation, built, or a store
    -- path a file argument leads to, to a profile, with the priority
    -- @--priority@ gives, as the command line spells it.
    CmdProfileAdd !Target !ProfileSelection !(Maybe String)
  | -- | @profile remove@: take what the selection selects off a profile.
    CmdProfileRemove !ProfileSelection !PackageSelection
  | -- | @profile upgrade@: look for what the selection selects in the flakes
    -- it was added from, as they are now, and do with what there is to
    -- upgrade what is said.
    CmdProfileUpgrade !ProfileSelection !PackageSelection !UpgradeUse
  | -- | @profile list@: print what a profile holds.
    CmdProfileList !ProfileSelection !ListFormat
  | -- | @profile history@: print a profile's generations and what
    -- changed in each.
    CmdProfileHistory !ProfileSelection
  | -- | @profile rollback@: switch a profile to the generation before the
    -- current one, or to the one @--to@ names, each @--to@ as the command
    -- line spells it, in order.
    CmdProfileRollback !ProfileSelection ![String] !Changes
  | -- | @profile wipe-history@: delete a profile's generations but the
    -- current one, or with @--older-than@, as the command line spells its
    -- age, those older than that but the newest of them.
    CmdProfileWipeHistory !ProfileSelection !(Maybe String) !Changes
  | -- | @registry@: a command on the flake registries.
    CmdRegistry !RegistryCommand
  | -- | @key generate-secret@: print a new secret key with the name
    -- @--key-name@ gives, as the command line spells it.
    CmdKeyGenerateSecret !String
  | -- | @key convert-secret-to-public@: print the public key of the
    -- secret key on standard input.
    CmdKeyConvertSecretToPublic
  | -- | @daemon@: serve the store to clients over a socket, trusting them
    -- as the override says, at the socket path given, as the command line
    -- spells it, or the default one.
    CmdDaemon !TrustOverride !(Maybe String)
  | -- | @daemon install@: register the daemon as a Windows service for
    -- the selected store and make the build accounts, as many as the counts
    -- given, as the command line spells them: the first for builds that are
    -- not fixed-output, the second for fixed-output builds.  Where one is not
    -- given, the accounts that are there stay, and more are made where there
    -- are fewer than the default.  The counts are checked when the command
    -- runs.  With @--dry-run@ it makes the checks and changes nothing.
    CmdDaemonInstall !(Maybe String) !(Maybe String) !(Maybe Word32) !Changes
  | -- | @daemon uninstall@: remove that service, handing back the store it
    -- serves or, with @--store@ on Windows, the one that flag names; on Linux
    -- the store goes to the user with the id @--owner@ names.  With
    -- @--dry-run@ it makes the checks and changes nothing.
    CmdDaemonUninstall !(Maybe Word32) !Changes
  | -- | @daemon grant-devices@: what the Windows service @nova-nix-devices@
    -- runs, which gives a build's container the access to the null device
    -- and the mount point manager.  It takes no other argument.
    CmdDaemonGrantDevices
  | -- | @init@: write the @default.nix@ of the project in a folder.
    CmdInit !InitArgs
  | -- | @pc@: a command on the signed-in user's own settings.
    CmdPc !PcCommand
  | -- | @self upgrade@: exchange the install that nova-nix runs from for another
    -- release, the one named, as the command line spells it, or the newest.
    -- With @--dry-run@ it says what it would change.
    CmdSelfUpgrade !(Maybe String) !Changes
  | -- | @self install [--daemon | --store-only] [--encrypt] [--yes]
    -- [--dry-run]@: install the release the program is part of, or set up the
    -- store alone, asking first unless @--yes@ is given.
    CmdSelfInstall !Scope !EncryptAsked !Confirmation !Changes
  | -- | @self install --store-only [--encrypt] --owner UID@ and @self
    -- uninstall --remove-store --owner UID@: root's part on macOS, for the
    -- user with this id.
    CmdSelfStorePart !StorePart !Word32 !Confirmation !Changes
  | -- | @self install --daemon [--encrypt] --owner UID@ and @self uninstall
    -- --daemon [--remove-store] --owner UID@: root's part on Linux and macOS,
    -- for the store of the user with this id.
    CmdSelfDaemonPart !DaemonPart !Word32 !Confirmation !Changes
  | -- | @self uninstall [--daemon] [--remove-store] [--yes] [--dry-run]@:
    -- remove the install for one user, or with @--daemon@ for every user,
    -- asking first unless @--yes@ is given.
    CmdSelfUninstall !Audience !StoreFate !Confirmation !Changes
  | -- | No command given.  Usage on stderr, non-zero: a bare invocation
    -- is a usage error, and a caller testing the exit status must see one.
    CmdUsage
  | -- | @--help@.  The same text on stdout, zero: it is a request that
    -- succeeded, and pipeable without redirecting stderr.
    CmdHelp
  | CmdVersion
  deriving (Eq, Show)

-- | For a command that asks before it changes anything, whether it was told
-- not to.  A dry run changes nothing and asks nothing.
commandQuestion :: Command -> Maybe Confirmation
commandQuestion = \case
  CmdSelfInstall _ _ confirmation MakeChanges -> Just confirmation
  CmdSelfStorePart _ _ confirmation MakeChanges -> Just confirmation
  CmdSelfDaemonPart _ _ confirmation MakeChanges -> Just confirmation
  CmdSelfUninstall _ _ confirmation MakeChanges -> Just confirmation
  _ -> Nothing

-- | What @init@ is given.
data InitArgs = InitArgs
  { -- | Whether a @default.nix@ that is there is replaced.
    iaOverwrite :: !Overwrite,
    -- | The commit of the package set to pin, as it is given.
    iaSetCommit :: !(Maybe String),
    -- | What each @-D@ gives, as it is given.
    iaDefinitions :: ![String],
    -- | The project's folder, the working directory given none.
    iaFolder :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | A command on the signed-in user's own settings.  Each file of settings is
-- the one named, or else the one in the user's own folder.  With @--dry-run@ a
-- command says what it would change, and changes nothing.
data PcCommand
  = PcSwitch !HandChanges !(Maybe FilePath) !Changes
  | -- | The value of @--to@ is read when the command runs, as @profile
    -- rollback@'s is.
    PcRollback !HandChanges !(Maybe String) !Changes
  | PcHistory
  | PcRemove !HandChanges !Changes
  deriving (Eq, Show)

-- | A command on the flake registries, each flake reference as the command
-- line spells it.
data RegistryCommand
  = -- | @registry list@: print each registry's entries.
    RegistryList
  | -- | @registry add@: map the first reference to the second in the file
    -- @--registry@ names, or else in the user's registry.
    RegistryAdd !(Maybe FilePath) !String !String
  | -- | @registry remove@: take what maps the reference out of that file.
    RegistryRemove !(Maybe FilePath) !String
  | -- | @registry pin@: map the first reference to what the second names now,
    -- or the first itself where there is no second, in that file.
    RegistryPin !(Maybe FilePath) !String !(Maybe String)
  | -- | @registry resolve@: print what each reference names once every
    -- registry has been consulted.
    RegistryResolve ![String]
  deriving (Eq, Show)

-- | How a command's @--store@ flag sets the @store@ setting, which only a
-- command that reaches a daemon makes use of.  @develop@, @print-dev-env@,
-- @derivation show@, @store add@ and the profile commands that change a
-- profile model upstream's @nix@ command, whose flag is the one every
-- setting has ('SettingFlag').  The rest take it as a value alone
-- ('ValueFlag'): @eval@, @instantiate@ and @build@ model @nix-instantiate@
-- and @nix-build@, @bundle@ builds as @build@ does, and @store add-fixed@
-- models @nix-store --add-fixed@, whose flag does not mark the setting, and
-- the others reach no daemon or have no upstream command.
storeFlagOf :: Command -> StoreFlag
storeFlagOf (CmdDevelop {}) = SettingFlag
storeFlagOf (CmdPrintDevEnv {}) = SettingFlag
storeFlagOf (CmdDerivationShow {}) = SettingFlag
storeFlagOf (CmdFlake {}) = SettingFlag
storeFlagOf (CmdStoreAdd {}) = SettingFlag
storeFlagOf (CmdProfileAdd {}) = SettingFlag
storeFlagOf (CmdProfileRemove {}) = SettingFlag
storeFlagOf (CmdProfileUpgrade {}) = SettingFlag
storeFlagOf (CmdEval {}) = ValueFlag
storeFlagOf (CmdInstantiate {}) = ValueFlag
storeFlagOf (CmdBuild {}) = ValueFlag
storeFlagOf (CmdBundle {}) = ValueFlag
storeFlagOf (CmdTrust {}) = ValueFlag
storeFlagOf (CmdPush {}) = ValueFlag
storeFlagOf (CmdStoreAddFixed {}) = ValueFlag
storeFlagOf (CmdStoreDelete {}) = ValueFlag
storeFlagOf (CmdStoreGc {}) = ValueFlag
storeFlagOf CmdStoreOptimise = ValueFlag
storeFlagOf (CmdProfileList {}) = ValueFlag
storeFlagOf (CmdProfileHistory {}) = ValueFlag
storeFlagOf (CmdProfileRollback {}) = ValueFlag
storeFlagOf (CmdProfileWipeHistory {}) = ValueFlag
storeFlagOf (CmdRegistry {}) = ValueFlag
storeFlagOf (CmdKeyGenerateSecret {}) = ValueFlag
storeFlagOf CmdKeyConvertSecretToPublic = ValueFlag
storeFlagOf (CmdDaemon {}) = ValueFlag
storeFlagOf (CmdDaemonInstall {}) = ValueFlag
storeFlagOf (CmdDaemonUninstall {}) = ValueFlag
storeFlagOf CmdDaemonGrantDevices = ValueFlag
storeFlagOf (CmdInit {}) = ValueFlag
storeFlagOf (CmdPc {}) = ValueFlag
storeFlagOf (CmdSelfUpgrade {}) = ValueFlag
storeFlagOf (CmdSelfUninstall {}) = ValueFlag
storeFlagOf (CmdSelfInstall {}) = ValueFlag
storeFlagOf (CmdSelfStorePart {}) = ValueFlag
storeFlagOf (CmdSelfDaemonPart {}) = ValueFlag
storeFlagOf CmdUsage = ValueFlag
storeFlagOf CmdHelp = ValueFlag
storeFlagOf CmdVersion = ValueFlag

-- | What a command evaluates: what a source evaluates to, or what is at an
-- attribute path in that when one is given, as the command line spells it.
data Target
  = -- | A source that the argument, @--expr@ or a command's default gives.  A
    -- file may be a store path here, or a link to one, which some commands
    -- take as it is.
    FromSource !Source !(Maybe Attribute)
  | -- | The source that @--file@ names, which is evaluated whatever it is, and
    -- never purely.
    FromFile !Source !(Maybe Attribute)
  | -- | An output of a flake, named by the flake's reference, the attribute
    -- after a @#@ and the outputs after a @^@, as the command line spells
    -- them.
    FromFlake !String
  deriving (Eq, Show)

-- | An attribute path to select, as the command line spells it.
data Attribute
  = -- | What @-A@ gives, which is a path alone.
    AttributeFlag !String
  | -- | The argument beside @--file@ or @--expr@, as upstream's @nix@ commands
    -- read one: outputs may follow the path after a @^@, and a dot is the whole
    -- value.
    AttributeArgument !String
  deriving (Eq, Show)

-- | Where a command's expression comes from.  A name or an expression is
-- the argument as 'System.Environment.getArgs' gave it, whose bytes the
-- command reads ("Nix.Environment"'s @argumentBytes@), as upstream reads
-- the bytes it was given.
data Source
  = -- | A @.nix@ file, or a directory standing for its @default.nix@, as
    -- upstream's @resolveExprPath@ reads one (eval.cc).  Relative paths
    -- inside it resolve beside the file.
    TargetFile !FilePath
  | -- | @\<NAME\>@: the file the search path finds for the name, found
    -- and read as @import \<NAME\>@ in an expression finds and reads it.
    TargetSearchPath !String
  | -- | An inline expression.  Relative paths inside it resolve against the
    -- working directory, since there is no file to sit beside.
    TargetExpr !String
  | -- | @-@: the expression read from standard input, to its end, as
    -- upstream reads one given @-@ (@main_nix_instantiate@ in
    -- nix-instantiate.cc, @main_nix_build@ in nix-build.cc, and
    -- @SourceExprCommand::parseInstallables@ in installables.cc for
    -- @--file -@, at 2.36.0).  Relative paths inside it resolve against
    -- the working directory, as for an inline expression.
    TargetStdin
  deriving (Eq, Show)

-- | What an argument that names a target names.
data Named = NamedSource !Source | NamedFlake !String

-- | The file @nix-instantiate@ reads given no file and no @--expr@
-- (nix-instantiate.cc at 2.36.0): what @eval@ and @instantiate@ read
-- given no target.
instantiatedByDefault :: Source
instantiatedByDefault = TargetFile "./default.nix"

-- | What @nix-build@ builds given no target, the working directory, so
-- its @default.nix@ (nix-build.cc at 2.36.0): what @build@, @bundle@ and
-- @trust@ read given none.
builtByDefault :: Source
builtByDefault = TargetFile "."

-- | The flake in the working directory, or the one above it that the
-- directory is part of.
flakeByDefault :: String
flakeByDefault = "."

-- | What a command reads given no target.  @develop@, @print-dev-env@,
-- @derivation show@ and @profile add@ model @nix@ commands, which read the
-- flake of the working directory, and the others model commands that read a
-- file there.
namedByDefault :: TargetCommand -> Named
namedByDefault kind = case kind of
  EvaluatesTarget -> NamedSource instantiatedByDefault
  BuildsTarget -> NamedSource builtByDefault
  BundlesTarget -> NamedSource builtByDefault
  TrustsTarget -> NamedSource builtByDefault
  InstantiatesTarget -> NamedSource instantiatedByDefault
  DevelopsTarget -> NamedFlake flakeByDefault
  PrintsDevEnv -> NamedFlake flakeByDefault
  ShowsDerivation -> NamedFlake flakeByDefault
  AddsToProfile -> NamedFlake flakeByDefault

-- | The flag that gives a source.
data SourceFlag = FileFlag | ExprFlag
  deriving (Eq)

-- | What a command evaluates of a source that a flag gives.
flaggedTarget :: SourceFlag -> Source -> Maybe Attribute -> Target
flaggedTarget = \case
  FileFlag -> FromFile
  ExprFlag -> FromSource

-- | The source @--file@ names: standard input for @-@, and otherwise what a
-- file argument names, whatever flake it could be read as.
flaggedFile :: String -> Source
flaggedFile = \case
  "-" -> TargetStdin
  path -> fileSource path

-- | What an argument names: standard input for @-@, a flake where its
-- spelling says so, and otherwise a source.
argumentNamed :: String -> Named
argumentNamed argument
  | argument == "-" = NamedSource TargetStdin
  | namesFlake argument = NamedFlake argument
  | otherwise = NamedSource (fileSource argument)

-- | Whether an argument names a flake, which its spelling alone says: it
-- holds a @#@, or starts as only a flake reference does.  What is on the
-- disk does not, so that a command means the same thing everywhere.  Any
-- other argument is a file or a directory, where upstream's @nix@ commands
-- read each as a flake reference: @.@ is the @default.nix@ here, and @.#@
-- the flake.
namesFlake :: String -> Bool
namesFlake argument = '#' `elem` argument || any (`isPrefixOf` argument) flakeSchemes
  where
    flakeSchemes = ["flake:", "path:", "github:", "gitlab:", "sourcehut:", "git+", "hg+", "tarball+", "file+"]

-- | The source a file argument names: a search path lookup when it is
-- longer than two characters and written in angle brackets, as upstream's
-- @lookupFileArg@ reads one (common-eval-args.cc), and otherwise a file or
-- directory.
fileSource :: String -> Source
fileSource arg = case arg of
  '<' : rest
    | '>' : nameReversed@(_ : _) <- reverse rest -> TargetSearchPath (reverse nameReversed)
  _ -> TargetFile arg

-- | What the command line says about pure evaluation.
data PurityFlag
  = -- | Neither @--pure-eval@ nor @--impure@ was given.
    PurityNotFlagged
  | -- | @--pure-eval@ was the last of them.
    FlaggedPure
  | -- | @--impure@ was the last of them.
    FlaggedImpure
  deriving (Eq, Show)

-- | What a flag says about pure evaluation, for one that does.
purityFlag :: String -> Maybe PurityFlag
purityFlag flag = lookup flag [("--pure-eval", FlaggedPure), ("--impure", FlaggedImpure)]

-- | What a flag says about using the settings a flake asks for, for one that
-- does.
acceptFlakeConfigFlag :: String -> Maybe Bool
acceptFlakeConfigFlag flag = lookup flag [("--accept-flake-config", True), ("--no-accept-flake-config", False)]

-- | Whether a command evaluates purely when neither the command line nor
-- the @pure-eval@ setting asks.  Each does for a flake, as upstream's @nix@
-- commands do.  @derivation show@ of an expression does too, and its @PATH@,
-- @-@ and @\<NAME\>@ targets do not, as they stand for the file upstream's
-- @--file@ names, which turns pure evaluation off.  The other commands
-- evaluate a file or an expression as @nix-instantiate@ and @nix-build@ do,
-- which do not either.
evaluatesPurelyByDefault :: Command -> Bool
evaluatesPurelyByDefault asked = case (commandTarget asked, asked) of
  (Just (FromFlake _), _) -> True
  (_, CmdFlake command) -> evaluatesOutputs command
  (Just (FromSource (TargetExpr _) _), CmdDerivationShow {}) -> True
  (_, CmdProfileUpgrade {}) -> True
  _ -> False

-- | What a command evaluates, for one that evaluates a target.
commandTarget :: Command -> Maybe Target
commandTarget = \case
  CmdEval target -> Just target
  CmdInstantiate target _ -> Just target
  CmdBuild target _ _ -> Just target
  CmdBundle target _ -> Just target
  CmdDevelop target _ -> Just target
  CmdPrintDevEnv target _ _ -> Just target
  CmdTrust target _ _ -> Just target
  CmdDerivationShow target _ _ -> Just target
  CmdProfileAdd target _ _ -> Just target
  _ -> Nothing

-- | A value the function a target evaluates to is called with, the
-- argument as 'System.Environment.getArgs' gave it, whose bytes the
-- command reads.
data AutoArg
  = -- | @--arg@: an expression, evaluated in the root environment when
    -- the function uses it, its relative paths resolved against the
    -- working directory.
    AutoArgExpr !String
  | -- | @--argstr@: a string holding the argument's bytes.
    AutoArgString !String
  deriving (Eq, Show)

-- | Where a build links its output.
data OutLink
  = -- | Link it from a name made from this path ('outLinkFor'), and
    -- register the link as a GC root.
    OutLinkAt !FilePath
  | -- | @--no-out-link@: link nothing.  nix-build links into a temporary
    -- directory it deletes on exit (@main_nix_build@ in nix-build.cc), which
    -- leaves a dangling record that its next collection removes
    -- (@LocalStore::findRoots@ in gc.cc); linking nothing leaves the same,
    -- less the record.
    NoOutLink
  deriving (Eq, Show)

-- | What a build links its output from until a flag says otherwise:
-- nix-build's @.\/result@ (@main_nix_build@ in nix-build.cc).
defaultOutLink :: OutLink
defaultOutLink = OutLinkAt "result"

-- | The output a path stands for when none is named: a build's link to it
-- is the out-link's path itself, and a line @instantiate@ prints for it has
-- no @!NAME@ after the path.
unsuffixedOutput :: T.Text
unsuffixedOutput = "out"

-- | The link a build creates for the named output of a derivation, if any,
-- given how many derivations were built before it, those it shares a
-- @.drv@ with counted once: the out-link's path for the output @out@ of the
-- first, the path with @-NAME@ appended for any other output, and with
-- @-2@, @-3@ and so on after the path for the second and later
-- derivations, as nix-build names its links.
outLinkFor :: OutLink -> Int -> T.Text -> Maybe FilePath
outLinkFor outLink earlier outputName = case outLink of
  NoOutLink -> Nothing
  OutLinkAt path -> Just (numberedLink path earlier <> named)
  where
    named
      | outputName == unsuffixedOutput = ""
      | otherwise = "-" <> T.unpack outputName

-- | The link for the derivation that follows the given number of earlier
-- ones, made from a path: the path itself for the first, and with @-2@,
-- @-3@ and so on after it for the later ones.  A build links from its
-- @--out-link@ and counts a derivation found twice once, and @instantiate@
-- links from its @--add-root@ and counts it each time it prints it, as
-- upstream's commands do.
numberedLink :: FilePath -> Int -> FilePath
numberedLink path earlier
  | earlier > 0 = path <> "-" <> show (earlier + 1)
  | otherwise = path

-- | What follows a derivation's path on a line @instantiate@ prints:
-- nothing for the output @out@, and @!NAME@ for an output of another name.
outputSelector :: T.Text -> T.Text
outputSelector outputName
  | outputName == unsuffixedOutput = ""
  | otherwise = "!" <> outputName

-- | The profile a profile command works on.
data ProfileSelection
  = -- | The default profile.
    DefaultProfile
  | -- | The profile @--profile@ names, as the command line spells it.
    ProfileAt !FilePath
  deriving (Eq, Show)

-- | The packages of a profile that a command line selects.  Upstream refuses a
-- line that selects nothing, and @--all@ beside any other selector, as usage
-- errors (@MixProfileElementMatchers::getMatchingElementNames@ in profile.cc),
-- so neither is a selection.
data PackageSelection
  = -- | @--all@: every package.
    AllPackages
  | -- | The packages any of these select, the flags' first.
    SomePackages !(NonEmpty PackageMatcher)
  deriving (Eq, Show)

-- | One selector, as the command line spells it.
data PackageMatcher
  = -- | A package's name or a store path a package holds.
    PackageNamed !String
  | -- | @--regex@: the packages whose identifier a pattern matches.
    PackagesMatching !String
  deriving (Eq, Show)

-- | What @profile upgrade@ does with the upgrades it finds.
data UpgradeUse
  = MakeUpgrades
  | -- | @--dry-run@: say what there is to upgrade.
    TellUpgrades
  | -- | @--dry-run --json@: print it as JSON too, laid out so.
    ReportUpgrades !JsonLayout
  deriving (Eq, Show)

-- | How @profile list@ prints.
data ListFormat
  = -- | Upstream's lines for each element.
    ListText
  | -- | @--json@: the manifest's JSON, laid out so.
    ListJson !JsonLayout
  deriving (Eq, Show)

-- | What a command on a profile prints while its line is parsed.
data ListOutput = TextOutput | JsonOutput

-- | What @profile upgrade@ is given while its line is parsed.
data UpgradeArgs = UpgradeArgs
  { uaProfile :: !ProfileSelection,
    -- | What the flags select, and what the arguments do.
    uaFlagged :: ![Selected],
    uaNamed :: ![String],
    uaChanges :: !Changes,
    uaOutput :: !ListOutput,
    uaLayout :: !JsonLayout
  }

-- | A selector of a profile's packages while its line is parsed.
data Selected = SelectedAll | Selected !PackageMatcher

-- | A command that changes which generation of a profile is current, or
-- which generations it has, taking one value flag and @--dry-run@.
data GenerationCommand
  = -- | @profile rollback@, whose flag is @--to@.
    RollsBack
  | -- | @profile wipe-history@, whose flag is @--older-than@.
    WipesHistory

-- | The words that select a generation command.
generationWord :: GenerationCommand -> String
generationWord kind = case kind of
  RollsBack -> "profile rollback"
  WipesHistory -> "profile wipe-history"

-- | The flag a generation command takes a value with.
generationValueFlag :: GenerationCommand -> String
generationValueFlag kind = case kind of
  RollsBack -> "--to"
  WipesHistory -> "--older-than"

-- | A command on the flake registries while its line is parsed.
data RegistryVerb = ListsRegistries | AddsEntry | RemovesEntry | PinsReference | ResolvesReferences
  deriving (Eq, Enum, Bounded)

-- | The word after @registry@ that selects a command on the flake
-- registries.
registryWord :: RegistryVerb -> String
registryWord verb = case verb of
  ListsRegistries -> "list"
  AddsEntry -> "add"
  RemovesEntry -> "remove"
  PinsReference -> "pin"
  ResolvesReferences -> "resolve"

-- | Whether a command changes a registry file, which @--registry@ names.
changesRegistry :: RegistryVerb -> Bool
changesRegistry verb = verb `elem` [AddsEntry, RemovesEntry, PinsReference]

-- | What @develop@ runs in place of an interactive shell, and how it
-- changes the shell's environment, as the command line gives them, each
-- name, value and word as 'System.Environment.getArgs' gave it.  The
-- refusals upstream makes only once the environment is built,
-- @--command@ beside a phase and an environment flag that makes no sense
-- with @--ignore-env@ or without it, are made then here too
-- ("Nix.Develop.Shell").
data DevelopArgs = DevelopArgs
  { -- | @--command@: every argument after it.
    daCommand :: !(Maybe (NonEmpty String)),
    -- | The phase @--phase@ or a phase flag named, the last one given.
    daPhase :: !(Maybe String),
    -- | @--ignore-env@.
    daEnvironmentBase :: !EnvironmentBase,
    -- | @--keep-env-var@'s names.
    daKeep :: !(Set String),
    -- | @--unset-env-var@'s names.
    daUnset :: !(Set String),
    -- | @--set-env-var@'s names, each with its value.
    daSet :: !(Map String String)
  }
  deriving (Eq, Show)

-- | @develop@'s arguments before any flag is parsed: an interactive shell
-- in the caller's environment.
emptyDevelopArgs :: DevelopArgs
emptyDevelopArgs = DevelopArgs Nothing Nothing CallerEnvironment Set.empty Set.empty Map.empty

-- | What @print-dev-env@ prints.
data DevEnvFormat
  = -- | The script that sets the environment.
    DevEnvScript
  | -- | @--json@: the environment as JSON.
    DevEnvJson
  deriving (Eq, Show)

-- | What @trust@ prints.
data TrustFormat
  = -- | The report's lines.
    TrustLines
  | -- | @--json@: the report as one JSON document.
    TrustJson
  deriving (Eq, Show)

-- | Which derivations @derivation show@ prints.
data ShownDerivations
  = -- | The target's derivation alone.
    TargetDerivation
  | -- | @--recursive@: the target's derivation and every derivation it
    -- references.
    DerivationClosure
  deriving (Eq, Show)

-- | A command that evaluates one target.
data TargetCommand
  = -- | @eval@, which prints its value.
    EvaluatesTarget
  | -- | @build@, which builds it.
    BuildsTarget
  | -- | @bundle@, which builds it and makes a folder of it that runs
    -- without a store.
    BundlesTarget
  | -- | @instantiate@, which writes its derivations to the store and prints
    -- their paths.
    InstantiatesTarget
  | -- | @develop@, which starts a shell with its build environment.
    DevelopsTarget
  | -- | @print-dev-env@, which prints that environment.
    PrintsDevEnv
  | -- | @trust@, which reports what its closure relies on.
    TrustsTarget
  | -- | @derivation show@, which prints it as JSON.
    ShowsDerivation
  | -- | @profile add@, which builds it and adds it to a profile.
    AddsToProfile

-- | Refuse @--arg@ and @--argstr@ beside a flake, wherever on the line they
-- are: a flake's outputs are not called with them.
refuseFlakeArguments :: CliOpts -> Either String CliOpts
refuseFlakeArguments opts = case commandTarget (optCommand opts) of
  Just (FromFlake _) | not (Map.null (optAutoArgs opts)) -> Left "error: '--arg' and '--argstr' are incompatible with flakes"
  _ -> Right opts

-- | The words that select a target command.
targetWord :: TargetCommand -> String
targetWord kind = case kind of
  EvaluatesTarget -> "eval"
  BuildsTarget -> "build"
  BundlesTarget -> "bundle"
  InstantiatesTarget -> "instantiate"
  DevelopsTarget -> "develop"
  PrintsDevEnv -> "print-dev-env"
  TrustsTarget -> "trust"
  ShowsDerivation -> "derivation show"
  AddsToProfile -> "profile add"

-- | Whether a target command builds what it evaluates, or what its
-- evaluation needs built, and so takes the launchers @--exec-wrapper@
-- names.  @develop@ and @print-dev-env@ build a capture whose environment a
-- shell on this host reads, which a launcher for another system cannot
-- serve, so they take none.
buildsTarget :: TargetCommand -> Bool
buildsTarget kind = case kind of
  EvaluatesTarget -> True
  BuildsTarget -> True
  BundlesTarget -> True
  InstantiatesTarget -> True
  AddsToProfile -> True
  DevelopsTarget -> False
  PrintsDevEnv -> False
  TrustsTarget -> False
  ShowsDerivation -> False

-- | Whether a target command runs builders whose directories
-- @keep-failed@ can keep.  @trust@ builds only with builtins, which keep
-- nothing, so it takes no flag for the setting.  @derivation show@
-- evaluates read-write, and an import from derivation there can run one.
runsBuilders :: TargetCommand -> Bool
runsBuilders kind = case kind of
  EvaluatesTarget -> True
  BuildsTarget -> True
  BundlesTarget -> True
  InstantiatesTarget -> True
  AddsToProfile -> True
  DevelopsTarget -> True
  PrintsDevEnv -> True
  TrustsTarget -> False
  ShowsDerivation -> True

-- | Whether a target command prints JSON laid out by @--pretty@ and
-- @--no-pretty@ ('JsonLayout').
printsJson :: TargetCommand -> Bool
printsJson kind = case kind of
  PrintsDevEnv -> True
  TrustsTarget -> True
  ShowsDerivation -> True
  EvaluatesTarget -> False
  BuildsTarget -> False
  BundlesTarget -> False
  InstantiatesTarget -> False
  DevelopsTarget -> False
  AddsToProfile -> False

-- | Arguments to a target command, while the target is still unknown.
data BuildArgs = BuildArgs
  { -- | The source that @--file@ or @--expr@ gives, and which of them.
    baSource :: !(Maybe (SourceFlag, Source)),
    -- | The argument, as the command line spells it.
    baArgument :: !(Maybe String),
    baAttrPath :: !(Maybe String),
    -- | Where @build@ links its output.  Only @build@ takes a flag that
    -- sets it.
    baOutLink :: !OutLink,
    -- | Whether @build@ builds, or only says what it would.  Only @build@
    -- takes a flag that sets it.
    baChanges :: !Changes,
    -- | Where @bundle@ makes its folder.  Only @bundle@ takes a flag that
    -- sets it.
    baBundleFolder :: !(Maybe FilePath),
    -- | The path @instantiate@ roots what it prints from.  Only
    -- @instantiate@ takes a flag that sets it.
    baAddRoot :: !(Maybe FilePath),
    -- | The profile @profile add@ adds to.  Only @profile add@ takes a
    -- flag that sets it.
    baProfile :: !ProfileSelection,
    -- | The priority @profile add@ gives what it adds.  Only
    -- @profile add@ takes a flag that sets it.
    baPriority :: !(Maybe String),
    -- | What @develop@ runs, and its shell's environment.  Only @develop@
    -- takes a flag that sets them.
    baDevelop :: !DevelopArgs,
    -- | What @print-dev-env@ prints.  Only @print-dev-env@ takes a flag
    -- that sets it.
    baFormat :: !DevEnvFormat,
    -- | What @trust@ prints.  Only @trust@ takes a flag that sets it.
    baTrustFormat :: !TrustFormat,
    -- | Which derivations @derivation show@ prints.  Only @derivation
    -- show@ takes a flag that sets it.
    baShown :: !ShownDerivations,
    -- | How @print-dev-env@, @trust@ and @derivation show@ lay out their
    -- JSON.  Only they take a flag that sets it.
    baJsonLayout :: !JsonLayout
  }

-- | A target command, given its target and its other arguments.
targetCommand :: TargetCommand -> Target -> BuildArgs -> Command
targetCommand kind target args = case kind of
  EvaluatesTarget -> CmdEval target
  BuildsTarget -> CmdBuild target (baOutLink args) (baChanges args)
  BundlesTarget -> CmdBundle target (baBundleFolder args)
  InstantiatesTarget -> CmdInstantiate target (baAddRoot args)
  DevelopsTarget -> CmdDevelop target (baDevelop args)
  PrintsDevEnv -> CmdPrintDevEnv target (baFormat args) (baJsonLayout args)
  TrustsTarget -> CmdTrust target (baTrustFormat args) (baJsonLayout args)
  ShowsDerivation -> CmdDerivationShow target (baShown args) (baJsonLayout args)
  AddsToProfile -> CmdProfileAdd target (baProfile args) (baPriority args)

-- | Target command arguments before any flag is parsed.
emptyBuildArgs :: BuildArgs
emptyBuildArgs = BuildArgs Nothing Nothing Nothing defaultOutLink MakeChanges Nothing Nothing DefaultProfile Nothing emptyDevelopArgs DevEnvScript TrustLines TargetDerivation IndentedOnTerminal

-- | Arguments to the push command.
data PushArgs = PushArgs
  { paCacheUrl :: !(Maybe String),
    paKeyFile :: !(Maybe FilePath),
    -- | The file holding the secret key that signs a directory cache's
    -- narinfos.
    paSecretKeyFile :: !(Maybe FilePath),
    paCompressionArg :: !(Maybe String),
    paAll :: !Bool,
    paPaths :: ![String]
  }
  deriving (Eq, Show)

-- | Push arguments before any flag is parsed.
emptyPushArgs :: PushArgs
emptyPushArgs = PushArgs Nothing Nothing Nothing Nothing False []

-- | Arguments to @store add@: the path and the name as the command line
-- spells them, and the method and the algorithm as the parser read them.
data StoreAddArgs = StoreAddArgs
  { -- | The path of what is added.
    addArgPath :: !FilePath,
    -- | @--name@ or @-n@: the name of the store path, in place of the
    -- path's last component.
    addArgName :: !(Maybe String),
    -- | @--mode@: the method what is added is addressed by, @nar@ when
    -- the flag is not given.
    addArgMethod :: !SourceMethod,
    -- | @--hash-algo@: the algorithm the content address hashes with, one
    -- upstream knows and nova-nix hashes with, @sha256@ when the flag is
    -- not given.
    addArgHashAlgo :: !T.Text,
    -- | @--dry-run@: whether the object at the path is added, or only the
    -- store path an add would make printed.
    addArgChanges :: !Changes
  }
  deriving (Eq, Show)

-- | What @store add@'s command line has given so far: the path once it
-- is given, and each flag's value, read as the flag is read, the value
-- given later of a flag given twice taking the place of the earlier one,
-- and the default of a flag not given.  Upstream's handlers parse and
-- assign each value as they read it in the same way.
data AddFlags = AddFlags
  { afPath :: !(Maybe FilePath),
    afName :: !(Maybe String),
    afMethod :: !SourceMethod,
    afHashAlgo :: !T.Text,
    afChanges :: !Changes
  }

-- | What @store add@ starts from before its command line is read: no path,
-- and the defaults of its flags, upstream's command's, a NAR hashed with
-- SHA-256 and added to the store.
noAddFlags :: AddFlags
noAddFlags = AddFlags Nothing Nothing (AddressedBy (FixedMethod NarIngestion)) sha256Algo MakeChanges

-- | What @store gc@ does.
data StoreGcMode
  = -- | Delete every path no root keeps.
    GcDelete
  | -- | @--print-roots@: list the roots.
    GcPrintRoots
  | -- | @--dry-run@: list the paths a collection would delete.
    GcDryRun
  deriving (Eq, Show)

-- | Parse the command line.  A malformed invocation is an error, never a
-- silent drop: an unknown or misspelled flag fails the parse, so nothing
-- after it (a requested @--substituter@, say) is quietly discarded.  The
-- environment flags of @develop@ name variables as this host's environment
-- does ('parseArgsMatching').
parseArgs :: [String] -> Either String CliOpts
parseArgs = parseArgsMatching (nameMatchingFor currentHost)

-- | 'parseArgs' with the matching of variable names given, so that both
-- hosts' answers are computed on any system.  @develop@ refuses a variable
-- both set and unset, and set twice, as it reads the flags, and two names
-- are one variable as the matching says: the shell's environment holds one
-- variable for each, so the refusals are made for the names it would join.
parseArgsMatching :: NameMatching -> [String] -> Either String CliOpts
parseArgsMatching matching = refuseFlakeArguments <=< go (CliOpts [] [] Map.empty False (OutputValue AsPrinted) XmlWithLocations Nothing Nothing Nothing [] False PurityNotFlagged Nothing [] [] [] False False False False False False Nothing Nothing Nothing Nothing [] CmdUsage)
  where
    go opts [] = Right opts
    go opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    go opts args
      | Just (apply, rest) <- lookupPathFlag args = go (apply opts) rest
    go opts (flag : features : rest)
      | flag == extraFeaturesFlag = go (withFeatures features opts) rest
    go opts (flag : name : value : rest)
      | Just arg <- autoArg flag value = go (withAutoArg name arg opts) rest
    go opts ("--strict" : rest) =
      go (opts {optStrict = True}) rest
    go opts ("--aterm" : rest) =
      go (opts {optOutput = OutputAterm}) rest
    go opts ("--store" : dir : rest) =
      go (opts {optStore = Just dir}) rest
    go opts ("--substituter" : url : rest) =
      go (opts {optSubstituter = Just url}) rest
    go opts ("--trusted-key" : key : rest) =
      go (opts {optTrustedKey = Just key}) rest
    go opts ("--exec-wrapper" : spec : rest) =
      go (opts {optExecWrappers = optExecWrappers opts ++ [spec]}) rest
    go opts ("--restrict-eval" : rest) =
      go (opts {optRestrictEval = True}) rest
    go opts (flag : rest)
      | Just purity <- purityFlag flag = go (opts {optPurity = purity}) rest
      | Just accepts <- acceptFlakeConfigFlag flag = go (opts {optAcceptFlakeConfig = Just accepts}) rest
    go opts ("--trace-verbose" : rest) =
      go (opts {optTraceVerbose = True}) rest
    go opts ("--no-allow-import-from-derivation" : rest) =
      go (opts {optNoAllowImportFromDerivation = True}) rest
    go opts ("--fallback" : rest) =
      go (opts {optFallback = True}) rest
    go opts (flag : rest)
      | flag `elem` keepFailedFlags = go (opts {optKeepFailed = True}) rest
    go opts (flag : value : rest)
      | Just seconds <- secondsFlag flag value = seconds opts >>= (`go` rest)
    go opts ("--read-write-mode" : rest) =
      go (opts {optReadWriteMode = True}) rest
    go opts (flag : rest)
      | Just mode <- sandboxFlag flag = go (opts {optSandbox = Just mode}) rest
    go opts (flag : rest)
      | Just substitutes <- substituteFlag flag = go (opts {optSubstitute = Just substitutes}) rest
    go opts (word : rest)
      | Just start <- lookup word commands = start opts rest
    go _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    go _ (flag : _)
      | flag `elem` autoArgFlags = Left (flag ++ autoArgShortfall)
    go _ (arg : _) = Left ("unknown argument: " ++ arg ++ " (run nova-nix --help for usage)")
    -- Whether a variable is one of those, as the matching reads names.
    matchesAny name = any (sameVariable matching name)
    -- Each command by the word that names it.
    commands =
      [ ("eval", \opts -> goTarget EvaluatesTarget opts emptyBuildArgs),
        ("instantiate", \opts -> goTarget InstantiatesTarget opts emptyBuildArgs),
        ("build", \opts -> goTarget BuildsTarget opts emptyBuildArgs),
        ("bundle", \opts -> goTarget BundlesTarget opts emptyBuildArgs),
        ("develop", \opts -> goTarget DevelopsTarget opts emptyBuildArgs),
        ("print-dev-env", \opts -> goTarget PrintsDevEnv opts emptyBuildArgs),
        ("trust", \opts -> goTarget TrustsTarget opts emptyBuildArgs),
        ("derivation", goDerivation),
        ("flake", goFlake),
        ("push", (`goPush` emptyPushArgs)),
        ("store", goStore),
        ("profile", goProfile),
        ("registry", goRegistry),
        ("key", goKey),
        ("daemon", goDaemonWord),
        ("init", \opts -> goInit opts (InitArgs KeepExisting Nothing [] Nothing)),
        ("pc", goPc),
        ("self", goSelf)
      ]
    -- Sub-parser for the target commands (eval, instantiate, build, bundle,
    -- develop, print-dev-env, trust, derivation show and profile add): the
    -- target, -A, and the shared flags in any order, and each command's own
    -- flags.
    -- The shared flags are handled here rather than deferred back to 'go' so
    -- that one can follow the file argument, which is where a caller reaches
    -- for it, and so that -A is still recognised after it.
    goTarget kind opts targetArgs [] = finishTarget kind opts targetArgs
    goTarget _ opts _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goTarget kind opts targetArgs ("--store" : dir : rest) =
      goTarget kind (opts {optStore = Just dir}) targetArgs rest
    goTarget kind opts targetArgs args
      | Just (change, rest) <- evaluationFlag args <|> if runsBuilders kind then builderFlag args else Nothing =
          change opts >>= \changed -> goTarget kind changed targetArgs rest
    goTarget kind opts targetArgs args
      | Just (apply, rest) <- lookupPathFlag args = goTarget kind (apply opts) targetArgs rest
      | Just given <- registryFlag args =
          given >>= \(flag, rest) -> goTarget kind (withRegistryFlag flag opts) targetArgs rest
      | Just given <- lockFlag UsesFlake args =
          given >>= \(flag, rest) -> goTarget kind (opts {optLockFlags = optLockFlags opts ++ [flag]}) targetArgs rest
    goTarget kind opts targetArgs (flag : features : rest)
      | flag == extraFeaturesFlag = goTarget kind (withFeatures features opts) targetArgs rest
    goTarget kind opts targetArgs (flag : name : value : rest)
      | Just arg <- autoArg flag value = goTarget kind (withAutoArg name arg opts) targetArgs rest
    goTarget kind opts targetArgs ("--exec-wrapper" : spec : rest)
      | buildsTarget kind = goTarget kind (opts {optExecWrappers = optExecWrappers opts ++ [spec]}) targetArgs rest
    goTarget EvaluatesTarget opts targetArgs ("--strict" : rest) =
      goTarget EvaluatesTarget (opts {optStrict = True}) targetArgs rest
    goTarget EvaluatesTarget opts targetArgs ("--aterm" : rest) =
      goTarget EvaluatesTarget (opts {optOutput = OutputAterm}) targetArgs rest
    goTarget EvaluatesTarget opts targetArgs ("--read-write-mode" : rest) =
      goTarget EvaluatesTarget (opts {optReadWriteMode = True}) targetArgs rest
    goTarget EvaluatesTarget opts targetArgs (flag : rest)
      | Just setOutput <- outputFlag flag = goTarget EvaluatesTarget (setOutput opts) targetArgs rest
    goTarget BuildsTarget opts targetArgs ("--check" : rest) =
      goTarget BuildsTarget (opts {optCheck = True}) targetArgs rest
    goTarget BuildsTarget opts targetArgs ("--dry-run" : rest) =
      goTarget BuildsTarget opts (targetArgs {baChanges = DryRun}) rest
    goTarget kind opts targetArgs ("--expr" : expr : rest) =
      withSource kind opts targetArgs ExprFlag (TargetExpr expr) rest
    goTarget kind opts targetArgs (flag : path : rest)
      | flag `elem` fileFlags = withSource kind opts targetArgs FileFlag (flaggedFile path) rest
    goTarget kind opts targetArgs ("-" : rest) =
      withArgument kind opts targetArgs "-" rest
    goTarget kind opts targetArgs (flag : path : rest)
      | flag `elem` attrFlags = case baAttrPath targetArgs of
          Just _ -> Left (oneAttributePath kind)
          Nothing -> goTarget kind opts (targetArgs {baAttrPath = Just path}) rest
    -- Each link flag replaces what the flags before it said, so the
    -- later one wins, as nix-build assigns its outLink as it reads each
    -- (main_nix_build in nix-build.cc).
    goTarget BuildsTarget opts targetArgs (flag : path : rest)
      | flag `elem` outLinkFlags = goTarget BuildsTarget opts (targetArgs {baOutLink = OutLinkAt path}) rest
    goTarget BuildsTarget opts targetArgs (flag : rest)
      | flag `elem` noOutLinkFlags = goTarget BuildsTarget opts (targetArgs {baOutLink = NoOutLink}) rest
    goTarget BundlesTarget opts targetArgs (flag : path : rest)
      | flag `elem` outFolderFlags = goTarget BundlesTarget opts (targetArgs {baBundleFolder = Just path}) rest
    -- Each --add-root replaces what the ones before it said, so the later
    -- one wins, as nix-instantiate assigns its root as it reads each, and an
    -- empty path names no root, as it takes none from one.
    goTarget InstantiatesTarget opts targetArgs ("--add-root" : path : rest) =
      goTarget InstantiatesTarget opts (targetArgs {baAddRoot = if null path then Nothing else Just path}) rest
    goTarget AddsToProfile opts targetArgs ("--profile" : path : rest) =
      goTarget AddsToProfile opts (targetArgs {baProfile = ProfileAt path}) rest
    goTarget AddsToProfile opts targetArgs ("--priority" : priority : rest) =
      goTarget AddsToProfile opts (targetArgs {baPriority = Just priority}) rest
    -- Every argument after --command is the command's, a flag or --help
    -- included, as upstream's flag of any arity takes them
    -- (Args::processFlag in args.cc), and one is needed (the --command
    -- handler in CmdDevelop's constructor, develop.cc).
    goTarget DevelopsTarget opts targetArgs (flag : rest)
      | flag `elem` commandFlags = case rest of
          [] -> Left "error: --command requires at least one argument"
          first : more -> finishTarget DevelopsTarget opts (developing targetArgs (\args -> args {daCommand = Just (first :| more)}))
    goTarget DevelopsTarget opts targetArgs ("--phase" : phase : rest) =
      goTarget DevelopsTarget opts (developing targetArgs (\args -> args {daPhase = Just phase})) rest
    goTarget DevelopsTarget opts targetArgs (flag : rest)
      | Just phase <- lookup flag phaseFlags = goTarget DevelopsTarget opts (developing targetArgs (\args -> args {daPhase = Just phase})) rest
      | flag `elem` ignoreEnvFlags = goTarget DevelopsTarget opts (developing targetArgs (\args -> args {daEnvironmentBase = EmptyEnvironment})) rest
    -- The refusals upstream's flag handlers make as they read
    -- --unset-env-var and --set-env-var (the MixEnvironment constructor in
    -- command.cc, from 2.34.9), each after error:, as nova-nix reports
    -- upstream's errors.
    goTarget DevelopsTarget opts targetArgs (flag : name : rest)
      | flag `elem` keepFlags = goTarget DevelopsTarget opts (developing targetArgs (\args -> args {daKeep = Set.insert name (daKeep args)})) rest
      | flag `elem` unsetFlags,
        matchesAny name (Map.keys (daSet (baDevelop targetArgs))) =
          Left ("error: Cannot unset environment variable '" ++ name ++ "' that is set with '--set-env-var'")
      | flag `elem` unsetFlags = goTarget DevelopsTarget opts (developing targetArgs (\args -> args {daUnset = Set.insert name (daUnset args)})) rest
    goTarget DevelopsTarget opts targetArgs (flag : name : value : rest)
      | flag `elem` setFlags,
        matchesAny name (Set.toList (daUnset (baDevelop targetArgs))) =
          Left ("error: Cannot set environment variable '" ++ name ++ "' that is unset with '--unset-env-var'")
      | flag `elem` setFlags,
        matchesAny name (Map.keys (daSet (baDevelop targetArgs))) =
          Left ("error: Duplicate definition of environment variable '" ++ name ++ "' with '--set-env-var' is ambiguous")
      | flag `elem` setFlags = goTarget DevelopsTarget opts (developing targetArgs (\args -> args {daSet = Map.insert name value (daSet args)})) rest
    goTarget DevelopsTarget _ _ [flag]
      | flag `elem` developValueFlags = Left (flag ++ " requires a value")
    goTarget DevelopsTarget _ _ (flag : _)
      | flag `elem` setFlags = Left (flag ++ " requires a name and a value")
    goTarget PrintsDevEnv opts targetArgs ("--json" : rest) =
      goTarget PrintsDevEnv opts (targetArgs {baFormat = DevEnvJson}) rest
    goTarget TrustsTarget opts targetArgs ("--json" : rest) =
      goTarget TrustsTarget opts (targetArgs {baTrustFormat = TrustJson}) rest
    -- derivation show's flag for the derivations it references, under both
    -- spellings.  Its output is always JSON, so it takes no --json, as
    -- upstream's command takes none.
    goTarget ShowsDerivation opts targetArgs (flag : rest)
      | flag `elem` recursiveFlags = goTarget ShowsDerivation opts (targetArgs {baShown = DerivationClosure}) rest
    -- The layout flags of the commands that print JSON.
    goTarget kind opts targetArgs (flag : rest)
      | printsJson kind,
        Just layout <- layoutFlag flag =
          goTarget kind opts (targetArgs {baJsonLayout = layout}) rest
    goTarget _ _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goTarget _ _ _ (flag : _)
      | flag `elem` autoArgFlags = Left (flag ++ autoArgShortfall)
    goTarget kind _ _ (arg@('-' : _) : _) = Left ("unknown " ++ targetWord kind ++ " flag: " ++ arg)
    goTarget kind opts targetArgs (argument : rest) =
      withArgument kind opts targetArgs argument rest
    -- A target command evaluates one expression, so a second target is a
    -- mistake worth naming rather than a silent last-one-wins.
    withArgument kind opts targetArgs argument rest = case baArgument targetArgs of
      Just _ -> Left (targetWord kind ++ " takes one FLAKE#ATTRIBUTE, PATH, <NAME> or -, not two")
      Nothing -> goTarget kind opts (targetArgs {baArgument = Just argument}) rest
    withSource kind opts targetArgs flag source rest = case baSource targetArgs of
      Nothing -> goTarget kind opts (targetArgs {baSource = Just (flag, source)}) rest
      Just (given, _)
        | given /= flag -> Left "error: '--file' and '--expr' are exclusive"
        | otherwise -> Left (targetWord kind ++ " takes one " ++ flagWord flag ++ ", not two")
    flagWord = \case
      FileFlag -> "--file"
      ExprFlag -> "--expr"
    finishTarget kind opts targetArgs = do
      target <- targetOf kind targetArgs
      unless (null (optLockFlags opts) || namesOutput target) $
        Left (targetWord kind ++ ": a flag about a lock file, such as --no-write-lock-file, goes with a flake, as in '.#', and this target is not one")
      Right opts {optCommand = targetCommand kind target targetArgs}
    namesOutput = \case
      FromFlake _ -> True
      FromSource _ _ -> False
      FromFile _ _ -> False
    -- Beside a flag that gives the source, the argument is an attribute path
    -- in it, as upstream's nix commands read one.
    targetOf kind targetArgs = case (baSource targetArgs, baArgument targetArgs, baAttrPath targetArgs) of
      (Just _, Just _, Just _) -> Left (oneAttributePath kind)
      (Just (flag, source), argument, attrPath) -> Right (flaggedTarget flag source (AttributeArgument <$> argument <|> AttributeFlag <$> attrPath))
      (Nothing, argument, attrPath) -> case (maybe (namedByDefault kind) argumentNamed argument, attrPath) of
        (NamedSource source, _) -> Right (FromSource source (AttributeFlag <$> attrPath))
        (NamedFlake given, Nothing) -> Right (FromFlake given)
        (NamedFlake given, Just path) -> Left (targetWord kind ++ ": -A selects from a file or an expression; name an attribute of a flake after its #, as in " ++ takeWhile (/= '#') given ++ "#" ++ path)
    oneAttributePath kind = targetWord kind ++ " accepts one attribute path"
    -- Sub-parser for the commands under derivation.
    goDerivation _ [] = Left "derivation: expected a subcommand (show)"
    goDerivation opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goDerivation opts ("show" : rest) = goTarget ShowsDerivation opts emptyBuildArgs rest
    goDerivation _ (sub : _) = Left ("unknown derivation subcommand: " ++ sub ++ " (expected: show)")
    -- Sub-parser for the commands under flake: the flags they share with
    -- others, and what each reads itself ('flakeArgument').
    goFlake _ [] = Left "flake: expected a subcommand (archive, check, clone, init, lock, metadata, new, prefetch, prefetch-inputs, show or update)"
    goFlake opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goFlake opts (sub : rest) = case lookup sub flakeCommands of
      Just command -> goFlakeCommand command opts rest
      Nothing -> Left ("unknown flake subcommand: " ++ sub ++ " (expected: archive, check, clone, init, lock, metadata, new, prefetch, prefetch-inputs, show or update)")
    goFlakeCommand command opts [] = Right opts {optCommand = CmdFlake command}
    goFlakeCommand _ opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goFlakeCommand command opts ("--store" : dir : rest) =
      goFlakeCommand command (opts {optStore = Just dir}) rest
    goFlakeCommand command opts (flag : features : rest)
      | flag == extraFeaturesFlag = goFlakeCommand command (withFeatures features opts) rest
    goFlakeCommand command opts (flag : rest)
      | Just accepts <- acceptFlakeConfigFlag flag = goFlakeCommand command (opts {optAcceptFlakeConfig = Just accepts}) rest
    goFlakeCommand command opts args
      | evaluatesOutputs command,
        Just (change, rest) <- evaluationFlag args <|> builderFlag args =
          change opts >>= \changed -> goFlakeCommand command changed rest
      | evaluatesOutputs command,
        Just (apply, rest) <- lookupPathFlag args =
          goFlakeCommand command (apply opts) rest
      | Just given <- flakeLocker command >>= (`lockFlag` args) =
          given >>= \(flag, rest) -> goFlakeCommand command (opts {optLockFlags = optLockFlags opts ++ [flag]}) rest
      | Just given <- registryFlag args =
          given >>= \(flag, rest) -> goFlakeCommand command (withRegistryFlag flag opts) rest
    goFlakeCommand _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goFlakeCommand command opts (argument : rest) =
      flakeArgument command argument rest >>= \(next, after) -> goFlakeCommand next opts after
    -- Sub-parser for push: flags and explicit store paths in any order.
    -- The paths are gathered with the last first.
    goPush opts pushArgs [] = Right opts {optCommand = CmdPush pushArgs {paPaths = reverse (paPaths pushArgs)}}
    goPush opts _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goPush opts pushArgs ("--store" : dir : rest) =
      goPush (opts {optStore = Just dir}) pushArgs rest
    goPush opts pushArgs ("--cache" : url : rest) =
      goPush opts (pushArgs {paCacheUrl = Just url}) rest
    goPush opts pushArgs ("--key-file" : path : rest) =
      goPush opts (pushArgs {paKeyFile = Just path}) rest
    goPush opts pushArgs ("--secret-key-file" : path : rest) =
      goPush opts (pushArgs {paSecretKeyFile = Just path}) rest
    goPush opts pushArgs ("--compression" : value : rest) =
      goPush opts (pushArgs {paCompressionArg = Just value}) rest
    goPush opts pushArgs ("--all" : rest) =
      goPush opts (pushArgs {paAll = True}) rest
    goPush _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goPush _ _ (arg@('-' : _) : _) = Left ("unknown push flag: " ++ arg)
    goPush opts pushArgs (path : rest) =
      goPush opts (pushArgs {paPaths = path : paPaths pushArgs}) rest
    -- They are gathered with the last first.
    goInit opts initArgs [] = Right opts {optCommand = CmdInit initArgs {iaDefinitions = reverse (iaDefinitions initArgs)}}
    goInit opts _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goInit opts initArgs ("--force" : rest) = goInit opts initArgs {iaOverwrite = ReplaceExisting} rest
    goInit opts initArgs ("--nova-pkgs" : commit : rest) = goInit opts initArgs {iaSetCommit = Just commit} rest
    goInit opts initArgs (flag : definition : rest) | flag `elem` defineFlags = goInit opts initArgs {iaDefinitions = definition : iaDefinitions initArgs} rest
    goInit _ _ [flag] | flag `elem` "--nova-pkgs" : defineFlags = Left (flag ++ " requires a value")
    goInit opts initArgs (('-' : 'D' : definition) : rest) = goInit opts initArgs ("-D" : definition : rest)
    goInit _ _ (arg@('-' : _) : _) = Left ("unknown init flag: " ++ arg)
    goInit opts initArgs (arg : rest) = case iaFolder initArgs of
      Nothing -> goInit opts initArgs {iaFolder = Just arg} rest
      Just _ -> Left ("init: unexpected argument '" ++ arg ++ "'")
    -- Sub-parser for the commands on nova-nix itself.
    goSelf _ [] = Left "self: expected a subcommand (install, upgrade, uninstall)"
    goSelf opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goSelf opts ("upgrade" : rest) = goSelfUpgrade opts Nothing MakeChanges rest
    goSelf opts ("install" : rest) = goSelfInstall opts (WholeInstall OneUser) WhereFileVault Nothing AskFirst MakeChanges rest
    goSelf opts ("uninstall" : rest) = goSelfUninstall opts OneUser KeepStore Nothing AskFirst MakeChanges rest
    goSelf _ (sub : _) = Left ("unknown self subcommand: " ++ sub ++ " (expected: install, upgrade, uninstall)")
    goSelfInstall opts scope asked owner confirmation changes [] = case owner of
      Nothing -> Right opts {optCommand = CmdSelfInstall scope asked confirmation changes}
      Just user
        | scope == StoreOnly -> Right opts {optCommand = CmdSelfStorePart (SetUpStore asked) user confirmation changes}
        | scope == WholeInstall EveryUser -> Right opts {optCommand = CmdSelfDaemonPart (InstallDaemon asked) user confirmation changes}
        | otherwise -> Left "self install: --owner goes with --store-only or --daemon"
    goSelfInstall opts _ _ _ _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goSelfInstall opts scope asked owner confirmation changes ("--store-only" : rest)
      | scope == WholeInstall EveryUser = Left storeOfOneUser
      | otherwise = goSelfInstall opts StoreOnly asked owner confirmation changes rest
    goSelfInstall opts scope asked owner confirmation changes ("--daemon" : rest)
      | scope == StoreOnly = Left storeOfOneUser
      | otherwise = goSelfInstall opts (WholeInstall EveryUser) asked owner confirmation changes rest
    goSelfInstall opts scope _ owner confirmation changes ("--encrypt" : rest) = goSelfInstall opts scope EncryptAnyway owner confirmation changes rest
    goSelfInstall opts scope asked _ confirmation changes ("--owner" : value : rest) =
      ownerId value >>= \user -> goSelfInstall opts scope asked (Just user) confirmation changes rest
    goSelfInstall opts scope asked owner _ changes ("--yes" : rest) = goSelfInstall opts scope asked owner AssumeYes changes rest
    goSelfInstall opts scope asked owner confirmation _ ("--dry-run" : rest) = goSelfInstall opts scope asked owner confirmation DryRun rest
    goSelfInstall _ _ _ _ _ _ ["--owner"] = Left ownerNeedsValue
    goSelfInstall _ _ _ _ _ _ (arg : _) = Left ("unknown self install argument: " ++ arg)
    storeOfOneUser = "self install: --store-only sets up the store of one user, so it does not go with --daemon"
    ownerNeedsValue = "--owner requires a value"
    -- Root owns no store of one user.
    ownerId value =
      userId value >>= \case
        0 -> Left ownerIsRoot
        user -> Right user
    ownerIsRoot = "--owner takes the id of a user other than root here"
    goSelfUninstall opts audience store owner confirmation changes [] = case owner of
      Nothing -> Right opts {optCommand = CmdSelfUninstall audience store confirmation changes}
      Just user
        -- Root logged in as root owns the store of an install for every user.
        | audience == EveryUser -> Right opts {optCommand = CmdSelfDaemonPart (UninstallDaemon store) user confirmation changes}
        | user == 0 -> Left ownerIsRoot
        | store == RemoveStore -> Right opts {optCommand = CmdSelfStorePart TakeDownStore user confirmation changes}
        | otherwise -> Left "self uninstall: --owner goes with --remove-store or --daemon"
    goSelfUninstall opts _ _ _ _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goSelfUninstall opts _ store owner confirmation changes ("--daemon" : rest) = goSelfUninstall opts EveryUser store owner confirmation changes rest
    goSelfUninstall opts audience _ owner confirmation changes ("--remove-store" : rest) = goSelfUninstall opts audience RemoveStore owner confirmation changes rest
    goSelfUninstall opts audience store _ confirmation changes ("--owner" : value : rest) =
      userId value >>= \user -> goSelfUninstall opts audience store (Just user) confirmation changes rest
    goSelfUninstall opts audience store owner _ changes ("--yes" : rest) = goSelfUninstall opts audience store owner AssumeYes changes rest
    goSelfUninstall opts audience store owner confirmation _ ("--dry-run" : rest) = goSelfUninstall opts audience store owner confirmation DryRun rest
    goSelfUninstall _ _ _ _ _ _ ["--owner"] = Left ownerNeedsValue
    goSelfUninstall _ _ _ _ _ _ (arg : _) = Left ("unknown self uninstall argument: " ++ arg)
    -- The version is not read here, so that a wrong one is refused by the
    -- command with its own message.
    goSelfUpgrade opts named changes [] = Right opts {optCommand = CmdSelfUpgrade named changes}
    goSelfUpgrade opts _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goSelfUpgrade opts named _ ("--dry-run" : rest) = goSelfUpgrade opts named DryRun rest
    goSelfUpgrade _ _ _ (arg@('-' : _) : _) = Left ("unknown self upgrade flag: " ++ arg)
    goSelfUpgrade opts Nothing changes (arg : rest) = goSelfUpgrade opts (Just arg) changes rest
    goSelfUpgrade _ (Just _) _ (arg : _) = Left ("self upgrade: unexpected argument '" ++ arg ++ "'")
    goPc _ [] = Left ("pc: expected a subcommand (" ++ pcVerbs ++ ")")
    goPc opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goPc opts ("switch" : rest) = goPcSwitch opts LeaveHandChanges Nothing MakeChanges rest
    goPc opts ("rollback" : rest) = goPcRollback opts LeaveHandChanges Nothing MakeChanges rest
    goPc opts ("history" : rest) = goPcHistory opts rest
    goPc opts ("remove" : rest) = goPcRemove opts LeaveHandChanges MakeChanges rest
    goPc _ (sub : _) = Left ("unknown pc subcommand: " ++ sub ++ " (expected: " ++ pcVerbs ++ ")")
    pcVerbs = "switch, rollback, history, remove"
    goPcSwitch opts hand file changes [] = Right opts {optCommand = CmdPc (PcSwitch hand file changes)}
    goPcSwitch opts _ _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goPcSwitch opts _ file changes ("--force" : rest) = goPcSwitch opts ReplaceHandChanges file changes rest
    goPcSwitch opts hand file _ ("--dry-run" : rest) = goPcSwitch opts hand file DryRun rest
    goPcSwitch _ _ _ _ (arg@('-' : _) : _) = Left ("unknown pc switch flag: " ++ arg)
    goPcSwitch opts hand Nothing changes (path : rest) = goPcSwitch opts hand (Just path) changes rest
    goPcSwitch _ _ (Just _) _ (arg : _) = Left ("pc switch: unexpected argument '" ++ arg ++ "'")
    goPcRollback opts hand to changes [] = Right opts {optCommand = CmdPc (PcRollback hand to changes)}
    goPcRollback opts _ _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goPcRollback opts _ to changes ("--force" : rest) = goPcRollback opts ReplaceHandChanges to changes rest
    goPcRollback opts hand to _ ("--dry-run" : rest) = goPcRollback opts hand to DryRun rest
    goPcRollback opts hand _ changes ("--to" : number : rest) = goPcRollback opts hand (Just number) changes rest
    goPcRollback _ _ _ _ ["--to"] = Left "--to requires a value"
    goPcRollback _ _ _ _ (arg : _) = Left ("unknown pc rollback argument: " ++ arg)
    goPcHistory opts [] = Right opts {optCommand = CmdPc PcHistory}
    goPcHistory opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goPcHistory _ (arg : _) = Left ("unknown pc history argument: " ++ arg)
    goPcRemove opts hand changes [] = Right opts {optCommand = CmdPc (PcRemove hand changes)}
    goPcRemove opts _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goPcRemove opts _ changes ("--force" : rest) = goPcRemove opts ReplaceHandChanges changes rest
    goPcRemove opts hand _ ("--dry-run" : rest) = goPcRemove opts hand DryRun rest
    goPcRemove _ _ _ (arg : _) = Left ("unknown pc remove argument: " ++ arg)
    -- Sub-parser for store maintenance verbs.
    goStore _ [] = Left ("store: expected a subcommand (" ++ storeVerbs ++ ")")
    goStore opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goStore opts ("add" : rest) = goStoreAdd opts noAddFlags rest
    goStore opts ("add-fixed" : rest) = goStoreAddFixed opts FlatIngestion [] rest
    goStore opts ("delete" : rest) = goStoreDelete opts [] rest
    goStore opts ("gc" : rest) = goStoreGc opts GcDelete rest
    -- Upstream's command takes the American spelling as well.
    goStore opts (word : rest)
      | word `elem` ["optimise", "optimize"] = goStoreOptimise opts rest
    goStore _ (sub : _) = Left ("unknown store subcommand: " ++ sub ++ " (expected: " ++ storeVerbs ++ ")")
    storeVerbs = "add, add-fixed, delete, gc, optimise"
    -- store add reads the command line in order, as upstream's command
    -- does: a flag's value is parsed as the flag is read, and the first
    -- that is refused ends the line there; and it takes one path,
    -- refusing a second as it reads it, in upstream's words.
    goStoreAdd opts flags []
      | Just path <- afPath flags = Right opts {optCommand = CmdStoreAdd (Right (StoreAddArgs path (afName flags) (afMethod flags) (afHashAlgo flags) (afChanges flags)))}
      | otherwise = Left "store add: name the path to add"
    goStoreAdd opts _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goStoreAdd opts flags ("--store" : dir : rest) =
      goStoreAdd (opts {optStore = Just dir}) flags rest
    goStoreAdd opts flags (flag : name : rest)
      | flag `elem` nameFlags = goStoreAdd opts flags {afName = Just name} rest
    goStoreAdd opts flags ("--mode" : mode : rest) =
      either (addRefused opts) (\method -> goStoreAdd opts flags {afMethod = method} rest) (parseSourceMethod (T.pack mode))
    goStoreAdd opts flags ("--hash-algo" : algo : rest) =
      either (addRefused opts) (const (goStoreAdd opts flags {afHashAlgo = T.pack algo} rest)) (parseHashAlgo (T.pack algo))
    goStoreAdd opts flags ("--dry-run" : rest) =
      goStoreAdd opts flags {afChanges = DryRun} rest
    goStoreAdd _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goStoreAdd _ _ (arg@('-' : _) : _) = Left ("unknown store add flag: " ++ arg)
    goStoreAdd opts flags (path : rest)
      | Nothing <- afPath flags = goStoreAdd opts flags {afPath = Just path} rest
      | otherwise = Left ("store add: unexpected argument '" ++ path ++ "'")
    addRefused opts refusal = Right opts {optCommand = CmdStoreAdd (Left refusal)}
    -- store add-fixed takes its flags among its arguments, as nix-store
    -- reads an operation's flags, and its first argument is the algorithm.
    -- The arguments are gathered last first, and put in order at the end.
    goStoreAddFixed opts method gathered [] = case reverse gathered of
      [] -> Left "store add-fixed: first argument must be hash algorithm"
      algo : paths -> Right opts {optCommand = CmdStoreAddFixed method algo paths}
    goStoreAddFixed opts _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goStoreAddFixed opts method gathered ("--store" : dir : rest) =
      goStoreAddFixed (opts {optStore = Just dir}) method gathered rest
    goStoreAddFixed opts _ gathered ("--recursive" : rest) = goStoreAddFixed opts NarIngestion gathered rest
    goStoreAddFixed _ _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goStoreAddFixed _ _ _ (arg@('-' : _) : _) = Left ("unknown store add-fixed flag: " ++ arg)
    goStoreAddFixed opts method gathered (arg : rest) = goStoreAddFixed opts method (arg : gathered) rest
    -- store delete's paths are gathered with the last first.
    goStoreDelete opts paths []
      | null paths = Left "store delete: name at least one store path"
      | otherwise = Right opts {optCommand = CmdStoreDelete (reverse paths)}
    goStoreDelete opts _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goStoreDelete opts paths ("--store" : dir : rest) =
      goStoreDelete (opts {optStore = Just dir}) paths rest
    goStoreDelete _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goStoreDelete _ _ (arg@('-' : _) : _) = Left ("unknown store delete flag: " ++ arg)
    goStoreDelete opts paths (path : rest) =
      goStoreDelete opts (path : paths) rest
    -- Each of store gc's flags asks for a listing of its own in place of the
    -- collection, so the two together are refused, in the words upstream
    -- refuses a pair of its command's flags in.
    goStoreGc opts mode [] = Right opts {optCommand = CmdStoreGc mode}
    goStoreGc opts _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goStoreGc opts mode ("--store" : dir : rest) =
      goStoreGc (opts {optStore = Just dir}) mode rest
    goStoreGc _ GcDryRun ("--print-roots" : _) = Left twoGcListings
    goStoreGc _ GcPrintRoots ("--dry-run" : _) = Left twoGcListings
    goStoreGc opts _ ("--print-roots" : rest) = goStoreGc opts GcPrintRoots rest
    goStoreGc opts _ ("--dry-run" : rest) = goStoreGc opts GcDryRun rest
    goStoreGc _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goStoreGc _ _ (arg : _) = Left ("unknown store gc argument: " ++ arg)
    twoGcListings = "store gc: options --print-roots and --dry-run cannot be combined"
    goStoreOptimise opts [] = Right opts {optCommand = CmdStoreOptimise}
    goStoreOptimise opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goStoreOptimise opts ("--store" : dir : rest) =
      goStoreOptimise (opts {optStore = Just dir}) rest
    goStoreOptimise _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goStoreOptimise _ (arg : _) = Left ("unknown store optimise argument: " ++ arg)
    -- The daemon's verbs, which nova-nix adds to upstream's daemon command:
    -- a first argument that is not one is a flag of the daemon itself.
    goDaemonWord opts ("install" : rest) = goDaemonInstall opts Nothing Nothing Nothing MakeChanges rest
    goDaemonWord opts ("uninstall" : rest) = goDaemonUninstall opts Nothing MakeChanges rest
    goDaemonWord opts ("grant-devices" : rest) = goDaemonGrantDevices opts rest
    goDaemonWord opts args = goDaemon opts DefaultTrust Nothing args
    -- The install takes the store and how many build accounts to make of
    -- each kind, as the text it was given: the counts are not read here, so
    -- that a number out of range is refused by the command with its own
    -- message.
    goDaemonInstall opts accounts fixedOutput owner changes [] = Right opts {optCommand = CmdDaemonInstall accounts fixedOutput owner changes}
    goDaemonInstall opts _ _ _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goDaemonInstall opts accounts fixedOutput owner changes ("--store" : dir : rest) = goDaemonInstall (opts {optStore = Just dir}) accounts fixedOutput owner changes rest
    goDaemonInstall opts _ fixedOutput owner changes ("--build-accounts" : count : rest) = goDaemonInstall opts (Just count) fixedOutput owner changes rest
    goDaemonInstall opts accounts _ owner changes ("--fixed-output-accounts" : count : rest) = goDaemonInstall opts accounts (Just count) owner changes rest
    goDaemonInstall opts accounts fixedOutput _ changes ("--owner" : value : rest) =
      userId value >>= \user -> goDaemonInstall opts accounts fixedOutput (Just user) changes rest
    goDaemonInstall opts accounts fixedOutput owner _ ("--dry-run" : rest) = goDaemonInstall opts accounts fixedOutput owner DryRun rest
    goDaemonInstall _ _ _ _ _ ["--owner"] = Left ownerNeedsValue
    goDaemonInstall _ _ _ _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goDaemonInstall _ _ _ _ _ (arg : _) = Left ("unknown daemon install argument: " ++ arg)
    -- The uninstall takes the store and the owner, and no count of accounts.
    goDaemonUninstall opts owner changes [] = Right opts {optCommand = CmdDaemonUninstall owner changes}
    goDaemonUninstall opts _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goDaemonUninstall opts owner changes ("--store" : dir : rest) = goDaemonUninstall (opts {optStore = Just dir}) owner changes rest
    goDaemonUninstall opts _ changes ("--owner" : value : rest) =
      userId value >>= \user -> goDaemonUninstall opts (Just user) changes rest
    goDaemonUninstall opts owner _ ("--dry-run" : rest) = goDaemonUninstall opts owner DryRun rest
    goDaemonUninstall _ _ _ ["--owner"] = Left ownerNeedsValue
    goDaemonUninstall _ _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goDaemonUninstall _ _ _ (arg : _) = Left ("unknown daemon uninstall argument: " ++ arg)
    -- The largest id is the one chown reads as no change.
    userId value = case readMaybe value :: Maybe Integer of
      Just user | all isDigit value, user >= 0, user < toInteger (maxBound :: Word32) -> Right (fromInteger user)
      _ -> Left ("--owner takes the id of a user, not '" ++ value ++ "'")
    -- The grant of the devices takes no argument.
    goDaemonGrantDevices opts [] = Right opts {optCommand = CmdDaemonGrantDevices}
    goDaemonGrantDevices opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goDaemonGrantDevices _ (arg : _) = Left ("unknown daemon grant-devices argument: " ++ arg)
    -- Sub-parser for daemon: a later trust flag replaces an earlier one, as
    -- upstream's handlers assign it.
    goDaemon opts trust socketPath [] = Right opts {optCommand = CmdDaemon trust socketPath}
    goDaemon opts _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goDaemon opts trust socketPath ("--store" : dir : rest) =
      goDaemon (opts {optStore = Just dir}) trust socketPath rest
    goDaemon opts trust _ ("--socket-path" : path : rest) = goDaemon opts trust (Just path) rest
    goDaemon opts _ socketPath ("--force-trusted" : rest) = goDaemon opts ForceTrusted socketPath rest
    goDaemon opts _ socketPath ("--force-untrusted" : rest) = goDaemon opts ForceUntrusted socketPath rest
    goDaemon opts _ socketPath ("--default-trust" : rest) = goDaemon opts DefaultTrust socketPath rest
    goDaemon _ _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goDaemon _ _ _ (arg : _) = Left ("unknown daemon argument: " ++ arg)
    -- Sub-parser for profile verbs.
    goProfile _ [] = Left ("profile: expected a subcommand (" ++ profileVerbs ++ ")")
    goProfile opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goProfile opts ("add" : rest) = goTarget AddsToProfile opts emptyBuildArgs rest
    goProfile opts ("remove" : rest) = goProfileRemove opts DefaultProfile [] [] rest
    goProfile opts ("upgrade" : rest) = goProfileUpgrade opts (UpgradeArgs DefaultProfile [] [] MakeChanges TextOutput IndentedOnTerminal) rest
    goProfile opts ("list" : rest) = goProfileList opts DefaultProfile TextOutput IndentedOnTerminal rest
    goProfile opts ("history" : rest) = goProfileHistory opts DefaultProfile rest
    goProfile opts ("rollback" : rest) = goGenerations RollsBack opts DefaultProfile [] MakeChanges rest
    goProfile opts ("wipe-history" : rest) = goGenerations WipesHistory opts DefaultProfile [] MakeChanges rest
    goProfile _ (sub : _) = Left ("unknown profile subcommand: " ++ sub ++ " (expected: " ++ profileVerbs ++ ")")
    profileVerbs = "add, remove, upgrade, list, history, rollback, wipe-history"
    -- The flags' matchers come before the arguments', each in the order
    -- given, as upstream runs a flag's handler as it reads the flag and
    -- the arguments' once the line is read.
    goProfileRemove opts profile flagged named [] =
      (\selection -> opts {optCommand = CmdProfileRemove profile selection}) <$> packageSelection "profile remove" (flagged ++ map (Selected . PackageNamed) named)
    goProfileRemove opts _ _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goProfileRemove opts profile flagged named ("--store" : dir : rest) =
      goProfileRemove (opts {optStore = Just dir}) profile flagged named rest
    goProfileRemove opts _ flagged named ("--profile" : path : rest) =
      goProfileRemove opts (ProfileAt path) flagged named rest
    goProfileRemove opts profile flagged named ("--regex" : regex : rest) =
      goProfileRemove opts profile (flagged ++ [Selected (PackagesMatching regex)]) named rest
    goProfileRemove opts profile flagged named ("--all" : rest) =
      goProfileRemove opts profile (flagged ++ [SelectedAll]) named rest
    goProfileRemove _ _ _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goProfileRemove _ _ _ _ (arg@('-' : _) : _) = Left ("unknown profile remove flag: " ++ arg)
    goProfileRemove opts profile flagged named (element : rest) =
      goProfileRemove opts profile flagged (named ++ [element]) rest
    -- An upgrade evaluates flakes and builds what they hold, so it takes the
    -- flags of both beside its own.
    goProfileUpgrade opts given [] = do
      packages <- packageSelection "profile upgrade" (uaFlagged given ++ map (Selected . PackageNamed) (uaNamed given))
      use <- case (uaChanges given, uaOutput given) of
        (MakeChanges, TextOutput) -> Right MakeUpgrades
        (MakeChanges, JsonOutput) -> Left "profile upgrade: --json prints what there is to upgrade, and needs --dry-run"
        (DryRun, TextOutput) -> Right TellUpgrades
        (DryRun, JsonOutput) -> Right (ReportUpgrades (uaLayout given))
      Right opts {optCommand = CmdProfileUpgrade (uaProfile given) packages use}
    goProfileUpgrade opts _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goProfileUpgrade opts given ("--store" : dir : rest) = goProfileUpgrade (opts {optStore = Just dir}) given rest
    goProfileUpgrade opts given args
      | Just (change, rest) <- evaluationFlag args <|> builderFlag args = change opts >>= \changed -> goProfileUpgrade changed given rest
      | Just (apply, rest) <- lookupPathFlag args = goProfileUpgrade (apply opts) given rest
      | Just taken <- registryFlag args =
          taken >>= \(flag, rest) -> goProfileUpgrade (withRegistryFlag flag opts) given rest
      | Just taken <- lockFlag UsesFlake args =
          taken >>= \(flag, rest) -> goProfileUpgrade (opts {optLockFlags = optLockFlags opts ++ [flag]}) given rest
    goProfileUpgrade opts given (flag : features : rest)
      | flag == extraFeaturesFlag = goProfileUpgrade (withFeatures features opts) given rest
    goProfileUpgrade opts given ("--exec-wrapper" : spec : rest) = goProfileUpgrade (opts {optExecWrappers = optExecWrappers opts ++ [spec]}) given rest
    goProfileUpgrade opts given ("--profile" : path : rest) = goProfileUpgrade opts given {uaProfile = ProfileAt path} rest
    goProfileUpgrade opts given ("--regex" : regex : rest) = goProfileUpgrade opts given {uaFlagged = uaFlagged given ++ [Selected (PackagesMatching regex)]} rest
    goProfileUpgrade opts given ("--all" : rest) = goProfileUpgrade opts given {uaFlagged = uaFlagged given ++ [SelectedAll]} rest
    goProfileUpgrade opts given ("--dry-run" : rest) = goProfileUpgrade opts given {uaChanges = DryRun} rest
    goProfileUpgrade opts given ("--json" : rest) = goProfileUpgrade opts given {uaOutput = JsonOutput} rest
    goProfileUpgrade opts given (flag : rest)
      | Just layout <- layoutFlag flag = goProfileUpgrade opts given {uaLayout = layout} rest
    goProfileUpgrade _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goProfileUpgrade _ _ (arg@('-' : _) : _) = Left ("unknown profile upgrade flag: " ++ arg)
    goProfileUpgrade opts given (package : rest) = goProfileUpgrade opts given {uaNamed = uaNamed given ++ [package]} rest
    goProfileList opts profile output layout [] = Right opts {optCommand = CmdProfileList profile (listFormat output layout)}
    goProfileList opts _ _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goProfileList opts profile output layout ("--store" : dir : rest) =
      goProfileList (opts {optStore = Just dir}) profile output layout rest
    goProfileList opts _ output layout ("--profile" : path : rest) =
      goProfileList opts (ProfileAt path) output layout rest
    goProfileList opts profile _ layout ("--json" : rest) = goProfileList opts profile JsonOutput layout rest
    -- Each sets the layout, the later winning, and has no effect without
    -- --json, as upstream's flags of these names (MixPrintJSON in
    -- common-args.hh, from 2.34.9).
    goProfileList opts profile output _ ("--pretty" : rest) = goProfileList opts profile output Indented rest
    goProfileList opts profile output _ ("--no-pretty" : rest) = goProfileList opts profile output Compact rest
    goProfileList _ _ _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goProfileList _ _ _ _ (arg : _) = Left ("unknown profile list argument: " ++ arg)
    -- Sub-parser for the commands on the flake registries.  --store is
    -- taken as upstream's take it, a setting every command accepts, though
    -- only pin opens a store.
    goRegistry _ [] = Left ("registry: expected a subcommand (" ++ registryWords ++ ")")
    goRegistry opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goRegistry opts (word : rest) = case lookup word [(registryWord verb, verb) | verb <- [minBound .. maxBound]] of
      Just verb -> goRegistryVerb verb opts Nothing [] rest
      Nothing -> Left ("unknown registry subcommand: " ++ word ++ " (expected: " ++ registryWords ++ ")")
    registryWords = intercalate ", " (map registryWord [minBound .. maxBound])
    -- The references are gathered last first.
    goRegistryVerb verb opts file gathered [] =
      (\asked -> opts {optCommand = CmdRegistry asked}) <$> registryAsked verb file (reverse gathered)
    goRegistryVerb _ opts _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goRegistryVerb verb opts file gathered (flag : features : rest)
      | flag == extraFeaturesFlag = goRegistryVerb verb (withFeatures features opts) file gathered rest
    goRegistryVerb verb opts file gathered ("--store" : dir : rest) =
      goRegistryVerb verb (opts {optStore = Just dir}) file gathered rest
    -- Of the commands here a pin alone looks a reference up and lets a flag
    -- say what one is, as upstream's does.
    goRegistryVerb PinsReference opts file gathered args@("--override-flake" : _)
      | Just given <- registryFlag args =
          given >>= \(flag, rest) -> goRegistryVerb PinsReference (withRegistryFlag flag opts) file gathered rest
    -- An empty path is the user's registry, as upstream's flag reads one.
    goRegistryVerb verb opts _ gathered ("--registry" : path : rest)
      | changesRegistry verb = goRegistryVerb verb opts (if null path then Nothing else Just path) gathered rest
    goRegistryVerb _ _ _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goRegistryVerb verb _ _ _ (arg@('-' : _) : _) = Left ("unknown registry " ++ registryWord verb ++ " flag: " ++ arg)
    goRegistryVerb verb opts file gathered (reference : rest) = goRegistryVerb verb opts file (reference : gathered) rest
    registryAsked verb file references = case (verb, references) of
      (ListsRegistries, []) -> Right RegistryList
      (ListsRegistries, extra : _) -> Left ("registry list: unexpected argument '" ++ extra ++ "'")
      (AddsEntry, [from, to]) -> Right (RegistryAdd file from to)
      (AddsEntry, _) -> Left "registry add: name the flake reference to map and the one to map it to"
      (RemovesEntry, [from]) -> Right (RegistryRemove file from)
      (RemovesEntry, _) -> Left "registry remove: name one flake reference"
      (PinsReference, [from]) -> Right (RegistryPin file from Nothing)
      (PinsReference, [from, to]) -> Right (RegistryPin file from (Just to))
      (PinsReference, _) -> Left "registry pin: name the flake reference to pin, and then the one to pin it to where that is another"
      (ResolvesReferences, _) -> Right (RegistryResolve references)
    -- Sub-parser for key verbs.  The last --key-name given is the name,
    -- as upstream's flag handler sets it each time it is read.  --store is
    -- taken and unused, as upstream's key commands take it, a setting
    -- every command accepts.
    goKey _ [] = Left "key: expected a subcommand (generate-secret, convert-secret-to-public)"
    goKey opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goKey opts ("generate-secret" : rest) = goKeyGenerate opts Nothing rest
    goKey opts ("convert-secret-to-public" : rest) = goKeyConvert opts rest
    goKey _ (sub : _) = Left ("unknown key subcommand: " ++ sub ++ " (expected: generate-secret, convert-secret-to-public)")
    goKeyGenerate opts keyName [] = maybe (Left "key generate-secret: required argument '--key-name' is missing") (\name -> Right opts {optCommand = CmdKeyGenerateSecret name}) keyName
    goKeyGenerate opts _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goKeyGenerate opts _ ("--key-name" : name : rest) = goKeyGenerate opts (Just name) rest
    goKeyGenerate opts keyName ("--store" : dir : rest) = goKeyGenerate (opts {optStore = Just dir}) keyName rest
    goKeyGenerate _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goKeyGenerate _ _ (arg : _) = Left ("unknown key generate-secret argument: " ++ arg)
    goKeyConvert opts [] = Right opts {optCommand = CmdKeyConvertSecretToPublic}
    goKeyConvert opts (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goKeyConvert opts ("--store" : dir : rest) = goKeyConvert (opts {optStore = Just dir}) rest
    goKeyConvert _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goKeyConvert _ (arg : _) = Left ("unknown key convert-secret-to-public argument: " ++ arg)
    listFormat output layout = case output of
      TextOutput -> ListText
      JsonOutput -> ListJson layout
    goProfileHistory opts profile [] = Right opts {optCommand = CmdProfileHistory profile}
    goProfileHistory opts _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goProfileHistory opts profile ("--store" : dir : rest) =
      goProfileHistory (opts {optStore = Just dir}) profile rest
    goProfileHistory opts _ ("--profile" : path : rest) =
      goProfileHistory opts (ProfileAt path) rest
    goProfileHistory _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goProfileHistory _ _ (arg : _) = Left ("unknown profile history argument: " ++ arg)
    -- The values of the command's flag are kept in order.  Upstream reads
    -- each --to as its handler meets it, so every one must read, and the
    -- last wins; --older-than is kept as a string until the command runs,
    -- so only the last is read.
    goGenerations kind opts profile values changes [] = Right opts {optCommand = generationCommand kind profile values changes}
    goGenerations _ opts _ _ _ (flag : _) | Just answer <- answered flag = Right opts {optCommand = answer}
    goGenerations kind opts profile values changes ("--store" : dir : rest) =
      goGenerations kind (opts {optStore = Just dir}) profile values changes rest
    goGenerations kind opts _ values changes ("--profile" : path : rest) =
      goGenerations kind opts (ProfileAt path) values changes rest
    goGenerations kind opts profile values _ ("--dry-run" : rest) =
      goGenerations kind opts profile values DryRun rest
    goGenerations kind opts profile values changes (flag : given : rest)
      | flag == generationValueFlag kind = goGenerations kind opts profile (values ++ [given]) changes rest
    goGenerations _ _ _ _ _ [flag]
      | flag `elem` valueFlags = Left (flag ++ " requires a value")
    goGenerations kind _ _ _ _ (arg : _) = Left ("unknown " ++ generationWord kind ++ " argument: " ++ arg)
    generationCommand kind profile values = case kind of
      RollsBack -> CmdProfileRollback profile values
      WipesHistory -> CmdProfileWipeHistory profile (listToMaybe (reverse values))
    -- Upstream's two usage errors, in this parser's words.
    packageSelection command selected = case selected of
      [] -> Left (command ++ ": no packages specified")
      [SelectedAll] -> Right AllPackages
      _ -> case traverse selectedMatcher selected of
        Just (first : rest) -> Right (SomePackages (first :| rest))
        _ -> Left (command ++ ": --all cannot be used with package names or regular expressions")
    selectedMatcher entry = case entry of
      Selected matcher -> Just matcher
      SelectedAll -> Nothing
    -- What --help and --version answer.  Every parser takes them where a
    -- flag may stand and leaves the rest of the line unparsed: --version
    -- must report the build even when the command after it is one this
    -- build does not have, and a parser that rejected either would make
    -- 'eval --help' a usage error rather than a request.
    answered "--help" = Just CmdHelp
    answered "--version" = Just CmdVersion
    answered _ = Nothing
    -- The flags of every command that evaluates, each with what it changes
    -- and the arguments after it.
    evaluationFlag arguments = case arguments of
      "--substituter" : url : rest -> changed (\opts -> opts {optSubstituter = Just url}) rest
      "--trusted-key" : key : rest -> changed (\opts -> opts {optTrustedKey = Just key}) rest
      "--restrict-eval" : rest -> changed (\opts -> opts {optRestrictEval = True}) rest
      "--trace-verbose" : rest -> changed (\opts -> opts {optTraceVerbose = True}) rest
      "--no-allow-import-from-derivation" : rest -> changed (\opts -> opts {optNoAllowImportFromDerivation = True}) rest
      "--fallback" : rest -> changed (\opts -> opts {optFallback = True}) rest
      flag : rest
        | Just purity <- purityFlag flag -> changed (\opts -> opts {optPurity = purity}) rest
        | Just accepts <- acceptFlakeConfigFlag flag -> changed (\opts -> opts {optAcceptFlakeConfig = Just accepts}) rest
        | Just mode <- sandboxFlag flag -> changed (\opts -> opts {optSandbox = Just mode}) rest
        | Just substitutes <- substituteFlag flag -> changed (\opts -> opts {optSubstitute = Just substitutes}) rest
      _ -> Nothing
      where
        changed change rest = Just (Right . change, rest)
    -- Those of a command whose evaluation or build can run a builder.
    builderFlag arguments = case arguments of
      flag : rest | flag `elem` keepFailedFlags -> Just (\opts -> Right opts {optKeepFailed = True}, rest)
      flag : value : rest | Just seconds <- secondsFlag flag value -> Just (seconds, rest)
      _ -> Nothing
    -- What each of eval's other output flags sets.  --raw, --xml and --json
    -- assign the one output kind --aterm does, so the last given stands,
    -- and --no-location is read whatever the kind is, as upstream reads it.
    outputFlag "--raw" = Just (\opts -> opts {optOutput = OutputValue AsRaw})
    outputFlag "--xml" = Just (\opts -> opts {optOutput = OutputValue AsXml})
    outputFlag "--json" = Just (\opts -> opts {optOutput = OutputValue AsJson})
    outputFlag "--no-location" = Just (\opts -> opts {optLocations = XmlWithoutLocations})
    outputFlag _ = Nothing
    -- Upstream's three flags for the @sandbox@ setting
    -- (@BaseSetting<SandboxMode>::convertToArg@ in globals.cc).  Each is
    -- registered under the setting's older names too, and a later
    -- registration of a name replaces an earlier one (@Args::addFlag@ in
    -- args.cc), so upstream's @--build-use-chroot@ and @--build-use-sandbox@
    -- are @--relaxed-sandbox@.  Upstream lists no alias among its flags
    -- (@Args::toJSON@ in args.cc), and the reference lists none.
    sandboxFlag "--sandbox" = Just SandboxEnabled
    sandboxFlag "--no-sandbox" = Just SandboxDisabled
    sandboxFlag "--relaxed-sandbox" = Just SandboxRelaxed
    sandboxFlag "--build-use-chroot" = Just SandboxRelaxed
    sandboxFlag "--build-use-sandbox" = Just SandboxRelaxed
    sandboxFlag _ = Nothing
    -- Upstream's two flags for the @substitute@ setting, those of every
    -- Boolean setting (@BaseSetting<bool>::convertToArg@ in
    -- configuration.cc).  Both are registered under the setting's older
    -- name too, and the later registration holds it, so upstream's
    -- @--build-use-substitutes@ is @--no-substitute@, as the sandbox
    -- flags' older names are @--relaxed-sandbox@.
    substituteFlag "--substitute" = Just True
    substituteFlag "--no-substitute" = Just False
    substituteFlag "--build-use-substitutes" = Just False
    substituteFlag _ = Nothing
    -- The flags upstream's legacy commands take for the two limits on a
    -- builder's time, each the setting's name, followed by the number of
    -- seconds, which is refused, after error:, as upstream's flag refuses
    -- it.
    secondsFlag flag value = case flag of
      "--timeout" -> Just (\opts -> (\seconds -> opts {optTimeout = Just seconds}) <$> secondsIn "timeout" value)
      "--max-silent-time" -> Just (\opts -> (\seconds -> opts {optMaxSilentTime = Just seconds}) <$> secondsIn "max-silent-time" value)
      _ -> Nothing
    secondsIn setting value = either (Left . ("error: " ++) . T.unpack) Right (Config.parseSecondsFlag setting (TE.encodeUtf8 (T.pack value)))
    -- Flags that consume the following argument as their value.
    valueFlags =
      [extraFeaturesFlag, "-I", "--include", "--nix-path", "--extra-nix-path", "--store", "--substituter", "--trusted-key", "--exec-wrapper", "--expr", "--add-root", "--cache", "--key-file", "--secret-key-file", "--compression", "--profile", "--registry", "--priority", "--regex", "--to", "--older-than", "--key-name", "--socket-path", "--build-accounts", "--fixed-output-accounts", "--timeout", "--max-silent-time", "--mode", "--hash-algo"]
        ++ attrFlags
        ++ fileFlags
        ++ outLinkFlags
        ++ outFolderFlags
        ++ nameFlags
    -- CMake's spelling, which it takes with a space after it or without.
    defineFlags = ["-D", "--define"]
    -- Attribute selection, under both of upstream's spellings.
    attrFlags = ["-A", "--attr"]
    -- The file of a target, under both of upstream's spellings.
    fileFlags = ["-f", "--file"]
    -- The name store add gives a path, under both of upstream's
    -- spellings.
    nameFlags = ["-n", "--name"]
    -- The flags that give the lookup path entries: @-I@ and @--include@,
    -- and the two the @nix-path@ setting has.  Upstream takes a short
    -- flag's value attached to it (@-I./dir@ is @-I ./dir@) by expanding
    -- a compound argument.  A letter after the flag expands into one
    -- short flag per letter, so upstream's @-Inixpkgs=x@ is @-I@ with the
    -- value @-n@ and then more flags, which is no way to give an entry;
    -- compound arguments are not expanded here, so it is refused as an
    -- unknown flag.  Only @-I@ takes an attached value.
    lookupPathFlag ("-I" : val : rest) = Just (withInclude val, rest)
    lookupPathFlag ("--include" : val : rest) = Just (withInclude val, rest)
    lookupPathFlag (('-' : 'I' : attached@(first : _)) : rest)
      | not (isAsciiLower first || isAsciiUpper first) = Just (withInclude attached, rest)
    lookupPathFlag ("--nix-path" : val : rest) = Just (withNixPathFlag (SetNixPath val), rest)
    lookupPathFlag ("--extra-nix-path" : val : rest) = Just (withNixPathFlag (ExtendNixPath val), rest)
    lookupPathFlag _ = Nothing
    withInclude value opts = opts {optIncludes = optIncludes opts ++ [value]}
    withNixPathFlag nixPathFlag opts = opts {optNixPathFlags = optNixPathFlags opts ++ [nixPathFlag]}
    -- Upstream's setting flag for experimental features, which adds its
    -- value to the configured ones.
    extraFeaturesFlag = "--extra-experimental-features"
    withFeatures features opts = opts {optExtraExperimentalFeatures = optExtraExperimentalFeatures opts ++ [features]}
    withRegistryFlag flag opts = opts {optRegistryFlags = optRegistryFlags opts ++ [flag]}
    -- The result link, under both of nix-build's spellings.
    outLinkFlags = ["-o", "--out-link"]
    -- The folder of a bundle, whose short spelling is that of the link of a
    -- build, for where the result goes.
    outFolderFlags = ["-o", "--out-dir"]
    -- No result link, under both of nix-build's spellings.
    noOutLinkFlags = ["--no-out-link", "--no-link"]
    -- Upstream's keep-failed, under nix-build's two spellings; nix build
    -- takes only the long one.
    keepFailedFlags = ["-K", "--keep-failed"]
    -- The two spellings of derivation show's --recursive.
    recursiveFlags = ["-r", "--recursive"]
    -- develop's flags, under each of upstream's spellings: the short one,
    -- the long one and the name 2.24.9 gave it (the MixEnvironment
    -- constructor in command.cc and the CmdDevelop constructor in develop.cc,
    -- from 2.34.9).
    commandFlags = ["-c", "--command"]
    phaseFlags = [("--unpack", "unpack"), ("--configure", "configure"), ("--build", "build"), ("--check", "check"), ("--install", "install"), ("--installcheck", "installCheck")]
    ignoreEnvFlags = ["-i", "--ignore-env", "--ignore-environment"]
    keepFlags = ["-k", "--keep-env-var", "--keep"]
    unsetFlags = ["-u", "--unset-env-var", "--unset"]
    setFlags = ["-s", "--set-env-var"]
    developValueFlags = "--phase" : keepFlags ++ unsetFlags
    developing targetArgs change = targetArgs {baDevelop = change (baDevelop targetArgs)}
    -- The flags that pass a function an argument, each followed by the
    -- argument's name and its value, and what each makes of the value.
    autoArgKinds = [("--arg", AutoArgExpr), ("--argstr", AutoArgString)]
    autoArgFlags = map fst autoArgKinds
    autoArg flag value = ($ value) <$> lookup flag autoArgKinds
    autoArgShortfall = " requires a name and a value"
    withAutoArg name arg opts = opts {optAutoArgs = Map.insert name arg (optAutoArgs opts)}
