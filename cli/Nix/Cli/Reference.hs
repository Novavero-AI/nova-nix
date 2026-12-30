-- | The command line's reference: every command and flag, the nix.conf
-- settings the CLI reads, and the two renderings of them.
--
-- This module is the one place the CLI is documented.  @--help@ prints
-- 'helpLines', and @docs\/cli.json@ holds 'referenceJson', which the
-- project's site renders as its command-line reference; the test suite
-- fails while the committed file differs from it.  "Nix.Cli.Args" is the
-- grammar these entries describe, and the suite checks each flag against
-- it: every command an entry lists accepts the flag, and the parser asks
-- for a value exactly when the entry names an argument.
--
-- The commands and flags are enumerations, and their entries are total
-- functions of them, so a command or flag without documentation fails the
-- warning-clean build.  An example that shows output shows what the test
-- suite gets running it.  A summary or description marks code between
-- backticks, as Markdown does: @--help@ prints it without them, and the
-- site sets it as code.
module Nix.Cli.Reference
  ( -- * Commands
    CommandName (..),
    CommandEntry (..),
    Form (..),
    Example (..),
    codeMark,
    programName,
    commandNames,
    commandWords,
    commandInvocation,
    globalForm,
    command,
    exampleCommandLine,
    shellQuote,

    -- * Flags
    FlagName (..),
    FlagEntry (..),
    FlagScope (..),
    flagNames,
    flag,
    flagSpellings,
    globalFlags,

    -- * Configuration
    Configuration (..),
    Setting (..),
    configuration,

    -- * Hosts
    SystemConfDirSource (..),
    systemConfDirSource,
    systemConfDirName,

    -- * Renderings
    helpLines,
    helpWidth,
    wrapWords,
    referenceJson,
  )
where

import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Builder.Log (defaultLogLines)
import qualified Nix.Config as Config
import Nix.Daemon.BuildAccounts (defaultFixedOutputSlotCount, defaultSlotCount, maxSlotCount, unSlotCount)
import Nix.Eval.CallDepth (defaultMaxCallDepth)
import Nix.Fetch.Cache (defaultTarballTtl)
import Nix.Host (Host (..))
import Nix.HostPath (hostPathText)
import Nix.Http (defaultDownloadAttempts, defaultMaxRetryDelayMs, defaultRateLimitedDelayMs, defaultRetryDelayMs)
import Nix.Http.Timeout (defaultConnectTimeout, defaultStalledDownloadTimeout)
import Nix.Json (Json (..), renderIndentedJson)
import Nix.Push (pushCompressionValues)
import Nix.StateDir (posixStateDirectory)
import qualified System.FilePath.Posix as Posix
import qualified System.FilePath.Windows as Windows

-- ---------------------------------------------------------------------------
-- Commands
-- ---------------------------------------------------------------------------

-- | The commands, in the order the reference lists them.  The global
-- form, @nova-nix@ with no command, is 'globalForm'.
data CommandName
  = InitCommand
  | EvalCommand
  | InstantiateCommand
  | BuildCommand
  | BundleCommand
  | DevelopCommand
  | PrintDevEnvCommand
  | TrustCommand
  | DerivationShowCommand
  | FlakeLockCommand
  | FlakeUpdateCommand
  | FlakeCheckCommand
  | FlakeShowCommand
  | FlakeMetadataCommand
  | FlakeInfoCommand
  | FlakePrefetchCommand
  | FlakePrefetchInputsCommand
  | FlakeArchiveCommand
  | FlakeCloneCommand
  | FlakeInitCommand
  | FlakeNewCommand
  | PushCommand
  | StoreAddCommand
  | StoreAddFixedCommand
  | StoreDeleteCommand
  | StoreGcCommand
  | StoreOptimiseCommand
  | ProfileAddCommand
  | ProfileRemoveCommand
  | ProfileUpgradeCommand
  | ProfileListCommand
  | ProfileHistoryCommand
  | ProfileRollbackCommand
  | ProfileWipeHistoryCommand
  | RegistryListCommand
  | RegistryAddCommand
  | RegistryRemoveCommand
  | RegistryPinCommand
  | RegistryResolveCommand
  | KeyGenerateSecretCommand
  | KeyConvertSecretToPublicCommand
  | DaemonCommand
  | DaemonInstallCommand
  | DaemonUninstallCommand
  | DaemonGrantDevicesCommand
  | PcSwitchCommand
  | PcRollbackCommand
  | PcHistoryCommand
  | PcRemoveCommand
  | SelfInstallCommand
  | SelfUpgradeCommand
  | SelfUninstallCommand
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | What the reference says about a command, or about the global form.
data CommandEntry = CommandEntry
  { -- | The ways to invoke it, each with what it does in a line.
    commandForms :: !(NonEmpty Form),
    -- | What it does, in paragraphs, none of which holds a line break.
    commandDescription :: !(NonEmpty Text),
    -- | Command lines that use it, each with what it is for.
    commandExamples :: !(NonEmpty Example)
  }
  deriving (Eq, Show)

-- | One way to invoke a command.
data Form = Form
  { -- | What follows the command's words: its operands and any flag it
    -- cannot do without.  Empty for a command that takes neither.
    formArguments :: !Text,
    -- | What the form does, in a line.
    formSummary :: !Text
  }
  deriving (Eq, Show)

-- | A command line and what it is for.
data Example = Example
  { -- | What the command line is for, in a sentence.
    exampleDescription :: !Text,
    -- | The arguments after the program's name.
    exampleArguments :: !(NonEmpty Text),
    -- | What it prints on stdout, line by line.  Empty for an example
    -- whose output depends on the machine or the release, or that needs
    -- what the test suite does not have; the suite runs every example
    -- that shows output and compares.
    exampleOutput :: ![Text]
  }
  deriving (Eq, Show)

-- | What opens and closes a code span in the reference's text, as in
-- Markdown.
codeMark :: Char
codeMark = '`'

-- | Text set as code.
codeSpan :: Text -> Text
codeSpan text = T.singleton codeMark <> text <> T.singleton codeMark

-- | What the reference says the @nix-path@ setting is: the entries after
-- the @-I@ ones, what replaces and changes them, and the default entries
-- that follow them, with the system state directory they are found in and
-- the entries Windows adds.
nixPathDescription :: Text
nixPathDescription =
  "The search path `<name>` is looked up in, entries separated by spaces, each a path or `NAME=PATH`, after the `-I` entries; a set `NIX_PATH` replaces it, whatever the sources before it gave, and `--nix-path` and `--extra-nix-path` change it. Unless `restrict-eval` is on, the default entries that exist follow: `~/.nix-defexpr/channels` (`defexpr/channels` in the state directory with `use-xdg-base-directories`), then root's `nixpkgs` channel as `nixpkgs=PATH` and root's channels directory, which is `profiles/per-user/root/channels` in the system state directory. That is `$NIX_STATE_DIR` when it is set and not empty, otherwise "
    <> codeSpan (T.pack posixStateDirectory)
    <> ", or on Windows `nix\\state` in the all-users application data folder. On Windows the entry `nova-pkgs=URL` follows them, the archive of the `nova-pkgs-unstable` branch of nova-pkgs, which a `<nova-pkgs>` lookup downloads when it reaches the entry, so `<nova-pkgs>` names the package set with no flag; `restrict-eval` leaves it out as it does the others, and an entry of the same name from `-I`, `nix-path` or `NIX_PATH` is looked in before it"

-- | The program's name, as every invocation starts.
programName :: Text
programName = "nova-nix"

-- | Every command, in order.
commandNames :: [CommandName]
commandNames = [minBound .. maxBound]

-- | The words that select a command after the program's name.
commandWords :: CommandName -> [Text]
commandWords name = case name of
  InitCommand -> ["init"]
  EvalCommand -> ["eval"]
  InstantiateCommand -> ["instantiate"]
  BuildCommand -> ["build"]
  BundleCommand -> ["bundle"]
  DevelopCommand -> ["develop"]
  PrintDevEnvCommand -> ["print-dev-env"]
  TrustCommand -> ["trust"]
  DerivationShowCommand -> ["derivation", "show"]
  FlakeLockCommand -> ["flake", "lock"]
  FlakeUpdateCommand -> ["flake", "update"]
  FlakeCheckCommand -> ["flake", "check"]
  FlakeShowCommand -> ["flake", "show"]
  FlakeMetadataCommand -> ["flake", "metadata"]
  FlakeInfoCommand -> ["flake", "info"]
  FlakePrefetchCommand -> ["flake", "prefetch"]
  FlakePrefetchInputsCommand -> ["flake", "prefetch-inputs"]
  FlakeArchiveCommand -> ["flake", "archive"]
  FlakeCloneCommand -> ["flake", "clone"]
  FlakeInitCommand -> ["flake", "init"]
  FlakeNewCommand -> ["flake", "new"]
  PushCommand -> ["push"]
  StoreAddCommand -> ["store", "add"]
  StoreAddFixedCommand -> ["store", "add-fixed"]
  StoreDeleteCommand -> ["store", "delete"]
  StoreGcCommand -> ["store", "gc"]
  StoreOptimiseCommand -> ["store", "optimise"]
  ProfileAddCommand -> ["profile", "add"]
  ProfileRemoveCommand -> ["profile", "remove"]
  ProfileUpgradeCommand -> ["profile", "upgrade"]
  ProfileListCommand -> ["profile", "list"]
  ProfileHistoryCommand -> ["profile", "history"]
  ProfileRollbackCommand -> ["profile", "rollback"]
  ProfileWipeHistoryCommand -> ["profile", "wipe-history"]
  RegistryListCommand -> ["registry", "list"]
  RegistryAddCommand -> ["registry", "add"]
  RegistryRemoveCommand -> ["registry", "remove"]
  RegistryPinCommand -> ["registry", "pin"]
  RegistryResolveCommand -> ["registry", "resolve"]
  KeyGenerateSecretCommand -> ["key", "generate-secret"]
  KeyConvertSecretToPublicCommand -> ["key", "convert-secret-to-public"]
  DaemonCommand -> ["daemon"]
  DaemonInstallCommand -> ["daemon", "install"]
  DaemonUninstallCommand -> ["daemon", "uninstall"]
  DaemonGrantDevicesCommand -> ["daemon", "grant-devices"]
  PcSwitchCommand -> ["pc", "switch"]
  PcRollbackCommand -> ["pc", "rollback"]
  PcHistoryCommand -> ["pc", "history"]
  PcRemoveCommand -> ["pc", "remove"]
  SelfInstallCommand -> ["self", "install"]
  SelfUpgradeCommand -> ["self", "upgrade"]
  SelfUninstallCommand -> ["self", "uninstall"]

-- | A command as it is invoked, @nova-nix store gc@.
commandInvocation :: CommandName -> Text
commandInvocation = T.unwords . (programName :) . commandWords

-- | A form as it is typed after the given words.
formUsage :: [Text] -> Form -> Text
formUsage commandPart form = T.unwords (commandPart ++ filter (not . T.null) [formArguments form])

-- | An example as it is typed at a POSIX shell.
exampleCommandLine :: Example -> Text
exampleCommandLine = T.unwords . (programName :) . map shellQuote . toList . exampleArguments

-- | An argument as a POSIX shell reads it back unchanged: as it is when
-- every character is one no shell treats specially, otherwise in single
-- quotes, each single quote in it closing the quotes, escaped, and opening
-- them again.  A leading @=@ is quoted too, since zsh expands @=name@ to
-- the command's path.
shellQuote :: Text -> Text
shellQuote argument
  | not (T.null argument) && T.all plain argument && not ("=" `T.isPrefixOf` argument) = argument
  | otherwise = "'" <> T.replace "'" "'\\''" argument <> "'"
  where
    plain c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("_@%+=:,./-" :: String)

-- | @nova-nix@ with no command.
globalForm :: CommandEntry
globalForm =
  CommandEntry
    { commandForms = Form "COMMAND [FLAG...]" "Run one command, with the flags it takes" :| [],
      commandDescription =
        "nova-nix writes the `default.nix` of a project, evaluates Nix expressions, writes the derivations they hold to the store, builds derivations, makes folders of Windows programs that run without a store, starts shells with a derivation's build environment, reports what a derivation's closure relies on, prints derivations as JSON, pushes store paths to a binary cache, keeps profiles of packages, maps the names of flakes, sets up a Windows user's own settings, installs, upgrades and removes itself, maintains its store and serves it to other users' Nix clients, one command per invocation, and reads its settings from `nix.conf` as upstream Nix does. Each command takes the flags listed with it, after the command's name. A command exits with status 0 when it succeeds, and with status 1 when it fails, after saying why on stderr, but a build that fails in the store the command opens makes it exit as upstream's does: 100 when the builder of a derivation that is not fixed-output fails, 101 when a builder runs past `timeout` or `max-silent-time`, 102 when a fixed output is not the one its derivation fixes or references a store path, and 104 when `build --check` finds an output that differs; through a daemon each of those is 1, but for the status a daemon older than protocol 1.26 sends (see `build`). `develop`, once its shell has started, exits with the shell's." :| [],
      commandExamples =
        Example "Print the release this binary was built from." ("--version" :| []) []
          :| [Example "Print the commands, flags and settings." ("--help" :| []) []]
    }

-- | What the reference says about each command.
command :: CommandName -> CommandEntry
command name = case name of
  InitCommand ->
    CommandEntry
      { commandForms = Form "[PATH]" "Write the default.nix that builds the project in a folder" :| [],
        commandDescription =
          "Works out how to build the project in `PATH`, or in the working directory, and writes its `default.nix`, which pins the package set nova-pkgs at the commit its `nova-pkgs-unstable` branch is at, or at the one that `--nova-pkgs` names. The network is needed for the pin. A `default.nix` that is there is kept unless `--force` is given. No file is written for a folder of no build tool it knows, or for a project it refuses, and it says why. The package set builds for Windows only, so the file written on another system builds on Windows."
            :| [ "A folder with a `Cargo.toml` is a Rust project. Its recipe calls `rustPlatform.buildRustPackage`, which reads `Cargo.lock` at each build, and comes from the project's files. Where its build has a crate whose build script looks for a library or a program with a crate such as `pkg-config` or `cmake`, as that of `openssl-sys` does, the package set runs those scripts and the project's own in a build, and the recipe has the packages that they need. What a script looks for in another way is for you to add. The look can take a few minutes, adds the project, its crates, the tools and the libraries to the store, and is done on Windows only, for a project on a drive of the machine. A note says where it is not done. The project is not compiled, so building the recipe can still fail. A project is refused where the build would fail: with no `Cargo.lock`, a crate from a registry other than crates.io, a crates.io crate with no checksum, a build that makes no program, a crate by a path outside the folder, in a workspace member's folder, whose workspace is where to run it, or where that look finds that a crate needs a library that the set does not have.",
                 "Any other folder with a `CMakeLists.txt` is a CMake project, and its recipe is written on Windows only. The package set runs the project's own CMake files in a build, to learn from CMake which libraries the project needs and what it builds, which can take a few minutes and adds the project, the tools and the libraries to the store. Notes say what the recipe leaves out. What CMake downloads for the project is fetched by the recipe, each pinned by its commit or its hash, and a note names one that the project itself does not pin. The project is not compiled, so building the recipe can still fail. It is refused where CMake stops with an error, where it builds no program and no DLL and has no install rules, where it is on a network share, or where it needs a library that the set does not have, a download that cannot be pinned or a git submodule that is not checked out."
               ],
        commandExamples =
          Example "Write the `default.nix` of the project in the working directory." ("init" :| []) []
            :| [ Example "Replace the `default.nix` of a project in another folder." ("init" :| ["--force", "./my-program"]) [],
                 Example "Write the recipe of a CMake project with an option of its own turned off." ("init" :| ["-DWITH_VIDEO=OFF"]) []
               ]
      }
  EvalCommand ->
    CommandEntry
      { commandForms =
          Form "PATH" "Evaluate a .nix file, or a directory's default.nix, print result"
            :| [ Form "'FLAKE#ATTRIBUTE'" "Evaluate an output of a flake, print its whole value",
                 Form "'<NAME>'" "Evaluate the file the search path finds for NAME",
                 Form "-" "Evaluate the expression read from standard input",
                 Form "--expr 'EXPR' [ATTRPATH]" "Evaluate an inline expression",
                 Form "--file FILE [ATTRPATH]" "Evaluate an attribute of a file, or the whole of it with none",
                 Form "" "Evaluate ./default.nix, as nix-instantiate does given no file"
               ],
        commandDescription =
          "Evaluates the expression in " <> targetSource <> ", or the attribute of it that `-A` names, and prints its value as `nix-instantiate --eval` prints it. Before each component of the `-A` path is selected from it, the value is called with the arguments from `--arg` and `--argstr` or with none, as `nix-instantiate` calls it: " <> callRule <> " With an argument from either, the value that is printed is called first too. Without one it is not called, and a function prints as `<LAMBDA>`; with `--aterm` it is called either way, as `nix-instantiate` calls it before it writes a derivation. A part of the value the evaluation never needed prints as `<CODE>`; with `--strict` the whole value is evaluated first. With `--raw` it prints the value coerced to a string, as string interpolation coerces one, with no quotes and no newline after it, and evaluates only what the coercion needs. With `--json` it prints the value as JSON, as `builtins.toJSON` writes it, then a newline, and with `--xml` the XML document `builtins.toXML` writes, in which each attribute and function has its `line` and `column`, and its file as `path` where it is in one, unless `--no-location` is given. Without `--strict` these two write the value as evaluation left it, evaluating only what they must look at to write a set: `--json` the `__toString` and `outPath` of a set that has one, and `--xml` the `type` of each set. A part nothing has evaluated, `--json` refuses with `cannot convert a thunk to JSON`, naming a function application or a black hole as such, and `--xml` writes it as `<unevaluated />`; with `--strict` each part is evaluated as it is written. If evaluating a part fails, `--xml` has written the document up to it, with its open elements closed, before the error. The last of `--aterm`, `--raw`, `--xml` and `--json` given decides the output. A relative path resolves against the file's directory, or for `-`, `--expr` and an `--arg` expression against the working directory. A `<name>` path, and a `<NAME>` argument, is looked up in the entries `-I` adds, then those of `nix-path`, then, unless `restrict-eval` is on, the default entries, then the `<nix/*>` expressions nova-nix ships with. The default entries are those the `nix-path` setting describes. An evaluation that writes to the store, as the fetchers do, a `builtins.path` or `builtins.filterSource` copy of a store path with references that a string with context names does, and, with `--read-write-mode`, `builtins.toFile` and `builtins.path` do, stops with an error at its first write to a store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, when the store is opened directly; one that writes nothing is not refused, and a store reached through a daemon is not. Such a store's references are in upstream's database, which nova-nix does not read, so there a copy of a store path whose references only that database records is named without them, at the path a copy with none has, and a copy whose path holds a tree that serialises to the copy's NAR already is answered without a write. With `NOVA_NIX_C_STATS` set to a file, an evaluation that succeeds writes to it a census of the memory its C data layer holds: the objects and bytes of each kind allocated, those its result, the root environment, the import cache and the search path still reach, and what finding them cost. With `NOVA_NIX_REGION_STATS` set to a file, it writes a census of regions: at the end of each force of a thunk, the bytes the force allocated and the bytes of them still reachable, and the most bytes collectors freeing at those points would have held." :| (flakeTargets ++ ["An output of a flake is printed as `nix eval` prints one: it is evaluated in full, a derivation in it prints as its path and a part that fails as its error, and `--json` and `--xml` evaluate every part of it without `--strict`. The evaluation is read-write, as `--read-write-mode` makes one of a file: what it makes is added to the store, and what an import from derivation names is built or substituted. The outputs after a `^` are passed over."]),
        commandExamples =
          Example "Evaluate an expression." ("eval" :| ["--expr", "1 + 2"]) ["3"]
            :| [ Example
                   "Print an attribute set as far as evaluating it forced it."
                   ("eval" :| ["--expr", "{ a = 1 + 1; }"])
                   ["{ a = <CODE>; }"],
                 Example
                   "Evaluate the whole value before printing it."
                   ("eval" :| ["--strict", "--expr", "{ a = 1 + 1; }"])
                   ["{ a = 2; }"],
                 Example
                   "Print an attribute set as JSON, evaluating every part of it."
                   ("eval" :| ["--json", "--strict", "--expr", "{ a = 1; b = [ true null \"x\" ]; }"])
                   ["{\"a\":1,\"b\":[true,null,\"x\"]}"],
                 Example
                   "Print a string with no quotes, as a script that reads it wants."
                   ("eval" :| ["--raw", "--expr", "\"hello\" + \" world\""])
                   ["hello world"],
                 Example
                   "Print the version of a package of the flake in the working directory."
                   ("eval" :| ["--raw", ".#hello.version"])
                   [],
                 Example
                   "Print an attribute set as XML, without the positions of its attributes."
                   ("eval" :| ["--xml", "--no-location", "--expr", "{ a = 1; }"])
                   [ "<?xml version='1.0' encoding='utf-8'?>",
                     "<expr>",
                     "  <attrs>",
                     "    <attr name=\"a\">",
                     "      <int value=\"1\" />",
                     "    </attr>",
                     "  </attrs>",
                     "</expr>"
                   ],
                 Example
                   "Print the `.drv` a derivation is written to the store as, to compare it with another evaluator's."
                   ("eval" :| ["--aterm", "--expr", "derivation { name = \"hello\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }"])
                   ["Derive([(\"out\",\"/nix/store/pnwh4xsfs4j508bs9iw6bpkyc4zw6ryx-hello\",\"\",\"\")],[],[],\"x86_64-linux\",\"/bin/sh\",[],[(\"builder\",\"/bin/sh\"),(\"name\",\"hello\"),(\"out\",\"/nix/store/pnwh4xsfs4j508bs9iw6bpkyc4zw6ryx-hello\"),(\"system\",\"x86_64-linux\")])"],
                 Example
                   "Call a function with an argument, its default filling the other."
                   ("eval" :| ["--arg", "x", "2", "--expr", "{ x, y ? 3 }: x * y"])
                   ["6"],
                 Example
                   "Call a function with a string argument."
                   ("eval" :| ["--argstr", "name", "world", "--expr", "{ name }: \"hello \" + name"])
                   ["\"hello world\""],
                 Example
                   "Evaluate an expression from a nixpkgs checkout in the working directory."
                   ("eval" :| ["-I", "nixpkgs=./nixpkgs", "--expr", "(import <nixpkgs/lib>).version"])
                   []
               ]
      }
  InstantiateCommand ->
    CommandEntry
      { commandForms =
          Form "PATH" "Write the derivations in a .nix file, or a directory's default.nix, to the store and print their paths"
            :| [ Form "'FLAKE#ATTRIBUTE'" "Write the derivation an output of a flake is to the store and print its path",
                 Form "'<NAME>'" "Write the derivations in the file the search path finds for NAME to the store and print their paths",
                 Form "-" "Write the derivations the expression read from standard input holds to the store and print their paths",
                 Form "--expr 'EXPR' [ATTRPATH]" "Write the derivations an inline expression holds to the store and print their paths",
                 Form "--file FILE [ATTRPATH]" "Write the derivations at an attribute of a file, or in the whole of it, to the store and print their paths",
                 Form "" "Write the derivations in ./default.nix to the store and print their paths, as nix-instantiate does given no file"
               ],
        commandDescription =
          "Evaluates " <> targetSource <> ", selects the attribute `-A` names when it is given, finds the derivations it holds, writes each one's `.drv` to the store with every derivation and source its evaluation recorded, and prints the paths, one line for each derivation found, in the order found, as `nix-instantiate` does. Nothing is built, but for what evaluation itself needs built, as `import` of a derivation's output does; the flags that set how a build runs apply to that. " <> foundCalls <> " " <> foundRefusal <> " A line is the `.drv` path, followed by `!NAME` when the output the derivation's `outputName` names is not `out`, as in `/nix/store/HASH-hello.drv!dev`; a derivation with no `outputName` fails the command with `derivation 'PATH' lacks an 'outputName' attribute`. With `--add-root` each derivation is linked from `PATH`, or `PATH-2`, `PATH-3` and so on for the second and later ones printed, a derivation printed twice counting twice, and the link's path, made absolute against the working directory, is printed in place of the `.drv`'s, with the same `!NAME` after it; each link is a root the garbage collector keeps, it replaces a link already there that points into the store, and anything else there, or a `PATH` inside the store, fails the command. Without `--add-root` nothing keeps the `.drv` files from the garbage collector, and the command says so once on stderr, when it prints a line, with `warning: you did not specify '--add-root'; the result might be removed by the garbage collector`. A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before anything is evaluated, when the store is opened directly. Through a daemon (see `--store`) the derivations are added through the daemon, which also records each link, made by this command, as a root; `--exec-wrapper` is refused there." :| flakeTargets,
        commandExamples =
          Example
            "Write the derivation of an attribute of a file to the store and print its `.drv` path, a path nothing keeps from the garbage collector."
            ("instantiate" :| ["default.nix", "-A", "hello"])
            []
            :| [ Example
                   "Link that `.drv` from `./hello.drv`, a root the garbage collector keeps, and print the link's path."
                   ("instantiate" :| ["default.nix", "-A", "hello", "--add-root", "hello.drv"])
                   [],
                 Example
                   "Write the derivation of GNU Hello from a nixpkgs checkout in the working directory: nixpkgs is a function, called with its defaults before `hello` is selected from it."
                   ("instantiate" :| ["-I", "nixpkgs=./nixpkgs", "<nixpkgs>", "-A", "hello"])
                   [],
                 Example
                   "Write a derivation written inline, on Linux or macOS."
                   ("instantiate" :| ["--expr", "derivation { name = \"greeting\"; system = builtins.currentSystem; builder = \"/bin/sh\"; args = [ \"-c\" \"echo hello > $out\" ]; }"])
                   []
               ]
      }
  BuildCommand ->
    CommandEntry
      { commandForms =
          Form "PATH" "Build a derivation from a .nix file, or a directory's default.nix"
            :| [ Form "'FLAKE#ATTRIBUTE'" "Build an output of a flake",
                 Form "'<NAME>'" "Build a derivation from the file the search path finds for NAME",
                 Form "-" "Build a derivation from the expression read from standard input",
                 Form "--expr 'EXPR' [ATTRPATH]" "Build a derivation from an inline expression",
                 Form "--file FILE [ATTRPATH]" "Build an attribute of a file, or the whole of it with none",
                 Form "" "Build a derivation from the working directory's default.nix, as nix-build builds . given no target"
               ],
        commandDescription =
          "Evaluates " <> targetSource <> ", selects the attribute `-A` names when it is given, finds the derivations it holds, realises for each the output its `outputName` names, the first of its outputs unless the expression selects another, building that derivation and every derivation it depends on as the output needs, and prints the paths, one line for each derivation found, in the order found, as `nix-build` does; a derivation's other outputs are not asked for. " <> foundCalls <> " " <> foundRefusal <> " A derivation whose outputs a substituter holds is downloaded instead of built, from the substituters `nix.conf` configures and the one `--substituter` adds, and a path is accepted only when a trusted key signed it or its content address makes it, unless `require-sigs` is off. The outputs of a derivation whose `allowSubstitutes` attribute is false are built instead, unless `always-allow-substitutes` is on, and with `substitute` off, as `--no-substitute` turns it, every derivation's are, and no cache is asked. A substituter that cannot be opened is passed over with a warning. After one that is open fails a query or a download, the next is asked, and unless `fallback` is on the build stops when the last one asked fails its query, or when no other delivers a path whose download failed. With `--check` each derivation is checked for the outputs selected of it, as `nix-build --check` checks one: each of them that is not valid is first downloaded from a substituter that holds it, the derivations it depends on are built or downloaded as ever, and then it is built again beside its outputs, never downloaded, and each output that is valid is compared with the one in the store, any other being built and compared with nothing. The rebuild changes nothing in the store and what it wrote is discarded, but an output it finds the same that is not yet ultimately trusted, as one built here is, such as one a substituter supplied, is marked so and signed with the key in each file `secret-key-files` names; the downloads and builds before it add to the store as in any build. An output that comes out different fails the command with status 104, so a path a substituter supplied can be held to a build. A builder that has run for `timeout` seconds, or written nothing to its log for `max-silent-time` seconds, is killed, and its build fails with `timed out after N seconds` and the command with status 101. With `keep-failed` on, a build that fails keeps its directory, under the store's `.nova-nix/builds`, until the derivation is next built, and names the directory its builder worked in on stderr, unless its builder is a builtin; and a check that finds an output different keeps that output's rebuild beside it as `PATH.check`, which nothing registers and the garbage collector removes, and names it in its error. Each output is linked from `./result`, or from the path `--out-link` gives, with `-2`, `-3` and so on appended for the second and later derivations found, and `-NAME` for an output `NAME` other than `out`, as `nix-build` links them, and each link is a root the garbage collector keeps; it replaces a link already there that points into the store, and anything else there fails the command. With `--no-out-link` nothing is linked. Where `sandbox` is on, as it is by default on Linux and in the Windows service, a builder runs in a sandbox. On Linux and macOS it sees its inputs, the paths `sandbox-paths` names and its build directory, which on Linux it sees at `sandbox-build-dir`; on Windows it runs in a less privileged AppContainer of its own, which can read every path in the store. Unless its derivation is fixed-output it reaches no network, which on Linux leaves it a loopback of its own. Where the sandbox cannot be made, `sandbox-fallback` says whether the build runs without it. A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before anything is evaluated, when the store is opened directly. Through a daemon (see `--store`) the daemon builds the derivation and substitutes its outputs, and a build it fails, an output `--check` finds different included, fails the command with status 1 in place of 100, 101, 102 or 104, as upstream's client reports its daemon's failure, unless the daemon speaks a protocol older than 1.26, which sends the status it exits with; `--exec-wrapper` is refused there." :| (["With `--dry-run` nothing is built, downloaded or linked, and no path is printed. The target is evaluated as in any build, which writes each `.drv` to the store and builds or downloads what the evaluation itself needs, as `import` of a derivation's output does. Then stderr lists the derivations a build would build, each after those it depends on, the paths it would download, with the size of the downloads and of what they unpack to, and the paths it has no way to make, as `nix-build --dry-run` lists them, and a list with nothing in it is left out. Where a substituter holds a path the build would not accept, since no trusted key signed it, the derivation is listed as one to build; `nix-build --dry-run` lists the path as a download. The substituters are asked what they hold, and through a daemon the daemon asks its own. `--check` makes no difference to the lists."] ++ flakeTargets ++ ["Of a flake's package it builds the outputs that follow a `^`, as in `'.#hello^out,dev'`, or every one for `^*`. With no `^` it builds the output the package says it stands for, or else those its `meta.outputsToInstall` names, or else `out`. Each is linked and its path printed, in the order of their names. An output of a flake that is a path or a string names a store path as it is, which is linked and printed too."]),
        commandExamples =
          Example
            "Build GNU Hello for Windows from a clone of nova-pkgs, the Windows package set, whose public cache is the default substituter on Windows."
            ("build" :| [".", "-A", "hello"])
            []
            :| [ Example
                   "Build an attribute of a file, linking the output from `./result`, a root the garbage collector keeps."
                   ("build" :| ["default.nix", "-A", "hello"])
                   [],
                 Example
                   "Build GNU Hello for Windows from a clone of nova-pkgs and print its path with no link, as a script that reads the path does."
                   ("build" :| [".", "-A", "hello", "--no-out-link"])
                   [],
                 Example
                   "Build GNU Hello from a nixpkgs checkout in the working directory: nixpkgs is a function, called with its defaults before `hello` is selected from it."
                   ("build" :| ["-I", "nixpkgs=./nixpkgs", "<nixpkgs>", "-A", "hello"])
                   [],
                 Example
                   "Build a package of the flake in the working directory."
                   ("build" :| [".#hello"])
                   [],
                 Example
                   "Build GNU Hello from the nixpkgs flake, as it is on GitHub now."
                   ("build" :| ["github:NixOS/nixpkgs#hello"])
                   [],
                 Example
                   "Build a derivation written inline, on Linux or macOS."
                   ("build" :| ["--expr", "derivation { name = \"greeting\"; system = builtins.currentSystem; builder = \"/bin/sh\"; args = [ \"-c\" \"echo hello > $out\" ]; }"])
                   [],
                 Example
                   "Check GNU Hello on Windows: Hello and what it is built from are downloaded where the public cache holds them and built where it does not, then Hello is built again, and the command fails if its output comes out different."
                   ("build" :| [".", "-A", "hello", "--check"])
                   [],
                 Example
                   "Say what building GNU Hello would build and download, and do neither."
                   ("build" :| [".", "-A", "hello", "--dry-run"])
                   []
               ]
      }
  BundleCommand ->
    CommandEntry
      { commandForms =
          Form "PATH" "Make a folder that runs without a store from a derivation in a .nix file, or a directory's default.nix"
            :| [ Form "'FLAKE#ATTRIBUTE'" "Make a folder that runs without a store from an output of a flake",
                 Form "'<NAME>'" "Make a folder that runs without a store from a derivation in the file the search path finds for NAME",
                 Form "-" "Make a folder that runs without a store from the expression read from standard input",
                 Form "--expr 'EXPR' [ATTRPATH]" "Make a folder that runs without a store from an inline expression",
                 Form "--file FILE [ATTRPATH]" "Make a folder that runs without a store from an attribute of a file",
                 Form "" "Make a folder that runs without a store from the working directory's default.nix"
               ],
        commandDescription =
          "Evaluates "
            <> targetSource
            <> ", selects the attribute `-A` names when it is given, builds the derivation found as `build` does, copies its output to a new folder, `./result-bundle` or the one that `--out-dir` names, and prints the folder. The programs in it run on a Windows PC that has no store. The command works on Windows only."
              :| ( [ "A program in the store asks for a DLL by the DLL's path there. In the folder it asks by the DLL's name, which Windows looks for in the folder of the program, so each DLL is copied beside each program that needs it, directly or through another DLL. A DLL of the output that no program asks for by its path, such as a plugin, has what it needs copied beside every program, and beside itself too, except for a DLL that every program loads when it starts. In an output without a program, a DLL is copied beside each DLL that needs it. The files in `share/licenses` of each package that a DLL comes from are copied to the folder's `share/licenses`, except for a DLL that a package of prebuilt programs copied in itself, which does not say where it came from. Links are followed, and the output's `nix-support` is left out.",
                     "The command fails, and makes no folder, where the folder is there already, where the target holds more than one output or its output is one file, where a link leads nowhere or to a folder that it is in, where two different files belong in one place, where a DLL is not there, where a program or DLL cannot be read, and where one that asks for a DLL by its path in the store is signed or does not record the name it was linked by. A note on stderr names each store path that the folder's files still hold, with the first file that holds it: a program that reads something there may not run on another PC. Another names each program or DLL that asks for a DLL by a path that is not in the store."
                   ]
                     ++ flakeTargets
                 ),
        commandExamples =
          Example
            "Make the folder `./result-bundle` from the project in the working directory."
            ("bundle" :| [])
            []
            :| [ Example
                   "Make the folder `hello` from GNU Hello, in a clone of nova-pkgs, the Windows package set."
                   ("bundle" :| [".", "-A", "hello", "-o", "hello"])
                   []
               ]
      }
  DevelopCommand ->
    CommandEntry
      { commandForms =
          Form "PATH" "Start a shell with the build environment of a derivation in a .nix file, or a directory's default.nix"
            :| [ Form "'FLAKE#ATTRIBUTE'" "Start a shell with the build environment of an output of a flake",
                 Form "'<NAME>'" "Start a shell with the build environment of a derivation in the file the search path finds for NAME",
                 Form "-" "Start a shell with the build environment of a derivation the expression read from standard input gives",
                 Form "--expr 'EXPR' [ATTRPATH]" "Start a shell with the build environment of an inline derivation",
                 Form "--file FILE [ATTRPATH]" "Start a shell with the build environment of an attribute of a file",
                 Form "" "Start a shell with the build environment of the working directory's flake"
               ],
        commandDescription =
          "Evaluates " <> targetSource <> ", selects the attribute `-A` names when it is given, and starts a shell with the environment the builder of the derivation that results has once its stdenv's setup has run, as `nix develop` does. " <> foundCalls <> " " <> singleDerivationRule <> " " <> captureRule <> " The shell sets each variable and function again, but for those that belong to the shell running it, such as `HOME`, `TERM` and the temporary directories, with each output's path replaced by `outputs/NAME` under the working directory. It then puts the caller's `PATH` and `XDG_DATA_DIRS` after the captured ones, points `NIX_BUILD_TOP` and the temporary-directory variables at a fresh directory, and runs `shellHook`. It is started with a temporary directory of its own, which holds `.attrs.sh` and `.attrs.json` under structured attributes and nothing otherwise, and which outlives the shell on Linux and macOS and is removed after it on Windows. An interactive shell reads `~/.bashrc` first and takes its prompt from the `bash-prompt` settings. With `--command` the command runs in place of an interactive shell, and with `--phase`, or a flag naming a phase, the phase runs through the setup's `runPhase`, or through `runHook` where it has none. The shell is `bash` found on the `PATH` of the environment it starts with, `/bin/bash` on macOS unless that `PATH` names another, and on Windows the derivation's builder, with `SHELL` set to the program started and `NIX_GCROOT` to the copy's output, which the garbage collector does not yet keep while the shell runs. That environment is the caller's, changed by `--ignore-env`, `--keep-env-var`, `--unset-env-var` and `--set-env-var`, which on Windows name a variable whatever the case of its ASCII letters. nova-nix replaces itself with the shell on Linux and macOS, and on Windows starts it as a child, in the console's code page as nova-nix found it, while nova-nix ignores Ctrl+C and Ctrl+Break, so the command exits with the shell's status. On Windows the builder is started as it is, so a derivation for a system this machine does not run itself has no shell. " <> developRefusals :| flakeShellTargets,
        commandExamples =
          Example
            "Start a shell with GNU Hello's build environment, from a nixpkgs checkout in the working directory."
            ("develop" :| ["-I", "nixpkgs=./nixpkgs", "<nixpkgs>", "-A", "hello"])
            []
            :| [ Example
                   "Start the development shell of the flake in the working directory."
                   ("develop" :| [])
                   [],
                 Example
                   "Run Hello's configure phase in its unpacked source, as its builder would."
                   ("develop" :| ["-I", "nixpkgs=./nixpkgs", "<nixpkgs>", "-A", "hello", "--configure"])
                   [],
                 Example
                   "Run a command in Hello's build environment: here, print `$out`, which names `outputs/out` under the working directory."
                   ("develop" :| ["-I", "nixpkgs=./nixpkgs", "<nixpkgs>", "-A", "hello", "--command", "sh", "-c", "echo $out"])
                   []
               ]
      }
  PrintDevEnvCommand ->
    CommandEntry
      { commandForms =
          Form "PATH" "Print the build environment of a derivation in a .nix file, or a directory's default.nix"
            :| [ Form "'FLAKE#ATTRIBUTE'" "Print the build environment of an output of a flake",
                 Form "'<NAME>'" "Print the build environment of a derivation in the file the search path finds for NAME",
                 Form "-" "Print the build environment of a derivation the expression read from standard input gives",
                 Form "--expr 'EXPR' [ATTRPATH]" "Print the build environment of an inline derivation",
                 Form "--file FILE [ATTRPATH]" "Print the build environment of an attribute of a file",
                 Form "" "Print the build environment of the working directory's flake"
               ],
        commandDescription =
          "Evaluates " <> targetSource <> ", selects the attribute `-A` names when it is given, and prints the script that `develop`'s shell runs to set the build environment of the derivation that results, which a running `bash` can source, as `nix print-dev-env` does. " <> foundCalls <> " " <> singleDerivationRule <> " " <> captureRule <> " Under structured attributes the script names `.attrs.sh` and `.attrs.json` in a temporary directory, which is removed when the command exits, as upstream's is. With `--json` it prints the captured environment instead, as one JSON document of the variables, the functions and, under structured attributes, the two files the builder read, laid out over several lines when stdout is a terminal and on one otherwise, unless `--pretty` or `--no-pretty` says which. " <> developRefusals :| flakeShellTargets,
        commandExamples =
          Example
            "Print the script that sets GNU Hello's build environment, from a nixpkgs checkout in the working directory."
            ("print-dev-env" :| ["-I", "nixpkgs=./nixpkgs", "<nixpkgs>", "-A", "hello"])
            []
            :| [ Example
                   "Print that environment as JSON."
                   ("print-dev-env" :| ["-I", "nixpkgs=./nixpkgs", "<nixpkgs>", "-A", "hello", "--json"])
                   []
               ]
      }
  TrustCommand ->
    CommandEntry
      { commandForms =
          Form "PATH" "Report what the closure of a derivation in a .nix file, or a directory's default.nix, relies on"
            :| [ Form "'FLAKE#ATTRIBUTE'" "Report what the closure of an output of a flake relies on",
                 Form "'<NAME>'" "Report what the closure of a derivation in the file the search path finds for NAME relies on",
                 Form "-" "Report what the closure of a derivation the expression read from standard input gives relies on",
                 Form "--expr 'EXPR' [ATTRPATH]" "Report what an inline derivation's closure relies on",
                 Form "--file FILE [ATTRPATH]" "Report what the closure of an attribute of a file relies on",
                 Form "" "Report what the closure of a derivation in the working directory's default.nix relies on"
               ],
        commandDescription =
          "Evaluates " <> targetSource <> ", selects the attribute `-A` names when it is given, and reports what the closure of the derivations it holds relies on, together when it holds several. " <> foundCalls <> " " <> foundRefusal <> " Most of a closure ends in fixed-output derivations, and the rest in builders and input sources it does not build; a fixed-output derivation's output is held to the hash their recipe states when a builtin fetches them or the closure builds them; one downloaded from a substituter is held to the content address its narinfo states, and to the narinfo's NarHash alone when it states none, as upstream holds one. First come those a build runs as builders, where a derivation's builder is inside one's output, or inside the tree a builtin such as `builtin:unpack` makes from it and any others; then those whose files hold prebuilt code, each with the files found; then those not fully read, each with what was not. Each says whether a builtin fetched it or the closure built it, and names any other with the same hash; a file of prebuilt code whose bytes are those of an input a build runs as a builder, such as a copy of a seed in a source archive, is named as that input. Then come how many hold no prebuilt code, the builders the closure does not contain, such as a program on the host, the builders in its input sources, the builtins nova-nix runs itself, and how many input sources its derivations take, store paths none of them builds. A fixed-output derivation whose builder is a builtin and which has no inputs is fetched first, or downloaded from a substituter, so that its bytes can be read; any other is only downloaded, with the paths it references, from a substituter that holds it, since making it would run its builder, and is read only when one does or the store already holds it. A fetch that fails stops the command, and so does a failed download of one that no builtin fetches. The scan finds prebuilt code by its header: a PE image, an ELF or Mach-O file, a COFF object, or an ar archive, whose members it does not read. It looks in a fetched file, in each file of a fetched tree, and in each file of a tar archive, plain or compressed with gzip, bzip2, xz or zstd, that one of those is; it does not open an archive inside another. It reports as not read, with why: a file in another archive format it knows, such as zip; a compressed file that is damaged, has other bytes after it or decompresses to more than 4 GiB; a tar archive from where it is damaged or holds a sparse file; what follows the end of a tar archive; and a member of one whose headers are not written plainly, such as a hard link that carries bytes or a directory that states a size, since other tar programs may read it differently. It reports what the closure relies on, not whether any of it is safe. With `--json` it prints the same report as one JSON document, laid out over several lines when stdout is a terminal and on one otherwise, unless `--pretty` or `--no-pretty` says which: its `version`; `fixedOutputInputs`, keyed by output path, each with its `drvPath`, its `class`, `fetchedBy` or `builtBy`, `sameHash`, the builders inside it or its tree with their counts, `inStore`, and the `prebuiltCode` its scan found, each with its `kind`, `file`, `member`, `sha256` and the run-as-builder inputs it is the bytes of, and the files it did not read; `buildersOutsideClosure`, `buildersInInputSources` and `builtinBuilders`, each builder with how many derivations it builds; and `inputSources`, the paths themselves. When the store is opened directly, in a store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, a closure with a fixed-output input is refused before any is fetched or read, and an evaluation that writes to the store stops at its first write, as `eval`'s does; a closure with no fixed-output input is reported there as anywhere. Through a daemon (see `--store`) the daemon fetches and substitutes the inputs, and what it holds is read from the store's directory; the daemon does not say whether a download failed or no substituter offered the path, so there a failed download of one that no builtin fetches leaves it unread instead of stopping the command." :| flakeTargets,
        commandExamples =
          Example
            "Report what GNU Hello for Windows relies on, from a clone of nova-pkgs."
            ("trust" :| [".", "-A", "hello"])
            []
            :| [ Example
                   "Report the same as one JSON document, on one line."
                   ("trust" :| [".", "-A", "hello", "--json", "--no-pretty"])
                   [],
                 Example
                   "Report what a derivation written inline relies on: its builder, `/bin/sh`, is a program on the host."
                   ("trust" :| ["--expr", "derivation { name = \"greeting\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"-c\" \"echo hello > $out\" ]; }"])
                   [ "Fixed-output inputs run as builders: 0",
                     "Fixed-output inputs holding prebuilt code: 0",
                     "Fixed-output inputs not fully read: 0",
                     "Fixed-output inputs holding no prebuilt code: 0",
                     "Builders outside the closure: 1",
                     "  /bin/sh, for 1 derivation",
                     "Builders in input sources: 0",
                     "Builtin builders: 0",
                     "Input sources: 0",
                     "This reports what the closure relies on, not whether any of it is safe."
                   ]
               ]
      }
  DerivationShowCommand ->
    CommandEntry
      { commandForms =
          Form "PATH" "Print a derivation in a .nix file, a directory's default.nix, or a .drv in the store, as JSON"
            :| [ Form "'FLAKE#ATTRIBUTE'" "Print the derivation an output of a flake is as JSON",
                 Form "'<NAME>'" "Print a derivation in the file the search path finds for NAME as JSON",
                 Form "-" "Print a derivation the expression read from standard input gives as JSON",
                 Form "--expr 'EXPR' [ATTRPATH]" "Print an inline derivation as JSON",
                 Form "--file FILE [ATTRPATH]" "Print an attribute of a file as JSON",
                 Form "" "Print the derivation of the default package of the working directory's flake as JSON"
               ],
        commandDescription =
          "Evaluates " <> targetSource <> ", selects the attribute `-A` names when it is given, and prints each derivation it holds as JSON, as `nix derivation show` does. " <> foundCalls <> " A value that is not a derivation, a set, a list, a path or a string, such as an integer, is refused with `expression does not evaluate to a derivation (or a set or list of those)`. " <> pathTargets <> " A derivation shown for a store path that is not a derivation's is the one that made it: the first, in path order, of the valid derivations the store knows with an output at the path, whether the path is itself valid or not, and a path with none is refused with `'PATH' does not have a known deriver`, PATH being the store path (`'ATTR' does not have a known deriver` for one the target evaluated to, ATTR being the `-A` path, empty without one). A PATH that is a store path, or a link to one, is not evaluated: when it ends in `.drv` the store must hold it as valid, and the derivation is read from the store, and any other store path stands for its deriver. Evaluation is read-write, as upstream's is: `builtins.storePath` and `builtins.appendContext` make the store path they name valid, substituting it, and fail the command for one no cache has; what an import from derivation needs is built or substituted; and once evaluation succeeds, before the deriver of a store path the target names is looked up and before anything is printed, what it made is added to the store: each derivation's `.drv`, with every derivation and source it refers to, among them the files `builtins.toFile` writes and the copies of the paths it coerced, so a failure after evaluation leaves them all valid, as upstream's does; a failed evaluation adds only what it added before it failed: what an import from derivation needed, and through a daemon each tree as it was made. A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before a target is evaluated, when the store is opened directly; a PATH that is a store path is read there as anywhere. Through a daemon (see `--store`) what evaluation made is added through the daemon, which answers which derivations it knows. In a store directory that upstream Nix's database also manages, nova-nix does not read the store's records, so it cannot say which derivation made a path that is not a derivation's, and refuses it as such; `--store daemon` asks upstream's daemon. It prints one document, which holds `version`, the format's, 4, and under `derivations` each derivation by its base name, `HASH-NAME.drv`, with upstream's JSON for it: its `name`, `version`, `outputs`, `inputs`, `system`, `builder`, `args` and `env`, and under structured attributes its `structuredAttrs`, which `env` then leaves out. An output is its `path` when it is input-addressed, and when it is fixed its `method`, `flat` or `nar`, and its `hash`, in SRI. `inputs` holds the `srcs`, each a base name, and under `drvs` each input derivation by its base name with the `outputs` taken from it and its `dynamicOutputs`, which are none. Every object's members are in name order. With `--recursive`, or `-r`, it prints every derivation in the derivation's closure too, as upstream does: those reached through input derivations and through the references of input sources, which for a source this evaluation wrote are the paths its text names, and for any other, such as one `builtins.storePath` names, the store's. A derivation evaluation did not compute is read from the store, and one in neither fails the command. The JSON is laid out over several lines when stdout is a terminal and on one otherwise, unless `--pretty` or `--no-pretty` says which, the later of them winning; the command takes no `--json`, as upstream's takes none. A string of the derivation that is not UTF-8, which JSON cannot hold, fails the command with the message nlohmann gives, as it fails upstream's. A `.drv` with an output addressed by its content with no fixed hash, an impure one, or one hashed as text or by Git is refused for the experimental feature each needs, as upstream refuses it with the feature off. A `.drv` with an output whose path is not yet known is refused too, where upstream reads it." :| (flakeTargets ++ ["Of a flake's package it prints the whole derivation, whatever outputs follow a `^`."]),
        commandExamples =
          Example
            "Print a derivation written inline, on one line."
            ("derivation" :| ["show", "--no-pretty", "--expr", "derivation { name = \"greeting\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"-c\" \"echo hello > $out\" ]; }"])
            []
            :| [ Example
                   "Print GNU Hello for Windows and every derivation it is built from, from a clone of nova-pkgs."
                   ("derivation" :| ["show", "--recursive", ".", "-A", "hello"])
                   [],
                 Example
                   "Print GNU Hello from a nixpkgs checkout in the working directory: nixpkgs is a function, called with its defaults before `hello` is selected from it."
                   ("derivation" :| ["show", "-I", "nixpkgs=./nixpkgs", "<nixpkgs>", "-A", "hello"])
                   []
               ]
      }
  FlakeLockCommand ->
    CommandEntry
      { commandForms =
          Form "FLAKE" "Lock the inputs of a flake that its lock file does not lock"
            :| [Form "" "Lock those of the working directory's flake"],
        commandDescription =
          "Writes the `flake.lock` of the flake `FLAKE` refers to, as `nix flake lock` does. An input that the file locks to what `flake.nix` still asks for stays as it is; one that it does not is locked to what its reference names now, and one that `flake.nix` has no more is dropped. What changes is said on stderr, and a file that has nothing to change is not touched. "
            <> flakeLockPlace
            <> " An input that is not locked, such as a Git work tree with changes, is refused unless `--allow-dirty-locks` is given."
              :| [flakeLockSettings],
        commandExamples =
          Example "Lock what the working directory's flake.lock lacks." ("flake" :| ["lock"]) []
            :| [ Example "Lock the input `nixpkgs` to another branch than `flake.nix` names, until `flake update` is run." ("flake" :| ["lock", "--override-input", "nixpkgs", "github:NixOS/nixpkgs/nixos-unstable"]) [],
                 Example "Lock a flake and commit its lock file." ("flake" :| ["lock", "./project", "--commit-lock-file"]) []
               ]
      }
  FlakeUpdateCommand ->
    CommandEntry
      { commandForms =
          Form "INPUT..." "Lock the inputs named to what their references name now"
            :| [Form "" "Lock every input so"],
        commandDescription =
          "Writes the `flake.lock` of the flake `--flake` refers to, or else of the working directory's, as `nix flake update` does. Each `INPUT` is the name of an input, or a path of names such as `home-manager/nixpkgs` for an input of an input, and is locked to what its reference names now; the others stay as they are. With none, every input is. What changes is said on stderr. "
            <> flakeLockPlace
            <> " A lock file with an input that is not locked, such as a Git work tree with changes, is not written, with a warning, unless `--allow-dirty-locks` is given."
              :| [flakeLockSettings],
        commandExamples =
          Example "Update every input of the working directory's flake." ("flake" :| ["update"]) []
            :| [ Example "Update `nixpkgs` alone." ("flake" :| ["update", "nixpkgs"]) [],
                 Example "Update the inputs of another flake and commit its lock file." ("flake" :| ["update", "--flake", "./project", "--commit-lock-file"]) []
               ]
      }
  FlakeCheckCommand ->
    CommandEntry
      { commandForms =
          Form "FLAKE" "Check the outputs of a flake, and build its checks"
            :| [Form "" "Check those of the working directory's flake"],
        commandDescription =
          "Evaluates the outputs of the flake `FLAKE` refers to and holds each to what its name says it is, as `nix flake check` does: `packages`, `devShells`, `checks` and `formatter` hold derivations by system, `apps` apps, `overlays` functions of `final`, `templates` a path and a description, `nixosModules` modules, `nixosConfigurations` systems, `bundlers` functions by system and `hydraJobs` derivations at any depth. What `legacyPackages` holds is not looked at. An output of another name is warned of unless another tool gives it a meaning, and so is one with an old name, such as `defaultPackage`."
            :| [ "Then it builds each `checks.SYSTEM.NAME` of this machine's system, one derivation after another. A check whose outputs the store holds or a cache has is neither built nor downloaded, unless `--print-out-paths` or `--out-link` asks for them. The outputs of other systems are left out, and those systems named at the end, unless `--all-systems` is given.",
                 "It ends at the first thing that is wrong, or with `--keep-going` once it has reported everything. Import from derivation is refused in `hydraJobs`, as Hydra refuses it, unless `allow-import-from-derivation` is set to `true`.",
                 "The settings the flake asks for in its `nixConfig` are used as `accept-flake-config` says: once the user has allowed them, for the evaluation and for the builds.",
                 flakeUse
               ],
        commandExamples =
          Example "Check the working directory's flake." ("flake" :| ["check"]) []
            :| [ Example "Check that a flake evaluates for every system, and build nothing." ("flake" :| ["check", "--no-build", "--all-systems"]) [],
                 Example "Report every failure of another flake." ("flake" :| ["check", "./project", "--keep-going"]) []
               ]
      }
  FlakeShowCommand ->
    CommandEntry
      { commandForms =
          Form "FLAKE" "List the outputs of a flake"
            :| [Form "" "List those of the working directory's flake"],
        commandDescription =
          "Prints the outputs of the flake `FLAKE` refers to as a tree, as `nix flake show` does, or with `--json` as an object: a derivation with its name, an app and a template with their descriptions, and anything else as what its name says it is. An output whose sets hold nothing is left out, but for `hydraJobs`, `templates` and those with an old name, such as `defaultPackage`. `bundlers`, and an output whose name has no meaning, are `unknown` whatever they hold."
            :| [ "A derivation of another system than this machine's is named and not evaluated unless `--all-systems` is given, and so is what `legacyPackages` holds unless `--legacy` is. One that takes an import from derivation is named too, and not built, unless `allow-import-from-derivation` is set to `true`.",
                 noNixConfig,
                 flakeUse
               ],
        commandExamples =
          Example "List the outputs of the working directory's flake." ("flake" :| ["show"]) []
            :| [ Example "List those of another flake, for every system." ("flake" :| ["show", "github:NixOS/patchelf", "--all-systems"]) [],
                 Example "Print them as JSON." ("flake" :| ["show", "--json"]) []
               ]
      }
  FlakeMetadataCommand ->
    CommandEntry
      { commandForms =
          Form "FLAKE" "Print what is known of a flake and its inputs"
            :| [Form "" "Print it of the working directory's flake"],
        commandDescription =
          "Prints the reference of the flake `FLAKE` refers to as the registries give it and as it locks the tree that was fetched, its description, the store path of its tree, its revision, how many revisions led to it and when it was last modified, in this machine's time zone, as `nix flake metadata` does. A fingerprint follows, which two flakes have in common only where their outputs are the same, and then the inputs as a tree, each with the reference it is locked to and the time of that in UTC. With `--json` it prints all that as an object, with the lock file in it."
            :| [ "A line is left out where there is nothing to say: a flake that is not locked, as a Git work tree with changes, has no locked reference, and one whose lock file has an input that is not locked has no fingerprint. Nothing of the outputs is evaluated.",
                 noNixConfig,
                 flakeInputsUse
               ],
        commandExamples =
          Example "Print what is known of the working directory's flake." ("flake" :| ["metadata"]) []
            :| [Example "Print the revision that a branch is at, and the rest, as JSON." ("flake" :| ["metadata", "github:NixOS/patchelf", "--json"]) []]
      }
  FlakeInfoCommand ->
    CommandEntry
      { commandForms =
          Form "FLAKE" "Print what `flake metadata` prints, under a deprecated name"
            :| [Form "" "Print it of the working directory's flake"],
        commandDescription =
          "Does what `flake metadata` does, and warns that this name for it is deprecated, as `nix flake info` does."
            :| [noNixConfig, flakeInputsUse],
        commandExamples =
          Example "Print what is known of the working directory's flake." ("flake" :| ["info"]) [] :| []
      }
  FlakePrefetchCommand ->
    CommandEntry
      { commandForms =
          Form "FLAKE" "Put the tree a flake reference names into the store"
            :| [Form "" "Put the working directory's flake there"],
        commandDescription =
          "Fetches the tree that `FLAKE` names into the store, as `nix flake prefetch` does, and says on stderr where it is and what its NAR hash is, or with `--json` prints an object with both and with the reference as it was fetched and as it locks the tree. The tree need not hold a flake."
            :| [ "The registries are asked of any reference, also of one that is no flake ID, whatever `use-registries` says.",
                 noNixConfig,
                 flakesFeatureNeeded
               ],
        commandExamples =
          Example "Fetch a repository, and keep it in the store with a link." ("flake" :| ["prefetch", "github:NixOS/patchelf", "--out-link", "patchelf-source"]) []
            :| [Example "Print the NAR hash of an archive." ("flake" :| ["prefetch", "--json", "https://example.org/source.tar.gz"]) []]
      }
  FlakePrefetchInputsCommand ->
    CommandEntry
      { commandForms =
          Form "FLAKE" "Put the inputs of a flake into the store"
            :| [Form "" "Put those of the working directory's flake there"],
        commandDescription =
          "Fetches every input that the lock file of the flake `FLAKE` refers to names, at any depth, into the store, as `nix flake prefetch-inputs` does, and says on stderr which one it is fetching. Where one cannot be fetched it says why and goes on with the others, and ends with status 1."
            :| [noNixConfig, flakeInputsUse],
        commandExamples =
          Example "Fetch the inputs of the working directory's flake." ("flake" :| ["prefetch-inputs"]) [] :| []
      }
  FlakeArchiveCommand ->
    CommandEntry
      { commandForms =
          Form "FLAKE" "Put a flake and all its inputs into the store"
            :| [Form "" "Put the working directory's flake there"],
        commandDescription =
          "Fetches the flake `FLAKE` refers to and every input its lock file names, at any depth, into the store, as `nix flake archive` does, so that it can be evaluated with no network. With `--json` it prints their store paths, each input's under its name. Without it nothing is printed."
            :| [ "With `--dry-run` the flake itself is still fetched, and its lock file written, but no input is fetched beyond what locking takes: their paths are worked out from the NAR hashes in the lock file. `--to`, which upstream copies the trees to another store with, is not implemented.",
                 noNixConfig,
                 flakeInputsUse
               ],
        commandExamples =
          Example "Fetch everything the working directory's flake is made from." ("flake" :| ["archive"]) []
            :| [Example "Print the store paths of a flake and its inputs, and fetch no input." ("flake" :| ["archive", "--json", "--dry-run"]) []]
      }
  FlakeCloneCommand ->
    CommandEntry
      { commandForms =
          Form "FLAKE --dest PATH" "Clone a flake's repository"
            :| [Form "--dest PATH" "Clone the repository of the working directory's flake"],
        commandDescription =
          "Clones the Git repository of the flake `FLAKE` refers to into the directory `PATH`, as `nix flake clone` does, and checks out the branch or the tag the reference names. A repository of GitHub, GitLab or SourceHut is cloned over HTTPS. Git does it, and may ask for a password. A reference with a revision is refused."
            :| [ "The tree of any other reference, such as a `path:` or a tarball's, is fetched and copied to `PATH`, where nothing may be yet. The registries are asked of any reference, as by `flake prefetch`.",
                 noNixConfig,
                 flakesFeatureNeeded
               ],
        commandExamples =
          Example "Clone a repository of GitHub's." ("flake" :| ["clone", "github:NixOS/patchelf", "--dest", "patchelf"]) [] :| []
      }
  FlakeInitCommand ->
    CommandEntry
      { commandForms =
          Form "" "Make the files of a flake template in the working directory" :| [],
        commandDescription =
          "Makes the files of a template in the working directory, as `nix flake init` does, and says on stderr what it wrote. "
            <> flakeTemplates
              :| [flakeTemplateSafety, flakesFeatureNeeded],
        commandExamples =
          Example "Start a flake from the default template." ("flake" :| ["init"]) []
            :| [Example "Start one from the template `rust` of another flake." ("flake" :| ["init", "--template", "github:NixOS/templates#rust"]) []]
      }
  FlakeNewCommand ->
    CommandEntry
      { commandForms =
          Form "DIRECTORY" "Make a directory with the files of a flake template" :| [],
        commandDescription =
          "Makes the files of a template in `DIRECTORY`, as `nix flake new` does, and the directory first if it is not there, and says on stderr what it wrote. "
            <> flakeTemplates
              :| [flakeTemplateSafety, flakesFeatureNeeded],
        commandExamples =
          Example "Start a flake in a new directory." ("flake" :| ["new", "project"]) []
            :| [Example "Start one from the template `rust` of another flake." ("flake" :| ["new", "project", "-t", "github:NixOS/templates#rust"]) []]
      }
  PushCommand ->
    CommandEntry
      { commandForms =
          Form "--cache URL PATH..." "Push store paths (and their closures) to a binary cache"
            :| [Form "--cache URL --all" "Push every valid path except derivations, and their closures"],
        commandDescription =
          "Copies the closure of each `PATH`, or with `--all` every valid path except derivations, to the binary cache at `URL`. A `PATH` is a store path, in full or as its base name; a derivation is refused, since a binary cache serves outputs. Paths the cache already holds are skipped, and every NAR is in place before any narinfo announces it. A narinfo carries the signatures the store holds of its path, and the path's content address, as the narinfo upstream's `nix copy` writes does; a signature whose key name is not UTF-8 is left out, with a warning, where upstream writes the name's bytes. An `http://` or `https://` `URL` is a nova-cache server, which adds its own signature to what it receives, and a narinfo is read back to check that the server signed it. A `file://` `URL` names a directory, which gets the layout upstream's `nix copy --to file://` writes, so that any web server can serve it and a substituter can read it through the same `URL`: `nix-cache-info`, a narinfo for each path, signed with the secret key in `--secret-key-file`, and the NARs under `nar/`. The key file is one `key generate-secret` writes, or upstream's `nix key generate-secret` or `nix-store --generate-binary-cache-key`, and a substituter of the cache trusts the public key `key convert-secret-to-public` prints for it. It prints how many paths it pushed and how many the cache already held. Through a daemon (see `--store`) each path's references, NAR hash, deriver, signatures and content address are the daemon's, and its files are read from the store's directory, as upstream's client of a daemon on the same machine reads them." :| [],
        commandExamples =
          Example
            "Push every path in the store except derivations, compressed with zstd, to a cache that takes the API key in `cache-api-key`."
            ("push" :| ["--cache", "https://cache.example.org", "--key-file", "cache-api-key", "--compression", "zstd", "--all"])
            []
            :| [ Example
                   "Write the closure of a build's output, here GNU Hello's, to a binary cache in `/srv/cache`, signed with the secret key in `cache-secret-key`; `HASH` stands for the hash in its path."
                   ("push" :| ["--cache", "file:///srv/cache", "--secret-key-file", "cache-secret-key", "/nix/store/HASH-hello"])
                   []
               ]
      }
  StoreAddCommand ->
    CommandEntry
      { commandForms = Form "PATH" "Add a file or directory to the store, and print its store path" :| [],
        commandDescription =
          "Adds the file, directory or symlink at `PATH` to the store, as the path its content address makes, and prints the store path, as `nix store add` does. The address hashes the NAR of what is at `PATH`, or with `--mode flat` the bytes of the file at `PATH`, as a flat fixed output's are hashed, or with `--mode text` a file's bytes as `builtins.toFile` hashes its text, with SHA-256 unless `--hash-algo` names another. A text's address is its SHA-256 hash, so `--mode text` with another algorithm is refused once `PATH` is read, where upstream stops on an assertion. The store path's name is `PATH`'s last component, which a `PATH` that ends in a separator does not have, unless `--name` gives one. A symlink at `PATH` is added as the symlink. A path the store already holds is left as it is, and nothing keeps the path from the garbage collector. With `--dry-run` it prints the store path and adds nothing. "
            <> addedPathRules
            <> " A directory or a symlink is refused under `--mode flat` and `--mode text`, as `'PATH' is not a regular file` and `file 'PATH' is a symlink`, where upstream hashes the files below a directory before its store refuses the add. `--mode git` is refused once `PATH` is read, where upstream makes the store path: with an algorithm other than `sha1` and `sha256` in upstream's words, and otherwise for the experimental feature it needs, which nova-nix does not implement. Each flag's value is read as the flag is, as upstream reads it, so the first value that is not valid is refused before anything after it is read." :| [],
        commandExamples =
          Example "Add a directory in the working directory to the store and print its store path." ("store" :| ["add", "./dir"]) []
            :| [ Example
                   "Print the store path a file would be added at, its bytes hashed with SHA-1, under another name, and add nothing."
                   ("store" :| ["add", "--dry-run", "--mode", "flat", "--hash-algo", "sha1", "--name", "renamed", "./file"])
                   []
               ]
      }
  StoreAddFixedCommand ->
    CommandEntry
      { commandForms = Form "ALGO PATH..." "Add files to the store as the outputs of fixed-output derivations, and print their store paths" :| [],
        commandDescription =
          "Adds each `PATH`, in the order given, to the store as the path the output of a fixed-output derivation of its name has when its hash is the hash of what is at `PATH` under `ALGO`, and prints each store path once it is added, as `nix-store --add-fixed` does. That is how a derivation whose output is a file nothing can download, such as the ones nixpkgs' `requireFile` makes, builds: once its file is added, the output is valid, and the derivation's builder, which only says where to get the file, does not run. The hash is of the bytes of the file at `PATH`, as `outputHashMode = \"flat\"` hashes an output, or with `--recursive` of its NAR, as `outputHashMode = \"recursive\"` does. The store path's name is `PATH`'s last component, the separators at its end left out. A path the store already holds is left as it is, and nothing keeps the path from the garbage collector; the first `PATH` refused stops the command, the ones before it added. "
            <> addedPathRules
            <> " Without `--recursive` a directory or a symlink is refused, as `'PATH' is not a regular file` and `file 'PATH' is a symlink`, where upstream hashes the files below a directory before its store refuses the add." :| [],
        commandExamples =
          Example "Add an installer that a `requireFile` derivation names by its SHA-256 hash, so that the derivation builds." ("store" :| ["add-fixed", "sha256", "./installer.exe"]) []
            :| [Example "Add a directory as the output of a fixed-output derivation that hashes its NAR with SHA-256." ("store" :| ["add-fixed", "--recursive", "sha256", "./src"]) []]
      }
  StoreDeleteCommand ->
    CommandEntry
      { commandForms = Form "PATH..." "Remove store paths, refused while a root or a path not named keeps them" :| [],
        commandDescription =
          "Deletes each `PATH`'s registration and its tree on disk, as `nix-store --delete` does: the `PATH`s as a set, in the order of their names whatever order they are given in, one given twice once, each with the `PATH`s that reference it, those first. Once it has deleted them all it removes each file of the store's `.links` directory that no path uses any more, as `nix-store --delete` does, and says so on stderr with `deleting unused links...` and `note: hard linking is currently saving SIZE`. It ends by printing how many paths it deleted and the space it freed, as `nix-store --delete` does, also when a refusal, a failure or an interrupt stops it partway, counting the paths it deleted before; a store it refuses before it starts deleting, as below, prints no such line. A `PATH` is a store path, in full or as its base name, and an entry with only a registration or only a tree is deleted too, and so is a store path with neither, freeing nothing, as upstream deletes one; a name that is no store path's is deleted only where the store holds an entry of that name, and is otherwise refused before anything is deleted, as upstream refuses a `PATH` that is no store path. Of the `PATH`s that name no store entry, by their text or because the store holds nothing of them, the first in the order given is the one refused. A path a root keeps, or that a path not named references, is refused with upstream's `Cannot delete path 'PATH' since it is still alive.`, followed for a path a root keeps by `nova-nix store gc --print-roots`, the way to find the root, and for one a path not named references by that path; paths that would be deleted together and reference one another in a cycle are refused in upstream's words, `cycle detected in the references of 'PATH' from 'PATH'`, before any of them is deleted. A refusal ends the command there. A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused, and so is a delete opened directly where a daemon serves the store, which says to delete with `--store daemon`. Through a daemon (see `--store`) the paths go to the daemon in one request, as upstream's `nix store delete` sends them, and the daemon deletes and refuses them as the command does without one; it prints how many paths the daemon deleted and the space it freed, as the daemon answers them, which is none when the daemon refuses a path, the paths it deleted before the refusal included, as upstream's client counts them, and refuses, before asking, a `PATH` that is not a store path, which the daemon cannot name. The daemon's refusal is upstream's, which names upstream's `nix-store --query --roots` and `--query --referrers`, as its client may be upstream's." :| [],
        commandExamples =
          Example
            "Delete a build's output, here GNU Hello's, so that the next build makes it again; `HASH` stands for the hash in its path."
            ("store" :| ["delete", "/nix/store/HASH-hello"])
            []
            :| []
      }
  StoreGcCommand ->
    CommandEntry
      { commandForms = Form "" "Remove every store path not reachable from a root" :| [],
        commandDescription =
          "Deletes every store path no root keeps, directly or through the paths that reference it, and prints how many it deleted and the space it freed, as `nix-store --gc` does. The roots are the links `build` made to its outputs and each generation of a profile, while they stay, the packages of each generation of `nova-nix pc`, until `pc remove` has given everything back, and the links and files under the store's `.nova-nix/gcroots` directory; a path a running program has open is not a root, and a rooted output does not keep the `.drv` that built it. It then removes each file of the store's `.links` directory that no path uses any more, which `store optimise` links the store's identical files to, and says what the links save, with `deleting unused links...` and `note: hard linking is currently saving SIZE` on stderr, as `nix-store --gc` does; the space it freed counts a file a path shares with that directory alone and not one another path shares too. A collection in a store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused. With `--print-roots` it lists the roots and deletes nothing, in such a store as in any other. With `--dry-run` it prints each store path a collection would delete on a line of its own, in the form `nix-store --gc --print-dead` prints them, and deletes nothing; it waits and is refused as a collection is. On Windows it lists a path that a program holds open, which a collection skips. It then says on stderr how many paths there are and the total of the NAR sizes the store recorded when it registered them, and how many have no size recorded, such as what an interrupted build left. The space a collection frees differs from that total: it does not count a file another path shares, and it counts what a collection removes that is no store path, such as other files in the store's directory, which the list and the total leave out. `--print-roots` and `--dry-run` cannot be combined. Through a daemon (see `--store`) the daemon collects or lists, as it does for upstream's `nix store gc`, keeping the temporary roots of every connection to it, and the command prints how many paths it deleted and the space it freed, or the paths it would delete, or the roots, with the daemon's temporary roots among them. Asked for the paths it would delete, the daemon of upstream Nix before 2.36.0, or of Lix, deletes files in the store, so `--dry-run` is refused there; a later one deletes only the record of a root whose link is gone. The daemon holds new writes to the store while a collection runs. Where a daemon serves the store, a collection opened directly is refused, and says to collect with `--store daemon`." :| [],
        commandExamples =
          Example "Delete everything no root keeps." ("store" :| ["gc"]) []
            :| [ Example "List what that would delete, and delete nothing." ("store" :| ["gc", "--dry-run"]) [],
                 Example "List the roots, each as the link that names it and the path it keeps." ("store" :| ["gc", "--print-roots"]) []
               ]
      }
  StoreOptimiseCommand ->
    CommandEntry
      { commandForms = Form "" "Replace identical files in the store by hard links to one copy" :| [],
        commandDescription =
          "Replaces each file of a valid store path that holds the same bytes as another, and is executable or not alike, by a hard link to one copy of it, as `nix-store --optimise` and `nix store optimise` do, and says on stderr how much space that freed and how many files it linked, as `1.0 KiB freed by hard-linking 2 files`. The copy has a name in the store's `.links` directory, the hash of its NAR, and a collection removes each one there that no store path uses any more, as upstream's does, and says what the links save; a file another path shares is not counted as freed when its path is deleted. On Linux a symlink is linked too. A file its owner may write is passed over with a warning, as is, on macOS, everything inside an application bundle's `Contents`, and on Windows a file another process holds open, such as a program that is running, which a later optimisation links. With `auto-optimise-store` on, each path a build, a substitution or an add puts in the store is optimised as it is added. `store optimize` is the same command. A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before anything is read, since none of the paths upstream registers would be optimised; upstream's `nix-store --optimise` optimises them. Through a daemon (see `--store`) the daemon optimises its store, as it does for upstream's `nix store optimise`, and the command prints what it says." :| [],
        commandExamples =
          Example "Replace the store's identical files by hard links." ("store" :| ["optimise"]) []
            :| []
      }
  ProfileAddCommand ->
    CommandEntry
      { commandForms =
          Form "PATH" "Add a derivation from a .nix file, or the store path a path leads to, to a profile"
            :| [ Form "'FLAKE#ATTRIBUTE'" "Add an output of a flake to a profile",
                 Form "'<NAME>'" "Add a derivation from the file the search path finds for NAME to a profile",
                 Form "-" "Add a derivation from the expression read from standard input to a profile",
                 Form "--expr 'EXPR' [ATTRPATH]" "Add a derivation from an inline expression to a profile",
                 Form "--file FILE [ATTRPATH]" "Add an attribute of a file to a profile",
                 Form "" "Add the default package of the working directory's flake to a profile"
               ],
        commandDescription =
          "Adds a package to a profile and switches the profile to a new generation that holds it, as `nix profile add` does. A `PATH` that is in the store, or a link that leads into it, as the `./result` a build links does, adds the store path it is in, which must be valid. Any other `PATH`, a `<NAME>`, `-`, and what `--expr` or `--file` gives, in the store or not, is evaluated and read as upstream's installables read it, and all that it names is one package. "
            <> pathTargets
            <> " A path or a string that names a store path adds it, which must be valid, and one that names an output of a derivation builds that output. Any other value is searched for derivations as `build` searches, and each is built for the outputs it installs, those of a derivation found more than once together: the one the value selects when its `outputSpecified` is true, else those its `meta.outputsToInstall` names, else every output. A value that holds no derivation adds nothing. A value that is not a derivation, a set, a list, a path or a string, such as an integer, is refused with `expression does not evaluate to a derivation (or a set or list of those)`. "
            <> foundCalls
            <> " The package is named after the names of its paths without their versions, with `-1`, `-2` and on appended to a name the profile already holds, and has the priority `--priority` gives, 5 unless it gives another. Where two packages hold a file at one path, the profile links the one with the lower number, and two with one number fail the command, which names both files and the commands that would resolve it. "
            <> profileRules
            <> " A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before anything is evaluated, when the store is opened directly." :| (flakeTargets ++ ["A flake's package is added with the outputs `build` builds of it. The profile records where it is from: the flake's reference as it was given, with a path made absolute, the reference of the very tree it was fetched as, the package's attribute path and the outputs that were asked for. It is named after its attribute, or after the flake where that is a default, and has the priority its `meta.priority` asks for unless `--priority` is given. A package that is there already, from the same reference and attribute at the same priority, is left as it is, with a warning."]),
        commandExamples =
          Example
            "Build GNU Hello for Windows from a clone of nova-pkgs and add it to the default profile, which puts `hello` under `~/.nix-profile/bin`."
            ("profile" :| ["add", ".", "-A", "hello"])
            []
            :| [ Example
                   "Add what a build linked from `./result` to the default profile."
                   ("profile" :| ["add", "./result"])
                   [],
                 Example
                   "Add a package of the flake in the working directory to the default profile."
                   ("profile" :| ["add", ".#hello"])
                   [],
                 Example
                   "Add a package whose files the profile links in place of those of one at the default priority."
                   ("profile" :| ["add", "--priority", "4", "./result"])
                   []
               ]
      }
  ProfileRemoveCommand ->
    CommandEntry
      { commandForms =
          Form "NAME..." "Take packages off a profile, by name or by a store path they hold"
            :| [ Form "--regex PATTERN" "Take off a profile the packages whose names a regular expression matches",
                 Form "--all" "Take every package off a profile"
               ],
        commandDescription =
          "Takes packages off a profile and switches the profile to a new generation without them, as `nix profile remove` does. A `NAME` selects the package of that name, and a store path every package that holds it; `--regex` selects every package whose identifier a POSIX extended regular expression matches whole, ignoring case, where a package a flake added is identified by its flake reference and attribute and any other by the names of the store paths it holds without their versions, each once, in order and joined by `, `; and `--all`, which takes nothing beside it, every package. Each package taken off is named, and then how many were taken off and kept; a selector that selects nothing is warned of, and when nothing is selected the profile is left as it is. A number is refused, as upstream refuses one in place of a name, and so is a line that selects nothing, or `--all` beside another selector. "
            <> profileRules
            <> " A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused, when the store is opened directly." :| [],
        commandExamples =
          Example "Take GNU Hello off the default profile." ("profile" :| ["remove", "hello"]) []
            :| [Example "Take every package off a profile other than the default." ("profile" :| ["remove", "--all", "--profile", "./my-profile"]) []]
      }
  ProfileUpgradeCommand ->
    CommandEntry
      { commandForms =
          Form "NAME..." "Upgrade packages of a profile, by name or by a store path they hold, to what their flakes have now"
            :| [ Form "--regex PATTERN" "Upgrade the packages of a profile whose flake reference and attribute a regular expression matches",
                 Form "--all" "Upgrade every package of a profile"
               ],
        commandDescription =
          "Upgrades packages that were added from a flake, and switches the profile to one new generation that holds them all, as `nix profile upgrade` does. It needs the experimental feature `flakes` turned on. It takes the packages `profile remove` would. The flake of each is fetched again by the reference the package was added by, whatever `tarball-ttl` says, and evaluated purely unless `--impure` is given, at the attribute and for the outputs that the profile records. A package keeps its name, its priority and whether it is active. "
            <> profileRules
            <> " A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before anything is evaluated, when the store is opened directly."
              :| [ "A package that was not added from a flake, or was added by a reference that names one tree, as one with a revision does, cannot be upgraded, and is warned of. Nothing is said of one whose flake is still the tree it was made from. That flake is not locked either, so `--override-input` and the flags that map flakes change nothing there, `--output-lock-file` writes nothing and `--no-update-lock-file` refuses nothing. For any other it says `upgrading 'ATTRIBUTE' from flake 'OLD' to 'NEW'` on stderr. A flake in a Git work tree with changes names no one tree, so it counts as changed each time. Where nothing changed, the profile is left as it is. So it is where a package cannot be evaluated or built, or has a file that another package has at the same priority, and the command then says which. A package that another command changes meanwhile is left as that made it, with a warning.",
                   "With `--dry-run` it says what there is to upgrade and leaves the profile as it is. Evaluating a package still writes its `.drv` files, locks its flake and writes the `flake.lock`, and builds what an `import` needs. With `--json` too it prints an object of the packages whose store paths would change, by their names in the profile. A package whose version stays the same is among them too. One whose flake changed and whose store paths did not is left out. Each has its `attrPath` and `originalUrl`, the reference of the tree it was made from as `url` and of the one it would be made from as `newUrl`, and its `version` and `newVersion`. With nothing to upgrade the object is empty.",
                   "The packages of one flake are looked at together, and every flake before what changed is built. The settings that a flake asks for in its `nixConfig` are used as `accept-flake-config` says, and for its own packages alone, as they are evaluated and built. A question about one names the flake that asks. "
                     <> inputsLocked
                     <> " The flags about a lock file hold for each flake that is locked: `--reference-lock-file` is read for each, and `--output-lock-file` keeps the last one's. A lock file that was written stays when the command then fails."
                 ],
        commandExamples =
          Example "Say what there is to upgrade in the default profile." ("profile" :| ["upgrade", "--all", "--dry-run"]) []
            :| [ Example "Upgrade GNU Hello in the default profile." ("profile" :| ["upgrade", "hello"]) [],
                 Example "Upgrade every package of a profile other than the default." ("profile" :| ["upgrade", "--all", "--profile", "./my-profile"]) []
               ]
      }
  ProfileListCommand ->
    CommandEntry
      { commandForms =
          Form "" "Print the packages in a profile"
            :| [Form "--json" "Print a profile's manifest as JSON"],
        commandDescription =
          "Prints each package in a profile, as `nix profile list` does: its name, in bold when stdout takes colour, and its store paths, with a blank line between packages, and for a package a flake added its flake attribute and its original and locked flake references. "
            <> stylingRule
            <> " With `--json` it prints the profile's `manifest.json` instead, indented when stdout is a terminal unless `--pretty` or `--no-pretty` says otherwise, the later of them winning. A profile with no manifest holds no packages. The default profile and its link are made when they are missing, and a profile whose current generation is outside the store is refused, as for every profile command." :| [],
        commandExamples =
          Example "List the packages in the default profile." ("profile" :| ["list"]) []
            :| [Example "Print the default profile's manifest, indented." ("profile" :| ["list", "--json", "--pretty"]) []]
      }
  ProfileHistoryCommand ->
    CommandEntry
      { commandForms = Form "" "Print each generation of a profile and what changed in it" :| [],
        commandDescription =
          "Prints each generation of a profile in order of number, as `nix profile history` does: `Version N (DATE):`, and `Version N (DATE) <- M:` after the first, where `DATE` is the day in UTC the generation was made and `M` the generation listed before it, with `N` in green for the current generation and in bold for the others when stdout takes colour; then a line for each package that differs from generation `M`'s, `NAME: OLD -> NEW`, with the empty-set sign for the versions of a package one of the two lacks, or `No changes.`, and a blank line before the next generation. `NAME` is what `profile remove --regex` matches, and a package's versions are those in its store paths' names, each once and joined by `, `, an epsilon standing for an empty one. "
            <> stylingRule
            <> " A generation whose store path is gone holds no packages. A generation was made when its link was. The default profile and its link are made when they are missing, and a profile whose current generation is outside the store is refused, as for every profile command." :| [],
        commandExamples =
          Example "Show what changed in each generation of the default profile." ("profile" :| ["history"]) []
            :| [Example "Show the generations of a profile other than the default." ("profile" :| ["history", "--profile", "./my-profile"]) []]
      }
  ProfileRollbackCommand ->
    CommandEntry
      { commandForms =
          Form "" "Switch a profile to the generation before the current one"
            :| [Form "--to N" "Switch a profile to generation N"],
        commandDescription =
          "Switches a profile to the newest generation older than its current one, or with `--to N` to generation `N`, as `nix profile rollback` does, and says `switching profile from version CURRENT to N`, `CURRENT` being 0 when the profile has no current generation, and so none older. A generation holds the packages the profile held when it was made, so a rollback brings back what a later change took off, and a change after a rollback makes a generation numbered after the newest. `N` may end in `K`, `M`, `G` or `T`, which multiply it by 1024 once to four times, as upstream reads a number. With `--dry-run` it says where it would switch and switches nothing. "
            <> generationRules :| [],
        commandExamples =
          Example "Switch the default profile back to the generation before the current one." ("profile" :| ["rollback"]) []
            :| [Example "Switch the default profile to generation 2." ("profile" :| ["rollback", "--to", "2"]) []]
      }
  ProfileWipeHistoryCommand ->
    CommandEntry
      { commandForms =
          Form "" "Delete every generation of a profile but the current one"
            :| [Form "--older-than AGE" "Delete the generations of a profile made more than AGE ago, but the newest of them"],
        commandDescription =
          "Deletes every generation of a profile but its current one, as `nix profile wipe-history` does, saying `removing profile version N` for each, so that none can be rolled back to; the next `store gc` drops their roots and deletes what only they kept. With `--older-than Nd`, `N` a whole number of days from 1, it deletes only the generations made more than `N` days ago, but the newest of them, which the profile held then, and never the current one; one made since then that is numbered below the newest of them is kept, with a warning. A generation was made when its link was. With `--dry-run` it says `would remove profile version N` for each and deletes nothing. A profile with no current generation keeps none for being current. "
            <> generationRules :| [],
        commandExamples =
          Example "Delete every generation of the default profile but the current one." ("profile" :| ["wipe-history"]) []
            :| [ Example "Delete the generations made more than 30 days ago, keeping the newest of them." ("profile" :| ["wipe-history", "--older-than", "30d"]) [],
                 Example "Say which generations would be deleted, and delete none." ("profile" :| ["wipe-history", "--dry-run"]) []
               ]
      }
  RegistryListCommand ->
    CommandEntry
      { commandForms = Form "" "Print the entries of the flake registries" :| [],
        commandDescription =
          "Prints each entry of the flake registries on a line, as `nix registry list` does: its registry, the flake reference it maps, and the one it maps it to. "
            <> registryPlaces
            <> " Every registry is read before a line is printed, so nothing is printed when the global one cannot be downloaded and none is kept. "
            <> flakesNeeded :| [],
        commandExamples =
          Example "Print what the user's, the system's and the global registry map." ("registry" :| ["list"]) [] :| []
      }
  RegistryAddCommand ->
    CommandEntry
      { commandForms = Form "FROM TO" "Map a flake reference to another in the user's registry" :| [],
        commandDescription =
          "Maps the flake reference `FROM` to `TO` in the user's registry, as `nix registry add` does, in place of what the registry mapped `FROM` to. The entry goes last, and the first one that maps a reference is used: an entry for `nixpkgs` maps `nixpkgs/nixos-unstable` too, and hides one for that branch that comes after it. "
            <> referenceSpelling
            <> " Nothing is fetched. "
            <> registryWriting :| [],
        commandExamples =
          Example "Have `nixpkgs` name a branch of nixpkgs." ("registry" :| ["add", "nixpkgs", "github:NixOS/nixpkgs/nixos-unstable"]) []
            :| [Example "Map a flake in a registry file of your own." ("registry" :| ["add", "--registry", "./registry.json", "tools", "github:owner/tools"]) []]
      }
  RegistryRemoveCommand ->
    CommandEntry
      { commandForms = Form "FROM" "Remove what maps a flake reference from the user's registry" :| [],
        commandDescription =
          "Removes each entry for the flake reference `FROM` from the user's registry, as `nix registry remove` does. Where there is none the file is written all the same, and the command succeeds. The system's and the global registry are not changed, so `FROM` may still be mapped. "
            <> referenceSpelling
            <> " "
            <> registryWriting :| [],
        commandExamples =
          Example "Remove what the user's registry maps `nixpkgs` to." ("registry" :| ["remove", "nixpkgs"]) [] :| []
      }
  RegistryPinCommand ->
    CommandEntry
      { commandForms =
          Form "FLAKE-REF" "Have a flake reference name what it names now, in the user's registry"
            :| [Form "FLAKE-REF TO" "Have it name what another flake reference names now"],
        commandDescription =
          "Maps the flake reference `FLAKE-REF` to the version of a flake that it names now, or that `TO` names, as `nix registry pin` does, in place of what the registry mapped it to. The reference is looked up in every registry, as `registry resolve` looks it up, and not in a file that `--registry` names. The flake is fetched, so a branch becomes the revision it is at, and a tarball or a file gets its hash. "
            <> "The entry goes last, as `registry add` puts it, so one for `nixpkgs` that is there already hides a pin of `nixpkgs/BRANCH`. To move a `FLAKE-REF` that is pinned in the user's registry to a newer version, name the flake with `TO`, or take the entry out with `registry remove` first: by itself it names the pinned version. While it is pinned to a flake of GitHub, GitLab or SourceHut, `FLAKE-REF/BRANCH` is refused unless that branch is at the pinned revision, and while it is pinned to a Git repository, `FLAKE-REF/BRANCH` is the pinned version too. "
            <> "A flake at a path, and a Git work tree with changes that are not committed, have no revision and are not pinned, and the command warns that the flake is not locked: the entry names what is there, and a work tree's is refused once the repository has another commit. "
            <> referenceSpelling
            <> " "
            <> registryWriting :| [],
        commandExamples =
          Example "Have `nixpkgs` name the revision that its branch is at." ("registry" :| ["pin", "nixpkgs"]) []
            :| [Example "Have it name the revision that another branch is at." ("registry" :| ["pin", "nixpkgs", "github:NixOS/nixpkgs/nixos-unstable"]) []]
      }
  RegistryResolveCommand ->
    CommandEntry
      { commandForms = Form "FLAKE-REF..." "Print what flake references name once the registries are consulted" :| [],
        commandDescription =
          "Prints what each flake reference names on a line, as `nix registry resolve` does: the first entry that maps the reference replaces it, and the search starts again until none does. A branch or a revision the reference has and the entry does not is kept, so with `nixpkgs` mapped to `github:NixOS/nixpkgs`, `nixpkgs/nixos-unstable` is `github:NixOS/nixpkgs/nixos-unstable`. A flake ID that no registry maps is refused. The flake is not fetched. "
            <> registryPlaces
            <> " "
            <> referenceSpelling :| [],
        commandExamples =
          Example "Print what `nixpkgs` names." ("registry" :| ["resolve", "nixpkgs"]) [] :| []
      }
  KeyGenerateSecretCommand ->
    CommandEntry
      { commandForms = Form "--key-name NAME" "Print a new secret key for signing store paths" :| [],
        commandDescription =
          "Generates an Ed25519 secret key named `NAME` and prints it on stdout with no line feed after it, as `nix key generate-secret` does: `NAME`, a colon, and the base64 of the key's 64 bytes, the seed it was made from and then that seed's public key. `push --secret-key-file` signs a `file://` cache with such a key, and `key convert-secret-to-public` prints the public key a substituter of the cache trusts. Any `NAME` is taken; the cache's host and the key's number, as in `cache.example.org-1`, is the convention, and a substituter finds the key that checks a signature by the name the signature carries." :| [],
        commandExamples =
          Example "Print a new secret key for a cache at cache.example.org." ("key" :| ["generate-secret", "--key-name", "cache.example.org-1"]) [] :| []
      }
  KeyConvertSecretToPublicCommand ->
    CommandEntry
      { commandForms = Form "" "Print the public key of the secret key read from stdin" :| [],
        commandDescription =
          "Reads a secret key from stdin, all of it as it is, and prints its public key with no line feed after it, as `nix key convert-secret-to-public` does: the key's name, a colon, and the base64 of the key's last 32 bytes. The base64 is read as upstream reads it, up to its first `=` and skipping line feeds, so what follows the padding of a 64-byte key, such as a line feed, is not read; any other character outside base64 before it, a carriage return or a space among them, a key with no name or no bytes, and a key that is not 64 bytes are refused in upstream's words." :| [],
        commandExamples =
          Example "Print the public key of a secret key piped to stdin." ("key" :| ["convert-secret-to-public"]) [] :| []
      }
  DaemonCommand ->
    CommandEntry
      { commandForms = Form "" "Serve the store to other users' Nix clients over a Unix socket, or a named pipe on Windows, until stopped" :| [],
        commandDescription =
          "Serves a store to the other users of the machine until it is stopped, as upstream's `nix daemon` does: it adds, builds and downloads paths for them. Its clients are nova-nix, which goes through it where it cannot write the store, and upstream's `nix` with `--store daemon`. Run it as an account that can write the store. `daemon install` sets it up as a service that starts with the machine."
            :| [ "It opens the platform store, or the one `--store` names, and does not read the `store` setting. It listens on the Unix socket `/nix/var/nix/daemon-socket/socket`, or on Windows on the named pipe `\\\\.\\pipe\\nova-nix-daemon`. `--socket-path` or `$NIX_DAEMON_SOCKET_PATH` names another address, which a client reaches with `--store unix://PATH`.",
                 "The settings `allowed-users` and `trusted-users` say who may connect and whom it trusts. A client it does not trust can change few settings, and a path that client adds must be signed by a trusted key or content-addressed, unless the daemon's `require-sigs` is off. Any client may collect garbage. A client whose primary group is `build-users-group` is refused, and on Windows one whose account belongs to it.",
                 "While it runs, only the daemon collects the store: run `store gc` and `store delete` through it, with `--store daemon` or its `unix://` address.",
                 "It does not start where another daemon serves the store, or where upstream Nix also manages the store, as it may `/nix/store`: name another with `--store`. On Windows it also refuses a system `nix.conf` that an account other than administrators can change, and says how to replace it."
               ],
        commandExamples =
          Example "Serve the platform store, as root, to every user's clients." ("daemon" :| []) []
            :| [Example "Serve a store under `/srv`, on a socket beside it, trusting no client." ("daemon" :| ["--store", "/srv/nix/store", "--socket-path", "/srv/nix/daemon-socket/socket", "--force-untrusted"]) []]
      }
  DaemonInstallCommand ->
    CommandEntry
      { commandForms = Form "" "Register the daemon as a service that starts at boot, give the store to it, and make the build accounts" :| [],
        commandDescription =
          "Sets up the daemon as a service, so that every user of the machine builds through it and shares one store. On Windows, from an elevated terminal, or on Linux or macOS, as root."
            :| [ "On Windows it makes the service `nova-nix`, on build 17763 (Windows 10 version 1809, Windows Server 2019) or later. Run it from an elevated terminal, as the user whose store it is. The service runs this copy of nova-nix and the `nova-nix-sandbox.exe` beside it, so first put both where only administrators can change them, such as under `Program Files`. SYSTEM, Administrators or TrustedInstaller must own the two files and every folder above them but the drive's root, and no other account may be able to change them. A folder you make there can belong to your own account, which is refused: make Administrators its owner.",
                 "The store is `C:\\nix\\store`, or the one `--store` names, on an NTFS volume. The install makes it if it is not there. It hands the folder that holds the store, `C:\\nix`, and everything in it to the service. From then on only the service writes the store, and users read it and build through the service.",
                 "Builds run as local accounts that the install makes: `nixbld1` to `nixbldN`, which network filters keep off the network, and `nixfod1` to `nixfodM`, which run the fixed-output builds. It also makes the folder `%ProgramData%\\nix` for the system `nix.conf`, an Event Log source, and a second service, `nova-nix-devices`, which opens two devices to the containers that builds run in.",
                 "The service starts each time Windows does, and when a command goes through it while it is stopped. The install does not start it: `Start-Service nova-nix` does so at once.",
                 "To upgrade or move nova-nix, run the install again with the new copy and the same `--store` as before, then start the service. The install stops the running service, which ends its builds. To serve another store instead, run `daemon uninstall` first.",
                 "Without `--build-accounts` and `--fixed-output-accounts`, an install keeps the build accounts that are there, and makes more where there are fewer than the default. With one of them it makes or removes accounts until there are as many as it says, so give a number below the default each time.",
                 "An install that is refused has changed nothing, and its message says why. If another account can change a folder above the store, make it changeable by administrators alone, and keep the right of Users to read it. If one can change `%ProgramData%\\nix` or the `nix.conf` in it, move the folder away, run the install again, and write the settings in a new file. The path of the store may not go through a link, and `C:\\nix` may hold nothing but the store. The Base Filtering Engine service must be running. A domain controller is always refused.",
                 "If an install fails partway, run it again to finish it, or `daemon uninstall --store DIR` to undo it.",
                 "On Linux it makes the build users `nixbld1` to `nixbld32` and the group `nixbld`, gives `/nix` to root and `/nix/store` to root and that group, and writes and enables the systemd unit `nova-nix-daemon.service`. It does not start it: `systemctl start nova-nix-daemon` does. The unit runs the copy of nova-nix that runs the command, so first put it where only root can change it. Under `sudo`, `--owner` has to be given. `--store`, `--build-accounts` and `--fixed-output-accounts` are for Windows.",
                 "A store already in `/nix` is taken for root when it is the user's whom `--owner` names: every file in it and beside it goes to root, with no write access for the group or others, no set-id bit and, on Linux, no extended attribute. A store that holds a device is refused. An install made by the installer's script is left as it is, but for the unit where it differs. The store of a finished install is not looked into. A run that stops is finished by running the command again, and a second run changes nothing.",
                 "On Linux it is refused, changing nothing, on NixOS, without systemd running, with SELinux enforcing, where the system cannot make accounts, where `/nix` or the store is a link, where upstream Nix manages the store, where `/nix` is neither root's nor the owner's or another tool made it (which is not so where root is the owner named), where `/nix` or what it holds is what an uninstall would refuse, or can be changed by accounts other than its owner, where an account, group or id of the build users is another's, where the system's `nix.conf` sets another `build-users-group`, and where accounts other than root can change the program, what the release carries beside it or a configuration file the daemon reads, where the sandbox helper is missing, where the program is in the store, and where the program's path holds white space, a control character, a quote, a backslash, `%` or `$`.",
                 "On macOS it installs as on Linux, with these differences. The build users are `_nixbld1` to `_nixbld32`, made before `/nix` is touched, and macOS's privacy settings can refuse to make them, as over SSH. `/nix` is the APFS volume that `self install` sets up, which is set up first where it is not. The service is a launchd job, `ai.novavero.nova-nix.daemon`, which runs a script in `/Library/Application Support/nova-nix` that waits for the program and runs it, and logs to `/var/log/nova-nix-daemon.log`. It is not loaded: `launchctl bootstrap system /Library/LaunchDaemons/ai.novavero.nova-nix.daemon.plist` starts it, and one that is loaded already takes up a change after `launchctl bootout system/ai.novavero.nova-nix.daemon` and a new `bootstrap`. Over an install of the installer's script it records the volume in `/etc/fstab` and sets its boot job as `self install` keeps them, writes the job's plist and script where they differ, and encrypts the volume where FileVault is on. A take removes access control lists, clears the `uchg` and `uappnd` flags and leaves extended attributes. A store that holds a socket is refused, since macOS cannot open one to hold it while it changes hands. An access control list that allows anything on what the daemon runs or reads, on the job's plist or script, or on a folder above one, counts as write access for others. Nothing of what is Linux's own refuses it, and it asks for no sandbox helper.",
                 "With `--dry-run` it makes the same checks, prints each change it would make on a line of its own, and changes nothing. It fails with the same message where the install would be refused.",
                 "The documentation's daemon and Windows sandbox references list the rights, access lists, restart times and exit codes."
               ],
        commandExamples =
          Example "Install the daemon for the platform store, from an elevated terminal." ("daemon" :| ["install"]) []
            :| [ Example "On Linux, install it over the store of the user with id 1000." ("daemon" :| ["install", "--owner", "1000"]) [],
                 Example "Install it for a store under `D:\\nix`." ("daemon" :| ["install", "--store", "D:\\nix\\store"]) [],
                 Example "Install it with 8 build accounts, and 2 more for fixed-output builds." ("daemon" :| ["install", "--build-accounts", "8", "--fixed-output-accounts", "2"]) [],
                 Example "Check that an install would go on, and say what it would change, without changing anything." ("daemon" :| ["install", "--dry-run"]) []
               ]
      }
  DaemonUninstallCommand ->
    CommandEntry
      { commandForms = Form "" "Hand the daemon's store back, and remove its service and build accounts" :| [],
        commandDescription =
          "Undoes `daemon install` and gives the store back. On Windows, from an elevated terminal, or on Linux or macOS, as root."
            :| [ "On Windows it stops the service, waiting up to 95 seconds for it to stop, which ends the builds that are running. It hands the store to the account that runs the command, so run it as the user who is to own the store.",
                 "It then removes the build accounts and their groups, the network filters, the services `nova-nix` and `nova-nix-devices`, and the Event Log source. The store and what is in it stay, and so does `%ProgramData%\\nix` with its `nix.conf`.",
                 "If the service is already gone, as after an install that failed partway, name its store with `--store DIR`. Check the path: any store you name is handed to you. Without `--store` the store is not handed back and the two groups are kept, and the command says so.",
                 "An uninstall that is refused has changed nothing, and its message says what to do. It is refused where `--store` names another store than the service's, or where the store holds an access entry it cannot take off. While groups or accounts the install made are still there, it is also refused where the store's folder is missing or a link, or where the Base Filtering Engine service is stopped.",
                 "If it fails partway, run it again as the message says.",
                 "On Linux it removes the unit `nova-nix-daemon.service`, the build users `nixbld1` to `nixbld32` and the group `nixbld`, and what the daemon keeps in `/nix/var/nix`. It stops the service first, which ends its builds. It gives `/nix/store` and all in it to the user `--owner` names, with no write access for the group or others and no set-id bit. Whoever gets the store can change every program in it, those other users run included. Under `sudo`, `--owner` has to be given.",
                 "The daemon's program in `/nix/var/nova-nix` and its `PATH` lines in the system's startup files stay. While they are there and the owner is not root, `/nix` stays root's, since its owner could put another program where every user's `PATH` leads. `nova-nix self uninstall --daemon`, run as the owner, removes them and finishes.",
                 "On Linux it is refused, changing nothing, where `/nix` or the store is a link, where upstream Nix manages the store, where `/nix` is neither root's nor the owner's, where the store holds something that is neither root's, the owner's nor a build user's, a file with another name outside it, a device or a folder on another device than the store, where a folder that is not root's holds something of another account than its own, where something is mounted inside it, where the service is there and systemd is not running, and where `--owner` names no account. A run that stops is finished by running the command again.",
                 "On macOS it removes an install for every user as on Linux: the launchd job `ai.novavero.nova-nix.daemon` with its script and log, the build users `_nixbld1` to `_nixbld32` and the group `nixbld`. The volume of `/nix` stays. Where it is not mounted, what is not on it is removed, and the store on it stays root's until it is mounted and the command is run again. A build user that macOS's privacy settings keep from being removed is named and left. A socket in the store refuses it too, since macOS cannot open one to hold it while it changes hands.",
                 "With `--dry-run` it makes the same checks, prints each change it would make on a line of its own, and changes nothing."
               ],
        commandExamples =
          Example "Remove the service, from an elevated terminal." ("daemon" :| ["uninstall"]) []
            :| [ Example "Hand back the store of a service that is already gone." ("daemon" :| ["uninstall", "--store", "D:\\nix\\store"]) [],
                 Example "On Linux, give the store to the user with id 1000." ("daemon" :| ["uninstall", "--owner", "1000"]) [],
                 Example "Check that an uninstall would go on, and say what it would change, without changing anything." ("daemon" :| ["uninstall", "--dry-run"]) []
               ]
      }
  DaemonGrantDevicesCommand ->
    CommandEntry
      { commandForms = Form "" "Give the container of a build the access to NUL and the mount point manager, as the service `nova-nix-devices` runs it" :| [],
        commandDescription =
          "The command the Windows service `nova-nix-devices` runs, which `daemon install` registers, and not one to run by hand: the Service Control Manager starts it, and run any other way it fails at once and changes nothing. It gives nova-nix's store capability, which the container of every build holds, the access that the lists of Windows 11 build 26300 give ALL RESTRICTED APPLICATION PACKAGES, which every container holds, to the null device (`\\Device\\Null`, which programs open as `NUL`) and to the mount point manager (`\\Device\\MountPointManager`, which turns a handle into its path with a drive letter): one allow entry on each device's access list, which the list keeps until the machine restarts, and no change to a list that already grants a container the access, as those of that build do. A container that cannot open them fails a build that opens `NUL` or asks for a path's drive letter, such as bash's `/dev/null` and a GHC program's `getExecutablePath`. The service `nova-nix` starts the service as it starts, and again before a build in a container where a device still lacks the access, and refuses the build with the service's exit code where it still does. The command takes no argument, and reads no file or registry value, and no environment variable but `GHCRTS`, which the Haskell runtime reads for every command. The service stops with the Win32 error of the step that failed as its exit code, or 1066 where the step has none, and with the step as its service-specific exit code, which `sc query` shows beside it: the kind of step in the low byte (1 deriving the capability's SID, 2 looking up the native calls, 3 opening a device, 4 reading its access list, 5 rewriting it, 6 writing it) and the device it was made for in the next byte (1 for the null device, 2 for the mount point manager). Both are 0 where it succeeds." :| [],
        commandExamples =
          Example "Registered by `daemon install`, and run by the Service Control Manager." ("daemon" :| ["grant-devices"]) []
            :| []
      }
  PcSwitchCommand ->
    CommandEntry
      { commandForms = Form "[FILE]" "Bring your settings on this Windows PC to what a file says" :| [],
        commandDescription =
          "Evaluates a file of settings and makes the changes that bring the PC to what it asks for, all of them or none: where one fails, those before it are taken back, and where the command is stopped, the next `pc switch`, `pc rollback` or `pc remove` first takes back what it changed. The packages of the file are fetched or built before that, and the switch is refused, with nothing changed, where one cannot be had, has no program in its `bin` folder, or has a program that another one also has. What was there before nova-nix first set a thing is kept, a file under a second name and a value in nova-nix's record, until it is given back: a setting that is no longer in the file goes back to it. An entry for a `PATH` of the type `REG_SZ`, in which Windows replaces no variables, is written with them replaced. The switch makes a generation, numbered after the newest, or none where a generation is current and there is nothing to change. A thing that somebody changed after nova-nix set it makes the switch refuse, by name, before anything is changed; with `--force` it is replaced, and the file that was there is kept aside, where the command says."
            :| [ pcDryRunRule,
                 "A dry run evaluates the file all the same: that writes the `.drv` files of the packages to the store, and fetches and builds what the evaluation needs.",
                 pcFileRule,
                 pcRules
               ],
        commandExamples =
          Example "Bring your settings to your own file." ("pc" :| ["switch"]) []
            :| [ Example "Say what that would change, without changing anything." ("pc" :| ["switch", "--dry-run"]) [],
                 Example "Replace what was changed by hand, keeping each file that is replaced." ("pc" :| ["switch", "--force"]) []
               ]
      }
  PcRollbackCommand ->
    CommandEntry
      { commandForms =
          Form "" "Bring your settings back to the generation before the current one"
            :| [Form "--to N" "Bring your settings to generation N"],
        commandDescription =
          "Makes the changes that lead to the newest generation older than the current one, or with `--to N` to generation `N`, all of them or none, as `pc switch` does. Nothing is evaluated: a generation keeps its settings, the contents of its files and, until a `pc remove`, its packages. A package that a `store gc` has deleted since is fetched again. Where no cache has it the rollback is refused, with nothing changed, and `pc switch` with the file as it was then builds it. A rollback makes no generation, and the next switch that changes something makes one numbered after the newest. With `--force` a thing that somebody changed after nova-nix set it is replaced, as `pc switch --force` replaces it."
            :| [pcDryRunRule, pcRules],
        commandExamples =
          Example "Go back to the generation before the current one." ("pc" :| ["rollback"]) []
            :| [ Example "Say what that would change, without changing anything." ("pc" :| ["rollback", "--dry-run"]) [],
                 Example "Go to generation 2." ("pc" :| ["rollback", "--to", "2"]) []
               ]
      }
  PcHistoryCommand ->
    CommandEntry
      { commandForms = Form "" "Print the generations of your settings on this Windows PC" :| [],
        commandDescription =
          "Prints each generation that `pc switch` made, the oldest first: its number, the day in UTC it was made, and `current` for the one the settings are at."
            :| [pcRules],
        commandExamples = Example "Print the generations." ("pc" :| ["history"]) [] :| []
      }
  PcRemoveCommand ->
    CommandEntry
      { commandForms = Form "" "Give back all that nova-nix pc set on this Windows PC" :| [],
        commandDescription =
          "Puts back what was there before nova-nix first set each thing, and removes what was not there, the folders and registry keys nova-nix made among them once they are empty; an empty one that cannot be removed now is named, and a later change tries again. A thing that somebody changed after nova-nix set it stays as it is and is named, and the command then exits with status 1; with `--force` it is given back as well, and a file that was there is kept aside, where the command says. Once everything is given back, and not before, the packages of all generations are no longer kept, and a `store gc` deletes those that nothing else needs. The generations stay, so `pc rollback --to N` brings one back."
            :| [pcDryRunRule, pcRules],
        commandExamples =
          Example "Give back everything." ("pc" :| ["remove"]) []
            :| [ Example "Say what that would change, without changing anything." ("pc" :| ["remove", "--dry-run"]) [],
                 Example "Give back what was changed by hand since, too." ("pc" :| ["remove", "--force"]) []
               ]
      }
  SelfInstallCommand ->
    CommandEntry
      { commandForms =
          Form "" "Install the release this nova-nix is part of, for one user of the machine"
            :| [ Form "--daemon" "Install it for every user of the machine, with an administrator's or root's rights",
                 Form "--store-only" "Set up the store of one user of the machine"
               ],
        commandDescription =
          "Installs the release that the program that runs is part of, unpacked in the folder above its `bin`. On Windows, for one user, it makes `C:\\nix` for your store, puts the release in `%LOCALAPPDATA%\\Programs\\nova-nix`, adds nova-nix to Installed apps, and puts `%USERPROFILE%\\.nix-profile\\bin` and the install's `bin` first in your `Path`, leaving every entry that is there as it is. It says what it would do and asks first, where Enter is yes. Without a terminal to ask in, it is refused unless `--yes` is given. Open a new terminal afterwards."
            :| [ "With `--daemon` on Windows it installs for every user: the release goes in `%ProgramFiles%\\nova-nix`, Windows' long path setting is turned on, `nova-nix daemon install` makes `C:\\nix` and the service `nova-nix`, the service is started and asked which release it is, and the install is added to Installed apps and at the end of the machine's `Path`. At the end it warns where Developer Mode or Windows' long paths are off.",
                 "Run without administrator rights, it says what it would do and asks as ever, and then Windows asks for those rights with its own prompt. The work is done in the same window, and the command exits as it does. The program that does it has the environment Windows gives it, so a variable set in your window alone, such as a proxy, does not reach it. Where you say no to Windows, nothing is changed. Where the output is redirected, what the run with rights says goes to the window and not there. `--dry-run` takes no rights.",
                 "Over an install for every user of a Windows machine, a service that runs is stopped, which ends the builds it runs, and started again with the new release. Where that fails, or the service is not the new release, the old release and its service are brought back. A service that was stopped on purpose is not started. It is refused, changing nothing, where you have an install for one user (remove it with `self uninstall`, which keeps the store) and where the service `nova-nix` runs another program. The store is the one that service serves, wherever it is. Where `daemon install` of the new release would refuse, it stops with the service as it was and puts no other release in.",
                 "A release is the program and its sandbox helper in `bin`, `share\\nova-nix` and the documents beside them, and nothing else in the folder is read. Over an install that is there, one of the installer's too, it puts its own release in place, whether that is newer, older or the same, and removes the installer's `uninstall.ps1`. Files of your own in the install's folder go with the old release. The release goes in whole or not at all. Run from the installed program, it places no file and puts the rest right, and where nothing is left to do it says so.",
                 "For one user, `C:\\nix` gets a protected access list: full control for you, SYSTEM and Administrators, and read and execute for Users. It is passed on to what `C:\\nix` holds, but not to a store path, which has a list of its own, nor to what a volume mounted there already holds. A new `C:\\nix` is made with it, so it never has the list the drive passes down.",
                 "For one user it is refused, changing nothing, where `C:\\nix` is a link or not a folder, where a file in it belongs to another account or another account may change one, where nova-nix is installed for every user of the machine, where the install's folder holds something else or is a link, and where the program that runs has no whole release to install. The owner of a file is never changed.",
                 "`C:\\nix` may be the folder an NTFS volume is mounted in, which keeps the store on another disk. The folder and the root of the volume then both get the list. The volume must be mounted nowhere else.",
                 "With `--store-only` it sets up `C:\\nix` and installs nothing, and where `C:\\nix` has the list already, it says so and changes nothing. After an install for one user it warns where Developer Mode or Windows' long paths are off. Where a step fails, it says what was done and what was not, and running the command again does what is left.",
                 "On Linux it installs for one user. It makes `/nix` yours, where it is missing or is root's and empty, which takes root and is asked of `sudo`; where that fails, nothing has changed and the command to run as root is named. It puts the release in `~/.nova-nix` and writes one line in your shells' startup files, which puts `~/.nix-profile/bin` and then `~/.nova-nix/bin` on `PATH`: `.profile`, which is made where it is missing, `.bash_profile`, `.bash_login` and `.bashrc` where they exist, `.zshenv` and `.zprofile` where zsh is installed, in `ZDOTDIR` too, and a file of fish's `conf.d` where fish is. A line the installer's script wrote in one of these goes. A file that cannot be written is named and left, with the folders to add to `PATH`, and they are named too for a shell that reads none of these files.",
                 "On Linux it is refused, changing nothing, where nova-nix is installed for every user, where `~/.nova-nix` is a link or holds something else, where your home folder is another account's, as under `sudo`, where `/nix` or the store is a link, where a file or folder in them is another account's, can be changed by others or by a group that is not yours alone, or cannot be read, and where the program that runs has no whole release to install. Where upstream Nix manages the store, the program is installed and the store is left. `--store-only` does the first step alone.",
                 "On macOS it installs for one user too, as on Linux, but for the store. `/nix` is an APFS volume of its own, labelled `nova-nix Store`, in the container `/` is in: macOS makes the folder from `/etc/synthetic.d/nova-nix`, `/etc/fstab` names the volume, and a job of launchd mounts it at boot. `sudo` is asked for the steps that are not done, and a second run of `nova-nix` does them. A volume of the installer's script is taken over with its store. A volume of your own that is mounted at `/nix` is used as it is. In zsh the line goes in `.zprofile` alone.",
                 "On macOS the volume is encrypted where FileVault is on, and with `--encrypt` where it is off. A volume that is there is encrypted in place. Its password is made by nova-nix and kept in `/Library/Application Support/nova-nix/volume-password`, which root alone can read and the job of launchd unlocks the volume with. Where the volume is encrypted and that file is not there, the install is refused. A volume shared with another macOS system on the disk is encrypted with a password that only this system has.",
                 "On macOS it is also refused, changing nothing, where `/nix` is a link or `/etc/synthetic.conf` makes it one, where a line of `/etc/fstab` for `/nix` is not nova-nix's, where another account's volume is mounted at `/nix`, where two volumes are labelled `nova-nix Store`, and where that volume is another account's, or root's and holds something, or has ownership off. `--owner UID` does the part that takes root alone, run as root with `--store-only` for the user with that id, which is not 0. Where `sudo` cannot run it, the message gives that command.",
                 "With `--daemon` on Linux and macOS it installs for every user, and `sudo` is asked for all of it: the part that takes root looks, shows its plan and asks. It does what `daemon install` does, taking your store, with the release put in `/nix/var/nova-nix`, then writes one line in the system's startup files, which puts each user's `~/.nix-profile/bin` and then `/nix/var/nova-nix/bin` on `PATH`, then starts the daemon and waits until it answers with this release. A startup file that is a link, or that accounts other than root can change, is left, and the line to add is named. It takes over what the installer's script installed for every user. An install for one user of yours is left as it is.",
                 "Over an install for every user on Linux and macOS, the daemon is stopped, which ends the builds it runs, only to change its program or its service, or where it does not answer with this release. Where the new release's daemon does not answer, the old release and its service are put back and the old daemon is started. A run that stops is finished by running it again, and where nothing is left to do it says so."
               ],
        commandExamples =
          Example "Install the release, from the folder it was unpacked to." ("self" :| ["install"]) []
            :| [ Example "Say what would change, without changing anything." ("self" :| ["install", "--dry-run"]) [],
                 Example "Install without being asked." ("self" :| ["install", "--yes"]) [],
                 Example "Set up the store and install nothing." ("self" :| ["install", "--store-only"]) [],
                 Example "Install for every user of the machine." ("self" :| ["install", "--daemon"]) []
               ]
      }
  SelfUpgradeCommand ->
    CommandEntry
      { commandForms =
          Form "" "Put the newest release of nova-nix in the place of the one that runs"
            :| [Form "VERSION" "Put another release in its place, an older one too"],
        commandDescription =
          "Downloads the release from GitHub, checks it against the hash in the release's `SHA256SUMS`, unpacks it in a folder of its own, starts it once, and then has it install itself over the install: it runs `self install --yes`, with `--daemon` for an install for every user, and the upgrade exits as that does. So an upgrade does what an install does: it does what is missing, and it is refused where `self install` is. The store, the profiles and `nix.conf` stay as they are. Where the release named, or with none named the newest, is the one that runs, the upgrade is the installed program's `self install`, which does what is missing or says that nothing is. An install folder that is a link is refused."
            :| [ "It works on the install that nova-nix runs from, where the installer or `self install` put that: `%LOCALAPPDATA%\\Programs\\nova-nix` on Windows and `~/.nova-nix` elsewhere for one user, and `%ProgramFiles%\\nova-nix` or `/nix/var/nova-nix` for every user. Any other is upgraded the way it was installed, so it is refused.",
                 "An install for every user is upgraded with an administrator's or root's rights. Windows asks for them once there is something to do, and `--dry-run` takes none there. On Linux and macOS the command is run without `sudo`, which it asks for itself to look at the install, for the release that runs and its `--dry-run` too. A daemon that runs is stopped, which ends the builds it runs, and started again with the new release, as `self install --daemon` says. A service of Windows that was stopped on purpose is not started.",
                 "The exchange of the releases is made whole or not at all. If the machine goes off or the terminal is closed meanwhile, the next upgrade puts a whole release in, the same version too. Files of your own in the install's folder go with the old release, as they do with the installer.",
                 "A nova-nix that runs meanwhile, or a terminal in the install's `bin`, does not stop the upgrade. A build that is running may fail, since it starts the other release's helpers, and can be started again. A release up to 0.25.0.0 on Windows, and up to 0.26.0.0 on Linux and macOS, has no `self install`, so it is refused, on Windows with the command that installs it.",
                 "With `--dry-run` it finds the release, says which it would download, and changes nothing. What the install then does is the new release's to say."
               ],
        commandExamples =
          Example "Upgrade to the newest release." ("self" :| ["upgrade"]) []
            :| [ Example "Say what that would change, without changing anything." ("self" :| ["upgrade", "--dry-run"]) [],
                 Example "Go to a release by its version." ("self" :| ["upgrade", "0.27.0.0"]) []
               ]
      }
  SelfUninstallCommand ->
    CommandEntry
      { commandForms = Form "" "Remove an install of nova-nix from the machine" :| [],
        commandDescription =
          "Removes an install of nova-nix. It says what it would remove and asks first. Without a terminal to ask in, it is refused unless `--yes` is given. A folder that does not hold an install is never removed, and an install folder that is a link is left."
            :| [ "On Windows it removes an install for one user, made by `self install` or by the installer: the folder `%LOCALAPPDATA%\\Programs\\nova-nix`, its two entries in the user's `Path`, and its entry in Installed apps. With `--daemon` it removes the install for every user instead.",
                 "The store in `C:\\nix\\store`, your profiles and what nova-nix has fetched and downloaded stay. `--remove-store` removes them too, and `C:\\nix` where nothing else is in it. It names what it leaves: a profile that is no link into the store, and a folder that holds more, cannot be opened or is not on a drive. It is refused where a file of the store belongs to another account, or another account may change one.",
                 "Where `nova-nix pc` holds settings of yours, they are given back first, as `nova-nix pc remove` does. What you changed by hand since stays, and is named before you are asked; `nova-nix pc remove --force`, run first, gives back what was there before. Where a setting cannot be given back for another reason, or the window runs as administrator, the command is refused and nothing changes. A setting that fails to be given back during the run stops it with nova-nix still installed. With `--remove-store` the record of `nova-nix pc` in your Local AppData folder goes too, unless it holds a setting or a file of yours; one that cannot be removed is named. A link is removed as itself.",
                 "With `--daemon`, on Windows, it removes the install for every user, with an administrator's rights, which Windows asks for as `self install --daemon` says: the service `nova-nix`, which ends the builds it runs, its build accounts, the folder `%ProgramFiles%\\nova-nix`, its two entries in the machine's `Path`, and its entry in Installed apps. The store is handed back to you, and `%ProgramData%\\nix\\nix.conf` stays. `--remove-store` removes the store and what nova-nix keeps for you, not for other users; whose the store is, is judged after it is handed back. At its end it names the other accounts that keep settings `nova-nix pc` changed for them. Where it runs with an administrator's rights, it names them before it asks and in a dry run too. A service that runs another program, or serves another store, is refused. Settings that `nova-nix pc` holds are given back first, before Windows asks, so where you say no to it, they are back and nova-nix is still installed. In a window that runs as administrator, the command is refused while there are settings to give back: run `nova-nix pc remove` in a window that does not, then run this again. Your account has to be an administrator's, since the store goes to the account that removes the install. Without rights, `--dry-run` leaves out what taking down the service changes. Of an install for one user beside it, the program stays, and its store goes with `--remove-store`.",
                 "Where a step fails, it says what was done and what was not, and running the command again does what is left. The program that runs is deleted a moment after the command ends. Where the window is the program's own, as when Settings starts it, a failure waits for Enter before the window closes, unless `--yes` is given.",
                 "On Linux it removes an install for one user, made by `self install` or by the installer's script: the folder `~/.nova-nix`, and the lines added to your shells' startup files. Only a line exactly as one of the two writes it is taken out; one that ends as theirs do and is another is named and stays, and so does a file that cannot be written. `--remove-store` also removes `/nix/store`, your profiles that lead into it and what nova-nix has fetched and downloaded, and `/nix` where it is yours and holds nothing else, which takes root and is asked of `sudo`; without it, `/nix` is left and the command to remove it is named. It is refused where `/nix` or the store is a link or another account's, a volume is mounted on the store, upstream Nix manages it, or nova-nix is installed for every user; an empty `/nix` of root's is left, and the run goes on. It is also refused where your home folder is another account's, as under `sudo`. A file that cannot be removed stops the run and is named, and running the command again does what is left.",
                 "On macOS it removes the same, and with `--remove-store` also the volume `nova-nix Store` with all it holds, the job that mounts it, its line in `/etc/fstab` and what has macOS make `/nix`, which takes root and is asked of `sudo`. Only a volume with that label, in the container `/` is in, is deleted, and only where its root is yours, or is root's and empty, and not where upstream Nix manages a store on it too. A line of `/etc/fstab` that is not nova-nix's is left. A volume that is in use is unmounted by force, after the processes that use it are named. `/nix` stays, empty, until the next restart. `--owner UID` does that part alone, run as root with `--remove-store`.",
                 "Where the volume is encrypted, `--remove-store` removes its password, in `/Library/Application Support/nova-nix`, after the volume. It is refused where the volume is not mounted and the file with its password is not there, since whose the volume is cannot be read then.",
                 "With `--daemon`, on Linux and macOS, it removes the install for every user, made by `self install --daemon` or by the installer's script: the daemon's service, the `PATH` lines in the system's startup files, the program in `/nix/var/nova-nix`, the build users and their group, and what the daemon keeps in `/nix`. The store and all in it are given to you. `--remove-store` removes the store instead, on Linux with `/nix` where nothing else is in it and on macOS with its volume, and what nova-nix keeps for you; where nova-nix is not installed for every user it keeps a store that is there and what leads into it. Other users keep their profiles and caches.",
                 "The command asks `sudo` to run it again with `--owner` and your id, a dry run too, and that run shows the plan and asks; root itself needs no `sudo`. Under `sudo` without `--owner` it is refused. Only a line exactly as the installer writes it is taken out of a startup file. A file that is a link, or that accounts other than root can change, is named with what to take out of it, and `/nix` stays root's while such a file names the daemon's programs. It is refused where `daemon uninstall` is, though a store that is removed is not judged node by node, and with `--remove-store` where a volume is mounted on the store."
               ],
        commandExamples =
          Example "Remove nova-nix, and keep the store." ("self" :| ["uninstall"]) []
            :| [ Example "Say what would be removed, without removing anything." ("self" :| ["uninstall", "--dry-run"]) [],
                 Example "Remove the store and your profiles as well, without being asked." ("self" :| ["uninstall", "--remove-store", "--yes"]) [],
                 Example "Remove the install for every user of the machine." ("self" :| ["uninstall", "--daemon"]) []
               ]
      }

-- | What the commands on a user's own settings do with @--dry-run@, as their
-- descriptions say.
pcDryRunRule :: Text
pcDryRunRule = "With `--dry-run` the command prints a line for each change it would make, which gives the old value and the new one or says what becomes of a file or of an entry of `PATH`, then the packages it would first fetch or build, and then what would make it refuse or what it would leave as it is, but for what only shows once a package is fetched or built. It changes no setting, fetches and builds none of the packages and records nothing. Where an earlier command was stopped before it was done, it names what would first be taken back, and says no more."

-- | Which file of settings a command reads, as their descriptions say.
pcFileRule :: Text
pcFileRule = "The file is `FILE`, or its `default.nix` where that is a folder, and without one `nova-nix\\pc.nix` in the user's Roaming AppData folder; a `pc.nix` in the working directory is read only when it is named. Its value is what `pkgs.pc` of nova-pkgs makes of the settings."

-- | What the commands on a user's own settings share, as their descriptions
-- say.
pcRules :: Text
pcRules = "The settings are those of the signed-in user alone: files in the profile folder, environment variables, entries of the user's `PATH`, packages whose programs that `PATH` finds, and values below `HKEY_CURRENT_USER`. The command takes no administrator's rights and refuses to run with the raised ones of an administrator, and while `USERPROFILE` is set to another folder than the profile folder. What it records is in `nova-nix\\pc` in the Local AppData folder, and a second command at the same time is refused. On other systems it is refused."

-- | What a profile is and where it is, as the descriptions of the
-- commands that change one say.
profileRules :: Text
profileRules = "A profile is a link to one of its generations, `PROFILE-1-link`, `PROFILE-2-link` and on beside it, each a store path holding the packages' files linked into one tree and a `manifest.json` that lists the packages, and each a root the garbage collector keeps. The default profile is `profiles/profile` in the state directory, which is `$NIX_STATE_HOME`, else `$XDG_STATE_HOME/nix`, else `~/.local/state/nix`, or on Windows `%NIX_STATE_HOME%`, else `nix\\state` in the Local AppData folder; `~/.nix-profile`, or with `use-xdg-base-directories` on `profile` in the state directory, links to it, and both are made when they are missing, whichever profile `--profile` names. A profile whose current generation is outside the store, as one upstream Nix keeps in `/nix/store` is while nova-nix uses another store, is refused. A change that finds the profile changed by another command since it began starts again. On Windows each link is a symlink, which needs Developer Mode or an elevated shell."

-- | Where a profile's generations are and which profile a command that
-- switches or deletes them refuses, as their descriptions say.
generationRules :: Text
generationRules = "A profile's generations are `PROFILE-1-link`, `PROFILE-2-link` and on beside it, and its current one is the one its link names by that bare name, as a switch writes it; a link naming anything else, an absolute path included, names no current generation. The default profile and its link are made when they are missing, and a profile whose current generation is outside the store is refused, as for every profile command. On Windows each link is a symlink, which needs Developer Mode or an elevated shell."

-- | When upstream styles what it prints on stdout, as the descriptions of
-- the commands that style a line say.
stylingRule :: Text
stylingRule = "Stdout takes colour when it is a terminal and `TERM` is set to something other than `dumb`, or whatever it is when `CLICOLOR_FORCE` or `FORCE_COLOR` is set, and never while `NO_COLOR` or `NOCOLOR` is set, whatever their values."

-- | What a command that takes a target evaluates, as its description
-- names it.
targetSource :: Text
targetSource = "the file that `PATH` or `--file` names, or its `default.nix` when that is a directory, the file the search path finds for `<NAME>`, the expression read from standard input for `-`, or the expression `--expr` gives"

-- | Where the commands that lock a flake write.
flakeLockPlace :: Text
flakeLockPlace = "The file is written beside `flake.nix` in the flake's directory, or in the work tree of its Git repository, where it is also made known to Git with `git add --intent-to-add` unless Git ignores it. A flake in the store, or one that is not on this machine, has no such place, and needs `--output-lock-file`."

-- | What the commands that lock a flake take of the configuration.
flakeLockSettings :: Text
flakeLockSettings = "The experimental feature `flakes` has to be on. The settings the flake asks for in its `nixConfig` are used as for a target that is a flake's output, and what was downloaded before is asked for again whatever `tarball-ttl` says."

-- | What the commands that evaluate a flake as a whole do with its lock file.
flakeUse :: Text
flakeUse = flakesFeatureNeeded <> " The flake is evaluated purely unless `--impure` is given. " <> inputsLocked

-- | What those do that evaluate nothing of the flake.
flakeInputsUse :: Text
flakeInputsUse = flakesFeatureNeeded <> " " <> inputsLocked

-- | What a command that uses a flake does with an input that is not locked.
inputsLocked :: Text
inputsLocked = "An input that the flake's lock file does not lock is locked, and the file written, as `flake lock` writes it, unless `--no-write-lock-file`, `--no-update-lock-file` or `--override-input` is given. " <> lockFileKept

-- | When a command that uses a flake does not write a lock file that has to
-- change.
lockFileKept :: Text
lockFileKept = "With an input that is not locked, such as a Git work tree with changes, the file is not written, with a warning, unless `--allow-dirty-locks` is given. A flake that has no place for the file, such as one on GitHub or in the store, is refused where the file would have to change, unless a flag such as `--no-write-lock-file` or `--output-lock-file` keeps it from being written there."

-- | What the commands on a flake that use none of its @nixConfig@ do with it,
-- and with the flags for it, which scripts give every command on a flake.
noNixConfig :: Text
noNixConfig = "What the flake asks for in its `nixConfig` is not used. `--accept-flake-config` and `--no-accept-flake-config` are taken and have no effect."

-- | What every command on a flake needs.
flakesFeatureNeeded :: Text
flakesFeatureNeeded = "The experimental feature `flakes` has to be on."

-- | Which template @flake init@ and @flake new@ use, and what they leave.
flakeTemplates :: Text
flakeTemplates = "The template is what `--template` refers to, a flake's reference, a `#` and the name of one of its `templates`, or the default of the flake that the registries know as `templates`. With no name it is `templates.default` of the flake, or else its `defaultTemplate`. The flake is evaluated purely unless `--impure` is given, and the settings it asks for in its `nixConfig` are used as for a target that is a flake's output. A file that is there already stays as it is: one with other contents is named, the rest is written, and the status is 1. No file is executable, whatever it is in the template. In the top directory of a Git repository the new files are made known to Git with `git add --intent-to-add`, and the template's `welcomeText` ends what is said."

-- | What a template cannot do, being someone else's.
flakeTemplateSafety :: Text
flakeTemplateSafety = "Nothing is written outside the directory. A link that is there in the place of a directory of the template is not followed, a template with a name that this machine cannot give a file, or with two that would be one file, is refused before anything is written, and a `.git` in it is left out with a warning."

-- | How a command reads a target that names an output of a flake, for one that
-- wants a package.
flakeTargets :: [Text]
flakeTargets = [flakeNames, "The attribute is looked for in `packages.SYSTEM` of the flake's outputs, then in `legacyPackages.SYSTEM`, then in the outputs themselves, and one that starts with a `.` in the outputs alone. With none it is `packages.SYSTEM.default`, or else `defaultPackage.SYSTEM`.", flakeEvaluation]

-- | 'flakeTargets' for @develop@ and @print-dev-env@, which want a shell.
flakeShellTargets :: [Text]
flakeShellTargets = [flakeNames, "The attribute is looked for in `devShells.SYSTEM` of the flake's outputs, then in `packages.SYSTEM` and `legacyPackages.SYSTEM`, then in the outputs themselves, and one that starts with a `.` in the outputs alone. With none it is `devShells.SYSTEM.default`, or else `devShell.SYSTEM`, or else the default package, `packages.SYSTEM.default` or `defaultPackage.SYSTEM`.", flakeEvaluation]

-- | Which targets name an output of a flake, and which flake.
flakeNames :: Text
flakeNames = "An output of a flake is named by the flake's reference, a `#` and an attribute, such as `'.#hello'` or `'github:NixOS/nixpkgs#hello'`, with the experimental feature `flakes` turned on. A target names one where it holds a `#`, or starts with `flake:`, `path:`, `github:`, `gitlab:`, `sourcehut:`, `git+`, `hg+`, `tarball+` or `file+`. Any other target, and any that `--file` gives, is a file or a directory, one that holds a `flake.nix` too: `.` is its `default.nix`, and `'.#'` the flake. A path in a reference is from the working directory, and the flake is in the first directory from there up that holds a `flake.nix`. In a Git work tree the flake is what Git tracks."

-- | How a flake named as a target is evaluated.
flakeEvaluation :: Text
flakeEvaluation = "The flake is evaluated purely unless `--impure` is given, with its inputs as its `flake.lock` locks them. An input that the file does not lock is locked first, and the file is written, as `flake lock` does. " <> lockFileKept <> " `--arg`, `--argstr` and `-A` are refused beside a flake. The settings that the flake asks for in its `nixConfig` are used as `accept-flake-config` says, and a path among them is copied to the store once its setting is allowed."

-- | How @develop@ and @print-dev-env@ capture a build environment, as
-- upstream's @nix develop@ does.
captureRule :: Text
captureRule = "The derivation's builder must be `bash`, or on Windows `bash` or `bash.exe` in any case. A copy of it, named with `-env` after its name and with no checks on what its outputs refer to, is built in its place, with upstream's `get-env.sh` as its builder's script: it sources `$stdenv/setup` when `stdenv` is set, then writes the variables and functions bash holds to the copy's output, so the copy's path is the one `nix develop` builds. It reads the variables from the declare commands `declare -p` prints, which macOS's `/bin/bash`, bash 3.2, does not print, so a builder that is that bash captures none. What the derivation depends on is built or downloaded first, as `build` does, and a copy already built is not built again."

-- | What @develop@ and @print-dev-env@ refuse before evaluating anything.
developRefusals :: Text
developRefusals = "A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before anything is evaluated, when the store is opened directly."

-- | What @develop@ and @print-dev-env@ require of the derivations a target
-- holds: one, as @nix develop@ does.
singleDerivationRule :: Text
singleDerivationRule = "The value must hold one derivation, counting one that is found twice as one: with another count the command fails with `'ATTR' needs to evaluate to a single derivation, but it evaluated to N derivations`, where ATTR is the `-A` path, empty without one. A value that is not a derivation, a set, a list, a path or a string, such as an integer, is refused with `expression does not evaluate to a derivation (or a set or list of those)`. " <> pathTargets <> " A derivation a string names, as itself or through one of its outputs, is read from the store when evaluation did not make it. A store path that is not a derivation's, which `develop` and `print-dev-env` do not take the deriver of, fails with `argument 'ATTR' did not evaluate to a derivation`."

-- | How a value is called with the arguments @--arg@ and @--argstr@
-- give, upstream's @autoCallFunction@.
callRule :: Text
callRule = "a set with `__functor` stands for what its functor returns given the set, which is called in turn; a function with a set pattern is called with every argument when it takes `...` and otherwise with those its formals name, its defaults filling the rest, and a formal with neither an argument nor a default fails the command; any other value is left as it is."

-- | When the commands that take every derivation a target holds call a
-- function, and how they find the derivations, as @nix-build@ does.
foundCalls :: Text
foundCalls = "Before each component of the `-A` path is selected from it, the value is called as `nix-build` calls it, with the arguments from `--arg` and `--argstr` or with none: " <> callRule <> " The derivations the value holds are those it is, or those found in it as `nix-build` finds them: a set is searched in name order for each attribute whose name is an identifier that is a derivation or, when it is a set, has `recurseForDerivations` true, and a list for each element, each searched in turn when it is no derivation; a set reached by more than one name is found once. The search calls a function at the value itself, at an element of a list, at a set it searches because its `recurseForDerivations` is true, and at each attribute of a set that has `_combineChannels`, and nowhere else: an attribute that is a function is not called."

-- | What the commands that take every derivation a target holds say of a
-- value that is none of a derivation, a set and a list, as @nix-build@ says
-- it.
foundRefusal :: Text
foundRefusal = "A value that is not a derivation, a set or a list, such as a string, is refused with `expression does not evaluate to a derivation (or a set or list of those)`; an empty set or list holds none and is not refused."

-- | What the commands that read a target as upstream's installables do
-- take of a path and of a string, which name a store path as it is.
pathTargets :: Text
pathTargets = "A value that is a path names the store path its copy to the store has, under the name `source`. A value that is a string names what its context holds, which must be exactly one element, a store path or an output of a derivation, and the string must be that path as upstream spells it: a context of another size fails with `string 'S' has N entries in its context. It should only have exactly one entry`, one that stands for a derivation's whole closure with a message saying that is not supported, and a string that is not the path with a message that names the one it should be. The derivation an output of a derivation names is that derivation."

-- | What the reference says of the paths @store add@ and @store add-fixed@
-- add: how they read them, what they print, what they refuse, and how
-- they add through a daemon.
addedPathRules :: Text
addedPathRules = "The algorithm is one of `md5`, `sha1`, `sha256` and `sha512`, and `blake3`, which upstream hashes with only under an experimental feature, is refused, since nova-nix does not hash with it. The store path is printed under the store's directory, as `build` prints an output. A `PATH` that cannot be opened is refused as upstream refuses it, as `opening file \"PATH\": REASON`, with `PATH` made absolute against the working directory, and a name a store path cannot have is refused in upstream's words once `PATH` is read. What is at `PATH` is refused, as upstream refuses it, when the archive made of it is one upstream's parser refuses, such as a directory holding a symlink with an empty target, which macOS makes, refused as `bad archive: NAR contains invalid symlink target`, though `store add --dry-run` prints its store path, as upstream's does. A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before anything is read, when the store is opened directly to be added to. A store opened directly is opened before anything is read, as upstream's commands open theirs, so one that cannot be opened is refused first, with `store add --dry-run` too and before `store add-fixed` reads `ALGO`. Through a daemon (see `--store`) the daemon is asked whether it holds the store path and, when it does not, is sent the NAR with the store path's NAR hash and content address, as upstream's client sends them; a daemon that does not trust the client takes it, since the content address makes the store path."

-- | What the reference says of where the flake registries are.
registryPlaces :: Text
registryPlaces = "The registries are the user's, the `registry.json` beside the user's `nix.conf`; the system's, beside the system's; and the global one, which `flake-registry` names and which is downloaded where it is at a URL, and kept as `tarball-ttl` says. They are consulted in that order. One that is not there holds nothing, and one that cannot be read is warned of."

-- | What the reference says of how the registry commands read a flake
-- reference.
referenceSpelling :: Text
referenceSpelling = "A flake reference is a flake ID (`nixpkgs`, or `nixpkgs/BRANCH`), a URL (`github:NixOS/nixpkgs`) or an absolute path. " <> flakesNeeded

-- | What the reference says a flake reference needs.
flakesNeeded :: Text
flakesNeeded = "Reading a flake ID, or most other references, needs the experimental feature `flakes`."

-- | What the reference says of how a registry file is written.
registryWriting :: Text
registryWriting = "The file is `registry.json` beside the user's `nix.conf`, made with its directory where there is none, or the one `--registry` names, and is replaced whole. Its entries are kept, and what else it holds is not, as upstream keeps nothing else. Where two commands change it at the same time, one of the changes can be lost. A file that does not hold a registry, or has an entry that cannot be read, is refused and left as it is, where upstream writes over it."

-- ---------------------------------------------------------------------------
-- Flags
-- ---------------------------------------------------------------------------

-- | The flags, in the order the JSON and each command's list give them;
-- @--help@ groups them by the commands they apply to.
data FlagName
  = ExprFlag
  | FileFlag
  | AttrFlag
  | OutLinkFlag
  | NoOutLinkFlag
  | OutDirFlag
  | AddRootFlag
  | StrictFlag
  | AtermFlag
  | RawFlag
  | XmlFlag
  | EvalJsonFlag
  | NoLocationFlag
  | ReadWriteModeFlag
  | IncludeFlag
  | NixPathFlag
  | ExtraNixPathFlag
  | ArgFlag
  | ArgStrFlag
  | RestrictEvalFlag
  | PureEvalFlag
  | ImpureFlag
  | AcceptFlakeConfigFlag
  | NoAcceptFlakeConfigFlag
  | OverrideFlakeFlag
  | InputsFromFlag
  | FlakeFlag
  | OverrideInputFlag
  | ReferenceLockFileFlag
  | OutputLockFileFlag
  | NoUpdateLockFileFlag
  | NoWriteLockFileFlag
  | NoBuildFlag
  | AllSystemsFlag
  | KeepGoingFlag
  | PrintOutPathsFlag
  | CheckOutLinkFlag
  | TreeOutLinkFlag
  | DestinationFlag
  | TemplateFlag
  | LegacyFlag
  | CommitLockFileFlag
  | AllowDirtyLocksFlag
  | NoAllowDirtyLocksFlag
  | TraceVerboseFlag
  | NoAllowImportFromDerivationFlag
  | ExtraExperimentalFeaturesFlag
  | SubstituterFlag
  | TrustedKeyFlag
  | FallbackFlag
  | SubstituteFlag
  | NoSubstituteFlag
  | KeepFailedFlag
  | TimeoutFlag
  | MaxSilentTimeFlag
  | CheckFlag
  | ShellCommandFlag
  | PhaseFlag
  | UnpackFlag
  | ConfigureFlag
  | BuildPhaseFlag
  | CheckPhaseFlag
  | InstallFlag
  | InstallCheckFlag
  | IgnoreEnvFlag
  | KeepEnvVarFlag
  | UnsetEnvVarFlag
  | SetEnvVarFlag
  | SandboxFlag
  | NoSandboxFlag
  | RelaxedSandboxFlag
  | ExecWrapperFlag
  | CacheFlag
  | AllFlag
  | KeyFileFlag
  | SecretKeyFileFlag
  | CompressionFlag
  | AddNameFlag
  | AddModeFlag
  | HashAlgoFlag
  | AddRecursiveFlag
  | PrintRootsFlag
  | ForceFlag
  | SetCommitFlag
  | DefineFlag
  | KeyNameFlag
  | ProfileFlag
  | PriorityFlag
  | RegexFlag
  | ToFlag
  | OlderThanFlag
  | RegistryFlag
  | DryRunFlag
  | StoreOnlyFlag
  | EncryptFlag
  | OwnerFlag
  | DaemonFlag
  | RemoveStoreFlag
  | YesFlag
  | RecursiveFlag
  | JsonFlag
  | PrettyFlag
  | NoPrettyFlag
  | ForceTrustedFlag
  | ForceUntrustedFlag
  | DefaultTrustFlag
  | SocketPathFlag
  | BuildAccountsFlag
  | FixedOutputAccountsFlag
  | StoreFlag
  | HelpFlag
  | VersionFlag
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | What the reference says about a flag.
data FlagEntry = FlagEntry
  { -- | The long spelling, without its leading @--@.
    flagLong :: !Text,
    -- | The one-letter spelling, without its leading @-@, where there is
    -- one.
    flagShort :: !(Maybe Char),
    -- | A second long spelling, without its leading @--@, where upstream
    -- accepts one.
    flagAlias :: !(Maybe Text),
    -- | The name of the value it takes, where it takes one.
    flagArgument :: !(Maybe Text),
    -- | What it does, in a line.
    flagDescription :: !Text,
    -- | Where it applies.
    flagScope :: !FlagScope
  }
  deriving (Eq, Show)

-- | Where a flag applies.
data FlagScope
  = -- | To the global form, which runs no command.
    GlobalFlag
  | -- | To each of these commands.
    CommandFlag !(NonEmpty CommandName)
  deriving (Eq, Show)

-- | Every flag, in order.
flagNames :: [FlagName]
flagNames = [minBound .. maxBound]

-- | A flag's spellings: the one-letter one first, where there is one,
-- then the long one and its alias.
flagSpellings :: FlagEntry -> NonEmpty Text
flagSpellings entry = case flagShort entry of
  Just letter -> T.pack ['-', letter] :| (longSpelling entry : alias)
  Nothing -> longSpelling entry :| alias
  where
    alias = map ("--" <>) (toList (flagAlias entry))

-- | A flag's long spelling, which names it.
longSpelling :: FlagEntry -> Text
longSpelling entry = "--" <> flagLong entry

-- | The flags of the global form, in order.
globalFlags :: [FlagName]
globalFlags = filter ((== GlobalFlag) . flagScope . flag) flagNames

-- | What the reference says about each flag.
flag :: FlagName -> FlagEntry
flag name = case name of
  ExprFlag ->
    long "expr" (Just "EXPR") "Evaluate `EXPR` in place of a file; a relative path in it resolves against the working directory. An argument beside it is an attribute path as `-A` takes one, or `.` for the whole value, and may have outputs after a `^`, as in `hello^dev`" evaluating
  FileFlag ->
    short 'f' "file" (Just "FILE") "Evaluate `FILE`: a file, a directory for its `default.nix`, a `<NAME>`, or `-` for standard input. It is evaluated also where it is a store path, which `derivation show` and `profile add` otherwise take as it is. An argument beside it is an attribute path as `-A` takes one, or `.` for the whole value, and may have outputs after a `^`, as in `hello^dev`. Refused beside `--expr`, and where evaluation is pure, by `--pure-eval` or by the `pure-eval` setting" evaluating
  AttrFlag ->
    short 'A' "attr" (Just "ATTRPATH") "Select a dotted attribute path (`a.b.c`), in which a number is the place of an element in a list, from 0" evaluating
  OutLinkFlag ->
    short 'o' "out-link" (Just "PATH") "Link the output from `PATH` in place of `./result`" buildOnly
  NoOutLinkFlag ->
    aliased "no-out-link" "no-link" Nothing "Create no link to the output, and no GC root" buildOnly
  OutDirFlag ->
    short 'o' "out-dir" (Just "PATH") "Make the folder at `PATH` in place of `./result-bundle`" bundleOnly
  AddRootFlag ->
    long "add-root" (Just "PATH") "Link each `.drv` printed from `PATH`, with `-2`, `-3` and so on after it for the later ones, and print the link in place of the `.drv`; each link is a GC root" instantiateOnly
  StrictFlag ->
    long "strict" Nothing "Evaluate every part of the value, before it is printed or, with `--json` and `--xml`, as each part is written; `--raw` evaluates only what its coercion needs (warning: OOM on large results)" evalOnly
  AtermFlag ->
    long "aterm" Nothing "Print the `.drv` ATerm of the derivation the target evaluates to, in place of its value" evalOnly
  RawFlag ->
    long "raw" Nothing "Print the value coerced to a string, as string interpolation coerces it, with no quotes and no newline after it" evalOnly
  XmlFlag ->
    long "xml" Nothing "Print the value as the XML document `builtins.toXML` writes, with the position of each attribute and function in it; a part nothing has evaluated is `<unevaluated />` unless `--strict` is given" evalOnly
  EvalJsonFlag ->
    long "json" Nothing "Print the value as JSON, as `builtins.toJSON` writes it, then a newline; a part nothing has evaluated is refused, as a thunk, a function application or a black hole, unless `--strict` is given" evalOnly
  NoLocationFlag ->
    long "no-location" Nothing "Leave the positions of attributes and functions out of the `--xml` document" evalOnly
  ReadWriteModeFlag ->
    long "read-write-mode" Nothing "Write what evaluation makes (`builtins.toFile`, `builtins.path` and the like) to the store and register it, build or substitute what a path's context names, and make the store path `builtins.storePath` or `builtins.appendContext` names valid, substituting it and failing when no cache has it, as `build` does; without it `eval` computes those paths, writes only what a fetcher fetches and a `builtins.path` or `builtins.filterSource` copy of a store path with references that a string with context names, leaves the paths `builtins.storePath` and `builtins.appendContext` name as they are, and of the outputs a path's context names builds only those that may not be substituted, every one under `substitute = false` and otherwise those of a derivation whose `allowSubstitutes` is false while `always-allow-substitutes` is off, refusing to substitute any other" evalOnly
  IncludeFlag ->
    short 'I' "include" (Just "NAME=PATH") "Add a search path entry (repeatable), ahead of the entries of `nix-path`; `PATH` may be the URL of an archive, which is downloaded into the store and unpacked" evaluatingAny
  NixPathFlag ->
    long "nix-path" (Just "ENTRIES") "Set `nix-path` to `ENTRIES`, separated by spaces, in place of what `nix.conf` and `NIX_PATH` gave it (repeatable, in order with `--extra-nix-path`)" evaluatingAny
  ExtraNixPathFlag ->
    long "extra-nix-path" (Just "ENTRIES") "Add `ENTRIES`, separated by spaces, after the entries `nix-path` has (repeatable, in order with `--nix-path`)" evaluatingAny
  ArgFlag ->
    long "arg" (Just "NAME EXPR") "Pass the value of `EXPR` as the argument `NAME` to a function the target evaluates to" evaluating
  ArgStrFlag ->
    long "argstr" (Just "NAME STRING") "Pass `STRING`, as a string, as the argument `NAME` to a function the target evaluates to" evaluating
  RestrictEvalFlag ->
    long "restrict-eval" Nothing "Confine reads to the search path roots and what the evaluation itself writes, leaving the default search path entries out; fetch only `allowed-uris`" evaluatingAny
  PureEvalFlag ->
    long "pure-eval" Nothing "Confine reads as `--restrict-eval` does, with no search path but the bundled `<nix/*>`, no `currentTime`, `currentSystem` or `storePath`, and pinned fetches only (`allowed-uris` applies only under `--restrict-eval`)" evaluatingAny
  ImpureFlag ->
    long "impure" Nothing "Turn pure evaluation off, which `pure-eval` may have on, and which `derivation show` has on for `--expr` whatever that says, as `nix derivation show` does; a later `--pure-eval` turns it on again" evaluatingAny
  AcceptFlakeConfigFlag ->
    long "accept-flake-config" Nothing "Use the settings a flake asks for in its `nixConfig` without asking, as `accept-flake-config = true` does" takingFlakes
  NoAcceptFlakeConfigFlag ->
    long "no-accept-flake-config" Nothing "Ask about the settings a flake asks for, as `accept-flake-config = false` does" takingFlakes
  OverrideFlakeFlag ->
    long "override-flake" (Just "FROM TO") "Take what refers to the flake `FROM`, such as `nixpkgs`, for the flake `TO` refers to, before any flake registry is looked at" (CommandFlag (flakeCommands <> (RegistryPinCommand :| [])))
  InputsFromFlag ->
    long "inputs-from" (Just "FLAKE") "Take each input of the flake `FLAKE` refers to, by its name, for what that flake locks it to, before any flake registry is looked at" takingFlakes
  FlakeFlag ->
    long "flake" (Just "FLAKE") "Update the inputs of the flake `FLAKE` refers to in place of the working directory's" (CommandFlag (FlakeUpdateCommand :| []))
  OverrideInputFlag ->
    long "override-input" (Just "INPUT FLAKE") "Lock the input at the path `INPUT`, such as `nixpkgs` or `home-manager/nixpkgs`, to what `FLAKE` refers to in place of what its flake says. `flake lock` and `flake update` write that to the lock file, which keeps it until the input is updated; any other command uses it for itself and writes no lock file" locking
  ReferenceLockFileFlag ->
    long "reference-lock-file" (Just "FILE") "Read `FILE` in place of the flake's `flake.lock`; it needs the setting `allow-dirty`" locking
  OutputLockFileFlag ->
    long "output-lock-file" (Just "FILE") "Write the lock file to `FILE` in place of the flake's `flake.lock`, whether it changed or not" locking
  NoUpdateLockFileFlag ->
    long "no-update-lock-file" Nothing "Fail when the lock file has to change; with an input that is not locked, `flake lock` refuses the flake anyway, and any other command warns and goes on" (CommandFlag (EvalCommand :| [InstantiateCommand, BuildCommand, BundleCommand, DevelopCommand, PrintDevEnvCommand, TrustCommand, DerivationShowCommand, FlakeLockCommand, FlakeCheckCommand, FlakeShowCommand, FlakeMetadataCommand, FlakeInfoCommand, FlakePrefetchInputsCommand, FlakeArchiveCommand, ProfileAddCommand, ProfileUpgradeCommand]))
  NoWriteLockFileFlag ->
    long "no-write-lock-file" Nothing "Lock what the lock file does not lock for this command alone, and leave the file as it is, with a warning of what would change in it" usingFlakes
  NoBuildFlag ->
    long "no-build" Nothing "Build no check" flakeCheckOnly
  AllSystemsFlag ->
    long "all-systems" Nothing "Take the outputs of every system, not this machine's alone" flakeOutputs
  KeepGoingFlag ->
    long "keep-going" Nothing "Go on past a failure, and report every one" flakeCheckOnly
  PrintOutPathsFlag ->
    long "print-out-paths" Nothing "Print the path of each output of the checks, in the order of the paths of their `.drv` files; outputs a cache has are downloaded" flakeCheckOnly
  CheckOutLinkFlag ->
    short 'o' "out-link" (Just "PATH") "Link the outputs of the checks, in the order of the paths of their `.drv` files: `PATH` for the first, `PATH-1` for the second and so on, with `-NAME` after it for an output other than `out`; outputs a cache has are downloaded" flakeCheckOnly
  TreeOutLinkFlag ->
    short 'o' "out-link" (Just "PATH") "Make `PATH` a link to the tree, which keeps it in the store" (CommandFlag (FlakePrefetchCommand :| []))
  DestinationFlag ->
    short 'f' "dest" (Just "PATH") "Clone into the directory `PATH`, which is made" (CommandFlag (FlakeCloneCommand :| []))
  TemplateFlag ->
    short 't' "template" (Just "FLAKE") "Use the template that `FLAKE` refers to (default `templates`)" (CommandFlag (FlakeInitCommand :| [FlakeNewCommand]))
  LegacyFlag ->
    long "legacy" Nothing "Show what `legacyPackages` holds" flakeShowOnly
  CommitLockFileFlag ->
    long "commit-lock-file" Nothing "Commit the lock file, and nothing else, when it was written in a Git work tree; `commit-lock-file-summary` gives the summary" locking
  AllowDirtyLocksFlag ->
    long "allow-dirty-locks" Nothing "Write a lock file with an input that is not locked but has a NAR hash, such as a Git work tree with changes, as `allow-dirty-locks = true` does" locking
  NoAllowDirtyLocksFlag ->
    long "no-allow-dirty-locks" Nothing "Write no such lock file, as `allow-dirty-locks = false` does" locking
  TraceVerboseFlag ->
    long "trace-verbose" Nothing "Make `builtins.traceVerbose` behave as `builtins.trace`; without it, the first argument is never forced" evaluatingAny
  NoAllowImportFromDerivationFlag ->
    long "no-allow-import-from-derivation" Nothing "Refuse to build or substitute what a path's context names when `import` or another builtin reads the path, even an output already valid" evaluatingAny
  ExtraExperimentalFeaturesFlag ->
    long "extra-experimental-features" (Just "FEATURES") "Turn on the experimental features `FEATURES` names, upstream's names separated by spaces, beside those `experimental-features` turns on: `fetch-tree` adds `builtins.fetchTree`, and `flakes`, which turns it on too, lets `builtins.getFlake` evaluate a flake, and `builtins.fetchTree`, `builtins.parseFlakeRef` and `builtins.flakeRefToString` read a GitHub, GitLab, sourcehut, path or registry reference, as the `registry` commands do" (CommandFlag (flakeCommands <> registryCommands))
  SubstituterFlag ->
    long "substituter" (Just "URL") "Try this binary cache before building" evaluatingAny
  TrustedKeyFlag ->
    long "trusted-key" (Just "KEY") "Trust signatures by this public key (`NAME:BASE64`) from any substituter" evaluatingAny
  FallbackFlag ->
    long "fallback" Nothing "Build from source if substitution fails" evaluatingAny
  SubstituteFlag ->
    long "substitute" Nothing "Substitute what a cache holds, as `substitute = true` does" evaluatingAny
  NoSubstituteFlag ->
    long "no-substitute" Nothing "Substitute nothing, and build each missing output, as `substitute = false` does" evaluatingAny
  KeepFailedFlag ->
    short 'K' "keep-failed" Nothing "Keep the directory of a build that fails, and the rebuild of an output `--check` finds different as `PATH.check`" building
  TimeoutFlag ->
    long "timeout" (Just "N") "Kill a builder that has run for `N` seconds, as `timeout` does" building
  MaxSilentTimeFlag ->
    long "max-silent-time" (Just "N") "Kill a builder that has written nothing to its log for `N` seconds, as `max-silent-time` does" building
  CheckFlag ->
    long "check" Nothing "Build the derivation again beside its valid outputs, and fail with status 104 if an output comes out different" buildOnly
  ShellCommandFlag ->
    short 'c' "command" (Just "CMD [ARG...]") "Run `CMD` with every argument after it, flags included, in place of an interactive shell" developOnly
  PhaseFlag ->
    long "phase" (Just "NAME") "Run the phase `NAME`, such as `build`, in place of an interactive shell; the last phase flag given wins" developOnly
  UnpackFlag ->
    long "unpack" Nothing "Run the `unpack` phase" developOnly
  ConfigureFlag ->
    long "configure" Nothing "Run the `configure` phase" developOnly
  BuildPhaseFlag ->
    long "build" Nothing "Run the `build` phase" developOnly
  CheckPhaseFlag ->
    long "check" Nothing "Run the `check` phase" developOnly
  InstallFlag ->
    long "install" Nothing "Run the `install` phase" developOnly
  InstallCheckFlag ->
    long "installcheck" Nothing "Run the `installCheck` phase" developOnly
  IgnoreEnvFlag ->
    shortAliased 'i' "ignore-env" "ignore-environment" Nothing "Start the shell with only the variables `--keep-env-var` names and those `--set-env-var` sets" developOnly
  KeepEnvVarFlag ->
    shortAliased 'k' "keep-env-var" "keep" (Just "NAME") "Keep the variable `NAME` under `--ignore-env` (repeatable)" developOnly
  UnsetEnvVarFlag ->
    shortAliased 'u' "unset-env-var" "unset" (Just "NAME") "Unset the variable `NAME` (repeatable)" developOnly
  SetEnvVarFlag ->
    short 's' "set-env-var" (Just "NAME VALUE") "Set the variable `NAME` to `VALUE` (repeatable)" developOnly
  SandboxFlag ->
    long "sandbox" Nothing "Enable sandboxing" evaluatingAny
  NoSandboxFlag ->
    long "no-sandbox" Nothing "Disable sandboxing" evaluatingAny
  RelaxedSandboxFlag ->
    long "relaxed-sandbox" Nothing "Enable sandboxing, but allow builds to disable it" evaluatingAny
  ExecWrapperFlag ->
    long "exec-wrapper" (Just "S=PATH") "Run system `S`'s derivations through `PATH` (repeatable), unless `S` is nova-nix's own system or one `extra-platforms` names, e.g. `x86_64-windows=/usr/bin/wine`; refused where the store is reached through a daemon" (CommandFlag (EvalCommand :| [InstantiateCommand, BuildCommand, BundleCommand, ProfileAddCommand, ProfileUpgradeCommand]))
  CacheFlag ->
    long "cache" (Just "URL") "The cache to push to: a nova-cache server's `http://` or `https://` URL, or a directory's `file://` URL (required)" pushOnly
  AllFlag ->
    long "all" Nothing "Select every valid path except derivations, in place of `PATH...`; for `profile remove` and `profile upgrade`, every package" (CommandFlag (PushCommand :| [ProfileRemoveCommand, ProfileUpgradeCommand]))
  KeyFileFlag ->
    long "key-file" (Just "PATH") "File holding a nova-cache server's API key" pushOnly
  SecretKeyFileFlag ->
    long "secret-key-file" (Just "PATH") "File holding the secret key that signs a `file://` cache's narinfos (required there)" pushOnly
  CompressionFlag ->
    long "compression" (Just "KIND") ("Artifact packaging (" <> pushCompressionValues <> "; default none)") pushOnly
  AddNameFlag ->
    short 'n' "name" (Just "NAME") "Name the store path `NAME`, in place of the last component of `PATH`" storeAddOnly
  AddModeFlag ->
    long "mode" (Just "MODE") "Hash what is added as `MODE` says: `nar`, its NAR (the default); `flat`, the bytes of a file; or `text`, a file's bytes as `builtins.toFile` hashes its text (`git`, which upstream takes under an experimental feature, is refused)" storeAddOnly
  HashAlgoFlag ->
    long "hash-algo" (Just "ALGO") "Hash with `ALGO`, one of `md5`, `sha1`, `sha256` (the default) and `sha512`" storeAddOnly
  AddRecursiveFlag ->
    long "recursive" Nothing "Hash the NAR of what is at each `PATH`, as a recursive fixed-output derivation's output is hashed, in place of a file's bytes" (CommandFlag (StoreAddFixedCommand :| []))
  ForceFlag ->
    long "force" Nothing "For `init`, replace a `default.nix` that is already there; for the `pc` commands, replace what somebody changed after nova-nix set it, and keep each file that is replaced" (CommandFlag (InitCommand :| [PcSwitchCommand, PcRollbackCommand, PcRemoveCommand]))
  SetCommitFlag ->
    long "nova-pkgs" (Just "REV") "Pin nova-pkgs at the commit `REV`, all 40 hexadecimal digits of it, in place of the newest of its `nova-pkgs-unstable` branch" (CommandFlag (InitCommand :| []))
  DefineFlag ->
    short 'D' "define" (Just "NAME=VALUE") "For a CMake project, set a variable as `cmake -DNAME=VALUE` does, and keep it in the recipe; the space after `-D` may be left out, and the value cannot have a space, `*`, `?` or `[`" (CommandFlag (InitCommand :| []))
  PrintRootsFlag ->
    long "print-roots" Nothing "List the roots as `LINK -> PATH` and delete nothing" (CommandFlag (StoreGcCommand :| []))
  KeyNameFlag ->
    long "key-name" (Just "NAME") "The name of the new key, such as `cache.example.org-1` (required)" (CommandFlag (KeyGenerateSecretCommand :| []))
  ProfileFlag ->
    long "profile" (Just "PATH") "Work on the profile at `PATH` in place of the default profile" (CommandFlag (ProfileAddCommand :| [ProfileRemoveCommand, ProfileUpgradeCommand, ProfileListCommand, ProfileHistoryCommand, ProfileRollbackCommand, ProfileWipeHistoryCommand]))
  PriorityFlag ->
    long "priority" (Just "N") "Give the package priority `N` (default 5): of two files at one path, the profile links the one with the lower number" (CommandFlag (ProfileAddCommand :| []))
  RegexFlag ->
    long "regex" (Just "PATTERN") "Select the packages whose identifier a POSIX extended regular expression matches whole, ignoring case: for a package a flake added, its flake reference and attribute, and for any other the names of the store paths it holds, without their versions" (CommandFlag (ProfileRemoveCommand :| [ProfileUpgradeCommand]))
  ToFlag ->
    long "to" (Just "N") "Switch to generation `N` in place of the one before the current" (CommandFlag (ProfileRollbackCommand :| [PcRollbackCommand]))
  OlderThanFlag ->
    long "older-than" (Just "AGE") "Delete only the generations older than `AGE`, `N` days written `Nd`, keeping the newest of them" (CommandFlag (ProfileWipeHistoryCommand :| []))
  RegistryFlag ->
    long "registry" (Just "PATH") "Change the registry file at `PATH`, relative to the working directory, in place of the user's registry" (CommandFlag (RegistryAddCommand :| [RegistryRemoveCommand, RegistryPinCommand]))
  DryRunFlag ->
    long "dry-run" Nothing "Say what the command would change, and do not change it: for `build`, list what it would build and download (evaluating the target still writes its `.drv` files, locks a flake and writes its `flake.lock`, and builds what an `import` needs), for `flake archive`, work out the store paths of the inputs (the flake itself is still fetched, and its lock file written), for `store add`, print the store path it would add, and for `store gc`, the store paths it would delete" (CommandFlag (BuildCommand :| [FlakeArchiveCommand, StoreAddCommand, StoreGcCommand, ProfileUpgradeCommand, ProfileRollbackCommand, ProfileWipeHistoryCommand, DaemonInstallCommand, DaemonUninstallCommand, PcSwitchCommand, PcRollbackCommand, PcRemoveCommand, SelfInstallCommand, SelfUpgradeCommand, SelfUninstallCommand]))
  StoreOnlyFlag ->
    long "store-only" Nothing "Set up the store and install nothing" (CommandFlag (SelfInstallCommand :| []))
  EncryptFlag ->
    long "encrypt" Nothing "On macOS, encrypt the store's volume even where FileVault is off" (CommandFlag (SelfInstallCommand :| []))
  OwnerFlag ->
    long "owner" (Just "UID") "Act for the user with id `UID`: on Linux and macOS, `daemon install` takes their store, `daemon uninstall` gives it to them and, as root, `self install --daemon` and `self uninstall --daemon` do the part that takes root; on macOS, as root, `self install --store-only` and `self uninstall --remove-store` do the part that takes root" (CommandFlag (SelfInstallCommand :| [SelfUninstallCommand, DaemonInstallCommand, DaemonUninstallCommand]))
  DaemonFlag ->
    long "daemon" Nothing "Act on the install for every user of the machine" (CommandFlag (SelfInstallCommand :| [SelfUninstallCommand]))
  RemoveStoreFlag ->
    long "remove-store" Nothing "Remove the store, your profiles and what nova-nix has fetched and downloaded too" (CommandFlag (SelfUninstallCommand :| []))
  YesFlag ->
    long "yes" Nothing "Do not ask before going on" (CommandFlag (SelfInstallCommand :| [SelfUninstallCommand]))
  RecursiveFlag ->
    short 'r' "recursive" Nothing "Print every derivation in the derivation's closure too: through its input derivations and through the references of its input sources" derivationShowOnly
  JsonFlag ->
    long "json" Nothing "Print JSON: the environment in place of the script, the profile's `manifest.json` in place of its packages' lines, the packages there are to upgrade for `profile upgrade` with `--dry-run`, or what the others say in place of their lines" jsonCommands
  PrettyFlag ->
    long "pretty" Nothing "Indent the JSON the command prints, as when stdout is a terminal: all of `derivation show`'s output, and what `--json` prints for the others" prettyCommands
  NoPrettyFlag ->
    long "no-pretty" Nothing "Print the JSON the command prints on one line, as when stdout is not a terminal: all of `derivation show`'s output, and what `--json` prints for the others" prettyCommands
  ForceTrustedFlag ->
    long "force-trusted" Nothing "Trust every client, without asking who it is" daemonOnly
  ForceUntrustedFlag ->
    long "force-untrusted" Nothing "Trust no client, without asking who it is" daemonOnly
  DefaultTrustFlag ->
    long "default-trust" Nothing "Admit and trust each client as `trusted-users` and `allowed-users` say (the default)" daemonOnly
  SocketPathFlag ->
    long "socket-path" (Just "PATH") "Listen on the socket at `PATH`, or on Windows the named pipe `PATH`, in place of `$NIX_DAEMON_SOCKET_PATH` and the default" daemonOnly
  BuildAccountsFlag ->
    long "build-accounts" (Just "N") ("Make `N` build accounts for builds that are not fixed-output, `nixbld1` to `nixbldN`, a whole number from 1 to " <> T.pack (show maxSlotCount) <> " (default " <> T.pack (show (unSlotCount defaultSlotCount)) <> ", or as many as there already are if more)") (CommandFlag (DaemonInstallCommand :| []))
  FixedOutputAccountsFlag ->
    long "fixed-output-accounts" (Just "M") ("Make `M` build accounts for fixed-output builds, `nixfod1` to `nixfodM`, a whole number from 1 to " <> T.pack (show maxSlotCount) <> " (default " <> T.pack (show (unSlotCount defaultFixedOutputSlotCount)) <> ", or as many as there already are if more)") (CommandFlag (DaemonInstallCommand :| []))
  StoreFlag ->
    long "store" (Just "STORE") "Use `STORE`: `auto`, the default, which opens the store directly when its `.nova-nix` directory can be read and written and otherwise goes through the daemon when its socket, or on Windows its pipe or its service, is there; `daemon`, the daemon at its default address; `unix://PATH`, the daemon at that socket, or on Windows `unix://\\\\.\\pipe\\NAME`, that pipe; `local`, the platform store, opened directly; or a store directory, a path with a path separator in it (`./store` for one in the working directory, since a word on its own is refused, as upstream refuses it), which is the store itself, opened directly. Overrides the `store` setting and `NIX_REMOTE`. `daemon` serves a store it opens itself, so it reads this flag alone, and `daemon install` and `daemon uninstall` take the store the service is for, so all three take `auto` or `local` for the platform store or a store directory. A store that holds paths, none of them under the directory it is opened at, is refused" (CommandFlag (EvalCommand :| [InstantiateCommand, BuildCommand, BundleCommand, DevelopCommand, PrintDevEnvCommand, TrustCommand, DerivationShowCommand, FlakeLockCommand, FlakeUpdateCommand, FlakeCheckCommand, FlakeShowCommand, FlakeMetadataCommand, FlakeInfoCommand, FlakePrefetchCommand, FlakePrefetchInputsCommand, FlakeArchiveCommand, FlakeCloneCommand, FlakeInitCommand, FlakeNewCommand, PushCommand, StoreAddCommand, StoreAddFixedCommand, StoreDeleteCommand, StoreGcCommand, StoreOptimiseCommand, ProfileAddCommand, ProfileRemoveCommand, ProfileUpgradeCommand, ProfileListCommand, ProfileHistoryCommand, ProfileRollbackCommand, ProfileWipeHistoryCommand, RegistryListCommand, RegistryAddCommand, RegistryRemoveCommand, RegistryPinCommand, RegistryResolveCommand, KeyGenerateSecretCommand, KeyConvertSecretToPublicCommand, DaemonCommand, DaemonInstallCommand, DaemonUninstallCommand]))
  HelpFlag ->
    long "help" Nothing "Print the commands, flags and settings, and exit" GlobalFlag
  VersionFlag ->
    long "version" Nothing "Print the version and exit" GlobalFlag
  where
    long longName = FlagEntry longName Nothing Nothing
    short letter longName = FlagEntry longName (Just letter) Nothing
    aliased longName aliasName = FlagEntry longName Nothing (Just aliasName)
    shortAliased letter longName aliasName = FlagEntry longName (Just letter) (Just aliasName)
    evalOnly = CommandFlag (EvalCommand :| [])
    buildOnly = CommandFlag (BuildCommand :| [])
    bundleOnly = CommandFlag (BundleCommand :| [])
    instantiateOnly = CommandFlag (InstantiateCommand :| [])
    pushOnly = CommandFlag (PushCommand :| [])
    storeAddOnly = CommandFlag (StoreAddCommand :| [])
    developOnly = CommandFlag (DevelopCommand :| [])
    derivationShowOnly = CommandFlag (DerivationShowCommand :| [])
    daemonOnly = CommandFlag (DaemonCommand :| [])
    -- The commands that print JSON with --json.
    jsonCommands = CommandFlag (PrintDevEnvCommand :| [TrustCommand, FlakeShowCommand, FlakeMetadataCommand, FlakeInfoCommand, FlakePrefetchCommand, FlakeArchiveCommand, ProfileUpgradeCommand, ProfileListCommand])
    -- Those, and the command that prints JSON whatever it is asked.
    prettyCommands = CommandFlag (PrintDevEnvCommand :| [TrustCommand, DerivationShowCommand, FlakeShowCommand, FlakeMetadataCommand, FlakeInfoCommand, FlakePrefetchCommand, FlakeArchiveCommand, ProfileUpgradeCommand, ProfileListCommand])
    -- The commands that evaluate a target, or an attribute of it.
    evaluating = CommandFlag (EvalCommand :| [InstantiateCommand, BuildCommand, BundleCommand, DevelopCommand, PrintDevEnvCommand, TrustCommand, DerivationShowCommand, ProfileAddCommand])
    -- Those that can be given a flake.
    takingFlakes = CommandFlag flakeCommands
    flakeCommands = EvalCommand :| [InstantiateCommand, BuildCommand, BundleCommand, DevelopCommand, PrintDevEnvCommand, TrustCommand, DerivationShowCommand, FlakeLockCommand, FlakeUpdateCommand, FlakeCheckCommand, FlakeShowCommand, FlakeMetadataCommand, FlakeInfoCommand, FlakePrefetchCommand, FlakePrefetchInputsCommand, FlakeArchiveCommand, FlakeCloneCommand, FlakeInitCommand, FlakeNewCommand, ProfileAddCommand, ProfileUpgradeCommand]
    -- Those that read flake references alone.
    registryCommands = RegistryListCommand :| [RegistryAddCommand, RegistryRemoveCommand, RegistryPinCommand, RegistryResolveCommand]
    -- Those that lock a flake.
    locking = CommandFlag (EvalCommand :| [InstantiateCommand, BuildCommand, BundleCommand, DevelopCommand, PrintDevEnvCommand, TrustCommand, DerivationShowCommand, FlakeLockCommand, FlakeUpdateCommand, FlakeCheckCommand, FlakeShowCommand, FlakeMetadataCommand, FlakeInfoCommand, FlakePrefetchInputsCommand, FlakeArchiveCommand, ProfileAddCommand, ProfileUpgradeCommand])
    -- Those that lock a flake to use it.
    usingFlakes = CommandFlag (EvalCommand :| [InstantiateCommand, BuildCommand, BundleCommand, DevelopCommand, PrintDevEnvCommand, TrustCommand, DerivationShowCommand, FlakeCheckCommand, FlakeShowCommand, FlakeMetadataCommand, FlakeInfoCommand, FlakePrefetchInputsCommand, FlakeArchiveCommand, ProfileAddCommand, ProfileUpgradeCommand])
    -- Those that evaluate a target or a flake's outputs.
    evaluatingAny = CommandFlag (EvalCommand :| [InstantiateCommand, BuildCommand, BundleCommand, DevelopCommand, PrintDevEnvCommand, TrustCommand, DerivationShowCommand, FlakeCheckCommand, FlakeShowCommand, FlakeInitCommand, FlakeNewCommand, ProfileAddCommand, ProfileUpgradeCommand])
    flakeOutputs = CommandFlag (FlakeCheckCommand :| [FlakeShowCommand])
    flakeCheckOnly = CommandFlag (FlakeCheckCommand :| [])
    flakeShowOnly = CommandFlag (FlakeShowCommand :| [])
    -- The commands whose builds keep-failed can keep: trust builds only
    -- with builtins, which keep nothing.
    building = CommandFlag (EvalCommand :| [InstantiateCommand, BuildCommand, BundleCommand, DevelopCommand, PrintDevEnvCommand, DerivationShowCommand, FlakeCheckCommand, FlakeShowCommand, FlakeInitCommand, FlakeNewCommand, ProfileAddCommand, ProfileUpgradeCommand])

-- ---------------------------------------------------------------------------
-- Configuration
-- ---------------------------------------------------------------------------

-- | The nix.conf settings the CLI reads, and where it reads them.
data Configuration = Configuration
  { configSettings :: !(NonEmpty Setting),
    -- | Where the settings come from, in a paragraph.
    configDescription :: !Text
  }
  deriving (Eq, Show)

-- | A nix.conf setting.
data Setting = Setting
  { -- | Its name in @nix.conf@.
    settingName :: !Text,
    -- | What it does, in a line.
    settingDescription :: !Text,
    -- | The flag that changes it on one invocation, where there is one: an
    -- entry added to a list, or a Boolean moved from its default; for
    -- @sandbox@, @store@, @timeout@ and @max-silent-time@, the value the
    -- flag names, in place of the configured one; for @substitute@, the
    -- flag that turns it on, which has the flag that turns it off beside
    -- it; for @nix-path@, the flag that replaces it, which has the flag
    -- that adds to it beside it.
    settingFlag :: !(Maybe FlagName)
  }
  deriving (Eq, Show)

-- | A list setting's default as the reference spells it: what it is on a
-- Posix host, and what it is on Windows, each from
-- 'Config.defaultNixConfigFor' so that the text and the behaviour are one
-- value.
defaultOnEachHost :: (Config.NixConfig -> [Text]) -> Text
defaultOnEachHost entries = "default " <> spelled PosixHost <> " on Linux and macOS, " <> spelled WindowsHost <> " on Windows"
  where
    spelled host = T.unwords (map codeSpan (entries (Config.defaultNixConfigFor host)))

-- | The name of a public key, the part of @NAME:KEY@ before the colon.  A
-- key is 44 characters past its name, which is more than a help line has
-- room for beside the descriptions' column, so the reference names the
-- keys it defaults to and does not spell them.
keyName :: Text -> Text
keyName = T.takeWhile (/= ':')

-- | The default of @flake-registry@ as the reference spells it: the file's
-- name and its site, since the URL is longer than a help line has room for
-- beside the descriptions' column.
defaultFlakeRegistry :: Text
defaultFlakeRegistry = codeSpan file <> " on " <> codeSpan (T.dropWhileEnd (== '/') site)
  where
    (site, file) = T.breakOnEnd "/" (TE.decodeUtf8Lenient (Config.ncFlakeRegistry Config.defaultNixConfig))

-- | The settings, and where they are read.
configuration :: Configuration
configuration =
  Configuration
    { configSettings =
        Setting "substituters" ("Binary caches a build substitutes from, each the `http://` or `https://` URL of one a server serves or the `file://` URL of a directory, such as one `push` writes (`file:///D:/cache` on Windows), asked at the `Priority` its `nix-cache-info` states, `0` when it states none, and passed over with a warning when it cannot be opened (" <> defaultOnEachHost Config.ncSubstituters <> "); an assignment replaces the default, so `substituters =` with no value uses none") (Just SubstituterFlag)
          :| [ Setting "trusted-public-keys" ("Public keys, one of which must have signed a substituted path, unless its content address makes the path or `require-sigs` is off (" <> defaultOnEachHost (map keyName . Config.ncTrustedPublicKeys) <> ", each a key's name, as in `NAME:KEY`)") (Just TrustedKeyFlag),
               Setting "secret-key-files" "Files of secret keys, as `key generate-secret` writes them, whose keys sign every output a build makes, and every output a check finds the same that is not yet ultimately trusted, as one built here is, and whose public keys are trusted beside `trusted-public-keys`; a file that cannot be read is passed over when keys are trusted, and fails a build once its builder has ended well, and a check once it finds such an output the same, as a file that holds no key does" Nothing,
               Setting "require-sigs" "Whether a path that is not content-addressed must be signed by a trusted key to be substituted, or added through the daemon with its signatures checked (default `true`)" Nothing,
               Setting "store" "The store commands use, spelled as `--store` spells it (default: `$NIX_REMOTE`, else `auto`)" (Just StoreFlag),
               Setting "fallback" "Build from source when a substitute fails" (Just FallbackFlag),
               Setting "substitute" "Whether anything is substituted: with `false` no cache is asked and each missing output is built, and a daemon takes a client's choice over its own (default `true`); also named `build-use-substitutes`" (Just SubstituteFlag),
               Setting "keep-failed" "Keep the directory of a build that fails, and the rebuild of an output `--check` finds different as `PATH.check` (default `false`)" (Just KeepFailedFlag),
               Setting "auto-optimise-store" "Replace the files of each path the store adds by hard links to the identical files it holds, as `store optimise` replaces them in the whole store (default `false`)" Nothing,
               Setting "always-allow-substitutes" "Substitute a derivation whose `allowSubstitutes` attribute is false" Nothing,
               Setting "max-substitution-jobs" ("How many paths are substituted at once, a path only once every path it references is there, `0` counting as `1`; also named `substitution-max-jobs` (default " <> T.pack (show (Config.ncMaxSubstitutionJobs Config.defaultNixConfig)) <> ")") Nothing,
               Setting "cores" "The `NIX_BUILD_CORES` a builder is given, `0` giving the default count: the CPU limit of the process's cgroup on Linux, otherwise the hardware threads (default `0`)" Nothing,
               Setting "extra-platforms" "Systems besides its own whose builders this machine runs, each as a derivation's `system` names it; a value replaces the default, which `extra-extra-platforms` adds to (default: on x86_64 Linux `i686-linux`, except under WSL1, and `x86_64-v1-linux` up to the x86-64 level libcpuid gives the processor; on Apple silicon with Rosetta installed `x86_64-darwin`; on Windows `i686-windows`, and `aarch64-windows` too on ARM64 Windows)" Nothing,
               Setting "max-call-depth" ("How many function calls may be active around a new one before evaluation refuses it (default " <> T.pack (show defaultMaxCallDepth) <> ")") Nothing,
               Setting "filetransfer-retry-attempts" ("How many times a download or upload is tried, a failure a retry could outlive being tried again; also named `download-attempts` (default " <> T.pack (show defaultDownloadAttempts) <> ")") Nothing,
               Setting "filetransfer-retry-delay" ("The milliseconds of a download's or upload's first retry delay, doubled for each later one up to `filetransfer-retry-max-delay`. It bounds the backoff: with `filetransfer-retry-jitter`, the default, a retry waits up to that much beyond the `Retry-After` a failed answer carries (in seconds or as a date; zero without one), and without jitter the longer of the two (default " <> T.pack (show defaultRetryDelayMs) <> ")") Nothing,
               Setting "filetransfer-retry-delay-rate-limited" ("The same after a server answers 429 or 503, asking for a slower pace (default " <> T.pack (show defaultRateLimitedDelayMs) <> ")") Nothing,
               Setting "filetransfer-retry-max-delay" ("The most milliseconds the doubling of a retry's wait reaches, which a `Retry-After` may exceed (default " <> T.pack (show defaultMaxRetryDelayMs) <> ")") Nothing,
               Setting "filetransfer-retry-jitter" "Whether a retry waits a random time from the server's `Retry-After` (or zero) up to that plus the doubled delay, so that clients that failed together do not retry together; with `false` it waits the longer of the two (default `true`)" Nothing,
               Setting "connect-timeout" ("The seconds a download's or upload's connection may take to be made, the name's resolution, a proxy's exchange and TLS included, before the transfer fails without a retry; `0` waits curl's own 300 seconds (default " <> T.pack (show defaultConnectTimeout) <> ")") Nothing,
               Setting "stalled-download-timeout" ("The seconds a download or upload may move less than a byte a second, taken over the last five seconds it spent waiting, before it fails without a retry; `0` lets one wait for ever (default " <> T.pack (show defaultStalledDownloadTimeout) <> ")") Nothing,
               Setting "tarball-ttl" ("How many seconds the download of `builtins.fetchurl`, `builtins.fetchTarball`, a lookup path URL, a tarball or file input of `builtins.fetchTree` or a flake, the global flake registry, or the page of GitHub, GitLab or SourceHut that says which commit an input's branch or tag names is reused before the server is asked whether it is current, `0` asking every time; a commit's own archive is not asked for again; `builtins.fetchurl` and `builtins.fetchTarball` with a `sha256` are answered by the store when it holds the path, and by this cache when it does not (default " <> T.pack (show defaultTarballTtl) <> ")") Nothing,
               Setting "log-lines" ("How many of the last lines of a failed build's log its failure report adds, where the log is not printed as the builder writes it, as a daemon's is not (default " <> T.pack (show defaultLogLines) <> ")") Nothing,
               Setting "timeout" "How many seconds a builder may run before it is killed and its build fails with `timed out after N seconds`, which fails the command with status 101; `0` sets no limit, and a builtin builder is not held to it; also named `build-timeout` (default `0`)" (Just TimeoutFlag),
               Setting "max-silent-time" "How many seconds a builder may write nothing to its log before it is killed and its build fails as `timeout` fails one; also named `build-max-silent-time` (default `0`)" (Just MaxSilentTimeFlag),
               Setting "restrict-eval" "Turn on restricted evaluation" (Just RestrictEvalFlag),
               Setting "pure-eval" "Turn on pure evaluation" (Just PureEvalFlag),
               Setting "allowed-uris" "URI prefixes a fetch may reach under `restrict-eval`" Nothing,
               Setting "nix-path" nixPathDescription (Just NixPathFlag),
               Setting "trace-verbose" "Make `builtins.traceVerbose` trace" (Just TraceVerboseFlag),
               Setting "allow-import-from-derivation" "Let a builtin that reads a path build or substitute what the path's context names (default: true)" (Just NoAllowImportFromDerivationFlag),
               Setting "trace-import-from-derivation" "Warn, naming the first output, when a builtin that reads a path realises what its context names" Nothing,
               Setting "allow-dirty" "Whether a Git work tree whose tracked files differ from its last commit is fetched as it is; with `false` fetching it fails (default `true`)" Nothing,
               Setting "allow-dirty-locks" "Whether a `flake.lock` is written that has an input that is not locked but has a NAR hash, such as a Git work tree with changes (default `false`); ignored with a warning unless `flakes` is on, as `use-registries` is" (Just AllowDirtyLocksFlag),
               Setting "commit-lock-file-summary" "The summary of the commit that `--commit-lock-file` makes; empty for one that says whether `flake.lock` was added or updated (default); ignored with a warning unless `flakes` is on, as `use-registries` is" Nothing,
               Setting "warn-dirty" "Whether a Git work tree whose tracked files differ from its last commit is warned of when it is fetched, and whether a command warns of a lock file that it does not write for an input that is not locked (default `true`)" Nothing,
               Setting "trust-tarballs-from-git-forges" "Whether the revision of a GitHub, GitLab or SourceHut input names its tree for good, the archive the forge serves of it being trusted to be that revision's; with `false` pure evaluation asks for its `narHash` too (default `true`)" Nothing,
               Setting "experimental-features" "Experimental features to turn on, by upstream's names (default: none); a name upstream does not know is dropped with a warning" (Just ExtraExperimentalFeaturesFlag),
               Setting "flake-registry" ("The global flake registry, in which a search path entry `flake:REF`, and what `registry resolve` and `registry pin` are given, is looked up after the `registry.json` beside the user's `nix.conf` and the one beside the system's, and the only one that a flake ID given to `builtins.fetchTree` or by an input of a flake is looked up in: a URL, which a lookup downloads and keeps as `tarball-ttl` says, an absolute path, or empty for none (default: " <> defaultFlakeRegistry <> "); ignored with a warning unless `experimental-features` turns on `flakes` in the same source or an earlier one, which `--extra-experimental-features` does too late") Nothing,
               Setting "access-tokens" "Tokens to fetch the flakes of GitHub, GitLab and SourceHut with, which a private repository needs and which raise the number of requests GitHub answers, each a `HOST=TOKEN`, `HOST/OWNER=TOKEN` or `HOST/OWNER/REPO=TOKEN`, of which the longest that names a repository is used; a token for GitLab begins with its kind, `PAT:` for a personal access token or `OAuth2:`" Nothing,
               Setting "use-registries" "Whether a flake ID, such as `nixpkgs`, that a command or `builtins.getFlake` is given is looked up in the flake registries, as well as those of the flake's inputs (default: true); ignored with a warning unless `experimental-features` turns on `flakes` in the same source or an earlier one, which `--extra-experimental-features` does too late" Nothing,
               Setting "accept-flake-config" "Use the settings that a flake named on the command line, or one that `profile upgrade` upgrades a package from, asks for in its `nixConfig` without asking (default `false`); without it `bash-prompt`, `bash-prompt-prefix` and `bash-prompt-suffix`, which only `develop` reads, and `commit-lock-file-summary` are used, and any other is asked about, with its value, where standard input and standard error are a terminal, and is otherwise ignored with a warning; an answer can be kept, in `trusted-settings.json` in the user's data directory: `$NIX_DATA_HOME`, else `$XDG_DATA_HOME/nix`, else `~/.local/share/nix`, or on Windows `$NIX_DATA_HOME`, else `nix\\data` in the Local AppData folder; ignored with a warning unless `experimental-features` turns on `flakes` in the same source or an earlier one" (Just AcceptFlakeConfigFlag),
               Setting "sandbox" "Whether a build runs in a sandbox: `true`, `relaxed` (a build that is fixed-output or sets `__noChroot` does not) or `false`; on Windows a process whose builds run as build accounts sandboxes a build in a less privileged AppContainer of its own, and builds one it does not sandbox as a build account in none, except that `relaxed` acts as `true` for a client the daemon does not trust, whose fixed-output build then runs in a container on the host's network and whose derivation that sets `__noChroot` is refused (default: `true` on Linux and in a Windows process whose token holds `SeAssignPrimaryTokenPrivilege` and `SeIncreaseQuotaPrivilege`, `false` elsewhere)" (Just SandboxFlag),
               Setting "sandbox-fallback" "Build unsandboxed, after a warning, where a Linux system cannot make the sandbox, where a Windows process without the privileges that start a build as another account has `sandbox = true`, or where one with them has no `build-users-group` to take an account from; on macOS such a build fails (default `true`)" Nothing,
               Setting "sandbox-paths" "Host paths a sandboxed build sees, each `TARGET=SOURCE` or a path naming itself, with `?` after one that may be missing (default: on Linux `/bin/sh` as a release archive's bundled shell; on macOS `/System/Library/Frameworks`, `/System/Library/PrivateFrameworks`, `/bin/sh`, `/bin/bash` and `/usr/lib`)" Nothing,
               Setting "sandbox-build-dir" "Where a sandboxed build on Linux sees its build directory (default `/build`)" Nothing,
               Setting "sandbox-dev-shm-size" "The size of a sandboxed build's `/dev/shm`, as `tmpfs` takes it (default `50%`)" Nothing,
               Setting "allowed-impure-host-deps" "Host paths at or beneath which a derivation's `__impureHostDeps` may name one for a sandboxed build on macOS (default on macOS: `/System/Library`, `/usr/lib`, `/dev` and `/bin/sh`)" Nothing,
               Setting "darwin-log-sandbox-violations" "Send what a sandboxed build's profile refuses on macOS to the system log" Nothing,
               Setting "require-drop-supplementary-groups" "Fail a sandboxed build when the user's supplementary groups cannot be dropped (default: on for root)" Nothing,
               Setting "filter-syscalls" "Refuse a builder on Linux the system calls that make a file setuid or setgid, those that read or set extended attributes, and those that reach the kernel's keyrings (default `true`)" Nothing,
               Setting "allow-new-privileges" "Let a builder on Linux gain privileges by running a setuid program or one with file capabilities; a build outside the sandbox, unless nova-nix runs as root, then also needs `filter-syscalls = false` (default `false`)" Nothing,
               Setting "pasta-path" "The `pasta` program, from passt, through which a sandboxed fixed-output build on Linux reaches the network from a network namespace of its own, out of reach of the host's abstract Unix sockets; empty leaves such a build the host's network namespace. The default is the `pasta` a release archive carries, where the machine has `/dev/net/tun`, and empty otherwise" Nothing,
               Setting "build-users-group" "The group whose members builds run as, one build to a member at a time, when nova-nix runs as root on Linux or macOS, or in a Windows process whose token holds `SeAssignPrimaryTokenPrivilege` and `SeIncreaseQuotaPrivilege`, and whose members may not connect to the daemon; with it empty a build runs as the user nova-nix runs as, but a Windows service that holds both privileges then runs no program; a Windows daemon ignores the value a client sends (default: `nixbld` for root and for a Windows process with both privileges, empty otherwise)" Nothing,
               Setting "use-xdg-base-directories" "Link the default profile from `profile` in the state directory in place of `~/.nix-profile` (default `false`)" Nothing,
               Setting "ssl-cert-file" "The CA bundle a sandboxed fixed-output build sees (default: `$NIX_SSL_CERT_FILE`, `$SSL_CERT_FILE`, or the first that exists of `/etc/ssl/certs/ca-certificates.crt` and `etc/ssl/certs/ca-bundle.crt` under `/nix/var/nix/profiles/default`)" Nothing,
               Setting "bash-prompt" "The prompt (`PS1`) of an interactive `develop` shell, in place of the user's" Nothing,
               Setting "bash-prompt-prefix" "Text put before the prompt of an interactive `develop` shell" Nothing,
               Setting "bash-prompt-suffix" "Text put after the prompt of an interactive `develop` shell" Nothing,
               Setting "trusted-users" "The users the daemon trusts, each a name, `@GROUP` for a group's members, or `*` for everyone; on Windows an account's name, `NAME` for one of this machine, `DOMAIN\\NAME` or `NAME@DOMAIN` for another, or its SID (default `root`, and on Windows `@S-1-5-32-544`, the machine's administrators)" Nothing,
               Setting "allowed-users" "The users who may connect to the daemon, named as `trusted-users` names them; a trusted user always may (default `*`)" Nothing,
               Setting "trusted-substituters" "Substituters a client the daemon does not trust may ask it for, besides those it uses" Nothing
             ],
      configDescription =
        "`nix.conf` is read in upstream's order: `$NIX_CONF_DIR/nix.conf`, where `NIX_CONF_DIR` defaults to "
          <> codeSpan (systemConfDirName PosixHost)
          <> ", or "
          <> codeSpan (systemConfDirName WindowsHost)
          <> " on Windows; the XDG `nix/nix.conf` files, the config home's in `$NIX_CONFIG_HOME` when that is set, or `$NIX_USER_CONF_FILES`; then `$NIX_CONFIG`. A later source replaces an earlier one's value, an `extra-` prefix on a list setting adds to it instead, and a flag adds to whatever they configure: an entry to a list, or a Boolean moved from its default, which a flag cannot move back; `--substitute` and `--no-substitute` set `substitute` either way, and `--timeout` and `--max-silent-time` replace their settings' values."
    }

-- ---------------------------------------------------------------------------
-- Hosts
-- ---------------------------------------------------------------------------

-- | Where a host's machine-wide config directory comes from, with @nix@
-- beneath it either way: a fixed path (upstream's @sysconfdir@ on Unix) or
-- the ProgramData folder Windows reports for the machine.  One value serves
-- both the lookup and the reference's text, so the two cannot disagree.
data SystemConfDirSource = FixedConfDir !FilePath | ProgramDataConfDir
  deriving (Eq, Show)

-- | A host's machine-wide config directory.
systemConfDirSource :: Host -> SystemConfDirSource
systemConfDirSource host = case host of
  PosixHost -> FixedConfDir posixSysconfDir
  WindowsHost -> ProgramDataConfDir

-- | Upstream's @sysconfdir@ on Unix, which libstore's meson.build forces
-- absolute, so @\/etc\/nix@ is the compiled-in system directory.
posixSysconfDir :: FilePath
posixSysconfDir = "/etc"

-- | The name of Windows' all-users application data directory, the
-- machine-wide config directory there, as the reference spells it.
programDataName :: String
programDataName = "%ProgramData%"

-- | The system config directory as the reference names it: the path on
-- POSIX, the ProgramData folder's name on Windows, each joined with that host's
-- separator whichever host renders it.
systemConfDirName :: Host -> Text
systemConfDirName host = T.pack (base `joined` T.unpack (hostPathText Config.nixConfDirName))
  where
    base = case systemConfDirSource host of
      FixedConfDir dir -> dir
      ProgramDataConfDir -> programDataName
    joined = case host of
      PosixHost -> (Posix.</>)
      WindowsHost -> (Windows.</>)

-- ---------------------------------------------------------------------------
-- Help
-- ---------------------------------------------------------------------------

-- | The width @--help@ wraps its text to.
helpWidth :: Int
helpWidth = 80

-- | How far an entry is indented.
helpIndent :: Int
helpIndent = 2

-- | The least space between an entry and its description.
helpGap :: Int
helpGap = 2

-- | What @--help@ prints: the usage line, each command's forms, the flags
-- grouped by the commands they apply to, each group's title wrapped as its
-- text is, the settings and where they are read, then the global form's
-- flags.
helpLines :: [Text]
helpLines =
  usageLines
    ++ section "Commands:" commandRows
    ++ concatMap (uncurry section) flagGroups
    ++ section "Settings read from nix.conf:" settingRows
    ++ [""]
    ++ map (indentBy helpIndent) (wrapWords (helpWidth - helpIndent) (unmarked (configDescription configuration)))
    ++ [""]
    ++ concatMap (row . flagRow) globalFlags
  where
    usagePrefix = "Usage: "
    usageLines = case fmap (formUsage [programName]) (commandForms globalForm) of
      first :| rest -> (usagePrefix <> first) : map (indentBy (T.length usagePrefix)) rest
    section header rows = "" : wrapWords helpWidth header ++ concatMap row rows
    commandRows =
      [ (formUsage (commandWords name) form, unmarked (formSummary form))
      | name <- commandNames,
        form <- toList (commandForms (command name))
      ]
    flagGroups =
      [ ("Flags for " <> describeCommands names <> ":", map flagRow members)
      | (names, members) <- sortOn groupOrder (Map.toList (Map.fromListWith (flip (++)) grouped))
      ]
    grouped = [(Set.fromList (toList names), [name]) | name <- flagNames, CommandFlag names <- [flagScope (flag name)]]
    groupOrder (names, _) = (Set.lookupMin names, Down (Set.size names))
    settingRows =
      [ (settingName setting, unmarked (settingDescription setting) <> maybe "" (\name -> " (" <> longSpelling (flag name) <> ")") (settingFlag setting))
      | setting <- toList (configSettings configuration)
      ]
    entries = map fst (commandRows ++ concatMap snd flagGroups ++ settingRows ++ map flagRow globalFlags)
    column = helpIndent + foldl' max 0 (map T.length entries) + helpGap
    row (entry, description) = case wrapWords (helpWidth - column) description of
      [] -> [indentBy helpIndent entry]
      first : rest ->
        (indentBy helpIndent (T.justifyLeft (column - helpIndent) ' ' entry) <> first)
          : map (indentBy column) rest

-- | A flag's entry in @--help@: its spellings and its argument, and its
-- description.
flagRow :: FlagName -> (Text, Text)
flagRow name =
  (T.intercalate ", " (toList (flagSpellings entry)) <> maybe "" (" " <>) (flagArgument entry), unmarked (flagDescription entry))
  where
    entry = flag name

-- | Marked text as @--help@ prints it, without its code marks.
unmarked :: Text -> Text
unmarked = T.filter (/= codeMark)

-- | Commands named in a sentence: each by its words, @every command@ for
-- all of them.
describeCommands :: Set.Set CommandName -> Text
describeCommands names
  | names == Set.fromList commandNames = "every command"
  | otherwise = joinWithAnd (map (T.unwords . commandWords) (Set.toAscList names))

-- | Items in a sentence: @a@, @a and b@, @a, b and c@.
joinWithAnd :: [Text] -> Text
joinWithAnd items = case reverse items of
  [] -> ""
  [only] -> only
  final : before -> T.intercalate ", " (reverse before) <> " and " <> final

-- | Text after @width@ spaces.
indentBy :: Int -> Text -> Text
indentBy width = (T.replicate width " " <>)

-- | Text broken into lines of at most @width@ characters, at spaces, each
-- line as full as it can be.  A word longer than the width is a line of
-- its own.
wrapWords :: Int -> Text -> [Text]
wrapWords width text = case T.words text of
  [] -> []
  first : rest -> go first rest
  where
    go line [] = [line]
    go line (word : more)
      | T.length line + 1 + T.length word <= width = go (line <> " " <> word) more
      | otherwise = line : go word more

-- ---------------------------------------------------------------------------
-- JSON
-- ---------------------------------------------------------------------------

-- | The reference as JSON, the bytes of @docs\/cli.json@: the global form,
-- the commands, the flags and the configuration, each command and flag in
-- order, and a command named as it is invoked.  A command's description is
-- one string, with a blank line between its paragraphs.
referenceJson :: BS.ByteString
referenceJson =
  renderIndentedJson $
    object
      [ ("program", JsonString programName),
        ("global", commandJson programName [programName] globalForm),
        ("commands", JsonArray [commandJson (commandInvocation name) (programName : commandWords name) (command name) | name <- commandNames]),
        ("flags", JsonArray (map flagJson flagNames)),
        ("configuration", configurationJson)
      ]
  where
    commandJson invocation commandPart entry =
      object
        [ ("name", JsonString invocation),
          ("synopsis", JsonArray [object [("usage", JsonString (formUsage commandPart form)), ("summary", JsonString (formSummary form))] | form <- toList (commandForms entry)]),
          ("description", JsonString (T.intercalate paragraphBreak (toList (commandDescription entry)))),
          ("examples", JsonArray (map exampleJson (toList (commandExamples entry))))
        ]
    exampleJson example =
      object
        [ ("description", JsonString (exampleDescription example)),
          ("arguments", strings (toList (exampleArguments example))),
          ("command", JsonString (exampleCommandLine example)),
          ("output", strings (exampleOutput example))
        ]
    flagJson name =
      let entry = flag name
       in object
            [ ("name", JsonString (longSpelling entry)),
              ("spellings", strings (toList (flagSpellings entry))),
              ("argument", maybe JsonNull JsonString (flagArgument entry)),
              ("description", JsonString (flagDescription entry)),
              ("commands", strings (scopeInvocations (flagScope entry)))
            ]
    scopeInvocations GlobalFlag = [programName]
    scopeInvocations (CommandFlag names) = map commandInvocation (toList names)
    configurationJson =
      object
        [ ("description", JsonString (configDescription configuration)),
          ( "settings",
            JsonArray
              [ object
                  [ ("name", JsonString (settingName setting)),
                    ("description", JsonString (settingDescription setting)),
                    ("flag", maybe JsonNull (JsonString . longSpelling . flag) (settingFlag setting))
                  ]
              | setting <- toList (configSettings configuration)
              ]
          )
        ]
    object = JsonObject . Map.fromList
    strings = JsonArray . map JsonString
    -- A blank line, which separates paragraphs in Markdown and plain text.
    paragraphBreak = "\n\n"
