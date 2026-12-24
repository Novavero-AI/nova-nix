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
    renderIndentedJson,
  )
where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Foldable (toList)
import Data.List (intersperse, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Builder.Log (defaultLogLines)
import qualified Nix.Config as Config
import Nix.Daemon.BuildAccounts (defaultFixedOutputSlotCount, defaultSlotCount, maxSlotCount, unSlotCount)
import Nix.Eval.CallDepth (defaultMaxCallDepth)
import Nix.Fetch.Cache (defaultTarballTtl)
import Nix.Host (Host (..))
import Nix.HostPath (hostPathText)
import Nix.Http (defaultDownloadAttempts, defaultMaxRetryDelayMs, defaultRateLimitedDelayMs, defaultRetryDelayMs)
import Nix.Http.Timeout (defaultConnectTimeout, defaultStalledDownloadTimeout)
import Nix.Json (Json (..), renderJson)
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
  | DevelopCommand
  | PrintDevEnvCommand
  | TrustCommand
  | DerivationShowCommand
  | PushCommand
  | StoreAddCommand
  | StoreAddFixedCommand
  | StoreDeleteCommand
  | StoreGcCommand
  | StoreOptimiseCommand
  | ProfileAddCommand
  | ProfileRemoveCommand
  | ProfileListCommand
  | ProfileHistoryCommand
  | ProfileRollbackCommand
  | ProfileWipeHistoryCommand
  | KeyGenerateSecretCommand
  | KeyConvertSecretToPublicCommand
  | DaemonCommand
  | DaemonInstallCommand
  | DaemonUninstallCommand
  | DaemonGrantDevicesCommand
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | What the reference says about a command, or about the global form.
data CommandEntry = CommandEntry
  { -- | The ways to invoke it, each with what it does in a line.
    commandForms :: !(NonEmpty Form),
    -- | What it does, in a paragraph.
    commandDescription :: !Text,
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
  DevelopCommand -> ["develop"]
  PrintDevEnvCommand -> ["print-dev-env"]
  TrustCommand -> ["trust"]
  DerivationShowCommand -> ["derivation", "show"]
  PushCommand -> ["push"]
  StoreAddCommand -> ["store", "add"]
  StoreAddFixedCommand -> ["store", "add-fixed"]
  StoreDeleteCommand -> ["store", "delete"]
  StoreGcCommand -> ["store", "gc"]
  StoreOptimiseCommand -> ["store", "optimise"]
  ProfileAddCommand -> ["profile", "add"]
  ProfileRemoveCommand -> ["profile", "remove"]
  ProfileListCommand -> ["profile", "list"]
  ProfileHistoryCommand -> ["profile", "history"]
  ProfileRollbackCommand -> ["profile", "rollback"]
  ProfileWipeHistoryCommand -> ["profile", "wipe-history"]
  KeyGenerateSecretCommand -> ["key", "generate-secret"]
  KeyConvertSecretToPublicCommand -> ["key", "convert-secret-to-public"]
  DaemonCommand -> ["daemon"]
  DaemonInstallCommand -> ["daemon", "install"]
  DaemonUninstallCommand -> ["daemon", "uninstall"]
  DaemonGrantDevicesCommand -> ["daemon", "grant-devices"]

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
        "nova-nix evaluates Nix expressions, writes the derivations they hold to the store, builds derivations, starts shells with a derivation's build environment, reports what a derivation's closure relies on, prints derivations as JSON, pushes store paths to a binary cache, keeps profiles of packages, maintains its store and serves it to other users' Nix clients, one command per invocation, and reads its settings from `nix.conf` as upstream Nix does. Each command takes the flags listed with it, after the command's name. A command exits with status 0 when it succeeds, and with status 1 when it fails, after saying why on stderr, but a build that fails in the store the command opens makes it exit as upstream's does: 100 when the builder of a derivation that is not fixed-output fails, 102 when a fixed output is not the one its derivation fixes or references a store path, and 104 when `build --check` finds an output that differs; through a daemon each of those is 1, but for the status a daemon older than protocol 1.26 sends (see `build`). `develop`, once its shell has started, exits with the shell's.",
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
          "Works out from the files of the project in `PATH`, or in the working directory, how to build it, and writes its `default.nix`, which pins the package set nova-pkgs at the commit its `nova-pkgs-unstable` branch is at and calls the set's builder for the project's language. The network is needed for the pin, and nothing is added to the store. The one language is Rust: a folder with a `Cargo.toml` and a `Cargo.lock`, built by `rustPlatform.buildRustPackage`, which reads the lock at each build. No file is written for a folder of no language it knows, or for a project the build would fail on: one with no `Cargo.lock`, a crate from a registry other than crates.io, a crates.io crate with no checksum, a build that makes no program, a crate by a path outside the folder, or a workspace member's folder, whose workspace is where to run it. A `default.nix` that is there is kept unless `--force` is given. The package set builds for Windows only, so the file written on another system builds on Windows.",
        commandExamples =
          Example "Write the `default.nix` of the project in the working directory." ("init" :| []) []
            :| [Example "Replace the `default.nix` of a project in another folder." ("init" :| ["--force", "./my-program"]) []]
      }
  EvalCommand ->
    CommandEntry
      { commandForms =
          Form "PATH" "Evaluate a .nix file, or a directory's default.nix, print result"
            :| [ Form "'<NAME>'" "Evaluate the file the search path finds for NAME",
                 Form "-" "Evaluate the expression read from standard input",
                 Form "--expr 'EXPR'" "Evaluate an inline expression",
                 Form "" "Evaluate ./default.nix, as nix-instantiate does given no file"
               ],
        commandDescription =
          "Evaluates the expression in " <> targetSource <> ", and prints its value as `nix-instantiate --eval` prints it. With an argument from `--arg` or `--argstr`, the value is called first, as `nix-instantiate --eval` calls it: " <> callRule <> " Without one it is not called, and a function prints as `<LAMBDA>`; with `--aterm` it is called either way, as `nix-instantiate` calls it before it writes a derivation. A part of the value the evaluation never needed prints as `<CODE>`; with `--strict` the whole value is evaluated first. With `--raw` it prints the value coerced to a string, as string interpolation coerces one, with no quotes and no newline after it, and evaluates only what the coercion needs. With `--json` it prints the value as JSON, as `builtins.toJSON` writes it, then a newline, and with `--xml` the XML document `builtins.toXML` writes, in which each attribute and function has its `line` and `column`, and its file as `path` where it is in one, unless `--no-location` is given. Without `--strict` these two write the value as evaluation left it, evaluating only what they must look at to write a set: `--json` the `__toString` and `outPath` of a set that has one, and `--xml` the `type` of each set. A part nothing has evaluated, `--json` refuses with `cannot convert a thunk to JSON`, naming a function application or a black hole as such, and `--xml` writes it as `<unevaluated />`; with `--strict` each part is evaluated as it is written. If evaluating a part fails, `--xml` has written the document up to it, with its open elements closed, before the error. The last of `--aterm`, `--raw`, `--xml` and `--json` given decides the output. A relative path resolves against the file's directory, or for `-`, `--expr` and an `--arg` expression against the working directory. A `<name>` path, and a `<NAME>` argument, is looked up in the entries `-I` adds, then those of `nix-path`, then, unless `restrict-eval` is on, the default entries, then the `<nix/*>` expressions nova-nix ships with. The default entries are those the `nix-path` setting describes. An evaluation that writes to the store, as the fetchers do, a `builtins.path` or `builtins.filterSource` copy of a store path with references that a string with context names does, and, with `--read-write-mode`, `builtins.toFile` and `builtins.path` do, stops with an error at its first write to a store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, when the store is opened directly; one that writes nothing is not refused, and a store reached through a daemon is not. Such a store's references are in upstream's database, which nova-nix does not read, so there a copy of a store path whose references only that database records is named without them, at the path a copy with none has, and a copy whose path holds a tree that serialises to the copy's NAR already is answered without a write. With `NOVA_NIX_C_STATS` set to a file, an evaluation that succeeds writes to it a census of the memory its C data layer holds: the objects and bytes of each kind allocated, those its result, the root environment, the import cache and the search path still reach, and what finding them cost. With `NOVA_NIX_REGION_STATS` set to a file, it writes a census of regions: at the end of each force of a thunk, the bytes the force allocated and the bytes of them still reachable, and the most bytes collectors freeing at those points would have held.",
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
            :| [ Form "'<NAME>'" "Write the derivations in the file the search path finds for NAME to the store and print their paths",
                 Form "-" "Write the derivations the expression read from standard input holds to the store and print their paths",
                 Form "--expr 'EXPR'" "Write the derivations an inline expression holds to the store and print their paths",
                 Form "" "Write the derivations in ./default.nix to the store and print their paths, as nix-instantiate does given no file"
               ],
        commandDescription =
          "Evaluates " <> targetSource <> ", selects the attribute `-A` names when it is given, finds the derivations it holds, writes each one's `.drv` to the store with every derivation and source its evaluation recorded, and prints the paths, one line for each derivation found, in the order found, as `nix-instantiate` does. Nothing is built, but for what evaluation itself needs built, as `import` of a derivation's output does; the flags that set how a build runs apply to that. " <> foundCalls <> " " <> foundRefusal <> " A line is the `.drv` path, followed by `!NAME` when the output the derivation's `outputName` names is not `out`, as in `/nix/store/HASH-hello.drv!dev`; a derivation with no `outputName` fails the command with `derivation 'PATH' lacks an 'outputName' attribute`. With `--add-root` each derivation is linked from `PATH`, or `PATH-2`, `PATH-3` and so on for the second and later ones printed, a derivation printed twice counting twice, and the link's path, made absolute against the working directory, is printed in place of the `.drv`'s, with the same `!NAME` after it; each link is a root the garbage collector keeps, it replaces a link already there that points into the store, and anything else there, or a `PATH` inside the store, fails the command. Without `--add-root` nothing keeps the `.drv` files from the garbage collector, and the command says so once on stderr, when it prints a line, with `warning: you did not specify '--add-root'; the result might be removed by the garbage collector`. A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before anything is evaluated, when the store is opened directly. Through a daemon (see `--store`) the derivations are added through the daemon, which also records each link, made by this command, as a root; `--exec-wrapper` is refused there.",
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
            :| [ Form "'<NAME>'" "Build a derivation from the file the search path finds for NAME",
                 Form "-" "Build a derivation from the expression read from standard input",
                 Form "--expr 'EXPR'" "Build a derivation from an inline expression",
                 Form "" "Build a derivation from the working directory's default.nix, as nix-build builds . given no target"
               ],
        commandDescription =
          "Evaluates " <> targetSource <> ", selects the attribute `-A` names when it is given, finds the derivations it holds, realises for each the output its `outputName` names, the first of its outputs unless the expression selects another, building that derivation and every derivation it depends on as the output needs, and prints the paths, one line for each derivation found, in the order found, as `nix-build` does; a derivation's other outputs are not asked for. " <> foundCalls <> " " <> foundRefusal <> " A derivation whose outputs a substituter holds is downloaded instead of built, from the substituters `nix.conf` configures and the one `--substituter` adds, and a path is accepted only when a trusted key signed it or its content address makes it, unless `require-sigs` is off. The outputs of a derivation whose `allowSubstitutes` attribute is false are built instead, unless `always-allow-substitutes` is on, and with `substitute` off, as `--no-substitute` turns it, every derivation's are, and no cache is asked. A substituter that cannot be opened is passed over with a warning. After one that is open fails a query or a download, the next is asked, and unless `fallback` is on the build stops when the last one asked fails its query, or when no other delivers a path whose download failed. With `--check` each derivation is checked for the outputs selected of it, as `nix-build --check` checks one: each of them that is not valid is first downloaded from a substituter that holds it, the derivations it depends on are built or downloaded as ever, and then it is built again beside its outputs, never downloaded, and each output that is valid is compared with the one in the store, any other being built and compared with nothing. The rebuild changes nothing in the store and what it wrote is discarded, but an output it finds the same that is not yet ultimately trusted, as one built here is, such as one a substituter supplied, is marked so and signed with the key in each file `secret-key-files` names; the downloads and builds before it add to the store as in any build. An output that comes out different fails the command with status 104, so a path a substituter supplied can be held to a build. A builder that has run for `timeout` seconds, or written nothing to its log for `max-silent-time` seconds, is killed, and its build fails with `timed out after N seconds` and the command with status 101. With `keep-failed` on, a build that fails keeps its directory, under the store's `.nova-nix/builds`, until the derivation is next built, and names the directory its builder worked in on stderr, unless its builder is a builtin; and a check that finds an output different keeps that output's rebuild beside it as `PATH.check`, which nothing registers and the garbage collector removes, and names it in its error. Each output is linked from `./result`, or from the path `--out-link` gives, with `-2`, `-3` and so on appended for the second and later derivations found, and `-NAME` for an output `NAME` other than `out`, as `nix-build` links them, and each link is a root the garbage collector keeps; it replaces a link already there that points into the store, and anything else there fails the command. With `--no-out-link` nothing is linked. Where `sandbox` is on, as it is by default on Linux and in the Windows service, a builder runs in a sandbox. On Linux and macOS it sees its inputs, the paths `sandbox-paths` names and its build directory, which on Linux it sees at `sandbox-build-dir`; on Windows it runs in a less privileged AppContainer of its own, which can read every path in the store. Unless its derivation is fixed-output it reaches no network, which on Linux leaves it a loopback of its own. Where the sandbox cannot be made, `sandbox-fallback` says whether the build runs without it. A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before anything is evaluated, when the store is opened directly. Through a daemon (see `--store`) the daemon builds the derivation and substitutes its outputs, and a build it fails, an output `--check` finds different included, fails the command with status 1 in place of 100, 101, 102 or 104, as upstream's client reports its daemon's failure, unless the daemon speaks a protocol older than 1.26, which sends the status it exits with; `--exec-wrapper` is refused there.",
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
                   "Build a derivation written inline, on Linux or macOS."
                   ("build" :| ["--expr", "derivation { name = \"greeting\"; system = builtins.currentSystem; builder = \"/bin/sh\"; args = [ \"-c\" \"echo hello > $out\" ]; }"])
                   [],
                 Example
                   "Check GNU Hello on Windows: Hello and what it is built from are downloaded where the public cache holds them and built where it does not, then Hello is built again, and the command fails if its output comes out different."
                   ("build" :| [".", "-A", "hello", "--check"])
                   []
               ]
      }
  DevelopCommand ->
    CommandEntry
      { commandForms =
          Form "PATH" "Start a shell with the build environment of a derivation in a .nix file, or a directory's default.nix"
            :| [ Form "'<NAME>'" "Start a shell with the build environment of a derivation in the file the search path finds for NAME",
                 Form "-" "Start a shell with the build environment of a derivation the expression read from standard input gives",
                 Form "--expr 'EXPR'" "Start a shell with the build environment of an inline derivation"
               ],
        commandDescription =
          "Evaluates " <> targetSource <> ", selects the attribute `-A` names when it is given, and starts a shell with the environment the builder of the derivation that results has once its stdenv's setup has run, as `nix develop` does. " <> foundCalls <> " " <> singleDerivationRule <> " " <> captureRule <> " The shell sets each variable and function again, but for those that belong to the shell running it, such as `HOME`, `TERM` and the temporary directories, with each output's path replaced by `outputs/NAME` under the working directory. It then puts the caller's `PATH` and `XDG_DATA_DIRS` after the captured ones, points `NIX_BUILD_TOP` and the temporary-directory variables at a fresh directory, and runs `shellHook`. It is started with a temporary directory of its own, which holds `.attrs.sh` and `.attrs.json` under structured attributes and nothing otherwise, and which outlives the shell on Linux and macOS and is removed after it on Windows. An interactive shell reads `~/.bashrc` first and takes its prompt from the `bash-prompt` settings. With `--command` the command runs in place of an interactive shell, and with `--phase`, or a flag naming a phase, the phase runs through the setup's `runPhase`, or through `runHook` where it has none. The shell is `bash` found on the `PATH` of the environment it starts with, `/bin/bash` on macOS unless that `PATH` names another, and on Windows the derivation's builder, with `SHELL` set to the program started and `NIX_GCROOT` to the copy's output, which the garbage collector does not yet keep while the shell runs. That environment is the caller's, changed by `--ignore-env`, `--keep-env-var`, `--unset-env-var` and `--set-env-var`, which on Windows name a variable whatever the case of its ASCII letters. nova-nix replaces itself with the shell on Linux and macOS, and on Windows starts it as a child, in the console's code page as nova-nix found it, while nova-nix ignores Ctrl+C and Ctrl+Break, so the command exits with the shell's status. On Windows the builder is started as it is, so a derivation for a system this machine does not run itself has no shell. " <> developRefusals,
        commandExamples =
          Example
            "Start a shell with GNU Hello's build environment, from a nixpkgs checkout in the working directory."
            ("develop" :| ["-I", "nixpkgs=./nixpkgs", "<nixpkgs>", "-A", "hello"])
            []
            :| [ Example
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
            :| [ Form "'<NAME>'" "Print the build environment of a derivation in the file the search path finds for NAME",
                 Form "-" "Print the build environment of a derivation the expression read from standard input gives",
                 Form "--expr 'EXPR'" "Print the build environment of an inline derivation"
               ],
        commandDescription =
          "Evaluates " <> targetSource <> ", selects the attribute `-A` names when it is given, and prints the script that `develop`'s shell runs to set the build environment of the derivation that results, which a running `bash` can source, as `nix print-dev-env` does. " <> foundCalls <> " " <> singleDerivationRule <> " " <> captureRule <> " Under structured attributes the script names `.attrs.sh` and `.attrs.json` in a temporary directory, which is removed when the command exits, as upstream's is. With `--json` it prints the captured environment instead, as one JSON document of the variables, the functions and, under structured attributes, the two files the builder read, laid out over several lines when stdout is a terminal and on one otherwise, unless `--pretty` or `--no-pretty` says which. " <> developRefusals,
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
            :| [ Form "'<NAME>'" "Report what the closure of a derivation in the file the search path finds for NAME relies on",
                 Form "-" "Report what the closure of a derivation the expression read from standard input gives relies on",
                 Form "--expr 'EXPR'" "Report what an inline derivation's closure relies on",
                 Form "" "Report what the closure of a derivation in the working directory's default.nix relies on"
               ],
        commandDescription =
          "Evaluates " <> targetSource <> ", selects the attribute `-A` names when it is given, and reports what the closure of the derivations it holds relies on, together when it holds several. " <> foundCalls <> " " <> foundRefusal <> " Most of a closure ends in fixed-output derivations, and the rest in builders and input sources it does not build; a fixed-output derivation's output is held to the hash their recipe states when a builtin fetches them or the closure builds them; one downloaded from a substituter is held to the content address its narinfo states, and to the narinfo's NarHash alone when it states none, as upstream holds one. First come those a build runs as builders, where a derivation's builder is inside one's output, or inside the tree a builtin such as `builtin:unpack` makes from it and any others; then those whose files hold prebuilt code, each with the files found; then those not fully read, each with what was not. Each says whether a builtin fetched it or the closure built it, and names any other with the same hash; a file of prebuilt code whose bytes are those of an input a build runs as a builder, such as a copy of a seed in a source archive, is named as that input. Then come how many hold no prebuilt code, the builders the closure does not contain, such as a program on the host, the builders in its input sources, the builtins nova-nix runs itself, and how many input sources its derivations take, store paths none of them builds. A fixed-output derivation whose builder is a builtin and which has no inputs is fetched first, or downloaded from a substituter, so that its bytes can be read; any other is only downloaded, with the paths it references, from a substituter that holds it, since making it would run its builder, and is read only when one does or the store already holds it. A fetch that fails stops the command, and so does a failed download of one that no builtin fetches. The scan finds prebuilt code by its header: a PE image, an ELF or Mach-O file, a COFF object, or an ar archive, whose members it does not read. It looks in a fetched file, in each file of a fetched tree, and in each file of a tar archive, plain or compressed with gzip, bzip2, xz or zstd, that one of those is; it does not open an archive inside another, and it reports a file in another archive format it knows, such as zip, as not read. It reports what the closure relies on, not whether any of it is safe. With `--json` it prints the same report as one JSON document, laid out over several lines when stdout is a terminal and on one otherwise, unless `--pretty` or `--no-pretty` says which: its `version`; `fixedOutputInputs`, keyed by output path, each with its `drvPath`, its `class`, `fetchedBy` or `builtBy`, `sameHash`, the builders inside it or its tree with their counts, `inStore`, and the `prebuiltCode` its scan found, each with its `kind`, `file`, `member`, `sha256` and the run-as-builder inputs it is the bytes of, and the files it did not read; `buildersOutsideClosure`, `buildersInInputSources` and `builtinBuilders`, each builder with how many derivations it builds; and `inputSources`, the paths themselves. When the store is opened directly, in a store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, a closure with a fixed-output input is refused before any is fetched or read, and an evaluation that writes to the store stops at its first write, as `eval`'s does; a closure with no fixed-output input is reported there as anywhere. Through a daemon (see `--store`) the daemon fetches and substitutes the inputs, and what it holds is read from the store's directory; the daemon does not say whether a download failed or no substituter offered the path, so there a failed download of one that no builtin fetches leaves it unread instead of stopping the command.",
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
            :| [ Form "'<NAME>'" "Print a derivation in the file the search path finds for NAME as JSON",
                 Form "-" "Print a derivation the expression read from standard input gives as JSON",
                 Form "--expr 'EXPR'" "Print an inline derivation as JSON"
               ],
        commandDescription =
          "Evaluates " <> targetSource <> ", selects the attribute `-A` names when it is given, and prints each derivation it holds as JSON, as `nix derivation show` does. " <> foundCalls <> " A value that is not a derivation, a set, a list, a path or a string, such as an integer, is refused with `expression does not evaluate to a derivation (or a set or list of those)`. " <> pathTargets <> " A derivation shown for a store path that is not a derivation's is the one that made it: the first, in path order, of the valid derivations the store knows with an output at the path, whether the path is itself valid or not, and a path with none is refused with `'PATH' does not have a known deriver`, PATH being the store path (`'ATTR' does not have a known deriver` for one the target evaluated to, ATTR being the `-A` path, empty without one). A PATH that is a store path, or a link to one, is not evaluated: when it ends in `.drv` the store must hold it as valid, and the derivation is read from the store, and any other store path stands for its deriver. Evaluation is read-write, as upstream's is: `builtins.storePath` and `builtins.appendContext` make the store path they name valid, substituting it, and fail the command for one no cache has; what an import from derivation needs is built or substituted; and once evaluation succeeds, before the deriver of a store path the target names is looked up and before anything is printed, what it made is added to the store: each derivation's `.drv`, with every derivation and source it refers to, among them the files `builtins.toFile` writes and the copies of the paths it coerced, so a failure after evaluation leaves them all valid, as upstream's does; a failed evaluation adds only what it added before it failed: what an import from derivation needed, and through a daemon each tree as it was made. A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before a target is evaluated, when the store is opened directly; a PATH that is a store path is read there as anywhere. Through a daemon (see `--store`) what evaluation made is added through the daemon, which answers which derivations it knows. In a store directory that upstream Nix's database also manages, nova-nix does not read the store's records, so it cannot say which derivation made a path that is not a derivation's, and refuses it as such; `--store daemon` asks upstream's daemon. It prints one document, which holds `version`, the format's, 4, and under `derivations` each derivation by its base name, `HASH-NAME.drv`, with upstream's JSON for it: its `name`, `version`, `outputs`, `inputs`, `system`, `builder`, `args` and `env`, and under structured attributes its `structuredAttrs`, which `env` then leaves out. An output is its `path` when it is input-addressed, and when it is fixed its `method`, `flat` or `nar`, and its `hash`, in SRI. `inputs` holds the `srcs`, each a base name, and under `drvs` each input derivation by its base name with the `outputs` taken from it and its `dynamicOutputs`, which are none. Every object's members are in name order. With `--recursive`, or `-r`, it prints every derivation in the derivation's closure too, as upstream does: those reached through input derivations and through the references of input sources, which for a source this evaluation wrote are the paths its text names, and for any other, such as one `builtins.storePath` names, the store's. A derivation evaluation did not compute is read from the store, and one in neither fails the command. The JSON is laid out over several lines when stdout is a terminal and on one otherwise, unless `--pretty` or `--no-pretty` says which, the later of them winning; the command takes no `--json`, as upstream's takes none. A string of the derivation that is not UTF-8, which JSON cannot hold, fails the command with the message nlohmann gives, as it fails upstream's. A `.drv` with an output addressed by its content with no fixed hash, an impure one, or one hashed as text or by Git is refused for the experimental feature each needs, as upstream refuses it with the feature off. A `.drv` with an output whose path is not yet known is refused too, where upstream reads it.",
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
  PushCommand ->
    CommandEntry
      { commandForms =
          Form "--cache URL PATH..." "Push store paths (and their closures) to a binary cache"
            :| [Form "--cache URL --all" "Push every valid path except derivations, and their closures"],
        commandDescription =
          "Copies the closure of each `PATH`, or with `--all` every valid path except derivations, to the binary cache at `URL`. A `PATH` is a store path, in full or as its base name; a derivation is refused, since a binary cache serves outputs. Paths the cache already holds are skipped, and every NAR is in place before any narinfo announces it. A narinfo carries the signatures the store holds of its path, and the path's content address, as the narinfo upstream's `nix copy` writes does; a signature whose key name is not UTF-8 is left out, with a warning, where upstream writes the name's bytes. An `http://` or `https://` `URL` is a nova-cache server, which adds its own signature to what it receives, and a narinfo is read back to check that the server signed it. A `file://` `URL` names a directory, which gets the layout upstream's `nix copy --to file://` writes, so that any web server can serve it and a substituter can read it through the same `URL`: `nix-cache-info`, a narinfo for each path, signed with the secret key in `--secret-key-file`, and the NARs under `nar/`. The key file is one `key generate-secret` writes, or upstream's `nix key generate-secret` or `nix-store --generate-binary-cache-key`, and a substituter of the cache trusts the public key `key convert-secret-to-public` prints for it. It prints how many paths it pushed and how many the cache already held. Through a daemon (see `--store`) each path's references, NAR hash, deriver, signatures and content address are the daemon's, and its files are read from the store's directory, as upstream's client of a daemon on the same machine reads them.",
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
            <> " A directory or a symlink is refused under `--mode flat` and `--mode text`, as `'PATH' is not a regular file` and `file 'PATH' is a symlink`, where upstream hashes the files below a directory before its store refuses the add. `--mode git` is refused once `PATH` is read, where upstream makes the store path: with an algorithm other than `sha1` and `sha256` in upstream's words, and otherwise for the experimental feature it needs, which nova-nix does not implement. Each flag's value is read as the flag is, as upstream reads it, so the first value that is not valid is refused before anything after it is read.",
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
            <> " Without `--recursive` a directory or a symlink is refused, as `'PATH' is not a regular file` and `file 'PATH' is a symlink`, where upstream hashes the files below a directory before its store refuses the add.",
        commandExamples =
          Example "Add an installer that a `requireFile` derivation names by its SHA-256 hash, so that the derivation builds." ("store" :| ["add-fixed", "sha256", "./installer.exe"]) []
            :| [Example "Add a directory as the output of a fixed-output derivation that hashes its NAR with SHA-256." ("store" :| ["add-fixed", "--recursive", "sha256", "./src"]) []]
      }
  StoreDeleteCommand ->
    CommandEntry
      { commandForms = Form "PATH..." "Remove store paths, refused while a root or a path not named keeps them" :| [],
        commandDescription =
          "Deletes each `PATH`'s registration and its tree on disk, as `nix-store --delete` does: the `PATH`s as a set, in the order of their names whatever order they are given in, one given twice once, each with the `PATH`s that reference it, those first. Once it has deleted them all it removes each file of the store's `.links` directory that no path uses any more, as `nix-store --delete` does, and says so on stderr with `deleting unused links...` and `note: hard linking is currently saving SIZE`. It ends by printing how many paths it deleted and the space it freed, as `nix-store --delete` does, also when a refusal, a failure or an interrupt stops it partway, counting the paths it deleted before; a store it refuses before it starts deleting, as below, prints no such line. A `PATH` is a store path, in full or as its base name, and an entry with only a registration or only a tree is deleted too, and so is a store path with neither, freeing nothing, as upstream deletes one; a name that is no store path's is deleted only where the store holds an entry of that name, and is otherwise refused before anything is deleted, as upstream refuses a `PATH` that is no store path. Of the `PATH`s that name no store entry, by their text or because the store holds nothing of them, the first in the order given is the one refused. A path a root keeps, or that a path not named references, is refused with upstream's `Cannot delete path 'PATH' since it is still alive.`, followed for a path a root keeps by `nova-nix store gc --print-roots`, the way to find the root, and for one a path not named references by that path; paths that would be deleted together and reference one another in a cycle are refused in upstream's words, `cycle detected in the references of 'PATH' from 'PATH'`, before any of them is deleted. A refusal ends the command there. A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused, and so is a delete opened directly where a daemon serves the store, which says to delete with `--store daemon`. Through a daemon (see `--store`) the paths go to the daemon in one request, as upstream's `nix store delete` sends them, and the daemon deletes and refuses them as the command does without one; it prints how many paths the daemon deleted and the space it freed, as the daemon answers them, which is none when the daemon refuses a path, the paths it deleted before the refusal included, as upstream's client counts them, and refuses, before asking, a `PATH` that is not a store path, which the daemon cannot name. The daemon's refusal is upstream's, which names upstream's `nix-store --query --roots` and `--query --referrers`, as its client may be upstream's.",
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
          "Deletes every store path no root keeps, directly or through the paths that reference it, and prints how many it deleted and the space it freed, as `nix-store --gc` does. The roots are the links `build` made to its outputs and each generation of a profile, while they stay, and the links and files under the store's `.nova-nix/gcroots` directory; a path a running program has open is not a root, and a rooted output does not keep the `.drv` that built it. It then removes each file of the store's `.links` directory that no path uses any more, which `store optimise` links the store's identical files to, and says what the links save, with `deleting unused links...` and `note: hard linking is currently saving SIZE` on stderr, as `nix-store --gc` does; the space it freed counts a file a path shares with that directory alone and not one another path shares too. A collection in a store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused. With `--print-roots` it lists the roots and deletes nothing, in such a store as in any other. Through a daemon (see `--store`) the daemon collects or lists, as it does for upstream's `nix store gc`, keeping the temporary roots of every connection to it, and the command prints how many paths it deleted and the space it freed, or the roots, with the daemon's temporary roots among them. The daemon holds new writes to the store while a collection runs. Where a daemon serves the store, a collection opened directly is refused, and says to collect with `--store daemon`.",
        commandExamples =
          Example "Delete everything no root keeps." ("store" :| ["gc"]) []
            :| [Example "List the roots, each as the link that names it and the path it keeps." ("store" :| ["gc", "--print-roots"]) []]
      }
  StoreOptimiseCommand ->
    CommandEntry
      { commandForms = Form "" "Replace identical files in the store by hard links to one copy" :| [],
        commandDescription =
          "Replaces each file of a valid store path that holds the same bytes as another, and is executable or not alike, by a hard link to one copy of it, as `nix-store --optimise` and `nix store optimise` do, and says on stderr how much space that freed and how many files it linked, as `1.0 KiB freed by hard-linking 2 files`. The copy has a name in the store's `.links` directory, the hash of its NAR, and a collection removes each one there that no store path uses any more, as upstream's does, and says what the links save; a file another path shares is not counted as freed when its path is deleted. On Linux a symlink is linked too. A file its owner may write is passed over with a warning, as is, on macOS, everything inside an application bundle's `Contents`, and on Windows a file another process holds open, such as a program that is running, which a later optimisation links. With `auto-optimise-store` on, each path a build, a substitution or an add puts in the store is optimised as it is added. `store optimize` is the same command. A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before anything is read, since none of the paths upstream registers would be optimised; upstream's `nix-store --optimise` optimises them. Through a daemon (see `--store`) the daemon optimises its store, as it does for upstream's `nix store optimise`, and the command prints what it says.",
        commandExamples =
          Example "Replace the store's identical files by hard links." ("store" :| ["optimise"]) []
            :| []
      }
  ProfileAddCommand ->
    CommandEntry
      { commandForms =
          Form "PATH" "Add a derivation from a .nix file, or the store path a path leads to, to a profile"
            :| [ Form "'<NAME>'" "Add a derivation from the file the search path finds for NAME to a profile",
                 Form "-" "Add a derivation from the expression read from standard input to a profile",
                 Form "--expr 'EXPR'" "Add a derivation from an inline expression to a profile"
               ],
        commandDescription =
          "Adds a package to a profile and switches the profile to a new generation that holds it, as `nix profile add` does. A `PATH` that is in the store, or a link that leads into it, as the `./result` a build links does, adds the store path it is in, which must be valid. Any other `PATH`, a `<NAME>`, `-` or `--expr` is evaluated and read as upstream's installables read it, and all that it names is one package. "
            <> pathTargets
            <> " A path or a string that names a store path adds it, which must be valid, and one that names an output of a derivation builds that output. Any other value is searched for derivations as `build` searches, and each is built for the outputs it installs, those of a derivation found more than once together: the one the value selects when its `outputSpecified` is true, else those its `meta.outputsToInstall` names, else every output. A value that holds no derivation adds nothing. A value that is not a derivation, a set, a list, a path or a string, such as an integer, is refused with `expression does not evaluate to a derivation (or a set or list of those)`. "
            <> foundCalls
            <> " The package is named after the names of its paths without their versions, with `-1`, `-2` and on appended to a name the profile already holds, and has the priority `--priority` gives, 5 unless it gives another. Where two packages hold a file at one path, the profile links the one with the lower number, and two with one number fail the command, which names both files and the commands that would resolve it. "
            <> profileRules
            <> " A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused before anything is evaluated, when the store is opened directly.",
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
            <> " A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused, when the store is opened directly.",
        commandExamples =
          Example "Take GNU Hello off the default profile." ("profile" :| ["remove", "hello"]) []
            :| [Example "Take every package off a profile other than the default." ("profile" :| ["remove", "--all", "--profile", "./my-profile"]) []]
      }
  ProfileListCommand ->
    CommandEntry
      { commandForms =
          Form "" "Print the packages in a profile"
            :| [Form "--json" "Print a profile's manifest as JSON"],
        commandDescription =
          "Prints each package in a profile, as `nix profile list` does: its name, in bold when stdout takes colour, and its store paths, with a blank line between packages, and for a package a flake added its flake attribute and its original and locked flake references. "
            <> stylingRule
            <> " With `--json` it prints the profile's `manifest.json` instead, indented when stdout is a terminal unless `--pretty` or `--no-pretty` says otherwise, the later of them winning. A profile with no manifest holds no packages. The default profile and its link are made when they are missing, and a profile whose current generation is outside the store is refused, as for every profile command.",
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
            <> " A generation whose store path is gone holds no packages. A generation was made when its link was. The default profile and its link are made when they are missing, and a profile whose current generation is outside the store is refused, as for every profile command.",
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
            <> generationRules,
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
            <> generationRules,
        commandExamples =
          Example "Delete every generation of the default profile but the current one." ("profile" :| ["wipe-history"]) []
            :| [ Example "Delete the generations made more than 30 days ago, keeping the newest of them." ("profile" :| ["wipe-history", "--older-than", "30d"]) [],
                 Example "Say which generations would be deleted, and delete none." ("profile" :| ["wipe-history", "--dry-run"]) []
               ]
      }
  KeyGenerateSecretCommand ->
    CommandEntry
      { commandForms = Form "--key-name NAME" "Print a new secret key for signing store paths" :| [],
        commandDescription =
          "Generates an Ed25519 secret key named `NAME` and prints it on stdout with no line feed after it, as `nix key generate-secret` does: `NAME`, a colon, and the base64 of the key's 64 bytes, the seed it was made from and then that seed's public key. `push --secret-key-file` signs a `file://` cache with such a key, and `key convert-secret-to-public` prints the public key a substituter of the cache trusts. Any `NAME` is taken; the cache's host and the key's number, as in `cache.example.org-1`, is the convention, and a substituter finds the key that checks a signature by the name the signature carries.",
        commandExamples =
          Example "Print a new secret key for a cache at cache.example.org." ("key" :| ["generate-secret", "--key-name", "cache.example.org-1"]) [] :| []
      }
  KeyConvertSecretToPublicCommand ->
    CommandEntry
      { commandForms = Form "" "Print the public key of the secret key read from stdin" :| [],
        commandDescription =
          "Reads a secret key from stdin, all of it as it is, and prints its public key with no line feed after it, as `nix key convert-secret-to-public` does: the key's name, a colon, and the base64 of the key's last 32 bytes. The base64 is read as upstream reads it, up to its first `=` and skipping line feeds, so what follows the padding of a 64-byte key, such as a line feed, is not read; any other character outside base64 before it, a carriage return or a space among them, a key with no name or no bytes, and a key that is not 64 bytes are refused in upstream's words.",
        commandExamples =
          Example "Print the public key of a secret key piped to stdin." ("key" :| ["convert-secret-to-public"]) [] :| []
      }
  DaemonCommand ->
    CommandEntry
      { commandForms = Form "" "Serve the store to other users' Nix clients over a Unix socket, or a named pipe on Windows, until stopped" :| [],
        commandDescription =
          "Serves the store, as `nix daemon` does, to clients that speak upstream Nix's worker protocol, such as upstream's `nix` given `--store daemon`, on a Unix socket at `$NIX_DAEMON_SOCKET_PATH`, else `daemon-socket/socket` in `$NIX_STATE_DIR`, else `/nix/var/nix/daemon-socket/socket`, or where `--socket-path` puts it. The socket is writable by every user, so the directory it is in decides who reaches it. On Windows it listens on the named pipe `\\\\.\\pipe\\nova-nix-daemon`, or the `\\\\.\\pipe\\NAME` that `$NIX_DAEMON_SOCKET_PATH` or `--socket-path` names, and refuses to start where another process has the pipe; the pipe refuses clients on other machines and lets Users read and write but not create an instance of it. A client is trusted when `trusted-users` names it, may connect when it is trusted or `allowed-users` names it, and may not when its group is `build-users-group`; each names users, groups as `@GROUP`, or everyone as `*`. On Windows a client is its account, which the daemon reads from the client's token as the client connects, before it has sent anything: an entry names an account of this machine as `NAME`, any other as `DOMAIN\\NAME`, `NAME@DOMAIN`, `BUILTIN\\Administrators` or `NT AUTHORITY\\SYSTEM`, or any account by its SID, which an account whose name holds a space needs, and a group the token grants by after `@`. A client is refused for `build-users-group` by the groups Windows holds for its account, whatever its token shows, and a Windows daemon takes `build-users-group` from its own configuration alone, ignoring a client's with a warning. Paths go to clients under `/nix/store`, wherever the store's files are. A client the daemon does not trust may not repair, has its settings limited as upstream's daemon limits them, and is shown roots without what holds them. On Windows a daemon that holds the privileges that start a process as another account, as the service `daemon install` registers does, builds each program as a build slot, and a builtin runs in the daemon's own process as the daemon's account, which holds the privileges that start a process as another account, for every client it serves. Where such a service's own configuration sets `build-users-group` to nothing it runs no program for any client, one it trusts included, since a builder of the service's own account could take from its token a privilege that starts a process as any account: the refusal says the service builds only as build accounts and names the setting, where upstream's daemon, run as root, builds as root. A service whose token lacks one of the two privileges, as the service an earlier release installed does, refuses a build that would run a program, for a client it trusts too, in words that name `nova-nix daemon install` and the privileges its token holds besides SeChangeNotifyPrivilege, unless its token holds nothing but SeChangeNotifyPrivilege and its own configuration sets the group to nothing, where it runs the program as its own account; one whose token holds any privilege besides SeChangeNotifyPrivilege refuses whatever its own configuration says, since a builder of its own account could use it. Each runs every builtin for a client it trusts, `builtin:unpack` and `builtin:fetchzip` included. A client the daemon does not trust has no builtin run that decodes data it supplies, which are `builtin:unpack`, `builtin:fetchzip` and `builtin:fetchurl` with `unpack`, and no program run for it where the daemon builds as its own account; a Windows service that builds as build accounts runs its programs as one, as it does a trusted client's: a build, a check or a build with results of a derivation whose builder is refused fails with the daemon's refusal where the build would run it, once the outputs are found neither valid nor substitutable, and the connection goes on. It is still served an output that is valid or that a cache holds, a build whose builder is `builtin:fetchurl` without `unpack` or `builtin:buildenv`, queries, the paths it adds and a store path named as a path, which is substituted. The daemon is the one process that collects the store while it runs: a second daemon, and a `store gc` or `store delete` run beside it, are refused, the commands with a message that says to run them with `--store daemon`, and a daemon that cannot take the collector's lock again after a collection stops serving with an error. It serves each connection on its own. It answers queries of the store: which paths are valid, their info, referrers and derivers, a derivation's outputs, the roots, and a path's NAR, and it keeps temporary and indirect roots. It collects garbage for any client it serves, whatever its trust, but one that asks to ignore liveness, as upstream's daemon does: it lists the live or the dead paths, deletes the dead ones one at a time, stopping once it has freed more bytes than the client allows, or deletes the paths the client names, with the same limit. A collection waits for the requests that write to end, telling the client that asked, and holds new writes while it runs, where upstream's daemon collects beside them; so does a request for a path's NAR or a derivation's outputs, which holds a store file open, and a query of the database runs beside it, and may name a path the collection then deletes, as upstream's may. It does not hold them while it waits for another process that has the store open: it lets them go, says so, and asks again every five seconds, ending the wait if its client has gone. It keeps the temporary roots of every connection, among them the derivations and the outputs its builds and substitutions were asked for, which keeps their closures, and the paths its uploads made. A client asking to collect within given paths, or to delete the referrers of the paths it names, is told the daemon does not yet. It builds and substitutes the paths a client asks it to realise; it adds the derivations, sources and paths that clients of protocol 1.25 or later send, holding a path a client it does not trust copies in to the signatures of the trusted keys unless its content address makes it or `require-sigs` is off; a client asking it to add signatures is told it does not yet. It optimises the store for any client, as upstream's daemon does, and each path it adds, builds or substitutes where `auto-optimise-store` is on in its own settings or in those of a client it trusts. A command of nova-nix's own reaches the store directly, or through a daemon, nova-nix's or upstream's, as `--store` chooses: by default through the daemon when it cannot write the store and the daemon's socket is there, and failing as upstream's client does when it cannot connect, as it does when the store is first used. The daemon opens its own store directly, and reads only `--store`. A store directory that upstream Nix's database also manages, such as `/nix/store` where upstream Nix is installed, is refused. A daemon that runs as the Windows service writes an error to the Application event log, and goes on, for each of two things the service an earlier release installed lacks: SeCreateSymbolicLinkPrivilege in its token, without which it cannot store a path that holds a symbolic link, and an entry that lets Users list the root of its store (`C:\\nix` for the platform store), without which the programs of a build cannot resolve a path below it. Each message names what is missing and `nova-nix daemon install`, which gives it.",
        commandExamples =
          Example "Serve the platform store, as root, to every user's clients." ("daemon" :| []) []
            :| [Example "Serve a store under `/srv`, on a socket beside it, trusting no client." ("daemon" :| ["--store", "/srv/nix/store", "--socket-path", "/srv/nix/daemon-socket/socket", "--force-untrusted"]) []]
      }
  DaemonInstallCommand ->
    CommandEntry
      { commandForms = Form "" "Register the daemon as a Windows service that starts at boot, hand the store to it, and make the build accounts" :| [],
        commandDescription =
          "Windows only, from an elevated session, on build 17763 (Windows 10 version 1809, Windows Server 2019) or later; any other system refuses. Registers the daemon as the Windows service `nova-nix`, which runs `nova-nix daemon --store DIR` for the store `--store` names, as `daemon` resolves it, as the virtual account `NT SERVICE\\nova-nix`, which has no password and cannot be logged on to. The service starts at boot, after the other automatic services, and is started again 5 seconds after a first failure, 30 after a second and 60 after each later one, whether it crashed or stopped with an error; a failure is forgotten after a day without another. It carries its own SID in its token, which keeps SeChangeNotifyPrivilege, SeAssignPrimaryTokenPrivilege, SeIncreaseQuotaPrivilege and SeCreateSymbolicLinkPrivilege and no other privilege, and logs to the Application event log under the source `nova-nix`, which the install registers with `EventCreate.exe` as its message file, so that the event viewer shows each message as written. The service runs the executable this was run from, as the system names it with every link on the way followed, which is the path registered, so that executable, and each directory on the way to it but the drive's root, must be owned by SYSTEM, Administrators or TrustedInstaller, changeable by no other account, and readable and runnable by the service or a group its token holds (Users, Everyone, Authenticated Users or SERVICE): install nova-nix where only administrators can change it, such as under `Program Files`, and run this from there. A folder an elevated administrator makes, one under `Program Files` included, can be owned by that administrator's own account, which is refused like any owner but those three: the refusal names the owner, or the account that may change the directory and how, and a directory must be owned by SYSTEM, Administrators or TrustedInstaller. The service makes the same check of its own executable each time it starts, and stops with service-specific exit code 3, naming the refusal in the Application event log, if the check fails. The service runs every program a build starts through the sandbox helper `nova-nix-sandbox.exe`, which must be in the same directory as the executable and pass the same check, so the install is refused where the helper is missing or an account other than administrators could change it. A path with a percent sign in it is refused, since Windows expands those in a service's command line. A store that does not exist is made: whichever of its root (`C:\\nix` for the platform store), its store directory and its `.nova-nix` state directory are missing, each inside the one before, through the handle of the directory that holds it, by a call that gives it its owner, Administrators, and an access list that only the service, SYSTEM and Administrators can change, so that it never exists with the list its parent would pass down; Users can list the root, on the root itself and nothing it holds, which the programs of a build need to resolve a path below it, and can read the store directory and the state directory, and the store directory is given the layout of a service's store below. No directory above the root is made, and one that does not exist is refused, naming it; the parent of a root this makes must be a directory, not a link, on an NTFS volume. The store's path must be the volume's own, as upstream Nix requires of a store and its parent directories, which it refuses as symlinks: it begins with a drive letter, so a network, extended-length or device path is refused as given, no part of it ends in a space or a dot, which Windows drops from the end of the last part of a path and, but for a single dot, keeps in the others, and neither the drive nor any directory on the path from the drive's root down is a link. A directory of the path that exists is taken by the name its volume gives it, so a short 8.3 name is the long name it stands for, and the service is registered for the path that spells it so. A symbolic link, a junction and a volume mount point count as one, and so does a drive letter made by `subst` or `net use`; the first found is refused in upstream's words, naming it and where it leads, and nova-nix has no setting that allows one. The root of the store alone, and not the store directory itself, may be the folder an NTFS volume is mounted in, which keeps the store on another disk: the folder and the volume's root are both held to the checks above and handed over. The directories that are missing are made before anything that is there is handed over. A name that something takes after the check fails the install before anything of the store has changed, and is left as it is; the message says to inspect it and to remove it if it is not yours. The root, the store directory and the state directory are each held to the directory the check entered at its path, by its file ID, so one that another directory has replaced since is refused the same way. A failure after a directory is made says which directories were made, that they stay and belong to the service now, and that `daemon uninstall --store` hands them back. The service makes the database when it first starts. A store is handed to the service so that it is the one account that writes the store, and the other users use it through the daemon. In the access entries of the store's root, which is the directory that holds the store directory (`C:\\nix` for the platform store), or the store directory itself where it is directly in a drive's root, and of everything in it (the root holds the store directory alone, and any other entry in it is refused by name, but for System Volume Information in a mounted volume's root, which is not handed over), the account that runs this is replaced by `NT SERVICE\\nova-nix`; a node that account owns is given to Administrators, not to the service, and a node another account owns keeps its owner. A node that changes keeps its other entries, in a protected list of its own that takes nothing from its parent. A root that is not the store directory is also given the entry that lets Users list it, read and execute on the root itself, where none of its entries does. Each node of a path in the store, which the name of a store path under the store directory tells, is also given read and execute for the capability every build's container holds, as a path the service registers has it, a path of a store the service already keeps among them, so that a build in a container reads it. That capability is also given the right to list a directory, in an entry of its own that applies to the directory itself and nothing it holds (list, read attributes and synchronize), on the drive's root, on each directory above the root, on the root where it is not the store directory, or on the root of a volume mounted there, on the state directory and on its `builds` directory where that is there, since the programs of a build in a container find a path by listing the directory that holds each part of it, which a container that cannot list the directory fails. Each of them is opened without following a link, for reading and changing its access list, and the entry is added after the entries it has, where none already lets the capability list it, with no other change to the list, so an install is refused before anything changes where one cannot be opened so or is a link. A link is changed itself and never followed, and nothing above the root is changed but by that entry: each directory above it must already exist and be closed to every account but the service, SYSTEM and Administrators, which is mended by making it changeable by administrators alone, keeping Users' read and execute, and the drive's root, which is not closed by default, since any account may create a folder in it, and which this does not close, must let no account but SYSTEM, Administrators, TrustedInstaller, the service's own account `NT SERVICE\\nova-nix` and an account that is a member of Administrators delete or rename an entry of it, change its access list or its owner, or own it, which the default lists of the root of the system volume of Windows Server 2025 and of a volume just formatted there already meet. The drive's root and every directory above the root must also let Everyone, Authenticated Users or Users list it, since the programs of a build find each directory on the way to a path by listing the one above it, so that a store below a directory the build accounts cannot list would install and could build nothing: the refusal names the directory and says to give Users read and execute on it. The account that runs this must not be SYSTEM, Administrators or the service. A file with more than one name is handed over when every name is under the root, and refused naming it otherwise. A node that names the account that runs this, as its owner or in an allow entry, and has an entry that is not a plain allow entry or has no access list, a node the account that runs this cannot open to read and change its owner and access list, and a store on a volume that is not NTFS, a ReFS Dev Drive among them, or that is a file server's share, are refused. The root and the state directory must also pass the service's own check of a store as the handover leaves them, so that an install cannot leave a store the service refuses: a directory that another account can change is refused. The store directory in a root is given the owner, access list and label of a service's store below, whatever its list was, and where it was there it must let no account but those the drive's root is held to delete or rename an entry of it, delete it, or change its access list or its owner, since such an account could replace the state directory in it; one this did not make must also be owned by the account that runs this, the service, SYSTEM or Administrators, since a handover leaves what another account owns in it that account's. A store directory directly in a drive's root is the root, and any account can make a directory there, which takes the access list the drive's root passes down, so that other accounts can add entries to it and rename it away: it must pass the service's check as the handover leaves it, so a directory made there by hand is refused, and the message says to remove it, if it holds no store, for the install to make it. Everything that can be refused is found before the first node changes, and the service is registered last, so a refusal changes nothing. A service already installed for the store is stopped first and updated, so that moving or upgrading nova-nix is one more install; one installed for another store is refused, and `daemon uninstall` removes it. The build accounts are made after the store is handed over and before the service is registered, in two groups: the local group `nixbld` and the accounts `nixbld1` to `nixbldN` that builds that are not fixed-output run as, as many as `--build-accounts` says, and the local group `nixfod` and the accounts `nixfod1` to `nixfodM` that fixed-output builds run as, as many as `--fixed-output-accounts` says. Their random passwords are written to the file `build-account-passwords` in the store's `.nova-nix` directory, which only SYSTEM, Administrators and the service can open. The store directory is given the owner Administrators, a protected access list that gives the service, SYSTEM and Administrators full control, Users read and execute and each group and the capability every build's container holds the right to create files and directories in it and nothing else, that capability also the right to list it in an entry of its own, and the Low label, whatever it had before, and what it holds is not changed; a later step that fails puts them back. Each group is given the right to log on as a batch job and denied the rights to log on interactively, through the network, through Remote Desktop and as a service, and is denied creating a file or a directory in four directories that every account may create in. The machine's COM limits are left as they are: a sandboxed build runs in a less privileged AppContainer that holds no COM capability, which Windows' own limits refuse. The filters that keep the group `nixbld` off the network are added to the Windows Filtering Platform after its entries and before its accounts, in one transaction: a provider, named for the service, and a sub-layer of nova-nix's own, named `nova-nix build accounts network rule`, and, at each of the six layers where the use of a socket is authorised (a connection made, a connection or datagram accepted and a local address bound, each for IPv4 and IPv6), a persistent permit and a persistent block, each matching the account behind a socket against a descriptor. A token that holds the group, in whatever form, a deny-only group in a restricted token included, fails the permit's check and is blocked, loopback included, so that a build that is not fixed-output cannot bind, connect, accept or receive on a socket of its own, and one that is fixed-output, which runs as `nixfod`, is not blocked. Both filters name the principals that the access list of the socket driver allows, which the install reads from the driver and prints, and the block names the group as well; each object's access list lets the service read it. A filter that names other principals than the driver allows now is replaced by the install. Name resolution, which the DNS Client service answers as itself, is not stopped. The filters are the accounts' and not the service's: they hold whether the service runs or not, and the service only reads them, refusing a build that is not fixed-output where they are not whole, where the principals they name are not the driver's now, and where the machine's setting `EveryoneIncludesAnonymous`, which puts Everyone in the token of an anonymous logon, is on. An account's token carries Users and Authenticated Users, so the entries name the groups, which an account cannot shed; a directory that grants Users the right to create is not covered. A domain controller, a group or an account of those names that this did not make, a directory or a place for the password file that cannot take its part, a Base Filtering Engine that is stopped or disabled, which the filters are added through, a socket driver whose access list cannot be read, which the filters name, and an object under the rule's keys that is not what an install makes (a filter that was changed or that names another group, a provider that names another service or is disabled, a sub-layer of another weight, provider or persistence) are refused before anything changes. The service's account is then granted SeAssignPrimaryTokenPrivilege, SeIncreaseQuotaPrivilege and SeCreateSymbolicLinkPrivilege, whichever of them it lacks, by the SID the service's name gives it, as the last change to the build accounts, so that the account never holds them while a part that confines a build account is missing; the service is registered and its Event Log source added after it, and the service runs each build as one of the accounts. The first two start a process as another account. SeCreateSymbolicLinkPrivilege lets the service create a symbolic link in the store, as a path it substitutes may hold one; the service holds it disabled, and no build account's token has it. The registration names all three beside SeChangeNotifyPrivilege as required, and Windows starts a service only while its account holds each of them, so a service whose account has had one taken back does not start, with error 1297 in the event log, until `daemon install` gives them back or `daemon uninstall` removes it. Where Group Policy defines the right to create symbolic links, to replace a process level token or to adjust memory quotas for a process, each refresh of the policy replaces the local grant of that right with the policy's list, so the service does not start (error 1297) unless that list names `NT SERVICE\\nova-nix`. A failure after the accounts are made undoes them, and takes back the privileges this run granted, and says what it could not undo; where the service stays registered it is left stopped and may not start until the command is run again. The system configuration folder is `nix` in the folder Windows names ProgramData, which is `%ProgramData%\\nix`. Every Windows process finds that folder through Windows, not through the `ProgramData` environment variable, and the install is refused where Windows reports none. `NIX_CONF_DIR` moves the file the service reads, and does not move the folder this makes; the install reads it as the service will see it, from the machine's environment and the service's own `Environment` registry value, not from the process that runs the install. The folder is owned by Administrators, with a protected access list that gives SYSTEM and Administrators full control, Users read and execute, and the owner of a file made in it read and execute, which stops an administrator's processes that are not elevated from changing the owner or list of a file they own. The install never gives a `nix.conf` an owner or an access list. A folder that is already there and is kept, as below, is given the owner and list above through one handle, and has the owner and list it had put back, the owner too, if a later step fails. A folder this made is kept, empty and protected, if a later step fails, so that no other account can make it first, and the failure says so and says what could not be undone. A handle keeps the access it was granted when a node's owner and list change. Adding to a folder is checked against its current list, so what an account that could change a folder can still do through a handle it kept is change its owner or list, or delete it, and what an account that could write a file can still do is write it. What is kept must already be out of such an account's reach, so the install replaces what is not, and never repairs it. An owner must be SYSTEM, Administrators, TrustedInstaller or an account that is a member of Administrators, directly or through a group; Windows is asked when a rule would refuse an account, and an account it cannot answer for is refused, naming the call that failed. The same accounts count as the account of an entry that lets it change a node. The service's own account counts as an owner and in an entry wherever the check runs, and so does the account a daemon runs as, which in a console is the account that runs it. The install trusts what the service will, and not the account that runs the install as such. An administrator's account is trusted as an owner and in an entry, and so are that administrator's processes that are not elevated: User Account Control is not a security boundary. A standard user cannot make a file another account owns, and an administrator can write the file whatever its list says, so a file that an account without that membership prepared while it held a handle is refused whatever its list says. A folder is kept if such an owner owns it, no other account can change it or add to it, for itself or for what it holds, and it holds no entry that an account other than such an owner owns, the account that runs the install being one only where Windows finds it a member of Administrators; an entry for CREATOR OWNER or CREATOR GROUP that only what the folder holds inherits gives no account a right by itself, and what counts is which account can add an entry. A `nix.conf` is kept if it has one name, such an owner owns it, and no other account can change it; an entry for OWNER RIGHTS counts only where it is a plain allow entry. Anything else is refused before anything changes, naming what was found and what to do: for the folder this makes, to move it away and run the install again; for a file, to replace it; for a folder it does not make, such as the one `NIX_CONF_DIR` names or one an included file is in, to replace it with a new folder only administrators can change and write the file anew in it, never to change the owner or list of the folder that is there; for a folder above, what must be true of it, since the install cannot make it. The install walks, as the service does, the `nix.conf` in the folder it makes and in the folder `NIX_CONF_DIR` names for the service, each file they include, and every folder on the way, so that it does not leave a service that refuses to start. It cannot know what the service's own account will be allowed to do, so passing the check does not promise that the service starts. A folder made by hand is refused, since `ProgramData` lets Users add entries to it, and so is a link or an entry of another kind in place of the folder or the file. To replace a file, read it, delete it and write the settings in a new file as an administrator. To replace a folder this makes, move it away, run the install again, and write `nix.conf` anew in the folder it makes or copy the settings into a new file there, since a file moved in keeps its owner and access list. `daemon uninstall` leaves the folder and its `nix.conf`. Each time it starts, the service reads the system `nix.conf` and each file it includes, wherever `NIX_CONF_DIR` puts it, by a walk that opens the drive's root and then each part of the path by its name relative to the handle of the part before it, a link as the link itself, so that a junction or a symbolic link anywhere on the way is refused, naming it, and nothing outside the path is opened. A path that is a network or device path or is not an absolute path on a drive is refused by its text before anything is opened, and a drive the system does not report as fixed is refused when the walk reaches it; a drive that reports fixed may still be a USB or a virtual disk, so what is trusted is what the owner and access list of each part say, and not where it is. No account that is not trusted can rename or remove a part of the path, since the rules refuse it the right to delete the part or an entry of it. Each part is checked from its own handle as it is opened, before the next is, and the file is read through its own handle once every part has passed, so nothing from a refused file is read, and nothing is applied. The file must be one the install keeps, as above, and have one name. The folder that holds it must be owned as above, and no other account may be able to change it or add to it. Each folder above that, the drive's root included, is held to a narrower rule: no other account may be able to replace what it holds, by deleting an entry of it, deleting it (a drive's root cannot be deleted, so that right is not counted there) or changing its owner or access list; one that lets other accounts only create entries in it, as `ProgramData` does, passes. A file that is not there, or is a directory, has its folders checked the same way, since a folder another account can replace lets it put a file there. A file that another process holds open without sharing it, or whose oplock the read would break, is refused, naming it, and is not waited for. The service stops with service-specific exit code 4, naming the file, the account and the rights in the Application event log, if a check fails, or if no `NIX_CONF_DIR` is set and ProgramData cannot be found; `daemon` run in a console prints the same refusal and exits with status 4. A `nix.conf` that does not parse is named in the event log too. Other commands read the system `nix.conf` from the same folder. The service is not started: `Start-Service nova-nix` starts it, and it starts at the next boot. It registers a second service, `nova-nix-devices`, that starts only when asked, runs `daemon grant-devices` as SYSTEM, and keeps SeChangeNotifyPrivilege in its token and no other privilege; only the service `nova-nix`, SYSTEM and Administrators may start it. The service `nova-nix` starts it as it starts, and before a build in a container finds a device lacking the access. A run that stopped partway is finished by running it again, or undone by `daemon uninstall --store`. With `--dry-run` it makes the checks the install makes before it changes anything, the walk of the store included, and changes nothing on the machine, in the store or in the system configuration folder; it exits as the install would, non-zero with the same refusal where the install is refused, and zero, after saying what the install would change, one change to a line, where it would go on. It checks the executable it is run as and the sandbox helper beside it, so an installer puts the program where the service is to run it from, runs the dry run from there, and changes nothing else, the Path, the service or the store, unless it passes.",
        commandExamples =
          Example "Install the daemon for the platform store, from an elevated terminal." ("daemon" :| ["install"]) []
            :| [ Example "Install it for a store under `D:\\nix`." ("daemon" :| ["install", "--store", "D:\\nix\\store"]) [],
                 Example "Install it with 8 build accounts, and 2 more for fixed-output builds." ("daemon" :| ["install", "--build-accounts", "8", "--fixed-output-accounts", "2"]) [],
                 Example "Check that an install would go on, and say what it would change, without changing anything." ("daemon" :| ["install", "--dry-run"]) []
               ]
      }
  DaemonUninstallCommand ->
    CommandEntry
      { commandForms = Form "" "Hand the daemon's store back, and remove its build accounts and its Windows service" :| [],
        commandDescription =
          "Windows only, from an elevated session; any other system refuses. Stops the service `daemon install` registers, waiting up to 95 seconds for it to stop, which is long enough for the builds it is running to end, hands the store it served back to the account that runs this, removes the build accounts and their groups, deletes the service and the service `nova-nix-devices`, takes the entries for nova-nix's store capability off the access lists of the null device and the mount point manager where they hold one, and removes the Event Log source. A device whose list cannot be read or changed keeps its entry until the machine restarts, which the uninstall says, and the other device is done. The store is the one the service's command line names, or the one `--store` names, which is how to hand back the store of a service that is already gone, as an install that stopped partway leaves one; with the service installed for another store, `--store` is refused. With the service gone nothing records which store it served, so `--store` is taken as given: naming another store that exists hands that one back. The store goes to the account that runs this, as a store only that account writes belongs to it, and not to whoever installed the service, which nothing records: in the owner and the access entries of the store's root and everything in it, `NT SERVICE\\nova-nix` is replaced by that account, and a node the service owns is given to it, as `daemon install` describes, with the same refusals for a node, a volume and an account; a node another account owns keeps its owner, and nothing above the root is changed. The entry that lets Users list the root stays. The entry that lets the containers' capability list a directory above the root is taken off the drive's root and each directory above the root, before the service that names the store is deleted, the exact entry the install added and no other, so that each has the access list it had before the install, and one that is no longer there is no failure; the root, the state directory and the `builds` directory lose theirs with the other entries of that capability in the hand back. The store directory, where it still has exactly the owner, access list and label `daemon install` gave it, with or without the entry of the containers' capability, loses the entries of the groups and of that capability, and its label; a directory that has been changed since keeps its label. The hand back takes the entries that allow a group `daemon install` made off every node under the root, the store directory and the paths registered in it among them, before the group is deleted, so that no entry names a group that no longer exists, and takes the entry of the containers' capability off every node too. A node with an entry that may name a group `daemon install` made and is anything but a plain allow entry (a deny, audit or alarm entry, a compound, object or callback entry, or one `nova-nix` cannot read) refuses the uninstall before anything changes, saying which group the entry names, to remove it and to run the uninstall again; `icacls /remove:d` removes a deny entry, and an entry that passes down is refused where it is set, where removing it takes its copies away too, since `icacls /remove:d` cannot remove a copy a node inherited; a copy whose directory no longer sets the entry (a node moved in, or a directory changed without passing the change down) is removed by running `icacls` on the node with `/reset`. A store directory that is a link, a junction among them, or is no directory is refused in the same way where a group `daemon install` made is still there, since the hand back does not enter a link and the entries of the store's own nodes would stay and name a group that is deleted: name the directory the link leads to. A store whose root does not exist has nothing to hand back, and the service is deleted all the same. Where a group `daemon install` made is still there (a domain controller has none), a store whose directory is not there or cannot be read is refused instead, since nothing then shows whether the store still has entries for the groups: name the store the service serves, or make an empty directory there if the store is gone. A group is deleted wherever a store is named, and last, after the accounts, the rights and the entries of every pool. Where none is named it stays, with its accounts, rights and entries removed, since the store's nodes may still have entries for it; the uninstall says which groups stay, and `daemon uninstall --store` for the store then hands the store back, takes those entries off and removes the groups. The password file, and what an install that stopped staged beside it, go first, so that none is in the store when it is handed back; a password file or a staged file that cannot be removed stops the uninstall there, naming it, before anything of the store changes, and the failure says that the file is left, to close whatever holds it or remove it and run the uninstall again, and that the service is left stopped and `Start-Service nova-nix` starts it; a link or directory staged at that name holds no password, and one that cannot be removed is said and left, and the uninstall goes on. The service's account then loses every right it holds, by the SID the service's name gives it, so that a service that is already gone leaves none in the policy, and the hand back follows before anything of a pool goes. Only what `daemon install` made goes, each by the SID it found: the entries that deny each group, each account `nixbld1`, `nixbld2` and so on and `nixfod1`, `nixfod2` and so on, the filters of the network rule, the rights of each group, and the groups `nixbld` and `nixfod`, except where one stays as above. The filters are removed through the Base Filtering Engine, after the accounts of `nixbld` and before the group, so that no account is left without them. An uninstall where it cannot be asked is refused, saying so, when the group `nixbld` or an account of it is nova-nix's, and goes on otherwise. A group or an account of those names that `daemon install` did not make is left as it is, and one that is gone already is no failure. A group that stays is reported and the rest goes. Where neither a service nor `--store` names a store the right to list the drive's root and the directories above the store's root that the install gave the containers builds run in is left where it is, and so is the password file, in the store's state directory, where there are accounts to remove, which is said, and `--store` takes both. Anything else that cannot be removed fails the run, and running it again carries on. A failure once the hand back has begun says that the store may have been handed back, in whole or in part, and to run `daemon uninstall --store` again to finish; the service the run stopped is not started again, and does not start at the next boot, since its account no longer holds the privileges it starts with. A domain controller has no group or account of nova-nix's, so only those files are removed there, and the store is handed back for no group. Everything that can be refused is found before the service is stopped, so a store that cannot be handed back leaves the service installed, as does a service that has not stopped in time. A service that is not installed is no failure, and a source an earlier run left is removed all the same. With `--dry-run` it makes the checks the uninstall makes before it changes anything, the walk of the store included, and changes nothing, so that the service keeps running; it exits as the uninstall would, non-zero with the same refusal where the uninstall is refused, and zero, after saying what the uninstall would change, one change to a line, where it would go on, and what it would leave as `warning:` lines on stderr, as the uninstall does. A password file, or the new password file an install that stopped left staged beside it, that another process holds open without sharing its deletion is found only when the uninstall removes it, after it has stopped the service, so the dry run does not refuse for it.",
        commandExamples =
          Example "Remove the service, from an elevated terminal." ("daemon" :| ["uninstall"]) []
            :| [ Example "Hand back the store of a service that is already gone." ("daemon" :| ["uninstall", "--store", "D:\\nix\\store"]) [],
                 Example "Check that an uninstall would go on, and say what it would change, without changing anything." ("daemon" :| ["uninstall", "--dry-run"]) []
               ]
      }
  DaemonGrantDevicesCommand ->
    CommandEntry
      { commandForms = Form "" "Give the container of a build the access to NUL and the mount point manager, as the service `nova-nix-devices` runs it" :| [],
        commandDescription =
          "The command the Windows service `nova-nix-devices` runs, which `daemon install` registers, and not one to run by hand: the Service Control Manager starts it, and run any other way it fails at once and changes nothing. It gives nova-nix's store capability, which the container of every build holds, the access that the lists of Windows 11 build 26300 give ALL RESTRICTED APPLICATION PACKAGES, which every container holds, to the null device (`\\Device\\Null`, which programs open as `NUL`) and to the mount point manager (`\\Device\\MountPointManager`, which turns a handle into its path with a drive letter): one allow entry on each device's access list, which the list keeps until the machine restarts, and no change to a list that already grants a container the access, as those of that build do. A container that cannot open them fails a build that opens `NUL` or asks for a path's drive letter, such as bash's `/dev/null` and a GHC program's `getExecutablePath`. The service `nova-nix` starts the service as it starts, and again before a build in a container where a device still lacks the access, and refuses the build with the service's exit code where it still does. The command takes no argument, and reads no file or registry value, and no environment variable but `GHCRTS`, which the Haskell runtime reads for every command. The service stops with the Win32 error of the step that failed as its exit code, or 1066 where the step has none, and with the step as its service-specific exit code, which `sc query` shows beside it: the kind of step in the low byte (1 deriving the capability's SID, 2 looking up the native calls, 3 opening a device, 4 reading its access list, 5 rewriting it, 6 writing it) and the device it was made for in the next byte (1 for the null device, 2 for the mount point manager). Both are 0 where it succeeds.",
        commandExamples =
          Example "Registered by `daemon install`, and run by the Service Control Manager." ("daemon" :| ["grant-devices"]) []
            :| []
      }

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
targetSource = "the file `PATH` names, or its `default.nix` when `PATH` is a directory, the file the search path finds for `<NAME>`, the expression read from standard input for `-`, or the expression `--expr` gives"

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

-- ---------------------------------------------------------------------------
-- Flags
-- ---------------------------------------------------------------------------

-- | The flags, in the order the JSON and each command's list give them;
-- @--help@ groups them by the commands they apply to.
data FlagName
  = ExprFlag
  | AttrFlag
  | OutLinkFlag
  | NoOutLinkFlag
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
  | KeyNameFlag
  | ProfileFlag
  | PriorityFlag
  | RegexFlag
  | ToFlag
  | OlderThanFlag
  | DryRunFlag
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
    long "expr" (Just "EXPR") "Evaluate `EXPR` in place of a file; a relative path in it resolves against the working directory" evaluating
  AttrFlag ->
    short 'A' "attr" (Just "ATTRPATH") "Select a dotted attribute path (`a.b.c`)" selecting
  OutLinkFlag ->
    short 'o' "out-link" (Just "PATH") "Link the output from `PATH` in place of `./result`" buildOnly
  NoOutLinkFlag ->
    aliased "no-out-link" "no-link" Nothing "Create no link to the output, and no GC root" buildOnly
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
    short 'I' "include" (Just "NAME=PATH") "Add a search path entry (repeatable), ahead of the entries of `nix-path`; `PATH` may be the URL of an archive, which is downloaded into the store and unpacked" evaluating
  NixPathFlag ->
    long "nix-path" (Just "ENTRIES") "Set `nix-path` to `ENTRIES`, separated by spaces, in place of what `nix.conf` and `NIX_PATH` gave it (repeatable, in order with `--extra-nix-path`)" evaluating
  ExtraNixPathFlag ->
    long "extra-nix-path" (Just "ENTRIES") "Add `ENTRIES`, separated by spaces, after the entries `nix-path` has (repeatable, in order with `--nix-path`)" evaluating
  ArgFlag ->
    long "arg" (Just "NAME EXPR") "Pass the value of `EXPR` as the argument `NAME` to a function the target evaluates to" evaluating
  ArgStrFlag ->
    long "argstr" (Just "NAME STRING") "Pass `STRING`, as a string, as the argument `NAME` to a function the target evaluates to" evaluating
  RestrictEvalFlag ->
    long "restrict-eval" Nothing "Confine reads to the search path roots and what the evaluation itself writes, leaving the default search path entries out; fetch only `allowed-uris`" evaluating
  PureEvalFlag ->
    long "pure-eval" Nothing "Confine reads as `--restrict-eval` does, with no search path but the bundled `<nix/*>`, no `currentTime`, `currentSystem` or `storePath`, and pinned fetches only (`allowed-uris` applies only under `--restrict-eval`)" evaluating
  ImpureFlag ->
    long "impure" Nothing "Turn pure evaluation off, which `derivation show` has on for `--expr` whatever `pure-eval` says, as `nix derivation show` does; a later `--pure-eval` turns it on again, and a `PATH` or `<NAME>` target is evaluated impurely without the flag, as `nix derivation show --file` is" derivationShowOnly
  TraceVerboseFlag ->
    long "trace-verbose" Nothing "Make `builtins.traceVerbose` behave as `builtins.trace`; without it, the first argument is never forced" evaluating
  NoAllowImportFromDerivationFlag ->
    long "no-allow-import-from-derivation" Nothing "Refuse to build or substitute what a path's context names when `import` or another builtin reads the path, even an output already valid" evaluating
  ExtraExperimentalFeaturesFlag ->
    long "extra-experimental-features" (Just "FEATURES") "Turn on the experimental features `FEATURES` names, upstream's names separated by spaces, beside those `experimental-features` turns on: `flakes` lets `builtins.parseFlakeRef` and `builtins.flakeRefToString` read a GitHub, GitLab, sourcehut, path or registry reference" evaluating
  SubstituterFlag ->
    long "substituter" (Just "URL") "Try this binary cache before building" evaluating
  TrustedKeyFlag ->
    long "trusted-key" (Just "KEY") "Trust signatures by this public key (`NAME:BASE64`) from any substituter" evaluating
  FallbackFlag ->
    long "fallback" Nothing "Build from source if substitution fails" evaluating
  SubstituteFlag ->
    long "substitute" Nothing "Substitute what a cache holds, as `substitute = true` does" evaluating
  NoSubstituteFlag ->
    long "no-substitute" Nothing "Substitute nothing, and build each missing output, as `substitute = false` does" evaluating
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
    long "sandbox" Nothing "Enable sandboxing" evaluating
  NoSandboxFlag ->
    long "no-sandbox" Nothing "Disable sandboxing" evaluating
  RelaxedSandboxFlag ->
    long "relaxed-sandbox" Nothing "Enable sandboxing, but allow builds to disable it" evaluating
  ExecWrapperFlag ->
    long "exec-wrapper" (Just "S=PATH") "Run system `S`'s derivations through `PATH` (repeatable), unless `S` is nova-nix's own system or one `extra-platforms` names, e.g. `x86_64-windows=/usr/bin/wine`; refused where the store is reached through a daemon" (CommandFlag (EvalCommand :| [InstantiateCommand, BuildCommand, ProfileAddCommand]))
  CacheFlag ->
    long "cache" (Just "URL") "The cache to push to: a nova-cache server's `http://` or `https://` URL, or a directory's `file://` URL (required)" pushOnly
  AllFlag ->
    long "all" Nothing "Select every valid path except derivations, in place of `PATH...`; for `profile remove`, every package" (CommandFlag (PushCommand :| [ProfileRemoveCommand]))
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
    long "force" Nothing "Replace a `default.nix` that is already there" (CommandFlag (InitCommand :| []))
  PrintRootsFlag ->
    long "print-roots" Nothing "List the roots as `LINK -> PATH` and delete nothing" (CommandFlag (StoreGcCommand :| []))
  KeyNameFlag ->
    long "key-name" (Just "NAME") "The name of the new key, such as `cache.example.org-1` (required)" (CommandFlag (KeyGenerateSecretCommand :| []))
  ProfileFlag ->
    long "profile" (Just "PATH") "Work on the profile at `PATH` in place of the default profile" (CommandFlag (ProfileAddCommand :| [ProfileRemoveCommand, ProfileListCommand, ProfileHistoryCommand, ProfileRollbackCommand, ProfileWipeHistoryCommand]))
  PriorityFlag ->
    long "priority" (Just "N") "Give the package priority `N` (default 5): of two files at one path, the profile links the one with the lower number" (CommandFlag (ProfileAddCommand :| []))
  RegexFlag ->
    long "regex" (Just "PATTERN") "Select the packages whose identifier a POSIX extended regular expression matches whole, ignoring case: for a package a flake added, its flake reference and attribute, and for any other the names of the store paths it holds, without their versions" (CommandFlag (ProfileRemoveCommand :| []))
  ToFlag ->
    long "to" (Just "N") "Switch to generation `N` in place of the one before the current" (CommandFlag (ProfileRollbackCommand :| []))
  OlderThanFlag ->
    long "older-than" (Just "AGE") "Delete only the generations older than `AGE`, `N` days written `Nd`, keeping the newest of them" (CommandFlag (ProfileWipeHistoryCommand :| []))
  DryRunFlag ->
    long "dry-run" Nothing "Say what the command would change, and change nothing: for `store add`, print the store path it would add" (CommandFlag (StoreAddCommand :| [ProfileRollbackCommand, ProfileWipeHistoryCommand, DaemonInstallCommand, DaemonUninstallCommand]))
  RecursiveFlag ->
    short 'r' "recursive" Nothing "Print every derivation in the derivation's closure too: through its input derivations and through the references of its input sources" derivationShowOnly
  JsonFlag ->
    long "json" Nothing "Print JSON: the environment in place of the script, the profile's `manifest.json` in place of its packages' lines, or the report in place of its lines" jsonCommands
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
    long "build-accounts" (Just "N") ("Make `N` build accounts for builds that are not fixed-output, `nixbld1` to `nixbldN`, a whole number from 1 to " <> T.pack (show maxSlotCount) <> " (default " <> T.pack (show (unSlotCount defaultSlotCount)) <> ")") (CommandFlag (DaemonInstallCommand :| []))
  FixedOutputAccountsFlag ->
    long "fixed-output-accounts" (Just "M") ("Make `M` build accounts for fixed-output builds, `nixfod1` to `nixfodM`, a whole number from 1 to " <> T.pack (show maxSlotCount) <> " (default " <> T.pack (show (unSlotCount defaultFixedOutputSlotCount)) <> ")") (CommandFlag (DaemonInstallCommand :| []))
  StoreFlag ->
    long "store" (Just "STORE") "Use `STORE`: `auto`, the default, which opens the store directly when its `.nova-nix` directory can be read and written and otherwise goes through the daemon when its socket, or on Windows its pipe, is there; `daemon`, the daemon at its default address; `unix://PATH`, the daemon at that socket, or on Windows `unix://\\\\.\\pipe\\NAME`, that pipe; `local`, the platform store, opened directly; or a store directory, a path with a path separator in it (`./store` for one in the working directory, since a word on its own is refused, as upstream refuses it), which is the store itself, opened directly. Overrides the `store` setting and `NIX_REMOTE`. `daemon` serves a store it opens itself, so it reads this flag alone, and `daemon install` and `daemon uninstall` take the store the service is for, so all three take `auto` or `local` for the platform store or a store directory. A store that holds paths, none of them under the directory it is opened at, is refused" (CommandFlag (EvalCommand :| [InstantiateCommand, BuildCommand, DevelopCommand, PrintDevEnvCommand, TrustCommand, DerivationShowCommand, PushCommand, StoreAddCommand, StoreAddFixedCommand, StoreDeleteCommand, StoreGcCommand, StoreOptimiseCommand, ProfileAddCommand, ProfileRemoveCommand, ProfileListCommand, ProfileHistoryCommand, ProfileRollbackCommand, ProfileWipeHistoryCommand, KeyGenerateSecretCommand, KeyConvertSecretToPublicCommand, DaemonCommand, DaemonInstallCommand, DaemonUninstallCommand]))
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
    instantiateOnly = CommandFlag (InstantiateCommand :| [])
    pushOnly = CommandFlag (PushCommand :| [])
    storeAddOnly = CommandFlag (StoreAddCommand :| [])
    developOnly = CommandFlag (DevelopCommand :| [])
    derivationShowOnly = CommandFlag (DerivationShowCommand :| [])
    daemonOnly = CommandFlag (DaemonCommand :| [])
    -- The commands that print JSON with --json.
    jsonCommands = CommandFlag (PrintDevEnvCommand :| [TrustCommand, ProfileListCommand])
    -- Those, and the command that prints JSON whatever it is asked.
    prettyCommands = CommandFlag (PrintDevEnvCommand :| [TrustCommand, DerivationShowCommand, ProfileListCommand])
    -- The commands that select an attribute of what they evaluate, and
    -- those that evaluate.
    selecting = CommandFlag (InstantiateCommand :| [BuildCommand, DevelopCommand, PrintDevEnvCommand, TrustCommand, DerivationShowCommand, ProfileAddCommand])
    evaluating = CommandFlag (EvalCommand :| [InstantiateCommand, BuildCommand, DevelopCommand, PrintDevEnvCommand, TrustCommand, DerivationShowCommand, ProfileAddCommand])
    -- The commands whose builds keep-failed can keep: trust builds only
    -- with builtins, which keep nothing.
    building = CommandFlag (EvalCommand :| [InstantiateCommand, BuildCommand, DevelopCommand, PrintDevEnvCommand, DerivationShowCommand, ProfileAddCommand])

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
               Setting "tarball-ttl" ("How many seconds the download of `builtins.fetchurl`, `builtins.fetchTarball`, a lookup path URL or a flake's tarball input is reused before the server is asked whether it is current, `0` asking every time; `builtins.fetchurl` and `builtins.fetchTarball` with a `sha256` are answered by the store when it holds the path, and by this cache when it does not (default " <> T.pack (show defaultTarballTtl) <> ")") Nothing,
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
               Setting "experimental-features" "Experimental features to turn on, by upstream's names (default: none); a name upstream does not know is dropped with a warning" (Just ExtraExperimentalFeaturesFlag),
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
-- order, and a command named as it is invoked.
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
          ("description", JsonString (commandDescription entry)),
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

-- | JSON laid out one member or element per line, indented two spaces a
-- level, with a final newline: the layout of JavaScript's
-- @JSON.stringify(value, null, 2)@, so a change to one entry is a change
-- to its lines alone.  Each value is written as 'renderJson' writes it.
renderIndentedJson :: Json -> BS.ByteString
renderIndentedJson value = BL.toStrict (BB.toLazyByteString (layout 0 value <> BB.char7 '\n'))
  where
    layout :: Int -> Json -> BB.Builder
    layout depth json = case json of
      JsonArray items@(_ : _) -> nested depth '[' ']' (map (layout (depth + 1)) items)
      JsonObject members
        | not (Map.null members) ->
            nested depth '{' '}' [BB.byteString (renderJson (JsonString key)) <> ": " <> layout (depth + 1) member | (key, member) <- Map.toAscList members]
      leaf -> BB.byteString (renderJson leaf)
    nested depth open close items =
      BB.char7 open
        <> mconcat (intersperse (BB.char7 ',') (map (\item -> newline (depth + 1) <> item) items))
        <> newline depth
        <> BB.char7 close
    newline depth = BB.char7 '\n' <> BB.byteString (BC.replicate (2 * depth) ' ')
