-- | The lookup path: the order its sources apply in ("Nix.SearchPath"), the
-- @nix-path@ setting and its flags, and the default entries.
--
-- 'testSearchPath' holds the pure decisions to examples and to laws over
-- generated input: @--nix-path@ forgets what came before it, a set
-- @NIX_PATH@ makes the configuration irrelevant, and a host's own default
-- entries come last on every host, whatever the sources.  'testSearchPathCLI'
-- runs the binary in an environment whose home, state and configuration
-- directories are all under the test's own root, and has it print
-- @builtins.nixPath@ and look up a name, for each source in turn.
module Test.SearchPath
  ( testSearchPath,
    testSearchPathIO,
    testSearchPathCLI,
    hostEntries,
  )
where

import Control.Exception (bracket_)
import Control.Monad (when)
import DaemonLink (builtExecutable, isolatedStoreEnvironment, noCachesConfig)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Foldable (traverse_)
import Data.Functor.Identity (Identity (..))
import Data.Maybe (mapMaybe)
import qualified Data.Text as T
import Nix.Builtins (isNixPathDownload, splitNixPath)
import qualified Nix.Cli.Args as Cli
import Nix.Config (ConfigAssignment (..), NixConfig (..), defaultNixConfig, resolveConfig)
import Nix.Eval.Policy (EvalPolicy (..), unrestrictedPolicy)
import Nix.Host (Host (..), currentHost)
import Nix.HostPath (asciiPath, hostPathBytes)
import Nix.SearchPath (DefaultEntry (..), LookupPathSources (..), NixPathFlag (..), defaultEntries, existingDefaultEntries, hostDefaultEntries, lookupPathEntries, nixPathSetting, rootChannelsDirectory, usesDefaultEntries)
import Nix.StateDir (absoluteStateDirectory)
import Nix.Tokens (tokens, trimSeparators)
import qualified System.Directory as Dir
import qualified System.Directory.OsPath as OsDir
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import qualified System.OsPath as OP
import qualified System.Process as Proc
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, forceRemoveIfExists, runTest, runTestM, symlinksAvailable)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Pure
-- ---------------------------------------------------------------------------

-- | The entries this host adds to the default ones of a lookup path as
-- @prefix=path@, none off Windows.  Where the lookup path has default
-- entries the binary ends it with these, so a test that expects the whole of
-- @builtins.nixPath@ expects them last.
hostEntries :: [String]
hostEntries = map BS8.unpack (hostDefaultEntries currentHost)

-- | The sources of an evaluation that has none.
noSources :: LookupPathSources
noSources = LookupPathSources [] [] Nothing [] []

-- | A word: a token of a setting's value.
genWord :: QC.Gen BS.ByteString
genWord = BS8.pack <$> QC.listOf1 (QC.elements "abc=/.-_")

-- | The value of a setting flag: words, a run of spaces and tabs between
-- them.
genValue :: QC.Gen BS.ByteString
genValue = BS8.concat <$> QC.listOf (BS8.append <$> QC.elements ["", " ", "\t ", "  "] <*> genWord)

-- | @NIX_PATH@: unset, or entries joined at colons.
genVariable :: QC.Gen (Maybe BS.ByteString)
genVariable = QC.oneof [pure Nothing, Just . BS8.intercalate ":" <$> QC.listOf genWord]

-- | One flag of the @nix-path@ setting.
genFlag :: QC.Gen (NixPathFlag BS.ByteString)
genFlag = QC.oneof [SetNixPath <$> genValue, ExtendNixPath <$> genValue]

-- | The sources of an evaluation: each of them as generated.
genSources :: QC.Gen LookupPathSources
genSources = LookupPathSources <$> QC.listOf genWord <*> QC.listOf genWord <*> genVariable <*> QC.listOf genFlag <*> QC.listOf genWord

-- | A policy that is pure, restricted, both or neither.
genPolicy :: QC.Gen EvalPolicy
genPolicy = (\isPure isRestricted -> unrestrictedPolicy {epPureEval = isPure, epRestrictEval = isRestricted}) <$> QC.arbitrary <*> QC.arbitrary

-- | The result of a property run, as a test's.
checked :: (QC.Testable p) => p -> IO TestResult
checked property = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} property
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | The lookup path's order and the @nix-path@ setting, the default
-- entries, the flags that name entries, and the setting in the
-- configuration.
testSearchPath :: IO [Bool]
testSearchPath = do
  putStrLn "search-path/pure"
  sequence
    [ runTest "the entries are the -I entries, then the setting's, then the defaults" $
        assertEqual "entries" ["i=1", "i2", "c", "d=4", "e"] (lookupPathEntries PosixHost unrestrictedPolicy given),
      runTest "restricted evaluation has no defaults, and pure evaluation no entry at all" $
        assertEqual "restricted" ["i=1", "i2", "c"] (lookupPathEntries PosixHost unrestrictedPolicy {epRestrictEval = True} given)
          `andThen` assertEqual "pure" [] (lookupPathEntries PosixHost unrestrictedPolicy {epPureEval = True} given)
          `andThen` assertEqual "both" [] (lookupPathEntries PosixHost unrestrictedPolicy {epPureEval = True, epRestrictEval = True} given)
          `andThen` assertEqual "uses defaults" [True, False, False, False] (map usesDefaultEntries [unrestrictedPolicy, unrestrictedPolicy {epRestrictEval = True}, unrestrictedPolicy {epPureEval = True}, unrestrictedPolicy {epPureEval = True, epRestrictEval = True}]),
      runTest "a Posix host adds no default entry, and Windows adds the nova-pkgs package set, a URL that is downloaded" $
        assertEqual "posix" [] (hostDefaultEntries PosixHost)
          `andThen` assertEqual "windows" [novaPkgsEntry] (hostDefaultEntries WindowsHost)
          `andThen` assertEqual "downloaded" [True] [isNixPathDownload (BS8.drop 1 (BS8.dropWhile (/= '=') entry)) | entry <- hostDefaultEntries WindowsHost],
      runTest "on Windows the nova-pkgs entry ends the lookup path, after the defaults that exist, and a Posix host's path has none" $
        assertEqual "windows" ["i=1", "i2", "c", "d=4", "e", novaPkgsEntry] (lookupPathEntries WindowsHost unrestrictedPolicy given)
          `andThen` assertEqual "alone" [novaPkgsEntry] (lookupPathEntries WindowsHost unrestrictedPolicy noSources)
          `andThen` assertEqual "posix" ["i=1", "i2", "c", "d=4", "e"] (lookupPathEntries PosixHost unrestrictedPolicy given),
      runTest "restricted and pure evaluation leave the nova-pkgs entry out on every host" $
        allFailures
          [ assertEqual (T.pack (show host ++ " " ++ label)) expected (lookupPathEntries host policy given)
          | host <- [minBound .. maxBound],
            (label, policy, expected) <-
              [ ("restricted", unrestrictedPolicy {epRestrictEval = True}, ["i=1", "i2", "c"]),
                ("pure", unrestrictedPolicy {epPureEval = True}, []),
                ("both", unrestrictedPolicy {epPureEval = True, epRestrictEval = True}, [])
              ]
          ],
      runTest "the -I, nix-path and NIX_PATH entries come before the nova-pkgs entry, an -I nova-pkgs entry among them, and no NIX_PATH or --nix-path removes it" $
        let local = "nova-pkgs=./local"
            sources = noSources {lpIncludes = [local], lpConfigured = ["c"], lpVariable = Just "n=1", lpFlags = [ExtendNixPath "x=2"]}
         in assertEqual "shadowed" [local, "n=1", "x=2", novaPkgsEntry] (lookupPathEntries WindowsHost unrestrictedPolicy sources)
              `andThen` assertEqual "emptied" [novaPkgsEntry] (lookupPathEntries WindowsHost unrestrictedPolicy noSources {lpVariable = Just "", lpFlags = [SetNixPath ""]}),
      runTestM "a Windows lookup path is the Posix one of NIX_PATH's entries as Windows cuts them, with the nova-pkgs entry last where the policy has defaults" . checked $
        QC.forAll ((,) <$> genSources <*> genPolicy) $ \(sources, policy) ->
          -- The hosts cut NIX_PATH differently, Windows keeping a drive's
          -- colon and the whitespace inside an entry, so the Posix side is
          -- given the entries Windows cuts it into, as configured ones a
          -- NIX_PATH would replace.
          let windowsCut variable = sources {lpConfigured = splitNixPath WindowsHost variable, lpVariable = Nothing}
              posixSources = maybe sources windowsCut (lpVariable sources)
           in lookupPathEntries WindowsHost policy sources QC.=== lookupPathEntries PosixHost policy posixSources ++ [novaPkgsEntry | usesDefaultEntries policy],
      runTest "the setting is what the configuration gave it where NIX_PATH is unset" $
        assertEqual "configured" ["a=1", "b"] (nixPathSetting PosixHost ["a=1", "b"] Nothing []),
      runTest "a NIX_PATH that is set replaces what the configuration gave, an empty one included" $
        assertEqual "set" ["x=1", "y"] (nixPathSetting PosixHost ["a=1", "b"] (Just "x=1:y") [])
          `andThen` assertEqual "empty" [] (nixPathSetting PosixHost ["a=1", "b"] (Just "") [])
          `andThen` assertEqual "blank" [] (nixPathSetting PosixHost ["a=1", "b"] (Just " ") [])
          `andThen` assertEqual "padded" ["x=1", "y"] (nixPathSetting PosixHost [] (Just " x=1 : \ty\t") []),
      runTest "NIX_PATH is cut at its colons, and a URL's colon is not one" $
        assertEqual "cut" ["a=https://x/y.tar.gz", "b"] (nixPathSetting PosixHost [] (Just "a=https://x/y.tar.gz:b") []),
      runTest "NIX_PATH is cut at a drive's colon on POSIX, which has no drives, and not on Windows" $
        assertEqual "posix" ["n=C", "/x", "b"] (nixPathSetting PosixHost [] (Just "n=C:/x:b") [])
          `andThen` assertEqual "windows" ["n=C:/x", "b"] (nixPathSetting WindowsHost [] (Just "n=C:/x:b") []),
      runTest "--nix-path replaces the setting, cut at whitespace, and the last of them stands" $
        assertEqual "one" ["p", "q=1"] (nixPathSetting PosixHost ["a"] (Just "x") [SetNixPath " p \tq=1 "])
          `andThen` assertEqual "two" ["z"] (nixPathSetting PosixHost ["a"] Nothing [SetNixPath "p q", SetNixPath "z"])
          `andThen` assertEqual "none" [] (nixPathSetting PosixHost ["a"] Nothing [SetNixPath ""]),
      runTest "--extra-nix-path adds its entries after the setting's, from NIX_PATH or the configuration" $
        assertEqual "variable" ["x", "y", "p"] (nixPathSetting PosixHost ["a"] (Just "x:y") [ExtendNixPath "p"])
          `andThen` assertEqual "configured" ["a", "p", "q"] (nixPathSetting PosixHost ["a"] Nothing [ExtendNixPath "p", ExtendNixPath "q"]),
      runTest "the flags apply in the order given" $
        assertEqual "set then extend" ["p", "q"] (nixPathSetting PosixHost ["a"] (Just "x") [SetNixPath "p", ExtendNixPath "q"])
          `andThen` assertEqual "extend then set" ["q"] (nixPathSetting PosixHost ["a"] (Just "x") [ExtendNixPath "p", SetNixPath "q"]),
      runTestM "a --nix-path leaves nothing of what came before it" . checked $
        QC.forAll ((,,,,) <$> QC.elements [minBound .. maxBound] <*> QC.listOf genWord <*> genVariable <*> QC.listOf genFlag <*> genValue) $ \(host, configured, variable, flags, value) ->
          nixPathSetting host configured variable (flags ++ [SetNixPath value]) QC.=== tokens value,
      runTestM "a list's words come back from any separators between them, and a value loses only those around it" . checked $
        let word = BS.pack <$> QC.listOf1 (QC.arbitrary `QC.suchThat` (`BS.notElem` " \t\n\r"))
            gap = BS8.pack <$> QC.listOf1 (QC.elements " \t\n\r")
            around = QC.oneof [pure "", gap]
         in QC.forAll ((,,,) <$> around <*> word <*> QC.listOf ((,) <$> gap <*> word) <*> around) $ \(before, first, others, after) ->
              let inner = BS.concat (first : concatMap (\(between, next) -> [between, next]) others)
               in (tokens (before <> inner <> after), trimSeparators (before <> inner <> after)) QC.=== (first : map snd others, inner),
      runTest "a form feed, a vertical tab and a non-ASCII space separate no words" $
        assertEqual "one word" ["a\fb\vc\xA0\&d"] (tokens "a\fb\vc\xA0\&d"),
      runTestM "a set NIX_PATH makes the configuration's entries no difference" . checked $
        QC.forAll ((,,,,) <$> QC.elements [minBound .. maxBound] <*> QC.listOf genWord <*> QC.listOf genWord <*> (BS8.intercalate ":" <$> QC.listOf genWord) <*> QC.listOf genFlag) $ \(host, configured, other, variable, flags) ->
          nixPathSetting host configured (Just variable) flags QC.=== nixPathSetting host other (Just variable) flags,
      runTest "the default entries are the user's channels, then root's nixpkgs channel and root's channels" $
        let channels = joined ["root-channels"]
         in assertEqual
              "entries"
              [ DefaultEntry Nothing (joined ["home", ".nix-defexpr", "channels"]),
                DefaultEntry (Just "nixpkgs") (joined ["root-channels", "nixpkgs"]),
                DefaultEntry Nothing channels
              ]
              (defaultEntries (joined ["home", ".nix-defexpr"]) channels),
      runTest "only the default entries that exist are entries, named by their prefix and path" $
        let present = [asciiPath "a", asciiPath "c"]
            entries = [DefaultEntry Nothing (asciiPath "a"), DefaultEntry Nothing (asciiPath "b"), DefaultEntry (Just "n") (asciiPath "c")]
            spelled = mapMaybe hostPathBytes
         in assertEqual "present" (spelled [asciiPath "a"] ++ map ("n=" <>) (spelled [asciiPath "c"])) (runIdentity (existingDefaultEntries (Identity . (`elem` present)) entries)),
      runTest "root's channels are in the system state directory" $
        assertEqual "channels" (joined ["s", "profiles", "per-user", "root", "channels"]) (rootChannelsDirectory (asciiPath "s")),
      runTest "NIX_STATE_DIR is collapsed, and a relative one is refused" $
        assertEqual "collapsed" (Right (absolute ["a", "c"])) (absoluteStateDirectory (absolute ["a", ".", "b", "..", "c"]))
          `andThen` assertEqual "relative" (Left "NIX_STATE_DIR is not an absolute path: 'rel'") (absoluteStateDirectory (asciiPath "rel")),
      runTest "-I and --include take the next argument, and -I takes one attached before a character that is no letter" $
        assertEqual "-I" (Right ["a=b"]) (includesOf ["eval", "-I", "a=b", "--expr", "1"])
          `andThen` assertEqual "--include" (Right ["a=b"]) (includesOf ["eval", "--include", "a=b", "--expr", "1"])
          `andThen` assertEqual "attached" (Right ["./dir", "=x", "/abs"]) (includesOf ["eval", "-I./dir", "-I=x", "-I/abs", "--expr", "1"])
          `andThen` assertEqual "a flag's spelling is a value" (Right ["--strict"]) (includesOf ["eval", "-I", "--strict", "--expr", "1"])
          `andThen` assertEqual "a letter is a compound of flags, and no flag" (Left "unknown eval flag: -Inixpkgs=x") (includesOf ["eval", "-Inixpkgs=x", "--expr", "1"]),
      runTest "-I is read before the command, and after the target of each command that takes it" $
        assertEqual "global" (Right ["a=b"]) (includesOf ["-I", "a=b", "eval", "--expr", "1"])
          `andThen` assertEqual "build" (Right ["a=b", "c=d"]) (includesOf ["build", "-I", "a=b", "<a>", "-I", "c=d"])
          `andThen` assertEqual "derivation show" (Right ["a=b"]) (includesOf ["derivation", "show", "-I", "a=b", "--expr", "1"]),
      runTest "--nix-path and --extra-nix-path are kept in the order given, apart from the -I entries" $
        assertEqual "flags" (Right [SetNixPath "a", ExtendNixPath "b", SetNixPath "c"]) (nixPathFlagsOf ["eval", "--nix-path", "a", "--extra-nix-path", "b", "--nix-path", "c", "--expr", "1"])
          `andThen` assertEqual "apart" (Right ([], ["x"])) (fmap (\opts -> (Cli.optNixPathFlags opts, Cli.optIncludes opts)) (Cli.parseArgs ["eval", "-I", "x", "--expr", "1"]))
          `andThen` assertEqual "build" (Right [ExtendNixPath "b"]) (nixPathFlagsOf ["build", "<a>", "--extra-nix-path", "b"]),
      runTest "-I, --include, --nix-path and --extra-nix-path ask for a value when the line ends before it" $
        allFailures
          [ assertEqual (T.pack flagName) (Left (flagName <> " requires a value")) (Cli.optIncludes <$> Cli.parseArgs ["eval", flagName])
          | flagName <- ["-I", "--include", "--nix-path", "--extra-nix-path"]
          ],
      runTest "the nix-path setting is the words of nix.conf's value, kept as bytes, replaced by a later one and added to by extra-nix-path" $
        let applied assignments = ncNixPath <$> resolveConfig [ConfigAssignment name value | (name, value) <- assignments]
         in assertEqual "default" [] (ncNixPath defaultNixConfig)
              `andThen` assertEqual "words" (Right ["a=1", "b", "\xff=x"]) (applied [("nix-path", "a=1 \tb\n \xff=x")])
              `andThen` assertEqual "replaced" (Right ["c"]) (applied [("nix-path", "a b"), ("nix-path", "c")])
              `andThen` assertEqual "extra" (Right ["a", "b", "c"]) (applied [("nix-path", "a b"), ("extra-nix-path", "c")])
              `andThen` assertEqual "extra alone" (Right ["c"]) (applied [("extra-nix-path", "c")])
              `andThen` assertEqual "emptied" (Right []) (applied [("nix-path", "a b"), ("nix-path", "")])
    ]
  where
    joined = OP.joinPath . map asciiPath
    given = noSources {lpIncludes = ["i=1", "i2"], lpConfigured = ["c"], lpDefaults = ["d=4", "e"]}
    novaPkgsEntry = "nova-pkgs=https://github.com/Novavero-AI/nova-pkgs/archive/nova-pkgs-unstable.tar.gz"
    -- An absolute path on the host that runs the suite.
    absolute = OP.joinPath . (asciiPath absoluteRoot :) . map asciiPath
    absoluteRoot = case currentHost of
      WindowsHost -> "C:\\"
      PosixHost -> "/"
    includesOf = fmap Cli.optIncludes . Cli.parseArgs
    nixPathFlagsOf = fmap Cli.optNixPathFlags . Cli.parseArgs

-- ---------------------------------------------------------------------------
-- File system
-- ---------------------------------------------------------------------------

-- | A default entry is one that exists as @stat@ answers: a directory and
-- a file do, a path that is not there does not, and a link that leads
-- nowhere does not.
testSearchPathIO :: IO [Bool]
testSearchPathIO = do
  putStrLn "search-path/io"
  tmpBase <- Dir.getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-search-path"
  canLink <- symlinksAvailable
  forceRemoveIfExists root
  bracket_ (Dir.createDirectoryIfMissing True (root </> "dir")) (forceRemoveIfExists root) $ do
    BS.writeFile (root </> "file") ""
    when canLink $ do
      Dir.createDirectoryLink (root </> "dir") (root </> "link-to-dir")
      Dir.createFileLink (root </> "nowhere") (root </> "dangling")
    let found name = do
          path <- OP.encodeFS (root </> name)
          not . null <$> existingDefaultEntries OsDir.doesPathExist [DefaultEntry Nothing path]
    sequence
      ( runTestM
          "a directory and a file are entries, a path that is not there is none"
          ( do
              dir <- found "dir"
              file <- found "file"
              absent <- found "absent"
              pure (assertEqual "found" (True, True, False) (dir, file, absent))
          )
          : [ runTestM
                "a link to a directory is an entry, and a link that leads nowhere is none"
                ( do
                    viaLink <- found "link-to-dir"
                    dangling <- found "dangling"
                    pure (assertEqual "found" (True, False) (viaLink, dangling))
                )
            | canLink
            ]
      )

-- ---------------------------------------------------------------------------
-- The binary
-- ---------------------------------------------------------------------------

-- | The binary's lookup path from each source, in an environment whose
-- home, state and configuration directories are under the test's own root:
-- the entries @nix.conf@ and @NIX_PATH@ give, how @-I@, @--nix-path@ and
-- @--extra-nix-path@ change them, the default entries that exist and those
-- the host adds, and what restricted and pure evaluation leave of them.  A
-- name is looked up in a default entry, and an @-I@ entry is looked in
-- before one.  No test looks up the name of the host's own default entry
-- except through an @-I@ entry of that name, which is looked in first, so
-- none reaches the network.
testSearchPathCLI :: IO [Bool]
testSearchPathCLI = do
  putStrLn "cli/search-path"
  tmpBase <- Dir.getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-search-path-cli"
  ambient <- isolatedStoreEnvironment root
  forceRemoveIfExists root
  bracket_ (Dir.createDirectoryIfMissing True (root </> "work")) (forceRemoveIfExists root) $ do
    exe <- builtExecutable
    let home = root </> "home"
        stateHome = root </> "state"
        systemState = root </> "system-state"
        userChannels = home </> ".nix-defexpr" </> "channels"
        xdgChannels = stateHome </> "defexpr" </> "channels"
        rootChannels = systemState </> "profiles" </> "per-user" </> "root" </> "channels"
        rootNixpkgs = rootChannels </> "nixpkgs"
        locations =
          [ ("HOME", home),
            ("USERPROFILE", home),
            ("ZDOTDIR", home),
            ("XDG_DATA_HOME", root </> "xdg-data"),
            ("XDG_CONFIG_HOME", root </> "xdg-config"),
            ("XDG_CONFIG_DIRS", root </> "xdg-dirs"),
            ("XDG_STATE_HOME", root </> "xdg-state"),
            ("NIX_CONF_DIR", root </> "system"),
            ("NIX_STATE_HOME", stateHome),
            ("NIX_STATE_DIR", systemState)
          ]
        -- What no run inherits: the sources of settings, the lookup path
        -- and the variables that style output.
        ownNames = "NIX_CONFIG" : "NIX_USER_CONF_FILES" : "NIX_CONFIG_HOME" : "NIX_PATH" : "NO_COLOR" : "NOCOLOR" : "CLICOLOR_FORCE" : "FORCE_COLOR" : map fst locations
        environment extra config =
          ("NIX_CONFIG", noCachesConfig <> config)
            : filter (\(key, _) -> key `notElem` map fst extra) locations
            ++ extra
            ++ filter (\(key, _) -> key `notElem` (ownNames ++ map fst extra)) ambient
        run extra config args =
          Proc.readCreateProcessWithExitCode
            ((Proc.proc exe args) {Proc.env = Just (environment extra config), Proc.cwd = Just (root </> "work")})
            ""
        -- The entries of @builtins.nixPath@, one to a line, each as its
        -- prefix and path are written in a lookup path.
        entriesExpr = "builtins.concatStringsSep \"\\n\" (map (entry: if entry.prefix == \"\" then entry.path else entry.prefix + \"=\" + entry.path) builtins.nixPath)"
        outcome (code, out, err) = (code, lines (filter (/= '\r') out), lines (filter (/= '\r') err))
        expectExactEntries label extra config flags expected =
          runTestM ("CLI " <> label) $ do
            result <- run extra config (["eval", "--raw"] ++ flags ++ ["--expr", entriesExpr])
            pure (assertEqual label (ExitSuccess, expected, []) (outcome result))
        -- A lookup path that has default entries ends with the host's own.
        expectEntries label extra config flags expected = expectExactEntries label extra config flags (expected ++ hostEntries)
        expectValue label extra config args expected =
          runTestM ("CLI " <> label) $ do
            result <- run extra config args
            pure (assertEqual label (ExitSuccess, [expected], []) (outcome result))
        viaVariable = [("NIX_PATH", "c=3")]
    withoutDefaults <-
      sequence
        [ expectEntries "nix.conf's nix-path gives the entries, cut at whitespace" [] "nix-path = a=1 b\n" [] ["a=1", "b"],
          expectEntries "nix.conf's extra-nix-path adds to its nix-path" [] "nix-path = a=1\nextra-nix-path = b=2\n" [] ["a=1", "b=2"],
          expectEntries "a NIX_PATH replaces what nix.conf gave" viaVariable "nix-path = a=1 b\n" [] ["c=3"],
          expectEntries "a NIX_PATH of nothing replaces it with no entry" [("NIX_PATH", "")] "nix-path = a=1\n" [] [],
          expectEntries "a NIX_PATH is cut at its colons" [("NIX_PATH", "c=3:d")] "" [] ["c=3", "d"],
          expectEntries "a NIX_PATH entry loses the whitespace around it" [("NIX_PATH", " c=3 :\td\t")] "" [] ["c=3", "d"],
          expectEntries "--nix-path replaces what NIX_PATH gave, cut at whitespace" viaVariable "" ["--nix-path", "d=4 e=5"] ["d=4", "e=5"],
          expectEntries "--extra-nix-path adds to what NIX_PATH gave" viaVariable "" ["--extra-nix-path", "f=6"] ["c=3", "f=6"],
          expectEntries "--nix-path and --extra-nix-path apply in the order given" viaVariable "" ["--extra-nix-path", "x", "--nix-path", "y", "--extra-nix-path", "z"] ["y", "z"],
          expectEntries "--extra-nix-path adds to nix.conf's entries where NIX_PATH is unset" [] "nix-path = a=1\n" ["--extra-nix-path", "b=2"] ["a=1", "b=2"],
          expectEntries "-I entries come before every other, in the order given" viaVariable "nix-path = a=1\n" ["-I", "i=0", "--include", "j=1", "-I./k"] ["i=0", "j=1", "./k", "c=3"],
          expectEntries "an -I entry named for the host's default entry comes before it" [] "" ["-I", "nova-pkgs=x"] ["nova-pkgs=x"],
          expectExactEntries "under --pure-eval no source gives an entry" viaVariable "nix-path = a=1\n" ["--pure-eval", "-I", "i=0", "--nix-path", "n=1"] []
        ]
    traverse_ (Dir.createDirectoryIfMissing True) [userChannels, rootNixpkgs, xdgChannels, userChannels </> "foo", root </> "included"]
    BS.writeFile (rootNixpkgs </> "default.nix") "\"from root channels\""
    BS.writeFile (userChannels </> "foo" </> "default.nix") "\"from user channels\""
    BS.writeFile (root </> "included" </> "default.nix") "\"from -I\""
    withDefaults <-
      sequence
        [ expectEntries "the default entries that exist follow every other entry" viaVariable "" ["-I", "i=0"] ["i=0", "c=3", userChannels, "nixpkgs=" <> rootNixpkgs, rootChannels],
          expectEntries "the default entries follow nix.conf's with no NIX_PATH" [] "nix-path = a=1\n" [] ["a=1", userChannels, "nixpkgs=" <> rootNixpkgs, rootChannels],
          expectEntries "--nix-path with nothing leaves the default entries" viaVariable "" ["--nix-path", ""] [userChannels, "nixpkgs=" <> rootNixpkgs, rootChannels],
          expectEntries "under use-xdg-base-directories the user's channels are in the state directory" [] "use-xdg-base-directories = true\n" [] [xdgChannels, "nixpkgs=" <> rootNixpkgs, rootChannels],
          expectExactEntries "restricted evaluation has no default entries, the host's own included" viaVariable "" ["--restrict-eval", "--nix-path", ""] [],
          expectExactEntries "restricted evaluation by nix.conf has none either" [] "restrict-eval = true\n" [] [],
          expectExactEntries "pure evaluation has no entry at all" viaVariable "" ["--pure-eval", "-I", "i=0"] [],
          expectEntries "root's channels are in NIX_STATE_DIR as collapsed" [("NIX_STATE_DIR", systemState </> "elsewhere" </> "..")] "" [] [userChannels, "nixpkgs=" <> rootNixpkgs, rootChannels],
          runTestM "CLI a relative NIX_STATE_DIR is refused" $ do
            (code, _, err) <- run [("NIX_STATE_DIR", "relative")] "" ["eval", "--expr", "1"]
            pure $
              if code /= ExitSuccess && "NIX_STATE_DIR is not an absolute path: 'relative'" `T.isInfixOf` T.pack err
                then Pass
                else Fail ("expected the refusal, got " <> T.pack (show (code, err))),
          expectValue "a name is found in root's nixpkgs channel" [] "" ["eval", "<nixpkgs>"] "\"from root channels\"",
          expectValue "a name is found in the user's channels" [] "" ["eval", "<foo>"] "\"from user channels\"",
          expectValue "an -I entry is looked in before a default entry" [] "" ["eval", "-I", "nixpkgs=" <> (root </> "included"), "<nixpkgs>"] "\"from -I\"",
          expectValue "an -I entry of the host's default entry's name is looked in before it" [] "" ["eval", "-I", "nova-pkgs=" <> (root </> "included"), "<nova-pkgs>"] "\"from -I\"",
          runTestM "CLI restricted evaluation does not look in a default entry" $ do
            (code, _, err) <- run [] "" ["eval", "--restrict-eval", "<nixpkgs>"]
            pure $
              if code /= ExitSuccess && "was not found in the Nix search path" `T.isInfixOf` T.pack err
                then Pass
                else Fail ("expected a lookup failure, got " <> T.pack (show (code, err)))
        ]
    pure (withoutDefaults ++ withDefaults)
