{-# LANGUAGE ScopedTypeVariables #-}

-- | Tests of a flake registry's entries changed, of the bytes a registry
-- file is written as, of a registry file changed on disk, and of the
-- commands on flake registries.
module Test.FlakeRegistry
  ( testRegistryEdit,
    testRegistryFile,
    testRegistryArguments,
    testRegistryCLI,
  )
where

import qualified Codec.Archive.Tar as Tar
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket_, finally, try)
import Control.Monad (void)
import Control.Monad.Except (runExceptT)
import DaemonLink (builtExecutable, isolatedStoreEnvironment, noCachesConfig, withEmptyHome)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Either (fromRight, isLeft)
import Data.Foldable (traverse_)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import HttpFixture (Reply (..), httpResponse, withHttpServer)
import qualified Nix.Cli.Args as Cli
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.HostLink (ParentSteps (..), resolveHostPath)
import Nix.Eval.Policy (ForgeArchives (..), PathRules (..))
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Fetch.Input (InputContext (..), TreeRequirement (..), finalInput, narHashText)
import Nix.Fetch.Url (runChecked)
import Nix.Flake.Ref (FlakeRef, parseFlakeRef)
import Nix.Flake.Registry (RegistryEntry (..), readRegistry, registryEntry)
import Nix.Flake.Registry.Edit (addEntry, removeEntry, renderRegistry)
import Nix.Flake.Registry.File (editRegistryFile)
import Nix.Hash (sha256Digest)
import Nix.HostPath (hostPathText)
import Nix.Store.Tree (removeTree)
import qualified NovaCache.NAR as NAR
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (AppendMode), withBinaryFile)
import qualified System.Info as SI
import qualified System.OsPath as OP
import qualified System.Process as Proc
import Test.Harness (TestResult (..), andThen, assertEqual, fileUrlOf, forceRemoveIfExists, makeGitFixture, quickCheckPasses, runTest, runTestM, symlinksAvailable, tarDir, tarFile, urlPathOf)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | A context with flakes on, under POSIX paths.
flakesOn :: InputContext
flakesOn = InputContext (parseFeatures "flakes") PosixPaths TrustForgeArchives

-- | The flake a string refers to.
referenceTo :: ByteString -> Either Text FlakeRef
referenceTo = fst . runChecked . parseFlakeRef flakesOn RequireTree

-- | The entry that maps one string's flake to another's.
mapping :: ByteString -> ByteString -> Either Text RegistryEntry
mapping from to = registryEntry <$> referenceTo from <*> referenceTo to

-- | The registry file of the entries, or no bytes where one is refused.
written :: [Either Text RegistryEntry] -> ByteString
written entries = fromRight "" (renderRegistry =<< sequenceA entries)

-- | An entry that maps one input alone.
exactly :: RegistryEntry -> RegistryEntry
exactly entry = entry {reExact = True}

-- | Entries of a few inputs, so that many share one, mapped to references of
-- several schemes.
genEntry :: QC.Gen RegistryEntry
genEntry = do
  from <- QC.elements ["nixpkgs", "nixpkgs/unstable", "home", "path:/from", "github:o/r"]
  to <-
    QC.oneof
      [ ("github:owner/" <>) <$> genName,
        (\name dir -> "path:/" <> name <> "?dir=" <> dir) <$> genName <*> genName,
        (\name count -> "path:/" <> name <> "?revCount=" <> BC.pack (show (count :: Word))) <$> genName <*> QC.arbitrary,
        (\name -> "git+https://example.org/" <> name <> "?ref=main&shallow=1") <$> genName,
        pure "path:/a%20%C3%A9%22%5C"
      ]
  exact <- QC.arbitrary
  case mapping from to of
    Right entry -> pure entry {reExact = exact}
    Left _ -> QC.discard
  where
    genName = BC.pack <$> QC.listOf1 (QC.elements ['a' .. 'z'])

-- ---------------------------------------------------------------------------
-- Entries
-- ---------------------------------------------------------------------------

-- | Entries added and removed, and the bytes they are written as.
testRegistryEdit :: IO [Bool]
testRegistryEdit = do
  putStrLn "flake/registry-edit"
  readBack <- quickCheckPasses . QC.forAll (QC.listOf genEntry) $ \entries ->
    fmap (readRegistry flakesOn "r") (renderRegistry entries) QC.=== Right (entries, [])
  removesAdded <- quickCheckPasses . QC.forAll ((,) <$> genEntry <*> QC.listOf genEntry) $ \(entry, entries) ->
    removeEntry (reFrom entry) (addEntry entry entries) QC.=== removeEntry (reFrom entry) entries
  addsOnce <- quickCheckPasses . QC.forAll ((,) <$> genEntry <*> QC.listOf genEntry) $ \(entry, entries) ->
    addEntry entry (addEntry entry entries) QC.=== addEntry entry entries
  sequence
    [ runTest "a registry that is written reads back to its entries" readBack,
      runTest "removing an added entry leaves the others as they were, in their order" removesAdded,
      runTest "adding an entry twice is adding it once" addsOnce,
      runTest "an entry added goes last, in place of each one for the same input, and one for the input at a branch stays" $
        assertEqual
          "entries"
          (sequenceA [mapping "nixpkgs/unstable" "path:/b", mapping "home" "path:/c", mapping "nixpkgs" "path:/new"])
          (addEntry <$> mapping "nixpkgs" "path:/new" <*> sequenceA [mapping "nixpkgs" "path:/a", mapping "nixpkgs/unstable" "path:/b", exactly <$> mapping "nixpkgs" "path:/z", mapping "home" "path:/c"]),
      runTest "a file has its members in byte order, an entry's directory among its target's attributes, exact where it is, and no final line break" $
        assertEqual
          "bytes"
          (Right (BC.intercalate "\n" registryLines))
          (renderRegistry =<< sequenceA [exactly <$> mapping "other" "path:/other", mapping "nixpkgs" "github:NixOS/nixpkgs/nixos-20.03?dir=lib"]),
      runTest "a file of no entries has null for them" $
        assertEqual "bytes" (Right "{\n  \"flakes\": null,\n  \"version\": 2\n}") (renderRegistry []),
      runTest "an entry with a string that is not UTF-8 is refused in upstream's words" $
        assertEqual "refusal" (Left "[json.exception.type_error.316] invalid UTF-8 byte at index 2: 0xFF") (renderRegistry =<< sequenceA [mapping "x" "path:/a%FF"])
          `andThen` assertEqual "cut short" (Left "[json.exception.type_error.316] incomplete UTF-8 string; last byte: 0xC3") (renderRegistry =<< sequenceA [mapping "x" "path:/a%C3"])
    ]
  where
    registryLines =
      [ "{",
        "  \"flakes\": [",
        "    {",
        "      \"exact\": true,",
        "      \"from\": {",
        "        \"id\": \"other\",",
        "        \"type\": \"indirect\"",
        "      },",
        "      \"to\": {",
        "        \"path\": \"/other\",",
        "        \"type\": \"path\"",
        "      }",
        "    },",
        "    {",
        "      \"from\": {",
        "        \"id\": \"nixpkgs\",",
        "        \"type\": \"indirect\"",
        "      },",
        "      \"to\": {",
        "        \"dir\": \"lib\",",
        "        \"owner\": \"NixOS\",",
        "        \"ref\": \"nixos-20.03\",",
        "        \"repo\": \"nixpkgs\",",
        "        \"type\": \"github\"",
        "      }",
        "    }",
        "  ],",
        "  \"version\": 2",
        "}"
      ]

-- ---------------------------------------------------------------------------
-- Files
-- ---------------------------------------------------------------------------

-- | A registry file changed where it is.
testRegistryFile :: IO [Bool]
testRegistryFile = do
  putStrLn "flake/registry-file"
  base <- Dir.getTemporaryDirectory >>= Dir.canonicalizePath
  links <- symlinksAvailable
  let root = base </> "nova-nix-test-registry-file"
      file = root </> "made" </> "for it" </> "registry.json"
      shown = canonPathValue . T.pack
      editing edit path = OP.encodeFS path >>= runExceptT . editRegistryFile flakesOn edit
      adding from to path = either (pure . Left) (\entry -> editing (addEntry entry) path) (mapping from to)
      place path bytes = Dir.createDirectoryIfMissing True (takeDirectory path) *> BS.writeFile path bytes
      refusesOver label bytes reason =
        runTestM label $ do
          let broken = root </> "broken.json"
          place broken bytes
          outcome <- adding "new" "path:/new" broken
          kept <- BS.readFile broken
          pure $
            assertEqual "refusal" (Left ("not writing over a flake registry that was not read whole: " <> reason (shown broken))) outcome
              `andThen` assertEqual "bytes" bytes kept
  bracket_ (forceRemoveIfExists root *> Dir.createDirectoryIfMissing True root) (forceRemoveIfExists root) $
    sequence
      [ runTestM "a registry that is not there is made, with the directories above it, and nothing is left beside it" $ do
          outcome <- adding "a" "path:/a" file
          bytes <- BS.readFile file
          beside <- Dir.listDirectory (takeDirectory file)
          pure (assertEqual "outcome" (Right ()) outcome `andThen` assertEqual "bytes" (written [mapping "a" "path:/a"]) bytes `andThen` assertEqual "beside" ["registry.json"] beside),
        runTestM "the entries a registry holds stay when one is added" $ do
          outcome <- adding "b" "path:/b" file
          bytes <- BS.readFile file
          pure (assertEqual "outcome" (Right ()) outcome `andThen` assertEqual "bytes" (written [mapping "a" "path:/a", mapping "b" "path:/b"]) bytes),
        refusesOver "a file that is no JSON is not written over" "{\"version\": 2, \"flakes\": [" $ \path ->
          "cannot parse flake registry '" <> path <> "': [json.exception.parse_error.101] parse error at line 1, column 27: syntax error while parsing value - unexpected end of input; expected '[', '{', or a literal",
        refusesOver "a registry of another version is not written over" "{\"version\": 3, \"flakes\": []}" $ \path ->
          "cannot read flake registry '" <> path <> "': error: flake registry '" <> path <> "' has unsupported version 3",
        refusesOver "a registry with an entry that cannot be read after one that can is not written over" "{\"version\":2,\"flakes\":[{\"from\":{\"type\":\"indirect\",\"id\":\"a\"},\"to\":{\"type\":\"path\",\"path\":\"/a\"}},{\"from\":{\"id\":\"b\"},\"to\":{\"type\":\"path\",\"path\":\"/b\"}}]}" $ \path ->
          "cannot read flake registry '" <> path <> "': error: 'type' attribute to specify input scheme is required but not provided",
        refusesOver "a file with other members and no flakes is not written over as an empty registry" "{\"version\": 2, \"flake\": [{\"from\": 1}], \"x\": 1}" $ \path ->
          "cannot read flake registry '" <> path <> "': it has no 'flakes', but other members",
        runTestM "a file of a version alone is an empty registry" $ do
          let bare = root </> "bare.json"
          place bare "{\"version\": 2}"
          outcome <- adding "a" "path:/a" bare
          bytes <- BS.readFile bare
          pure (assertEqual "outcome" (Right ()) outcome `andThen` assertEqual "bytes" (written [mapping "a" "path:/a"]) bytes),
        runTestM "the entries of a file stay, and what else it holds does not" $ do
          let more = root </> "more.json"
          place more "{\"comment\": \"mine\", \"flakes\": [{\"exact\": true, \"from\": {\"type\": \"indirect\", \"id\": \"a\"}, \"note\": 1, \"to\": {\"type\": \"path\", \"path\": \"/a\"}}], \"version\": 2}"
          outcome <- adding "b" "path:/b" more
          bytes <- BS.readFile more
          pure (assertEqual "outcome" (Right ()) outcome `andThen` assertEqual "bytes" (written [exactly <$> mapping "a" "path:/a", mapping "b" "path:/b"]) bytes),
        runTestM "on Windows a file on a share is the one the system finds, by its path as it was given" $ do
          let onShare = ["\\\\server\\share\\registry.json", "//server/share/registry.json"]
          given <- traverse OP.encodeFS onShare
          found <- traverse (runExceptT . resolveHostPath ParentOfName) given
          pure (if SI.os == "mingw32" then assertEqual "found" [Right (hostPathText path, Just path) | path <- given] found else Pass),
        runTestM "a directory is no registry to write over" $ do
          outcome <- adding "a" "path:/a" root
          pure (assertEqual "refusal" (Left ("not writing over a flake registry that was not read whole: cannot read flake registry '" <> shown root <> "': error: file '" <> shown root <> "' is not a regular file")) outcome),
        runTestM "entries that cannot be written leave the file as it is" $ do
          before <- BS.readFile file
          outcome <- adding "c" "path:/c%FF" file
          after <- BS.readFile file
          pure (assertEqual "refused" True (isLeft outcome) `andThen` assertEqual "bytes" before after),
        if links
          then runTestM "a link's file is changed, and the link stays" $ do
            let target = root </> "dotfiles" </> "registry.json"
                link = root </> "linked.json"
            place target (written [mapping "a" "path:/a"])
            Dir.createFileLink target link
            outcome <- adding "b" "path:/b" link
            stays <- Dir.pathIsSymbolicLink link
            bytes <- BS.readFile target
            pure (assertEqual "outcome" (Right ()) outcome `andThen` assertEqual "a link" True stays `andThen` assertEqual "bytes" (written [mapping "a" "path:/a", mapping "b" "path:/b"]) bytes)
          else runTest "a link's file is changed, and the link stays (skipped: no symlinks here)" Pass,
        runTestM "a file that may not be written to is left as it is" $ do
          let kept = root </> "read-only.json"
          place kept (written [])
          permissions <- Dir.getPermissions kept
          Dir.setPermissions kept (Dir.setOwnerWritable False permissions)
          -- Root writes to it all the same.
          writable <- try (withBinaryFile kept AppendMode (const (pure ())))
          outcome <- adding "a" "path:/a" kept
          bytes <- BS.readFile kept
          pure $ case writable of
            Right () -> Pass
            Left (_ :: IOException) -> assertEqual "refused" (Left True) (first (("opening file \"" <> shown kept <> "\": ") `T.isPrefixOf`) outcome) `andThen` assertEqual "bytes" (written []) bytes
      ]

-- ---------------------------------------------------------------------------
-- Commands
-- ---------------------------------------------------------------------------

-- | The command line of each command on flake registries.
testRegistryArguments :: IO [Bool]
testRegistryArguments = do
  putStrLn "cli/registry-arguments"
  sequence
    [ runTest "each command takes its flake references, and the ones that change a registry a file" $
        assertEqual
          "commands"
          [ Right (Cli.CmdRegistry Cli.RegistryList),
            Right (Cli.CmdRegistry (Cli.RegistryAdd Nothing "a" "b")),
            Right (Cli.CmdRegistry (Cli.RegistryAdd (Just "r.json") "a" "b")),
            Right (Cli.CmdRegistry (Cli.RegistryRemove (Just "r.json") "a")),
            Right (Cli.CmdRegistry (Cli.RegistryRemove Nothing "a")),
            Right (Cli.CmdRegistry (Cli.RegistryPin Nothing "a" Nothing)),
            Right (Cli.CmdRegistry (Cli.RegistryPin (Just "r.json") "a" (Just "b"))),
            Right (Cli.CmdRegistry (Cli.RegistryResolve ["a", "b", "c"])),
            Right (Cli.CmdRegistry (Cli.RegistryResolve []))
          ]
          ( map
              asked
              [ ["list"],
                ["add", "a", "b"],
                ["add", "a", "--registry", "r.json", "b"],
                ["remove", "--registry", "other.json", "a", "--registry", "r.json"],
                ["remove", "--registry", "r.json", "--registry", "", "a"],
                ["pin", "a"],
                ["pin", "a", "b", "--registry", "r.json"],
                ["resolve", "a", "b", "c"],
                ["resolve"]
              ]
          ),
      runTest "too few references, too many and an unknown word or flag are refused" $
        assertEqual
          "refusals"
          [ Left "registry: expected a subcommand (list, add, remove, pin, resolve)",
            Left "unknown registry subcommand: pull (expected: list, add, remove, pin, resolve)",
            Left "registry list: unexpected argument 'a'",
            Left "registry add: name the flake reference to map and the one to map it to",
            Left "registry add: name the flake reference to map and the one to map it to",
            Left "registry remove: name one flake reference",
            Left "registry pin: name the flake reference to pin, and then the one to pin it to where that is another",
            Left "registry pin: name the flake reference to pin, and then the one to pin it to where that is another",
            Left "unknown registry resolve flag: --registry",
            Left "unknown registry add flag: --override-flake",
            Left "--override-flake requires two flake references",
            Left "--registry requires a value"
          ]
          (map asked [[], ["pull"], ["list", "a"], ["add", "a"], ["add", "a", "b", "c"], ["remove"], ["pin"], ["pin", "a", "b", "c"], ["resolve", "--registry", "r.json"], ["add", "a", "b", "--override-flake", "a", "b"], ["pin", "a", "--override-flake", "a"], ["add", "a", "b", "--registry"]])
    ]
  where
    asked = fmap Cli.optCommand . Cli.parseArgs . ("registry" :)

-- | The commands, through the binary.  No test reaches the network: the
-- global registry is a file, or a file URL.
testRegistryCLI :: IO [Bool]
testRegistryCLI = do
  putStrLn "cli/registry"
  base <- Dir.getTemporaryDirectory >>= Dir.canonicalizePath
  links <- symlinksAvailable
  let root = base </> "nova-nix-test-cli-registry"
      work = root </> "work"
      user = root </> "config" </> "nix" </> "registry.json"
      system = root </> "conf" </> "registry.json"
      global = root </> "global.json"
      userEntries = [mapping "nixpkgs" "github:NixOS/nixpkgs/nixos-20.03?dir=lib", mapping "mine" "path:/mine"]
      place path bytes = Dir.createDirectoryIfMissing True (takeDirectory path) *> BS.writeFile path bytes
      shown = T.unpack . canonPathValue . T.pack
      globalFile = "flake-registry = " <> global <> "\n"
      flakes = "experimental-features = flakes\n"
  ambient <- withEmptyHome root <$> isolatedStoreEnvironment root
  exe <- builtExecutable
  let environment config =
        [("NIX_CONFIG", noCachesConfig <> "sandbox = false\n" <> config), ("XDG_CONFIG_HOME", root </> "config"), ("NIX_CONF_DIR", root </> "conf")]
          ++ filter ((`notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "NIX_CONF_DIR"]) . fst) ambient
      runUnder config args = do
        (code, out, err) <- Proc.readCreateProcessWithExitCode ((Proc.proc exe ("registry" : args)) {Proc.env = Just (environment config), Proc.cwd = Just work}) ""
        pure (code, lines (filter (/= '\r') out), lines (filter (/= '\r') err))
      run = runUnder (flakes <> globalFile)
      -- What an evaluation reads of the file "here" of the flake an ID names.
      reading config name = do
        let asked = ["eval", "--store", root </> "store", "-I", "it=flake:" <> name, "--expr", "builtins.readFile <it/here>"]
        (code, out, _) <- Proc.readCreateProcessWithExitCode ((Proc.proc exe asked) {Proc.env = Just (environment config), Proc.cwd = Just work}) ""
        pure (code, filter (`notElem` ("\r\n" :: String)) out)
      quiet = (ExitSuccess, [], [])
      -- A flake at a path, last modified at a time of its own.
      leafTree = root </> "pinned"
      leafUrl = "path:" <> T.unpack (urlPathOf leafTree)
      leaf = TE.encodeUtf8 (T.pack (shown leafTree))
      pin arguments = run (["pin", "--store", root </> "store"] ++ arguments)
      notLocked = "warning: flake '" <> leafUrl <> "?lastModified=1700000000' is not locked"
      servedTree = BL.toStrict (Tar.write [tarDir "leaf", tarFile "leaf/here" "served"])
      -- A Git repository for one test: its URL, and a commit of a file.
      repository = root </> "repository"
      withRepository test = test ("git+" <> T.unpack (fileUrlOf repository)) (\content -> void (makeGitFixture repository [("here", content)])) `finally` removeTree repository
      pinned from to = (\entry -> entry {reTo = finalInput (reTo entry)}) <$> mapping from to
      -- Each test starts from the same three registries.
      expecting label steps = runTestM ("CLI " <> label) $ do
        place user (written userEntries)
        place system (written [mapping "mine" "path:/hidden", mapping "machine" "git+https://example.org/r?ref=main"])
        place global (written [mapping "global" "github:o/r", mapping "alias" "global/v1"])
        place (leafTree </> "here") "here"
        traverse_ (`Dir.setModificationTime` posixSecondsToUTCTime 1700000000) [leafTree </> "here", leafTree]
        steps
      prints label args expected = expecting label (assertEqual label (ExitSuccess, expected, []) <$> run args)
      refuses label args message = expecting label (assertEqual label (ExitFailure 1, [], ["error: " <> message]) <$> run args)
      systemAndGlobal = ["system flake:mine path:/hidden", "system flake:machine git+https://example.org/r?ref=main", "global flake:global github:o/r", "global flake:alias flake:global/v1"]
  bracket_ (forceRemoveIfExists root *> Dir.createDirectoryIfMissing True work) (forceRemoveIfExists root) $
    sequence
      [ prints "registry list prints each registry's entries, in the order they are consulted" ["list"] $
          ["user   flake:nixpkgs github:NixOS/nixpkgs/nixos-20.03?dir=lib", "user   flake:mine path:/mine"] ++ systemAndGlobal,
        expecting "registry add maps a reference in the user's registry, in place of what it was mapped to" $ do
          outcome <- run ["add", "nixpkgs", "path:/new?dir=sub"]
          bytes <- BS.readFile user
          pure (assertEqual "outcome" quiet outcome `andThen` assertEqual "bytes" (written [mapping "mine" "path:/mine", mapping "nixpkgs" "path:/new?dir=sub"]) bytes),
        expecting "registry remove takes out what maps a reference, and succeeds where nothing does" $ do
          removed <- run ["remove", "nixpkgs"]
          once <- BS.readFile user
          again <- run ["remove", "nixpkgs"]
          twice <- BS.readFile user
          pure $
            assertEqual "outcomes" [quiet, quiet] [removed, again]
              `andThen` assertEqual "bytes" [written [mapping "mine" "path:/mine"], written [mapping "mine" "path:/mine"]] [once, twice],
        prints
          "registry resolve prints what each reference names, its branch kept, one entry leading to another"
          ["resolve", "nixpkgs/x", "mine", "machine", "alias", "path:/direct"]
          ["github:NixOS/nixpkgs/x?dir=lib", "path:/mine", "git+https://example.org/r?ref=main", "github:o/r/v1", "path:/direct"],
        expecting "registry resolve prints what comes before a reference that is refused" $
          assertEqual "outcome" (ExitFailure 1, ["path:/mine"], ["error: cannot find flake 'flake:absent' in the flake registries"]) <$> run ["resolve", "mine", "absent", "global"],
        expecting "a relative file is the working directory's, and keeps the entries it has" $ do
          outcomes <- traverse run [["add", "--registry", "bare.json", "a", "path:/a"], ["add", "--registry", "bare.json", "b", "path:/b"], ["add", "--registry", "./below/it.json", "a", "path:/a"], ["add", "--registry", "./below/it.json", "b", "path:/b"], ["remove", "--registry", "bare.json", "a"]]
          files <- traverse (BS.readFile . (work </>)) ["bare.json", "below" </> "it.json"]
          kept <- BS.readFile user
          pure $
            assertEqual "outcomes" (replicate 5 quiet) outcomes
              `andThen` assertEqual "files" [written [mapping "b" "path:/b"], written [mapping "a" "path:/a", mapping "b" "path:/b"]] files
              `andThen` assertEqual "the user's" (written userEntries) kept,
        if links
          then expecting "a relative link's file is changed, and the link stays" $ do
            let target = work </> "dotfiles" </> "registry.json"
            place target (written [mapping "a" "path:/a"])
            Dir.createFileLink target (work </> "linked.json")
            outcome <- run ["add", "--registry", "linked.json", "b", "path:/b"]
            stays <- Dir.pathIsSymbolicLink (work </> "linked.json")
            bytes <- BS.readFile target
            pure (assertEqual "outcome" quiet outcome `andThen` assertEqual "a link" True stays `andThen` assertEqual "bytes" (written [mapping "a" "path:/a", mapping "b" "path:/b"]) bytes)
          else runTest "a relative link's file is changed, and the link stays (skipped: no symlinks here)" Pass,
        if links && SI.os /= "mingw32"
          then expecting "a .. after a link is taken from where the link leads, as another program takes it" $ do
            let far = root </> "far"
            Dir.createDirectoryIfMissing True (far </> "inner")
            place (far </> "registry.json") (written [mapping "far" "path:/far"])
            place (work </> "registry.json") (written [mapping "near" "path:/near"])
            Dir.createDirectoryLink (far </> "inner") (work </> "aside")
            outcome <- run ["add", "--registry", "aside/../registry.json", "a", "path:/a"]
            files <- traverse BS.readFile [far </> "registry.json", work </> "registry.json"]
            pure (assertEqual "outcome" quiet outcome `andThen` assertEqual "files" [written [mapping "far" "path:/far", mapping "a" "path:/a"], written [mapping "near" "path:/near"]] files)
          else runTest "a .. after a link is taken from where the link leads (skipped: not so here)" Pass,
        expecting "a user's registry that is broken is not written over, and a list warns of it" $ do
          place user "{\"version\": 2, \"flakes\": ["
          added <- run ["add", "a", "path:/a"]
          removed <- run ["remove", "a"]
          listed <- run ["list"]
          bytes <- BS.readFile user
          let broken = "cannot parse flake registry '" <> shown user <> "': [json.exception.parse_error.101] parse error at line 1, column 27: syntax error while parsing value - unexpected end of input; expected '[', '{', or a literal"
              refused = (ExitFailure 1, [], ["error: not writing over a flake registry that was not read whole: " <> broken])
          pure $
            assertEqual "changes" [refused, refused] [added, removed]
              `andThen` assertEqual "list" (ExitSuccess, systemAndGlobal, ["warning: " <> broken]) listed
              `andThen` assertEqual "bytes" "{\"version\": 2, \"flakes\": [" bytes,
        refuses "a relative path is refused as upstream refuses it" ["add", "a", "./a"] "flake reference './a' is not an absolute path",
        refuses "a reference with a fragment is refused" ["resolve", "nixpkgs#hello"] "unexpected fragment 'hello' in flake reference 'nixpkgs#hello'",
        expecting "a flake ID needs the flakes feature, which a flag turns on for one run" $ do
          without <- runUnder "" ["add", "a", "path:/a"]
          kept <- BS.readFile user
          with <- runUnder "" ["add", "--extra-experimental-features", "flakes", "a", "path:/a"]
          changed <- BS.readFile user
          pure $
            assertEqual "without" (ExitFailure 1, [], ["error: experimental Nix feature 'flakes' is disabled; add '--extra-experimental-features flakes' to enable it"]) without
              `andThen` assertEqual "kept" (written userEntries) kept
              `andThen` assertEqual "with" quiet with
              `andThen` assertEqual "changed" (written (userEntries ++ [mapping "a" "path:/a"])) changed,
        expecting "a global registry at a URL is downloaded" $ do
          place user (written [])
          place system (written [])
          downloaded <- runUnder (flakes <> "flake-registry = " <> T.unpack (fileUrlOf global) <> "\n") ["list"]
          pure (assertEqual "downloaded" (ExitSuccess, ["global flake:global github:o/r", "global flake:alias flake:global/v1"], []) downloaded),
        expecting "a global registry at a URL is kept, for the commands and a search path entry alike, and used past its time when it cannot be downloaded" $ do
          place user (written [])
          place system (written [])
          let served = root </> "served.json"
              tree = root </> "leaf"
              url = T.unpack (fileUrlOf served)
              configured ttl = flakes <> "flake-registry = " <> url <> "\ntarball-ttl = " <> ttl <> "\n"
              entries = ["global flake:leaf path:" <> T.unpack (urlPathOf tree)]
              looksUp ttl = reading (configured ttl) "leaf"
          place (tree </> "here") "found"
          place served (written [mapping "leaf" ("path:" <> TE.encodeUtf8 (T.pack (shown tree)))])
          -- The entry's download is what the command after it goes by.
          found <- looksUp "3600"
          Dir.removeFile served
          kept <- runUnder (configured "3600") ["list"]
          (code, out, said) <- runUnder (configured "0") ["list"]
          again <- looksUp "3600"
          pure $
            assertEqual "looked up" (ExitSuccess, "\"found\"") found
              `andThen` assertEqual "kept" (ExitSuccess, entries, []) kept
              `andThen` assertEqual "past its time" (ExitSuccess, entries, [(True, True)]) (code, out, [(("warning: unable to download '" <> url <> "': ") `isPrefixOf` line, "; using cached version" `isSuffixOf` line) | line <- said])
              `andThen` assertEqual "looked up again" (ExitSuccess, "\"found\"") again,
        expecting "registry pin maps a reference to what it names now, and says of a path that it is not locked" $ do
          place user (written [mapping "nixpkgs" "path:/other", mapping "leaf" ("path:" <> leaf)])
          outcome <- pin ["leaf"]
          bytes <- BS.readFile user
          resolved <- run ["resolve", "leaf"]
          pure $
            assertEqual "outcome" (ExitSuccess, [], [notLocked]) outcome
              `andThen` assertEqual "bytes" (written [mapping "nixpkgs" "path:/other", pinned "leaf" ("path:" <> leaf <> "?lastModified=1700000000")]) bytes
              `andThen` assertEqual "resolved" (ExitSuccess, [leafUrl <> "?lastModified=1700000000"], []) resolved,
        expecting "registry pin takes another reference to pin to, and a registry file, whose other entries stay" $ do
          place (work </> "pins.json") (written [exactly <$> mapping "mine" "path:/mine", mapping "to" "path:/old"])
          outcome <- pin ["--registry", "pins.json", "to", leafUrl]
          bytes <- BS.readFile (work </> "pins.json")
          kept <- BS.readFile user
          pure $
            assertEqual "outcome" (ExitSuccess, [], [notLocked]) outcome
              `andThen` assertEqual "bytes" (written [exactly <$> mapping "mine" "path:/mine", pinned "to" ("path:" <> leaf <> "?lastModified=1700000000")]) bytes
              `andThen` assertEqual "the user's" (written userEntries) kept,
        expecting "registry pin keeps the directory of the flake it finds, wherever that is named" $ do
          place user (written [mapping "held" ("path:" <> leaf <> "?dir=sub")])
          let into = "path:" <> leaf <> "?dir=sub&lastModified=1700000000"
          outcomes <- traverse pin [["held"], ["given", leafUrl <> "?dir=sub"], ["flake:own?dir=sub", leafUrl]]
          bytes <- BS.readFile user
          pure $
            assertEqual "outcomes" (replicate 3 (ExitSuccess, [], [notLocked])) outcomes
              `andThen` assertEqual "bytes" (written [pinned "held" into, pinned "given" into, pinned "own" into]) bytes,
        expecting "registry pin with one reference and a file writes there what the registries map it to" $ do
          place user (written [mapping "leaf" ("path:" <> leaf)])
          place (work </> "pins.json") (written [mapping "leaf" "path:/old", mapping "only" ("path:" <> leaf)])
          outcomes <- traverse (pin . (["--registry", "pins.json"] ++)) [["leaf"], ["only"]]
          bytes <- BS.readFile (work </> "pins.json")
          kept <- BS.readFile user
          pure $
            assertEqual "outcomes" [(ExitSuccess, [], [notLocked]), (ExitFailure 1, [], ["error: cannot find flake 'flake:only' in the flake registries"])] outcomes
              `andThen` assertEqual "bytes" (written [mapping "only" ("path:" <> leaf), pinned "leaf" ("path:" <> leaf <> "?lastModified=1700000000")]) bytes
              `andThen` assertEqual "the user's" (written [mapping "leaf" ("path:" <> leaf)]) kept,
        expecting "a pinned Git repository is read at its commit after a later one, and pinning it again does not move it" . withRepository $ \url commit -> do
          commit "one"
          outcome <- pin ["repo", url]
          entry <- BS.readFile user
          commit "two"
          found <- reading (flakes <> globalFile) "repo"
          again <- pin ["repo"]
          entryAgain <- BS.readFile user
          moved <- pin ["repo", url]
          foundMoved <- reading (flakes <> globalFile) "repo"
          pure $
            assertEqual "outcomes" [quiet, quiet, quiet] [outcome, again, moved]
              `andThen` assertEqual "read" (ExitSuccess, "\"one\"") found
              `andThen` assertEqual "bytes" entry entryAgain
              `andThen` assertEqual "read once it is moved" (ExitSuccess, "\"two\"") foundMoved,
        expecting "a Git work tree with changes is not locked, goes on naming what is there, and is refused after a commit" . withRepository $ \url commit -> do
          commit "one"
          BS.writeFile (repository </> "here") "changed"
          (code, _, said) <- pin ["repo", url]
          found <- reading (flakes <> globalFile) "repo"
          -- What tells the trees apart is the second they were committed in.
          threadDelay 1100000
          commit "two"
          refused <- reading (flakes <> globalFile) "repo"
          pure $
            assertEqual "code" ExitSuccess code
              `andThen` assertEqual "said" [True, True] (zipWith isSuffixOf ["' is dirty", "' is not locked"] said)
              `andThen` assertEqual "lines" 2 (length said)
              `andThen` assertEqual "read" (ExitSuccess, "\"changed\"") found
              `andThen` assertEqual "read after a commit" (ExitFailure 1, "") refused,
        expecting "registry pin takes what --override-flake says a reference is, and writes nothing else of it" $ do
          outcome <- pin ["leaf", "--override-flake", "leaf", leafUrl]
          bytes <- BS.readFile user
          pure $
            assertEqual "outcome" (ExitSuccess, [], [notLocked]) outcome
              `andThen` assertEqual "bytes" (written (userEntries ++ [pinned "leaf" ("path:" <> leaf <> "?lastModified=1700000000")])) bytes,
        expecting "a flake that is pinned is not asked for again" $
          withHttpServer (\_ _ -> Send (httpResponse "200 OK" servedTree)) $ \server requests _ -> do
            let config = flakes <> globalFile <> "tarball-ttl = 0\n"
                again arguments = runUnder config (["pin", "--store", root </> "store"] ++ arguments)
            once <- again ["served", T.unpack server <> "/leaf.tar"]
            entry <- BS.readFile user
            asked <- length <$> requests
            second <- again ["served"]
            entryAgain <- BS.readFile user
            askedThen <- length <$> requests
            found <- reading config "served"
            pure $
              assertEqual "outcomes" [quiet, quiet] [once, second]
                `andThen` assertEqual "requests" (1, 1) (asked, askedThen)
                `andThen` assertEqual "bytes" entry entryAgain
                `andThen` assertEqual "read" (ExitSuccess, "\"served\"") found,
        expecting "registry pin gives a file the hash that locks it" $ do
          place (root </> "served.txt") "served"
          let url = "file+" <> fileUrlOf (root </> "served.txt")
              hash = narHashText (sha256Digest (NAR.serialise (NAR.NarRegular False "served")))
          outcome <- pin ["file", T.unpack url]
          bytes <- BS.readFile user
          pure $
            assertEqual "outcome" quiet outcome
              `andThen` assertEqual "its hash" True (("\"narHash\": \"" <> hash <> "\"") `BS.isInfixOf` bytes),
        expecting "a pinned path goes on naming what is there" $ do
          _ <- pin ["leaf", leafUrl]
          BS.writeFile (leafTree </> "here") "changed"
          found <- reading (flakes <> globalFile) "leaf"
          pure (assertEqual "read" (ExitSuccess, "\"changed\"") found),
        expecting "a flake that is not found or cannot be fetched is not pinned, and the file stays" $ do
          absent <- pin ["absent"]
          (code, out, said) <- pin ["mine", "path:" <> T.unpack (urlPathOf (root </> "none"))]
          (wrong, _, _) <- pin ["mine", leafUrl <> "?narHash=sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="]
          kept <- BS.readFile user
          pure $
            assertEqual "absent" (ExitFailure 1, [], ["error: cannot find flake 'flake:absent' in the flake registries"]) absent
              `andThen` assertEqual "none there" (ExitFailure 1, [], True) (code, out, any ("error:" `isPrefixOf`) said)
              `andThen` assertEqual "of another hash" (ExitFailure 102) wrong
              `andThen` assertEqual "bytes" (written userEntries) kept,
        expecting "a global registry that cannot be downloaded fails a list before it prints, and no command that does not read it" $ do
          let absent = runUnder (flakes <> "flake-registry = " <> T.unpack (fileUrlOf (root </> "absent.json")) <> "\n")
          (listCode, listed, listSaid) <- absent ["list"]
          (resolveCode, resolved, resolveSaid) <- absent ["resolve", "mine"]
          others <- traverse absent [["resolve"], ["add", "a", "path:/a"], ["remove", "a"]]
          pure $
            assertEqual "list" (ExitFailure 1, []) (listCode, listed)
              `andThen` assertEqual "resolve" (ExitFailure 1, []) (resolveCode, resolved)
              `andThen` assertEqual "said" (listSaid, [True]) (resolveSaid, map (("error: unable to download '" <> T.unpack (fileUrlOf (root </> "absent.json")) <> "': ") `isPrefixOf`) listSaid)
              `andThen` assertEqual "others" [quiet, quiet, quiet] others
      ]
