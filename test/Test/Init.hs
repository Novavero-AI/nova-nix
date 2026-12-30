-- | @nova-nix init@: the build tool it finds, the Rust recipe it writes or
-- refuses, what it makes of the package set's answer for a CMake project, the
-- pin of the set, the Nix source it writes, and the files it leaves, the
-- package set served by the loopback fixture.
module Test.Init
  ( testInitPure,
    testInitIO,
    folderOfFiles,
    listingOf,
  )
where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Archive.Tar.Entry as TarEntry
import qualified Codec.Compression.GZip as GZip
import Control.Exception (IOException, displayException, try)
import Control.Monad (when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (toLower)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (fromRight)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import HttpFixture (FixtureRequest (..), Reply (..), httpResponse, withRefusingPort, withRequestServer)
import qualified Nix.Cli.Args as Cli
import Nix.Eval.DirEntry (NodeKind (..))
import Nix.Eval.Types (NixValue (..), mkStr)
import Nix.Hash (bytesToHexText, rawHashWithAlgo, sha256Hex)
import Nix.Host (Host (..), currentHost)
import Nix.Http (TransferPolicy (..), defaultTransferPolicy)
import Nix.Init (InitOptions (..), Initialised (..), Overwrite (..), Pin (..), detect, initProject, initialisedLines, onNetworkShare, pinnedBranch, projectFolder, renderDefaultNix, setCommit)
import Nix.Init.GitRefs (branchCommit, isDefaultBranch, readRefs, tagCommit)
import Nix.Init.Recipe (Above (..), Detector (..), Draft (..), Folder (..), Recipe (..), RecipeSource (..), definition, fileAlgorithms, nixString, shellWord, storeName, textLines)
import Nix.Json (Json (..), renderJson)
import Nix.Parser (parseNix, parseResult)
import Nix.Store.Path (validStorePathName)
import qualified System.Directory as Dir
import System.FilePath (takeDirectory, (</>))
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, assertEval, assertRight, evalNix, evalNixIOStore, evalNixIOStoreDir, forceRemoveIfExists, quickly, runTest, runTestM, symlinksAvailable, testBaseDir, testLogger, testOrigin)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

cratesIo :: Text
cratesIo = "registry+https://github.com/rust-lang/crates.io-index"

manifest :: Text
manifest = "[package]\nname = \"hello\"\nversion = \"1.2.3\"\n\n[dependencies]\nitoa = \"1\"\n"

lock :: Text
lock = lockOf [crate "itoa" "1.0.0" (Just cratesIo) (Just "abc"), crate "hello" "1.2.3" Nothing Nothing]

lockOf :: [Text] -> Text
lockOf crates = "version = 4\n\n" <> T.intercalate "\n" crates

crate :: Text -> Text -> Maybe Text -> Maybe Text -> Text
crate name version source checksum =
  T.unlines $
    ["[[package]]", "name = \"" <> name <> "\"", "version = \"" <> version <> "\""]
      <> maybe [] (\from -> ["source = \"" <> from <> "\""]) source
      <> maybe [] (\sum' -> ["checksum = \"" <> sum' <> "\""]) checksum
      <> ["dependencies = [", " \"other\",", "]"]

-- | A project's files, and the manifests of the folders above it.
data Project = Project
  { projectFiles :: Map.Map FilePath ByteString,
    projectAbove :: [Above]
  }

holding :: [(FilePath, Text)] -> Project
holding files = Project (Map.fromList [(path, TE.encodeUtf8 text) | (path, text) <- files]) []

-- | A ref listing in the packets Git's smart HTTP protocol sends.
listingOf :: [ByteString] -> ByteString
listingOf refs = packet "# service=git-upload-pack\n" <> "0000" <> BS.concat (map packet refs) <> "0000"
  where
    packet body = BC.pack (hex4 (BS.length body + 4)) <> body
    hex4 n = [BC.index "0123456789abcdef" ((n `div` (16 ^ place)) `mod` 16) | place <- [3 :: Int, 2, 1, 0]]

-- | A folder of this name that holds these files, by their paths, as Windows
-- reads it, whatever the case of a name.
folderOfFiles :: (Applicative m) => Text -> Map.Map FilePath ByteString -> Folder m
folderOfFiles name files =
  Folder
    { folderName = name,
      folderFile = \path -> pure (Map.lookup (map toLower path) (Map.mapKeys (map toLower) files)),
      folderEntries = pure . entries,
      folderKind = \path ->
        pure $
          if Map.member (map toLower path) (Map.mapKeys (map toLower) files)
            then Just RegularNode
            else if null (entries path) then Nothing else Just DirectoryNode,
      folderAbove = \_ -> pure []
    }
  where
    entries directory =
      nubOrd [takeWhile (/= '/') (drop (length prefix) path) | path <- Map.keys files, map toLower prefix `isPrefixOf` map toLower path]
      where
        prefix
          | null directory || "/" `isSuffixOf` directory = directory
          | otherwise = directory <> "/"

-- | A project of a manifest and a lock, with these files in @src@.
project :: [FilePath] -> Maybe Text -> Maybe Text -> Project
project sources cargoToml cargoLock =
  holding $
    [("Cargo.toml", text) | Just text <- [cargoToml]]
      <> [("Cargo.lock", text) | Just text <- [cargoLock]]
      <> [("src/" <> source, "") | source <- sources]

-- | A project of these files with its lock.
locked :: [(FilePath, Text)] -> Project
locked files = holding (("Cargo.lock", lock) : files)

-- | The project below a folder whose manifest is this one.
below :: Text -> Text -> Project -> Project
below path cargoToml input = input {projectAbove = [Above "/repo" (T.splitOn "/" path) (TE.encodeUtf8 cargoToml)]}

-- | A package of this name, with these lines after its table.
package :: Text -> Text -> Text
package name rest = "[package]\nname = \"" <> name <> "\"\n" <> rest

folderOf :: Project -> Folder Identity
folderOf input = (folderOfFiles "my folder.d" (projectFiles input)) {folderAbove = \_ -> pure (projectAbove input)}

cargoRecipe :: Project -> Either Text Recipe
cargoRecipe input =
  detect (== "Cargo.toml") >>= \detector -> case detectorRecipe detector of
    FromFiles draftOf -> draftRecipe <$> runIdentity (draftOf (folderOf input))
    FromLooks _ -> Left "is not for a Rust project"

-- | The name and version a manifest gives, as the recipe says them.
found :: Text -> Either Text Text
found cargoToml = recipeFound <$> cargoRecipe (project ["main.rs"] (Just cargoToml) (Just lock))

assertFound :: Text -> Text -> TestResult
assertFound expected cargoToml = assertEqual cargoToml (Right ("a Rust project, " <> expected)) (found cargoToml)

-- | A refusal whose message holds each of the words.
assertRefused :: [Text] -> Project -> TestResult
assertRefused words' input = case cargoRecipe input of
  Left message
    | all (`T.isInfixOf` message) words' -> Pass
    | otherwise -> Fail ("refused as: " <> message)
  Right recipe -> Fail ("not refused: " <> recipeFound recipe)

assertWritten :: Project -> TestResult
assertWritten input = either (Fail . ("refused: " <>)) (const Pass) (cargoRecipe input)

-- | A project whose lock has one crate, from the source given.
dependingOn :: Text -> Project
dependingOn source = project ["main.rs"] (Just manifest) (Just (lockOf [crate "dep" "0.1.0" (Just source) Nothing]))

-- | A refusal of a crate from the source given that names both.
assertRefusesSource :: Text -> TestResult
assertRefusesSource source = assertRefused ["the crate dep 0.1.0 comes from " <> source <> ", and only"] (dependingOn source)

pin :: Pin
pin = Pin "https://example.org/archive/0.tar.gz" "sha256-B949ZQra9EqY2izZCHynrFNiBs3d9J3QvTm7MUir84Q="

commit, otherCommit :: ByteString
commit = "826c282bd4c5cedc2078523ffd817e3529387d1e"
otherCommit = "3191ca881b7b7bb1800072e1c9136fab5a466a00"

listing :: ByteString
listing =
  listingOf
    [ otherCommit <> " HEAD\0multi_ack symref=HEAD:refs/heads/main\n",
      otherCommit <> " refs/heads/nova-pkgs-unstable-next\n",
      commit <> " refs/heads/nova-pkgs-unstable\n",
      otherCommit <> " refs/tags/nova-pkgs-unstable\n"
    ]

-- ---------------------------------------------------------------------------
-- Pure
-- ---------------------------------------------------------------------------

testInitPure :: IO [Bool]
testInitPure = do
  putStrLn "init:"
  sequence
    [ runTest "a folder of no known build tool is told which files are looked for" $
        assertEqual "message" (Left "no project of a build tool nova-nix knows; it looks for Cargo.toml (Rust), CMakeLists.txt (CMake)") (detectorProject <$> detect (const False))
          `andThen` assertEqual "CMake" (Right "CMake") (detectorProject <$> detect (== "CMakeLists.txt"))
          `andThen` assertEqual "both" (Right "Rust") (detectorProject <$> detect (const True)),
      runTest "name and version are the package's" $ assertFound "hello 1.2.3" manifest,
      runTest "a package with no version is 0.0.0" $ assertFound "hello 0.0.0" "[package]\nname = \"hello\"\n",
      runTest "a package takes the workspace's version" $
        assertFound "hello 4.5.6" "[package]\nname = \"hello\"\nversion.workspace = true\n[workspace.package]\nversion = \"4.5.6\"\n"
          `andThen` assertFound "hello 4.5.6" "[workspace.package]\nversion = \"4.5.6\"\n[package]\nname = \"hello\"\nversion = { workspace = true }\n",
      runTest "a workspace with no package is named for its folder" $
        let named expected cargoToml =
              assertEqual cargoToml (Right ("a Rust project, " <> expected)) $
                recipeFound <$> cargoRecipe (locked [("Cargo.toml", cargoToml), ("a/Cargo.toml", package "a" ""), ("a/src/main.rs", "")])
         in named "my-folder.d 0.0.0" "[workspace]\nmembers = [\"a\"]\n"
              `andThen` named "my-folder.d 2.0.0" "[workspace]\nmembers = [\n  \"a\",\n]\n[workspace.package]\nversion = \"2.0.0\"\n",
      runTest "a name no store path holds is made one" $
        assertFound "caf-x 1.0.0+b" "[package]\nname = \"caf\\u00e9 x\"\nversion = \"1.0.0+b\"\n",
      runTest "CRLF line endings, a byte order mark and comments on headers are read" $
        assertFound "hello 1.2.3" (T.replace "\n" "\r\n" manifest)
          `andThen` assertFound "hello 1.2.3" ("\xFEFF" <> manifest)
          `andThen` assertFound "hello 1.2.3" "[package] # the package\nname = \"hello\" # its name\nversion = \"1.2.3\"\n[[bin]] # a program\nname = \"x\"\n",
      runTest "a manifest that names nothing is refused" $
        assertRefused ["neither"] (project [] (Just "[dependencies]\n") (Just lock))
          `andThen` assertRefused ["has no name"] (project [] (Just "[package]\nversion = \"1\"\n") (Just lock))
          `andThen` assertRefused ["name", "not a string"] (project [] (Just "[package]\nname = 3\n") (Just lock))
          `andThen` assertRefused ["version", "not a string"] (project [] (Just "[package]\nname = \"a\"\nversion = 3\n") (Just lock))
          `andThen` assertRefused ["[workspace.package]"] (project [] (Just "[package]\nname = \"a\"\nversion.workspace = true\n") (Just lock))
          `andThen` assertRefused ["Cargo.toml cannot be read as TOML"] (project [] (Just "[package\n") (Just lock))
          `andThen` assertRefused ["not valid UTF-8"] ((holding []) {projectFiles = Map.fromList [("Cargo.toml", "\xff")]}),
      runTest "a project with no lock is told how to write one" $
        assertRefused ["Cargo.lock is missing", "cargo generate-lockfile"] (project ["main.rs"] (Just manifest) Nothing),
      runTest "a crate from a git repository is taken by its commit" $
        assertWritten (dependingOn "git+https://example.org/dep#0123456789abcdef0123456789abcdef01234567")
          `andThen` assertWritten (dependingOn "git+https://example.org/dep?branch=feature%2Fx#0123456789abcdef0123456789abcdef01234567")
          `andThen` assertWritten (dependingOn "git+https://example.org/dep?tag=v1#0123456789abcdef0123456789abcdef01234567")
          `andThen` assertWritten (dependingOn "git+https://example.org/dep?rev=0123456#0123456789abcdef0123456789abcdef01234567"),
      runTest "a crate from a git repository the package set does not take is refused" $
        assertRefusesSource "git+https://example.org/dep"
          `andThen` assertRefusesSource "git+https://example.org/dep#"
          `andThen` assertRefusesSource "git+https://example.org/dep#main"
          `andThen` assertRefusesSource "git+https://example.org/dep#0123456789ABCDEF0123456789ABCDEF01234567"
          `andThen` assertRefusesSource "git+#0123456789abcdef0123456789abcdef01234567"
          `andThen` assertRefusesSource "git+?branch=main#0123456789abcdef0123456789abcdef01234567"
          `andThen` assertRefusesSource "git+https://example.org/dep?branch=#0123456789abcdef0123456789abcdef01234567"
          `andThen` assertRefusesSource "git+https://example.org/dep?path=x#0123456789abcdef0123456789abcdef01234567",
      runTest "a crate from another registry is named with where it comes from" $
        assertRefusesSource "registry+https://example.org/index"
          `andThen` assertRefusesSource "sparse+https://example.org/index/",
      runTest "a crates.io crate with no checksum is refused" $
        assertRefused ["dep 0.1.0", "no checksum"] (project ["main.rs"] (Just manifest) (Just (lockOf [crate "dep" "0.1.0" (Just cratesIo) Nothing]))),
      runTest "a lock of the project's own crates alone, or of none, is written for" $
        assertWritten (project ["main.rs"] (Just manifest) (Just "version = 4\n"))
          `andThen` assertWritten (project ["main.rs"] (Just manifest) (Just (lockOf [crate "hello" "1.2.3" Nothing Nothing]))),
      runTest "a lock with no checksum is told what repairs it" $
        assertRefused ["cargo update --workspace"] (project ["main.rs"] (Just manifest) (Just (lockOf [crate "dep" "0.1.0" (Just cratesIo) Nothing]))),
      runTest "a package that is a library alone is refused" $
        assertRefused ["hello is a library"] (project ["lib.rs"] (Just manifest) (Just lock))
          `andThen` assertRefused ["hello is a library"] (project [] (Just (manifest <> "[lib]\n")) (Just lock))
          `andThen` assertRefused ["hello is a library"] (project ["lib.rs"] (Just (manifest <> "[workspace]\n")) Nothing),
      runTest "a package with no target is refused" $
        assertRefused ["hello has no target"] (project [] (Just manifest) (Just lock))
          `andThen` assertRefused ["hello has no target"] (project ["main.rs"] (Just (manifest <> "[[example]]\nname = \"e\"\n")) (Just lock) `withoutFile` "src/main.rs")
          `andThen` assertRefused ["hello has no target"] (project ["main.rs"] (Just (package "hello" "autobins = false\n")) (Just lock))
          `andThen` assertRefused ["hello has no target"] (project ["bin/notes.txt", "bin/shared/util.rs"] (Just manifest) (Just lock)),
      runTest "a library root is refused when only a member has a program"
        $ assertRefused ["hello alone", "default-members = [\"crates/cli\"]"]
        $ locked
          [ ("Cargo.toml", manifest <> "[workspace]\nmembers = [\"crates/*\"]\n"),
            ("src/lib.rs", ""),
            ("crates/cli/Cargo.toml", package "cli" ""),
            ("crates/cli/src/main.rs", "")
          ],
      runTest "a workspace of libraries alone is refused"
        $ assertRefused ["no package of this workspace has a program"]
        $ locked [("Cargo.toml", "[workspace]\nmembers = [\"a\"]\n"), ("a/Cargo.toml", package "a" ""), ("a/src/lib.rs", "")],
      runTest "default-members are what is built" $
        let files defaults =
              locked
                [ ("Cargo.toml", "[workspace]\nmembers = [\"a\", \"b\"]\ndefault-members = " <> defaults <> "\n"),
                  ("a/Cargo.toml", package "a" ""),
                  ("a/src/lib.rs", ""),
                  ("b/Cargo.toml", package "b" ""),
                  ("b/src/main.rs", "")
                ]
         in assertRefused ["default-members", "[\"b\"]"] (files "[\"a\"]")
              `andThen` assertWritten (files "[\"b\"]"),
      runTest "a package that may hold a program is not refused" $
        assertWritten (project ["lib.rs", "main.rs"] (Just manifest) (Just lock))
          `andThen` assertWritten (project ["lib.rs"] (Just (manifest <> "[[bin]]\nname = \"a\"\npath = \"a.rs\"\n")) (Just lock))
          `andThen` assertWritten (project ["lib.rs", "bin/tool.rs"] (Just manifest) (Just lock))
          `andThen` assertWritten (project ["lib.rs", "bin/tool/main.rs"] (Just manifest) (Just lock))
          `andThen` assertWritten
            ( locked
                [ ("Cargo.toml", manifest <> "[workspace]\nmembers = [\"a\"]\ndefault-members = [\".\", \"a\"]\n"),
                  ("src/lib.rs", ""),
                  ("a/Cargo.toml", package "a" ""),
                  ("a/src/main.rs", "")
                ]
            ),
      runTest "a member of a workspace above is sent to it" $
        let root = "[workspace]\nmembers = [\"crates/*\"]\n"
            sent input = assertRefused ["workspace in /repo", "run nova-nix init on that folder"] (below "crates/a" root input)
         in sent (project ["main.rs"] (Just manifest) Nothing)
              `andThen` sent (project ["main.rs"] (Just (package "a" "version.workspace = true\n")) (Just lock))
              `andThen` sent (project ["main.rs"] (Just (manifest <> "other = { workspace = true }\n")) (Just lock))
              `andThen` sent (project ["main.rs"] (Just (manifest <> "other = { path = \"../b\" }\n")) (Just lock))
              `andThen` assertRefused ["workspace in ..", "run nova-nix init"] (project ["main.rs"] (Just (package "a" "workspace = \"..\"\n")) Nothing),
      runTest "a folder a workspace above does not take in is a project of its own" $
        let alone = project ["main.rs"] (Just manifest) Nothing
         in assertRefused ["cargo generate-lockfile"] (below "tools/a" "[workspace]\nexclude = [\"tools\"]\n" alone)
              `andThen` assertRefused ["cargo generate-lockfile"] (below "a" "[package]\nname = \"up\"\n" alone)
              `andThen` assertWritten (below "a" "[workspace]\n" (project ["main.rs"] (Just manifest) (Just lock))),
      runTest "a crate by a path outside the folder is refused" $
        let outside files = assertRefused ["outside this folder", "other"] (locked (("src/main.rs", "") : files))
            direct table = outside [("Cargo.toml", package "hello" (table <> "\nother = { path = \"../other\" }\n"))]
         in direct "[dependencies]"
              `andThen` direct "[dev-dependencies]"
              `andThen` direct "[build-dependencies]"
              `andThen` direct "[target.'cfg(windows)'.dependencies]"
              `andThen` direct "[patch.crates-io]"
              `andThen` outside [("Cargo.toml", package "hello" "[dependencies]\nother = { path = \"a/../../other\" }\n")]
              `andThen` outside [("Cargo.toml", package "hello" "[dependencies]\nother = { path = \"C:/other\" }\n")]
              `andThen` outside
                [ ("Cargo.toml", package "hello" "[workspace]\nmembers = [\"a\"]\n"),
                  ("a/Cargo.toml", package "a" "[dependencies]\nother = { path = \"../../other\" }\n")
                ]
              `andThen` outside
                [ ("Cargo.toml", package "hello" "[dependencies]\nin = { path = \"in\" }\n"),
                  ("in/Cargo.toml", package "in" "[dependencies]\nother = { path = \"../../other\" }\n")
                ]
              `andThen` outside
                [ ("Cargo.toml", package "hello" "[dependencies]\nother = { workspace = true }\n[workspace.dependencies]\nother = { path = \"../other\" }\n")
                ]
              `andThen` assertRefused ["member ../other", "outside this folder"] (locked [("Cargo.toml", "[workspace]\nmembers = [\"../other\"]\n")]),
      runTest "a crate by a path inside the folder, or one nothing uses, is not refused" $
        assertWritten
          ( locked
              [ ("Cargo.toml", package "hello" "[dependencies]\nother = { path = \"crates/../other\" }\n[workspace.dependencies]\nunused = { path = \"../unused\" }\n"),
                ("src/main.rs", ""),
                ("other/Cargo.toml", package "other" "[dependencies]\nhello = { path = \"..\" }\n")
              ]
          ),
      runTest "a branch's commit is read from a ref listing, and none from another answer" $
        allFailures
          [ assertEqual label expected ((`branchCommit` pinnedBranch) =<< readRefs answer)
          | (label, expected, answer) <-
              [ ("listed", Just (TE.decodeLatin1 commit), listing),
                ("missing", Nothing, listingOf [commit <> " refs/heads/main\n"]),
                ("not a listing", Nothing, "<!DOCTYPE html>"),
                ("cut", Nothing, BS.take 100 listing),
                ("no commit", Nothing, listingOf ["main refs/heads/nova-pkgs-unstable\n"])
              ]
          ],
      runTest "a tag with a message is the commit behind it, and one with none its own" $
        let listed = listingOf [otherCommit <> " refs/tags/noted\n", commit <> " refs/tags/noted^{}\n", commit <> " refs/tags/light\n"]
         in assertEqual "commits" (Just [Just (TE.decodeLatin1 commit), Just (TE.decodeLatin1 commit), Nothing]) ((\refs -> map (tagCommit refs) ["noted", "light", "main"]) <$> readRefs listed),
      runTest "the default branch is the one that HEAD names" $
        assertEqual "branches" (Just [True, False, False]) ((\refs -> map (isDefaultBranch refs) ["main", "nova-pkgs-unstable", ""]) <$> readRefs listing),
      runTestM "each branch of a listing has its commit" $
        quickly $
          QC.forAll (Map.fromList <$> QC.listOf ((,) <$> genRef <*> QC.vectorOf 40 (QC.elements "0123456789abcdef"))) $ \commits ->
            let listed = listingOf [BC.pack object <> " refs/heads/" <> TE.encodeUtf8 name <> "\n" | (name, object) <- Map.toList commits]
             in ((\refs -> map (branchCommit refs) (Map.keys commits)) <$> readRefs listed) QC.=== Just (map (Just . T.pack) (Map.elems commits)),
      runTest "the written recipe parses" $
        case cargoRecipe (project ["main.rs"] (Just manifest) (Just lock)) of
          Left message -> Fail message
          Right recipe ->
            assertRight "parse" (parseResult (parseNix WindowsHost testBaseDir testOrigin (TE.encodeUtf8 (renderDefaultNix pin recipe)))) (const Pass),
      runTest "the written recipe is this text, whole" $
        assertEqual
          "default.nix"
          ( Right
              ( T.unlines
                  [ "let",
                    "  nova-pkgs = builtins.fetchTarball {",
                    "    url = \"" <> pinUrl pin <> "\";",
                    "    sha256 = \"" <> pinHash pin <> "\";",
                    "  };",
                    "  pkgs = import nova-pkgs { };",
                    "in",
                    "pkgs.rustPlatform.buildRustPackage {",
                    "  pname = \"hello\";",
                    "  version = \"1.2.3\";",
                    "  src = builtins.path {",
                    "    name = \"hello-source\";",
                    "    path = ./.;",
                    "    filter = path: type: !(baseNameOf path == \".git\" || builtins.elem (baseNameOf path) [ \"target\" \"result\" \"result-bundle\" \"default.nix\" ] && builtins.pathExists (dirOf path + \"/Cargo.lock\"));",
                    "  };",
                    "  cargoLock.lockFile = ./Cargo.lock;",
                    "}"
                  ]
              )
          )
          (renderDefaultNix pin <$> cargoRecipe (project ["main.rs"] (Just manifest) (Just lock))),
      runTest "the written recipe calls the builder with the pinned set" $
        case cargoRecipe (project ["main.rs"] (Just manifest) (Just lock)) of
          Left message -> Fail message
          Right recipe ->
            let stubbed =
                  T.unlines
                    [ "let",
                      "  builtins = {",
                      "    fetchTarball = pin: _: { rustPlatform.buildRustPackage = args: args // { inherit pin; }; };",
                      "    path = args: args.name;",
                      "    elem = _: _: false;",
                      "  };",
                      "  import = set: set;",
                      "  built = (" <> renderDefaultNix pin recipe <> ");",
                      "in \"${built.pname} ${built.version} ${built.src} ${baseNameOf built.cargoLock.lockFile} ${built.pin.url} ${built.pin.sha256}\""
                    ]
             in assertEval "arguments" stubbed (mkStr ("hello 1.2.3 hello-source Cargo.lock " <> pinUrl pin <> " " <> pinHash pin)),
      runTestM "a string literal evaluates to the text it was written from" $
        quickly $
          QC.forAll genText $ \text ->
            (evalNix (nixString text) == Right (mkStr text)) QC.=== True,
      runTestM "a string literal is on one line, so a comment that holds one ends with it" $
        quickly $
          QC.forAll genText $ \text ->
            evalNix ("# " <> nixString text <> "\n1") QC.=== Right (VInt 1),
      runTestM "a path of the project is one word of a shell command in a recipe, of that path" $
        quickly $
          QC.forAll genText $ \path ->
            let word = if shellWord path == path then path else "'./" <> T.replace "'" "'\\''" path <> "'"
             in (evalNix (T.unlines (toList (textLines ["cp " <> shellWord path]))) == Right (mkStr ("cp " <> word <> "\n"))) QC.=== True,
      runTest "a space after a newline in a path of the project is kept" $
        assertEqual "value" (Right (mkStr "cp './a\n  b'\n")) (evalNix (T.unlines (toList (textLines ["cp " <> shellWord "a\n  b"])))),
      runTestM "a store name is one a store path may have" $
        quickly $
          QC.forAll genText $ \text ->
            let name = storeName "fallback" text
             in QC.counterexample (T.unpack name) (validStorePathName (name <> "-" <> name) && T.length name <= 100),
      runTest "what no store name holds is one dash inside a name" $
        allFailures
          [ assertEqual text expected (storeName "fallback" text)
          | (text, expected) <- [("..a \"b${c}", "a-b-c"), ("a--b", "a--b"), ("1.2+3?", "1.2+3"), ("?? ", "fallback"), ("..", "fallback")]
          ],
      runTest "what is not a whole commit is refused" $
        allFailures
          [ assertEqual name (Left ("--nova-pkgs takes a whole commit of nova-pkgs, 40 hexadecimal digits, and not " <> name)) (setCommit name)
          | name <- ["", "main", T.take 39 (TE.decodeUtf8 commit), TE.decodeUtf8 commit <> "0", T.replicate 40 "g"]
          ],
      runTest "init takes a folder and its flags, in either order" $
        allFailures
          [ assertEqual (T.pack (unwords args)) expected (Cli.optCommand <$> Cli.parseArgs args)
          | (args, expected) <-
              [ (["init"], Right (Cli.CmdInit (Cli.InitArgs KeepExisting Nothing [] Nothing))),
                (["init", "a b"], Right (Cli.CmdInit (Cli.InitArgs KeepExisting Nothing [] (Just "a b")))),
                (["init", "--force"], Right (Cli.CmdInit (Cli.InitArgs ReplaceExisting Nothing [] Nothing))),
                (["init", "dir", "--force"], Right (Cli.CmdInit (Cli.InitArgs ReplaceExisting Nothing [] (Just "dir")))),
                (["init", "--nova-pkgs", "0af", "dir"], Right (Cli.CmdInit (Cli.InitArgs KeepExisting (Just "0af") [] (Just "dir")))),
                (["init", "-DA=1", "-D", "B=2", "dir", "--define", "C=3"], Right (Cli.CmdInit (Cli.InitArgs KeepExisting Nothing ["A=1", "B=2", "C=3"] (Just "dir")))),
                (["init", "-D"], Left "-D requires a value"),
                (["init", "a", "b"], Left "init: unexpected argument 'b'"),
                (["init", "--yes"], Left "unknown init flag: --yes")
              ]
          ],
      runTest "off Windows the next step is said to be on Windows, of no path of this system" $
        assertEqual "Windows" "next: nova-nix build ." (next WindowsHost ".")
          `andThen` assertEqual "elsewhere" "the package set builds for Windows only; next, on Windows, in a copy of this folder: nova-nix build ." (next PosixHost "/home/a b"),
      runTest "a folder a shell would read as more than a path is quoted" $
        allFailures
          [ assertEqual "space" "next: nova-nix build \"a b\"" (next WindowsHost "a b"),
            assertEqual "ampersand" "next: nova-nix build \"C:\\x\\R&D\"" (next WindowsHost "C:\\x\\R&D"),
            assertEqual "plain" "next: nova-nix build ..\\my-program" (next WindowsHost "..\\my-program")
          ],
      runTest "a folder on a network share is told from one on a drive" $
        assertEqual "share, drive" (True, False) (onNetworkShare "\\\\server\\share\\app", onNetworkShare "C:\\share\\app"),
      runTest "the notes on a recipe are said before the file is" $
        assertEqual
          "lines"
          ["found a CMake project, app", "note: one", "note: two", "wrote default.nix, which pins " <> pinUrl pin, "next: nova-nix build .", "then the result is in .\\result"]
          (initialisedLines WindowsHost "." (Initialised "a CMake project, app" ["one", "two"] False "default.nix" pin)),
      runTest "programs are looked for only where there are some" $
        assertEqual "last" ["then the result is in .\\result; look for its programs in .\\result\\bin"] (drop 3 (initialisedLines WindowsHost "." rust))
    ]
  where
    withoutFile input path = input {projectFiles = Map.delete path (projectFiles input)}
    rust = Initialised "a Rust project, hello 1.2.3" [] True "default.nix" pin
    next host folder = T.concat (take 1 (drop 2 (initialisedLines host folder rust)))
    genRef = T.pack <$> QC.listOf1 (QC.elements "az09/._-\233\x1F600")
    -- Weighted to what a Nix literal reads as other than itself.  A Nix
    -- string holds no NUL.
    genText = T.concat <$> QC.listOf (QC.oneof [QC.elements ["\"", "\\", "$", "{", "}", "${", "$${", "''", "\r", "\n", "\t", " ", ".", "a", "\233", "\x1F600"], T.singleton <$> QC.elements ['\1' .. '\x2FF']])

-- ---------------------------------------------------------------------------
-- IO
-- ---------------------------------------------------------------------------

-- | A package set's archive, as a hosting service serves one: its files
-- under one directory, gzipped.
packageSet :: ByteString
packageSet = archiveOf [("default.nix", "{ }: { rustPlatform.buildRustPackage = args: args; }\n")]

-- | A package set whose look at a CMake project says that it builds a program,
-- and takes the project's own file for the trace of its calls.  It refuses a
-- project with a file @refused@.  Its look at a Rust project says that a crate
-- needs openssl, until it is there.
lookingSet :: ByteString
lookingSet =
  archiveOf
    [ ("default.nix", "{ }: { stdenv.mkDerivation = args: args; fetchurl = args: args; cmake = \"cmake\"; ninja = \"ninja\"; rustPlatform.buildRustPackage = args: args; pkg-config = \"pkg-config\"; openssl = \"openssl\"; }\n"),
      ( "init/cargo-look.nix",
        "{ version, recipe, finders }: {\n\
        \  names = { cmake = { }; pkg-config = { openssl = \"openssl\"; }; link = { }; };\n\
        \  asked = if builtins.elem \"pkg-config\" finders && !(recipe ? buildInputs) then \"openssl-sys\\t0.9.1\\tpkg-config\\topenssl\\n\" else \"\";\n\
        \  stopped = if builtins.readFile recipe.cargoLock.lockFile == builtins.readFile \"${recipe.src}/Cargo.lock\" then \"\" else \"another lock\";\n\
        \}\n"
      ),
      ( "init/cmake-look.nix",
        "{ version, recipe }:\n\
        \if builtins.pathExists \"${recipe.src}/refused\" then { refusal = \"first\\nsecond\"; }\n\
        \else {\n\
        \  names = { cmake = { }; pkg-config = { }; link = { }; };\n\
        \  files = {\n\
        \    status = \"0\\n\";\n\
        \    trace = builtins.readFile \"${recipe.src}/CMakeLists.txt\";\n\
        \    fetched = \"\"; not-found = \"\"; installed = \"\"; stopped = \"\"; unlinked = \"\";\n\
        \    cache = \"CMAKE_PROJECT_NAME:STATIC=app\\n\";\n\
        \    built = \"app.exe\\n\";\n\
        \    \"codemodel.json\" = builtins.toJSON { configurations = [ { projects = [ { name = \"app\"; } ]; targets = [ { jsonFile = \"app.json\"; projectIndex = 0; } ]; } ]; };\n\
        \    \"reply/app.json\" = builtins.toJSON { id = \"app\"; name = \"app\"; type = \"EXECUTABLE\"; nameOnDisk = \"app.exe\"; artifacts = [ { path = \"app.exe\"; } ]; };\n\
        \  };\n\
        \}\n"
      )
    ]

-- | A file that a project downloads.
wordsServed :: ByteString
wordsServed = "some words\n"

archiveOf :: [(FilePath, BL.ByteString)] -> ByteString
archiveOf files = BL.toStrict (GZip.compress (Tar.write [entry ("set-0/" <> name) body | (name, body) <- files]))
  where
    entry name body = case TarEntry.toTarPath False name of
      Right path -> TarEntry.fileEntry path body
      Left err -> error (show err)

testInitIO :: IO [Bool]
testInitIO = do
  putStrLn "init io:"
  tmpBase <- Dir.getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-init"
      -- A space and a letter outside ASCII, as a user's folder may have.
      folder = root </> "a proj\233ct"
      recipe = folder </> "default.nix"
      write name text = do
        Dir.createDirectoryIfMissing True (takeDirectory (folder </> name))
        BS.writeFile (folder </> name) (TE.encodeUtf8 text)
      policy = defaultTransferPolicy {tpAttempts = 1}
      noEvaluation _ = fail "nothing is to be evaluated"
      run repository overwrite = initProject noEvaluation currentHost testLogger policy repository (InitOptions overwrite Nothing []) folder
      -- The options for a commit that no listing has.
      unlisted = InitOptions ReplaceExisting (either (const Nothing) Just (setCommit (T.toUpper (TE.decodeUtf8 otherCommit)))) []
      recipeInputs = filter ("Inputs" `T.isInfixOf`) . map T.strip . T.lines . TE.decodeUtf8 <$> BS.readFile recipe
      -- A lock whose crate openssl-sys has a build script that asks pkg-config.
      opensslLock =
        lockOf
          [ needing "openssl-sys" (crate "hello" "1.2.3" Nothing Nothing),
            needing "pkg-config" (crate "openssl-sys" "0.9.1" (Just cratesIo) (Just "abc")),
            crate "pkg-config" "0.3.1" (Just cratesIo) (Just "abc")
          ]
      needing name = T.replace "\"other\"" ("\"" <> name <> "\"")
      -- A CMake project beside it, whose evaluator is the suite's own.
      cmakeFolder = root </> "a c\233 project"
      cmakeRecipe = cmakeFolder </> "default.nix"
      runCMake = runCMakeWith []
      runCMakeWith definitions evaluate host repository = initProject evaluate host testLogger policy repository (InitOptions ReplaceExisting Nothing definitions) cmakeFolder
      asJson source = do
        storeDir <- evalNixIOStoreDir
        value <- evalNixIOStore storeDir cmakeFolder ("builtins.toJSON (" <> source <> ")")
        case value of
          Right (VStr json _) -> pure json
          other -> fail (show other)
      -- The project's file, which is the trace of a call that downloads this
      -- and has its hash by this algorithm.
      downloading algorithm url =
        BS.writeFile (cmakeFolder </> "CMakeLists.txt") . renderJson . JsonObject . Map.fromList $
          [ ("cmd", JsonString "file"),
            ("file", JsonString "CMakeLists.txt"),
            ("line", JsonInt 1),
            ("args", JsonArray (map JsonString ["DOWNLOAD", url, "build/words", "EXPECTED_HASH", T.toUpper algorithm <> "=" <> maybe "" bytesToHexText (rawHashWithAlgo algorithm wordsServed)]))
          ]
      refusedCMake needle outcome = do
        written <- Dir.doesPathExist cmakeRecipe
        pure (assertLeftHas needle outcome `andThen` assertEqual "written" False written)
      -- What the recipe reached through a folder builds, and which its source
      -- holds: the recipe, and the folders named as a build's own.
      valueThrough reached = do
        storeDir <- evalNixIOStoreDir
        evalNixIOStore storeDir reached $
          "let built = import "
            <> nixString (T.pack (reached </> "default.nix"))
            <> "; has = name: if builtins.pathExists \"${built.src}/${name}\" then \"1\" else \"0\"; "
            <> "in \"${built.pname} ${built.version} ${has \"target\"}${has \"result\"}${has \"result-bundle\"}${has \"default.nix\"}${has \"src/target/mod.rs\"}${has \"src/result/mod.rs\"}\""
  forceRemoveIfExists root
  Dir.createDirectoryIfMissing True folder
  Dir.createDirectoryIfMissing True cmakeFolder
  BS.writeFile (cmakeFolder </> "CMakeLists.txt") "project(app)\n"
  requests <- newIORef (0 :: Int)
  archiveStatus <- newIORef ("200 OK" :: ByteString)
  let answer request = do
        atomicModifyIORef' requests (\count -> (count + 1, ()))
        status <- readIORef archiveStatus
        pure . Send $ case frTarget request of
          "/set/info/refs?service=git-upload-pack" -> httpResponse "200 OK" listing
          "/looking/info/refs?service=git-upload-pack" -> httpResponse "200 OK" listing
          "/words" -> httpResponse "200 OK" wordsServed
          "/empty/info/refs?service=git-upload-pack" -> httpResponse "200 OK" (listingOf [])
          target
            | target == "/set/archive/" <> commit <> ".tar.gz" -> httpResponse status packageSet
            | target == "/unlisted/archive/" <> otherCommit <> ".tar.gz" -> httpResponse "200 OK" packageSet
            | target == "/looking/archive/" <> commit <> ".tar.gz" -> httpResponse "200 OK" lookingSet
          _ -> httpResponse "404 Not Found" ""
  results <- withRequestServer answer $ \base -> do
    let repository = base <> "/set"
    sequence
      [ runTestM "a folder of no known build tool gets no file and no fetch" $ do
          outcome <- run repository KeepExisting
          written <- Dir.doesPathExist recipe
          made <- readIORef requests
          pure $
            assertLeftHas "Cargo.toml (Rust)" outcome
              `andThen` assertEqual "written" False written
              `andThen` assertEqual "requests" 0 made,
        runTestM "a refused project gets no file and no fetch" $ do
          write "Cargo.toml" manifest
          write ("src" </> "main.rs") "fn main() {}\n"
          outcome <- run repository KeepExisting
          written <- Dir.doesPathExist recipe
          made <- readIORef requests
          pure $
            assertLeftHas "Cargo.lock is missing" outcome
              `andThen` assertEqual "written" False written
              `andThen` assertEqual "requests" 0 made,
        runTestM "the written recipe evaluates, its pin's hash the one fetchTarball computes" $ do
          write "Cargo.lock" lock
          write ("target" </> "left") "left by cargo\n"
          write ("result" </> "left") "left by a build\n"
          write ("result-bundle" </> "left") "left by a bundle\n"
          write ("src" </> "target" </> "mod.rs") "// a module\n"
          write ("src" </> "result" </> "mod.rs") "// a module\n"
          outcome <- run repository KeepExisting
          case outcome of
            Left message -> pure (Fail message)
            Right done -> do
              value <- valueThrough folder
              pure $
                assertEqual "found" "a Rust project, hello 1.2.3" (initialisedFound done)
                  `andThen` assertEqual "url" (repository <> "/archive/" <> TE.decodeUtf8 commit <> ".tar.gz") (pinUrl (initialisedPin done))
                  `andThen` assertEqual "value" (Right (mkStr "hello 1.2.3 000011")) value,
        runTestM "the written recipe leaves out what builds left in a folder reached through a link" $ do
          canLink <- symlinksAvailable
          if not canLink
            then pure Pass
            else do
              let linked = root </> "linked"
              Dir.createDirectoryLink folder linked
              value <- valueThrough linked
              Dir.removeDirectoryLink linked
              pure (assertEqual "value" (Right (mkStr "hello 1.2.3 000011")) value),
        runTestM "a default.nix that is a folder is said to be one, with --force or without" $ do
          Dir.removeFile recipe
          Dir.createDirectory recipe
          before <- readIORef requests
          outcomes <- traverse (run repository) [KeepExisting, ReplaceExisting]
          after <- readIORef requests
          Dir.removeDirectory recipe
          pure $
            allFailures (map (assertLeftHas "is a folder") outcomes)
              `andThen` assertEqual "requests" before after,
        runTestM "a ref listing with no branch says what to do" $ do
          outcome <- run (base <> "/empty") ReplaceExisting
          pure (assertLeftHas "answered, but the ref listing names no branch" outcome),
        runTestM "a default.nix that is there is kept" $ do
          write "default.nix" "mine\n"
          before <- readIORef requests
          outcome <- run repository KeepExisting
          kept <- BS.readFile recipe
          after <- readIORef requests
          pure $
            assertLeftHas "--force" outcome
              `andThen` assertEqual "kept" "mine\n" kept
              `andThen` assertEqual "requests" before after,
        runTestM "a fetch that fails leaves the default.nix --force would replace" $ do
          atomicModifyIORef' archiveStatus (const ("404 Not Found", ()))
          outcome <- run repository ReplaceExisting
          kept <- BS.readFile recipe
          atomicModifyIORef' archiveStatus (const ("200 OK", ()))
          pure $
            assertLeftHas "cannot fetch the package set to pin it" outcome
              `andThen` assertEqual "kept" "mine\n" kept,
        runTestM "--force replaces it, and leaves no other file" $ do
          outcome <- run repository ReplaceExisting
          replaced <- BS.readFile recipe
          entries <- Dir.listDirectory folder
          pure $ case outcome of
            Left message -> Fail message
            Right _ ->
              assertEqual "replaced" True ("let" `BS.isPrefixOf` replaced)
                `andThen` assertEqual "temporary files" [] (filter (".tmp" `T.isInfixOf`) (map T.pack entries)),
        runTestM "the commit that is given is pinned, and no listing is asked for" $ do
          outcome <- initProject noEvaluation currentHost testLogger policy (base <> "/unlisted") unlisted folder
          pure (assertEqual "url" (Right (base <> "/unlisted/archive/" <> TE.decodeUtf8 otherCommit <> ".tar.gz")) (pinUrl . initialisedPin <$> outcome)),
        runTestM "a definition is refused for a project that CMake does not build, before a fetch" $ do
          before <- readIORef requests
          outcome <- initProject noEvaluation currentHost testLogger policy base unlisted {initDefinitions = either (const []) pure (definition "A=1")} folder
          after <- readIORef requests
          pure (assertEqual "refusal" (Just "-D sets a variable of CMake, and this is a Rust project") (either Just (const Nothing) outcome) `andThen` assertEqual "requests" before after),
        runTestM "no network is said, and nothing is written" $ do
          Dir.removeFile recipe
          withRefusingPort $ \dead -> do
            outcome <- run (dead <> "/set") KeepExisting
            written <- Dir.doesPathExist recipe
            pure $
              assertLeftHas "cannot fetch the package set to pin it" outcome
                `andThen` assertEqual "written" False written,
        runTestM "a Rust project's recipe has what the package set's look says that it needs" $ do
          write "Cargo.toml" (manifest <> "openssl-sys = \"0.9\"\n")
          write "Cargo.lock" opensslLock
          outcome <- initProject asJson WindowsHost testLogger policy (base <> "/looking") (InitOptions ReplaceExisting Nothing []) folder
          inputs <- recipeInputs
          value <- valueThrough folder
          pure $
            assertEqual "notes" (Right []) (initialisedNotes <$> outcome)
              `andThen` assertEqual "inputs" ["nativeBuildInputs = [ pkgs.pkg-config ];", "buildInputs = [ pkgs.openssl ];"] inputs
              `andThen` assertEqual "value" (Right (mkStr "hello 1.2.3 000011")) value,
        runTestM "where the package set takes no look at a Rust project, a note names the crates that may need something" $ do
          told <- for [(noEvaluation, PosixHost), (asJson, WindowsHost)] $ \(evaluate, host) -> do
            outcome <- initProject evaluate host testLogger policy (base <> "/unlisted") unlisted folder
            inputs <- recipeInputs
            pure (inputs, initialisedNotes <$> outcome)
          pure . allFailures $
            [ assertEqual "inputs" [] inputs `andThen` assertRight "init" notes (assertEqual "note" [True] . map (\note -> all (`T.isInfixOf` note) ["openssl-sys 0.9.1; ", why]))
            | ((inputs, notes), why) <- zip told ["on Windows only", "cannot look at a Rust project"]
            ],
        runTestM "a CMake project is refused off Windows, before any fetch" $ do
          before <- readIORef requests
          result <- runCMake noEvaluation PosixHost (base <> "/looking") >>= refusedCMake "on Windows only"
          after <- readIORef requests
          pure (result `andThen` assertEqual "requests" before after),
        runTestM "an answer of the package set in another form is refused" $
          runCMake (const (pure "[]")) WindowsHost (base <> "/looking") >>= refusedCMake "another version of nova-nix",
        runTestM "a commit of the package set without a look at a CMake project is said to be too old" $
          initProject asJson WindowsHost testLogger policy (base <> "/unlisted") unlisted cmakeFolder >>= refusedCMake "cannot look at a CMake project",
        runTestM "the package set's refusal is given whole" $ do
          BS.writeFile (cmakeFolder </> "refused") ""
          result <- runCMake asJson WindowsHost (base <> "/looking") >>= refusedCMake "first\nsecond"
          Dir.removeFile (cmakeFolder </> "refused")
          pure result,
        runTestM "a server that does not have what a CMake project downloads is named, with its answer" $ do
          downloading "sha512" (base <> "/gone")
          outcome <- try (runCMake asJson WindowsHost (base <> "/looking"))
          allOf <- traverse (`refusedCMake` either (\failure -> Left (T.pack (displayException (failure :: IOException)))) id outcome) [base <> "/gone", "404"]
          pure (allFailures allOf),
        runTestM "a download is checked by the hash that the project gives, of each algorithm" $ do
          told <- for fileAlgorithms $ \algorithm -> do
            downloading algorithm (base <> "/words")
            fmap (filter ("/words" `T.isInfixOf`) . initialisedNotes) <$> runCMake asJson WindowsHost (base <> "/looking")
          pure (assertEqual "notes" (Right [] <$ fileAlgorithms) told),
        runTestM "what a person defines is in the recipe of a CMake project" $ do
          BS.writeFile (cmakeFolder </> "CMakeLists.txt") ""
          outcome <- runCMakeWith (fromRight [] (traverse definition ["B=1", "A=2"])) asJson WindowsHost (base <> "/looking")
          written <- TE.decodeUtf8 <$> BS.readFile cmakeRecipe
          pure (assertRight "init" outcome (const (assertEqual "flags" ["cmakeFlags = [ \"-DB=1\" \"-DA=2\" ];"] (filter ("cmakeFlags" `T.isPrefixOf`) (map T.strip (T.lines written)))))),
        runTestM "a link in a project's folder is one, and not what it leads to" $ do
          canLink <- symlinksAvailable
          if not canLink
            then pure Pass
            else do
              Dir.createFileLink "CMakeLists.txt" (cmakeFolder </> "link")
              kinds <- traverse (folderKind (projectFolder cmakeFolder)) ["link", "CMakeLists.txt", "absent"]
              Dir.removeFile (cmakeFolder </> "link")
              pure (assertEqual "kinds" [Just SymlinkNode, Just RegularNode, Nothing] kinds),
        runTestM "the recipe of a CMake project is written from looks at it, and evaluates" $ do
          downloading "sha512" (base <> "/words")
          -- No folder of the project, whatever is there on this machine.
          BS.writeFile (cmakeFolder </> ".gitmodules") (TE.encodeUtf8 ("path = " <> T.pack folder <> "\n"))
          outcome <- runCMake asJson WindowsHost (base <> "/looking")
          case outcome of
            Left message -> pure (Fail message)
            Right done -> do
              written <- TE.decodeUtf8 <$> BS.readFile cmakeRecipe
              storeDir <- evalNixIOStoreDir
              canLink <- symlinksAvailable
              let linked = root </> "a linked project"
              when canLink (Dir.createDirectoryLink cmakeFolder linked)
              values <- for (cmakeFolder : [linked | canLink]) $ \reached ->
                evalNixIOStore storeDir reached $
                  "let built = import "
                    <> nixString (T.pack (reached </> "default.nix"))
                    <> "; has = name: if builtins.pathExists \"${built.src}/${name}\" then \"1\" else \"0\"; "
                    <> "in \"${built.name} ${has \"CMakeLists.txt\"}${has \"default.nix\"}\""
              when canLink (Dir.removeDirectoryLink linked)
              -- The recipe's own fetch has the output path of this derivation.
              held <-
                evalNixIOStore storeDir cmakeFolder $
                  "let fetch = derivation { name = \"download\"; system = \"any\"; builder = \"none\"; outputHashMode = \"flat\"; outputHashAlgo = \"sha256\"; outputHash = "
                    <> nixString (sha256Hex wordsServed)
                    <> "; }; in if builtins.pathExists (builtins.unsafeDiscardStringContext fetch.outPath) then \"held\" else \"fetched again\""
              pure $
                assertEqual "found" "a CMake project, app" (initialisedFound done)
                  `andThen` assertEqual "submodules" True (any (("submodules are empty: " <> T.pack folder) `T.isInfixOf`) (initialisedNotes done))
                  `andThen` assertEqual "download" True (("url = " <> nixString (base <> "/words") <> ";\n      sha256 = " <> nixString (sha256Hex wordsServed)) `T.isInfixOf` written)
                  `andThen` assertEqual "store" (Right (mkStr "held")) held
                  `andThen` assertEqual "values" (Right (mkStr "app 10") <$ values) values
      ]
  forceRemoveIfExists root
  pure results
  where
    assertLeftHas needle outcome = case outcome of
      Left message
        | needle `T.isInfixOf` message -> Pass
        | otherwise -> Fail ("refused as: " <> message)
      Right done -> Fail ("not refused: " <> T.pack (show (done :: Initialised)))
