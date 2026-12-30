-- | @nova-nix init@ for a Rust project: whose build scripts it asks, by the
-- project's manifests and its lock, and what it makes of the package set's looks
-- at one.
module Test.InitCargo
  ( testInitCargo,
  )
where

import Data.Functor.Identity (Identity (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Init.Cargo (cargoDetector)
import Nix.Init.Recipe (Detector (..), Draft (..), Looks (..), Recipe (..), RecipeSource (..), Servers (..))
import Nix.Json (Json (..))
import Test.Harness (TestResult, allFailures, assertEqual, quickly, runTest, runTestM)
import Test.Init (folderOfFiles)
import qualified Test.QuickCheck as QC

-- | A project with these manifests, and a lock that has each crate they name.
-- The crate tls needs tls-sys, whose build script asks pkg-config.
files :: [(FilePath, Text)] -> [(FilePath, Text)]
files manifests = [("src/main.rs", ""), ("inner/src/lib.rs", ""), ("Cargo.lock", T.unlines ("version = 4" : own <> brought))] <> manifests
  where
    own = entry [] "app" "1.0.0" ["ash", "inner", "pkg-config", "quiet", "sdl2", "tls 1.0.0", "tls 2.0.0"] <> entry [] "inner" "1.0.0" ["tls 1.0.0"]
    brought =
      concat
        [ entry fromCratesIo name version needs
        | (name, version, needs) <-
            [ ("ash", "0.38.0", []),
              ("pkg-config", "0.3.1", []),
              ("quiet", "1.0.0", []),
              ("sdl2", "0.38.1", ["sdl2-sys"]),
              ("sdl2-sys", "0.38.1", []),
              ("tls", "1.0.0", ["quiet", "tls-sys"]),
              ("tls", "2.0.0", ["quiet"]),
              ("tls-sys", "0.9.1", ["pkg-config"])
            ]
        ]
    entry more name version needs =
      ["[[package]]", "name = " <> quoted name, "version = " <> quoted version] <> more <> ["dependencies = [" <> T.intercalate ", " (map quoted needs) <> "]"]
    fromCratesIo = ["source = " <> quoted "registry+https://github.com/rust-lang/crates.io-index", "checksum = " <> quoted "abc"]
    quoted text = "\"" <> text <> "\""

-- | The manifest of a package, with these lines after its table.
manifest :: Text -> [Text] -> Text
manifest name rest = T.unlines (["[package]", "name = \"" <> name <> "\"", "version = \"1.0.0\""] <> rest)

-- | A project of one package, with these lines in its manifest.
app :: [Text] -> [(FilePath, Text)]
app rest = files [("Cargo.toml", manifest "app" rest)]

-- | The same with a package below it that takes tls by its default feature.
withInner :: [Text] -> [(FilePath, Text)]
withInner rest = app rest <> [("inner/Cargo.toml", manifest "inner" ["[dependencies]", "tls = { version = \"1\", optional = true }", "[features]", "default = [\"tls\"]"])]

draftOf :: (Monad m) => [(FilePath, Text)] -> m (Either Text (Draft m))
draftOf project = case detectorRecipe cargoDetector of
  FromFiles draft -> draft (folderOfFiles "folder" (TE.encodeUtf8 <$> Map.fromList project))
  FromLooks _ -> pure (Left "is not from the project's files")

-- | What is said where these crates are not asked.
unaskedOnWindowsOnly :: Text -> Text
unaskedOnWindowsOnly crates = notAsked crates "the package set asks them on Windows only, for a project on a drive of the machine"

notAsked :: Text -> Text -> Text
notAsked crates why = "init has not asked the build scripts of these crates, or of what is built with them, what they need, so the recipe may lack a library or a program: " <> crates <> "; " <> why

-- | That init asks the build scripts of these crates of a project, or none.
assertAsks :: (Text, Maybe Text, [(FilePath, Text)]) -> TestResult
assertAsks (label, crates, project) =
  assertEqual label (Right (isJust crates, foldMap (pure . unaskedOnWindowsOnly) crates)) (said <$> runIdentity (draftOf project))
  where
    said draft = (isJust (draftLook draft), recipeNotes (draftRecipe draft))

-- ---------------------------------------------------------------------------
-- Looks
-- ---------------------------------------------------------------------------

-- | The answer of a look: what crates ask for, and what cargo says.
answering :: [[Text]] -> Text -> Json
answering asked stopped = object [("names", names), ("asked", JsonString (T.unlines (map (T.intercalate "\t") asked))), ("stopped", JsonString stopped)]

names :: Json
names =
  object
    [ ("cmake", object []),
      ("pkg-config", object [(name, JsonString name) | name <- "openssl" : libraries]),
      ("link", object (("m", JsonNull) : [(name, JsonString name) | name <- "openssl" : libraries])),
      ("program", object [(name, JsonString name) | name <- programs])
    ]

libraries, programs :: [Text]
libraries = map (T.append "lib-" . T.singleton) ['a' .. 'h']
programs = map (T.append "tool-" . T.singleton) ['a' .. 'h']

object :: [(Text, Json)] -> Json
object = JsonObject . Map.fromList

-- | The recipe from looks that say this, by the lines of each.
recipeFrom :: (Monad m) => ([Text] -> m Json) -> m (Either Text Recipe)
recipeFrom look =
  draftOf (app ["[dependencies]", "tls = \"1\""]) >>= \draft -> case draftLook <$> draft of
    Left message -> pure (Left message)
    Right Nothing -> pure (Left "takes no look")
    Right (Just recipeOf) -> recipeOf (Looks (Servers unserved unserved) (fmap Right . look))
  where
    unserved _ = pure (Left "nothing is to be fetched")

answered :: ([Text] -> Json) -> Either Text Recipe
answered look = runIdentity (recipeFrom (Identity . look))

-- | Whether the lines of a look give the build this package.
gives :: Text -> [Text] -> Bool
gives package = any ((("pkgs." <> package) `elem`) . T.words)

-- | The inputs in a recipe, and its notes.
inputsOf :: Recipe -> ([Text], [Text])
inputsOf recipe = (filter ("Inputs" `T.isInfixOf`) (map T.strip (recipeExpression recipe)), recipeNotes recipe)

testInitCargo :: IO [Bool]
testInitCargo = do
  putStrLn "init Rust:"
  sequence
    [ runTest "the build scripts of a crate that a build takes are asked"
        $ allFailures . map assertAsks
        $ [ ("a crate below one", tlsSys, app ["[dependencies]", "tls = \"1\""]),
            ("no such crate", Nothing, app ["[dependencies]", "quiet = \"1\""]),
            ("one for a system", tlsSys, app ["[target.'cfg(windows)'.dependencies]", "tls = \"1\""]),
            ("one for tests", Nothing, app ["[dev-dependencies]", "tls = \"1\""]),
            ("the project's own script", Just "app 1.0.0", app ["[build-dependencies]", "pkg-config = \"0.3\""]),
            ("a crate that links by name", Just "sdl2-sys 0.38.1", app ["[dependencies]", "sdl2 = \"0.38\""]),
            ("one that does so with a feature", Just "ash 0.38.0", app ["[dependencies]", "ash = { version = \"0.38\", features = [\"linked\"] }"]),
            ("one that has it from the project's", Just "ash 0.38.0", app ["[dependencies]", "ash = \"0.38\"", "[features]", "default = [\"ash/linked\"]"]),
            ("one without it", Nothing, app ["[dependencies]", "ash = \"0.38\""])
          ],
      runTest "those of an optional crate are asked where a default feature takes it"
        $ allFailures . map assertAsks
        $ [ (label, crates, app (["[dependencies]", "tls = { version = \"1\", optional = true }", "secure = { package = \"tls\", version = \"1\", optional = true }", "[features]"] <> features))
          | (label, crates, features) <-
              [ ("no feature", Nothing, []),
                ("another feature", Nothing, ["net = [\"dep:tls\"]"]),
                ("its own name", tlsSys, ["default = [\"tls\"]"]),
                ("another name", tlsSys, ["default = [\"secure\"]"]),
                ("dep:", tlsSys, ["default = [\"net\"]", "net = [\"dep:tls\"]"]),
                ("a feature of it", tlsSys, ["default = [\"tls/std\"]"]),
                ("a feature of it, if taken", Nothing, ["default = [\"tls?/std\"]"])
              ]
          ],
      runTest "a crate of the project's own is built with the features that its user asks for"
        $ allFailures . map assertAsks
        $ [ ("the default", tlsSys, withInner ["[dependencies]", "inner = { path = \"inner\" }"]),
            ("without it", Nothing, withInner ["[dependencies]", "inner = { path = \"inner\", default-features = false }"]),
            ("by name", tlsSys, withInner ["[dependencies]", "inner = { path = \"inner\", default-features = false, features = [\"tls\"] }"]),
            ("by a feature of the user's", tlsSys, withInner ["[dependencies]", "inner = { path = \"inner\", default-features = false }", "[features]", "default = [\"inner/tls\"]"]),
            ("of the workspace", Nothing, withInner (shared <> ["[dependencies]", "inner = { workspace = true }"])),
            ("of the workspace, with it", tlsSys, withInner (shared <> ["[dependencies]", "inner = { workspace = true, default-features = true }"])),
            ("a member that is not built", Nothing, withInner ["[workspace]", "members = [\"inner\"]"]),
            ("in place of a release", tlsSys, withInner ["[dependencies]", "inner = { path = \"inner\", default-features = false }", "[patch.crates-io]", "inner = { path = \"inner\" }"])
          ],
      runTest "the features that only tests ask for count with the first version of cargo's resolver"
        $ allFailures . map assertAsks
        $ [ ("no edition", tlsSys, withInner (testing "inner")),
            ("an edition", Nothing, withInner ("edition = \"2021\"" : testing "inner")),
            ("an edition, and the resolver", tlsSys, withInner (["edition = \"2021\"", "resolver = \"1\""] <> testing "inner")),
            ("the workspace's edition", Nothing, withInner ("edition.workspace = true" : testing "inner" <> ["[workspace.package]", "edition = \"2024\""])),
            ("no package at the root", tlsSys, workspaceOf appAlone),
            ("no package at the root, and the resolver", Nothing, workspaceOf (appAlone <> ["resolver = \"2\""]))
          ],
      runTest "of a workspace whose members are not known each crate of the lock counts" $
        assertAsks ("a pattern", Just "app 1.0.0, ash 0.38.0, sdl2-sys 0.38.1, tls-sys 0.9.1", workspaceOf ["members = [\"app\", \"other/[a-z]*\"]", "resolver = \"2\""]),
      runTest "the look is given the project as the recipe has it, and the crates that ask" $
        assertEqual
          "lines"
          [ [ "let",
              "  look = nova-pkgs + \"/init/cargo-look.nix\";",
              "in",
              "if builtins.pathExists look then import look {",
              "  version = 1;",
              "  recipe = pkgs.rustPlatform.buildRustPackage {",
              "    pname = \"app\";",
              "    version = \"1.0.0\";",
              "    src = builtins.path {",
              "      name = \"app-source\";",
              "      path = project;",
              "      filter = path: type: !(baseNameOf path == \".git\" || builtins.elem (baseNameOf path) [ \"target\" \"result\" \"result-bundle\" \"default.nix\" ] && builtins.pathExists (dirOf path + \"/Cargo.lock\"));",
              "    };",
              "    cargoLock.lockFile = project + \"/Cargo.lock\";",
              "    nativeBuildInputs = [ pkgs.pkg-config ];",
              "  };",
              "  finders = [ \"ash\" \"bindgen\" \"cmake\" \"libffi-sys\" \"libmpv-sys\" \"libmpv2-sys\" \"nasm-rs\" \"pkg-config\" \"pq-sys\" \"prost-build\" \"pyo3-ffi\" \"python3-sys\" \"sdl2-sys\" \"sdl3-sys\" \"system-deps\" \"vcpkg\" ];",
              "}",
              "else",
              "  { refusal = \"this commit of nova-pkgs cannot look at a Rust project; name a newer one with --nova-pkgs, or leave the flag out for the newest\"; }"
            ]
          ]
          (fst (recipeFrom (\look -> ([look], answering [] "")))),
      runTest "a project whose scripts need nothing has the recipe of its files" $
        assertEqual
          "recipe"
          (withoutNotes . draftRecipe <$> runIdentity (draftOf (app ["[dependencies]", "tls = \"1\""])))
          (answered (const (answering [] ""))),
      runTestM "a recipe has every package that a script needs, each found after the one before" $
        quickly $
          QC.forAll (QC.listOf (QC.oneof [(,) "program" <$> QC.elements programs, (,) <$> QC.elements ["pkg-config", "link"] <*> QC.elements libraries])) $ \needed ->
            let look given = answering (take 1 [["a", "1.0.0", kind, name] | (kind, name) <- needed, not (gives name given)]) ""
                packages kinds = Set.toList (Set.fromList [name | (kind, name) <- needed, kind `elem` kinds])
                list input items = [input <> " = [ " <> T.unwords (map ("pkgs." <>) items) <> " ];" | not (null items)]
                expected
                  | null needed = []
                  | otherwise = list "nativeBuildInputs" ("pkg-config" : packages ["program"]) <> list "buildInputs" (packages ["pkg-config", "link"])
             in (inputsOf <$> answered look) QC.=== Right (expected, []),
      runTest "what the set does not have is named with the crate that needs it" $
        assertEqual
          "refusal"
          (Left "nova-pkgs does not have what the project needs: libpq (pq-sys 0.7.5), pq (pq-sys 0.7.5)")
          (answered (const (answering [["pq-sys", "0.7.5", "pkg-config", "libpq"], ["pq-sys", "0.7.5", "link", "pq"], ["tls-sys", "0.9.1", "pkg-config", "openssl"]] ""))),
      runTest "with it, a script that stops for another reason is quoted" $
        assertEqual
          "refusal"
          (Left ("nova-pkgs does not have what the project needs: pq (pq-sys 0.7.5)\n" <> stops))
          (answered (const (answering [["pq-sys", "0.7.5", "link", "pq"]] (scriptStops <> "\n")))),
      runTest "a name that the set does not have is no need where a script takes another" $
        assertEqual
          "inputs"
          (Right (withOpenssl, []))
          (inputsOf <$> answered (\given -> if gives "openssl" given then answering [] "" else answering [["tls-sys", "0.9.1", "pkg-config", "openssl11"], ["tls-sys", "0.9.1", "pkg-config", "openssl"]] "stopped\n")),
      runTest "a script that stops for another reason is quoted" $
        allFailures
          [ assertEqual label (Right (inputs, [stops])) (inputsOf <$> answered (const (answering asked (scriptStops <> "\n"))))
          | (label, inputs, asked) <-
              [ ("asks for nothing", [], []),
                ("asks the toolchain", [], [["tls-sys", "0.9.1", "link", "m"]]),
                ("has what it asks for", withOpenssl, [["tls-sys", "0.9.1", "pkg-config", "openssl"]])
              ]
          ],
      runTest "a look that fails is not one that says that nothing is needed" $
        allFailures
          [ assertEqual label (Right (inputs, [notAsked "tls-sys 0.9.1" "cargo stopped before it had run them all:\n\nerror: cannot run rustc: error 2"])) (inputsOf <$> answered (\given -> answering asked (if gives "openssl" given || null asked then "error: cannot run rustc: error 2\n" else scriptStops)))
          | (label, inputs, asked) <-
              [ ("at once", [], []),
                ("after another", withOpenssl, [["tls-sys", "0.9.1", "pkg-config", "openssl"]])
              ]
          ],
      runTest "of what a script says, the note has the end, below the name of its crate" $
        let stop name = "error: failed to run custom build command for `" <> name <> " v1.0.0`"
            said count = [T.pack ("  line " <> show line) | line <- [1 .. count :: Int]]
         in assertEqual
              "note"
              (Right [T.intercalate "\n" (["cargo stops when init looks at the project, and is likely to in a build of it:", "", stop "a"] <> drop 5 (said 25) <> [stop "b"] <> said 2)])
              (recipeNotes <$> answered (const (answering [] (T.unlines ([stop "a"] <> said 25 <> [stop "b"] <> said 2))))),
      runTest "a set that refuses the look leaves the recipe of the files, and the note says why" $
        assertEqual "inputs" (Right ([], [notAsked "tls-sys 0.9.1" "too old"])) (inputsOf <$> answered (const (object [("refusal", JsonString "too old")]))),
      runTest "an answer in another form is refused" $
        allFailures
          [ assertEqual label (Left "the package set answers in a form this nova-nix does not read, so it is for another version of nova-nix") (answered (const answer))
          | (label, answer) <-
              [ ("no object", JsonArray []),
                ("no names", object [("asked", JsonString ""), ("stopped", JsonString "")]),
                ("no words", object [("names", names), ("asked", JsonString "")]),
                ("another kind", answering [["a", "1.0.0", "framework", "x"]] ""),
                ("no kind", answering [["a", "1.0.0", "x"]] "")
              ]
          ]
    ]
  where
    tlsSys = Just "tls-sys 0.9.1"
    withOpenssl = ["nativeBuildInputs = [ pkgs.pkg-config ];", "buildInputs = [ pkgs.openssl ];"]
    scriptStops = "error: failed to run custom build command for `tls-sys v0.9.1`\n  its words"
    stops = "cargo stops when init looks at the project, and is likely to in a build of it:\n\n" <> scriptStops
    -- A package that has inner with nothing on, and with its default for tests.
    testing inner = ["[dependencies]", "inner = { path = \"" <> inner <> "\", default-features = false }", "[dev-dependencies]", "inner = { path = \"" <> inner <> "\" }"]
    appAlone = ["members = [\"app\"]", "default-members = [\"app\"]"]
    workspaceOf settings = withInner [] <> [("Cargo.toml", T.unlines ("[workspace]" : settings)), ("app/Cargo.toml", manifest "app" (testing "../inner")), ("app/src/main.rs", "")]
    shared = ["[workspace.dependencies]", "inner = { path = \"inner\", default-features = false }"]
    withoutNotes recipe = recipe {recipeNotes = []}
