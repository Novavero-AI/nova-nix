-- | @nova-nix init@ for a CMake project: what it reads of the package set's
-- look at one, the names of the set's libraries, what the project downloads,
-- and the recipe that it writes from the looks, or why there is none.
module Test.InitCMake
  ( testInitCMake,
  )
where

import Control.Monad (void)
import Control.Monad.Except (runExceptT)
import Data.ByteString (ByteString)
import Data.Char (toLower, toUpper)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Eval.DirEntry (NodeKind (..))
import Nix.Init.CMake (cmakeRecipe)
import Nix.Init.CMake.Download (Checked (..), Commit (..), Download (..), Origin (..), RemoteFile (..), Sources (..), Submodules (..), downloadBindings, downloadCopies, pinContent, pinFile)
import Nix.Init.CMake.Facts (Build (..), Call (..), Facts (..), Outcome (..), Owner (..), Rule (..), RuleKind (..), Target (..), TargetKind (..), readFacts)
import Nix.Init.Library (Asked (..), Provider (..), provider, readLibraryNames)
import Nix.Init.Recipe (FileHashes (..), Folder (..), Looks (..), Recipe (..), Servers (..), definition, hashesOf, letLines, nixString)
import Nix.Json (Json (..), renderJson)
import Test.Harness (allFailures, andThen, assertEqual, bytesText, quickly, runTest, runTestM)
import Test.Init (folderOfFiles, listingOf)
import qualified Test.QuickCheck as QC

-- | The files of a look at a small project that brings another along.
lookFiles :: Map Text Text
lookFiles =
  Map.fromList
    [ ("status", "0\n"),
      ("errors", ""),
      ( "trace",
        T.unlines
          [ "{\"args\":[\"Threads\",\"REQUIRED\"],\"cmd\":\"Find_Package\",\"file\":\"CMakeLists.txt\",\"frame\":1,\"line\":7,\"time\":1.5}",
            "{\"args\":[\"\",\"one;two;;\",\";\",\"a \\ufffd\"],\"cmd\":\"set\",\"file\":\"src/CMakeLists.txt\",\"line\":12}"
          ]
      ),
      ("fetched", "json\nFmt\n"),
      ("not-found", "Vulkan;Doxygen"),
      ("cache", "# a comment: of=CMake\r\n//Help: text=1\r\n\r\nCMAKE_PROJECT_NAME:STATIC=app\r\nZ:FILEPATH=C:/a=b\r\nEMPTY:INTERNAL=\r\n"),
      ( "codemodel.json",
        "{\"configurations\":[{\"name\":\"Release\",\
        \\"projects\":[{\"name\":\"app\"},{\"name\":\"brought\"}],\
        \\"directories\":[{\"jsonFile\":\"top.json\",\"projectIndex\":0},{\"jsonFile\":\"below.json\",\"projectIndex\":1}],\
        \\"targets\":[{\"jsonFile\":\"app.json\",\"projectIndex\":0},{\"jsonFile\":\"helper.json\",\"projectIndex\":1}]}]}"
      ),
      ("reply/top.json", "{\"installers\":[{\"type\":\"target\"},{\"type\":\"export\"}]}"),
      ("reply/below.json", "{}"),
      ( "reply/app.json",
        "{\"id\":\"app::@1\",\"name\":\"app\",\"type\":\"EXECUTABLE\",\"nameOnDisk\":\"app.exe\",\
        \\"artifacts\":[{\"path\":\"app.exe\"}],\"dependencies\":[{\"id\":\"helper::@2\"}],\
        \\"link\":{\"commandFragments\":[{\"fragment\":\"-lz -lm\",\"role\":\"libraries\"}]}}"
      ),
      ("reply/helper.json", "{\"id\":\"helper::@2\",\"name\":\"helper\",\"type\":\"UTILITY\"}"),
      ("built", "app.exe\nmain.obj\n"),
      ("installed", "app.exe\n.\n"),
      ("stopped", " file INSTALL cannot find\r\n  \"x\" "),
      ("unlinked", "z\n")
    ]

facts :: Facts
facts =
  Facts
    { factsCalls =
        [ Call "find_package" "CMakeLists.txt" 7 ["Threads", "REQUIRED"],
          Call "set" "src/CMakeLists.txt" 12 ["", "one", "two", "a \xFFFD"]
        ],
      factsFetched = ["json", "Fmt"],
      factsNotFound = Set.fromList ["Vulkan", "Doxygen"],
      factsCache = Map.fromList [("CMAKE_PROJECT_NAME", "app"), ("Z", "C:/a=b"), ("EMPTY", "")],
      factsOutcome =
        Configured
          Build
            { buildTargets =
                [ Target "app::@1" "app" Program RootProject (Just "app.exe") ["app.exe"] ["helper::@2"] ["-lz -lm"],
                  Target "helper::@2" "helper" OtherTarget (InnerProject "brought") Nothing [] [] []
                ],
              buildRules = [Rule RootProject OtherRule, Rule RootProject ExportRule],
              buildFiles = Set.fromList ["app.exe", "main.obj"],
              buildInstalled = Set.fromList ["app.exe", "."],
              buildStopped = Just "file INSTALL cannot find \"x\"",
              buildUnlinked = Set.singleton "z"
            }
    }

-- | The names of a package set, which has two spellings of one.
libraryKinds :: Map Text Json
libraryKinds =
  Map.fromList
    [ ("cmake", object ([("ZLIB", JsonString "zlib"), ("Threads", JsonNull), ("PkgConfig", JsonString "pkg-config"), ("sdl2", JsonString "lower"), ("SDL2", JsonString "upper"), ("Vulkan", JsonString "vulkan-loader"), ("Vulkan::glslc", JsonString "shaderc")] <> [(name, JsonString name) | name <- packages])),
      ("pkg-config", object [("sdl2", JsonString "SDL2")]),
      ("link", object [("z", JsonString "zlib"), ("m", JsonNull)]),
      ("program", object [("Spirv-opt", JsonString "spirv-tools")])
    ]

-- | Packages, each of which takes one look.
packages :: [Text]
packages = map (T.append "part-" . T.singleton) ['a' .. 't']

object :: [(Text, Json)] -> Json
object = JsonObject . Map.fromList

-- | A hash of git, of this digit.
commitOf :: Char -> Text
commitOf = T.replicate 40 . T.singleton

repository, archive :: Text
repository = "https://example.invalid/git"
archive = "https://example.invalid/one"

-- | What the servers hold.  One of them has no HEAD, and one is no git server.
served :: Map Text ByteString
served =
  Map.fromList
    [ (archive, held),
      ( repository <> "/info/refs?service=git-upload-pack",
        refs
          [ ('1', "HEAD\0multi_ack symref=HEAD:refs/heads/main"),
            ('8', "refs/heads/a/origin/b"),
            ('1', "refs/heads/main"),
            ('2', "refs/heads/next"),
            ('3', "refs/heads/same"),
            ('4', "refs/tags/R_2"),
            ('4', "refs/tags/main"),
            ('6', "refs/tags/noted"),
            ('7', "refs/tags/noted^{}"),
            ('5', "refs/tags/same"),
            ('3', "refs/tags/v3")
          ]
      ),
      ("https://example.invalid/page/info/refs?service=git-upload-pack", held),
      ("https://example.invalid/headless/info/refs?service=git-upload-pack", refs [('9', "refs/heads/master\0multi_ack")])
    ]
  where
    refs = listingOf . map (\(digit, name) -> TE.encodeUtf8 (commitOf digit) <> " " <> name <> "\n")

held :: ByteString
held = "held\n"

hashOf :: Text -> Text
hashOf = fromMaybe "" . fileHash (hashesOf held)

servers :: Servers Identity
servers = Servers (pure . fetched) (pure . fmap hashesOf . fetched)
  where
    fetched url = maybe (Left (url <> " does not answer")) Right (Map.lookup url served)

-- | A project with a file, an earlier build, a folder of git and a link.
sources :: Sources Identity
sources =
  Sources
    { sourcesFolder = folder {folderKind = \path -> if path == "held/link" then pure (Just SymlinkNode) else folderKind folder path},
      sourcesBuildFolder = "build",
      sourcesServers = servers
    }
  where
    folder = folderOfFiles "app" (Map.fromList [(path, held) | path <- ["held/README", "held/link", "build/README", "older/CMakeCache.txt", "older/README", "ext/.git/config"]])

-- | The download of a content that is declared with these arguments.
pinned :: [Text] -> Either Text (Either Text Download)
pinned = runIdentity . runExceptT . pinContent sources "x"

-- | The download of a file from the archive to this path.
pinnedFile :: Text -> [Text] -> Either Text (Either Text Download)
pinnedFile path = runIdentity . runExceptT . pinFile sources archive path

-- ---------------------------------------------------------------------------
-- Made-up projects
-- ---------------------------------------------------------------------------

-- | The files of a look that says these facts.
filesOf :: Facts -> Map Text Text
filesOf project =
  Map.fromList $
    [ ("trace", T.unlines (map (written . callJson) (factsCalls project))),
      ("fetched", T.unlines (factsFetched project)),
      ("not-found", T.intercalate ";" (Set.toList (factsNotFound project))),
      ("cache", T.unlines [name <> ":STRING=" <> value | (name, value) <- Map.toList (factsCache project)])
    ]
      <> case factsOutcome project of
        Stopped message -> [("status", "1\n"), ("errors", message)]
        Configured build ->
          [ ("status", "0\n"),
            ("codemodel.json", written (object [("configurations", JsonArray [modelJson build])])),
            ("built", T.unlines (Set.toList (buildFiles build))),
            ("installed", T.unlines (Set.toList (buildInstalled build))),
            ("stopped", fromMaybe "" (buildStopped build)),
            ("unlinked", T.unlines (Set.toList (buildUnlinked build)))
          ]
            <> [("reply/" <> targetId one, written (targetJson one)) | one <- buildTargets build]
            <> [("reply/folder " <> name, written (object [("installers", JsonArray [ruleJson rule | rule <- buildRules build, ownerName (ruleOwner rule) == name])])) | name <- projectNames]
  where
    written = TE.decodeUtf8 . renderJson
    callJson one =
      object
        [ ("cmd", JsonString (callCommand one)),
          ("file", JsonString (callFile one)),
          ("line", JsonInt (callLine one)),
          ("args", JsonArray (map JsonString (callArguments one)))
        ]
    modelJson build =
      object
        [ ("projects", JsonArray [object [("name", JsonString name)] | name <- projectNames]),
          ("directories", JsonArray [object [("projectIndex", JsonInt index), ("jsonFile", JsonString ("folder " <> name))] | (index, name) <- zip [0 ..] projectNames]),
          ("targets", JsonArray [object [("projectIndex", JsonInt (if targetOwner one == RootProject then 0 else 1)), ("jsonFile", JsonString (targetId one))] | one <- buildTargets build])
        ]
    projectNames = ["app", "brought"]
    ownerName owner = case owner of
      RootProject -> "app"
      InnerProject name -> name
    ruleJson rule = object [("type", JsonString (if ruleKind rule == ExportRule then "export" else "target"))]
    targetJson one =
      object $
        [ ("id", JsonString (targetId one)),
          ("name", JsonString (targetName one)),
          ("type", JsonString (typeOf (targetKind one))),
          ("artifacts", JsonArray [object [("path", JsonString path)] | path <- targetArtifacts one]),
          ("dependencies", JsonArray [object [("id", JsonString needed)] | needed <- targetNeeds one]),
          ("link", object [("commandFragments", JsonArray [object [("fragment", JsonString link)] | link <- targetLinks one])])
        ]
          <> [("nameOnDisk", JsonString name) | Just name <- [targetFileName one]]
    typeOf kind = case kind of
      Program -> "EXECUTABLE"
      DynamicLibrary -> "SHARED_LIBRARY"
      StaticLibrary -> "STATIC_LIBRARY"
      OtherTarget -> "UTILITY"

-- | A project that CMake configures, with a program and no install rule.
made :: Facts
made = Facts [] [] Set.empty (Map.fromList [("CMAKE_PROJECT_NAME", "app"), ("CMAKE_PROJECT_VERSION", "1.2")]) (Configured (building [app]))

-- | A project with these calls.
calling :: [Call] -> Facts
calling calls = made {factsCalls = calls}

-- | The same where CMake stops with this message.
stopping :: Text -> Facts -> Facts
stopping message project = project {factsOutcome = Stopped message}

-- | A build of these targets, which has no install rule.
building :: [Target] -> Build
building targets = Build targets [] (Set.fromList (concatMap targetArtifacts targets)) Set.empty Nothing Set.empty

-- | One whose rules install these files.
installing :: [Text] -> Build -> Build
installing files build = build {buildRules = [Rule RootProject OtherRule | _ <- files], buildInstalled = Set.fromList files}

app :: Target
app = targetOf Program "app.exe"

-- | A target of the root project that makes a file.
targetOf :: TargetKind -> Text -> Target
targetOf kind path = Target path name kind RootProject (Just name) [path] [] []
  where
    name = T.takeWhileEnd (/= '/') path

-- | The same of the project that the root brings along.
inner :: Target -> Target
inner one = one {targetOwner = InnerProject "brought"}

call :: Text -> [Text] -> Call
call command = Call command "CMakeLists.txt" 7

declare :: Text -> [Text] -> Call
declare name = call "fetchcontent_declare" . (name :)

-- | A call that downloads the archive to this path.
fetchTo :: Text -> [Text] -> Call
fetchTo path = call "file" . (["DOWNLOAD", archive, path] <>)

-- | The answer to a project in a folder that holds these files, whose look
-- says this where its recipe has these lines.
answerIn :: Text -> [(FilePath, ByteString)] -> ([Text] -> Facts) -> Either Text Recipe
answerIn name files project = runIdentity (cmakeRecipe [] (folderOfFiles name (Map.fromList files)) (Looks servers (lookAt project)))

-- | A look at this project, by the lines of its recipe.
lookAt :: (Applicative m) => ([Text] -> Facts) -> [Text] -> m (Either Text Json)
lookAt project recipe = pure (Right (object [("names", JsonObject libraryKinds), ("files", JsonObject (JsonString <$> filesOf (project recipe)))]))

answerTo :: ([Text] -> Facts) -> Either Text Recipe
answerTo = answerIn "folder" [("held/README", held)]

-- | The answer to a project whose looks all say the same.
answer :: Facts -> Either Text Recipe
answer = answerTo . const

-- | A project that stops without these contents, by the lines of a recipe.
fetching :: ([Text] -> [Call]) -> [Text] -> [Text] -> Facts
fetching calls contents recipe
  | null gone = calling (calls recipe)
  | otherwise = (stopping "no\n" (calling (calls recipe))) {factsFetched = gone}
  where
    gone = filter (not . has recipe) contents

-- | Whether the recipe of these lines downloads a content.
has :: [Text] -> Text -> Bool
has recipe content = any (("/_deps/" <> content <> "-src") `T.isSuffixOf`) recipe

-- | The lines of a recipe after its source, without the indentation.
attributesOf :: Recipe -> [Text]
attributesOf = map (T.drop 2) . takeWhile (/= "}") . drop 1 . dropWhile (/= "  };") . dropWhile (/= "  src = builtins.path {") . recipeExpression

tools :: Text
tools = "nativeBuildInputs = [ pkgs.cmake pkgs.ninja ];"

-- | The lines that copy these files, where no rule installs any, and where
-- one does.
installPhase, postInstall :: [Text] -> [Text]
installPhase files = ["installPhase = ''", "  runHook preInstall"] <> copies files <> ["  runHook postInstall", "'';"]
postInstall files = ["postInstall = ''"] <> copies files <> ["'';"]

copies :: [Text] -> [Text]
copies files = "  mkdir -p \"$out/bin\"" : ["  cp " <> one <> " \"$out/bin\"" | one <- files]

noRules, downloading, unhashed :: Text
noRules = "no install rule of the project's own puts a file in the package, so it holds the programs and DLLs alone, and no file that they read when they run"
downloading = "the project downloads these when it is configured or built, which nova-nix init does not pin: "
unhashed = "the project gives no hash of these downloads, and the recipe has them as they are today: "

-- | What is said of a project that stops with this message.
after :: Text -> Text
after message = "the project does not build:\n\n" <> message

testInitCMake :: IO [Bool]
testInitCMake = do
  putStrLn "init CMake:"
  sequence
    [ runTest "the facts of a look are in its files" $
        assertEqual "facts" (Right facts) (readFacts lookFiles),
      runTest "a look at a project that CMake stops at has its errors, and no build" $
        assertEqual
          "facts"
          (Right facts {factsOutcome = Stopped "CMake Error\n"})
          (readFacts (Map.fromList [("status", "1\n"), ("errors", "CMake Error\n")] <> Map.restrictKeys lookFiles (Set.fromList ["trace", "fetched", "not-found", "cache"]))),
      runTest "a file of a look that is missing or has another form is named" $
        allFailures
          [ assertEqual name (Left expected) (readFacts files)
          | (name, expected, files) <-
              [ ("missing", "the package set's look at the project has no file reply/app.json", Map.delete "reply/app.json" lookFiles),
                ("another form", "this nova-nix cannot read the file reply/top.json of the package set's look at the project: it has another form", Map.insert "reply/top.json" "[]" lookFiles),
                ("no such project", "this nova-nix cannot read the file codemodel.json of the package set's look at the project: it has another form", Map.adjust (T.replace "\"projectIndex\":1" "\"projectIndex\":2") "codemodel.json" lookFiles)
              ]
          ],
      runTest "a library is found by the first name that the set has" $
        allFailures
          [ assertEqual (T.unwords wanted) (Right expected) ((\names -> provider names asked wanted) <$> readLibraryNames (JsonObject libraryKinds))
          | (asked, wanted, expected) <-
              [ (CMakePackage, ["ZLIB"], Just (Package "zlib")),
                (CMakePackage, ["Threads"], Just Toolchain),
                (CMakePackage, ["sdl2"], Just (Package "lower")),
                (CMakePackage, ["Sdl2"], Just (Package "upper")),
                (PkgConfigModule, ["sdl3", "sdl2"], Just (Package "SDL2")),
                (PkgConfigModule, ["SDL2"], Nothing),
                (LinkedLibrary, ["zlib", "m", "z"], Just Toolchain),
                (LinkedLibrary, [], Nothing),
                (ProgramFile, ["opt", "SPIRV-OPT.EXE"], Just (Package "spirv-tools"))
              ]
          ],
      runTest "a package set may list no programs" $
        assertEqual "provider" (Right Nothing) ((\names -> provider names ProgramFile ["spirv-opt"]) <$> readLibraryNames (JsonObject (Map.delete "program" libraryKinds))),
      runTest "libraries in another form are refused" $
        allFailures
          [ assertEqual label (Left "the package set lists its libraries in a form that this nova-nix does not read") (void (readLibraryNames json))
          | (label, json) <- [("no object", JsonArray []), ("no kinds", JsonObject Map.empty), ("a number", JsonObject (Map.insert "link" (object [("z", JsonInt 1)]) libraryKinds))]
          ],
      runTest "a GIT_TAG is the commit that git takes for it, or a branch's newest" $
        allFailures
          [ assertEqual tag (Right expected) (fmap origin <$> pinned ["GIT_REPOSITORY", repository, "GIT_TAG", tag])
          | (tag, expected) <-
              [ ("R_2", Right ('4', Nothing)),
                ("main", Right ('1', Just "main")),
                ("same", Right ('5', Nothing)),
                ("origin/same", Right ('3', Just "same")),
                ("noted", Right ('7', Nothing)),
                ("next", Right ('2', Just "next")),
                ("a/origin/b", Right ('8', Just "a/origin/b")),
                ("origin/a/origin/b", Right ('8', Just "a/origin/b")),
                (commitOf 'A', Right ('a', Nothing)),
                ("", Left (repository <> " has no tag and no branch master, so GIT_TAG has to be a whole commit")),
                ("HEAD", Left (repository <> " has no tag and no branch HEAD, so GIT_TAG has to be a whole commit"))
              ]
          ],
      runTest "a server that has no HEAD tells its refs, and one that does not answer refuses the recipe" $
        assertEqual "headless" (Right (Right ('9', Just "master"))) (fmap origin <$> pinned ["GIT_REPOSITORY", "https://example.invalid/headless"])
          `andThen` assertEqual "gone" (Left "https://example.invalid/gone does not answer") (pinned ["URL", "https://example.invalid/gone"]),
      runTest "a file is not fetched whose hash init cannot check" $
        assertEqual "refused" (Right (Left "init cannot check the SHA384 hash that the project gives it")) (pinned ["URL", "https://example.invalid/gone", "URL_HASH", "SHA384=" <> commitOf '0']),
      runTest "GIT_SUBMODULES that is given nothing means all of them, and an empty text none" $
        assertEqual
          "submodules"
          [Right (Right WithSubmodules), Right (Right WithoutSubmodules)]
          [fmap submodules <$> pinned (["GIT_REPOSITORY", repository, "GIT_TAG", "v3", "GIT_SUBMODULES"] <> value) | value <- [[], [""]]],
      runTest "options that do not change what is downloaded are not refused, and a missing hash is told" $
        allFailures
          [ assertEqual (T.unwords arguments) (Right (Right (Content "x" (Remote (RemoteFile archive (hashOf "sha256") expected))))) (pinned (["URL", archive] <> arguments))
          | (expected, arguments) <-
              [ (Unchecked, T.words "UPDATE_COMMAND BUILD_COMMAND make all DOWNLOAD_NO_PROGRESS TRUE SOURCE_SUBDIR JUCE SYSTEM FIND_PACKAGE_ARGS NAMES OTHER PATCH_COMMAND x"),
                (Unchecked, ["PATCH_COMMAND", ""]),
                (Unchecked, ["URL_HASH", "none"]),
                (Checked, ["URL_MD5", T.toUpper (hashOf "md5")]),
                (Checked, ["https://example.invalid/two", "URL_HASH", "SHA512=" <> hashOf "sha512"])
              ]
          ],
      runTest "a content of the project is a file or a folder in it, and not in a build folder, in git's or behind a link" $
        allFailures
          [ assertEqual url (Right (maybe (Left elsewhere) (Right . Content "x") expected)) (pinned ["URL", url])
          | (url, expected) <-
              [ ("held/README", Just (ProjectFile "held/README")),
                ("./held/x/..//../Held", Just (ProjectFolder "Held")),
                ("BUILD/README", Nothing),
                ("held/../build/README", Nothing),
                ("../app/held", Nothing),
                ("held/..", Nothing),
                ("older", Nothing),
                ("older/README", Nothing),
                ("ext/.git/config", Nothing),
                ("held/link", Nothing),
                ("held/gone.zip", Nothing),
                ("git@example.invalid:x", Nothing)
              ]
          ],
      runTest "a content that the recipe cannot have is refused with the reason" $
        allFailures
          [ assertEqual (T.unwords arguments) (Right (Left reason)) (pinned arguments)
          | (reason, arguments) <-
              [("it uses " <> name, ["GIT_REPOSITORY", repository, name, "git", "apply"]) | name <- ["PATCH_COMMAND", "UPDATE_COMMAND", "DOWNLOAD_COMMAND", "SOURCE_DIR", "HTTP_HEADER", "AN_OPTION_OF_A_LATER_CMAKE"]]
                <> [ ("it uses GIT_SUBMODULES_RECURSE", ["GIT_REPOSITORY", repository, "GIT_SUBMODULES_RECURSE", "OFF"]),
                     ("GIT_SUBMODULES names some of its submodules, and init takes all or none", ["GIT_REPOSITORY", repository, "GIT_SUBMODULES", "MID"]),
                     ("its URL is a list without a hash, of which CMake takes the first that answers", ["URL", archive, "https://example.invalid/two"]),
                     (elsewhere, ["GIT_REPOSITORY", "git@example.invalid:x", "URL", archive]),
                     ("https://example.invalid/page/info/refs?service=git-upload-pack answers with something else than git's list of branches and tags", ["GIT_REPOSITORY", "https://example.invalid/page"]),
                     ("it does not have the SHA256 hash that the project gives it", ["URL", archive, "URL_HASH", "SHA256=" <> commitOf '0']),
                     ("it does not have the MD5 hash that the project gives it", ["URL", archive, "URL_MD5", commitOf 'A']),
                     ("init cannot check the SHA3_256 hash that the project gives it", ["URL", archive, "URL_HASH", "SHA3_256=" <> commitOf '0']),
                     ("it does not have the SHA1 hash that the project gives it", ["URL", "held/README", "URL_HASH", "SHA1=" <> commitOf '0'])
                   ]
          ],
      runTest "a file that a call downloads is one of the build folder" $
        assertEqual "options" (Right (Right (BuildFile "a/words" (RemoteFile archive (hashOf "sha256") Checked)))) (pinnedFile "build/a/words" ["STATUS", "THE_STATUS", "LOG", "THE_LOG", "EXPECTED_HASH", "SHA1=" <> hashOf "sha1"])
          `andThen` assertEqual "another path" (Right (Left "its path does not start with CMAKE_BINARY_DIR")) (pinnedFile "cmake/words" [])
          `andThen` assertEqual "a range" (Right (Left "it uses RANGE_START")) (pinnedFile "build/words" ["RANGE_START", "5"])
          `andThen` assertEqual "another address" (Right (Left "init pins what is at an http address")) (runIdentity (runExceptT (pinFile sources "ftp://example.invalid/one" "build/words" []))),
      runTest "a recipe binds what it downloads and copies it to where CMake looks" $
        let file = RemoteFile archive "00" Checked
            commit = Commit repository (commitOf '7') "a\r${b}" Nothing
            downloads =
              [ Content "lua" (Remote file),
                Content "own" (ProjectFolder "held"),
                Content "ray" (GitCommit (commit WithSubmodules)),
                Content "sfml.x" (GitCommit (commit WithoutSubmodules) {commitTag = commitOf '7'}),
                Content "words" (ProjectFile "held/READ ME"),
                BuildFile "a/${b}'s" file,
                BuildFile "let" file
              ]
         in assertEqual
              "recipe"
              [ "let",
                "  # What CMake would download.",
                "  downloads = {",
                "    lua-src = pkgs.fetchurl {",
                "      name = \"download\";",
                "      url = \"https://example.invalid/one\";",
                "      sha256 = \"00\";",
                "    };",
                "    ray-src = builtins.fetchGit {",
                "      url = \"https://example.invalid/git\";",
                "      rev = \"" <> commitOf '7' <> "\"; # \"a\\r\\${b}\"",
                "      shallow = true;",
                "      submodules = true;",
                "    };",
                "    \"sfml.x-src\" = builtins.fetchGit {",
                "      url = \"https://example.invalid/git\";",
                "      rev = \"" <> commitOf '7' <> "\";",
                "      shallow = true;",
                "      submodules = false;",
                "      exportIgnore = false;",
                "    };",
                "    \"a/\\${b}'s\" = pkgs.fetchurl {",
                "      name = \"download\";",
                "      url = \"https://example.invalid/one\";",
                "      sha256 = \"00\";",
                "    };",
                "    \"let\" = pkgs.fetchurl {",
                "      name = \"download\";",
                "      url = \"https://example.invalid/one\";",
                "      sha256 = \"00\";",
                "    };",
                "  };",
                "  # CMake looks here first.  They are copies, which the build may write to.",
                "  preConfigure = ''",
                "    # As CMake, without the folder that is all that the archive holds.  A",
                "    # .DS_Store does not count.",
                "    unpack() (",
                "      mkdir \"$2-archive\"",
                "      cmake -E chdir \"$2-archive\" cmake -E tar xf \"$1\"",
                "      GLOBIGNORE=$2-archive/.DS_Store",
                "      set -- \"$2\" \"$2-archive\"/*",
                "      [ $# = 2 ] && [ -d \"$2\" ] || set -- \"$1\" \"$1-archive\"",
                "      mv \"$2\" \"$1\"",
                "    )",
                "    rm -rf build/_deps",
                "    mkdir -p build/_deps",
                "    unpack \"${downloads.lua-src}\" build/_deps/lua-src",
                "    cp -r \"$PWD\"/held build/_deps/own-src",
                "    cp -r \"${downloads.ray-src}\" build/_deps/ray-src",
                "    cp -r \"${downloads.\"sfml.x-src\"}\" build/_deps/sfml.x-src",
                "    unpack \"$PWD\"/'./held/READ ME' build/_deps/words-src",
                "    chmod -R u+w build/_deps",
                "    mkdir -p build/a",
                "    cp \"${downloads.\"a/\\${b}'s\"}\" './build/a/''${b}'\\'''s'",
                "    chmod u+w './build/a/''${b}'\\'''s'",
                "    mkdir -p build",
                "    cp \"${downloads.\"let\"}\" build/let",
                "    chmod u+w build/let",
                "  '';",
                "in"
              ]
              (toList (letLines (downloadBindings downloads <> downloadCopies "build" downloads) [])),
      runTest "a project that downloads nothing has no such attribute" $
        assertEqual "attributes" [] (downloadBindings [] <> downloadCopies "build" []),
      runTest "a look that is made from facts has them" $
        assertEqual "facts" (Right facts) (readFacts (filesOf facts)),
      runTest "a program with no install rule is copied, from the project's folder without what is not source" $
        assertEqual
          "recipe"
          ( Right . Recipe "a CMake project, app 1.2" [noRules] True $
              [ "pkgs.stdenv.mkDerivation {",
                "  pname = \"app\";",
                "  version = \"1.2\";",
                "  src = builtins.path {",
                "    name = \"source\";",
                "    path = ./.;",
                "    # Without git's files, a bundle, a recipe beside a CMakeLists.txt, as this",
                "    # one is, the link to an earlier result and any build folder, which is one",
                "    # that holds a CMakeCache.txt.",
                "    filter =",
                "      path: type:",
                "      !(builtins.elem (baseNameOf path) [ \".git\" \"CMakeCache.txt\" \"result-bundle\" ])",
                "      && !(baseNameOf path == \"default.nix\" && builtins.pathExists (dirOf path + \"/CMakeLists.txt\"))",
                "      && !(type == \"symlink\" && baseNameOf path == \"result\")",
                "      && !(builtins.pathExists (path + \"/CMakeCache.txt\"));",
                "  };",
                "  nativeBuildInputs = [ pkgs.cmake pkgs.ninja ];",
                "  installPhase = ''",
                "    runHook preInstall",
                "    mkdir -p \"$out/bin\"",
                "    cp app.exe \"$out/bin\"",
                "    runHook postInstall",
                "  '';",
                "}"
              ]
          )
          (answer made),
      runTest "a look is the package set's, of a recipe with neither a name nor phases of the project" $
        let expression = either T.lines (const []) (runIdentity (cmakeRecipe [] (folderOfFiles "folder" Map.empty) (Looks servers (pure . Left . T.unlines))))
         in assertEqual "start" ["let", "  look = nova-pkgs + \"/init/cmake-look.nix\";", "in", "if builtins.pathExists look then import look {", "  version = 1;", "  recipe = pkgs.stdenv.mkDerivation {", "    name = \"cmake-look\";", "    src = builtins.path {", "      name = \"source\";", "      path = project;"] (take 10 expression)
              `andThen` assertEqual "end" ["    };", "    " <> tools, "  };", "}", "else"] (take 5 (drop (length expression - 6) expression)),
      runTest "an answer of the package set that is a refusal or has another form is refused" $
        allFailures
          [ assertEqual (bytesText (renderJson said)) (Left expected) (runIdentity (cmakeRecipe [] (folderOfFiles "folder" Map.empty) (Looks servers (const (pure (Right said))))))
          | (said, expected) <-
              [ (object [("refusal", JsonString "nova-nix 1.0 is needed")], "nova-nix 1.0 is needed"),
                (object [("files", object [])], "the package set answers in a form this nova-nix does not read, so it is for another version of nova-nix"),
                (object [("names", JsonObject libraryKinds), ("files", object [])], "the package set's look at the project has no file status")
              ]
          ],
      runTest "the packages of what is asked for are inputs of the next look, and of the recipe" $
        let project recipe
              | "    buildInputs = [ pkgs.upper pkgs.zlib ];" `elem` recipe = calling [call "find_package" ["Threads"]]
              | "    buildInputs = [ pkgs.zlib ];" `elem` recipe = calling [call "find_package" ["SDL2"]]
              | otherwise = calling [call "find_package" ["PkgConfig", "REQUIRED"], call "find_package" ["zlib"]]
         in assertEqual "attributes" (Right (["nativeBuildInputs = [ pkgs.cmake pkgs.ninja pkgs.pkg-config ];", "buildInputs = [ pkgs.upper pkgs.zlib ];"] <> installPhase ["app.exe"])) (attributesOf <$> answerTo project),
      runTest "each way to ask for a library is read" $
        allFailures
          [ assertEqual (T.pack (show asked)) (Right (expected <> installPhase ["app.exe"])) (attributesOf <$> answer (calling asked))
          | (asked, expected) <-
              [ ([call "pkg_check_modules" ["NONE"]], ["nativeBuildInputs = [ pkgs.cmake pkgs.ninja pkgs.pkg-config ];"]),
                ([call "pkg_check_modules" ["SDL", "QUIET", "sdl2>=2.0", "none"]], ["nativeBuildInputs = [ pkgs.cmake pkgs.ninja pkgs.pkg-config ];", "buildInputs = [ pkgs.SDL2 ];"]),
                ([call "pkg_search_module" ["SDL", "sdl3", "sdl2"]], ["nativeBuildInputs = [ pkgs.cmake pkgs.ninja pkgs.pkg-config ];", "buildInputs = [ pkgs.SDL2 ];"]),
                ([call "find_library" ["Z", "NAMES", "zlib", "z", "HINTS", "C:/z"]], [tools, "buildInputs = [ pkgs.zlib ];"]),
                ([call "find_package" ["Vulkan", "1.1", "REQUIRED", "COMPONENTS", "glslc", "dxc"]], [tools, "buildInputs = [ pkgs.shaderc pkgs.vulkan-loader ];"]),
                ([call "find_package" ["Vulkan"], call "add_custom_command" ["COMMAND", "Vulkan_GLSLC_EXECUTABLE-NOTFOUND", "-O"]], [tools, "buildInputs = [ pkgs.shaderc pkgs.vulkan-loader ];"]),
                ([call "find_package" ["Vulkan"], call "add_custom_command" ["COMMAND", "$<TARGET_FILE:Vulkan::glslc>"]], [tools, "buildInputs = [ pkgs.shaderc pkgs.vulkan-loader ];"]),
                ([call "find_package" ["Vulkan"], call "if" ["Vulkan_GLSLANG_VALIDATOR_EXECUTABLE"]], [tools, "buildInputs = [ pkgs.vulkan-loader ];"]),
                ([call "find_package" ["ZLIB", "COMPONENTS", "glslc"]], [tools, "buildInputs = [ pkgs.zlib ];"]),
                ([call "find_package" [""], call "find_library" ["Z", "NAMES", ""], call "find_package" []], [tools])
              ]
          ],
      runTest "a program that the project does not find is a package's" $
        let looking cached = (calling [call "find_program" ["OPT", "NAMES", "spirv-opt", "opt", "HINTS", "C:/sdk"]]) {factsCache = Map.insert "OPT" cached (factsCache made)}
            project recipe = looking (if "    buildInputs = [ pkgs.spirv-tools ];" `elem` recipe then "C:/bin/spirv-opt.exe" else "OPT-NOTFOUND")
         in assertEqual "inputs" (Right ([tools, "buildInputs = [ pkgs.spirv-tools ];"] <> installPhase ["app.exe"])) (attributesOf <$> answerTo project)
              `andThen` assertEqual "found" (Right (tools : installPhase ["app.exe"])) (attributesOf <$> answer (looking "C:/bin/opt.exe")),
      runTest "a project for a CMake too old gets the flag that CMake names" $
        let flag = "cmakeFlags = [ \"-DCMAKE_POLICY_VERSION_MINIMUM=3.5\" ];"
            project recipe = if ("    " <> flag) `elem` recipe then made else stopping "CMake Error\n  Or, add -DCMAKE_POLICY_VERSION_MINIMUM=3.5 to try\n" made
         in assertEqual "attributes" (Right ([tools, flag] <> installPhase ["app.exe"])) (attributesOf <$> answerTo project),
      runTest "what a person defines is in each look and in the recipe, before the flag that CMake names" $
        let defined = ["-DWITH_X=OFF", "-DNAME=\"$(id)\""]
            policy = "-DCMAKE_POLICY_VERSION_MINIMUM=3.5"
            line flags = "cmakeFlags = [ " <> T.unwords (map nixString flags) <> " ];"
            project recipe
              | given (defined <> [policy]) = made
              | given defined = stopping ("add " <> policy <> "\n") made
              | otherwise = stopping "not defined\n" made
              where
                given flags = ("    " <> line flags) `elem` recipe
            recipeWith definitions = runIdentity (cmakeRecipe definitions (folderOfFiles "folder" Map.empty) (Looks servers (lookAt project)))
         in assertEqual "flags" (Right (line (defined <> [policy]))) (T.intercalate "\n" . take 1 . drop 1 . attributesOf <$> (recipeWith =<< traverse definition ["WITH_X=OFF", "NAME=\"$(id)\""])),
      runTest "a variable that init sets itself to look at the project cannot be given" $
        let recipeWith one = runIdentity (cmakeRecipe [one] (folderOfFiles "folder" Map.empty) (Looks servers (lookAt (const made))))
         in allFailures
              [ assertEqual name (Left ("-D" <> name <> " cannot be given: init sets " <> name <> " itself to look at the project")) (void (recipeWith =<< definition (name <> value)))
              | (name, value) <- [("CMAKE_PROJECT_INCLUDE", "=a.cmake"), ("CMAKE_PROJECT_TOP_LEVEL_INCLUDES", ":FILEPATH=a.cmake"), ("FETCHCONTENT_FULLY_DISCONNECTED", "=OFF")]
              ],
      runTest "what is no definition, or is more than a word of the shell, is refused" $
        allFailures
          [ assertEqual text (Left refusal) (definition text)
          | (text, refusal) <-
              [(text, "-D takes NAME=VALUE, and not " <> text) | text <- ["", "NAME", "=x"]]
                <> [(text, "-D" <> text <> " has a space, *, ? or [, which cmakeFlags in a recipe cannot hold") | text <- ["A=b c", "A=b\nc", "A=*", "A=b?", "A=[b]"]]
          ],
      runTest "what the set lacks is named where CMake stops for it, and noted where it goes on" $
        let asked =
              [ call "find_package" ["Doxygen"],
                call "find_package" ["SDL3", "REQUIRED"],
                (call "find_library" ["SDL3_LIBRARY", "sdl3"]) {callFile = "FindSDL3.cmake"},
                call "find_library" ["PIXMAN", "pixman-1"],
                call "pkg_check_modules" ["GTK", "gtk+-3.0 >= 3.2"],
                call "find_library" ["MATH", "m"],
                call "find_package" ["ZLIB", "99"],
                call "find_program" ["GLSLC", "NAMES", "glslc"],
                call "check_include_files" ["stdio.h", "zlib.h", "HAVE_Z"],
                call "check_include_file" ["poll.h", "HAVE_POLL"]
              ]
            refusedWith message = answer (stopping message (calling asked))
            sdl = "CMake Error: no file \"SDL3Config.cmake\" provided by \"SDL3\", no SDL3_LIBRARY\n"
            gtk = "CMake Error: PIXMAN is NOTFOUND, and I'm without 'gtk+-3.0'\n"
         in assertEqual "SDL3" (Left ("nova-pkgs does not have what the project needs: SDL3 (CMakeLists.txt:7)\n" <> after sdl)) (refusedWith sdl)
              `andThen` assertEqual "GTK" (Left ("nova-pkgs does not have what the project needs: pixman-1 (CMakeLists.txt:7), gtk+-3.0 (CMakeLists.txt:7)\n" <> after gtk)) (refusedWith gtk)
              `andThen` assertEqual
                "notes"
                (Right ["CMake does not find these, and configures the project without them: Doxygen, pixman-1, gtk+-3.0, ZLIB, glslc, HAVE_Z, poll.h", noRules])
                ( recipeNotes
                    <$> answer
                      (calling asked)
                        { factsNotFound = Set.fromList ["Other", "Doxygen", "ZLIB"],
                          factsCache = Map.fromList [("CMAKE_PROJECT_NAME", "app"), ("PIXMAN", "PIXMAN-NOTFOUND"), ("GTK_FOUND", ""), ("GLSLC", "GLSLC-NOTFOUND"), ("HAVE_Z", ""), ("HAVE_POLL", "")]
                        }
                ),
      runTest "a part that is missing of a package that the set has is named" $
        let message = "CMake Error at Find.cmake:227 (message):\n  Could NOT find SDL2 (missing: glslc\n  spirv) (found version \"2.0\")\nCall Stack (most recent call first):\n  CMakeLists.txt:7 (find_package)\n\n"
         in assertEqual
              "refusal"
              (Left ("nova-pkgs does not have what the project needs: glslc spirv of SDL2 (CMakeLists.txt:7)\n" <> after message))
              (answer (stopping message (calling [call "find_package" ["SDL2"], (call "find_package" ["SDL2"]) {callLine = 70}, call "find_package" ["ZLIB"]]))),
      runTest "a library of a link line that the linker does not find is a package's, or lacking" $
        let linking links files missing = made {factsOutcome = Configured (building [app {targetLinks = links}]) {buildFiles = Set.fromList files, buildUnlinked = Set.fromList missing}}
         in assertEqual "package" (Right ([tools, "buildInputs = [ pkgs.zlib ];"] <> installPhase ["app.exe"])) (attributesOf <$> answer (linking ["a/libx.a -lz -lgdi32"] ["app.exe"] ["z"]))
              `andThen` assertEqual "lacking" (Left "nova-pkgs does not have what the project needs: raylib (linked by app.exe)") (answer (linking ["-lz -lraylib -lown"] ["app.exe", "own/libown.a"] ["z", "raylib", "own"])),
      runTest "what a project downloads and the recipe cannot have is named" $
        let external = call "externalproject_add" ["sdl", "URL", "https://example.invalid/sdl.zip"]
            file = call "file" ["DOWNLOAD", "https://example.invalid/CPM.cmake", "CPM.cmake"]
            withSteps build = build {buildFiles = Set.fromList ["app.exe", "sdl-prefix/src/sdl-stamp/sdl-download", "own-prefix/src/own-stamp/own-download"]}
            cpm = "https://example.invalid/CPM.cmake (its path does not start with CMAKE_BINARY_DIR)"
         in assertEqual
              "stops"
              (Left (downloading <> "raylib (it has no declaration to read), sdl (ExternalProject_Add downloads it during the build), " <> cpm <> "\n" <> after "CMake Error: no raylib\n"))
              (answer (stopping "CMake Error: no raylib\n" (calling [external, file, (call "find_package" ["raylib", "QUIET"]) {callFile = "FetchContent.cmake"}])) {factsFetched = ["raylib", "raylib"]})
              `andThen` assertEqual
                "builds"
                (Left (downloading <> "sdl (ExternalProject_Add downloads it during the build), lua (FetchContent_Populate with a source downloads it each time)"))
                (answer (calling [external, file, call "fetchcontent_populate" ["lua", "URL", "https://example.invalid/lua.zip"]]) {factsOutcome = Configured (withSteps (building [app {targetLinks = ["-lSDL3"]}])) {buildUnlinked = Set.singleton "SDL3"}})
              `andThen` assertEqual
                "noted"
                (Right [noRules, "the project downloads these when it is configured, which the recipe does not pin: " <> cpm])
                (recipeNotes <$> answer (calling [file, call "externalproject_add" ["own", "SOURCE_DIR", "own"]]) {factsOutcome = Configured (withSteps (building [app]))}),
      runTest "a content that FetchContent would download is in the next look and the recipe" $
        let calls = [declare "Ray" ["GIT_REPOSITORY", repository, "GIT_TAG", "next"], declare "ray" ["URL", "https://example.invalid/other.zip"], declare "lua" ["URL", archive]]
            found = answerTo (fetching (const calls) ["ray", "lua"])
         in assertEqual "bindings" (Right ["  downloads = {", "    lua-src = pkgs.fetchurl {", "    ray-src = builtins.fetchGit {"]) (filter ("{" `T.isSuffixOf`) . takeWhile (/= "in") . recipeExpression <$> found)
              `andThen` assertEqual "flag" (Right [tools, "cmakeFlags = [ \"-DFETCHCONTENT_FULLY_DISCONNECTED=ON\" ];", "# CMake looks here first.  They are copies, which the build may write to."]) (take 3 . attributesOf <$> found)
              `andThen` assertEqual "notes" (Right [noRules, "the project takes the newest commit of these branches, and the recipe that of today: ray (next)", unhashed <> "lua"]) (recipeNotes <$> found),
      runTest "a server is asked once for each call, however many looks have it" $
        let asking ask url = ([url], runIdentity (ask servers url))
            project = fetching (const [declare "x" ["GIT_REPOSITORY", repository, "GIT_TAG", "next"], declare "y" ["URL", archive]]) ["x", "y"]
         in assertEqual
              "asked"
              [repository <> "/info/refs?service=git-upload-pack", archive]
              (fst (cmakeRecipe [] (folderOfFiles "folder" Map.empty) (Looks (Servers (asking serversFetch) (asking serversHashes)) (lookAt project)))),
      runTest "a content that CMake does not look for in the build folder, or of another name, is refused" $
        assertEqual "elsewhere" (Left (downloading <> "x (the project does not look for it in build/_deps)\n" <> after "no\n")) (answer (stopping "no\n" (calling [declare "x" ["URL", archive]])) {factsFetched = ["x"]})
          `andThen` assertEqual "a name" (Left (downloading <> "$(x) (it has no declaration to read)\n" <> after "no\n")) (answerTo (fetching (const [declare "$(x)" ["URL", archive]]) ["$(x)"])),
      runTest "a server that does not answer refuses the recipe" $
        assertEqual "refusal" (Left "https://example.invalid/gone does not answer") (answerTo (fetching (const [declare "x" ["URL", "https://example.invalid/gone"]]) ["x"])),
      runTest "the first declaration of a content may be in another content, which only a later look has" $
        let ofTag tag = declare "x" ["GIT_REPOSITORY", repository, "GIT_TAG", tag]
            nested earlier = answerTo (fetching (\recipe -> [declare "other" ["URL", archive]] <> [earlier | has recipe "other"] <> [ofTag "v3"]) ["other", "x"])
         in assertEqual "tag" (Right ["      rev = \"" <> commitOf '7' <> "\"; # \"noted\""]) (filter ("rev = " `T.isInfixOf`) . recipeExpression <$> nested (ofTag "noted"))
              `andThen` assertEqual "refusal" (Left (downloading <> "x (it uses PATCH_COMMAND)")) (nested (declare "x" ["URL", archive, "PATCH_COMMAND", "git", "apply"])),
      runTest "a content that CMake finds as a package of the set is no download" $
        let project name isFound recipe
              | isFound && any ("buildInputs" `T.isInfixOf`) recipe = calling calls
              | has recipe (T.toLower name) = (calling calls) {factsNotFound = Set.singleton name}
              | otherwise = (stopping "no\n" (calling calls)) {factsFetched = [name]}
              where
                calls = [declare name ["URL", archive, "FIND_PACKAGE_ARGS"], (call "find_package" [name, "QUIET"]) {callFile = "FetchContent.cmake"}]
         in allFailures
              [ assertEqual (name <> T.pack (show isFound)) (Right expected) (recipeNotes <$> answerTo (project name isFound))
              | (name, isFound, expected) <- [("ZLIB", True, [noRules]), ("ZLIB", False, [noRules, unhashed <> "zlib"]), ("Threads", False, [noRules, unhashed <> "threads"])]
              ],
      runTest "a content that is not there yet is no library that the linker lacks" $
        let calls = [declare "z" ["URL", archive]]
            project recipe
              | has recipe "z" = calling calls
              | otherwise = (calling calls) {factsFetched = ["z"], factsOutcome = Configured (building [app {targetLinks = ["-lz"]}]) {buildUnlinked = Set.singleton "z"}}
         in assertEqual "inputs" (Right []) (filter ("buildInputs" `T.isPrefixOf`) . attributesOf <$> answerTo project),
      runTest "a file that a call makes only where there is none is in the recipe, and one it makes each time is noted" $
        let guarded recipe = [fetchTo "build/words" [] | not (any ("build/words" `T.isSuffixOf`) recipe)]
            eachTime = "https://example.invalid/one (it gives no hash, so CMake downloads it each time)"
         in assertEqual "guarded" (Right ["  downloads = {", "    \"words\" = pkgs.fetchurl {"]) (filter ("{" `T.isSuffixOf`) . takeWhile (/= "in") . recipeExpression <$> answerTo (calling . guarded))
              `andThen` assertEqual
                "each time"
                (packaged (installPhase ["app.exe"]) [noRules, "the project downloads these when it is configured, which the recipe does not pin: " <> eachTime])
                (parts <$> answer (calling [fetchTo "build/words" []]))
              `andThen` assertEqual
                "stops"
                (Left (downloading <> eachTime <> "\n" <> after "no\n"))
                (answer (stopping "no\n" (calling [fetchTo "build/words" []]))),
      runTest "a content whose folder is there is refused, unless the recipe fills that or it is no download" $
        let url = ["URL", archive]
            ours = "build/_deps/x-src"
            into folder = fetchTo (folder <> "/a") ["EXPECTED_MD5", hashOf "md5"]
            given name folder = call "set" ["FETCHCONTENT_SOURCE_DIR_" <> name, folder, "CACHE", "PATH"]
            populated folder = call "fetchcontent_setpopulated" ["X", "SOURCE_DIR", folder]
            there folder options calls = void (answer (calling ([declare "X" options, populated folder] <> calls)))
            refusedFor reason = Left (downloading <> "x (" <> reason <> ")")
         in allFailures
              [ assertEqual label expected found
              | (label, expected, found) <-
                  [ ("ours", Right (), there ours url [into ours, call "fetchcontent_setpopulated" ["ZLIB"]]),
                    ("ours with two slashes", Right (), there "build/_deps//x-src" url [into ours]),
                    ("no download", Right (), there "ext/x" ["SOURCE_DIR", "ext/x", "DOWNLOAD_COMMAND", ""] []),
                    ("given", Right (), there "ext/x" (url <> ["SOURCE_DIR", "build/x"]) [given "X" "ext/x"]),
                    ("patched", refusedFor "it uses PATCH_COMMAND", there ours (url <> ["PATCH_COMMAND", "git", "apply"]) [into ours]),
                    ("elsewhere", refusedFor "it uses SOURCE_DIR", there "build/x" (url <> ["SOURCE_DIR", "build/x"]) [into "build/x"]),
                    ("another command", refusedFor "it uses SOURCE_DIR", there "ext/x" ["SOURCE_DIR", "ext/x", "DOWNLOAD_COMMAND", "git", "clone"] []),
                    ("given elsewhere", refusedFor "the project does not look for it in build/_deps", there "build/deps/x-src" url [into "build/deps/x-src", given "X" "ext/x", given "Y" "build/deps/x-src"]),
                    ("undeclared", refusedFor "it has no declaration to read", void (answer (calling [populated "ext/x"])))
                  ]
              ],
      runTest "a project may ask for one package after another, each of which stops CMake" $
        let project recipe = case filter (\name -> not (any ((" pkgs." <> name <> " ") `T.isInfixOf`) recipe)) packages of
              [] -> calling (map required packages)
              missing : _ -> stopping "no\n" (calling (map required (takeWhile (/= missing) packages <> [missing])))
            required name = call "find_package" [name, "REQUIRED"]
         in assertEqual "inputs" (Right ["buildInputs = [ " <> T.unwords (map ("pkgs." <>) packages) <> " ];"]) (filter ("buildInputs" `T.isPrefixOf`) . attributesOf <$> answerTo project),
      runTest "a project may download one content after another, each of which stops CMake" $
        let contents = [T.pack ("part" <> show number) | number <- [1 .. 13 :: Int]]
            project recipe = fetching (const (map (`declare` ["URL", archive]) reached)) reached recipe
              where
                reached = case span (has recipe) contents of
                  (present, missing) -> present <> take 1 missing
         in assertEqual "contents" (Right contents) ((\recipe -> filter (has (recipeExpression recipe)) contents) <$> answerTo project),
      runTest "a project that downloads something else in each look is refused" $
        let project recipe = calling [fetchTo ("build/" <> T.pack (show (length (filter ("pkgs.fetchurl {" `T.isSuffixOf`) recipe)))) []]
         in assertEqual "refusal" (Left "the project downloads something else each time that CMake runs, this time 5, so no recipe can pin it; give each download a name and an address that stay the same") (answerTo project),
      runTest "what is in the project's folder counts: an empty submodule, presets, and a file named BUILD" $
        let files = [("BUILD", held), ("CMakePresets.json", held), ("ext/full/README", held), (".gitmodules", "[submodule \"json\"]\r\n\tpath = ext/json\r\n[submodule \"full\"]\r\n\tpath = ext/full\r\n")]
            answerOf = answerIn "folder" files . const
            emptied = "the folders of these git submodules are empty: ext/json; git submodule update --init --recursive fills them in a clone of the project"
            presets = "the project has a CMakePresets.json, whose presets the recipe does not use; nova-nix init -DNAME=VALUE gives CMake an option of one"
            message = "CMake Error: ext/json is not an existing directory\n"
         in assertEqual "json" (Left (T.intercalate "\n" [emptied, presets, after message])) (answerOf (stopping message made))
              `andThen` assertEqual "another error" (Left (T.intercalate "\n" [presets, after "CMake Error: no compiler\n"])) (answerOf (stopping "CMake Error: no compiler\n" made))
              `andThen` assertEqual "recipe" (Right (tools : "cmakeBuildDir = \"build-cmake\";" : installPhase ["app.exe"], [presets, noRules, emptied])) (parts <$> answerOf made),
      runTest "what a project takes from beside its folder is named, and not what is in the folder" $
        let files = [(path, held) | path <- ["../common/a.h", "sub/../../other/a.c", "sub/../inc/a.h", "../inc/a.h"]]
            calls =
              [ call "add_subdirectory" ["../common", "../inc"],
                (call "add_executable" ["app", "../../other/a.c", "main.c"]) {callFile = "sub/CMakeLists.txt"},
                (call "include_directories" ["../inc"]) {callFile = "sub/CMakeLists.txt"},
                (call "include_directories" ["../common"]) {callFile = "build/_deps/x-src/CMakeLists.txt"},
                call "include" ["../gone.cmake"],
                call "set" ["DOCS", "../common"]
              ]
            answerOf = answerIn "folder" files . const
            outside = "these are outside this folder, and the build sees only this folder: ../common (CMakeLists.txt:7), ../../other/a.c (sub/CMakeLists.txt:7); move them into it, or run nova-nix init on a folder that holds them too and has a CMakeLists.txt"
         in assertEqual "stops" (Left (outside <> "\n" <> after "no\n")) (answerOf (stopping "no\n" (calling calls)))
              `andThen` assertEqual "goes on" (Right [outside, noRules]) (recipeNotes <$> answerOf (calling calls)),
      runTest "what install rules leave out is a program's DLL, or named" $
        assertEqual
          "package"
          (packaged (postInstall ["libcore.dll"]) ["the project builds these, which its install rules leave out: tests.exe"])
          (package (installing ["bin/app.exe", "."] (building [(targetOf Program "bin/app.exe") {targetNeeds = ["libcore.dll"]}, targetOf Program "tests.exe", targetOf DynamicLibrary "libcore.dll"]))),
      runTest "install rules for data are run, and the programs copied besides" $
        assertEqual "package" (packaged (postInstall ["app.exe"]) []) (package (installing ["."] (building [app]))),
      runTest "install rules that stop where they are tried are run, with a note that says so" $
        assertEqual
          "package"
          (packaged [] ["the project's install rules need more than init can try them with, so what they leave out is not known: cannot find a.dat"])
          (package (building [app]) {buildRules = [Rule RootProject OtherRule], buildStopped = Just "\n  cannot find\n  a.dat\n"}),
      runTest "a library's rules leave its example out" $
        assertEqual "package" (packaged [] ["the project builds these, which its install rules leave out: app.exe"]) (package (building [app]) {buildRules = [Rule RootProject ExportRule], buildInstalled = Set.singleton "."}),
      runTest "of two programs of a name one is copied, and the other named" $
        assertEqual
          "package"
          (packaged (installPhase ["one/tool.exe"]) ["the project builds more than one program or DLL of a name, and these are not in the package: two/Tool.exe", noRules])
          (package (building [targetOf Program "one/tool.exe", targetOf Program "two/Tool.exe"])),
      runTest "a project inside gives the package the DLLs a program needs, and is named with the rest" $
        assertEqual
          "package"
          (packaged (installPhase ["app.exe", "ext/SDL2.dll"]) ["the project builds these for a project inside it, and they are not in the package: other.dll (brought), testsdl.exe (brought)", noRules])
          ( package
              ( building
                  [ app {targetNeeds = ["libengine.a"]},
                    (inner (targetOf StaticLibrary "libengine.a")) {targetNeeds = ["ext/SDL2.dll"]},
                    inner (targetOf DynamicLibrary "ext/SDL2.dll"),
                    inner (targetOf DynamicLibrary "ext/other.dll"),
                    (inner (targetOf Program "ext/testsdl.exe")) {targetNeeds = ["ext/other.dll"]}
                  ]
              )
                { buildRules = [Rule (InnerProject "brought") OtherRule],
                  buildInstalled = Set.singleton "ext/testsdl.exe"
                }
          ),
      runTest "where the root project has no program, those of the projects inside are the package's" $
        assertEqual "package" (packaged (installPhase ["server/server.exe"]) [noRules]) (package (building [inner (targetOf Program "server/server.exe")])),
      runTest "a program of a project inside is named like the root's where the package is that of both" $
        assertEqual
          "package"
          (packaged [] ["the project builds these, which its install rules leave out: tests.exe"])
          ( package
              (building [inner (targetOf Program "server.exe"), inner (targetOf Program "tests.exe")])
                { buildRules = [Rule (InnerProject "brought") OtherRule],
                  buildInstalled = Set.singleton "server.exe"
                }
          ),
      -- The second file is it's ${here} ''.exe, in the shell's quotes and then
      -- in Nix's.
      runTest "names of the project are text to Nix and to the shell" $
        assertEqual
          "package"
          (packaged (installPhase ["'./-x.exe'", "'./../it'\\'''s ''${here} '\\''''\\'''.exe'"]) [noRules])
          (package (building [targetOf Program "-x.exe", targetOf Program "../it's ${here} ''.exe"])),
      runTest "a name is one that a store path can have, or the folder's" $
        allFailures
          [ assertEqual cached (Right ("a CMake project, " <> expected)) (recipeFound <$> answerIn folder [] (const made {factsCache = Map.singleton "CMAKE_PROJECT_NAME" cached}))
          | (cached, folder, expected) <- [("..a \"b${c}", "folder", "a-b-c"), ("Project", "folder", "folder"), ("??", "folder", "folder"), ("Project", "", "project"), ("??", "??", "project")]
          ],
      runTest "a library that no install rule takes is named, if the project offers it to others" $
        let offer name = call "add_library" ["voice::" <> name, "ALIAS", name]
            build = building [app, targetOf StaticLibrary "voice.a", targetOf StaticLibrary "internal.a"]
            note = "no install rule takes these libraries of the project, so the package has nothing to link with them: voice.a"
         in assertEqual "left" (Right [note, noRules]) (recipeNotes <$> answer (calling [offer "voice.a", call "add_library" ["internal", "ALIAS", "internal.a"]]) {factsOutcome = Configured build})
              `andThen` assertEqual "installed" (Right []) (recipeNotes <$> answer (calling [offer "voice.a"]) {factsOutcome = Configured (installing ["voice.a", "app.exe"] build)}),
      runTest "a recipe says whether its package has a program" $
        let library = targetOf DynamicLibrary "x.dll"
            hasProgram build = recipeHasProgram <$> answer made {factsOutcome = Configured build}
         in allFailures
              [ assertEqual label (Right expected) (hasProgram build)
              | (label, expected, build) <-
                  [ ("copied", True, building [app, library]),
                    ("installed", True, installing ["app.exe"] (building [app])),
                    ("a library alone", False, building [library]),
                    ("an example left out", False, installing ["x.dll"] (building [app, library])),
                    ("a rule that stops", True, (installing ["."] (building [app])) {buildStopped = Just "no\n"})
                  ]
              ],
      runTest "a project with nothing to package is refused, with the rule that its library needs" $
        let nothing targets = answer made {factsOutcome = Configured (building targets)}
            message = "the project builds no program and no DLL and installs no file, so its package would be empty"
         in assertEqual "nothing" (Left message) (nothing [])
              `andThen` assertEqual "a library" (Left (message <> "; a rule of the project's own, install(TARGETS x.a), puts its libraries there")) (nothing [targetOf StaticLibrary "x.a", inner (targetOf StaticLibrary "y.a")]),
      runTest "the project's own tests are noted, and not those of its downloads" $
        let note = "the project has tests, which the recipe does not build; the line doCheck = true; builds and runs them, and init does not look at what they need besides"
         in allFailures
              [ assertEqual (T.pack (show asked)) (Right (expected <> [noRules])) (recipeNotes <$> answer (calling [asked]))
              | (expected, asked) <-
                  [ ([note], call "enable_testing" []),
                    ([note], call "include" ["CTest"]),
                    ([note], call "if" ["BUILD_TESTING", "AND", "MINGW"]),
                    ([], call "include" ["CPack"]),
                    ([], (call "enable_testing" []) {callFile = "build/_deps/x-src/CMakeLists.txt"})
                  ]
              ],
      runTestM "a CMake package is found whatever the case of its name" $
        quickly $
          QC.forAll (traverse (\letter -> QC.elements [toLower letter, toUpper letter]) "Threads") $ \name ->
            ((\names -> provider names CMakePackage [T.pack name]) <$> readLibraryNames (JsonObject libraryKinds)) QC.=== Right (Just Toolchain)
    ]
  where
    origin download = case download of
      Content _ (GitCommit commit) -> (T.foldl' (\_ digit -> digit) ' ' (commitHash commit), commitBranch commit)
      _ -> ('-', Nothing)
    package build = parts <$> answer made {factsOutcome = Configured build}
    parts found = (attributesOf found, recipeNotes found)
    packaged attributes notes = Right (tools : attributes, notes)
    submodules download = case download of
      Content _ (GitCommit commit) -> commitSubmodules commit
      _ -> WithSubmodules
    elsewhere = "init pins what is at an http address, in git or as a file, or in the project"
