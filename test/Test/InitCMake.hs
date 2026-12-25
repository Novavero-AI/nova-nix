-- | @nova-nix init@ for a CMake project: what it reads of the package set's
-- look at one, the names of the set's libraries, and what the project
-- downloads.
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
import Nix.Init.CMake.Download
import Nix.Init.CMake.Facts
import Nix.Init.Library
import Nix.Init.Recipe
import Nix.Json (Json (..))
import Test.Harness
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
    [ ("cmake", object [("ZLIB", JsonString "zlib"), ("Threads", JsonNull), ("sdl2", JsonString "lower"), ("SDL2", JsonString "upper")]),
      ("pkg-config", object [("sdl2", JsonString "SDL2")]),
      ("link", object [("z", JsonString "zlib"), ("m", JsonNull)])
    ]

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
                (LinkedLibrary, [], Nothing)
              ]
          ],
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
      runTestM "a CMake package is found whatever the case of its name" $
        quickly $
          QC.forAll (traverse (\letter -> QC.elements [toLower letter, toUpper letter]) "Threads") $ \name ->
            ((\names -> provider names CMakePackage [T.pack name]) <$> readLibraryNames (JsonObject libraryKinds)) QC.=== Right (Just Toolchain)
    ]
  where
    origin download = case download of
      Content _ (GitCommit commit) -> (T.foldl' (\_ digit -> digit) ' ' (commitHash commit), commitBranch commit)
      _ -> ('-', Nothing)
    submodules download = case download of
      Content _ (GitCommit commit) -> commitSubmodules commit
      _ -> WithSubmodules
    elsewhere = "init pins what is at an http address, in git or as a file, or in the project"
