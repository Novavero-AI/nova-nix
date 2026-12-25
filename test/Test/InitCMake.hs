-- | @nova-nix init@ for a CMake project: what it reads of the package set's
-- look at one, and the names of the set's libraries.
module Test.InitCMake
  ( testInitCMake,
  )
where

import Control.Monad (void)
import Data.Char (toLower, toUpper)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Init.CMake.Facts
import Nix.Init.Library
import Nix.Json (Json (..))
import Test.Harness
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
      runTestM "a CMake package is found whatever the case of its name" $
        quickly $
          QC.forAll (traverse (\letter -> QC.elements [toLower letter, toUpper letter]) "Threads") $ \name ->
            ((\names -> provider names CMakePackage [T.pack name]) <$> readLibraryNames (JsonObject libraryKinds)) QC.=== Right (Just Toolchain)
    ]
