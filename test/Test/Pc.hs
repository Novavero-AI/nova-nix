-- | @nova-nix pc@'s plan, as it is read and refused, the places and values of
-- the registry, the text of a @PATH@, the paths of files, the record that is
-- kept of a PC, and the packages it has from a store.
module Test.Pc
  ( testPcPlan,
    testPcRecord,
    testPcPackages,
  )
where

import Control.Exception (finally)
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Functor.Identity (Identity (..))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Nix.Cli.Args as Cli
import Nix.Json (parseJsonBytes, renderJson)
import Nix.Pc (planFromJson)
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Pc.Compare (HandChanges (..))
import Nix.Pc.Packages (Supply (..), storeSupply)
import Nix.Pc.PathList (PathEdit (..), PathEntry, Variables, addEntry, applyEdit, entryText, hasEntry, pathEntry, recordedEntry, removeEntry, withVariables)
import Nix.Pc.Plan (About (..), FileSource (..), Item (..), Package (..), Plan (..), Setting (..), entryPackage, noAbout, planPackages, readPlan)
import Nix.Pc.ProfilePath (ProfilePath, profilePath, recordedPath)
import Nix.Pc.Record (planJson, readRecordedPlan, readState, stateJson)
import Nix.Pc.Registry (RegistryPlace, RegistryValue (..), dwordValue, expandingValue, mouseMotion, placeKey, placeName, qwordValue, recordedKey, recordedPlace, registryPlace, shownValue, textValue, textsValue, valueText, variablePlace)
import Nix.Pc.State (Container (..), ContentHash (..), FileState (..), GenerationMade (..), Held (..), HeldFile (..), HeldPath (..), HeldValue (..), KeptName (..), OriginalEntry (..), OriginalFile (..), Pending (..), State (..), Step (..), emptyState, itemContainers)
import Nix.Profile.Generation (Changes (..), EpochSeconds (..), GenerationNumber (..))
import Nix.Store.Ops (BuildStop (..), StoreOps (..), StoreQueries (..))
import Nix.Store.Path (StoreDir (..), storePathBasename, storePathToFilePath, windowsStoreDir)
import Nix.Store.Path.Internal (StorePath (..))
import qualified System.Directory as Dir
import System.FilePath ((</>))
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, assertRight, forceRemoveIfExists, runTest, runTestM, unexpectedOps)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | The plan of these changes, written as JSON.
planOf :: [Text] -> Either Text (Plan FileSource)
planOf changes = readText ("{\"form\":\"pc-1\",\"changes\":[" <> T.intercalate "," changes <> "]}")

readText :: Text -> Either Text (Plan FileSource)
readText text = either (const (Left "not JSON")) (readPlan windowsStoreDir) (parseJsonBytes (TE.encodeUtf8 text))

-- | A change that is refused in words that hold each of these.
refusedFor :: [Text] -> [Text] -> TestResult
refusedFor changes = refusal (planOf changes)

refusal :: Either Text a -> [Text] -> TestResult
refusal result expected = case result of
  Right _ -> Fail ("not refused, for " <> T.intercalate ", " expected)
  Left message
    | all (`T.isInfixOf` message) expected -> Pass
    | otherwise -> Fail ("refused as: " <> message)

-- | A registry value of a type, in a key of its own.
registryChange :: Text -> Text -> Text
registryChange kind value = "{\"kind\":\"registry\",\"key\":\"HKCU\\\\Software\\\\Example\",\"name\":\"Setting\",\"type\":\"" <> kind <> "\",\"value\":" <> value <> "}"

registryAt :: Text -> Text
registryAt key = "{\"kind\":\"registry\",\"key\":\"" <> T.replace "\\" "\\\\" key <> "\",\"name\":\"Setting\",\"type\":\"dword\",\"value\":1}"

-- | A package of a folder of the store, with these fields beside its path.
packageChange :: Text -> Text -> Text
packageChange path rest = "{\"kind\":\"package\",\"path\":\"" <> path <> "\"" <> rest <> "}"

fileChange :: Text -> Text
fileChange path = "{\"kind\":\"file\",\"path\":\"" <> T.replace "\\" "\\\\" path <> "\",\"text\":\"\"}"

testPcPlan :: IO [Bool]
testPcPlan = do
  putStrLn "pc plan:"
  sequence
    [ runTest "the pc commands take a file, --force, --to and --dry-run where each reads them, in any order" $
        allFailures
          [ assertEqual (T.pack (unwords args)) expected (Cli.optCommand <$> Cli.parseArgs ("pc" : args))
          | (args, expected) <-
              [ (["switch"], Right (Cli.CmdPc (Cli.PcSwitch LeaveHandChanges Nothing MakeChanges))),
                (["switch", "--dry-run"], Right (Cli.CmdPc (Cli.PcSwitch LeaveHandChanges Nothing DryRun))),
                (["switch", "a.nix", "--force"], Right (Cli.CmdPc (Cli.PcSwitch ReplaceHandChanges (Just "a.nix") MakeChanges))),
                (["switch", "--dry-run", "a.nix", "--force"], Right (Cli.CmdPc (Cli.PcSwitch ReplaceHandChanges (Just "a.nix") DryRun))),
                (["switch", "--force", "a.nix", "--dry-run"], Right (Cli.CmdPc (Cli.PcSwitch ReplaceHandChanges (Just "a.nix") DryRun))),
                (["switch", "a.nix", "b.nix"], Left "pc switch: unexpected argument 'b.nix'"),
                (["rollback"], Right (Cli.CmdPc (Cli.PcRollback LeaveHandChanges Nothing MakeChanges))),
                (["rollback", "--dry-run"], Right (Cli.CmdPc (Cli.PcRollback LeaveHandChanges Nothing DryRun))),
                (["rollback", "--force", "--to", "2"], Right (Cli.CmdPc (Cli.PcRollback ReplaceHandChanges (Just "2") MakeChanges))),
                (["rollback", "--dry-run", "--to", "2", "--force"], Right (Cli.CmdPc (Cli.PcRollback ReplaceHandChanges (Just "2") DryRun))),
                (["rollback", "--force", "--to", "2", "--dry-run"], Right (Cli.CmdPc (Cli.PcRollback ReplaceHandChanges (Just "2") DryRun))),
                (["rollback", "2"], Left "unknown pc rollback argument: 2"),
                (["rollback", "--to"], Left "--to requires a value"),
                (["history"], Right (Cli.CmdPc Cli.PcHistory)),
                (["history", "--dry-run"], Left "unknown pc history argument: --dry-run"),
                (["remove"], Right (Cli.CmdPc (Cli.PcRemove LeaveHandChanges MakeChanges))),
                (["remove", "--dry-run"], Right (Cli.CmdPc (Cli.PcRemove LeaveHandChanges DryRun))),
                (["remove", "--force"], Right (Cli.CmdPc (Cli.PcRemove ReplaceHandChanges MakeChanges))),
                (["remove", "--dry-run", "--force"], Right (Cli.CmdPc (Cli.PcRemove ReplaceHandChanges DryRun))),
                (["remove", "--force", "--dry-run"], Right (Cli.CmdPc (Cli.PcRemove ReplaceHandChanges DryRun))),
                (["remove", "a.nix"], Left "unknown pc remove argument: a.nix"),
                (["plan"], Left "unknown pc subcommand: plan (expected: switch, rollback, history, remove)"),
                ([], Left "pc: expected a subcommand (switch, rollback, history, remove)")
              ]
          ],
      runTestM "a plan comes with its files' contents, or names the one that cannot be read" $ do
        let fileFrom source = "{\"form\":\"pc-1\",\"changes\":[{\"kind\":\"file\",\"path\":\"a\"," <> source <> "}]}"
        written <- planFromJson windowsStoreDir (fileFrom "\"text\":\"\195\188\"")
        absent <- planFromJson windowsStoreDir (fileFrom "\"source\":\"no-such-folder/a\"")
        pure $
          assertEqual "written" (Right (Plan [FileSetting (recordedPath "a") "\195\188"])) written
            `andThen` refusal absent ["no-such-folder/a", "cannot be read"],
      runTest "every kind of change is read, in the plan's order" $
        assertEqual
          "plan"
          ( do
              file <- profilePath ".gitconfig"
              nested <- profilePath ".config/a.toml"
              editor <- variablePlace "EDITOR"
              tools <- variablePlace "TOOLS"
              bin <- pathEntry "%USERPROFILE%\\bin"
              extensions <- registryPlace "HKCU\\Software\\Explorer" "HideFileExt"
              pure . Plan $
                [ FileSetting file (SourcePath "C:/dots/gitconfig"),
                  FileSetting nested (SourceText "x = 1\n"),
                  ValueSetting editor (textValue "code --wait") noAbout,
                  ValueSetting tools (expandingValue "%USERPROFILE%\\t") noAbout,
                  EntrySetting bin,
                  ValueSetting extensions (dwordValue 0) (About (Just "explorer.showFileExtensions") (Just "ShellState"))
                ]
          )
          ( planOf
              [ "{\"kind\":\"file\",\"path\":\".gitconfig\",\"source\":\"C:/dots/gitconfig\"}",
                "{\"kind\":\"file\",\"path\":\".config/a.toml\",\"text\":\"x = 1\\n\"}",
                "{\"kind\":\"variable\",\"name\":\"EDITOR\",\"value\":\"code --wait\",\"expand\":false}",
                "{\"kind\":\"variable\",\"name\":\"TOOLS\",\"value\":\"%USERPROFILE%\\\\t\",\"expand\":true}",
                "{\"kind\":\"pathEntry\",\"entry\":\"%USERPROFILE%\\\\bin\"}",
                "{\"kind\":\"registry\",\"key\":\"HKEY_CURRENT_USER\\\\Software\\\\Explorer\",\"name\":\"HideFileExt\",\"type\":\"dword\",\"value\":0,\"option\":\"explorer.showFileExtensions\",\"area\":\"ShellState\"}"
              ]
          ),
      runTest "a value that is no plan, and a plan of another form, are refused by name" $
        refusal (readText "{\"name\":\"hello\"}") ["pkgs.pc"]
          `andThen` refusal (readText "{\"form\":\"pc-2\",\"changes\":[]}") ["'pc-2'", "'pc-1'"]
          `andThen` refusal (readText "[]") ["array", "not a set"],
      runTest "a kind, a field and a type that are not known are refused by name" $
        refusedFor ["{\"kind\":\"service\",\"name\":\"x\"}"] ["'service'", "newer"]
          `andThen` refusal (readText "{\"form\":\"pc-1\",\"changes\":[],\"machine\":{}}") ["'machine'"]
          `andThen` refusedFor ["{\"kind\":\"pathEntry\",\"entry\":\"C:\\\\bin\",\"first\":true}"] ["C:\\bin", "'first'"]
          `andThen` refusedFor [registryChange "link" "\"x\""] ["'link'", "HKCU\\Software\\Example"],
      runTest "an item set twice is refused, whatever its case" $
        refusedFor [fileChange ".gitconfig", fileChange ".GITCONFIG"] ["the file .GITCONFIG twice, to a text and to a text"]
          `andThen` refusedFor [fileChange ".config/a", "{\"kind\":\"file\",\"path\":\".config/A\",\"source\":\"C:/app/A\"}"] ["the file .config\\A twice, to a text and to what is in C:/app/A"]
          `andThen` refusedFor ["{\"kind\":\"variable\",\"name\":\"A\",\"value\":\"\"}", "{\"kind\":\"variable\",\"name\":\"a\",\"value\":\"\"}"] ["the variable a twice"],
      runTest "a PATH entry that two files of a plan ask for is no such conflict" $
        assertRight "a plan" (planOf ["{\"kind\":\"pathEntry\",\"entry\":\"C:\\\\bin\"}", "{\"kind\":\"pathEntry\",\"entry\":\"c:\\\\BIN\\\\\"}"]) (const Pass),
      runTest "a package is read from either spelling of its store, and puts the folder of its programs on the PATH" $
        allFailures
          [ assertEqual
              spelled
              (Right (Plan [PackageSetting (Package (StorePath hash "cmake.drv") "bin" (StorePath hash "cmake") (recordedEntry ("C:\\nix\\store\\" <> hash <> "-cmake\\bin")))]))
              (planOf [packageChange (spelled <> hash <> "-cmake") (",\"output\":\"bin\",\"drvPath\":\"" <> spelled <> hash <> "-cmake.drv\"")])
          | spelled <- ["/nix/store/", "C:\\\\nix\\\\store\\\\"]
          ],
      runTest "a package that is no path of the store, or lacks a field, is refused by name" $
        refusedFor [packageChange "C:/cmake" ""] ["C:/cmake", "no path of the store"]
          `andThen` refusedFor [packageChange ("/nix/store/" <> hash <> "-cmake") ",\"output\":\"out\""] ["the package cmake", "drvPath"]
          `andThen` refusedFor [packageChange ("/nix/store/" <> hash <> "-cmake") ",\"first\":true"] ["the package cmake", "'first'"],
      runTest "a package that two files of a plan ask for is one" $
        let twice = Plan [PackageSetting (packageOf name) | name <- ["cmake", "ninja", "cmake"]] :: Plan ContentHash
         in assertEqual "packages" (map packageOf ["cmake", "ninja"]) (planPackages twice),
      runTest "an entry of a PATH is a package's where it names the folder of programs of a store path" $
        assertEqual "a package" (Just (StorePath hash "cmake")) (entryPackage (packageEntry (packageOf "cmake")))
          `andThen` assertEqual "none" [Nothing, Nothing, Nothing] (map (entryPackage . recordedEntry) ["C:\\tools\\bin", "C:\\nix\\store\\" <> hash <> "-cmake", "bin"]),
      runTest "a file inside another file is refused" $
        refusedFor [fileChange "a/b", fileChange "A"] ["a\\b inside it"],
      runTest "a file has a source or a text" $
        refusedFor ["{\"kind\":\"file\",\"path\":\"a\"}"] ["the file a", "either"]
          `andThen` refusedFor ["{\"kind\":\"file\",\"path\":\"a\",\"source\":\"C:/a\",\"text\":\"\"}"] ["either"],
      runTest "a number that its type does not hold is refused" $
        refusedFor [registryChange "dword" "4294967296"] ["32 bits"]
          `andThen` refusedFor [registryChange "dword" "-1"] ["32 bits"]
          `andThen` refusedFor [registryChange "qword" "-1"] ["64 bits"]
          `andThen` refusedFor [registryChange "dword" "\"1\""] ["string", "not a whole number"]
          `andThen` refusedFor [registryChange "multiString" "[\"a\",\"\"]"] ["empty text"],
      runTest "a value has the bytes the registry holds" $
        assertEqual "text" (RegistryValue 1 "a\0\0\0") (textValue "a")
          `andThen` assertEqual "expanding" (RegistryValue 2 "\0\0") (expandingValue "")
          `andThen` assertEqual "texts" (RegistryValue 7 "a\0\0\0b\0\0\0\0\0") (textsValue ["a", "b"])
          `andThen` assertEqual "dword" (RegistryValue 4 (BS.pack [2, 1, 0, 0])) (dwordValue 258)
          `andThen` assertEqual "qword" (RegistryValue 11 (BS.pack [1, 0, 0, 0, 0, 0, 0, 0])) (qwordValue 1),
      runTest "a value is shown as its type reads it, with nothing in it for the terminal to act on" $
        allFailures
          [ assertEqual shown shown (shownValue value)
          | (shown, value) <-
              [ ("\"a?b\"", textValue "a\tb"),
                ("\"%X%\"", expandingValue "%X%"),
                ("258", dwordValue 258),
                ("18446744073709551615", qwordValue maxBound),
                ("[\"a\", \"b\"]", textsValue ["a", "b"]),
                ("a value of the type 3, 2 bytes long", RegistryValue 3 "ab")
              ]
          ],
      runTest "a value's text is read only where the text gives the value back" $
        assertEqual "text" (Just "a;b") (valueText (expandingValue "a;b"))
          `andThen` assertEqual "with no NUL" (Just "a") (valueText (RegistryValue 1 "a\0"))
          `andThen` assertEqual "another type" Nothing (valueText (dwordValue 1))
          `andThen` assertEqual "half a unit" Nothing (valueText (RegistryValue 1 "a"))
          `andThen` assertEqual "half a pair" Nothing (valueText (RegistryValue 1 (BS.pack [0, 0xD8])))
          `andThen` assertEqual "a NUL inside" Nothing (valueText (RegistryValue 1 "a\0\0\0b\0")),
      runTest "the mouse moves by the numbers that are written as text, and else by a new account's" $
        allFailures
          [ assertEqual (T.pack (show written)) motion (runIdentity (mouseMotion (Identity . (`lookup` written) . anyCaseText . placeName)))
          | (motion, written) <-
              [ ((6, 10, 1), []),
                ((0, 0, 0), [("MouseThreshold1", textValue "0"), ("MouseThreshold2", textValue "0"), ("MouseSpeed", textValue "0")]),
                ((5, 10, 1), [("MouseThreshold1", textValue "5"), ("MouseThreshold2", dwordValue 0), ("MouseSpeed", textValue "4294967296")])
              ]
          ],
      runTest "a place that is not the plan's to set is refused, with whose it is" $
        allFailures
          [ refusedFor [registryAt "HKLM\\Software\\Example"] ["HKLM", "signed-in user"],
            refusedFor [registryAt "HKCU"] ["names no key"],
            refusedFor [registryAt "HKCU\\Software\\\\Example"] ["empty name"],
            refusal (registryPlace "HKCU\\Environment\0\\Example" "Setting") ["control character"],
            refusal (registryPlace "HKCU\\Software\\Example" "Setting\0") ["HKCU\\Software\\Example", "control character"],
            refusedFor [registryAt "HKCU\\environment"] ["environment.variables"],
            refusedFor [registryAt "HKCU\\Volatile Environment\\1"] ["sign-in"],
            refusedFor [registryAt "HKCU\\Software\\Policies\\Example"] ["policies"],
            refusedFor [registryAt "HKCU\\SOFTWARE\\Microsoft\\Windows\\CurrentVersion\\Policies\\Explorer"] ["policies"],
            refusedFor [registryAt "HKCU\\Software\\Microsoft\\Windows\\CurrentVersion\\Explorer\\FileExts\\.pdf\\UserChoice"] ["default app"],
            refusal (variablePlace "path") ["environment.path"],
            refusal (variablePlace "") ["no name"],
            refusal (variablePlace "A=B") ["="],
            refusal (variablePlace "A\0") ["control character"]
          ],
      runTest "a path that is not a file in the profile folder is refused" $
        allFailures
          ( [ refusal (profilePath path) [path]
            | path <- ["", "/a", "a//b", "a/", "../a", "a/./b", "C:/a", "C:a", "a:b", "a?", "a\tb", "a.", "a ", "nul", "a/COM1.txt", "lpt\178", "AppData/Local/NOVA-NIX/pc/x"]
            ]
              <> [ assertRight path (profilePath path) (const Pass)
                 | path <- [".gitconfig", "a/b\\c", "console", "com", "AppData/Local/nova-nixos/x", "caf\233"]
                 ]
          ),
      runTest "an entry of a PATH is a full path" $
        allFailures
          ( [refusal (pathEntry entry) [entry] | entry <- ["", "bin", "C:bin", "a;C:\\b", "\"C:\\b\"", "\\", "\\\\", "%USERPROFILE%bin", "%USERPROFILE", "%%\\b", "C:\\\tools", "C:\\a\0"]]
              <> [assertRight entry (pathEntry entry) (const Pass) | entry <- ["C:\\b", "c:/b", "%USERPROFILE%\\b", "%TOOLS%", "%TOOLS%/b", "%HOMEDRIVE%%HOMEPATH%\\b", "\\\\server\\share"]]
          ),
      runTestM "taking out the entry that was added gives back any PATH, to the letter" . holdsFor $
        QC.forAll genPath $ \path ->
          QC.forAll genEntry $ \entry ->
            not (hasEntry variables entry path) QC.==>
              QC.conjoin
                [ removeEntry variables entry (addEntry entry path) QC.=== path,
                  QC.property (hasEntry variables entry (addEntry entry path))
                ],
      runTestM "a change made twice to a PATH that repeats no entry is made once" . holdsFor $
        QC.forAll (T.intercalate ";" . nubOrd . T.splitOn ";" <$> genPath) $ \path ->
          QC.forAll genEdit $ \edit ->
            applyEdit variables edit (applyEdit variables edit (Just path)) QC.=== applyEdit variables edit (Just path),
      runTest "an entry is added after the others and leaves the rest as it is" $
        assertEqual "none" (Just "C:\\b") (applyEdit variables (PathEdit [recordedEntry "C:\\b"] []) Nothing)
          `andThen` assertEqual "empty entries" "C:\\a;;C:\\c;C:\\b;" (addEntry (recordedEntry "C:\\b") "C:\\a;;C:\\c;")
          `andThen` assertEqual "case and backslash" True (hasEntry variables (recordedEntry "c:\\A") "C:\\a\\;C:\\b")
          `andThen` assertEqual "the last" "C:\\b;C:\\a" (removeEntry variables (recordedEntry "C:\\b") "C:\\b;C:\\a;c:\\B\\"),
      runTest "the variables of an entry are put in as Windows does it" $
        allFailures
          [ assertEqual given expected (entryText (withVariables variables (recordedEntry given)))
          | (given, expected) <-
              [ ("%X%\\c", "C:\\x\\c"),
                ("%x%%Y%", "C:\\x%X%"),
                ("%Z%\\c", "%Z%\\c"),
                ("50%X%", "50C:\\x"),
                ("%Z%X%", "%ZC:\\x"),
                ("%%X", "%%X"),
                ("a%", "a%")
              ]
          ],
      runTest "an entry is found and taken out in a PATH that was written with its variables put in" $
        assertEqual "found" True (hasEntry variables (recordedEntry "%X%\\c") "C:\\a;c:\\X\\c")
          `andThen` assertEqual "taken out" "C:\\a" (removeEntry variables (recordedEntry "%X%\\c") "C:\\a;c:\\X\\c")
          `andThen` assertEqual "not known" False (hasEntry variables (recordedEntry "%Z%\\c") "C:\\a;c:\\X\\c")
    ]

-- | The variables whose values the tests know.
variables :: Variables
variables = Map.fromList [(AnyCase "X", "C:\\x"), (AnyCase "Y", "%X%")]

-- ---------------------------------------------------------------------------
-- The record
-- ---------------------------------------------------------------------------

testPcRecord :: IO [Bool]
testPcRecord = do
  putStrLn "pc record:"
  sequence
    [ runTestM "a record is read back as it was written" . holdsFor $
        QC.forAll genState $ \state ->
          let written = renderJson (stateJson state)
              found = either (const Nothing) readState (parseJsonBytes written)
           in QC.conjoin [found QC.=== Just state, (renderJson . stateJson <$> found) QC.=== Just written],
      runTestM "a generation's plan is read back as it was written" . holdsFor $
        QC.forAll genPlan $ \plan ->
          let written = renderJson (planJson plan)
              found = either (const Nothing) (readRecordedPlan windowsStoreDir) (parseJsonBytes written)
           in QC.conjoin [found QC.=== Just plan, (renderJson . planJson <$> found) QC.=== Just written],
      runTest "a record of another form is none" $
        assertEqual "a plan" Nothing (readState (planJson (Plan [])))
          `andThen` assertEqual "a record" Nothing (readRecordedPlan windowsStoreDir (stateJson emptyState)),
      runTest "a package of a generation is where the store that is asked has it" $
        assertEqual
          "entry"
          (Just ["D:\\store\\" <> hash <> "-cmake\\bin"])
          (map (entryText . packageEntry) . planPackages <$> readRecordedPlan (StoreDir "D:\\store") (planJson (Plan [PackageSetting (packageOf "cmake")]))),
      runTest "an item is in each of the keys and folders above it, the outermost first" $
        assertEqual
          "file"
          (map (FolderContainer . recordedPath) ["a", "a\\b"])
          (itemContainers (FileItem (recordedPath "a\\b\\c")))
          `andThen` assertEqual "a file in the profile folder" [] (itemContainers (FileItem (recordedPath "a")))
          `andThen` assertEqual
            "value"
            (map KeyContainer <$> traverse recordedKey ["HKCU\\A", "HKCU\\A\\B"])
            (itemContainers . ValueItem <$> recordedPlace "HKCU\\A\\B" "x")
    ]

-- ---------------------------------------------------------------------------
-- Packages
-- ---------------------------------------------------------------------------

-- | What a command has done with a store, by operations that only note what
-- was asked of them, over folders of the test's own.
testPcPackages :: IO [Bool]
testPcPackages = do
  putStrLn "pc packages:"
  folder <- (</> "nova-nix-test-pc-packages") <$> Dir.getTemporaryDirectory
  let storeDir = StoreDir (folder </> "store")
      programsOf package = storePathToFilePath storeDir (packagePath package) </> "bin"
      lay package names = do
        Dir.createDirectoryIfMissing True (programsOf package)
        mapM_ (\name -> BS.writeFile (programsOf package </> name) "") names
      fakeRoot keeping path = do
        Dir.createDirectoryIfMissing True keeping
        Right () <$ BS.writeFile (keeping </> T.unpack (storePathBasename path)) ""
      queriesOver valid = (soQueries unexpectedOps) {sqValidPaths = pure . Set.intersection valid}
  forceRemoveIfExists folder
  sequence
    [ runTestM "a package is built where the store has its derivation, and else asked for by its path" $ do
        asked <- newIORef ([] :: [Text])
        let note line = Right () <$ modifyIORef' asked (<> [line])
            held = packageOf "held"
            made = packageOf "made"
            gone = packageOf "gone"
            docs = made {packageOutput = "doc", packagePath = StorePath hash "made-doc"}
            queries = queriesOver (Set.fromList [packagePath held, packageDerivation held, packageDerivation made])
            supply = storeSupply storeDir queries unexpectedOps {soBuild = \wanted -> note ("build " <> T.pack (show wanted)), soEnsurePath = \path -> note ("ensure " <> spName path)}
        parted <- supplyHas supply [held, made, gone]
        ended <- supplyObtain supply [held, made, docs, gone]
        said <- readIORef asked
        pure $
          assertEqual "had and lacked" ([held], [made, gone]) parted
            `andThen` assertEqual "ended" (Right ()) ended
            `andThen` assertEqual "asked" ["build " <> T.pack (show [(packageDerivation made, Set.fromList ["doc", "out" :: Text])]), "ensure held", "ensure gone"] said,
      runTestM "a package that does not build is refused in the build's words" $ do
        let made = packageOf "made"
            supply = storeSupply storeDir (queriesOver (Set.singleton (packageDerivation made))) unexpectedOps {soBuild = \_ -> pure (Left (BuildStop "Cannot build 'made'." 100))}
        ended <- supplyObtain supply [made]
        pure (assertEqual "ended" (Left "Cannot build 'made'.") ended),
      runTestM "a package that no cache has and whose derivation is gone is refused with what has it again" $ do
        let absent = unexpectedOps {soEnsurePath = \_ -> pure (Left (BuildStop "no such path" 1))}
            refused valid = supplyObtain (storeSupply storeDir (queriesOver (Set.fromList valid)) absent) [packageOf "made"]
        gone <- refused []
        held <- refused [packagePath (packageOf "made")]
        pure $
          refusal gone ["no such path\n", "the derivation that builds made", "nova-nix pc switch with the file as it was then"]
            `andThen` assertEqual "one that the store has" (Left "no such path") held,
      runTestM "the programs of a package are the files that Windows runs by their name" $ do
        let supply = storeSupply storeDir (soQueries unexpectedOps) unexpectedOps
        lay (packageOf "cmake") ["cmake.exe", "ctest.EXE", "a.cmd", "b.bat", "readme.txt", "zlib1.dll"]
        found <- supplyPrograms supply (packageOf "cmake")
        none <- supplyPrograms supply (packageOf "library")
        pure $
          assertEqual "found" (Right ["a.cmd", "b.bat", "cmake.exe", "ctest.EXE"]) found
            `andThen` assertEqual "none" (Right []) none,
      runTestM "a folder keeps the paths it was last given, and is not made for none" $ do
        let supply = storeSupply storeDir (soQueries unexpectedOps) unexpectedOps {soAddFileRoot = fakeRoot}
            keeping = folder </> "keeping"
            names = map (T.unpack . storePathBasename . packagePath . packageOf)
        none <- supplyKeep supply keeping []
        madeForNone <- Dir.doesDirectoryExist keeping
        first <- supplyKeep supply keeping (map (packagePath . packageOf) ["cmake", "ninja"])
        both <- sort <$> Dir.listDirectory keeping
        second <- supplyKeep supply keeping [packagePath (packageOf "ninja")]
        one <- Dir.listDirectory keeping
        pure $
          assertEqual "ended" [Right (), Right (), Right ()] [none, first, second]
            `andThen` assertEqual "made for none" False madeForNone
            `andThen` assertEqual "both" (names ["cmake", "ninja"]) both
            `andThen` assertEqual "one" (names ["ninja"]) one,
      runTestM "a folder lets go of a path only once it keeps all it is given" $ do
        let failing into path
              | spName path == "ninja" = pure (Left "it fails")
              | otherwise = fakeRoot into path
            supply = storeSupply storeDir (soQueries unexpectedOps) unexpectedOps {soAddFileRoot = failing}
            keeping = folder </> "letting-go"
            paths = map (packagePath . packageOf)
        first <- supplyKeep supply keeping (paths ["cmake"])
        second <- supplyKeep supply keeping (paths ["hello", "ninja"])
        kept <- sort <$> Dir.listDirectory keeping
        pure $
          assertEqual "ended" [Right (), Left "it fails"] [first, second]
            `andThen` assertEqual "kept" (map (T.unpack . storePathBasename) (paths ["cmake", "hello"])) kept
    ]
    `finally` forceRemoveIfExists folder

-- | A package of a store on Windows.
packageOf :: Text -> Package
packageOf name = Package (StorePath hash (name <> ".drv")) "out" (StorePath hash name) (recordedEntry (T.intercalate "\\" ["C:\\nix\\store", hash <> "-" <> name, "bin"]))

-- | The hash of every store path of these tests.
hash :: Text
hash = T.replicate 32 "a"

genState :: QC.Gen State
genState =
  State
    <$> QC.arbitrary
    <*> QC.oneof [pure Nothing, Just <$> genNumber]
    <*> few (GenerationMade <$> genNumber <*> (EpochSeconds <$> QC.arbitrary))
    <*> genHeld
    <*> (Set.fromList <$> few genContainer)
    <*> genMaybe (Pending <$> few genStep <*> (Set.fromList <$> few genContainer))
  where
    genNumber = GenerationNumber <$> QC.arbitrary

genHeld :: QC.Gen Held
genHeld =
  Held . Map.fromList
    <$> few ((,) <$> genFile <*> (HeldFile <$> genOriginal <*> genContents))
    <*> (Map.fromList <$> few ((,) <$> genPlace <*> (HeldValue <$> genMaybe genValue <*> genValue <*> genAbout)))
    <*> genMaybe (HeldPath <$> genMaybe genValue <*> (Map.fromList <$> few ((,) <$> genEntry <*> QC.elements [EntryWasThere, EntryAdded])))
  where
    genOriginal = QC.oneof [pure NoOriginal, pure OriginalInPlace, OriginalKept <$> genKept <*> genContents]

genStep :: QC.Gen Step
genStep =
  QC.oneof
    [ FileStep <$> genFile <*> genFileState <*> genFileState,
      ValueStep <$> genPlace <*> genMaybe genValue <*> genMaybe genValue <*> genAbout,
      PathStep <$> genMaybe genValue <*> genMaybe genValue <*> genEdit
    ]
  where
    genFileState = QC.oneof [pure NoFile, OurFile <$> genContents, TheirFile <$> genKept <*> genContents]

genPlan :: QC.Gen (Plan ContentHash)
genPlan = Plan <$> few (QC.oneof [FileSetting <$> genFile <*> genContents, ValueSetting <$> genPlace <*> genValue <*> genAbout, EntrySetting <$> genEntry, PackageSetting <$> genPackage])
  where
    genPackage = (\name output -> (packageOf name) {packageOutput = output}) <$> QC.elements ["cmake", "ninja"] <*> QC.elements ["out", "bin"]

genContainer :: QC.Gen Container
genContainer = QC.oneof [KeyContainer . placeKey <$> genPlace, FolderContainer <$> genFile]

genFile :: QC.Gen ProfilePath
genFile = recordedPath <$> QC.elements [".gitconfig", ".GitConfig", ".config\\a.toml", "caf\233\\\"x\""]

genPlace :: QC.Gen RegistryPlace
genPlace = QC.elements (mapMaybe (uncurry recordedPlace) [("HKCU\\Software\\A", ""), ("HKCU\\software\\a", "Name"), ("HKCU\\Environment", "EDITOR")])

genValue :: QC.Gen RegistryValue
genValue = RegistryValue <$> QC.arbitrary <*> (BS.pack <$> QC.arbitrary)

genAbout :: QC.Gen About
genAbout = About <$> genMaybe (QC.elements ["theme.dark", ""]) <*> genMaybe (pure "Environment")

genContents :: QC.Gen ContentHash
genContents = ContentHash <$> QC.elements ["ab12", "cd34"]

genKept :: QC.Gen KeptName
genKept = KeptName <$> QC.elements ["1-1", "2-1"]

genMaybe :: QC.Gen a -> QC.Gen (Maybe a)
genMaybe gen = QC.oneof [pure Nothing, Just <$> gen]

few :: QC.Gen a -> QC.Gen [a]
few = QC.resize 4 . QC.listOf

-- | A property as a test's result.
holdsFor :: (QC.Testable property) => property -> IO TestResult
holdsFor property = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} property
  pure $ if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))

genPath :: QC.Gen Text
genPath = T.intercalate ";" <$> QC.resize 6 (QC.listOf (QC.elements ["", "C:\\a", "c:\\A\\", "C:\\b", "%X%\\c", "D:\\ d"]))

genEntry :: QC.Gen PathEntry
genEntry = recordedEntry <$> QC.elements ["C:\\a", "C:\\B", "%X%\\c", "C:\\x\\c", "E:\\e"]

-- | A change that takes out no entry it adds.
genEdit :: QC.Gen PathEdit
genEdit = do
  added <- QC.sublistOf (map recordedEntry ["C:\\a", "E:\\e"])
  removed <- QC.sublistOf (map recordedEntry ["C:\\b", "%X%\\c"])
  pure (PathEdit added removed)
