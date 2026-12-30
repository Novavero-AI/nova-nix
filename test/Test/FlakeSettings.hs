{-# LANGUAGE LambdaCase #-}

-- | Tests of what becomes of the settings a flake asks for: which are used,
-- what is asked, and the answers that are kept.
module Test.FlakeSettings
  ( testFlakeSettings,
    testFlakeQuestions,
  )
where

import Control.Exception (finally)
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.Functor (void)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Cli.FlakeSettings (settledConfig, takenSettings)
import Nix.Config (ConfigAssignment (..), assignedSettings, defaultNixConfig, resolveConfig, storeSettingOverrides)
import Nix.DataHome (DataHome (..), dataDirectory, readDataHome)
import Nix.Flake.File (ConfigSetting (..), FlakeSetting (..))
import Nix.Flake.Settings (AcceptSettings (..), AskedSetting (..), Asker (..), SettingRule (..), allowQuestion, askedSettings, ignoredWarning, neverUsedWarning, noTrustedSettings, readTrustedSettings, rememberAnswer, rememberQuestion, rememberedAnswer, renderTrustedSettings, savedNotice, saysYes, settingAssignments, settingRule)
import Nix.HostPath (asciiPath)
import Nix.Logger (plainLogger)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory)
import System.FilePath ((</>))
import qualified System.Info as SI
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, quickly, runTest, runTestM, withEnvVar)
import qualified Test.QuickCheck as QC

-- | What becomes of a flake's settings.
testFlakeSettings :: IO [Bool]
testFlakeSettings = do
  putStrLn "flake-settings"
  keepsAnswers <- quickly (QC.forAll (QC.listOf genAnswer) answersAreKept)
  showsNothingHidden <- quickly (QC.forAll genPieces questionShowsAll)
  sequence
    [ runTest "a setting's value is spelled as nix.conf spells it" $
        assertEqual
          "settings"
          [ AskedSetting "a-list" "one two",
            AskedSetting "a-number" "-3",
            AskedSetting "a-path" "/nix/store/x-source/hook",
            AskedSetting "a-string" "as it is",
            AskedSetting "no" "false",
            AskedSetting "yes" "true"
          ]
          (askedSettings (Map.insert "a-path" (SettingPath "/nix/store/x-source/hook") (Map.map SettingValue written)))
          `andThen` assertEqual
            "assignments"
            [ConfigAssignment "a-list" "one two", ConfigAssignment "a-number" "-3", ConfigAssignment "a-string" "as it is", ConfigAssignment "no" "false", ConfigAssignment "yes" "true"]
            (settingAssignments written),
      runTest "a shell's prompt and a commit's summary are used without asking, and nothing else is" $
        assertEqual
          "rules"
          (replicate 6 UsedUnasked ++ replicate 7 UserSays)
          ( map
              (\name -> settingRule AcceptTrusted (AskedSetting name "value"))
              [ "bash-prompt",
                "bash-prompt-prefix",
                "bash-prompt-suffix",
                "extra-bash-prompt",
                "commit-lock-file-summary",
                "commit-lockfile-summary",
                "flake-registry",
                "extra-flake-registry",
                "substituters",
                "extra-substituters",
                "accept-flake-config",
                "extra-extra-bash-prompt",
                "Bash-prompt"
              ]
          ),
      runTest "every setting is used where the user accepts them all, but for those no flake sets" $
        assertEqual "accepted" [UsedUnasked, UsedUnasked, NeverUsed, NeverUsed, NeverUsed] (map (rule AcceptEvery) ["sandbox", "eval-store", "store", "pure-eval", "extra-store"])
          `andThen` assertEqual "not accepted" [NeverUsed, NeverUsed] (map (rule AcceptTrusted) ["store", "pure-eval"]),
      runTest "an answer that was kept is for that value alone" $
        assertEqual
          "answers"
          [Just True, Nothing, Nothing, Just False]
          [ rememberedAnswer (answered "substituters" "https://a.invalid" True) (AskedSetting "substituters" "https://a.invalid"),
            rememberedAnswer (answered "substituters" "https://a.invalid" True) (AskedSetting "substituters" "https://a.invalid https://b.invalid"),
            rememberedAnswer (answered "substituters" "https://a.invalid" True) (AskedSetting "extra-substituters" "https://a.invalid"),
            rememberedAnswer (answered "sandbox" "false" False) (AskedSetting "sandbox" "false")
          ],
      runTest "the questions, the warning and the notice read as upstream's" $
        assertEqual
          "said"
          [ "do you want to allow configuration setting 'sandbox' to be set to 'false' (y/N)?",
            "do you want to permanently mark this value as trusted (y/N)?",
            "do you want to permanently mark this value as untrusted (y/N)?",
            "ignoring untrusted flake configuration setting 'sandbox'.\nPass '--accept-flake-config' to trust it",
            "ignoring flake configuration setting 'store', which no flake sets",
            "Using saved setting for 'sandbox = false' from ~/.local/share/nix/trusted-settings.json."
          ]
          [ allowQuestion OnlyFlake (AskedSetting "sandbox" "false"),
            rememberQuestion True,
            rememberQuestion False,
            ignoredWarning OnlyFlake (AskedSetting "sandbox" "false"),
            neverUsedWarning OnlyFlake (AskedSetting "store" "local"),
            savedNotice "~/.local/share/nix/trusted-settings.json" (AskedSetting "sandbox" "false")
          ],
      runTest "where a command reads several flakes, what is asked and warned of names the one that asks" $
        assertEqual
          "said"
          [ "do you want to allow configuration setting 'sandbox' of flake 'github:o/r' to be set to 'false' (y/N)?",
            "ignoring untrusted flake configuration setting 'sandbox' of flake 'github:o/r'.\nPass '--accept-flake-config' to trust it",
            "ignoring flake configuration setting 'sandbox' of flake 'github:o/r', which no flake sets"
          ]
          (map (\said -> said (OneOfSeveral "github:o/r") (AskedSetting "sandbox" "false")) [allowQuestion, ignoredWarning, neverUsedWarning]),
      runTest "what a terminal acts on is written out in what is asked" $
        assertEqual
          "question"
          "do you want to allow configuration setting 'post\\x{1b}[2K' to be set to '/bin/evil\\r\\x{1b}[8mhidden\\x{202e}\\n' (y/N)?"
          (allowQuestion OnlyFlake (AskedSetting "post\ESC[2K" (TE.encodeUtf8 "/bin/evil\r\ESC[8mhidden\x202E\n"))),
      runTest "no question shows a character that does not show, or a space that is another" showsNothingHidden,
      runTest "only a y alone is yes" $
        assertEqual "answers" [True, True, True, False, False, False, False] (map saysYes ["y", "Y", " y \r", "", "n", "yes", "yy"]),
      runTest "the file of answers reads back as what was kept, a later answer over an earlier one" keepsAnswers,
      runTest "the file of answers is upstream's" $
        assertEqual "file" "{\"sandbox\":{\"false\":false},\"substituters\":{\"https://a.invalid\":true}}" (renderTrustedSettings (answers [(AskedSetting "substituters" "https://a.invalid", True), (AskedSetting "sandbox" "false", False)])),
      runTest "a file that holds something else is refused" $
        assertEqual "refused" (replicate 6 True) (map (isLeft . readTrustedSettings) ["", "[]", "{\"a\":true}", "{\"a\":{\"b\":\"true\"}}", "{\"a\":{\"b\":true}", "{\"a\\\xff\":{}}"]),
      runTest "a value that is not UTF-8 is not kept" $
        assertEqual "kept" Nothing (renderTrustedSettings <$> rememberAnswer (AskedSetting "a" "\xff") True noTrustedSettings),
      dataHomeTest
    ]
  where
    written =
      Map.fromList
        [ ("yes", ConfigBool True),
          ("no", ConfigBool False),
          ("a-string", ConfigString "as it is"),
          ("a-number", ConfigInt (-3)),
          ("a-list", ConfigStrings ["", "one", "two"])
        ]
    rule accept name = settingRule accept (AskedSetting name "value")
    answered name value allowed = answers [(AskedSetting name value, allowed)]
    answers = foldl' (\kept (setting, allowed) -> fromMaybe kept (rememberAnswer setting allowed kept)) noTrustedSettings
    answersAreKept given =
      let kept = answers given
          lastAnswers = Map.fromList [((asName setting, asValue setting), allowed) | (setting, allowed) <- given]
       in readTrustedSettings (renderTrustedSettings kept) QC.=== Right kept
            QC..&&. [rememberedAnswer kept (AskedSetting name value) | (name, value) <- Map.keys lastAnswers] QC.=== map Just (Map.elems lastAnswers)
    questionShowsAll pieces =
      let given = T.pack (map pieceCharacter pieces)
          shown = T.concat (map shownPiece pieces)
       in allowQuestion OnlyFlake (AskedSetting given (TE.encodeUtf8 given)) QC.=== "do you want to allow configuration setting '" <> shown <> "' to be set to '" <> shown <> "' (y/N)?"
    pieceCharacter = \case
      Seen c -> c
      Unseen c -> c
    shownPiece = \case
      Seen c -> T.singleton c
      Unseen c -> "\\x{" <> T.pack (showHex (fromEnum c) "") <> "}"

-- | The folder that the answers are kept in is absolute.
dataHomeTest :: IO Bool
dataHomeTest
  | SI.os == "mingw32" = runTestM "the answers are kept in an absolute folder, whatever the variables hold" $ do
      named <- found "C:\\n" "" "C:\\h"
      others <- traverse (\variable -> found variable "C:\\x" "C:\\h") ["", ".", "\\n", "C:n"]
      pure $
        assertEqual "named" (Right (asciiPath "C:\\n")) (dataDirectory <$> named)
          `andThen` assertEqual "others" (replicate 4 True) (map (either (const False) isLocalAppData) others)
  | otherwise = runTestM "the answers are kept in an absolute folder, whatever the variables hold" $ do
      directories <- traverse (\(named, xdg, home) -> fmap dataDirectory <$> found named xdg home) [("/n", "/x", "/h"), ("", "/x", "/h"), ("n", "/x", "/h"), ("n", "", "/h"), ("", "x", "/h")]
      refused <- found "" "" "h"
      pure $
        assertEqual "directories" (map (Right . asciiPath) ["/n", "/x/nix", "/x/nix", "/h/.local/share/nix", "/h/.local/share/nix"]) directories
          `andThen` assertEqual "refused" (Left "the home directory 'h' is not an absolute path") refused
  where
    found named xdg home = withEnvVar "NIX_DATA_HOME" named . withEnvVar "XDG_DATA_HOME" xdg $ readDataHome (pure (Right (asciiPath home)))
    isLocalAppData = \case
      LocalAppDataDataHome _ -> True
      _ -> False

-- | The settings a command uses of those a flake asks for, the questions put
-- to the user, and the answers kept for the next command.
testFlakeQuestions :: IO [Bool]
testFlakeQuestions = do
  putStrLn "flake-questions"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-flake-questions"
      kept = root </> "home" </> "data" </> "trusted-settings.json"
      sandbox = AskedSetting "sandbox" "false"
      substituters = AskedSetting "substituters" "https://a.invalid"
      prompt = AskedSetting "bash-prompt" "$ "
      keepAs = rememberQuestion
      -- What a run comes to: the settings it uses, its questions, which are
      -- answered from the list, and what it says.
      taking home answers accept asked = do
        said <- newIORef []
        questions <- newIORef []
        left <- newIORef answers
        let note cell text = modifyIORef' cell (<> [text])
            logger = plainLogger (\_ line -> note said (TE.decodeUtf8Lenient line)) (\_ -> pure ())
            ask question = do
              note questions question
              readIORef left >>= \case
                answer : rest -> answer <$ writeIORef left rest
                [] -> pure False
        taken <- withEnvVar "NIX_DATA_HOME" home . withEnvVar "XDG_DATA_HOME" "" $ takenSettings logger (if null answers then Nothing else Just ask) (pure (Right (asciiPath "h"))) OnlyFlake accept asked
        (,,) taken <$> readIORef questions <*> readIORef said
      dataDir = root </> "home" </> "data"
      fresh action = forceRemoveIfExists root >> createDirectoryIfMissing True root >> action
  flip finally (forceRemoveIfExists root) $
    sequence
      [ runTestM "each setting is asked about by itself, and an answer that is kept is not asked for again" . fresh $ do
          asked <- taking dataDir [True, True, False, True] AcceptTrusted [prompt, sandbox, substituters]
          file <- BS.readFile kept
          again <- taking dataDir [] AcceptTrusted [prompt, sandbox, substituters]
          pure $
            assertEqual "asked" (Right [prompt, sandbox], [allowQuestion OnlyFlake sandbox, keepAs True, allowQuestion OnlyFlake substituters, keepAs False], ["warning: " <> ignoredWarning OnlyFlake substituters]) asked
              `andThen` assertEqual "file" "{\"sandbox\":{\"false\":true},\"substituters\":{\"https://a.invalid\":false}}" file
              `andThen` assertEqual "again" (Right [prompt, sandbox], [], [savedNotice (T.pack kept) sandbox, savedNotice (T.pack kept) substituters, "warning: " <> ignoredWarning OnlyFlake substituters]) again,
        runTestM "an answer that is not to be kept holds for one command" . fresh $ do
          asked <- taking dataDir [True, False] AcceptTrusted [sandbox]
          file <- doesFileExist kept
          pure (assertEqual "asked" (Right [sandbox], [allowQuestion OnlyFlake sandbox, keepAs True], []) asked `andThen` assertEqual "file" False file),
        runTestM "whether to keep one is not asked of a value the file cannot hold" . fresh $ do
          let bytes = AskedSetting "sandbox" "\xff"
          assertEqual "asked" (Right [bytes], [allowQuestion OnlyFlake bytes], []) <$> taking dataDir [True, True] AcceptTrusted [bytes],
        runTestM "with no one to ask a setting is not used" . fresh $
          assertEqual "unasked" (Right [], [], ["warning: " <> ignoredWarning OnlyFlake sandbox]) <$> taking dataDir [] AcceptTrusted [sandbox],
        runTestM "a setting no flake sets is not asked about, whatever the user accepts" . fresh $ do
          let store = AskedSetting "store" "local"
              said = ["warning: " <> neverUsedWarning OnlyFlake store]
          asked <- taking dataDir [True, True] AcceptTrusted [store]
          accepted <- taking dataDir [True, True] AcceptEvery [sandbox, store]
          pure (assertEqual "asked" (Right [], [], said) asked `andThen` assertEqual "accepted" (Right [sandbox], [], said) accepted),
        runTest "the settings that are taken stand over the command line's, and a daemon is told of them" $
          let flagged = [ConfigAssignment "sandbox" "true", ConfigAssignment "extra-substituters" "https://flag.invalid"]
              told = do
                config <- resolveConfig flagged
                (settled, added) <- snd (settledConfig config (Map.fromList [("sandbox", ConfigBool False), ("substituters", ConfigString "https://a.invalid")]))
                pure (storeSettingOverrides (assignedSettings flagged <> added) settled, storeSettingOverrides added settled)
              allowed = Map.fromList [("sandbox", "false"), ("substituters", "https://a.invalid")]
           in assertEqual "told" (Right (allowed, allowed)) told,
        runTest "no control character of a setting is in what is said of it" $
          assertEqual "refused" (Left "setting 'max-call-depth' has invalid value 'a\\u000ab'") (void (snd (settledConfig defaultNixConfig (Map.fromList [("max-call-depth", ConfigString "a\nb")]))))
            `andThen` assertEqual "warned" ["unknown experimental feature '\\u001b[2J'"] (fst (settledConfig defaultNixConfig (Map.fromList [("experimental-features", ConfigString "\ESC[2J")]))),
        runTestM "the answers are looked for only where one is needed, in a folder that has to be absolute" . fresh $ do
          unneeded <- taking "" [True] AcceptTrusted [prompt]
          (needed, questions, _) <- taking "" [True] AcceptTrusted [sandbox]
          pure $
            assertEqual "not needed" (Right [prompt], [], []) unneeded
              -- On Windows the answers are not below the home.
              `andThen` if SI.os == "mingw32" then Pass else assertEqual "needed" (Left "the home directory 'h' is not an absolute path", []) (needed, questions)
      ]

-- | An answer about one of a few settings, so that some are about one twice,
-- none of which is used without asking.
genAnswer :: QC.Gen (AskedSetting, Bool)
genAnswer = (,) <$> (AskedSetting <$> QC.elements ["substituters", "sandbox", "x"] <*> (TE.encodeUtf8 <$> genText)) <*> QC.arbitrary

genText :: QC.Gen Text
genText = T.pack <$> QC.listOf (QC.frequency [(4, QC.elements "ab \"\\"), (1, QC.elements "\n\ESC\x00E9\x202E")])

-- | A character of a flake's text, by whether a reader sees it.
data Piece = Seen !Char | Unseen !Char
  deriving (Show)

-- | Text of characters a reader sees among those that show as nothing, or as a
-- space, and those a terminal acts on.
genPieces :: QC.Gen [Piece]
genPieces = QC.listOf (QC.oneof [Seen <$> QC.elements seen, Unseen <$> QC.elements unseen])
  where
    seen = "abz09 '\"\\-_./:=\xE9\x3A9\x5D0\x4E2D\xAC00\x1F600\x301"
    unseen =
      concat
        [ -- Controls: escape, delete, and one of the C1 set.
          "\ESC\DEL\x9B",
          -- Spaces that are not the space.
          "\xA0\x1680\x2003\x202F\x205F\x3000\x2028\x2029",
          -- Hyphens, joiners, marks of direction and other formats.
          "\xAD\x61C\x180E\x200B\x200D\x200E\x202E\x2060\x2066\xFEFF\xE0041",
          -- Fillers, joiners and variation selectors that count as letters
          -- or marks.
          "\x34F\x115F\x1160\x17B4\x17B5\x180B\x180F\x3164\xFE00\xFE0F\xFFA0\xE0100\xE01EF",
          -- Letters and symbols whose shape is a blank.
          "\x2800\x13441\x16FE4\x1D159",
          -- Characters for private use, and none at all.
          "\xE000\x10FFFD\xFFFF"
        ]
