{-# LANGUAGE LambdaCase #-}

-- | Tests of what becomes of the settings a flake asks for: which are used,
-- what is asked, and the answers that are kept.
module Test.FlakeSettings
  ( testFlakeSettings,
  )
where

import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Config (ConfigAssignment (..))
import Nix.DataHome (DataHome (..), dataDirectory, readDataHome)
import Nix.Flake.File (ConfigSetting (..), FlakeSetting (..))
import Nix.Flake.Settings (AcceptSettings (..), AskedSetting (..), SettingRule (..), allowQuestion, askedSettings, ignoredWarning, neverUsedWarning, noTrustedSettings, readTrustedSettings, rememberAnswer, rememberQuestion, rememberedAnswer, renderTrustedSettings, savedNotice, saysYes, settingAssignments, settingRule)
import Nix.HostPath (asciiPath)
import Numeric (showHex)
import qualified System.Info as SI
import Test.Harness (andThen, assertEqual, quickly, runTest, runTestM, withEnvVar)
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
          [ allowQuestion (AskedSetting "sandbox" "false"),
            rememberQuestion True,
            rememberQuestion False,
            ignoredWarning (AskedSetting "sandbox" "false"),
            neverUsedWarning (AskedSetting "store" "local"),
            savedNotice "~/.local/share/nix/trusted-settings.json" (AskedSetting "sandbox" "false")
          ],
      runTest "what a terminal acts on is written out in what is asked" $
        assertEqual
          "question"
          "do you want to allow configuration setting 'post\\x{1b}[2K' to be set to '/bin/evil\\r\\x{1b}[8mhidden\\x{202e}\\n' (y/N)?"
          (allowQuestion (AskedSetting "post\ESC[2K" (TE.encodeUtf8 "/bin/evil\r\ESC[8mhidden\x202E\n"))),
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
       in allowQuestion (AskedSetting given (TE.encodeUtf8 given)) QC.=== "do you want to allow configuration setting '" <> shown <> "' to be set to '" <> shown <> "' (y/N)?"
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
