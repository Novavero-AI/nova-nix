{-# LANGUAGE LambdaCase #-}

-- | What becomes of the settings a flake asks to be used with, its
-- @nixConfig@.
--
-- A flake is somebody else's, and a setting can give it the user's rights: a
-- cache to trust, a program to run after each build, a registry that says
-- which flake a name leads to.  So but for the few below, a setting is used
-- only where the user accepts every flake's settings, said once that this
-- value of it is trusted, or says so now.  Those few are the prompt of a
-- @develop@ shell, which nothing but @develop@ reads and which runs the
-- flake's own code anyway, and the summary of a commit of the flake's own
-- lock file.  Upstream takes the registry without asking too.  And two are
-- never used, since no command lets a flake decide them: the store, and
-- whether evaluation is pure.
--
-- What is asked shows the setting as it is: a character that a terminal acts
-- on, or that shows as nothing, is written out, so that a flake cannot hide
-- what it asks for.
module Nix.Flake.Settings
  ( -- * The settings
    AskedSetting (..),
    askedSettings,
    shownSetting,
    settingAssignments,

    -- * What becomes of one
    AcceptSettings (..),
    SettingRule (..),
    settingRule,

    -- * Asking
    Asker (..),
    allowQuestion,
    rememberQuestion,
    saysYes,
    ignoredWarning,
    neverUsedWarning,
    savedNotice,

    -- * Trusted values
    TrustedSettings,
    noTrustedSettings,
    rememberedAnswer,
    rememberAnswer,
    readTrustedSettings,
    renderTrustedSettings,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import Data.Char (GeneralCategory (Space), generalCategory, isPrint, ord)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Config (ConfigAssignment (..))
import Nix.Flake.File (ConfigSetting (..), FlakeSetting (..))
import Nix.Json (Json (..), parseJson, renderJson)
import Numeric (showHex)

-- ---------------------------------------------------------------------------
-- The settings
-- ---------------------------------------------------------------------------

-- | A setting a flake asks for, its value as @nix.conf@ spells it.  The value
-- of one that is a path is the path in the flake's source: the copy that the
-- setting will name is made once the user has taken it.
data AskedSetting = AskedSetting
  { asName :: !Text,
    asValue :: !ByteString
  }
  deriving (Eq, Show)

-- | The settings a flake asks for, in the order of their names.
askedSettings :: Map Text FlakeSetting -> [AskedSetting]
askedSettings = map (uncurry AskedSetting) . Map.toAscList . Map.map asked
  where
    asked = \case
      SettingValue setting -> spelled setting
      SettingPath path -> TE.encodeUtf8 path

-- | The settings that are used, in the order of their names, as lines of
-- @nix.conf@ set them.
settingAssignments :: Map Text ConfigSetting -> [ConfigAssignment]
settingAssignments = map (\(name, setting) -> ConfigAssignment (TE.encodeUtf8 name) (spelled setting)) . Map.toAscList

-- | A setting's value as @nix.conf@ spells it.
spelled :: ConfigSetting -> ByteString
spelled = \case
  ConfigString text -> text
  ConfigInt n -> BC.pack (show n)
  ConfigBool flag -> if flag then "true" else "false"
  -- Upstream leaves out the empty strings that a list starts with.
  ConfigStrings listed -> BC.unwords (dropWhile BC.null listed)

-- | A setting's name or value as a message shows it: with each character
-- that a terminal acts on, that shows as nothing, or that shows as a space
-- and is another, written as its escape in a string, or else by its number.
shownText :: Text -> Text
shownText = T.concatMap shownCharacter

shownCharacter :: Char -> Text
shownCharacter c
  | isPrint c && not (isBlank c) = T.singleton c
  | otherwise = escaped
  where
    escaped = fromMaybe ("\\x{" <> T.pack (showHex (ord c) "") <> "}") (List.lookup c [('\n', "\\n"), ('\r', "\\r"), ('\t', "\\t")])

-- | Whether a character that prints, by its category, shows as nothing or as
-- a space.  The space itself is none.
isBlank :: Char -> Bool
isBlank c = c /= ' ' && (generalCategory c == Space || any (\(from, to) -> from <= c && c <= to) blankRanges)

-- | The letters, marks and symbols that show as nothing: those that Unicode
-- says are ignored where they are not supported, which are fillers, joiners
-- and variation selectors, and those whose own shape is a blank.
blankRanges :: [(Char, Char)]
blankRanges =
  [ ('\x034F', '\x034F'),
    ('\x115F', '\x1160'),
    ('\x17B4', '\x17B5'),
    ('\x180B', '\x180F'),
    ('\x2800', '\x2800'),
    ('\x3164', '\x3164'),
    ('\xFE00', '\xFE0F'),
    ('\xFFA0', '\xFFA0'),
    ('\x13441', '\x13442'),
    ('\x16FE4', '\x16FE4'),
    ('\x1D159', '\x1D159'),
    ('\xE0000', '\xE0FFF')
  ]

-- | A setting's name and value as messages show them.
shownSetting :: AskedSetting -> (Text, Text)
shownSetting (AskedSetting name value) = (shownText name, shownText (TE.decodeUtf8Lenient value))

-- ---------------------------------------------------------------------------
-- What becomes of one
-- ---------------------------------------------------------------------------

-- | Whether the user takes the settings of any flake.
data AcceptSettings = AcceptEvery | AcceptTrusted
  deriving (Eq, Show)

-- | Whether a setting is used.
data SettingRule
  = -- | It is, and nothing is said.
    UsedUnasked
  | -- | It is not, whatever the user says, who is told and not asked.
    NeverUsed
  | -- | The user says, before ('rememberedAnswer') or when asked.
    UserSays
  deriving (Eq, Show)

-- | Whether a setting is used, by its name.
settingRule :: AcceptSettings -> AskedSetting -> SettingRule
settingRule accept setting
  | name `elem` neverFlakes = NeverUsed
  | accept == AcceptEvery || name `elem` harmless = UsedUnasked
  | otherwise = UserSays
  where
    name = fromMaybe (asName setting) (T.stripPrefix "extra-" (asName setting))
    neverFlakes = ["pure-eval", "store"]
    harmless = ["bash-prompt", "bash-prompt-prefix", "bash-prompt-suffix", "commit-lock-file-summary", "commit-lockfile-summary"]

-- ---------------------------------------------------------------------------
-- Asking
-- ---------------------------------------------------------------------------

-- | The flake whose settings the user is told of.
data Asker
  = -- | The one flake of the command, which upstream does not name.
    OnlyFlake
  | -- | One of several, by its reference.
    OneOfSeveral !Text
  deriving (Eq, Show)

-- | A setting by its name, and by its flake where there are several.
settingOf :: Asker -> AskedSetting -> Text
settingOf asker setting =
  "'" <> fst (shownSetting setting) <> "'" <> case asker of
    OnlyFlake -> ""
    OneOfSeveral flake -> " of flake '" <> shownText flake <> "'"

-- | The question whether a setting is used.
allowQuestion :: Asker -> AskedSetting -> Text
allowQuestion asker setting = "do you want to allow configuration setting " <> settingOf asker setting <> " to be set to '" <> snd (shownSetting setting) <> "' (y/N)?"

-- | The question whether the answer to the first is kept.
rememberQuestion :: Bool -> Text
rememberQuestion allowed = "do you want to permanently mark this value as " <> (if allowed then "trusted" else "untrusted") <> " (y/N)?"

-- | Whether a line given to a question is yes, which only a @y@ alone is.
saysYes :: Text -> Bool
saysYes line = T.toLower (T.strip line) == "y"

-- | The warning for a setting that is not used.
ignoredWarning :: Asker -> AskedSetting -> Text
ignoredWarning asker setting = "ignoring untrusted flake configuration setting " <> settingOf asker setting <> ".\nPass '--accept-flake-config' to trust it"

-- | The warning for a setting that no flake sets.
neverUsedWarning :: Asker -> AskedSetting -> Text
neverUsedWarning asker setting = "ignoring flake configuration setting " <> settingOf asker setting <> ", which no flake sets"

-- | What is said of a setting whose answer was kept, in the file shown.
savedNotice :: Text -> AskedSetting -> Text
savedNotice file setting = "Using saved setting for '" <> name <> " = " <> value <> "' from " <> file <> "."
  where
    (name, value) = shownSetting setting

-- ---------------------------------------------------------------------------
-- Trusted values
-- ---------------------------------------------------------------------------

-- | The answers that were kept: by the name of a setting and a value of it,
-- whether that value is trusted.
newtype TrustedSettings = TrustedSettings (Map Text (Map Text Bool))
  deriving (Eq, Show)

-- | No answers, as where none was kept.
noTrustedSettings :: TrustedSettings
noTrustedSettings = TrustedSettings Map.empty

-- | The answer that was kept for a setting's value, if one was.
rememberedAnswer :: TrustedSettings -> AskedSetting -> Maybe Bool
rememberedAnswer (TrustedSettings answers) (AskedSetting name value) = do
  text <- either (const Nothing) Just (TE.decodeUtf8' value)
  Map.lookup name answers >>= Map.lookup text

-- | The kept answers with one more, or nothing for a value that is not
-- UTF-8, which the file cannot hold.
rememberAnswer :: AskedSetting -> Bool -> TrustedSettings -> Maybe TrustedSettings
rememberAnswer (AskedSetting name value) allowed (TrustedSettings answers) = case TE.decodeUtf8' value of
  Left _ -> Nothing
  Right text -> Just (TrustedSettings (Map.insertWith Map.union name (Map.singleton text allowed) answers))

-- | Read the file of kept answers, or why it holds none.
readTrustedSettings :: ByteString -> Either Text TrustedSettings
readTrustedSettings bytes = either (const (Left "it is not valid UTF-8")) Right (TE.decodeUtf8' bytes) >>= parseJson >>= fmap TrustedSettings . members (members answer)
  where
    members :: (Json -> Either Text a) -> Json -> Either Text (Map Text a)
    members each = \case
      JsonObject object -> traverse each object
      _ -> Left "a setting's values are not an object"
    answer = \case
      JsonBool allowed -> Right allowed
      _ -> Left "whether a value is trusted is not a Boolean"

-- | The file of kept answers.
renderTrustedSettings :: TrustedSettings -> ByteString
renderTrustedSettings (TrustedSettings answers) = renderJson (JsonObject (Map.map (JsonObject . Map.map JsonBool) answers))
