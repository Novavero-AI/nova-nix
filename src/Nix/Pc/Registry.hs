-- | The part of the Windows registry that is the signed-in user's own,
-- @HKEY_CURRENT_USER@: its keys, the places of values in them, and the values
-- as the registry holds them, a type and bytes.  A place is made only by a
-- function that refuses, by name, one that is not for a program to set.
module Nix.Pc.Registry
  ( -- * Keys
    RegistryKey,
    keyText,
    keyPath,
    recordedKey,
    enclosingKeys,

    -- * Places
    RegistryPlace,
    placeKey,
    placeName,
    placeShownName,
    placeText,
    registryPlace,
    variablePlace,
    variableName,
    pathPlace,
    recordedPlace,

    -- * Values
    RegistryValue (..),
    textValue,
    expandingValue,
    textsValue,
    dwordValue,
    qwordValue,
    expandsVariables,
    valueText,
    withText,
    shownValue,

    -- * The mouse
    mouseArea,
    movesMouse,
    mouseMotion,
  )
where

import Control.Monad ((>=>))
import Data.Bits (shiftL, toIntegralSized, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (isControl)
import Data.List (find, inits, isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Data.Word (Word32, Word64)
import Foreign.C.Types (CInt)
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Utf16 (utf16Length)
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- Keys
-- ---------------------------------------------------------------------------

-- | A key below @HKEY_CURRENT_USER@, by the names that lead to it.
newtype RegistryKey = RegistryKey (NonEmpty AnyCase)
  deriving (Eq, Ord, Show)

-- | A key as a message writes it, @HKCU\\Software\\Example@.
keyText :: RegistryKey -> Text
keyText key = userRoot <> keySeparator <> keyPath key

-- | A key by its names below @HKEY_CURRENT_USER@, as Windows is asked for
-- it.
keyPath :: RegistryKey -> Text
keyPath (RegistryKey names) = T.intercalate keySeparator (map anyCaseText (NE.toList names))

-- | The key that 'keyText' wrote, whatever is refused of a new one: what
-- was set there can still be given back.
recordedKey :: Text -> Maybe RegistryKey
recordedKey text = case T.splitOn keySeparator text of
  root : first : rest | root == userRoot -> Just (RegistryKey (AnyCase <$> first :| rest))
  _ -> Nothing

-- | The keys a key is in, the outermost first, and itself last.
enclosingKeys :: RegistryKey -> [RegistryKey]
enclosingKeys (RegistryKey names) = mapMaybe (fmap RegistryKey . NE.nonEmpty) (inits (NE.toList names))

-- | What stands between the names of a key.
keySeparator :: Text
keySeparator = "\\"

-- | The short name of @HKEY_CURRENT_USER@, which messages use.
userRoot :: Text
userRoot = "HKCU"

-- | The names of @HKEY_CURRENT_USER@ a plan may use.
userRoots :: [AnyCase]
userRoots = [AnyCase userRoot, AnyCase "HKEY_CURRENT_USER"]

-- | The most UTF-16 units Windows takes in the name of a key.
maxKeyNameUnits :: Int
maxKeyNameUnits = 255

-- | The key a plan names, or why it is none of the user's own.
userKey :: Text -> Either Text RegistryKey
userKey key = case T.splitOn keySeparator key of
  root : names
    | AnyCase root `elem` userRoots -> maybe (refused "names no key below it") (belowRoot . fmap AnyCase) (NE.nonEmpty names)
  _ -> refused ("is not below " <> userRoot <> ", and nova-nix pc changes the signed-in user's own settings alone")
  where
    refused reason = Left ("the registry key '" <> key <> "' " <> reason)
    belowRoot names
      | any (T.null . anyCaseText) names = refused "has an empty name in it"
      | any (T.any isControl . anyCaseText) names = refused "has a control character in it"
      | any ((> maxKeyNameUnits) . utf16Length . anyCaseText) names = refused "has a name in it that is longer than Windows takes"
      | otherwise = Right (RegistryKey names)

-- | The key Windows makes a user's environment from.
environmentKey :: RegistryKey
environmentKey = RegistryKey (AnyCase "Environment" :| [])

-- ---------------------------------------------------------------------------
-- Places
-- ---------------------------------------------------------------------------

-- | Where a value is: its key, and its name in the key, which is empty for
-- the key's default value.
data RegistryPlace = RegistryPlace !RegistryKey !AnyCase
  deriving (Eq, Ord, Show)

-- | The key a place is in.
placeKey :: RegistryPlace -> RegistryKey
placeKey (RegistryPlace key _) = key

-- | The name of a place in its key.
placeName :: RegistryPlace -> AnyCase
placeName (RegistryPlace _ name) = name

-- | The name of a place as a message writes it: a key's default value has
-- the name that Windows' registry editor gives it.
placeShownName :: RegistryPlace -> Text
placeShownName (RegistryPlace _ (AnyCase name))
  | T.null name = "(Default)"
  | otherwise = name

-- | A place as a message writes it: its key, and its name in brackets.
placeText :: RegistryPlace -> Text
placeText place = keyText (placeKey place) <> " [" <> placeShownName place <> "]"

-- | The place of a value that a plan sets by its key and its name, or why
-- it may not.
registryPlace :: Text -> Text -> Either Text RegistryPlace
registryPlace keyGiven name = do
  key <- userKey keyGiven
  let refused reason = Left (keyText key <> " " <> reason)
  if T.any isControl name
    then refused "has a value with a control character in its name"
    else maybe (Right (RegistryPlace key (AnyCase name))) refused (guarded key)

-- | Why a key is not for a plan to set values in, if it is not.
guarded :: RegistryKey -> Maybe Text
guarded (RegistryKey names) = snd <$> find (any (`isPrefixOf` below) . fst) places
  where
    below = NE.toList names
    path = map AnyCase . T.splitOn keySeparator
    -- The key by which Windows records the app a file type or link opens
    -- with, wherever it is.
    chosenApps = [before <> [AnyCase choice] | before <- inits below, choice <- ["UserChoice", "UserChoiceLatest"]]
    places =
      [ ([path "Environment"], "holds the user's variables, which environment.variables and environment.path set"),
        ([path "Volatile Environment"], "is written by Windows at each sign-in"),
        ( [path "Software\\Policies", path "Software\\Microsoft\\Windows\\CurrentVersion\\Policies"],
          "belongs to the policies of whoever manages this PC"
        ),
        (chosenApps, "records the default app the user chose, which Windows lets no other program change")
      ]

-- | The place of a user's environment variable, or why a plan may not set
-- it.
variablePlace :: Text -> Either Text RegistryPlace
variablePlace name
  | T.null name = Left "an environment variable has no name"
  | T.any (\c -> c == '=' || isControl c) name = Left ("the environment variable '" <> name <> "' has an = or a control character in its name")
  | place == pathPlace = Left "the environment variable PATH is set by environment.path, which leaves the entries that are there"
  | otherwise = Right place
  where
    place = RegistryPlace environmentKey (AnyCase name)

-- | The name of the environment variable a place holds, if it holds one.
variableName :: RegistryPlace -> Maybe Text
variableName (RegistryPlace key (AnyCase name))
  | key == environmentKey = Just name
  | otherwise = Nothing

-- | The place of the user's own @PATH@.
pathPlace :: RegistryPlace
pathPlace = RegistryPlace environmentKey (AnyCase "Path")

-- | The place of a key that 'keyText' wrote and a name, whatever is refused
-- of a new one ('recordedKey').
recordedPlace :: Text -> Text -> Maybe RegistryPlace
recordedPlace key name = (`RegistryPlace` AnyCase name) <$> recordedKey key

-- ---------------------------------------------------------------------------
-- Values
-- ---------------------------------------------------------------------------

-- | A value as the registry holds it.  Any type and any bytes are kept, so
-- that what was there goes back as it was.
data RegistryValue = RegistryValue
  { -- | The number of its type, such as 1 for @REG_SZ@.
    valueType :: !Word32,
    -- | Its bytes.
    valueBytes :: !ByteString
  }
  deriving (Eq, Show)

stringType, expandStringType, dwordType, multiStringType, qwordType :: Word32
stringType = 1
expandStringType = 2
dwordType = 4
multiStringType = 7
qwordType = 11

-- | A @REG_SZ@ value.
textValue :: Text -> RegistryValue
textValue = RegistryValue stringType . terminated

-- | A @REG_EXPAND_SZ@ value, in which Windows puts the value of each
-- variable written between percent signs.
expandingValue :: Text -> RegistryValue
expandingValue = RegistryValue expandStringType . terminated

-- | A @REG_MULTI_SZ@ value.  An empty text ends the list where it is read,
-- so none of the texts is empty.
textsValue :: [Text] -> RegistryValue
textsValue texts = RegistryValue multiStringType (foldMap terminated texts <> terminated "")

-- | A @REG_DWORD@ value.
dwordValue :: Word32 -> RegistryValue
dwordValue = RegistryValue dwordType . BL.toStrict . BB.toLazyByteString . BB.word32LE

-- | A @REG_QWORD@ value.
qwordValue :: Word64 -> RegistryValue
qwordValue = RegistryValue qwordType . BL.toStrict . BB.toLazyByteString . BB.word64LE

-- | A text in the registry's encoding, with the NUL that ends it.
terminated :: Text -> ByteString
terminated text = TE.encodeUtf16LE (text <> "\0")

-- | Whether Windows puts in the values of the variables that a value names.
expandsVariables :: RegistryValue -> Bool
expandsVariables = (== expandStringType) . valueType

-- | The text of a @REG_SZ@ or @REG_EXPAND_SZ@ value, with no NUL at its end.
-- 'Nothing' for a value of another type, and for one that no text gives
-- back: with half a surrogate pair, half a unit or a NUL inside.
valueText :: RegistryValue -> Maybe Text
valueText value
  | valueType value `notElem` [stringType, expandStringType] = Nothing
  | TE.encodeUtf16LE decoded /= valueBytes value = Nothing
  | T.any (== '\0') text = Nothing
  | otherwise = Just text
  where
    decoded = TE.decodeUtf16LEWith TE.lenientDecode (valueBytes value)
    text = T.dropWhileEnd (== '\0') decoded

-- | A value of the same type that holds another text.
withText :: Text -> RegistryValue -> RegistryValue
withText text value = value {valueBytes = terminated text}

-- | A value as a message shows it: a text in quotes, a list of them, a
-- number, and of a value of any other type its type and size.
shownValue :: RegistryValue -> Text
shownValue value
  | Just text <- valueText value = quoted text
  | valueType value == multiStringType = "[" <> T.intercalate ", " (map quoted (filter (not . T.null) (T.splitOn "\0" (TE.decodeUtf16LEWith TE.lenientDecode bytes)))) <> "]"
  | valueType value `elem` [dwordType, qwordType] = shown (BS.foldr (\byte above -> above `shiftL` 8 .|. toInteger byte) 0 bytes)
  | otherwise = "a value of the type " <> shown (toInteger (valueType value)) <> ", " <> shown (toInteger (BS.length bytes)) <> " bytes long"
  where
    bytes = valueBytes value
    shown = T.pack . show
    -- A control character would be read by the terminal.
    quoted text = "\"" <> T.map (\c -> if isControl c then '?' else c) text <> "\""

-- ---------------------------------------------------------------------------
-- The mouse
-- ---------------------------------------------------------------------------

-- | The area of the settings that the mouse's motion is one of.
mouseArea :: Text
mouseArea = "Mouse"

-- | The places of the numbers that the mouse moves by: the two thresholds of
-- its acceleration, and its speed.
threshold1Place, threshold2Place, speedPlace :: RegistryPlace
threshold1Place = mousePlace "MouseThreshold1"
threshold2Place = mousePlace "MouseThreshold2"
speedPlace = mousePlace "MouseSpeed"

mousePlace :: Text -> RegistryPlace
mousePlace = RegistryPlace (RegistryKey (AnyCase "Control Panel" :| [AnyCase "Mouse"])) . AnyCase

-- | Whether a place has one of the numbers of 'mouseMotion'.
movesMouse :: RegistryPlace -> Bool
movesMouse = (`elem` [threshold1Place, threshold2Place, speedPlace])

-- | The numbers that the mouse moves by, its two thresholds and its speed,
-- given how the value at a place is read.  Each is written as text, and one
-- that is not there, or is no number, is the one a new account has.
mouseMotion :: (Applicative f) => (RegistryPlace -> f (Maybe RegistryValue)) -> f (CInt, CInt, CInt)
mouseMotion valueAt = (,,) <$> number 6 threshold1Place <*> number 10 threshold2Place <*> number 1 speedPlace
  where
    number usual place = fromMaybe usual . (>>= written) <$> valueAt place
    written = valueText >=> readMaybe . T.unpack >=> (toIntegralSized :: Integer -> Maybe CInt)
