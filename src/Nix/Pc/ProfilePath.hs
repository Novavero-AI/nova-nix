-- | The path of a file in the signed-in user's profile folder, which is the
-- only place a plan puts files.
module Nix.Pc.ProfilePath
  ( ProfilePath,
    profilePath,
    recordedPath,
    pathText,
    pathNames,
    foldersAbove,
  )
where

import Data.Char (isControl)
import Data.List (inits, isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Pc.AnyCase (AnyCase (..))

-- | The names that lead from the profile folder to a file, or to a folder
-- one is in.
newtype ProfilePath = ProfilePath (NonEmpty AnyCase)
  deriving (Eq, Ord, Show)

-- | A path as it is written below the profile folder, with backslashes.
pathText :: ProfilePath -> Text
pathText = T.intercalate "\\" . NE.toList . pathNames

-- | The names that lead from the profile folder to a path, its own last.
pathNames :: ProfilePath -> NonEmpty Text
pathNames (ProfilePath names) = anyCaseText <$> names

-- | The path that 'pathText' wrote, whatever is refused of a new one: a file
-- that was put there can still be given back.
recordedPath :: Text -> ProfilePath
recordedPath text = ProfilePath (AnyCase <$> NE.map T.pack (splitNames (T.unpack text)))
  where
    splitNames given = case break (== '\\') given of
      (name, _ : rest) -> NE.cons name (splitNames rest)
      (name, []) -> name :| []

-- | The folders below the profile folder that a path is in, the outermost
-- first.
foldersAbove :: ProfilePath -> [ProfilePath]
foldersAbove (ProfilePath names) = mapMaybe (fmap ProfilePath . NE.nonEmpty) (inits (NE.init names))

-- | The path a plan names, with a slash or a backslash between its names, or
-- why it is not a file in the profile folder that Windows can hold.
profilePath :: Text -> Either Text ProfilePath
profilePath text = case T.split (`elem` ['/', '\\']) text of
  [] -> refused "is empty"
  first : rest
    | T.any (== ':') text -> refused "is not a path below the profile folder, such as .config/app.toml"
    | any (`elem` ["", ".", ".."]) (first : rest) -> refused "has an empty name, a . or a .. in it"
    | any unusable (first : rest) -> refused "has a name in it that Windows gives no file"
    | ownFolder `isPrefixOf` map AnyCase (first : rest) -> refused "is in the folder where nova-nix keeps what it records"
    | otherwise -> Right (ProfilePath (AnyCase <$> first :| rest))
  where
    refused reason = Left ("the file '" <> text <> "' " <> reason)
    ownFolder = map AnyCase ["AppData", "Local", "nova-nix"]

-- | Whether Windows gives no file a name: it holds a character that is not
-- for names, ends with a dot or a space, which Windows drops, or is a
-- device's, whatever follows its first dot.
unusable :: Text -> Bool
unusable name =
  T.any (\c -> isControl c || c `elem` ("<>\"|?*" :: String)) name
    || any (`T.isSuffixOf` name) [".", " "]
    || AnyCase (T.dropWhileEnd (== ' ') (T.takeWhile (/= '.') name)) `elem` deviceNames

deviceNames :: [AnyCase]
deviceNames =
  map AnyCase $
    ["CON", "PRN", "AUX", "NUL", "CONIN$", "CONOUT$"]
      <> [port <> T.singleton number | port <- ["COM", "LPT"], number <- "123456789\185\178\179"]
