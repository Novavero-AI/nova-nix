-- | The text of a @PATH@: entries with a semicolon between them.  A change
-- adds and takes away entries of its own and leaves every other character as
-- it is, the empty entries that other programs leave among them.
module Nix.Pc.PathList
  ( -- * Entries
    PathEntry,
    pathEntry,
    recordedEntry,
    entryText,
    namesVariable,

    -- * Variables in entries
    Variables,
    withVariables,

    -- * Changing a PATH
    hasEntry,
    addEntry,
    removeEntry,
    PathEdit (..),
    inverseEdit,
    applyEdit,
  )
where

import Data.Char (isAsciiLower, isAsciiUpper, isControl)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Pc.AnyCase (AnyCase (..))

-- ---------------------------------------------------------------------------
-- Entries
-- ---------------------------------------------------------------------------

-- | A folder in a @PATH@, as it is written there.  Two are equal when they
-- differ in case or in backslashes at the end alone, since they name the
-- same folder.
newtype PathEntry = PathEntry Text
  deriving (Show)

instance Eq PathEntry where
  left == right = folderNamed left == folderNamed right

instance Ord PathEntry where
  compare = comparing folderNamed

folderNamed :: PathEntry -> AnyCase
folderNamed (PathEntry text) = AnyCase (T.dropWhileEnd (== '\\') text)

-- | An entry a plan adds, or why it is not one.  A folder that is not named
-- in full would be looked for in whatever folder a program runs in.
--
-- A Nix string drops a backslash that is written once, or makes a control
-- character of it and the letter after it, so both are refused with a word on
-- that.
pathEntry :: Text -> Either Text PathEntry
pathEntry text
  | T.any (`elem` [';', '"']) text = refused "holds a character that no entry can"
  | T.any isControl text = refused ("holds a control character; " <> twice)
  | T.all (== '\\') text = refused "names no folder"
  | namesDrive || "\\\\" `T.isPrefixOf` text || namesVariableFirst = Right (PathEntry text)
  | otherwise = refused ("is not a full path, such as C:\\Tools or %USERPROFILE%\\bin; " <> twice)
  where
    refused reason = Left ("the PATH entry '" <> text <> "' " <> reason)
    twice = "in a Nix string each backslash is written twice"
    isSeparator = (`elem` ['\\', '/'])
    namesDrive = case T.unpack (T.take 3 text) of
      [letter, ':', separator] -> (isAsciiUpper letter || isAsciiLower letter) && isSeparator separator
      _ -> False
    -- What follows a variable's name is a folder in it, or a second variable
    -- that goes on, as in %HOMEDRIVE%%HOMEPATH%.
    namesVariableFirst = case T.splitOn (T.singleton variableMark) text of
      "" : name : rest : _ -> not (T.null name) && T.all isSeparator (T.take 1 rest)
      _ -> False

-- | The entry that 'entryText' wrote, whatever is refused of a new one.
recordedEntry :: Text -> PathEntry
recordedEntry = PathEntry

-- | An entry as it is written in a @PATH@.
entryText :: PathEntry -> Text
entryText (PathEntry text) = text

-- | Whether an entry names a variable, which Windows puts in only where the
-- @PATH@ is of the type that says so.
namesVariable :: PathEntry -> Bool
namesVariable (PathEntry text) = T.any (== variableMark) text

-- ---------------------------------------------------------------------------
-- Variables in entries
-- ---------------------------------------------------------------------------

-- | The variables whose values are known, by their names.
type Variables = Map AnyCase Text

-- | What stands before and after the name of a variable in an entry.
variableMark :: Char
variableMark = '%'

-- | An entry with the value of each variable it names put in, as Windows puts
-- them in.  One that is not known stays named.
withVariables :: Variables -> PathEntry -> PathEntry
withVariables variables (PathEntry entry) = PathEntry (putIn entry)
  where
    putIn text = case T.break (== variableMark) text of
      (before, marked)
        | T.null end -> text
        | Just value <- Map.lookup (AnyCase name) variables -> before <> value <> putIn (T.drop 1 end)
        | otherwise -> before <> T.singleton variableMark <> name <> putIn end
        where
          (name, end) = T.break (== variableMark) (T.drop 1 marked)

-- | Whether two entries are the same folder once their variables are put in.
-- Other programs write a @PATH@ back that way, and an entry that a plan names
-- by a variable is then still the plan's.
sameFolder :: Variables -> PathEntry -> PathEntry -> Bool
sameFolder variables left right = withVariables variables left == withVariables variables right

-- ---------------------------------------------------------------------------
-- Changing a PATH
-- ---------------------------------------------------------------------------

-- | What stands between the entries of a @PATH@.
separatorText :: Text
separatorText = ";"

entriesOf :: Text -> [Text]
entriesOf = T.splitOn separatorText

-- | Whether an entry is in a @PATH@.
hasEntry :: Variables -> PathEntry -> Text -> Bool
hasEntry variables entry = any (sameFolder variables entry . PathEntry) . entriesOf

-- | Add an entry after every other, so that no command that is found today
-- becomes another one.  It goes before the empty entries at the end, which
-- 'removeEntry' then leaves as they were.
addEntry :: PathEntry -> Text -> Text
addEntry (PathEntry added) path = T.intercalate separatorText (reverse (blank <> (added : named)))
  where
    (blank, named) = span T.null (reverse (entriesOf path))

-- | Take the last entry that is this one out of a @PATH@: it undoes
-- 'addEntry'.
removeEntry :: Variables -> PathEntry -> Text -> Text
removeEntry variables entry path = case break (sameFolder variables entry . PathEntry) (reverse (entriesOf path)) of
  (after, _ : before) -> T.intercalate separatorText (reverse (after <> before))
  (_, []) -> path

-- | The entries a change adds to a @PATH@ and those it takes out.
data PathEdit = PathEdit
  { editAdded :: ![PathEntry],
    editRemoved :: ![PathEntry]
  }
  deriving (Eq, Show)

-- | The change that takes back another.
inverseEdit :: PathEdit -> PathEdit
inverseEdit (PathEdit added removed) = PathEdit removed added

-- | Make a change to a @PATH@, or where there is none.  An entry that is
-- there is not added again, and of one that is there several times the last
-- is taken out.
applyEdit :: Variables -> PathEdit -> Maybe Text -> Maybe Text
applyEdit variables (PathEdit added removed) path = removing <$> foldl' adding path added
  where
    removing text = foldl' (flip (removeEntry variables)) text removed
    adding Nothing entry = Just (entryText entry)
    adding (Just text) entry
      | hasEntry variables entry text = Just text
      | otherwise = Just (addEntry entry text)
