{-# LANGUAGE RankNTypes #-}

-- | What @nova-nix init@ knows of a build tool: which file of a project's
-- folder says that the tool builds it, what a recipe for it is made of,
-- and the pieces of Nix source a recipe is written with.  Everything here is
-- pure: "Nix.Init" reads the files, asks the servers and the package set, and
-- writes the recipe.
module Nix.Init.Recipe
  ( -- * Build tools
    Detector (..),
    RecipeSource (..),
    Draft (..),
    Folder (..),
    Above (..),
    Looks (..),
    Servers (..),
    FileHashes (..),
    fileAlgorithms,
    hashesOf,
    fetchedName,
    Recipe (..),

    -- * What a person sets
    Definition,
    definition,
    definitionName,
    definitionFlag,

    -- * Names
    storeName,

    -- * Text of a project
    asciiLower,
    pieces,
    headOr,

    -- * Messages
    enumerated,
    because,

    -- * Nix source
    nixString,
    Attribute (..),
    attribute,
    listAttribute,
    packageList,
    setLines,
    callLines,
    letLines,
    textLines,
    shellWord,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isSpace, toLower)
import Data.Containers.ListUtils (nubOrd)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Eval.DirEntry (NodeKind)
import Nix.Expr.Print (builderText, quotedBytes)
import Nix.Hash (bytesToHexText, rawHashWithAlgo, sha256Hex)
import Nix.Json (Json)
import Nix.Store.Path (validStorePathName)

-- ---------------------------------------------------------------------------
-- Build tools
-- ---------------------------------------------------------------------------

-- | One build tool: the file that says a project is built with it, and what
-- its recipe is made from.
data Detector = Detector
  { -- | What a person calls its projects, by the language or by the tool:
    -- a Rust project, a CMake project.
    detectorProject :: !Text,
    -- | The file whose presence in a folder makes it a project of the tool.
    detectorMarker :: !FilePath,
    -- | What its projects' recipes are made from.
    detectorRecipe :: !RecipeSource
  }

-- | What the recipes of a build tool are made from.
data RecipeSource
  = -- | The project's files, which say what a recipe needs, or that a look has
    -- to say more: the draft, or why no recipe that builds can be written,
    -- which says what is missing and what to do.
    FromFiles (forall m. (Monad m) => Folder m -> m (Either Text (Draft m)))
  | -- | Those files and looks at the project, in which its own build system
    -- says what it needs.
    FromLooks (forall m. (Monad m) => [Definition] -> Folder m -> Looks m -> m (Either Text Recipe))

-- | A recipe as the project's files give it.
data Draft m = Draft
  { -- | The recipe where no look is taken, with a note of what is not known then.
    draftRecipe :: !Recipe,
    -- | The recipe from looks at the project, where the files do not say all that
    -- it needs.
    draftLook :: !(Maybe (Looks m -> m (Either Text Recipe)))
  }

-- | A variable that a person sets for the build system: @NAME=VALUE@.
newtype Definition = Definition Text
  deriving (Eq, Show)

-- | The definition of this text, or why it is none.  The recipe has it as a
-- word of @cmakeFlags@, which the shell splits at spaces and reads as
-- patterns of file names.
definition :: Text -> Either Text Definition
definition text
  | T.null name || T.null value = Left ("-D takes NAME=VALUE, and not " <> text)
  | T.any (\c -> isSpace c || c `elem` ['*', '?', '[']) text = Left ("-D" <> text <> " has a space, *, ? or [, which cmakeFlags in a recipe cannot hold")
  | otherwise = Right (Definition text)
  where
    (name, value) = T.breakOn "=" text

-- | The name in a definition.
definitionName :: Definition -> Text
definitionName (Definition text) = T.takeWhile (/= '=') text

-- | A definition as the build system is given it.
definitionFlag :: Definition -> Text
definitionFlag (Definition text) = "-D" <> text

-- | A project's folder as a detector reads it, each path relative to it
-- with @/@ between its parts, and empty for the folder itself.
data Folder m = Folder
  { -- | The folder's own name.
    folderName :: !Text,
    -- | The contents of a file, if there is one.
    folderFile :: FilePath -> m (Maybe ByteString),
    -- | The entries of a directory, none if there is no such directory.
    folderEntries :: FilePath -> m [FilePath],
    -- | What is at a path, if anything is.  A link is not followed.
    folderKind :: FilePath -> m (Maybe NodeKind),
    -- | The files of a name in the folders that hold this one, the nearest
    -- first.
    folderAbove :: FilePath -> m [Above]
  }

-- | What a detector has besides the project's folder.
data Looks m = Looks
  { looksServers :: !(Servers m),
    -- | The value of a Nix expression of these lines, for which the builds
    -- run that it takes.  In it @nova-pkgs@ is the folder of the package set,
    -- @pkgs@ the set and @project@ the project's folder.
    looksEvaluate :: [Text] -> m (Either Text Json)
  }

-- | What servers hold.
data Servers m = Servers
  { -- | What a server has at a URL, or a refusal that says what it answers.
    serversFetch :: Text -> m (Either Text ByteString),
    -- | The hashes of the file that a server has at a URL, which may be too
    -- large to hold, or such a refusal.
    serversHashes :: Text -> m (Either Text FileHashes)
  }

-- | The hashes of a file, in lower-case hex.
data FileHashes = FileHashes
  { fileSha256 :: !Text,
    -- | Its hash by one of the 'fileAlgorithms'.
    fileHash :: Text -> Maybe Text
  }

-- | The algorithms by which a file can be checked, by the names that they have
-- in the Nix language.
fileAlgorithms :: [Text]
fileAlgorithms = ["md5", "sha1", "sha256", "sha512"]

-- | The hashes of a file with these contents.
hashesOf :: ByteString -> FileHashes
hashesOf contents = FileHashes (sha256Hex contents) (\algorithm -> bytesToHexText <$> rawHashWithAlgo algorithm contents)

-- | The name in the store of a file that a project downloads.  The recipe
-- fetches it under the name that init has, so the store has it already.
fetchedName :: Text
fetchedName = "download"

-- | A file in a folder that holds the project's folder.
data Above = Above
  { -- | The folder that holds the file.
    abovePath :: !Text,
    -- | The names that lead from there to the project's folder.
    aboveBelow :: ![Text],
    -- | The file's contents.
    aboveContents :: !ByteString
  }
  deriving (Eq, Show)

-- | What a project's @default.nix@ builds, given the package set.
data Recipe = Recipe
  { -- | What was found, as a message says it.
    recipeFound :: !Text,
    -- | What the user is to know of the recipe, a message each.
    recipeNotes :: ![Text],
    -- | Whether what it builds has a program to run.
    recipeHasProgram :: !Bool,
    -- | The lines of the Nix expression that builds it, in which @pkgs@ is
    -- the package set.
    recipeExpression :: ![Text]
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Names
-- ---------------------------------------------------------------------------

-- | The longest name or version a recipe holds.  A recipe joins two such
-- parts, or one and a suffix, into a store path name, which has a limit of
-- its own.
maxRecipeNameLength :: Int
maxRecipeNameLength = 100

-- | A text as part of a store path name: the characters that no such name
-- holds are a @-@ between those that one does, leading dots go, since a name
-- may not be @.@ or @..@, and the fallback stands for a text that leaves
-- nothing.
storeName :: Text -> Text -> Text
storeName fallback text
  | T.null kept = fallback
  | otherwise = kept
  where
    kept = T.take maxRecipeNameLength (T.dropWhile (== '.') (T.intercalate "-" (pieces (not . isAllowed) text)))
    -- After a letter, so that a dot is judged as one inside a name.  Windows
    -- has no question mark in the name of a file.
    isAllowed c = validStorePathName (T.pack ['a', c]) && c /= '?'

-- ---------------------------------------------------------------------------
-- Text of a project
-- ---------------------------------------------------------------------------

-- | A text with its ASCII letters in lower case, and any other character as
-- it is, which is how CMake compares the names that it takes in any case.
asciiLower :: Text -> Text
asciiLower = T.map (\c -> if isAsciiUpper c then toLower c else c)

-- | The pieces between these separators, without the empty ones.
pieces :: (Char -> Bool) -> Text -> [Text]
pieces isSeparator = filter (not . T.null) . T.split isSeparator

-- | The first of a list, or this where it is empty.
headOr :: a -> [a] -> a
headOr = foldr const

-- ---------------------------------------------------------------------------
-- Messages
-- ---------------------------------------------------------------------------

-- | A message of a text and these items, each once, if there are any.
enumerated :: Text -> [Text] -> [Text]
enumerated text items = [text <> ": " <> T.intercalate ", " (nubOrd items) | not (null items)]

-- | An item of a message with the reason for it, or with its place.
because :: Text -> Text -> Text
because what reason = what <> " (" <> reason <> ")"

-- ---------------------------------------------------------------------------
-- Nix source
-- ---------------------------------------------------------------------------

-- | A Nix string literal that evaluates to the text, which holds no NUL, as
-- no Nix string does.  It is the literal that Nix prints for that string,
-- all on one line, so it can stand in a comment too.
nixString :: Text -> Text
nixString text = builderText (quotedBytes (BS.length bytes) bytes)
  where
    bytes = TE.encodeUtf8 text

-- | An attribute of a set.
data Attribute = Attribute
  { -- | The lines of the comment above it.
    attributeComment :: ![Text],
    -- | The comment behind it.
    attributeRemark :: !(Maybe Text),
    -- | Its name, as Nix source.
    attributeName :: !Text,
    -- | The lines of its value, as Nix source, of which the first is empty
    -- where the value starts below the name.
    attributeValue :: !(NonEmpty Text)
  }
  deriving (Eq, Show)

-- | An attribute with a value of one line and no comment.
attribute :: Text -> Text -> Attribute
attribute name value = Attribute [] Nothing name (value :| [])

-- | An attribute with a list of these, which are Nix source.
listAttribute :: Text -> [Text] -> Attribute
listAttribute name items = attribute name (T.unwords (["["] <> items <> ["]"]))

-- | An attribute with a list of packages of the set, by their names in it.
packageList :: Text -> [Text] -> Attribute
packageList name = listAttribute name . map ("pkgs." <>)

-- | The lines of a set.
setLines :: [Attribute] -> NonEmpty Text
setLines attributes = "{" :| (bindingLines attributes <> ["}"])

-- | The lines of a function applied to a set.
callLines :: Text -> [Attribute] -> NonEmpty Text
callLines function attributes = case setLines attributes of
  open :| rest -> (function <> " " <> open) :| rest

-- | The lines of an expression that these are bound in.
letLines :: [Attribute] -> [Text] -> NonEmpty Text
letLines bindings body = "let" :| bindingLines bindings <> ("in" : body)

-- | The lines of a text of these lines, which are Nix source in it: @${@ is
-- the value of an expression there, and two single quotes are its end.
textLines :: [Text] -> NonEmpty Text
textLines contents = "''" :| (map ("  " <>) contents <> ["''"])

-- | A path in the project's folder as a word of a shell command, in a line of
-- 'textLines'.
shellWord :: Text -> Text
shellWord path = case T.uncons path of
  Just (c, rest) | isPlain c && T.all (\other -> isPlain other || other `elem` ['/', '+', '-']) rest -> path
  _ -> escaped ("'./" <> T.replace "'" "'\\''" path <> "'")
  where
    isPlain c = isAsciiUpper c || isAsciiLower c || isDigit c || c == '.' || c == '_'
    -- Nix takes the spaces after an escaped newline for the line's indentation
    -- and drops them, but not the value of an expression.
    escaped = T.replace "\r" "''\\r" . T.replace "\n" "''\\n" . T.replace "\n " "''\\n${\" \"}" . T.replace "${" "''${" . T.replace "''" "'''"

-- | The lines of these attributes between the braces of a set, or between
-- @let@ and @in@.
bindingLines :: [Attribute] -> [Text]
bindingLines = concatMap (map indented . binding)
  where
    binding (Attribute comment remark name (value :| more)) = map ("# " <>) comment <> ended (";" <> maybe "" (" # " <>) remark) (T.stripEnd (name <> " = " <> value)) more
    ended end line rest = case rest of
      [] -> [line <> end]
      next : more -> line : ended end next more
    indented line
      | T.null line = line
      | otherwise = "  " <> line
