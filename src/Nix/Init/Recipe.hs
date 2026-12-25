{-# LANGUAGE RankNTypes #-}

-- | What @nova-nix init@ knows of a build tool: which file of a project's
-- folder says that the tool builds it, what a recipe for it is made of,
-- and the pieces of Nix source a recipe is written with.  Everything here is
-- pure: "Nix.Init" reads the files and writes the recipe.
module Nix.Init.Recipe
  ( -- * Build tools
    Detector (..),
    RecipeSource (..),
    Folder (..),
    Above (..),
    Recipe (..),

    -- * Names and Nix source
    storeName,
    nixString,
  )
where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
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
  = -- | The project's files, which say all that a recipe needs: the recipe,
    -- or why none that builds can be written, which says what is missing and
    -- what to do.
    FromFiles (forall m. (Monad m) => Folder m -> m (Either Text Recipe))
  | -- | A file of the package set, by its path in it: a function that has the
    -- project's own build system say what it needs, in a build.
    FromPackageSet !Text

-- | A project's folder as a detector reads it, each path relative to it
-- with @/@ between its parts, and empty for the folder itself.
data Folder m = Folder
  { -- | The folder's own name.
    folderName :: !Text,
    -- | The contents of a file, if there is one.
    folderFile :: FilePath -> m (Maybe ByteString),
    -- | The entries of a directory, none if there is no such directory.
    folderEntries :: FilePath -> m [FilePath],
    -- | The files of a name in the folders that hold this one, the nearest
    -- first.
    folderAbove :: FilePath -> m [Above]
  }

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
    -- | The lines of the Nix expression that builds it, in which @pkgs@ is
    -- the package set.
    recipeExpression :: ![Text]
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Names and Nix source
-- ---------------------------------------------------------------------------

-- | The longest name or version a recipe holds.  A recipe joins two such
-- parts, or one and a suffix, into a store path name, which has a limit of
-- its own.
maxRecipeNameLength :: Int
maxRecipeNameLength = 100

-- | A text as part of a store path name: each character no store path name
-- holds becomes @-@, leading dots go, since a name may not be @.@ or @..@,
-- and the fallback stands for a text that leaves nothing.
storeName :: Text -> Text -> Text
storeName fallback text
  | T.null kept = fallback
  | otherwise = kept
  where
    kept = T.take maxRecipeNameLength (T.dropWhile (== '.') (T.map allowed text))
    -- After a letter, so that a dot is judged as one inside a name.
    allowed c
      | validStorePathName (T.pack ['a', c]) = c
      | otherwise = '-'

-- | A Nix string literal that evaluates to the text, which holds no NUL, as
-- no Nix string does.  Every @$@ is escaped, so none opens an
-- interpolation, and so is a carriage return, which Nix reads as a newline
-- when a literal holds it unescaped.
nixString :: Text -> Text
nixString text = "\"" <> T.concatMap escaped text <> "\""
  where
    escaped c = case c of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '$' -> "\\$"
      '\r' -> "\\r"
      _ -> T.singleton c
