-- | A look: a file of the package set's that builds a project as its recipe
-- would, and answers what the project's own build tool says that it needs.
-- What the looks of all build tools have in common is here.
module Nix.Init.Look
  ( lookExpression,
    Answer (..),
    readAnswer,
    unmet,
  )
where

import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Nix.Init.Library (LibraryNames, readLibraryNames)
import Nix.Init.Recipe (Attribute, attribute, callLines, enumerated, letLines, nixString)
import Nix.Json (Json (..))

-- | The expression of the look that this file of the package set's takes at a
-- project of this kind, with these arguments.  A set without the file refuses.
lookExpression :: Text -> Text -> [Attribute] -> [Text]
lookExpression file kind arguments =
  toList . letLines [attribute "look" ("nova-pkgs + " <> nixString ("/init/" <> file))] $
    toList (callLines "if builtins.pathExists look then import look" arguments)
      <> ["else", "  { refusal = " <> nixString older <> "; }"]
  where
    older = "this commit of nova-pkgs is older than nova-nix init needs for a " <> kind <> " project; name a newer one with --nova-pkgs, or leave the flag out for the newest"

-- | What a look answers.
data Answer a
  = -- | That there is none, and why.
    Refusal !Text
  | -- | The names of the set's libraries, and what the look says of the project.
    Answer !LibraryNames !a

-- | The answer of a look, of which this reads what it says of the project.
readAnswer :: (Map Text Json -> Maybe a) -> Json -> Either Text (Answer a)
readAnswer readRest json = case json of
  JsonObject fields
    | Just (JsonString refusal) <- Map.lookup "refusal" fields -> Right (Refusal refusal)
    | Just names <- Map.lookup "names" fields,
      Just rest <- readRest fields ->
        (`Answer` rest) <$> readLibraryNames names
  _ -> Left "the package set answers in a form this nova-nix does not read, so it is for another version of nova-nix"

-- | What is said of what a project needs and the package set does not have.
unmet :: [Text] -> [Text]
unmet = enumerated "nova-pkgs does not have what the project needs"
