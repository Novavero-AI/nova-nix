-- | What @flake clone@ makes of a reference: a clone of the repository it
-- names, or a copy of the tree.
module Nix.Flake.Clone
  ( CloneSource (..),
    cloneSource,
    cloneArguments,
    checkCopied,
  )
where

import Control.Monad (when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (for_, traverse_)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.ErrorText (escapedControls)
import Nix.Fetch.Attrs (maybeStrAttr, strAttr)
import Nix.Fetch.Forge (Forge (..), ForgeRepository (..), forgeRepository)
import Nix.Fetch.Input (Input (..), InputContext (..), Scheme (..), TreeRequirement (..), inputFromUrl, inputRev, inputToUrlString)
import Nix.Fetch.Url (Checked, Leniency (..), bytesToTextLossy, parseUrl, refuse)
import Nix.Flake.Template (namesApart)
import Nix.Store (CaseSensitivity)
import NovaCache.NAR (NarEntry (..))

-- | Where the files of a clone come from.
data CloneSource
  = -- | Git clones a repository, by its URL, and checks out a branch or a tag
    -- where one is named.
    ClonedRepository !Text !(Maybe Text)
  | -- | The input is fetched, and its tree is copied.
    CopiedTree
  deriving (Eq, Show)

-- | What an input is cloned from.  A forge's repository is cloned over HTTPS.
-- One at a revision is refused, as Git checks out no revision as it clones.
cloneSource :: InputContext -> Input -> Checked CloneSource
cloneSource ctx input = case forgeRepository input of
  Just repository -> do
    cloned <- parseUrl Strict ("git+https://" <> frHost repository <> "/" <> frOwner repository <> "/" <> frName repository <> suffixOf (frForge repository)) >>= inputFromUrl ctx RequireTree
    let asked = cloned {inputAttrs = Map.union (Map.restrictKeys (inputAttrs input) (Set.fromList ["ref", "rev"])) (inputAttrs cloned)}
    ref <- maybeStrAttr "ref" (inputAttrs asked)
    rev <- inputRev (icFeatures ctx) (inputAttrs asked)
    when (isJust rev && null ref) $ do
      url <- inputToUrlString ctx [] asked
      refuse ("Git input '" <> bytesToTextLossy url <> "' has a commit hash but no branch/tag name")
    repositoryOf asked
  Nothing
    | inputScheme input == Just SchemeGit -> repositoryOf input
    | otherwise -> pure CopiedTree
  where
    suffixOf forge = case forge of
      GitHub -> ".git"
      GitLab -> ".git"
      SourceHut -> ""
    repositoryOf git = do
      rev <- inputRev (icFeatures ctx) (inputAttrs git)
      for_ rev (const (refuse "cloning a specific revision is not implemented"))
      ClonedRepository <$> (strAttr "url" (inputAttrs git) >>= text "URL") <*> (maybeStrAttr "ref" (inputAttrs git) >>= traverse (text "branch or tag"))
    text :: Text -> ByteString -> Checked Text
    text what = either (const (refuse ("the " <> what <> " of the repository is not valid UTF-8"))) pure . TE.decodeUtf8'

-- | The arguments Git clones with, given the repository as Git is handed it,
-- the branch and the directory to make.  Neither of the last two is read as an
-- option, whatever it starts with.
cloneArguments :: Text -> Maybe Text -> Text -> [Text]
cloneArguments repository branch directory = ["clone"] ++ foldMap (\name -> ["--branch", name]) branch ++ ["--", repository, directory]

-- | Refuse to copy a tree in which two names of a directory would be one file,
-- on a file system that tells names apart so.  The store keeps both of them,
-- one under another name, which is no copy of the tree.
checkCopied :: CaseSensitivity -> NarEntry -> Either Text ()
checkCopied sensitivity = first escapedControls . below []
  where
    below above entry = case entry of
      NarDirectory entries -> do
        namesApart "tree" sensitivity above (map fst entries)
        traverse_ (\(name, node) -> below (name : above) node) entries
      NarRegular _ _ -> Right ()
      NarSymlink _ -> Right ()
