{-# LANGUAGE LambdaCase #-}

-- | Opening a flake: fetching the tree a reference names, and reading the
-- flake that is in it.
--
-- A flake is read from its own tree and nowhere else: its files are found by
-- 'Nix.Eval.TreeFile.treeFile', whatever its links, its directory and the relative
-- paths of its inputs say.  What its @flake.nix@ computes to be read can
-- read that tree, what it fetches by a hash or a revision, and what it copies
-- to the store itself, and builds nothing ('Nix.Eval.Types.readingTree').
module Nix.Flake.Open
  ( -- * Where a flake is
    FlakeLocation (..),
    TreeOrigin (..),
    lockedReference,
    flakePlace,

    -- * Opening one
    OpenFlake (..),
    throughRegistries,
    fetchFlake,
    fetchSource,
    flakeInStore,
    flakeBeside,
    pathBeside,
    openFlake,
    flakeLock,
    flakeSettings,
  )
where

import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.Char (isAlphaNum)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.ErrorText (escapedControls)
import Nix.Eval (GitRemote (..), MonadEval (..), PathExistence (..), decodedText, fetchInput, gitRemote, holdUsedTree, inputStep, toStorePath, workTreeIsDirty)
import Nix.Eval.Policy (hostPathRules)
import Nix.Eval.RealiseContext (PendingOrigin (..))
import Nix.Eval.TreeFile (TreeImport (..), foundFile, pathOfTree, treeFile, treeImport)
import Nix.Eval.TreePath (SourceTree (..), TreeLinks (..), TreePath, belowDirectory, shownTreePath, treeDirectory, treePathFrom, treePathNames, treePathOf, treePathText, treePathValue)
import Nix.Eval.Types (bytesToTextLossy, throwOutside, warnMessage)
import Nix.Fetch.Attrs (AttrValue (..), Attrs)
import Nix.Fetch.Input (FetchedInput (..), Input (..), Scheme (..), finalInput, inputToUrlString, lockedInput)
import Nix.Fetch.WorkTree (WorkTreeNode (..))
import Nix.Flake.Call (FlakePlace (..), FlakeTree (..))
import Nix.Flake.Directory (flakeFileName)
import Nix.Flake.File (ConfigSetting (..), FlakeFile (..), FlakeSetting (..), FlakeSource (..), readFlakeFile)
import Nix.Flake.Lock (LockFile, emptyLockFile, lockFileName, readLockFile)
import Nix.Flake.Ref (FlakeRef (..), flakeRefToString)
import Nix.Flake.Registry (RegistryUse)
import Nix.Store.Path (StorePath, defaultStoreDir, storePathToText)

-- ---------------------------------------------------------------------------
-- Where a flake is
-- ---------------------------------------------------------------------------

-- | Where a flake is, or an input that is none.
data FlakeLocation = FlakeLocation
  { flSource :: !FlakeSource,
    flOrigin :: !TreeOrigin,
    -- | The Git repository whose checked out files the tree is, as Git tracks
    -- them, if it is one's.
    flWorkTree :: !(Maybe Text)
  }

-- | How the tree a flake is in came to the store.
data TreeOrigin
  = -- | It was fetched for the reference.
    FetchedFor !FlakeRef !FetchedInput
  | -- | It was there, and the flake was given by its path.
    FoundInStore !StorePath

-- | The reference that names the very tree that was fetched, unless the
-- flake was given by its path.
lockedReference :: FlakeLocation -> Maybe FlakeRef
lockedReference location = case flOrigin location of
  FetchedFor ref fetched -> Just ref {flakeInput = lockedInput fetched}
  FoundInStore _ -> Nothing

-- | What calling a flake takes of where it is.
flakePlace :: FlakeLocation -> FlakePlace
flakePlace location = FlakePlace tree (fsDirectory (flSource location))
  where
    tree = case flOrigin location of
      FetchedFor _ fetched -> FetchedTree fetched
      FoundInStore path -> StoreTree path

-- ---------------------------------------------------------------------------
-- Opening one
-- ---------------------------------------------------------------------------

-- | A flake whose @flake.nix@ has been read.
data OpenFlake = OpenFlake
  { ofLocation :: !FlakeLocation,
    ofFile :: !FlakeFile
  }

-- | A reference to a tree: what the registries that may be used say of a
-- flake ID, and any other reference itself.
throughRegistries :: (MonadEval m) => RegistryUse -> FlakeRef -> m FlakeRef
throughRegistries use ref
  | inputScheme (flakeInput ref) == Just SchemeIndirect = registryFlake use ref
  | otherwise = pure ref

-- | The flake a direct reference names.  A flake may ask for more of its
-- tree than the reference does, its submodules for one, and the tree is then
-- fetched again with that, and the flake read from it.  The tree that is used
-- is the one that is held to the NAR hash the reference gives.
--
-- The tree of a revision is fetched again at that revision.  Any other is
-- fetched as it was asked for, and known by what that fetch finds: with its
-- submodules a work tree is fetched as its last commit, of which nothing holds
-- that was found of the files.  The changes in the files are then left out,
-- which is warned of.
fetchFlake :: (MonadEval m) => FlakeRef -> m OpenFlake
fetchFlake ref = do
  -- A fetch with submodules does not look at the files.
  changed <- if withSubmodules input then workTree input >>= maybe (pure False) workTreeIsDirty else pure False
  when changed warnLeftOut
  fetched <- inputTree input
  flake <- locatedIn ref fetched >>= openFlake
  asked <- either throwOutside pure (notAsked (fetchedInput fetched) (ffSelfAttrs (ofFile flake)))
  if Map.null asked
    then flake <$ holdUsedTree input fetched
    else do
      let again = asking asked (fetchedInput fetched)
      -- Files with a change are of no revision.
      when (inputScheme input == Just SchemeGit && not (hasRevision (fetchedInput fetched)) && withSubmodules again) warnLeftOut
      inputTree again >>= holdUsedTree input >>= locatedIn ref >>= openFlake
  where
    input = flakeInput ref
    warnLeftOut = do
      named <- shownReference ref
      warnMessage ("flake '" <> named <> "' is taken with its submodules, and so from the last commit of its repository, without the changes that are not committed")
    asking asked found
      | hasRevision found = finalInput found {inputAttrs = Map.union asked (Map.delete "narHash" (inputAttrs found))}
      | otherwise = input {inputAttrs = Map.union asked (inputAttrs input)}
    hasRevision = Map.member "rev" . inputAttrs

-- | Whether an input's tree is to have its submodules.
withSubmodules :: Input -> Bool
withSubmodules input = Map.lookup "submodules" (inputAttrs input) == Just (AttrBool True)

-- | What a flake asks of the fetch of its tree that the input it was
-- fetched for did not ask.
notAsked :: Input -> Attrs -> Either Text Attrs
notAsked input asked = case Map.lookupMin (Map.withoutKeys asked allowed) of
  Just (name, _) -> Left ("flake 'self' attribute '" <> escapedControls name <> "' is not supported")
  Nothing -> Right (Map.differenceWith (\wanted given -> if wanted == given then Nothing else Just wanted) asked (inputAttrs input))
  where
    allowed = Set.fromList ["submodules", "lfs"]

-- | What a direct reference names, its tree fetched and nothing in it read.
fetchSource :: (MonadEval m) => FlakeRef -> m FlakeLocation
fetchSource ref = fetchInput (flakeInput ref) >>= locatedIn ref

-- | Where what a reference names is in the tree that was fetched for it.
-- Messages call the tree of a path input by its store path, one that is the
-- files of a repository on this machine by the repository's, where a file
-- that is wrong can be put right, and any other by its input.
locatedIn :: (MonadEval m) => FlakeRef -> FetchedInput -> m FlakeLocation
locatedIn ref fetched = do
  named <- shownReference ref
  repository <- if withSubmodules (fetchedInput fetched) then pure Nothing else workTree (flakeInput ref)
  url <- inputStep (\ctx -> inputToUrlString ctx [] (fetchedInput fetched))
  let shown
        | inputScheme (flakeInput ref) == Just SchemePath = fetchedPath fetched
        | otherwise = fromMaybe ("\x00AB" <> bytesToTextLossy url <> "\x00BB") repository
      tree = SourceTree (fetchedPath fetched) shown
  directory <- subdirectory tree ref
  pure (FlakeLocation (FlakeSource named tree directory) (FetchedFor ref fetched) repository)

-- | The Git repository on this machine whose checked out files an input
-- names, since it asks for no branch or commit.  With its submodules the tree
-- that is fetched is that of the last commit all the same.
workTree :: (MonadEval m) => Input -> m (Maybe Text)
workTree input = case (inputScheme input, Map.lookup "url" (inputAttrs input)) of
  (Just SchemeGit, Just (AttrString url)) | not (any (`Map.member` inputAttrs input) ["ref", "rev"]) -> do
    remote <- decodedText "the URL of a Git repository" url >>= gitRemote hostPathRules
    case remote of
      LocalRepository path -> (\bare -> if bare then Nothing else Just path) <$> isBareGitRepository path
      RemoteRepository _ -> pure Nothing
  _ -> pure Nothing

-- | The directory of a tree that a reference names.
subdirectory :: (MonadEval m) => SourceTree -> FlakeRef -> m TreePath
subdirectory tree ref = decodedText "the directory of a flake" (flakeSubdir ref) >>= pathOfTree tree (treeDirectory hostPathRules)

shownReference :: (MonadEval m) => FlakeRef -> m Text
shownReference ref = bytesToTextLossy <$> inputStep (`flakeRefToString` ref)

-- | The flake at a path in the store, or in a directory of the tree there
-- below that path, which messages call by the reference given.
flakeInStore :: (MonadEval m) => Text -> Text -> Text -> m OpenFlake
flakeInStore named path subdir = do
  store <- maybe (throwOutside ("path '" <> path <> "' is not in the Nix store")) (either throwOutside pure) (toStorePath path)
  let root = storePathToText defaultStoreDir store
      tree = SourceTree root root
  above <- pathOfTree tree (treePathOf hostPathRules tree) path
  below <- pathOfTree tree (treeDirectory hostPathRules) subdir
  openFlake (FlakeLocation (FlakeSource named tree (belowDirectory above below)) (FoundInStore store) Nothing)

-- | The flake that a relative path leads to from the one at a location, in
-- the tree of that one, given the path and the reference it is the path of.
flakeBeside :: (MonadEval m) => FlakeLocation -> ByteString -> FlakeRef -> m OpenFlake
flakeBeside from path ref = do
  named <- shownReference ref
  above <- pathBeside from path
  below <- subdirectory tree ref
  openFlake from {flSource = FlakeSource named tree (belowDirectory above below), flWorkTree = Nothing}
  where
    tree = asInStore (flSource from)

-- | Where a relative path leads to from the flake at a location, in its tree.
pathBeside :: (MonadEval m) => FlakeLocation -> ByteString -> m TreePath
pathBeside from path = decodedText "the path of a flake's input" path >>= pathOfTree (asInStore source) (treePathFrom hostPathRules (fsDirectory source))
  where
    source = flSource from

-- | The flake at a location, its @flake.nix@ read.
openFlake :: (MonadEval m) => FlakeLocation -> m OpenFlake
openFlake location = do
  file <- flakeFile source (TE.decodeUtf8Lenient flakeFileName) >>= treeImport tree
  exists <- doesPathExist ExistsAsEntry (treePathValue tree (tiFile file))
  unless exists $ maybe (pure ("path '" <> shownTreePath tree (tiFile file) <> "' does not exist")) (untrackedFile (tiFile file)) (flWorkTree location) >>= throwOutside
  addErrorTrace ("while reading the flake.nix of '" <> fsReference source <> "'") . readingTree (stRoot tree) $
    OpenFlake location <$> (importWrittenSet (shownTreePath tree (tiNamed file)) (foundFile tree file) >>= readFlakeFile source)
  where
    source = flSource location
    tree = fsTree source

-- | Settings a flake asks for as they are used, for whoever uses them: a
-- path is copied to the store, from the flake's tree alone, and is the path of
-- the copy.  A path that is a link is what the link leads to in the tree.
flakeSettings :: (MonadEval m) => OpenFlake -> Map Text FlakeSetting -> m (Map Text ConfigSetting)
flakeSettings flake = traverse $ \case
  SettingValue setting -> pure setting
  SettingPath path -> do
    found <- pathOfTree tree (treePathOf hostPathRules tree) path >>= treeFile FollowLinks tree
    ConfigString . TE.encodeUtf8 <$> copyPathToStore Fetched (treePathValue tree found) "source" Set.empty Nothing
  where
    tree = fsTree (flSource (ofLocation flake))

-- | What is wrong with a file that is not in the tree of a repository's
-- checked out files: Git may not track it, or there is none.  The repository
-- is looked at as its fetch does, whatever paths evaluation may read, since a
-- command reads a flake in pure evaluation.
untrackedFile :: (MonadEval m) => TreePath -> Text -> m Text
untrackedFile file repository = do
  exists <- (/= NodeNone) <$> workTreeNode repository (map TE.encodeUtf8 (treePathNames file))
  pure $
    if exists
      then "Path '" <> escapedControls name <> "' in the repository " <> quoted repository <> " is not tracked by Git." <> command
      else "Path '" <> escapedControls name <> "' does not exist in Git repository " <> quoted repository <> "."
  where
    name = treePathText file
    quoted text = "\"" <> escapedControls text <> "\""
    -- The names are a stranger's, so a command is only shown where a shell
    -- reads it as it is written.
    command
      | T.all plain (repository <> name) && not ("-" `T.isPrefixOf` name) = "\n\nTo make it visible to Nix, run:\n\ngit -C " <> quoted repository <> " add -N " <> quoted name
      | otherwise = ""
    plain c = isAlphaNum c || c `elem` (" /.-_:+@~," :: String)

-- | The lock file of the flake at a location, or that of a flake with no
-- inputs where it has none.  Messages name it by its path in the store,
-- wherever its tree is from.  A link in its place, or on the way to it, is
-- refused, as upstream refuses one.
flakeLock :: (MonadEval m) => FlakeLocation -> m LockFile
flakeLock location = do
  path <- treePathValue tree <$> (flakeFile source lockFileName >>= treeFile StopAtLinks tree)
  exists <- doesPathExist ExistsAsEntry path
  if exists
    then readFileBytes path >>= \bytes -> inputStep (\ctx -> readLockFile ctx path bytes)
    else pure emptyLockFile
  where
    source = flSource location
    tree = asInStore source

-- | The path in its tree of a file in a flake's directory.
flakeFile :: (MonadEval m) => FlakeSource -> Text -> m TreePath
flakeFile source = pathOfTree (fsTree source) (treePathFrom hostPathRules (fsDirectory source))

-- | A flake's tree, called by its path in the store.
asInStore :: FlakeSource -> SourceTree
asInStore source = (fsTree source) {stShown = stRoot (fsTree source)}
