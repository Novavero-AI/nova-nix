-- | What the commands that put a flake's trees in the store say of them:
-- @flake prefetch@ of one tree, @flake prefetch-inputs@ of every tree a
-- flake's lock file names, and @flake archive@ of those with the flake's own.
module Nix.Flake.Archive
  ( -- * One tree
    prefetchLine,
    prefetchJson,

    -- * A flake and its inputs
    inputsWithTrees,
    fetchingLine,
    lockedStorePath,
    archiveJson,
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.ErrorText (escapedControls)
import Nix.Fetch.Input (FetchedInput (..), Input (..), InputContext (..), Scheme (..), inputName, inputNarHash, inputRelativePath, inputToUrlString, lockedInput, narHashText)
import Nix.Fetch.Url (Checked, bytesToTextLossy, refuse)
import Nix.Flake.Lock (InputName, LockFile, LockedNode (..), NodeInput (..), NodeKey, lockInputs, lockNodes, nodeKeyText)
import Nix.Flake.Metadata (countedRevisions)
import Nix.Flake.Ref (FlakeRef (..), flakeRefJson, flakeRefToString)
import Nix.Hash (FileIngestionMethod (..), makeFixedOutputPath)
import Nix.Json (Json (..))
import Nix.Store.Path (StorePath, badStorePathText)

-- ---------------------------------------------------------------------------
-- One tree
-- ---------------------------------------------------------------------------

-- | The line @flake prefetch@ prints of a tree, given the reference it was
-- fetched for.
prefetchLine :: InputContext -> FlakeRef -> FetchedInput -> Checked Text
prefetchLine ctx ref fetched = do
  url <- bytesToTextLossy <$> flakeRefToString ctx (foundRef ref fetched)
  pure ("Downloaded '" <> url <> "' to '" <> fetchedPath fetched <> "' (hash '" <> treeHash fetched <> "').")

-- | What @flake prefetch --json@ prints of a tree, given the reference it was
-- fetched for.  That is what the registries made of the one the user gave,
-- though upstream calls it the original.
prefetchJson :: FlakeRef -> FetchedInput -> Checked Json
prefetchJson ref fetched = do
  _ <- countedRevisions fetched
  original <- written ref
  locked <- written (foundRef ref fetched)
  pure . JsonObject $
    Map.fromList
      [ ("hash", JsonString (treeHash fetched)),
        ("locked", locked),
        ("original", original),
        ("storePath", JsonString (fetchedPath fetched))
      ]
  where
    written = either refuse pure . flakeRefJson

-- | The reference with what the fetch found out.  The NAR hash is among that
-- only for a scheme that hashes the tree as it fetches it.
foundRef :: FlakeRef -> FetchedInput -> FlakeRef
foundRef ref fetched = ref {flakeInput = found}
  where
    found
      | inputScheme (fetchedInput fetched) `elem` [Just SchemeTarball, Just SchemeFile] = lockedInput fetched
      | otherwise = fetchedInput fetched

-- | The NAR hash of a tree, in SRI.
treeHash :: FetchedInput -> Text
treeHash = TE.decodeUtf8Lenient . narHashText . fetchedNarHash

-- ---------------------------------------------------------------------------
-- A flake and its inputs
-- ---------------------------------------------------------------------------

-- | The nodes of a lock file that have a tree of their own.  One whose path is
-- relative is in the tree of the flake that has it as an input, but its own
-- inputs are here.
inputsWithTrees :: InputContext -> LockFile -> Map NodeKey (LockedNode NodeKey)
inputsWithTrees ctx = Map.filter (isNothing . inputRelativePath ctx . flakeInput . nodeLocked) . lockNodes

-- | The line @flake prefetch-inputs@ prints of an input before it fetches it,
-- given the input's locked reference.
fetchingLine :: InputContext -> FlakeRef -> Checked Text
fetchingLine ctx ref = (\url -> "fetching '" <> bytesToTextLossy url <> "'...") <$> flakeRefToString ctx ref

-- | The store path of the tree a locked reference names, worked out from its
-- NAR hash.  A reference with none is refused, as only a fetch can tell.
lockedStorePath :: InputContext -> FlakeRef -> Checked StorePath
lockedStorePath ctx ref = do
  name <- inputName attrs >>= either (const (refuse "the name of an input: invalid UTF-8 in string")) pure . TE.decodeUtf8'
  digest <- inputNarHash (icFeatures ctx) attrs >>= maybe unlocked pure
  either (refuse . badStorePathText) pure (makeFixedOutputPath name "sha256" NarIngestion digest)
  where
    attrs = inputAttrs (flakeInput ref)
    unlocked = do
      url <- bytesToTextLossy <$> inputToUrlString ctx [] (flakeInput ref)
      refuse ("cannot compute store path for unlocked input '" <> url <> "'")

-- | What @flake archive --json@ prints of a flake, given its store path, that
-- of each node of its lock file that has a tree of its own, and the lock
-- file.  An input that follows another is left out.  A lock file in which a
-- node is among its own inputs is refused, as the JSON of it has no end.
archiveJson :: Text -> Map NodeKey Text -> LockFile -> Either Text Json
archiveJson flakePath paths lock = archived (Just flakePath) <$> inputsBelow Set.empty (lockInputs lock)
  where
    inputsBelow :: Set NodeKey -> Map InputName (NodeInput NodeKey) -> Either Text (Map Text Json)
    inputsBelow above inputs = traverse (nodeBelow above) (Map.mapMaybe ownNode inputs)
    ownNode input = case input of
      Follows _ -> Nothing
      LeadsTo key -> (,) key <$> Map.lookup key (lockNodes lock)
    nodeBelow above (key, node)
      | Set.member key above = Left ("the lock file's entry '" <> escapedControls (nodeKeyText key) <> "' is an input of itself")
      | otherwise = archived (Map.lookup key paths) <$> inputsBelow (Set.insert key above) (nodeInputs node)
    archived path inputs = JsonObject (maybe id (Map.insert "path" . JsonString) path (Map.singleton "inputs" (JsonObject inputs)))
