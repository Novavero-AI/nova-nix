-- | What the commands that put a flake's trees in the store say of them:
-- @flake prefetch@ of one tree, and @flake archive@ of a flake with every
-- tree its lock file names.
module Nix.Flake.Archive
  ( -- * One tree
    prefetchLine,
    prefetchJson,

    -- * A flake and its inputs
    archiveJson,
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.ErrorText (escapedControls)
import Nix.Fetch.Input (FetchedInput (..), Input (..), InputContext, Scheme (..), lockedInput, narHashText)
import Nix.Fetch.Url (Checked, bytesToTextLossy, refuse)
import Nix.Flake.Lock (InputName, LockFile, LockedNode (..), NodeInput (..), NodeKey, lockInputs, lockNodes, nodeKeyText)
import Nix.Flake.Metadata (countedRevisions)
import Nix.Flake.Ref (FlakeRef (..), flakeRefJson, flakeRefToString)
import Nix.Json (Json (..))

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
