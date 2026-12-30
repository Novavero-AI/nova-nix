{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | The removal of what nova-nix keeps for a user besides the store: the
-- fetches, the downloads, the profile links that lead into the store, and the
-- folders that hold nothing once those are gone.  What differs between the
-- systems is given to it.
module Nix.Cli.Self.UserState
  ( UserState (..),
    removeUserState,
    namesIn,
    leftInPlace,
  )
where

import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.Foldable (for_)
import Data.List (isSuffixOf)
import Data.Maybe (catMaybes, maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (for)
import Nix.ErrorText (ioFailureMessage)
import Nix.Fetch.Cache (downloadCacheName)
import Nix.Store.TreeWalk (TreeKind (..))
import qualified System.Directory as Dir
import System.FilePath ((</>))

data UserState = UserState
  { -- | The folder @nova-nix@ of the user cache folder, which holds the
    -- fetches.
    stateFetches :: !(Maybe FilePath),
    -- | The cache folder upstream Nix uses, which holds the downloads.
    stateDownloads :: !(Maybe FilePath),
    stateHome :: !(Maybe FilePath),
    -- | The state folder, which holds the profiles.
    stateProfiles :: !(Maybe FilePath),
    -- | The folders that are removed once they hold nothing, the innermost
    -- first.
    stateEmptied :: ![FilePath],
    stateStore :: !FilePath,
    -- | What is at a path, a link as itself.
    stateKind :: !(FilePath -> IO (Maybe TreeKind)),
    -- | Remove what is at a path, a folder with all it holds.
    stateRemove :: !(FilePath -> IO ()),
    stateRemoveEmpty :: !(FilePath -> IO ()),
    stateRemoveLink :: !(FilePath -> IO ()),
    -- | Where a link leads in one step, given the link and its target.
    stateLeads :: !(FilePath -> FilePath -> Maybe FilePath),
    stateInStore :: !(FilePath -> Bool),
    -- | Why a fetch cache that is a link stays, where it does.
    stateKeepsLink :: !(FilePath -> Maybe Text)
  }

-- | The most links a profile is followed through.
linkHops :: Int
linkHops = 40

removeUserState :: (Text -> IO ()) -> UserState -> IO ()
removeUserState say state = do
  for_ (stateFetches state) $ \cache ->
    try (stateKind state cache) >>= \case
      Left failure -> unopened cache failure
      Right (Just TreeLink) -> maybe (stateRemove state cache) (leftInPlace say cache) (stateKeepsLink state cache)
      Right _ -> removeOpened (cache </> "fetch")
  for_ (stateDownloads state) $ \cache -> removeOpened (cache </> downloadCacheName)
  candidates <- profileLinks
  -- Every chain is read before any link goes, since one profile may lead
  -- through another.
  judged <- for candidates $ \profile ->
    try (stateKind state profile) >>= \case
      Left failure -> Nothing <$ unopened profile failure
      Right Nothing -> pure Nothing
      Right (Just TreeLink) -> Just . (profile,) <$> leadsIntoStore linkHops profile
      Right (Just _) -> pure (Just (profile, False))
  for_ (catMaybes judged) $ \(profile, ours) ->
    if ours
      then do
        stateRemoveLink state profile
        -- The lock nova-nix leaves beside a profile goes with its link.
        lock <- stateKind state (profile <> ".lock")
        when (lock == Just TreeFile) $ stateRemove state (profile <> ".lock")
      else leftInPlace say profile ("it is not a link into " <> T.pack (stateStore state) <> ".")
  -- Each folder that holds nothing now, the innermost first.
  for_ (stateEmptied state) $ \folder ->
    namesIn (stateKind state) folder >>= \case
      Left failure -> unopened folder failure
      Right Nothing -> pure ()
      Right (Just []) -> stateRemoveEmpty state folder
      Right (Just _) -> leftInPlace say folder "it holds more than --remove-store removes."
  where
    unopened path (failure :: IOException) = leftInPlace say path ("it cannot be opened: " <> ioFailureMessage failure)
    -- Remove what is at a path, unless it is a folder that cannot be opened.
    removeOpened path =
      namesIn (stateKind state) path >>= \case
        Left failure -> unopened path failure
        Right _ -> stateRemove state path
    profileLinks = do
      entries <- for (stateProfiles state) $ \folder -> do
        let profiles = folder </> "profiles"
        -- One that cannot be opened is named with the emptied folders.
        either (const []) (maybe [] (map (profiles </>))) <$> namesIn (stateKind state) profiles
      pure $
        [home </> ".nix-profile" | home <- maybeToList (stateHome state)]
          <> [folder </> "profile" | folder <- maybeToList (stateProfiles state)]
          <> filter (not . (".lock" `isSuffixOf`)) (concat entries)
    -- Whether a link leads into the store, by the text of its targets.
    leadsIntoStore hops link
      | hops <= (0 :: Int) = pure False
      | otherwise =
          try (Dir.getSymbolicLinkTarget link) >>= \case
            Left (_ :: IOException) -> pure False
            Right named -> case stateLeads state link named of
              Nothing -> pure False
              Just next
                | stateInStore state next -> pure True
                | otherwise ->
                    try (stateKind state next) >>= \case
                      Right (Just TreeLink) -> leadsIntoStore (hops - 1) next
                      (_ :: Either IOException (Maybe TreeKind)) -> pure False

leftInPlace :: (Text -> IO ()) -> FilePath -> Text -> IO ()
leftInPlace say path why = say ("Left " <> T.pack path <> " in place: " <> why)

-- | The names in a folder, 'Nothing' where there is no folder, or why it
-- cannot be opened, given what is at a path.
namesIn :: (FilePath -> IO (Maybe TreeKind)) -> FilePath -> IO (Either IOException (Maybe [FilePath]))
namesIn kind folder =
  try $
    kind folder >>= \case
      Just TreeDirectory -> Just <$> Dir.listDirectory folder
      _ -> pure Nothing
