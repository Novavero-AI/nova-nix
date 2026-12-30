-- | A store directory upstream Nix also manages.
--
-- Upstream registers its paths in its own database and keeps its roots
-- under its own state directory, so in a directory upstream also uses,
-- a path upstream registered has no row in this store's database.  Every
-- operation that takes a tree with no row for its own debris would take
-- such a path for one: the collector and the checked delete would delete
-- it ("Nix.Store.GC"), and a build, a substitution, the restore of
-- evaluation's sources and an evaluation's own store write would clear
-- it and write their own tree in its place.  An evaluation's write
-- clears only a tree that does not reproduce its address, but which
-- tree that is depends on how the names on disk are read, and upstream
-- may be writing the path at that moment.  A root keeps only a path with
-- a row, so the root of an out-link made there would keep no such path,
-- and the optimisation of the store links only the files of a path with a
-- row, so it would leave every such path as it is and still say what it
-- freed, as if the store were optimised.
-- Each of these operations refuses, before it touches anything, a store
-- whose directory, as spelled or as its links resolve, has upstream's
-- database where upstream's local store keeps it ('upstreamDatabasePath'):
-- @\/nix\/var\/nix\/db\/db.sqlite@ for @\/nix\/store@.  They refuse,
-- too, when that path cannot be examined.  An upstream whose state
-- directory is moved (@NIX_STATE_DIR@, or a build configured with another
-- one) and a store reached through a bind mount are not recognised.
--
-- The look runs as each such operation starts, not when the store is
-- opened or an evaluation begins: a handle on such a store still lists
-- its roots and pushes its paths, and an evaluation that writes nothing
-- still evaluates, none of which changes a path in it.
module Nix.Store.Upstream
  ( UpstreamHazard (..),
    upstreamManagedRefusal,
    upstreamDatabasePath,
    upstreamStateDir,
  )
where

import Control.Exception (IOException, try)
import Data.List (isSuffixOf)
import Data.Maybe (catMaybes, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.ErrorText (ioFailureMessage)
import Nix.Store.Path (StoreDir (..))
import System.Directory (canonicalizePath, getPermissions)
import System.FilePath (dropTrailingPathSeparator, splitDirectories, takeDirectory, (</>))
import System.IO.Error (isDoesNotExistError)

-- ---------------------------------------------------------------------------
-- Layout
-- ---------------------------------------------------------------------------

-- | The state directory upstream Nix would keep for a store in this
-- directory, when the directory is one upstream's local store uses:
-- @\/nix\/var\/nix@ for @\/nix\/store@, unless @NIX_STATE_DIR@ or the
-- build moves it, and for a store opened with a root,
-- @\<root\>\/nix\/store@, @\<root\>\/nix\/var\/nix@.
upstreamStateDir :: FilePath -> Maybe FilePath
upstreamStateDir dir
  | upstreamStoreDirTail `isSuffixOf` splitDirectories trimmed = Just (takeDirectory trimmed </> upstreamStateRelPath)
  | otherwise = Nothing
  where
    trimmed = dropTrailingPathSeparator dir

-- | The database upstream Nix would keep for a store in this directory:
-- @db\/db.sqlite@ in its state directory ('upstreamStateDir').
upstreamDatabasePath :: FilePath -> Maybe FilePath
upstreamDatabasePath dir = (</> upstreamDatabaseRelPath) <$> upstreamStateDir dir

-- | The last two components of every directory upstream's local store
-- keeps a store in.
upstreamStoreDirTail :: [FilePath]
upstreamStoreDirTail = ["nix", "store"]

-- | Upstream's state directory, relative to the directory that holds its
-- store.
upstreamStateRelPath :: FilePath
upstreamStateRelPath = "var" </> "nix"

-- | Upstream's database, relative to its state directory.
upstreamDatabaseRelPath :: FilePath
upstreamDatabaseRelPath = "db" </> "db.sqlite"

-- ---------------------------------------------------------------------------
-- The refusal
-- ---------------------------------------------------------------------------

-- | What a refused operation would do to the paths upstream registers,
-- which its refusal names.
data UpstreamHazard
  = -- | Delete them as unregistered trees: a collection or a checked
    -- delete, where no root keeps one, as a root keeps only a path this
    -- store's database holds.
    DeletesUpstreamPaths
  | -- | Clear them as unregistered leftovers and write its own trees in
    -- their place: a build, a substitution, the restore of evaluation's
    -- sources or an evaluation's own store write.
    ReplacesUpstreamPaths
  | -- | Record a root that keeps none of them, as a root keeps only a
    -- path this store's database holds: the rooting of an out-link.
    RootsUpstreamPaths
  | -- | Optimise none of them, as only a path this store's database holds
    -- is optimised, and say what it freed as if the store were
    -- optimised: the optimisation of the store.
    SkipsUpstreamPaths
  deriving (Eq, Show)

-- | Why an operation on this store directory is refused, or 'Nothing'
-- when it may go ahead: upstream's database exists for the directory as
-- spelled or as its links resolve ('upstreamDatabasePath'), or such a
-- path cannot be examined.  The look reads nothing of the store itself,
-- so a caller runs it before taking any lock.
upstreamManagedRefusal :: UpstreamHazard -> StoreDir -> IO (Maybe Text)
upstreamManagedRefusal hazard (StoreDir dir) = do
  resolved <- canonicalizePath dir
  found <- traverse probe (Set.toList (Set.fromList (mapMaybe upstreamDatabasePath [dir, resolved])))
  pure (listToMaybe (catMaybes found))
  where
    -- On POSIX getPermissions stats the path, and on Windows it opens it
    -- with no access rights, so a database this user cannot read refuses
    -- the store, as present or as unexaminable.
    probe db = do
      probed <- try (getPermissions db)
      pure $ case probed of
        Left err
          | isDoesNotExistError err -> Nothing
          | otherwise -> Just (upstreamUnknownMessage hazard dir db err)
        Right _ -> Just (upstreamManagedMessage hazard dir db)

-- ---------------------------------------------------------------------------
-- Messages
-- ---------------------------------------------------------------------------

-- | The refusal of a store upstream Nix's database also manages.
upstreamManagedMessage :: UpstreamHazard -> FilePath -> FilePath -> Text
upstreamManagedMessage hazard dir db =
  "upstream Nix's database '"
    <> T.pack db
    <> "' also manages the store '"
    <> T.pack dir
    <> "': the paths it registers have no row in this store's database, so "
    <> unkept hazard
    <> hazardOutcome hazard "those paths"
  where
    -- A root keeps a path only when the database has a row for it, so
    -- none keeps a path upstream registered, not even one of the roots
    -- upstream's own clients keep, which a store in upstream's directory
    -- reads.
    unkept DeletesUpstreamPaths = "no root keeps one and "
    unkept _ = ""

-- | The refusal of a store when upstream Nix's database cannot be looked
-- for.
upstreamUnknownMessage :: UpstreamHazard -> FilePath -> FilePath -> IOException -> Text
upstreamUnknownMessage hazard dir db err =
  "cannot tell whether upstream Nix's database '"
    <> T.pack db
    <> "' manages the store '"
    <> T.pack dir
    <> "' ("
    <> ioFailureMessage err
    <> "): if it does, "
    <> hazardOutcome hazard "the paths it registers"

-- | What the refused operation would do to upstream's paths, named as
-- given, as the refusal words it.
hazardOutcome :: UpstreamHazard -> Text -> Text
hazardOutcome hazard paths = case hazard of
  DeletesUpstreamPaths -> "nova-nix would delete " <> paths <> " as unregistered"
  ReplacesUpstreamPaths -> "nova-nix would replace " <> paths <> " as unregistered"
  RootsUpstreamPaths -> "a root nova-nix records would keep none of " <> paths
  SkipsUpstreamPaths -> "nova-nix would optimise none of " <> paths <> ", which upstream's nix-store --optimise optimises"
