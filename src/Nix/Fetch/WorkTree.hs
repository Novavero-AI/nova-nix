-- | What a fetch reads of a Git work tree, as upstream's git fetcher reads
-- one: each file git tracks there as it is on disk, not as any commit
-- holds it, the directories on the way to those files, and each
-- submodule as an empty directory.  A file git does not track is left
-- out, whether or not git ignores it, and so is a tracked file that is no
-- longer on disk.
--
-- The listing is read from what git writes of its index
-- ('workTreeFiles'), and what a read of the tree takes of each path below
-- its root follows from the listing ('admission').
module Nix.Fetch.WorkTree
  ( -- * The listing
    WorkTreeFiles (..),
    workTreeFiles,

    -- * Reading the tree
    Admission (..),
    admission,
  )
where

import Data.ByteString (ByteString)
import Data.List (inits, isPrefixOf)
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | The paths of a work tree a fetch reads, each as the components of its
-- path below the tree's root.
data WorkTreeFiles = WorkTreeFiles
  { -- | The files git tracks that are on disk.
    wtfTracked :: !(Set [ByteString]),
    -- | The files git records as executable, which is where the bit
    -- lives on a platform whose files carry none.
    wtfExecutable :: !(Set [ByteString]),
    -- | The submodules, which git tracks as commits of other
    -- repositories.
    wtfSubmodules :: !(Set [ByteString])
  }
  deriving (Eq, Show)

-- | The mode git records for a submodule.
gitlinkMode :: Text
gitlinkMode = "160000"

-- | The mode git records for an executable file.
executableMode :: Text
executableMode = "100755"

-- | The stage git gives an entry whose merge is resolved.
mergedStage :: Text
mergedStage = "0"

-- | The listing of a work tree, from what git writes of its index, as
-- @git ls-files -z --stage@ writes it, and of the files the index holds
-- that are missing from disk, as @git ls-files -z --deleted@ writes them:
-- each file the index holds that the disk still has, and each submodule
-- the index holds as merged.  A file whose merge is unresolved is one
-- file, however many sides of it the index holds.
workTreeFiles :: Text -> Text -> WorkTreeFiles
workTreeFiles staged deleted =
  WorkTreeFiles
    { wtfTracked = Set.difference (pathsWhere (/= gitlinkMode) (const True)) missing,
      wtfExecutable = pathsWhere (== executableMode) (const True),
      wtfSubmodules = pathsWhere (== gitlinkMode) (== mergedStage)
    }
  where
    entries = mapMaybe stagedEntry (records staged)
    pathsWhere modeIs stageIs = Set.fromList [path | (mode, stage, path) <- entries, modeIs mode, stageIs stage]
    missing = Set.fromList (map components (records deleted))

-- | The entries git writes when it ends each with a NUL.
records :: Text -> [Text]
records = filter (not . T.null) . T.split (== '\0')

-- | One entry of the index as @--stage@ writes it, its mode, its object,
-- its stage and, after a tab, its path: the mode, the stage and the
-- path's components.
stagedEntry :: Text -> Maybe (Text, Text, [ByteString])
stagedEntry record = case (T.words described, T.stripPrefix "\t" tabbed) of
  ([mode, _, stage], Just path) -> Just (mode, stage, components path)
  _ -> Nothing
  where
    (described, tabbed) = T.breakOn "\t" record

-- | A path git writes, by its components: git separates them with @/@ on
-- every platform.
components :: Text -> [ByteString]
components = map TE.encodeUtf8 . T.splitOn "/"

-- | What a read of a work tree takes of a path below its root.
data Admission
  = -- | A submodule, read as an empty directory.
    MountPoint
  | -- | A tracked file, or a path below one, read as it is on disk.
    TrackedPath
  | -- | A directory on the way to a tracked file or a submodule, read
    -- for the entries on the way.
    LeadingPath
  deriving (Eq, Show)

-- | What a read of the work tree listed takes of the path below its root
-- given by its components, or 'Nothing' for a path the read leaves out: a
-- submodule, a tracked file or a path below one, and a directory on the
-- way to either, as upstream's fetcher admits a path.
admission :: WorkTreeFiles -> [ByteString] -> Maybe Admission
admission files path
  | Set.member path (wtfSubmodules files) = Just MountPoint
  | any (`Set.member` wtfTracked files) (inits path) = Just TrackedPath
  | leadsTo (wtfTracked files) || leadsTo (wtfSubmodules files) = Just LeadingPath
  | otherwise = Nothing
  where
    -- The paths below a path come right after it in the order of
    -- component lists, so the first listed after it is below it or none
    -- is.
    leadsTo listed = maybe False (path `isPrefixOf`) (Set.lookupGT path listed)
