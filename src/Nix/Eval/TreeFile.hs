{-# LANGUAGE LambdaCase #-}

-- | Finding the files of a source tree, in an evaluation.
--
-- A tree that was fetched is a stranger's, and what leads to a file of it is
-- theirs as well ("Nix.Eval.TreePath").  What is found here is the path of a
-- file of the tree with no link left on it, so that what was checked is what
-- is read.
module Nix.Eval.TreeFile
  ( treeFile,
    TreeImport (..),
    treeImport,
    foundFile,
    pathOfTree,
  )
where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.ErrorText (escapedControls)
import Nix.Eval.Policy (LinkRead, bytesComponents, directoryExpression, hostPathRules)
import Nix.Eval.TreePath (PathRefusal (..), SourceTree (..), TreeLinks (..), TreePath, TreeWalk (..), importName, shownTreePath, treePathFrom, treePathValue, treeRoot, walkTree)
import Nix.Eval.Types (FoundFile (..), MonadEval (..), PathExistence (..), throwOutside)

-- | Where the file at a path of a source tree is ('walkTree'): the path is
-- one with no link on the way, so that it is read in the tree by whatever
-- reads it.  A flake's files are all found here, those that open it and the
-- one that is evaluated, so that a flake cannot have a file of the host's
-- read in place of one of its own.
treeFile :: (MonadEval m) => TreeLinks -> SourceTree -> TreePath -> m TreePath
treeFile links tree path = walkTree hostPathRules links (linkIn tree) (rootComponents tree) path >>= arrived tree path

-- | A file of a source tree that is imported.
data TreeImport = TreeImport
  { -- | What the import calls it ('importName').
    tiNamed :: !TreePath,
    -- | Where it is ('treeFile').
    tiFile :: !TreePath
  }

-- | The file an import of a path of a source tree reads, and what it calls
-- it.  Where a directory is there, it is the 'directoryExpression' in it, and
-- that is no directory, for which an import would do so again.
treeImport :: (MonadEval m) => SourceTree -> TreePath -> m TreeImport
treeImport tree path = do
  named <- importName hostPathRules (linkIn tree) (rootComponents tree) path >>= arrived tree path
  found <- treeFile FollowLinks tree named
  directory <- isDirectory found
  if directory then pathOfTree tree (treePathFrom hostPathRules named) directoryExpression >>= inDirectory else pure (TreeImport named found)
  where
    isDirectory = doesPathExist ExistsAsDirectory . treePathValue tree
    inDirectory named = do
      found <- treeFile FollowLinks tree named
      directory <- isDirectory found
      if directory then throwOutside ("file '" <> shownTreePath tree found <> "' is not a regular file") else pure (TreeImport named found)

-- | A file of a source tree as an evaluator imports it.
foundFile :: SourceTree -> TreeImport -> FoundFile
foundFile tree file = FoundFile {foundNamed = treePathValue tree (tiNamed file), foundAt = treePathValue tree (tiFile file)}

-- | The link at a path of a source tree.
linkIn :: (MonadEval m) => SourceTree -> TreePath -> m LinkRead
linkIn tree = treeLinkAt . treePathValue tree

-- | The components of a source tree's own path.
rootComponents :: SourceTree -> [ByteString]
rootComponents = bytesComponents . TE.encodeUtf8 . stRoot

-- | The path a walk from a path of a source tree ended at, or a refusal.
arrived :: (MonadEval m) => SourceTree -> TreePath -> TreeWalk -> m TreePath
arrived tree path = \case
  LeadsTo found -> pure found
  LeadsNowhere -> refused path "' leads to no place in its source tree"
  MeetsLink link
    | link == treeRoot -> throwOutside ("file '" <> stShown tree <> "' is a symlink")
    | link == path -> refused link "' is a symlink"
    | otherwise -> refused link "' (or its ancestor) is a symlink"
  EndlessLinks -> throwOutside ("infinite symlink recursion in path '" <> shownTreePath tree path <> "'")
  where
    refused at reason = throwOutside ("path '" <> shownTreePath tree at <> reason)

-- | What a reading of a path in a source tree makes of its text, a refusal
-- naming the text and the tree.
pathOfTree :: (MonadEval m) => SourceTree -> (Text -> Either PathRefusal TreePath) -> Text -> m TreePath
pathOfTree tree reading text = either (throwOutside . refusal) pure (reading text)
  where
    refusal = \case
      ClimbsOut -> "'" <> escapedControls text <> "' leads out of the source tree '" <> stShown tree <> "'"
      UnusableName name -> "'" <> escapedControls text <> "' is no path of the source tree '" <> stShown tree <> "': no file here has the name '" <> escapedControls name <> "'"
