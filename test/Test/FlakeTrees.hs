-- | What the commands on a flake's trees work out without fetching or running
-- anything: what changed in a work tree.
module Test.FlakeTrees (testFlakeTrees) where

import qualified Data.Set as Set
import Nix.Fetch.WorkTree (EntryState (..), IndexEntry (..), TreeEntry (..), changedPaths)
import Test.Harness (assertEqual, runTest)

testFlakeTrees :: IO [Bool]
testFlakeTrees = do
  putStrLn "a flake's trees"
  sequence
    [ runTest "the files that changed in a work tree are those that differ from the commit, and the deleted ones those that are gone from it" $
        assertEqual
          "paths"
          (Set.fromList [["added"], ["changed"], ["staged"]], Set.fromList [["gone"], ["removed"]])
          ( changedPaths
              (Just [TreeEntry 0o100644 object [name] | (name, object) <- [("changed", "1"), ("gone", "1"), ("removed", "1"), ("same", "1"), ("staged", "1")]])
              entries
              [(entry, state) | entry <- entries, let state = case iePath entry of ["changed"] -> Changed; ["gone"] -> Gone; ["module"] -> Changed; _ -> Unchanged]
          ),
      runTest "with no commit every file of the index is added" $
        assertEqual "paths" (Set.fromList [["added"], ["changed"], ["gone"], ["same"], ["staged"]], Set.empty) (changedPaths Nothing entries [(entry, Unchanged) | entry <- entries])
    ]
  where
    entries = [IndexEntry mode object 0 False False [name] | (name, mode, object) <- [("added", 0o100644, "1"), ("changed", 0o100644, "1"), ("gone", 0o100644, "1"), ("module", 0o160000, "1"), ("same", 0o100644, "1"), ("staged", 0o100644, "2")]]
