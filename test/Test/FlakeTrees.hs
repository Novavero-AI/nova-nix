-- | What the commands on a flake's trees work out without fetching or running
-- anything: what is cloned, what changed in a work tree, and the store path of
-- a locked input.
module Test.FlakeTrees (testFlakeTrees) where

import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.Eval.Policy (ForgeArchives (..), PathRules (..))
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Fetch.Input (InputContext (..), TreeRequirement (..))
import Nix.Fetch.Url (Checked, runChecked)
import Nix.Fetch.WorkTree (EntryState (..), IndexEntry (..), TreeEntry (..), changedPaths)
import Nix.Flake.Archive (inputsWithTrees, lockedStorePath)
import Nix.Flake.Clone (CloneSource (..), checkCopied, cloneArguments, cloneSource)
import Nix.Flake.Lock (nodeKeyText, readLockFile)
import Nix.Flake.Ref (FlakeRef (..), parseFlakeRef)
import Nix.Store (CaseSensitivity (..))
import Nix.Store.Path (defaultStoreDir, storePathToText)
import NovaCache.NAR (NarEntry (..))
import Test.Harness (assertEqual, runTest)

-- | A context with flakes on, under POSIX paths.
flakesOn :: InputContext
flakesOn = InputContext (parseFeatures "flakes") PosixPaths TrustForgeArchives

-- | What a step makes of a reference.
ofReference :: (FlakeRef -> Checked a) -> ByteString -> Either Text a
ofReference step url = fst (runChecked (parseFlakeRef flakesOn RequireTree url >>= step))

commit :: ByteString
commit = "da67096a3b9bf56a91d16901293e51ba5b49a27e"

-- | A lock file whose root has an input in its own tree, which has one of its
-- own.
relativeLock :: ByteString
relativeLock =
  "{\"nodes\":{\"leaf\":{\"locked\":{\"narHash\":\"sha256-VbP1mHisstLlv8Pc9lIyruZXn2XJioN3K82TBa+JtDo=\",\"path\":\"/leaf\",\"type\":\"path\"},\"original\":{\"path\":\"/leaf\",\"type\":\"path\"}},\
  \\"root\":{\"inputs\":{\"sub\":\"sub\"}},\
  \\"sub\":{\"inputs\":{\"leaf\":\"leaf\"},\"locked\":{\"path\":\"./sub\",\"type\":\"path\"},\"original\":{\"path\":\"./sub\",\"type\":\"path\"},\"parent\":[]}},\"root\":\"root\",\"version\":7}"

testFlakeTrees :: IO [Bool]
testFlakeTrees = do
  putStrLn "a flake's trees"
  sequence
    [ runTest "a forge's repository is cloned over HTTPS, at the branch or tag that is named" $
        assertEqual
          "sources"
          [ Right (ClonedRepository "https://github.com/o/r.git" Nothing),
            Right (ClonedRepository "https://git.example.org/o/r.git" (Just "v1")),
            Right (ClonedRepository "https://git.sr.ht/~o/r" Nothing),
            Right (ClonedRepository "ssh://git@h/r" (Just "main"))
          ]
          (map cloned ["github:o/r", "gitlab:o/r/v1?host=git.example.org", "sourcehut:~o/r", "git+ssh://git@h/r?ref=main"]),
      runTest "nothing else is cloned, but copied" $
        assertEqual "sources" [Right CopiedTree, Right CopiedTree] (map cloned ["path:/x", "https://h/x.tar.gz"]),
      runTest "a revision is not cloned" $
        assertEqual
          "refusals"
          [ Left ("Git input 'git+https://github.com/o/r.git?rev=" <> hash <> "' has a commit hash but no branch/tag name"),
            Left "cloning a specific revision is not implemented",
            Left "cloning a specific revision is not implemented"
          ]
          (map cloned ["github:o/r/" <> commit, "git+https://h/r?rev=" <> commit, "git+https://h/r?ref=main&rev=" <> commit]),
      runTest "a tree is not copied where two of its names would be one file" $
        assertEqual
          "checked"
          [Left "the tree's 'd/make\\u001bfile' and 'd/MAKE\\u001bfile' would be one file here", Right ()]
          [checkCopied sensitivity (NarDirectory [("d", NarDirectory [("make\ESCfile", NarRegular False ""), ("MAKE\ESCfile", NarRegular False "")])]) | sensitivity <- [CaseInsensitive, CaseSensitive]],
      runTest "neither the repository nor the directory is an option of Git's" $
        assertEqual "arguments" [["clone", "--", "-r", "-d"], ["clone", "--branch", "b", "--", "r", "d"]] [cloneArguments "-r" Nothing "-d", cloneArguments "r" (Just "b") "d"],
      runTest "the files that changed in a work tree are those that differ from the commit, and the deleted ones those that are gone from it" $
        assertEqual
          "paths"
          (Set.fromList [["added"], ["changed"], ["staged"]], Set.fromList [["gone"], ["removed"]])
          ( changedPaths
              (Just [TreeEntry 0o100644 object [name] | (name, object) <- [("changed", "1"), ("gone", "1"), ("removed", "1"), ("same", "1"), ("staged", "1")]])
              entries
              [(entry, state) | entry <- entries, let state = case iePath entry of ["changed"] -> Changed; ["gone"] -> Gone; ["module"] -> Changed; _ -> Unchanged]
          ),
      runTest "with no commit every file of the index is added" $
        assertEqual "paths" (Set.fromList [["added"], ["changed"], ["gone"], ["same"], ["staged"]], Set.empty) (changedPaths Nothing entries [(entry, Unchanged) | entry <- entries]),
      runTest "a locked input's store path follows from its NAR hash, and one with none has none" $
        assertEqual
          "paths"
          [ Right "/nix/store/amljg55r7k2il8zz0bc2wqn9r7w6jcaq-source",
            Left "cannot compute store path for unlocked input 'path:/x'"
          ]
          (map (fmap (storePathToText defaultStoreDir) . ofReference (lockedStorePath flakesOn)) ["path:/x?narHash=sha256-VbP1mHisstLlv8Pc9lIyruZXn2XJioN3K82TBa%2BJtDo%3D", "path:/x"]),
      runTest "an input in the tree of the flake that has it has no tree of its own, but its own inputs have" $
        assertEqual "keys" (Right ["leaf"]) (map nodeKeyText . Map.keys . inputsWithTrees flakesOn <$> fst (runChecked (readLockFile flakesOn "flake.lock" relativeLock)))
    ]
  where
    cloned = ofReference (cloneSource flakesOn . flakeInput)
    hash = TE.decodeUtf8Lenient commit
    entries = [IndexEntry mode object 0 False False [name] | (name, mode, object) <- [("added", 0o100644, "1"), ("changed", 0o100644, "1"), ("gone", 0o100644, "1"), ("module", 0o160000, "1"), ("same", 0o100644, "1"), ("staged", 0o100644, "2")]]
