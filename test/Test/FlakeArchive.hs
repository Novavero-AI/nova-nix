-- | What the commands that put a flake's trees in the store say of them, held
-- to what upstream printed of the same trees.
module Test.FlakeArchive (testFlakeArchive) where

import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Nix.Eval.Policy (ForgeArchives (..), PathRules (..))
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Fetch.Attrs (AttrValue (..), Attrs)
import Nix.Fetch.Input (FetchedInput (..), Input (..), InputContext (..), TreeRequirement (..))
import Nix.Fetch.Url (runChecked)
import Nix.Flake.Archive (archiveJson, prefetchJson, prefetchLine)
import Nix.Flake.Lock (lockNodes, nodeKeyText, readLockFile)
import Nix.Flake.Ref (FlakeRef (..), parseFlakeRef)
import Nix.Hash (parseNarHash)
import Nix.Json (renderJson)
import Test.Harness (TestResult (..), assertEqual, runTest)

-- | A context with flakes on, under POSIX paths.
flakesOn :: InputContext
flakesOn = InputContext (parseFeatures "flakes") PosixPaths TrustForgeArchives

-- | A tree that was fetched: the reference it was fetched for, what the fetch
-- found out beside it, its NAR hash and its store path.
tree :: ByteString -> [(Text, AttrValue)] -> Text -> Text -> Either Text (FlakeRef, FetchedInput)
tree url found narHash path = do
  ref <- fst (runChecked (parseFlakeRef flakesOn RequireTree url))
  digest <- either (const (Left ("no NAR hash: " <> narHash))) Right (parseNarHash narHash)
  pure (ref, FetchedInput path digest (with (Map.fromList found) (flakeInput ref)) Nothing)

with :: Attrs -> Input -> Input
with attrs input = input {inputAttrs = Map.union attrs (inputAttrs input)}

pathTree, tarballTree, fileTree, gitTree :: Either Text (FlakeRef, FetchedInput)
pathTree =
  tree
    "path:/private/tmp/flake-cases/tree"
    [("lastModified", AttrInt 1700000000)]
    "sha256-Wd/ju6YFE5xOqL2K2yKBKRiAuRRiSzrrToDLHAyywxs="
    "/nix/store/9v8m11aj599wngiflwh0d5d1hvv5xb0b-source"
tarballTree =
  tree
    "tarball+file:///private/tmp/flake-cases/archives/times.tar.gz"
    [("lastModified", AttrInt 1600000000)]
    "sha256-ShN22C9ZLwKndC5SlZfZFXyAV7IWiCTKMJSzp8F4F78="
    "/nix/store/8hv556vj8ywi1mz5bwj3sljhdc1s4n34-source"
fileTree =
  tree
    "file+file:///private/tmp/flake-cases/tree/data.txt"
    []
    "sha256-RCJ37DJg+G+SI5m0zPshU3sGVDGrhCq/TeBVi/rLRVY="
    "/nix/store/1bkk5g2aa0vdvxnnbl86xw22j78sfp8p-source"
gitTree =
  tree
    "git+file:///private/tmp/flake-cases/repo?rev=b696c23279bfb4155d7ba6d2324964e165c97a30"
    [("lastModified", AttrInt 1500000000), ("ref", AttrString "HEAD"), ("revCount", AttrInt 1)]
    "sha256-RiMtPJDQDVgh8uSqBViBpe2txQJld++sGYoPoXxxSfU="
    "/nix/store/d2rxvswbyifakwyybx3n4n990jmcj0z3-source"

-- | The JSON of a tree.
prefetched :: Either Text (FlakeRef, FetchedInput) -> Either Text ByteString
prefetched fetched = fetched >>= fmap renderJson . fst . runChecked . uncurry prefetchJson

-- | The JSON of a flake with the store paths of its nodes, by their keys.
archived :: Text -> [(Text, Text)] -> ByteString -> Either Text ByteString
archived flakePath paths bytes = do
  lock <- fst (runChecked (readLockFile flakesOn "flake.lock" bytes))
  renderJson <$> archiveJson flakePath (Map.mapMaybeWithKey (\key _ -> lookup (nodeKeyText key) paths) (lockNodes lock)) lock

-- | A lock file of nodes by their keys, each with its inputs, whose root has
-- the inputs given.
locks :: ByteString -> [(ByteString, ByteString)] -> ByteString
locks top nodes = "{\"nodes\":{" <> foldMap node nodes <> "\"root\":{\"inputs\":" <> top <> "}},\"root\":\"root\",\"version\":7}"
  where
    node (key, inputs) = "\"" <> key <> "\":{\"inputs\":" <> inputs <> ",\"locked\":" <> reference <> ",\"original\":" <> reference <> "},"
    reference = "{\"narHash\":\"sha256-VbP1mHisstLlv8Pc9lIyruZXn2XJioN3K82TBa+JtDo=\",\"path\":\"/leaf\",\"type\":\"path\"}"

aPath, leafPath, deepPath, mixedPath :: Text
aPath = "/nix/store/h31l3nc1wr5wh1n35xz51jyxmip8hlhl-source"
leafPath = "/nix/store/amljg55r7k2il8zz0bc2wqn9r7w6jcaq-source"
deepPath = "/nix/store/8svvldqflqm91hm0hnzz7ckr87aihvya-source"
mixedPath = "/nix/store/z7xx3x55mq0gmpk9kgbg4haij58w0z8r-source"

testFlakeArchive :: IO [Bool]
testFlakeArchive = do
  putStrLn "flake prefetch and flake archive"
  sequence
    [ runTest "a tree that was fetched is told of in a line" $
        (pathTree >>= fst . runChecked . uncurry (prefetchLine flakesOn))
          `is` Right "Downloaded 'path:/private/tmp/flake-cases/tree?lastModified=1700000000' to '/nix/store/9v8m11aj599wngiflwh0d5d1hvv5xb0b-source' (hash 'sha256-Wd/ju6YFE5xOqL2K2yKBKRiAuRRiSzrrToDLHAyywxs=').",
      runTest "the JSON of a path's tree" $
        prefetched pathTree
          `is` Right "{\"hash\":\"sha256-Wd/ju6YFE5xOqL2K2yKBKRiAuRRiSzrrToDLHAyywxs=\",\"locked\":{\"lastModified\":1700000000,\"path\":\"/private/tmp/flake-cases/tree\",\"type\":\"path\"},\"original\":{\"path\":\"/private/tmp/flake-cases/tree\",\"type\":\"path\"},\"storePath\":\"/nix/store/9v8m11aj599wngiflwh0d5d1hvv5xb0b-source\"}",
      runTest "the JSON of a tarball's tree is locked by its NAR hash" $
        prefetched tarballTree
          `is` Right "{\"hash\":\"sha256-ShN22C9ZLwKndC5SlZfZFXyAV7IWiCTKMJSzp8F4F78=\",\"locked\":{\"lastModified\":1600000000,\"narHash\":\"sha256-ShN22C9ZLwKndC5SlZfZFXyAV7IWiCTKMJSzp8F4F78=\",\"type\":\"tarball\",\"url\":\"file:///private/tmp/flake-cases/archives/times.tar.gz\"},\"original\":{\"type\":\"tarball\",\"url\":\"file:///private/tmp/flake-cases/archives/times.tar.gz\"},\"storePath\":\"/nix/store/8hv556vj8ywi1mz5bwj3sljhdc1s4n34-source\"}",
      runTest "the JSON of a file is locked by its NAR hash" $
        prefetched fileTree
          `is` Right "{\"hash\":\"sha256-RCJ37DJg+G+SI5m0zPshU3sGVDGrhCq/TeBVi/rLRVY=\",\"locked\":{\"narHash\":\"sha256-RCJ37DJg+G+SI5m0zPshU3sGVDGrhCq/TeBVi/rLRVY=\",\"type\":\"file\",\"url\":\"file:///private/tmp/flake-cases/tree/data.txt\"},\"original\":{\"type\":\"file\",\"url\":\"file:///private/tmp/flake-cases/tree/data.txt\"},\"storePath\":\"/nix/store/1bkk5g2aa0vdvxnnbl86xw22j78sfp8p-source\"}",
      runTest "the JSON of a Git revision's tree" $
        prefetched gitTree
          `is` Right "{\"hash\":\"sha256-RiMtPJDQDVgh8uSqBViBpe2txQJld++sGYoPoXxxSfU=\",\"locked\":{\"lastModified\":1500000000,\"ref\":\"HEAD\",\"rev\":\"b696c23279bfb4155d7ba6d2324964e165c97a30\",\"revCount\":1,\"type\":\"git\",\"url\":\"file:///private/tmp/flake-cases/repo\"},\"original\":{\"rev\":\"b696c23279bfb4155d7ba6d2324964e165c97a30\",\"type\":\"git\",\"url\":\"file:///private/tmp/flake-cases/repo\"},\"storePath\":\"/nix/store/d2rxvswbyifakwyybx3n4n990jmcj0z3-source\"}",
      runTest "revisions that could not be counted are refused with the reason" $
        prefetched (fmap (\fetched -> fetched {fetchedUncounted = Just "shallow"}) <$> pathTree) `is` Left "shallow",
      runTest "the JSON of a flake has its inputs' inputs in it" $
        archived deepPath [("a", aPath), ("leaf", leafPath)] (locks "{\"a\":\"a\"}" [("a", "{\"leaf\":\"leaf\"}"), ("leaf", "{}")])
          `is` Right "{\"inputs\":{\"a\":{\"inputs\":{\"leaf\":{\"inputs\":{},\"path\":\"/nix/store/amljg55r7k2il8zz0bc2wqn9r7w6jcaq-source\"}},\"path\":\"/nix/store/h31l3nc1wr5wh1n35xz51jyxmip8hlhl-source\"}},\"path\":\"/nix/store/8svvldqflqm91hm0hnzz7ckr87aihvya-source\"}",
      runTest "an input that follows another is not in the JSON" $
        archived mixedPath [("a", aPath), ("leaf", leafPath)] (locks "{\"a\":\"a\",\"leaf\":\"leaf\"}" [("a", "{\"leaf\":[\"leaf\"]}"), ("leaf", "{}")])
          `is` Right "{\"inputs\":{\"a\":{\"inputs\":{},\"path\":\"/nix/store/h31l3nc1wr5wh1n35xz51jyxmip8hlhl-source\"},\"leaf\":{\"inputs\":{},\"path\":\"/nix/store/amljg55r7k2il8zz0bc2wqn9r7w6jcaq-source\"}},\"path\":\"/nix/store/z7xx3x55mq0gmpk9kgbg4haij58w0z8r-source\"}",
      runTest "an input with no tree of its own has no path in the JSON" $
        archived mixedPath [("leaf", leafPath)] (locks "{\"sub\":\"sub\"}" [("sub", "{\"leaf\":\"leaf\"}"), ("leaf", "{}")])
          `is` Right "{\"inputs\":{\"sub\":{\"inputs\":{\"leaf\":{\"inputs\":{},\"path\":\"/nix/store/amljg55r7k2il8zz0bc2wqn9r7w6jcaq-source\"}}}},\"path\":\"/nix/store/z7xx3x55mq0gmpk9kgbg4haij58w0z8r-source\"}",
      runTest "a node two inputs lead to is in the JSON of both" $
        archived mixedPath [("one", leafPath)] (locks "{\"one\":\"leaf\",\"two\":\"leaf\"}" [("leaf", "{}")])
          `is` Right "{\"inputs\":{\"one\":{\"inputs\":{},\"path\":\"/nix/store/amljg55r7k2il8zz0bc2wqn9r7w6jcaq-source\"},\"two\":{\"inputs\":{},\"path\":\"/nix/store/amljg55r7k2il8zz0bc2wqn9r7w6jcaq-source\"}},\"path\":\"/nix/store/z7xx3x55mq0gmpk9kgbg4haij58w0z8r-source\"}",
      runTest "a lock file in which a node leads back to itself is refused" $
        archived mixedPath [] (locks "{\"in\\tput\":\"one\"}" [("one", "{\"two\":\"two\"}"), ("two", "{\"one\":\"one\"}")])
          `is` Left "the lock file's entry 'in\\u0009put' is an input of itself"
    ]
  where
    is :: (Eq a, Show a) => Either Text a -> Either Text a -> TestResult
    is told expected = assertEqual "told" expected told
