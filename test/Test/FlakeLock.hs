-- | Tests of flake lock files: read as the graph they hold, written with the
-- bytes upstream writes, and searched and compared.
module Test.FlakeLock
  ( testLockFileReading,
    testLockFileWriting,
    testLockFileInputs,
    testLockFileChanges,

    -- * Generated lock files
    genLockFile,
    genPath,
  )
where

import Control.Monad (void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Either (fromRight)
import Data.Functor.Identity (Identity (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Eval.Policy (ForgeArchives (..), PathRules (..))
import Nix.ExperimentalFeature (noFeatures, parseFeatures)
import Nix.Fetch.Attrs (AttrValue (..), attrsJson)
import Nix.Fetch.Input (Input (..), InputContext (..))
import Nix.Fetch.Url (Checked, runChecked)
import Nix.Flake.Lock
  ( DirtyLocks (..),
    FoundNode (..),
    InputName,
    InputPath (..),
    LockFile,
    LockedNode (..),
    NodeInput (..),
    NodeKey,
    checkFollows,
    emptyLockFile,
    findInput,
    lockFileDiff,
    lockInputs,
    lockNodes,
    nodeKeyText,
    readLockFile,
    renderLockFile,
    unfoldLockFile,
    unlockedInput,
  )
import Nix.Flake.Ref (FlakeRef (..), flakeRefAttrs, flakeRefFromAttrs)
import Nix.Json (Json (..), renderJson)
import Test.Harness (andThen, assertEqual, quickCheckPasses, runTest)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | A context with flakes on, under POSIX paths.
flakesOn :: InputContext
flakesOn = InputContext (parseFeatures "flakes") PosixPaths TrustForgeArchives

-- | A lock file read from its bytes, named @flake.lock@, with the warnings
-- reading it gave.
reading :: ByteString -> (Either Text LockFile, [Text])
reading = runChecked . readLockFile flakesOn "flake.lock"

-- | A lock file read from bytes that give no warning.
readQuietly :: ByteString -> Either Text LockFile
readQuietly bytes = case reading bytes of
  (outcome, []) -> outcome
  (_, warnings) -> Left ("warned: " <> T.intercalate "; " warnings)

-- | Why the bytes are no lock file, or that they are one.
refusal :: ByteString -> Maybe Text
refusal = either Just (const Nothing) . readQuietly

-- | A checked step's result, its warnings dropped.
checked :: Checked a -> Either Text a
checked = fst . runChecked

-- | A graph of nodes by any identity: the root's inputs and what each
-- identity unfolds to, an identity with no node of its own a plain one.
data Graph key = Graph (Map InputName (NodeInput key)) (Map key (LockedNode key))
  deriving (Show)

-- | The lock file of a graph.
lockOf :: (Ord key) => Graph key -> LockFile
lockOf (Graph root nodes) = runIdentity (unfoldLockFile id (\key -> Identity (Map.findWithDefault (treeOf plainRef) key nodes)) root)

-- | A graph's root inputs and its nodes.
graph :: [(InputName, NodeInput Text)] -> [(Text, LockedNode Text)] -> Graph Text
graph root nodes = Graph (Map.fromList root) (Map.fromList nodes)

-- | A flake with no inputs, locked at a reference it gave itself.
treeOf :: FlakeRef -> LockedNode key
treeOf ref = LockedNode ref ref True Nothing Map.empty

-- | A flake with inputs.
with :: LockedNode key -> [(InputName, NodeInput key)] -> LockedNode key
with node inputs = node {nodeInputs = Map.fromList inputs}

-- | A path input's reference, checked by a hash.
plainRef :: FlakeRef
plainRef = refOf (strings [("type", "path"), ("path", "/plain"), ("narHash", hashA)])

-- | A reference of attributes a scheme takes as they are; any others give a
-- reference of no scheme, which no test expects.
refOf :: [(Text, AttrValue)] -> FlakeRef
refOf attrs = fromRight (FlakeRef (Input Nothing (Map.fromList attrs)) BS.empty) (checked (flakeRefFromAttrs flakesOn (Map.fromList attrs)))

-- | Attributes that are all strings.
strings :: [(Text, ByteString)] -> [(Text, AttrValue)]
strings = map (fmap AttrString)

-- | A GitHub repository, locked at a revision.
github :: ByteString -> ByteString -> ByteString -> FlakeRef
github owner repo rev =
  refOf
    [ ("type", AttrString "github"),
      ("owner", AttrString owner),
      ("repo", AttrString repo),
      ("rev", AttrString rev),
      ("narHash", AttrString hashA),
      ("lastModified", AttrInt 1700000000)
    ]

-- | NAR hashes and revisions the examples use.
hashA, hashB, revA, revB :: ByteString
hashA = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="
hashB = "sha256-BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBE="
revA = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
revB = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

-- | A lock file's text on one line: its version, its root and its nodes,
-- each a key and the text of its members.
document :: ByteString -> ByteString -> [(ByteString, ByteString)] -> ByteString
document version root nodes =
  "{\"version\":" <> version <> ",\"root\":\"" <> root <> "\",\"nodes\":{" <> BS.intercalate "," ["\"" <> key <> "\":{" <> members <> "}" | (key, members) <- nodes] <> "}}"

-- | A document of version 7 whose root's input @a@ is the node @a@, given
-- the text of its members.
holding :: ByteString -> ByteString
holding members = document "7" "root" [("root", "\"inputs\":{\"a\":\"a\"}"), ("a", members)]

-- | The members of a node locked at a path with a hash.
lockedPath :: ByteString
lockedPath = "\"locked\":{\"type\":\"path\",\"path\":\"/a\",\"narHash\":\"" <> hashA <> "\"},\"original\":{\"type\":\"path\",\"path\":\"/a\"}"

-- ---------------------------------------------------------------------------
-- Examples
-- ---------------------------------------------------------------------------

-- | The lock file of a flake with a package set, a helper with an input of
-- its own, an overlay that follows the package set, and a source that is no
-- flake.
projectBytes :: ByteString
projectBytes =
  BC.unlines
    [ "{",
      "  \"nodes\": {",
      "    \"flake-utils\": {",
      "      \"inputs\": {",
      "        \"systems\": \"systems\"",
      "      },",
      "      \"locked\": {",
      "        \"lastModified\": 1700000000,",
      "        \"narHash\": \"" <> hashA <> "\",",
      "        \"owner\": \"numtide\",",
      "        \"repo\": \"flake-utils\",",
      "        \"rev\": \"" <> revA <> "\",",
      "        \"type\": \"github\"",
      "      },",
      "      \"original\": {",
      "        \"owner\": \"numtide\",",
      "        \"repo\": \"flake-utils\",",
      "        \"type\": \"github\"",
      "      }",
      "    },",
      "    \"nixpkgs\": {",
      "      \"locked\": {",
      "        \"lastModified\": 1700000000,",
      "        \"narHash\": \"" <> hashA <> "\",",
      "        \"owner\": \"NixOS\",",
      "        \"repo\": \"nixpkgs\",",
      "        \"rev\": \"" <> revB <> "\",",
      "        \"type\": \"github\"",
      "      },",
      "      \"original\": {",
      "        \"id\": \"nixpkgs\",",
      "        \"ref\": \"nixos-unstable\",",
      "        \"type\": \"indirect\"",
      "      }",
      "    },",
      "    \"root\": {",
      "      \"inputs\": {",
      "        \"flake-utils\": \"flake-utils\",",
      "        \"nixpkgs\": \"nixpkgs\",",
      "        \"rust-overlay\": \"rust-overlay\",",
      "        \"src\": \"src\"",
      "      }",
      "    },",
      "    \"rust-overlay\": {",
      "      \"inputs\": {",
      "        \"nixpkgs\": [",
      "          \"nixpkgs\"",
      "        ]",
      "      },",
      "      \"locked\": {",
      "        \"lastModified\": 1700000000,",
      "        \"narHash\": \"" <> hashA <> "\",",
      "        \"owner\": \"oxalica\",",
      "        \"repo\": \"rust-overlay\",",
      "        \"rev\": \"" <> revA <> "\",",
      "        \"type\": \"github\"",
      "      },",
      "      \"original\": {",
      "        \"owner\": \"oxalica\",",
      "        \"repo\": \"rust-overlay\",",
      "        \"type\": \"github\"",
      "      }",
      "    },",
      "    \"src\": {",
      "      \"flake\": false,",
      "      \"locked\": {",
      "        \"narHash\": \"" <> hashB <> "\",",
      "        \"type\": \"tarball\",",
      "        \"url\": \"https://example.org/src-1.0.tar.gz\"",
      "      },",
      "      \"original\": {",
      "        \"type\": \"tarball\",",
      "        \"url\": \"https://example.org/src-1.0.tar.gz\"",
      "      }",
      "    },",
      "    \"systems\": {",
      "      \"locked\": {",
      "        \"lastModified\": 1700000000,",
      "        \"narHash\": \"" <> hashA <> "\",",
      "        \"owner\": \"nix-systems\",",
      "        \"repo\": \"default\",",
      "        \"rev\": \"" <> revA <> "\",",
      "        \"type\": \"github\"",
      "      },",
      "      \"original\": {",
      "        \"owner\": \"nix-systems\",",
      "        \"repo\": \"default\",",
      "        \"type\": \"github\"",
      "      }",
      "    }",
      "  },",
      "  \"root\": \"root\",",
      "  \"version\": 7",
      "}"
    ]

-- | The graph 'projectBytes' holds.
projectGraph :: Graph Text
projectGraph =
  graph
    [("flake-utils", LeadsTo "utils"), ("nixpkgs", LeadsTo "packages"), ("rust-overlay", LeadsTo "overlay"), ("src", LeadsTo "source")]
    [ ("utils", from [("owner", "numtide"), ("repo", "flake-utils")] (github "numtide" "flake-utils" revA) `with` [("systems", LeadsTo "systems")]),
      ("systems", from [("owner", "nix-systems"), ("repo", "default")] (github "nix-systems" "default" revA)),
      ("packages", (treeOf (github "NixOS" "nixpkgs" revB)) {nodeOriginal = refOf (strings [("type", "indirect"), ("id", "nixpkgs"), ("ref", "nixos-unstable")])}),
      ("overlay", from [("owner", "oxalica"), ("repo", "rust-overlay")] (github "oxalica" "rust-overlay" revA) `with` [("nixpkgs", Follows (InputPath ["nixpkgs"]))]),
      ( "source",
        (treeOf (refOf (strings [("type", "tarball"), ("url", "https://example.org/src-1.0.tar.gz"), ("narHash", hashB)])))
          { nodeOriginal = refOf (strings [("type", "tarball"), ("url", "https://example.org/src-1.0.tar.gz")]),
            nodeIsFlake = False
          }
      )
    ]
  where
    from attrs locked = (treeOf locked) {nodeOriginal = refOf (("type", AttrString "github") : strings attrs)}

-- | The lock file of a flake in a subdirectory of a repository, which takes
-- the flake above it and one beside it by relative paths.
relativeBytes :: ByteString
relativeBytes =
  BC.unlines
    [ "{",
      "  \"nodes\": {",
      "    \"beside\": {",
      "      \"inputs\": {",
      "        \"nothing\": []",
      "      },",
      "      \"locked\": {",
      "        \"dir\": \"nested\",",
      "        \"path\": \"../beside\",",
      "        \"type\": \"path\"",
      "      },",
      "      \"original\": {",
      "        \"dir\": \"nested\",",
      "        \"path\": \"../beside\",",
      "        \"type\": \"path\"",
      "      },",
      "      \"parent\": []",
      "    },",
      "    \"beside_2\": {",
      "      \"locked\": {",
      "        \"path\": \"./beside\",",
      "        \"type\": \"path\"",
      "      },",
      "      \"original\": {",
      "        \"path\": \"./beside\",",
      "        \"type\": \"path\"",
      "      },",
      "      \"parent\": [",
      "        \"root\"",
      "      ]",
      "    },",
      "    \"root\": {",
      "      \"inputs\": {",
      "        \"beside\": \"beside\",",
      "        \"root\": \"root_2\"",
      "      }",
      "    },",
      "    \"root_2\": {",
      "      \"inputs\": {",
      "        \"beside\": \"beside_2\"",
      "      },",
      "      \"locked\": {",
      "        \"path\": \"..\",",
      "        \"type\": \"path\"",
      "      },",
      "      \"original\": {",
      "        \"path\": \"..\",",
      "        \"type\": \"path\"",
      "      },",
      "      \"parent\": []",
      "    }",
      "  },",
      "  \"root\": \"root\",",
      "  \"version\": 7",
      "}"
    ]

-- | The graph 'relativeBytes' holds.
relativeGraph :: Graph Text
relativeGraph =
  graph
    [("beside", LeadsTo "1"), ("root", LeadsTo "2")]
    [ ("1", relative [("path", "../beside"), ("dir", "nested")] [] `with` [("nothing", Follows (InputPath []))]),
      ("2", relative [("path", "..")] [] `with` [("beside", LeadsTo "3")]),
      ("3", relative [("path", "./beside")] ["root"])
    ]
  where
    relative attrs parent = (treeOf (refOf (strings (("type", "path") : attrs)))) {nodeParent = Just (InputPath parent)}

-- ---------------------------------------------------------------------------
-- Generated graphs
-- ---------------------------------------------------------------------------

-- | A graph of a few nodes, which inputs share and which may lead back to
-- one another, but never to the root.
genGraph :: QC.Gen (Graph Int)
genGraph = genGraphOf 4 genName (LockedNode <$> genLocked <*> genOriginal <*> QC.arbitrary <*> QC.oneof [pure Nothing, Just <$> genPath genName] <*> pure Map.empty)

-- | Such a graph, given how many inputs a node has at most, what they are
-- called, and what a node is but for its inputs.
genGraphOf :: Int -> QC.Gen InputName -> QC.Gen (LockedNode Int) -> QC.Gen (Graph Int)
genGraphOf most named bare = do
  size <- QC.chooseInt (0, 6)
  let inputs = QC.chooseInt (0, most) >>= (`QC.vectorOf` ((,) <$> named <*> input))
      input = QC.frequency ([(2, LeadsTo <$> QC.chooseInt (1, size)) | size > 0] ++ [(1, Follows <$> genPath named)])
  Graph . Map.fromList <$> inputs <*> (Map.fromList . zip [1 ..] <$> QC.vectorOf size (with <$> bare <*> inputs))

-- | The lock file of such a graph.
genLockFile :: Int -> QC.Gen InputName -> QC.Gen (LockedNode Int) -> QC.Gen LockFile
genLockFile most named bare = lockOf <$> genGraphOf most named bare

-- | An input's name, of a few that make keys of one another, or any text.
genName :: QC.Gen InputName
genName = QC.frequency [(6, QC.elements ["a", "a_2", "a_2_2", "a_3", "b", "root", "root_2"]), (1, genText)]

genPath :: QC.Gen InputName -> QC.Gen InputPath
genPath named = InputPath <$> (QC.chooseInt (0, 3) >>= (`QC.vectorOf` named))

-- | Text with characters JSON escapes, and some past ASCII.
genText :: QC.Gen Text
genText = T.pack <$> QC.listOf (QC.elements "aZ0-_./ \"\\\n\t\DEL\1\233\8594\128512")

-- | A reference a lock file may lock: one of each scheme, and a relative
-- path, which may say that it is final, as a flake may write one.
genLocked :: QC.Gen FlakeRef
genLocked = do
  narHash <- QC.elements [hashA, hashB, ""]
  rev <- QC.elements [revA, revB]
  number <- AttrInt <$> QC.oneof [QC.arbitrary, pure maxBound]
  path <- TE.encodeUtf8 <$> genText
  dir <- QC.elements [[], strings [("dir", "sub/flake")]]
  final <- QC.elements [[], [("__final", AttrBool True)]]
  attrs <-
    QC.elements
      [ strings [("type", "github"), ("owner", "o"), ("repo", "r"), ("rev", rev), ("narHash", narHash)] ++ [("lastModified", number)],
        strings [("type", "gitlab"), ("owner", "o%2Fp"), ("repo", "r"), ("rev", rev), ("host", "example.org")],
        strings [("type", "sourcehut"), ("owner", "~o"), ("repo", "r"), ("rev", rev)],
        strings [("type", "git"), ("url", "https://example.org/r?a=b"), ("rev", rev), ("ref", "refs/heads/main")] ++ [("revCount", number), ("submodules", AttrBool True), ("shallow", AttrBool False)],
        strings [("type", "hg"), ("url", "https://example.org/r"), ("rev", rev)] ++ [("revCount", number)],
        strings [("type", "tarball"), ("url", "https://example.org/r.tar.gz"), ("narHash", narHash)],
        strings [("type", "file"), ("url", "https://example.org/r"), ("narHash", narHash)] ++ [("lastModified", number)],
        strings [("type", "path"), ("path", "/" <> path), ("narHash", narHash)] ++ [("lastModified", number)],
        strings [("type", "path"), ("path", "./" <> path)]
      ]
  pure (refOf (attrs ++ dir ++ final))

-- | A reference a flake may give.
genOriginal :: QC.Gen FlakeRef
genOriginal =
  QC.oneof
    [ QC.elements [refOf (strings [("type", "indirect"), ("id", "nixpkgs")]), refOf (strings [("type", "github"), ("owner", "o"), ("repo", "r"), ("ref", "main")])],
      genLocked
    ]

-- | The nodes of a graph that its root leads to.
reached :: Graph Int -> Set Int
reached (Graph root nodes) = go Set.empty (targets root)
  where
    go found pending = case pending of
      [] -> found
      node : rest
        | Set.member node found -> go found rest
        | otherwise -> go (Set.insert node found) (maybe [] (targets . nodeInputs) (Map.lookup node nodes) ++ rest)
    targets inputs = [node | LeadsTo node <- Map.elems inputs]

-- | A graph as another program may write it: on one line, its nodes under
-- keys of their own, with one no input leads to.
foreignBytes :: Graph Int -> ByteString
foreignBytes (Graph root nodes) =
  renderJson . JsonObject . Map.fromList $
    [ ("version", JsonInt 7),
      ("root", JsonString (key 0)),
      ("nodes", JsonObject (Map.fromList (("unused", JsonNull) : (key 0, JsonObject (inputsOf root)) : [(key identity, nodeJson node) | (identity, node) <- Map.toList nodes])))
    ]
  where
    key :: Int -> Text
    key identity = "node " <> T.pack (show (negate identity))
    inputsOf inputs = Map.singleton "inputs" (JsonObject (Map.map inputJson inputs))
    inputJson input = case input of
      LeadsTo identity -> JsonString (key identity)
      Follows path -> pathJson path
    pathJson (InputPath names) = JsonArray (map JsonString names)
    nodeJson node =
      JsonObject . Map.union (inputsOf (nodeInputs node)) . Map.fromList $
        [ ("locked", attrsJson (Map.delete "__final" (flakeRefAttrs (nodeLocked node)))),
          ("original", attrsJson (flakeRefAttrs (nodeOriginal node))),
          ("flake", JsonBool (nodeIsFlake node)),
          ("parent", maybe JsonNull pathJson (nodeParent node))
        ]

-- ---------------------------------------------------------------------------
-- Reading
-- ---------------------------------------------------------------------------

-- | What a lock file reads as, and what is refused.
testLockFileReading :: IO [Bool]
testLockFileReading = do
  putStrLn "flake/lock-file-reading"
  anyKeys <- quickCheckPasses (QC.forAll genGraph (\drawn -> readQuietly (foreignBytes drawn) QC.=== Right (lockOf drawn)))
  everyNode <- quickCheckPasses (QC.forAll genGraph (\drawn -> Map.size (lockNodes (lockOf drawn)) QC.=== Set.size (reached drawn)))
  sequence
    [ runTest "a project's lock file reads as its graph" $
        assertEqual "read" (Right (lockOf projectGraph)) (readQuietly projectBytes),
      runTest "relative inputs read with their parents, and an input that follows the root" $
        assertEqual "read" (Right (lockOf relativeGraph)) (readQuietly relativeBytes),
      runTest "a lock file holds each node its inputs lead to, once" everyNode,
      runTest "a graph reads the same whatever its keys, its layout and what nothing leads to" anyKeys,
      runTest "a node nothing leads to is not read" $
        assertEqual "read" (Right emptyLockFile) (readQuietly (document "7" "root" [("root", ""), ("a", "\"locked\":5")])),
      runTest "a root that is not there, or that has no inputs, has none" $
        assertEqual "read" (replicate 3 (Right emptyLockFile)) (map readQuietly [document "7" "root" [], "{\"version\":7,\"root\":\"root\"}", document "7" "x" [("x", "\"inputs\":null")]]),
      runTest "versions 5, 6 and 7 are read, and any other is refused" $
        assertEqual
          "refusals"
          ([unsupported "0", unsupported "4", Nothing, Nothing, Nothing, unsupported "8"], [unsupported "0", Just (typeError302 "number" "string"), Just "[json.exception.type_error.306] cannot use value() with array"])
          (map (\version -> refusal (document version "root" [])) ["0", "4", "5", "6", "7", "8"], map refusal ["{}", "{\"version\":\"7\"}", "[]"]),
      runTest "the attributes version 5 keeps beside a locked reference join it, in place of its own" $
        assertEqual
          "read"
          (Right (lockOf (graph [("a", LeadsTo "a")] [("a", (treeOf (github "o" "r" revA)) {nodeOriginal = refOf (strings [("type", "github"), ("owner", "o"), ("repo", "r")])})])))
          ( readQuietly . document "5" "root" $
              [ ("root", "\"inputs\":{\"a\":\"a\"}"),
                ("a", "\"info\":{\"lastModified\":1700000000,\"narHash\":\"" <> hashA <> "\"},\"locked\":{\"type\":\"github\",\"owner\":\"o\",\"repo\":\"r\",\"rev\":\"" <> revA <> "\",\"narHash\":\"" <> hashB <> "\"},\"original\":{\"type\":\"github\",\"owner\":\"o\",\"repo\":\"r\"}")
              ]
          ),
      runTest "a lock file of an older version is the one of the newest that locks the same" $
        let locking version = document version "root" [("root", "\"inputs\":{\"a\":\"a\"}"), ("a", "\"inputs\":{}," <> lockedPath)]
         in assertEqual "equal" [Right True, Right True] [(==) <$> readQuietly (locking older) <*> readQuietly (locking "7") | older <- ["5", "6"]],
      runTest "text that is no JSON is refused, naming the file" $
        assertEqual
          "refusals"
          [ Just "Could not parse 'flake.lock': [json.exception.parse_error.101] parse error at line 2, column 1: syntax error while parsing value - unexpected end of input; expected '[', '{', or a literal",
            Just "Could not parse 'flake.lock': [json.exception.parse_error.101] parse error at line 2, column 1: syntax error while parsing object key - unexpected end of input; expected string literal"
          ]
          (map refusal ["\n", "{\"nodes\":{\n"]),
      runTest "a root key that is no string, and nodes that are no object" $
        assertEqual
          "refusals"
          [Just (typeError302 "string" "null"), Just (typeError302 "string" "number"), Just "[json.exception.type_error.305] cannot use operator[] with a string argument with array"]
          (map refusal ["{\"version\":7}", "{\"version\":7,\"root\":1}", "{\"version\":7,\"root\":\"root\",\"nodes\":[]}"]),
      runTest "an input that leads to a missing node, to the root, or to no key" $
        assertEqual
          "refusals"
          [Just "lock file references missing node 'b'", Just "lock file contains cycle to root node", Just (typeError302 "string" "object"), Just (typeError302 "string" "number")]
          (map (\input -> refusal (document "7" "root" [("root", "\"inputs\":{\"a\":" <> input <> "}")])) ["\"b\"", "\"root\"", "{}", "[\"b\",1]"]),
      runTest "a control character in a name is escaped in a message" $
        assertEqual
          "refusals"
          [Just "lock file references missing node 'b\\u001b[2K\\u000ab'", Just "lock file references missing node '\\u007f\\u0085\233'"]
          (map (\key -> refusal (document "7" "root" [("root", "\"inputs\":{\"a\":\"" <> key <> "\"}")])) ["b\\u001b[2K\\nb", "\\u007f\\u0085\\u00e9"]),
      runTest "so is one in the name of an attribute, in a flake ID and in a ref" $
        assertEqual
          "refusals"
          [Just "input attribute 'a\\u001b' not supported by scheme 'path'", Just "'a\\u000ab' is not a valid flake ID", Just "invalid Git branch/tag name 'a\\u000ab'"]
          (map (refusal . holding . lockedAt) ["\"type\":\"path\",\"path\":\"/a\",\"a\\u001b\":1", "\"type\":\"indirect\",\"id\":\"a\\nb\"", "\"type\":\"git\",\"url\":\"https://h/r\",\"ref\":\"a\\nb\""]),
      runTest "a node with no reference, or with a member of the wrong type" $
        assertEqual
          "refusals"
          [ Just "attribute 'locked' missing in lock file",
            Just "attribute 'original' missing in lock file",
            Just "unsupported input attribute type in lock file",
            Just "'type' attribute to specify input scheme is required but not provided",
            Just (typeError302 "boolean" "string"),
            Just (typeError302 "array" "string"),
            Just (typeError302 "string" "null")
          ]
          ( map
              (refusal . holding)
              [ "",
                "\"locked\":{\"type\":\"path\",\"path\":\"/a\"}",
                "\"locked\":{\"type\":[]}",
                "\"locked\":{}",
                lockedPath <> ",\"flake\":\"no\"",
                lockedPath <> ",\"parent\":\"b\"",
                lockedPath <> ",\"parent\":[null]"
              ]
          ),
      runTest "the first refusal of a walk by name is the one given" $
        assertEqual
          "refusal"
          (Just "attribute 'locked' missing in lock file")
          (refusal (document "7" "root" [("root", "\"inputs\":{\"b\":5,\"a\":\"a\"}"), ("a", "")])),
      runTest "a node that is not locked is refused, naming its attributes" $
        assertEqual
          "refusals"
          [ unlocked "{\"path\":\"/a\",\"type\":\"path\"}",
            unlocked "{\"owner\":\"o\",\"repo\":\"r\",\"type\":\"github\"}",
            unlocked "{\"rev\":\"0000000000000000000000000000000000000000\",\"type\":\"git\",\"url\":\"https://h/r\"}",
            unlocked "{\"id\":\"nixpkgs\",\"type\":\"indirect\"}",
            unlocked "{\"type\":\"other\"}",
            unlocked "{\"type\":\"tarball\",\"url\":\"https://h/r\"}",
            unlocked "{\"type\":\"hg\",\"url\":\"https://h/r\"}"
          ]
          ( map
              (refusal . holding . lockedAt)
              [ "\"type\":\"path\",\"path\":\"/a\"",
                "\"type\":\"github\",\"owner\":\"o\",\"repo\":\"r\",\"dir\":\"d\"",
                "\"type\":\"git\",\"url\":\"https://h/r\",\"rev\":\"0000000000000000000000000000000000000000\"",
                "\"type\":\"indirect\",\"id\":\"nixpkgs\"",
                "\"type\":\"other\"",
                "\"type\":\"tarball\",\"url\":\"https://h/r\"",
                "\"type\":\"hg\",\"url\":\"https://h/r\""
              ]
          ),
      runTest "a path with a drive, or that starts with a backslash, is relative under POSIX rules alone, and one that starts with a slash under none" $
        assertEqual
          "refusals"
          [(if absolute then unlockedPath path else Nothing, unlockedPath path) | (path, absolute) <- [("C:\\\\a", False), ("\\\\a", False), ("/a", True)]]
          [ (refusalIn flakesOn members, refusalIn (flakesOn {icPathRules = WindowsPaths}) members)
          | path <- ["C:\\\\a", "\\\\a", "/a"],
            let members = holding (lockedAt ("\"type\":\"path\",\"path\":\"" <> path <> "\""))
          ],
      runTest "the path of a network share, or one relative to a drive, is refused on Windows alone" $
        assertEqual
          "refusals"
          [ (Nothing, Just "\"\\\\server\\share\" names a network share or a device, and a flake's path must be on a drive"),
            (unlockedPath "//server/share", Just "\"//server/share\" names a network share or a device, and a flake's path must be on a drive"),
            (Nothing, Just "path \"C:sub\" is relative to drive C:, and an input's path must be absolute or relative to the flake")
          ]
          [ (refusalIn flakesOn members, refusalIn (flakesOn {icPathRules = WindowsPaths}) members)
          | path <- ["\\\\\\\\server\\\\share", "//server/share", "C:sub"],
            let members = holding (lockedAt ("\"type\":\"path\",\"path\":\"" <> path <> "\""))
          ],
      runTest "a revision alone locks a forge's repository only where its archives are trusted" $
        assertEqual
          "refusals"
          [(Nothing, unlocked ("{\"owner\":\"o\",\"repo\":\"r\",\"rev\":\"" <> TE.decodeUtf8 revA <> "\",\"type\":\"github\"}")), (Nothing, Nothing)]
          [ (refusalIn flakesOn members, refusalIn (flakesOn {icForgeArchives = CheckForgeArchives}) members)
          | narHash <- ["", ",\"narHash\":\"" <> hashA <> "\""],
            let members = holding (lockedAt ("\"type\":\"github\",\"owner\":\"o\",\"repo\":\"r\",\"rev\":\"" <> revA <> "\"" <> narHash))
          ],
      runTest "a node only a NAR hash checks is read with a warning" $
        assertEqual
          "read"
          (Right 1, ["Lock file entry 'git+https://h/r?dir=d' is unlocked (e.g. lacks a Git revision) but is checked by NAR hash. This is not reproducible and will break after garbage collection or when shared."])
          (reads1 (reading (holding (lockedAt ("\"type\":\"git\",\"url\":\"https://h/r\",\"dir\":\"d\",\"narHash\":\"" <> hashA <> "\""))))),
      runTest "a locked reference that says it is final is refused" $
        assertEqual
          "refusal"
          (Just "Lock file entry '{\"__final\":true,\"path\":\"./a\",\"type\":\"path\"}' has the attribute '__final'")
          (refusal (holding (lockedAt "\"type\":\"path\",\"path\":\"./a\",\"__final\":true"))),
      runTest "a scheme behind the flakes feature needs it" $
        assertEqual
          "refusal"
          (Left "experimental Nix feature 'flakes' is disabled; add '--extra-experimental-features flakes' to enable it")
          (void (checked (readLockFile (InputContext noFeatures PosixPaths TrustForgeArchives) "flake.lock" projectBytes)))
    ]
  where
    unsupported version = Just ("lock file 'flake.lock' has unsupported version " <> version)
    typeError302 expected found = "[json.exception.type_error.302] type must be " <> expected <> ", but is " <> found
    refusalIn ctx = either Just (const Nothing) . checked . readLockFile ctx "flake.lock"
    unlockedPath path = unlocked ("{\"path\":\"" <> path <> "\",\"type\":\"path\"}")
    unlocked attrs = Just ("Lock file contains unlocked input '" <> attrs <> "'. Use '--allow-dirty-locks' to accept this lock file.")
    lockedAt attrs = "\"locked\":{" <> attrs <> "},\"original\":{\"type\":\"path\",\"path\":\"/a\"}"
    reads1 (outcome, warnings) = (Map.size . lockNodes <$> outcome, warnings)

-- ---------------------------------------------------------------------------
-- Writing
-- ---------------------------------------------------------------------------

-- | The bytes a lock file is written with, and the laws that tie them to
-- reading.
testLockFileWriting :: IO [Bool]
testLockFileWriting = do
  putStrLn "flake/lock-file-writing"
  writtenReads <- quickCheckPasses (QC.forAll genGraph (\drawn -> (readQuietly =<< renderLockFile (lockOf drawn)) QC.=== Right (lockOf drawn)))
  readWrites <- quickCheckPasses $ QC.forAll genGraph $ \drawn ->
    let written = renderLockFile (lockOf drawn)
     in (renderLockFile =<< readQuietly =<< written) QC.=== written
  sequence
    [ runTest "reading what was written gives the same graph" writtenReads,
      runTest "writing what was read gives the same bytes" readWrites,
      runTest "a project's lock file is written to the byte" $
        assertEqual "written" (Right projectBytes) (renderLockFile (lockOf projectGraph)),
      runTest "relative inputs are written with their parents, and a second input of a name under a number" $
        assertEqual "written" (Right relativeBytes) (renderLockFile (lockOf relativeGraph)),
      runTest "a flake with no inputs has a root with no members" $
        assertEqual
          "written"
          (Right "{\n  \"nodes\": {\n    \"root\": {}\n  },\n  \"root\": \"root\",\n  \"version\": 7\n}\n")
          (renderLockFile emptyLockFile),
      runTest "a key is the name of the input that first leads to its node, then the first number that makes a free one" $
        assertEqual
          "keys"
          (Map.fromList [("a", ("/1", ["a_2"])), ("a_2", ("/2", [])), ("a_2_2", ("/3", ["a_3"])), ("a_3", ("/4", [])), ("a_4", ("/5", [])), ("root_2", ("/6", ["a_4"]))])
          ( keysOf . lockOf $
              graph
                [("a", LeadsTo "1"), ("a_2", LeadsTo "3"), ("root", LeadsTo "6")]
                [ ("1", at "/1" `with` [("a", LeadsTo "2")]),
                  ("2", at "/2"),
                  ("3", at "/3" `with` [("a", LeadsTo "4")]),
                  ("4", at "/4"),
                  ("5", at "/5"),
                  ("6", at "/6" `with` [("a", LeadsTo "5")])
                ]
          )
          `andThen` assertEqual
            "keys, one of which another input's name takes"
            (Map.fromList [("a", ("/1", ["a_2", "b"])), ("a_2", ("/2", [])), ("a_3", ("/4", [])), ("b", ("/3", ["a_3"]))])
            ( keysOf . lockOf $
                graph
                  [("a", LeadsTo "1")]
                  [ ("1", at "/1" `with` [("a_2", LeadsTo "2"), ("b", LeadsTo "3")]),
                    ("2", at "/2"),
                    ("3", at "/3" `with` [("a", LeadsTo "4")]),
                    ("4", at "/4")
                  ]
            ),
      runTest "a node several inputs lead to is written once, and one that leads back to another is too" $
        assertEqual
          "keys"
          (Map.fromList [("a", ("/1", ["c"])), ("c", ("/2", ["a", "c"]))])
          ( keysOf . lockOf $
              graph
                [("a", LeadsTo "1"), ("b", LeadsTo "1"), ("d", LeadsTo "2")]
                [("1", at "/1" `with` [("c", LeadsTo "2")]), ("2", at "/2" `with` [("x", LeadsTo "1"), ("y", LeadsTo "2")])]
          ),
      runTest "nodes that are alike stay apart, and make another lock file than one that is shared" $
        let apart = lockOf (graph [("a", LeadsTo "1"), ("b", LeadsTo "2")] [("1", at "/1"), ("2", at "/1")])
            shared = lockOf (graph [("a", LeadsTo "1"), ("b", LeadsTo "1")] [("1", at "/1")])
         in assertEqual "keys" ["a", "b"] (Map.keys (keysOf apart))
              `andThen` assertEqual "keys" ["a"] (Map.keys (keysOf shared))
              `andThen` assertEqual "equal" False (apart == shared),
      runTest "a reference that is not UTF-8 is refused" $
        assertEqual
          "refusal"
          (Left "[json.exception.type_error.316] invalid UTF-8 byte at index 1: 0xFF")
          (renderLockFile (lockOf (graph [("a", LeadsTo "1")] [("1", at "/\255")])))
    ]
  where
    at path = treeOf (refOf (strings [("type", "path"), ("path", path), ("narHash", hashA)]))
    -- Each node's key, with its path and the keys its inputs lead to.
    keysOf lock = Map.fromList [(nodeKeyText key, (pathOf node, [nodeKeyText target | LeadsTo target <- Map.elems (nodeInputs node)])) | (key, node) <- Map.toList (lockNodes lock)]
    pathOf node = case Map.lookup "path" (inputAttrs (flakeInput (nodeLocked node))) of
      Just (AttrString path) -> path
      _ -> ""

-- ---------------------------------------------------------------------------
-- Finding a node
-- ---------------------------------------------------------------------------

-- | The node a path of inputs leads to.
testLockFileInputs :: IO [Bool]
testLockFileInputs = do
  putStrLn "flake/lock-file-inputs"
  leads <- quickCheckPasses (QC.checkCoverage (QC.forAll genGraph (\drawn -> QC.forAll (genPathIn drawn) (leadsWhereItsNamesDo (lockOf drawn)))))
  follows_ <- quickCheckPasses (QC.checkCoverage (QC.forAll genGraph (checksItsPaths . lockOf)))
  sequence
    [ runTest "a path leads where its names do, taken one at a time, and is refused where that follows a path twice" leads,
      runTest "a lock file checks where every path that is followed in it leads somewhere" follows_,
      runTest "a path leads from input to input, and no path to the root" $
        assertEqual
          "found"
          [Right (Just "root"), Right (Just "flake-utils"), Right (Just "systems")]
          (map (found project) [[], ["flake-utils"], ["flake-utils", "systems"]]),
      runTest "an input that follows a path leads where the path does" $
        assertEqual
          "found"
          [Right (Just "nixpkgs"), Right (Just "root"), Right (Just "beside")]
          [found project ["rust-overlay", "nixpkgs"], found nested ["beside", "nothing"], found nested ["beside", "nothing", "beside"]],
      runTest "a path through an input that follows goes on from where it leads" $
        assertEqual
          "found"
          [Right (Just "b"), Right (Just "c"), Right (Just "c")]
          (map (found chained) [["a"], ["a", "c"], ["d"]]),
      runTest "a path that leads nowhere is told from one that is there" $
        assertEqual
          "found"
          [Right Nothing, Right Nothing, Right Nothing, Right Nothing]
          (map (found chained) [["x"], ["b", "x"], ["b", "x", "c"], ["lost"]]),
      runTest "a cycle is refused, naming the paths of it alone" $
        assertEqual
          "found"
          [Left "follow cycle detected: [p -> q/r -> p]", Left "follow cycle detected: [p -> q/r -> p]", Left "follow cycle detected: [self -> self]"]
          (map (found cyclic) [["p"], ["into"], ["self"]]),
      runTest "a path followed a second time is refused, where the lookup would end too" $
        assertEqual
          "found"
          [Left "follow cycle detected: [b -> b]", Right (Just "b")]
          (map (found again) [["a", "back"], ["b", "back"]]),
      runTest "a lock file whose inputs follow a path to nowhere, or a cycle, does not check" $
        assertEqual
          "checked"
          [Right (), Right (), Left "input 'lost' follows a non-existent input 'b/x'", Left "follow cycle detected: [b -> a -> b]"]
          (map checkFollows [project, nested, chained, lockOf (graph [("a", follows ["b"]), ("b", follows ["a"])] [])])
    ]
  where
    project = lockOf projectGraph
    nested = lockOf relativeGraph
    found lock = fmap (fmap keyOf) . findInput lock . InputPath
    keyOf node = case node of
      FoundRoot -> "root"
      FoundNode key _ -> nodeKeyText key
    follows = Follows . InputPath
    chained =
      lockOf $
        graph
          [("a", follows ["b"]), ("b", LeadsTo "1"), ("d", follows ["a", "c"]), ("lost", follows ["b", "x"])]
          [("1", treeOf plainRef `with` [("c", LeadsTo "2")])]
    cyclic =
      lockOf $
        graph
          [("into", follows ["p"]), ("p", follows ["q", "r"]), ("q", LeadsTo "1"), ("self", follows ["self"])]
          [("1", treeOf plainRef `with` [("r", follows ["p"])])]
    again = lockOf (graph [("a", follows ["b"]), ("b", LeadsTo "1")] [("1", treeOf plainRef `with` [("back", follows ["b"])])])

-- | A path from input to input of a graph.  Where one of them follows a path,
-- the next is one of the root's, which may not be there.
genPathIn :: Graph Int -> QC.Gen InputPath
genPathIn (Graph root nodes) = InputPath <$> (QC.chooseInt (0, 4) >>= along root)
  where
    along :: Map InputName (NodeInput Int) -> Int -> QC.Gen [InputName]
    along inputs left
      | left == 0 || Map.null inputs = pure []
      | otherwise = do
          (name, input) <- QC.elements (Map.toList inputs)
          (name :) <$> along (below input) (left - 1)
    below input = case input of
      LeadsTo node -> maybe Map.empty nodeInputs (Map.lookup node nodes)
      Follows _ -> root

-- | Where a path leads, taken a name at a time.
data Walked
  = -- | To a node, by its key, or to the root.
    WalkedTo !(Maybe NodeKey)
  | WalkedNowhere
  | -- | It follows a path a second time.
    WalkedTwice
  deriving (Eq, Show)

-- | Take the names of a path from the root, those of a path that is followed in
-- the place of the names that led to it.
walked :: LockFile -> InputPath -> Walked
walked lock start@(InputPath path) = go (Set.singleton start) Nothing path
  where
    go met at names = case names of
      [] -> WalkedTo at
      name : rest -> case Map.lookup name (maybe (lockInputs lock) (maybe Map.empty nodeInputs . (`Map.lookup` lockNodes lock)) at) of
        Nothing -> WalkedNowhere
        Just (LeadsTo key) -> go met (Just key) rest
        Just (Follows target@(InputPath more))
          | Set.member target met -> WalkedTwice
          | otherwise -> go (Set.insert target met) Nothing (more ++ rest)

-- | Whether a path leads where 'walked' comes to.
leadsWhereItsNamesDo :: LockFile -> InputPath -> QC.Property
leadsWhereItsNamesDo lock path =
  QC.cover 10 (expected `notElem` [WalkedTo Nothing, WalkedNowhere, WalkedTwice]) "a node"
    . QC.cover 1 (expected == WalkedTwice) "a path followed twice"
    $ found QC.=== expected
  where
    expected = walked lock path
    found = case findInput lock path of
      Left _ -> WalkedTwice
      Right Nothing -> WalkedNowhere
      Right (Just FoundRoot) -> WalkedTo Nothing
      Right (Just (FoundNode key _)) -> WalkedTo (Just key)

-- | Whether a lock file is refused exactly where a path that an input follows
-- leads nowhere.
checksItsPaths :: LockFile -> QC.Property
checksItsPaths lock =
  QC.cover 5 (sound && not (null targets)) "paths that all lead somewhere" $
    either (const False) (const True) (checkFollows lock) QC.=== sound
  where
    targets = [target | inputs <- lockInputs lock : map nodeInputs (Map.elems (lockNodes lock)), Follows target <- Map.elems inputs]
    sound = all ((`notElem` [WalkedNowhere, WalkedTwice]) . walked lock) targets

-- ---------------------------------------------------------------------------
-- What changed
-- ---------------------------------------------------------------------------

-- | Whether a lock file may be written, and what changed from one to
-- another.
testLockFileChanges :: IO [Bool]
testLockFileChanges = do
  putStrLn "flake/lock-file-changes"
  same <- quickCheckPasses (QC.forAll genGraph (\drawn -> checked (lockFileDiff flakesOn (lockOf drawn) (lockOf drawn)) QC.=== Right ""))
  locked <- quickCheckPasses (QC.forAll genGraph (\drawn -> checked (unlockedInput flakesOn RefuseDirtyLocks (lockOf drawn)) QC.=== Right Nothing))
  sequence
    [ runTest "a lock file has not changed from itself" same,
      runTest "inputs added, removed and updated are shown in the order of their paths" $
        assertEqual
          "shown"
          ( Right . T.concat $
              [ "\8226 \ESC[31;1mRemoved input 'a'\ESC[0m\n",
                "\8226 \ESC[31;1mRemoved input 'a/b'\ESC[0m\n",
                "\8226 \ESC[1mUpdated input 'c':\ESC[0m\n    'github:o/r/" <> TE.decodeUtf8 revA <> "?narHash=" <> shownHash <> "' (2023-11-14)\n  \8594 'github:o/r/" <> TE.decodeUtf8 revB <> "?narHash=" <> shownHash <> "' (2023-11-14)\n",
                "\8226 \ESC[1mUpdated input 'c/d':\ESC[0m\n    follows 'a/b'\n  \8594 'path:./d'\n",
                "\8226 \ESC[32;1mAdded input 'c-e':\ESC[0m\n    follows 'c/d'\n"
              ]
          )
          (checked (lockFileDiff flakesOn before after)),
      runTest "a new lock file adds every input, one that is not locked by its URL alone" $
        assertEqual
          "shown"
          (Right "\8226 \ESC[32;1mAdded input 'work':\ESC[0m\n    'git+file:///work' (2018-06-26)\n")
          (checked (lockFileDiff flakesOn emptyLockFile (lockOf (graph [("work", LeadsTo "1")] [("1", treeOf changedWorkTree)])))),
      runTest "a control character in a name or a path is escaped" $
        assertEqual
          "shown"
          (Right "\8226 \ESC[32;1mAdded input 'a\\u000a\\u001b[8m':\ESC[0m\n    follows 'b\\u0007/c'\n")
          (checked (lockFileDiff flakesOn emptyLockFile (lockOf (graph [("a\n\ESC[8m", follows ["b\a", "c"])] [])))),
      runTest "a time past the signed range wraps to one before 1970" $
        assertEqual
          "shown"
          (Right "\8226 \ESC[32;1mAdded input 'a':\ESC[0m\n    'path:./r?lastModified=18446744073709551615' (1969-12-31)\n")
          (checked (lockFileDiff flakesOn emptyLockFile (lockOf (graph [("a", LeadsTo "1")] [("1", treeOf (refOf (("lastModified", AttrInt maxBound) : strings [("type", "path"), ("path", "./r")])))])))),
      runTest "a node's inputs are shown under the first path that leads to it" $
        let shared = lockOf (graph [("a", LeadsTo "1"), ("b", LeadsTo "1")] [("1", treeOf (relativeTo "./r") `with` [("x", follows ["b"])])])
         in assertEqual
              "shown"
              (Right (T.concat ["\8226 \ESC[32;1mAdded input '" <> path <> "':\ESC[0m\n    " <> input <> "\n" | (path, input) <- [("a", "'path:./r'"), ("a/x", "follows 'b'"), ("b", "'path:./r'")]]))
              (checked (lockFileDiff flakesOn emptyLockFile shared)),
      runTest "a node that is a flake no more, or of another original reference or parent, makes another lock file with no change to show" $
        let holdingNode node = lockOf (graph [("a", LeadsTo "1")] [("1", node)])
            flake = treeOf plainRef
         in assertEqual
              "compared"
              [(False, Right ""), (False, Right ""), (False, Right "")]
              [ (holdingNode flake == holdingNode other, checked (lockFileDiff flakesOn (holdingNode flake) (holdingNode other)))
              | other <- [flake {nodeIsFlake = False}, flake {nodeOriginal = relativeTo "./a"}, flake {nodeParent = Just (InputPath ["a"])}]
              ],
      runTest "a lock file of inputs that are locked or relative has none that is not" locked,
      runTest "an input that is not locked keeps a lock file from being written, unless a hash checks it and that is allowed" $
        assertEqual
          "unlocked"
          [(Right (Just loose), Right (Just loose)), (Right (Just changedWorkTree), Right Nothing), (Right Nothing, Right Nothing)]
          [ (checked (unlockedInput flakesOn RefuseDirtyLocks lock), checked (unlockedInput flakesOn AllowDirtyLocks lock))
          | ref <- [loose, changedWorkTree, relativeTo ".."],
            let lock = lockOf (graph [("a", LeadsTo "1")] [("1", treeOf plainRef `with` [("b", LeadsTo "2")]), ("2", treeOf ref)])
          ]
    ]
  where
    follows = Follows . InputPath
    relativeTo path = refOf (strings [("type", "path"), ("path", path)])
    loose = refOf (strings [("type", "git"), ("url", "https://h/r")])
    -- What a Git work tree with changes is locked at.
    changedWorkTree =
      refOf $
        ("lastModified", AttrInt 1530000000)
          : strings [("type", "git"), ("url", "file:///work"), ("narHash", hashA), ("dirtyRev", revA <> "-dirty"), ("dirtyShortRev", "aaaaaaa-dirty")]
    shownHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA%3D"
    before =
      lockOf $
        graph
          [("a", LeadsTo "1"), ("c", LeadsTo "3")]
          [("1", treeOf plainRef `with` [("b", LeadsTo "2")]), ("3", treeOf (github "o" "r" revA) `with` [("d", follows ["a", "b"]), ("same", LeadsTo "2")])]
    after =
      lockOf $
        graph
          [("c", LeadsTo "3"), ("c-e", follows ["c", "d"])]
          [("3", treeOf (github "o" "r" revB) `with` [("d", LeadsTo "4"), ("same", LeadsTo "2")]), ("4", treeOf (relativeTo "./d"))]
