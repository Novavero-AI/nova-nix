-- | Calling a flake: the value of its outputs, given where the flake is and
-- its lock file.
--
-- The value is lazy.  An input is fetched when its value is first needed,
-- and is fetched and called once however many flakes take it.  The lock
-- file says where each node is: in a tree fetched for that node, or, for a
-- relative path, in the tree of the flake that takes it.
--
-- A node that is known to be in a tree already is not fetched, and need not
-- be one that can be: an input that is not locked, or that was given in
-- place of the one the lock file has, is only where it was fetched to.
module Nix.Flake.Call
  ( FlakePlace (..),
    FlakeTree (..),
    withoutRevision,
    callFlake,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.Builtins (builtinFunction)
import Nix.ErrorText (escapedControls)
import Nix.Eval (MissingRevision (..), MonadEval (..), NixValue (..), Thunk, attrSetFromMap, deferApply, evalParsed, evaluated, fetchedTreeSet, inputStep, mkStr, sessionNames, storePathString)
import Nix.Eval.AllocSite (EnvSite (EnvRoot), SetSite (SetRoot))
import Nix.Eval.Builtin (builtinName)
import qualified Nix.Eval.Builtin as Builtin
import Nix.Eval.CData (cdataIO)
import Nix.Eval.CStatus (cInvariantViolated)
import Nix.Eval.Policy (PathRules (..), bytesComponents, lexicallyFrom)
import Nix.Eval.TreePath (TreePath, treePathText)
import Nix.Eval.Types (mkStrBytes, newScopeEnv)
import Nix.Fetch.Attrs (attrsJson)
import Nix.Fetch.Input (FetchedInput (..), Input (..), InputContext, inputRelativePath)
import Nix.Flake.Directory (flakeFileName)
import Nix.Flake.Lock (FoundNode (..), InputName, LockFile, LockedNode (..), NodeInput (..), NodeKey, findInput, inputPathText, lockInputs, lockNodes, nodeKeyText)
import Nix.Flake.Ref (FlakeRef (..))
import Nix.Host (currentHost)
import Nix.Json (renderJson)
import Nix.Parser (Parse (..), SourceOrigin (..), parseNixWithScope)
import Nix.Store.Path (StorePath, defaultStoreDir, storePathToText)

-- ---------------------------------------------------------------------------
-- Where a flake is
-- ---------------------------------------------------------------------------

-- | Where a flake is, or an input that is none.
data FlakePlace = FlakePlace
  { fpTree :: !FlakeTree,
    -- | Its directory in the tree.
    fpDirectory :: !TreePath
  }
  deriving (Eq, Show)

-- | A tree in the store.
data FlakeTree
  = -- | One that was fetched for an input.
    FetchedTree !FetchedInput
  | -- | One of which nothing is known but where it is.
    StoreTree !StorePath
  deriving (Eq, Show)

-- | The place of a flake that is not what its tree's revision holds, as one
-- whose lock file is out of date is not: the tree is of no revision.
withoutRevision :: FlakePlace -> FlakePlace
withoutRevision place = case fpTree place of
  FetchedTree fetched -> place {fpTree = FetchedTree fetched {fetchedInput = unrevised (fetchedInput fetched), fetchedUncounted = Nothing}}
  StoreTree _ -> place
  where
    unrevised input = input {inputAttrs = foldr Map.delete (inputAttrs input) ["rev", "revCount"]}

-- ---------------------------------------------------------------------------
-- The nodes of a lock file
-- ---------------------------------------------------------------------------

-- | A node as the expression that calls it takes it, each node by its name
-- there ('nodeName').
data CalledNode = CalledNode
  { cnLocation :: !Location,
    cnIsFlake :: !Bool,
    -- | The node each input leads to.
    cnInputs :: !(Map InputName Text)
  }

-- | Where a node is.
data Location = Location
  { -- | The node whose own tree it is in.
    loTree :: !Text,
    -- | What follows the path of that tree in the node's.
    loBelow :: !ByteString
  }

-- | A node's name to the expression that calls it: its key, or a name that
-- no key is for the flake the lock file is of.
nodeName :: FoundNode -> Text
nodeName node = case node of
  FoundRoot -> rootName
  FoundNode key _ -> nodeKeyText key

rootName :: Text
rootName = "root"

-- | Every node by its name, given the places that are known, or why the
-- lock file does not say where one is.
calledNodes :: InputContext -> FlakePlace -> Map NodeKey FlakePlace -> LockFile -> Either Text (Map Text CalledNode)
calledNodes ctx root places lock = do
  self <- calledNode FoundRoot True (lockInputs lock)
  others <- Map.traverseWithKey (\key node -> calledNode (FoundNode key node) (nodeIsFlake node) (nodeInputs node)) (lockNodes lock)
  pure (Map.insert rootName self (Map.mapKeysMonotonic nodeKeyText others))
  where
    calledNode node isFlake inputs = (`CalledNode` isFlake) <$> locationOf Set.empty node <*> traverse leadsTo inputs
    leadsTo input = case input of
      LeadsTo key -> pure (nodeKeyText key)
      Follows path -> nodeName <$> found path
    found path = findInput lock path >>= maybe (Left ("the lock file has no input '" <> inputPathText path <> "'")) Right

    -- Given the relative nodes on the way here, as a file may be written
    -- so that one is relative to itself.
    locationOf :: Set NodeKey -> FoundNode -> Either Text Location
    locationOf from node = case node of
      FoundRoot -> pure (placed (directoryOf root))
      FoundNode key locked
        | Just path <- inputRelativePath ctx (flakeInput (nodeLocked locked)) -> do
            Location tree above <- parentOf from key locked >>= locationOf (Set.insert key from)
            pure (Location tree (above <> below path <> below (writtenDirectory (nodeLocked locked))))
        | Just place <- Map.lookup key places -> pure (placed (directoryOf place))
        | otherwise -> pure (placed (writtenDirectory (nodeLocked locked)))
      where
        placed = Location (nodeName node) . below
        directoryOf = TE.encodeUtf8 . treePathText . fpDirectory
    parentOf from key locked
      | Set.member key from = Left ("the lock file's entry '" <> escapedControls (nodeKeyText key) <> "' is relative to itself")
      | otherwise = maybe (Left ("the lock file's entry '" <> escapedControls (nodeKeyText key) <> "' is relative to no flake")) found (nodeParent locked)

-- | The directory of its tree that a locked reference gives, spelled as it
-- is, which the flake sees in its own path.  Only one with a @..@ is spelled
-- anew, as that may not lead above the tree's root.
writtenDirectory :: FlakeRef -> ByteString
writtenDirectory ref
  | ".." `elem` names = BC.intercalate "/" (lexicallyFrom PosixPaths [] names)
  | otherwise = flakeSubdir ref
  where
    names = bytesComponents (flakeSubdir ref)

-- | A path below another, as what follows the other in the two joined.
below :: ByteString -> ByteString
below path
  | BS.null path = BS.empty
  | otherwise = "/" <> path

-- ---------------------------------------------------------------------------
-- Calling
-- ---------------------------------------------------------------------------

-- | The value of the flake at a place, given its lock file and the places
-- of the nodes that need no fetch.  A relative node is where its path leads
-- from its parent, whatever place it is given, so that a flake has one value
-- whether its lock file was just made or was there.
--
-- The value is what the flake's outputs function gives, with these over it:
-- what is known of the flake's tree, its own path as @outPath@, the values
-- of its inputs, and the outputs by themselves.  That of an input that is no
-- flake is what is known of its tree.
callFlake :: (MonadEval m) => FlakePlace -> Map NodeKey FlakePlace -> LockFile -> m NixValue
callFlake root places lock = do
  ctx <- inputStep pure
  called <- either throwEvalError pure (calledNodes ctx root places lock)
  nodes <- traverse calledNodeSet called >>= setOf
  self <- knownTree root
  others <- Map.traverseWithKey (\key node -> maybe (treeWhenNeeded (nodeLocked node)) knownTree (Map.lookup key places)) (lockNodes lock)
  trees <- setOf (Map.insert rootName self (Map.mapKeysMonotonic nodeKeyText others))
  importing <- builtinFunction Builtin.ImportInTree
  holding <- builtinFunction Builtin.PathInTree
  builtins <- traverse builtinFunction (Map.fromList [(builtinName builtin, builtin) | builtin <- [Builtin.IsFunction, Builtin.MapAttrs]]) >>= setOf
  let scope = Map.fromList [("nodes", nodes), ("trees", trees), ("importInTree", importing), ("pathInTree", holding), ("builtins", builtins)]
  env <- attrSetFromMap SetRoot scope >>= newScopeEnv EnvRoot Nothing
  interned <- sessionNames
  -- The source is a constant, so a parse failure is a defect in this module.
  case parseResult (parseNixWithScope currentHost interned (Map.keysSet scope) "/" (SourceFile "/flake-value.nix") flakeValueSource) of
    Right parsed -> evalParsed (pure env) parsed
    Left err -> cdataIO (cInvariantViolated "callFlake" ("the expression that calls a flake does not parse: " ++ show err))
  where
    knownTree place = case fpTree place of
      FetchedTree fetched -> fetchedTreeSet NoRevision fetched >>= evaluated
      StoreTree path -> evaluated (storePathString (storePathToText defaultStoreDir path)) >>= setOf . Map.singleton "outPath"
    treeWhenNeeded ref = evaluated (mkStrBytes (renderJson (attrsJson (inputAttrs (flakeInput ref))))) >>= deferApply (VBuiltin Builtin.FetchLocked [])

-- | A node as a set.
calledNodeSet :: (MonadEval m) => CalledNode -> m Thunk
calledNodeSet node = do
  leading <- traverse (evaluated . mkStr) (cnInputs node) >>= setOf
  members <- traverse evaluated (Map.fromList [("tree", mkStr (loTree location)), ("below", mkStrBytes (loBelow location)), ("isFlake", VBool (cnIsFlake node))])
  setOf (Map.insert "inputs" leading members)
  where
    location = cnLocation node

-- | The cell of a set whose attributes are defined nowhere in source.
setOf :: (MonadEval m) => Map Text Thunk -> m Thunk
setOf members = attrSetFromMap SetRoot members >>= evaluated . VAttrs

-- | The expression whose value a flake's is, over @nodes@, each node as
-- 'calledNodeSet' has it, and @trees@, what is known of the tree fetched
-- for each.  A node's path is held to its tree, and a flake's file is found
-- there as it is when the flake is opened
-- ('Nix.Eval.TreeFile.treeImport'), a lock file being as much a stranger's as
-- the tree.
--
-- A node's value is an attribute of a set, so that one that needs itself to
-- be made finds its own cell under evaluation and is refused as infinite
-- recursion.  An input that is taken as a flake and whose outputs are no
-- function fails the assertion, which upstream makes too, and which
-- @tryEval@ recovers from.
flakeValueSource :: ByteString
flakeValueSource =
  BC.unlines
    [ "let",
      "  called = builtins.mapAttrs (_: call) nodes;",
      "",
      "  call = node:",
      "    let",
      "      sourceInfo = trees.${node.tree};",
      "      outPath = pathInTree sourceInfo.outPath node.below;",
      "      source = sourceInfo // { inherit outPath sourceInfo; };",
      "      inputs = builtins.mapAttrs (_: name: called.${name}.value) node.inputs;",
      "      flake = importInTree sourceInfo.outPath (node.below + \"/" <> flakeFileName <> "\");",
      "      outputs = flake.outputs (inputs // { self = whole; });",
      "      whole = outputs // source // { inherit inputs outputs; _type = \"flake\"; };",
      "    in",
      "    { value = if node.isFlake then assert builtins.isFunction flake.outputs; whole else source; };",
      "in",
      "called.root.value"
    ]
