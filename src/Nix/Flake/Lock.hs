-- | A flake's lock file, @flake.lock@, as pure data: the graph of the
-- flakes and trees its inputs lead to, each at the reference that names one
-- tree for good.
--
-- The file names each node by a key, and a node's inputs name others by
-- theirs, or by a path of input names from the root, which the input
-- follows.  Upstream keeps none of the keys it reads: it writes a graph with
-- keys made from the names of the inputs that lead to each node.  A
-- t'LockFile' holds its nodes under the keys it is written with, so two are
-- equal exactly when the same file is written for both.
module Nix.Flake.Lock
  ( -- * Lock files
    lockFileName,
    LockFile,
    lockInputs,
    lockNodes,
    NodeKey,
    nodeKeyText,
    LockedNode (..),
    NodeInput (..),
    InputName,
    InputPath (..),
    inputPathText,

    -- * Making one
    emptyLockFile,
    unfoldLockFile,

    -- * Reading
    readLockFile,
  )
where

import Control.Monad (unless, when)
import Control.Monad.State.Strict (gets, lift, modify', runStateT, state)
import Data.ByteString (ByteString)
import Data.Int (Int32)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.ErrorText (escapedControls)
import Nix.Fetch.Attrs (attrsFromJson, attrsJsonText)
import Nix.Fetch.Input (Input (..), InputContext (..), finalAttr, inputLocked, inputNarHash, inputRelativePath, notFinalInput)
import Nix.Fetch.Url (Checked, bytesToTextLossy, refuse, warn)
import Nix.Flake.Ref (FlakeRef (..), flakeRefFromAttrs, flakeRefToString)
import Nix.Json (Json (..), documentVersion, jsonAsArray, jsonAsBool, jsonAsText, jsonItems, jsonMembers, parseJsonBytes, refusalText)

-- ---------------------------------------------------------------------------
-- Lock files
-- ---------------------------------------------------------------------------

-- | The name of a lock file, which is beside the @flake.nix@.
lockFileName :: Text
lockFileName = "flake.lock"

-- | A lock file: the inputs of its root, which is the flake it locks, and
-- every node they lead to.  Only 'unfoldLockFile' makes one, so a key it
-- holds is the key of one of its nodes, and each node is one an input leads
-- to.  Nodes may lead back to one another, though never to the root.
data LockFile = LockFile !(Map InputName (NodeInput NodeKey)) !(Map NodeKey (LockedNode NodeKey))
  deriving (Eq, Show)

-- | The root's inputs.
lockInputs :: LockFile -> Map InputName (NodeInput NodeKey)
lockInputs (LockFile inputs _) = inputs

-- | Every node but the root, by its key.
lockNodes :: LockFile -> Map NodeKey (LockedNode NodeKey)
lockNodes (LockFile _ nodes) = nodes

-- | The key a lock file is written with for one of its nodes.
newtype NodeKey = NodeKey Text
  deriving (Eq, Ord, Show)

-- | A key as the file has it.
nodeKeyText :: NodeKey -> Text
nodeKeyText (NodeKey key) = key

-- | A node other than the root, with what stands for each node its inputs
-- lead to: its key, in a t'LockFile'.
data LockedNode node = LockedNode
  { -- | The reference that is fetched.  One read from a file is locked, has a
    -- NAR hash, or is relative to its parent.  Every one in a t'LockFile' is
    -- final, and none says so.
    nodeLocked :: !FlakeRef,
    -- | The reference the flake gave, which 'nodeLocked' was made from.
    nodeOriginal :: !FlakeRef,
    -- | Whether it is a flake, and not only a tree.
    nodeIsFlake :: !Bool,
    -- | The node whose tree a relative path input is a path in.
    nodeParent :: !(Maybe InputPath),
    -- | Its own inputs, by name.
    nodeInputs :: !(Map InputName (NodeInput node))
  }
  deriving (Eq, Show)

-- | Where an input leads.
data NodeInput node
  = -- | To a node.
    LeadsTo !node
  | -- | To wherever the input at a path leads.
    Follows !InputPath
  deriving (Eq, Show)

-- | The name a flake gives one of its inputs.
type InputName = Text

-- | A path of input names from a lock file's root, each an input of the node
-- the ones before it lead to.  The empty path leads to the root.
newtype InputPath = InputPath [InputName]
  deriving (Eq, Ord, Show)

-- | An input path as a message shows it, its names joined by slashes.  The
-- names of a lock file are someone else's.
inputPathText :: InputPath -> Text
inputPathText (InputPath names) = T.intercalate "/" (map escapedControls names)

-- ---------------------------------------------------------------------------
-- Making one
-- ---------------------------------------------------------------------------

-- | The lock file of a flake with no inputs, which a flake with no lock file
-- is taken to have.
emptyLockFile :: LockFile
emptyLockFile = LockFile Map.empty Map.empty

-- | The lock file whose nodes unfold from seeds, given the root's inputs and
-- what each seed unfolds to.  Seeds of one identity lead to one node, which
-- is unfolded once, where the walk first meets it: a node before those its
-- inputs lead to, and the inputs of a node in the order of their names.  How
-- many nodes there are is for the identities to say: where each path is one of
-- its own, a graph whose nodes each lead twice to the next unfolds to twice as
-- many at every step.  A locked reference loses the mark that says it is
-- final, which the file does not have.
unfoldLockFile ::
  (Monad m, Ord identity) =>
  (seed -> identity) ->
  (seed -> m (LockedNode seed)) ->
  Map InputName (NodeInput seed) ->
  m LockFile
unfoldLockFile identity unfold rootInputs = do
  (inputs, walk) <- runStateT (follow rootInputs) (Walk Map.empty (Set.singleton rootKey) Map.empty Map.empty)
  pure (LockFile inputs (walkNodes walk))
  where
    follow = Map.traverseWithKey visit
    visit name input = case input of
      Follows path -> pure (Follows path)
      LeadsTo seed -> LeadsTo <$> (gets (Map.lookup (identity seed) . walkMet) >>= maybe (enter name seed) pure)
    enter name seed = do
      key <- state (meet name (identity seed))
      node <- lift (unfold seed)
      inputs <- follow (nodeInputs node)
      key <$ modify' (\walk -> walk {walkNodes = Map.insert key node {nodeLocked = notFinal (nodeLocked node), nodeInputs = inputs} (walkNodes walk)})
    notFinal ref = ref {flakeInput = notFinalInput (flakeInput ref)}

-- | What a walk over a graph has found so far.
data Walk identity = Walk
  { -- | The key of each node met.
    walkMet :: !(Map identity NodeKey),
    -- | Every key given out, the root's among them.
    walkTaken :: !(Set Text),
    -- | The number to try next for a name whose own key is taken.  Every
    -- lower one is taken as well.
    walkNumber :: !(Map InputName Int),
    -- | The nodes whose inputs have been walked.
    walkNodes :: !(Map NodeKey (LockedNode NodeKey))
  }

-- | The key of a node first met through an input: the input's name, or when
-- that is taken, the name with the first number from 2 that makes a key no
-- node has.
meet :: (Ord identity) => InputName -> identity -> Walk identity -> (NodeKey, Walk identity)
meet name identity walk
  | isTaken name = numbered (Map.findWithDefault 2 name (walkNumber walk))
  | otherwise = given name walk
  where
    isTaken key = Set.member key (walkTaken walk)
    numbered number
      | isTaken key = numbered (number + 1)
      | otherwise = given key walk {walkNumber = Map.insert name (number + 1) (walkNumber walk)}
      where
        key = name <> "_" <> T.pack (show number)
    given key after =
      ( NodeKey key,
        after {walkMet = Map.insert identity (NodeKey key) (walkMet after), walkTaken = Set.insert key (walkTaken after)}
      )

-- | The key a file is written with for its root.
rootKey :: Text
rootKey = "root"

-- ---------------------------------------------------------------------------
-- Reading
-- ---------------------------------------------------------------------------

-- | The members of a lock file, and of each of its nodes.
nodesMember, rootMember, inputsMember, lockedMember, infoMember, originalMember, flakeMember, parentMember :: Text
nodesMember = "nodes"
rootMember = "root"
inputsMember = "inputs"
lockedMember = "locked"
infoMember = "info"
originalMember = "original"
flakeMember = "flake"
parentMember = "parent"

-- | Read a lock file, named in a refusal as the caller shows it.  Only the
-- nodes the root's inputs lead to are read, in the order 'unfoldLockFile'
-- walks them, so a node nothing leads to may hold anything.  A node that is
-- neither locked nor relative is refused, or warned of where a NAR hash
-- checks it.
readLockFile :: InputContext -> Text -> ByteString -> Checked LockFile
readLockFile ctx shown bytes = do
  document <- either (refuse . cannotParse . refusalText) pure (parseJsonBytes bytes)
  version <- converted (documentVersion document)
  unless (version >= oldestVersion && version <= newestVersion) $
    refuse ("lock file '" <> shown <> "' has unsupported version " <> T.pack (show version))
  members <- converted (jsonMembers document)
  root <- converted (jsonAsText (Map.findWithDefault JsonNull rootMember members))
  nodes <- converted (jsonMembers (Map.findWithDefault JsonNull nodesMember members))
  let node key = maybe (refuse ("lock file references missing node '" <> escapedControls key <> "'")) (readNode ctx root) (Map.lookup key nodes)
  unfoldLockFile id (either refuse node) (maybe Map.empty (readInputs root) (Map.lookup root nodes))
  where
    cannotParse reason = "Could not parse '" <> shown <> "': " <> reason

-- | The versions of the format that are read, which are read alike but for
-- the attributes version 5 keeps beside a locked reference.
oldestVersion, newestVersion :: Int32
oldestVersion = 5
newestVersion = 7

-- | Where a node's input leads as the file has it: to the node of a key, or
-- nowhere, for the reason given, which refuses the file once the walk gets
-- there.
type WrittenKey = Either Text Text

-- | A node's inputs, given the root's key.  A path that is followed is an
-- array of names, and anything else is a node's key, which must not be the
-- root's.
readInputs :: Text -> Json -> Map InputName (NodeInput WrittenKey)
readInputs root = maybe Map.empty (Map.fromList . map (fmap readInput) . jsonItems) . foundMember inputsMember
  where
    readInput value = case value of
      JsonArray _ -> either (LeadsTo . Left) Follows (readPath value)
      _ -> LeadsTo (jsonAsText value >>= notRoot)
    notRoot key
      | key == root = Left "lock file contains cycle to root node"
      | otherwise = Right key

-- | A path of input names.
readPath :: Json -> Either Text InputPath
readPath value = InputPath <$> (jsonAsArray value >>= traverse jsonAsText)

-- | A node other than the root, given the root's key.
readNode :: InputContext -> Text -> Json -> Checked (LockedNode WrittenKey)
readNode ctx root node = do
  locked <- reference lockedMember (foundMember infoMember node)
  original <- reference originalMember Nothing
  isFlake <- maybe (pure True) (converted . jsonAsBool) (foundMember flakeMember node)
  parent <- maybe (pure Nothing) optionalPath (foundMember parentMember node)
  checkLocked ctx locked
  pure (LockedNode locked original isFlake parent (readInputs root node))
  where
    -- The attributes beside a reference take the place of its own.
    reference name beside = case foundMember name node of
      Nothing -> refuse ("attribute '" <> name <> "' missing in lock file")
      Just value -> do
        attrs <- attrsFromJson value
        over <- maybe (pure Map.empty) attrsFromJson beside
        flakeRefFromAttrs ctx (Map.union over attrs)
    optionalPath value = case value of
      JsonNull -> pure Nothing
      _ -> Just <$> converted (readPath value)

-- | Refuse a locked reference that is neither locked nor relative, or warn
-- of one that has a NAR hash.  An entry of a lock file is always final, and
-- one that says so itself is refused, since upstream writes none.
checkLocked :: InputContext -> FlakeRef -> Checked ()
checkLocked ctx ref = do
  settled <- lockedOrRelative ctx input
  unless settled $ do
    narHash <- inputNarHash (icFeatures ctx) (inputAttrs input)
    if isJust narHash
      then do
        shown <- bytesToTextLossy <$> flakeRefToString ctx ref
        warn ("Lock file entry '" <> shown <> "' is unlocked (e.g. lacks a Git revision) but is checked by NAR hash. This is not reproducible and will break after garbage collection or when shared.")
      else refuse ("Lock file contains unlocked input '" <> attrsJsonText (inputAttrs input) <> "'. Use '--allow-dirty-locks' to accept this lock file.")
  when (Map.member finalAttr (inputAttrs input)) $
    refuse ("Lock file entry '" <> attrsJsonText (inputAttrs input) <> "' has the attribute '" <> finalAttr <> "'")
  where
    input = flakeInput ref

-- | Whether an input may stand in a lock file as it is: it is locked, or it
-- is a path in the tree of its parent.
lockedOrRelative :: InputContext -> Input -> Checked Bool
lockedOrRelative ctx input = (|| isJust (inputRelativePath ctx input)) <$> inputLocked ctx input

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | A member of an object, where there is one.
foundMember :: Text -> Json -> Maybe Json
foundMember name value = case value of
  JsonObject members -> Map.lookup name members
  _ -> Nothing

-- | A conversion's result, or its refusal.
converted :: Either Text a -> Checked a
converted = either refuse pure
