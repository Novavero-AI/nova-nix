{-# LANGUAGE RankNTypes #-}

-- | Locking a flake: the lock file its inputs come to, from what its
-- @flake.nix@ says of them and the lock file it has.
--
-- An input keeps its entry while the flake still gives the reference the entry
-- was made from.  Nothing is fetched for it then, unless its flake has to be
-- read to know its inputs, which is done at the reference the entry is locked
-- at.  Any other input is locked anew: it is fetched, and its own inputs come
-- from its own lock file in the same way.  What a flake says of an input's
-- inputs takes the place of what the input's @flake.nix@ says of them, the
-- flake nearest to the root first, and the command line before all.
--
-- The lock file is unfolded from the root ('unfoldLockFile') by what each
-- input takes to lock, so an input's node comes before those of its own
-- inputs, and each input has a node to itself.  What is decided is pure, and
-- what it takes from outside is given, as t'Sources'.
module Nix.Flake.Lock.Walk
  ( -- * What is asked
    LockRequest (..),
    UpdatedInputs (..),
    UnlockedInputs (..),

    -- * What it takes
    Sources (..),
    SaidBy (..),
    Way,
    InputFlake (..),

    -- * Locking
    Locking (..),
    lockFlake,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (guard, unless, when)
import Control.Monad.State.Strict (StateT (..))
import Data.ByteString (ByteString)
import Data.Foldable (for_, traverse_)
import Data.List (tails)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.Fetch.Attrs (AttrValue (..))
import Nix.Fetch.Input (InputContext (..), Scheme (..), inputLocked, inputRelativePath, schemeName)
import Nix.Fetch.Url (Checked, bytesToTextLossy, runChecked)
import Nix.Flake.File (FlakeInput (..), InputSource (..))
import Nix.Flake.Lock (InputName, InputPath (..), LockFile, LockedNode (..), NodeInput (..), NodeKey, checkFollows, emptyLockFile, inputPathText, inputsByPath, lockInputs, lockNodes, unfoldLockFile)
import Nix.Flake.Ref (FlakeRef (..), canonicalFlakeRef, flakeRefFromAttrs, flakeRefToString)

-- ---------------------------------------------------------------------------
-- What is asked
-- ---------------------------------------------------------------------------

-- | What the command line asks of the inputs.
data LockRequest = LockRequest
  { -- | The references inputs are given in place of what any flake says, by
    -- the path of each input.
    lrOverrides :: !(Map (NonEmpty InputName) FlakeRef),
    lrUpdates :: !UpdatedInputs,
    lrUnlocked :: !UnlockedInputs
  }
  deriving (Eq, Show)

-- | The inputs of a flake that do not keep their entries.
data UpdatedInputs
  = -- | Those at the paths given.
    TheseInputs !(Set (NonEmpty InputName))
  | -- | Every one, as if the flake had no lock file.
    EveryInput
  deriving (Eq, Show)

-- | What becomes of an input that has to be locked anew and whose reference
-- names no one tree.
data UnlockedInputs
  = -- | It is locked at the tree the reference names now.
    LockUnlocked
  | -- | It is refused, as pure evaluation has to.
    RefuseUnlocked
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- What it takes
-- ---------------------------------------------------------------------------

-- | What locking takes from outside, a @place@ being where a flake or a tree
-- was fetched to.
data Sources m place = Sources
  { srcContext :: !InputContext,
    -- | The flake an input's reference names, and the reference it is locked
    -- at, once the registries that hold for who gives it have been
    -- consulted: every one for the command line, also where a flake's
    -- references are looked up in none.
    srcFlake :: !(SaidBy -> FlakeRef -> m (FlakeRef, InputFlake place)),
    -- | The flake at the reference an entry is locked at.  The entry is what
    -- a file has, so the reference may be one that cannot be fetched, as a
    -- relative path is.
    srcLocked :: !(FlakeRef -> m (InputFlake place)),
    -- | The flake a relative path leads to from the flake at a place, given
    -- that place, the path, and the reference it is the path of.  The path is
    -- as the reference has it, with any @..@, so whether it may leave the
    -- flake's tree is for this to say.
    srcBeside :: !(place -> ByteString -> FlakeRef -> m (InputFlake place)),
    -- | Refuse a relative path that leads out of the tree of the flake at a
    -- place, for an input that is no flake and is not read.
    srcTreeBeside :: !(place -> ByteString -> m ()),
    -- | The lock file of the flake at a place, empty where it has none.
    srcLockFile :: !(place -> m LockFile),
    -- | The tree of an input that is no flake: the reference it is locked at,
    -- and its place.
    srcTree :: !(FlakeRef -> m (FlakeRef, place)),
    srcWarn :: !(Text -> m ()),
    srcRefuse :: !(forall a. Text -> m a),
    -- | An action whose failure gains lines that say what was being done, the
    -- outermost first.  There is one for each flake on the way to an input, so
    -- they are for the failure alone to make.
    srcWithin :: !(forall a. [Text] -> m a -> m a)
  }

-- | Who says where an input comes from.
data SaidBy
  = SaidByCommandLine
  | -- | The flake at the end of a way from the root.
    SaidByFlake !Way
  deriving (Eq, Show)

-- | The way from the root to an input or its flake: a path with its last name
-- first, so that the paths of what is below one all share it.  A lock file
-- may be as deep as whoever wrote it likes.
type Way = [InputName]

-- | The path a way is.
wayPath :: Way -> InputPath
wayPath = InputPath . reverse

-- | A flake that was read for an input.
data InputFlake place = InputFlake
  { ifPlace :: !place,
    -- | What its @flake.nix@ says of its inputs.
    ifInputs :: !(Map InputName FlakeInput)
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- What is said of an input
-- ---------------------------------------------------------------------------

-- | Where an input comes from, and who says so.
data Statement place = Statement
  { -- | Nothing for the flake the registries know by the input's name.  A
    -- path the input follows starts at the root.
    stSource :: !(Maybe InputSource),
    stBy :: !SaidBy,
    -- | The place of the flake that says it, or of the root for the command
    -- line: where a relative path starts.
    stPlace :: !place
  }

-- | An input as the flake that has it declares it.
data Declared place = Declared
  { dcStatement :: !(Statement place),
    dcIsFlake :: !Bool
  }

-- | What is said, by the command line and the flakes above, of an input and
-- of the inputs below it.  Of two, the left one's word stands.
data Override place = Override
  { ovStatement :: !(Maybe (Statement place)),
    ovBelow :: !(Overrides place)
  }

type Overrides place = Map InputName (Override place)

instance Semigroup (Override place) where
  Override said inputs <> Override other more = Override (said <|> other) (over inputs more)

-- | The first overrides, and the second where the first say nothing.
over :: Overrides place -> Overrides place -> Overrides place
over = Map.unionWith (<>)

-- | The overrides of the command line, given the place of the root.
commandLineOverrides :: place -> Map (NonEmpty InputName) FlakeRef -> Overrides place
commandLineOverrides place = Map.foldrWithKey (\path ref -> over (at path ref)) Map.empty
  where
    at (name :| names) ref = Map.singleton name $ case nonEmpty names of
      Nothing -> Override (Just (Statement (Just (FromReference ref)) SaidByCommandLine place)) Map.empty
      Just deeper -> Override Nothing (at deeper ref)

-- | What a flake says of an input, given the way to it and its place.  It
-- names what an input follows by a path from itself.
statement :: Way -> place -> FlakeInput -> Statement place
statement way place input = Statement (fromRoot <$> fiSource input) (SaidByFlake way) place
  where
    fromRoot source = case source of
      FromInput target -> FromInput (wayPath way <> target)
      FromReference ref -> FromReference ref

-- | What a flake says of the inputs of its inputs, given the way to it and its
-- place.
declaredOverrides :: Way -> place -> Map InputName FlakeInput -> Overrides place
declaredOverrides way place = Map.map (Override Nothing . Map.map override . fiOverrides)
  where
    override input = Override (statement way place input <$ fiSource input) (Map.map override (fiOverrides input))

-- ---------------------------------------------------------------------------
-- A flake in the graph
-- ---------------------------------------------------------------------------

-- | A flake whose inputs are to be locked.
data Level place = Level
  { lvWay :: !Way,
    lvInputs :: !(Map InputName (Declared place)),
    -- | What is said of its inputs over what it declares.
    lvOverrides :: !(Overrides place),
    -- | The place of the flake that was read last on the way here.  It is
    -- this one, unless its inputs are known from its entry alone, and then
    -- none of them is read from there ('startsElsewhere').
    lvPlace :: !place,
    lvHeld :: !Held,
    -- | The references of the flakes above that are being locked anew.
    lvAnew :: ![FlakeRef]
  }

-- | What a lock file has for the inputs of a flake.
data Held = Held
  { hdLock :: !LockFile,
    hdInputs :: !(Map InputName (NodeInput NodeKey)),
    -- | The path of the flake the lock file is of, from which the paths in
    -- it start.
    hdPath :: !InputPath,
    hdStanding :: !Standing,
    -- | The entries on the way here, which none below may lead back to.
    hdAbove :: !(Set NodeKey)
  }

-- | Whether the flake was read whose inputs a lock file has.
data Standing
  = -- | It was not, so its entries, and those below them, are taken as they
    -- stand.  One may be out of date: an input may follow another there
    -- because a flake above once said so.
    Settled
  | -- | It was.  Where one of its inputs has an entry whose own input follows
    -- another, what is said now has to account for that, or the flake of the
    -- entry is read too.
    Unsettled
  deriving (Eq)

-- | What a flake's own lock file has for its inputs, given the way to it.
heldBy :: Way -> LockFile -> Held
heldBy way lock = Held lock (lockInputs lock) (wayPath way) Unsettled Set.empty

-- | The level of a flake that was read, over what is said of its inputs from
-- above.
readLevel :: Way -> place -> Map InputName FlakeInput -> Overrides place -> Held -> [FlakeRef] -> Level place
readLevel way place inputs above =
  Level way (Map.map declared inputs) (above `over` declaredOverrides way place inputs) place
  where
    declared input = Declared (statement way place input) (fiIsFlake input)

-- | The level of a flake that keeps its entry and is not read: its inputs
-- are those the entry has, each from the reference its own entry was made
-- from.
heldLevel :: Way -> place -> Overrides place -> Held -> [FlakeRef] -> Level place
heldLevel way place above held = Level way (Map.mapMaybe declared (hdInputs held)) above place held
  where
    declared input = case input of
      Follows target -> Just (Declared (said (FromInput (hdPath held <> target))) True)
      LeadsTo key -> (\node -> Declared (said (FromReference (nodeOriginal node))) (nodeIsFlake node)) <$> Map.lookup key (lockNodes (hdLock held))
    said source = Statement (Just source) (SaidByFlake way) place

-- ---------------------------------------------------------------------------
-- Locking
-- ---------------------------------------------------------------------------

-- | An input that is to have a node, and what its node is made from.
data Pending place = Pending
  { pnName :: !InputName,
    -- | The level it is an input of.
    pnLevel :: !(Level place),
    pnDeclared :: !(Declared place),
    -- | What counts of all that is said of it.
    pnStatement :: !(Statement place),
    -- | What is said of its inputs from above.
    pnOverrides :: !(Overrides place),
    -- | The entry the lock file has for it.
    pnEntry :: !(Maybe (NodeKey, LockedNode NodeKey))
  }

pnWay :: Pending place -> Way
pnWay pending = pnName pending : lvWay (pnLevel pending)

-- | The path of an input as the command line asks for one.
pnPath :: Pending place -> NonEmpty InputName
pnPath pending = NonEmpty.reverse (pnName pending :| lvWay (pnLevel pending))

-- | What locking came to.
data Locking place = Locking
  { lkLock :: !LockFile,
    -- | Where each node was fetched to, of those that were.
    lkPlaces :: !(Map NodeKey place)
  }
  deriving (Eq, Show)

-- | Lock a flake, given its place, what its @flake.nix@ says of its inputs,
-- and the lock file whose entries they may keep, which is the empty one where
-- every input is to be locked anew.
lockFlake :: (Monad m) => Sources m place -> LockRequest -> place -> Map InputName FlakeInput -> LockFile -> m (Locking place)
lockFlake sources request place inputs held = do
  rootInputs <- enter sources (readLevel [] place inputs (commandLineOverrides place (lrOverrides request)) (heldBy [] kept) [])
  (lock, places) <- runStateT (unfoldLockFile pnWay locked rootInputs) Map.empty
  let nodes = [(path, key) | (path, LeadsTo (key, _)) <- inputsByPath lock]
  checked sources (unmatched (srcContext sources) request (Set.fromList (map fst nodes))) >>= traverse_ (srcWarn sources)
  either (srcRefuse sources) pure (checkFollows lock)
  pure (Locking lock (Map.fromList [(key, at) | (path, key) <- nodes, Just at <- [Map.lookup path places]]))
  where
    kept = case lrUpdates request of
      EveryInput -> emptyLockFile
      TheseInputs _ -> held
    -- The places of the inputs locked so far are all there is to remember.
    locked pending = StateT $ \places -> do
      (node, at) <- whileLocking sources (pnWay pending) (lockInput sources request pending)
      pure (node, maybe id (Map.insert (wayPath (pnWay pending))) at places)

-- | The inputs of a level: what each follows, or what it takes to lock it.
-- What is said of an input the flake has not is warned of.
enter :: (Monad m) => Sources m place -> Level place -> m (Map InputName (NodeInput (Pending place)))
enter sources level = do
  for_ stray $ \name ->
    srcWarn sources ("input '" <> inputPathText (wayPath (lvWay level)) <> "' has an override for a non-existent input '" <> inputPathText (InputPath [name]) <> "'")
  pure (Map.mapWithKey input (lvInputs level))
  where
    stray = [name | (name, override) <- Map.toList (lvOverrides level), isJust (ovStatement override), Map.notMember name (lvInputs level)]
    input name declared = case stSource said of
      Just (FromInput target) -> Follows target
      _ -> LeadsTo (Pending name level declared said (maybe Map.empty ovBelow override) (entry name))
      where
        override = Map.lookup name (lvOverrides level)
        said = fromMaybe (dcStatement declared) (override >>= ovStatement)
    entry name = case Map.lookup name (hdInputs held) of
      Just (LeadsTo key) -> (,) key <$> Map.lookup key (lockNodes (hdLock held))
      _ -> Nothing
    held = lvHeld level

-- | The node of an input, with what it takes to lock each of its own, and
-- the place it was fetched to, if it was.
lockInput :: (Monad m) => Sources m place -> LockRequest -> Pending place -> m (LockedNode (Pending place), Maybe place)
lockInput sources request pending = do
  ref <- checked sources (statedReference ctx pending)
  case keptEntry ctx request pending ref of
    Just entry -> keepEntry sources request pending ref entry
    Nothing -> lockAnew sources request pending ref
  where
    ctx = srcContext sources

-- | The reference an input is to come from.  One of which nothing is said is
-- looked up in the registries by its name.
statedReference :: InputContext -> Pending place -> Checked FlakeRef
statedReference ctx pending = case stSource (pnStatement pending) of
  Just (FromReference ref) -> pure ref
  _ -> flakeRefFromAttrs ctx (Map.map (AttrString . TE.encodeUtf8) (Map.fromList [("type", schemeName SchemeIndirect), ("id", pnName pending)]))

-- | The entry an input keeps, if it does: one made from the reference it is
-- still given, and for a relative path one that starts at the same flake
-- ('startsAt'), where the command line asks nothing else of it.
keptEntry :: InputContext -> LockRequest -> Pending place -> FlakeRef -> Maybe (NodeKey, LockedNode NodeKey)
keptEntry ctx request pending ref = do
  entry <- pnEntry pending
  guard (stBy (pnStatement pending) /= SaidByCommandLine && Set.notMember (pnPath pending) (updatedPaths request))
  guard (canonicalFlakeRef (nodeOriginal (snd entry)) == canonicalFlakeRef ref)
  guard (maybe (isNothing (nodeParent (snd entry))) (startsAt (lvHeld (pnLevel pending)) (snd entry)) (parentOf ctx pending ref))
  pure entry

-- | Whether the relative path of an entry starts at the flake at a path from
-- the root.  An input's own lock file names the flake by a path from that
-- input, which may be the path of another flake from the root, so an entry of
-- one is never said to.
startsAt :: Held -> LockedNode key -> InputPath -> Bool
startsAt held node path = hdPath held == InputPath [] && nodeParent node == Just path

-- | The flake a relative path starts at, which its node names.
parentOf :: InputContext -> Pending place -> FlakeRef -> Maybe InputPath
parentOf ctx pending ref = case stBy (pnStatement pending) of
  SaidByFlake way | isRelative ctx ref -> Just (wayPath way)
  _ -> Nothing

isRelative :: InputContext -> FlakeRef -> Bool
isRelative ctx = isJust . relativePath ctx

-- | The path of a reference that is relative to the flake that gives it.
relativePath :: InputContext -> FlakeRef -> Maybe ByteString
relativePath ctx = inputRelativePath ctx . flakeInput

-- | The node of an input that keeps its entry.  Its inputs are those its
-- entry has, unless its flake has to be read to know them.
--
-- What a flake that is not read says of the inputs of its inputs is not known.
-- That matters where a flake above gives one of those inputs another
-- reference, as by @inputs.a.inputs.b.inputs.c.url@: what @b@ says of the
-- inputs of @c@ is lost while @b@ keeps its entry.  Upstream comes to the
-- same.
keepEntry :: (Monad m) => Sources m place -> LockRequest -> Pending place -> FlakeRef -> (NodeKey, LockedNode NodeKey) -> m (LockedNode (Pending place), Maybe place)
keepEntry sources request pending ref (key, node)
  | Set.member key (hdAbove held) =
      srcRefuse sources ("the lock file's entry for the input '" <> inputPathText (wayPath way) <> "' leads back to itself")
  | mustRead = do
      flake <- case relativePath (srcContext sources) ref of
        Just relative -> srcBeside sources (stPlace (pnStatement pending)) relative ref
        Nothing -> srcLocked sources (nodeLocked node)
      withInputs (Just (ifPlace flake)) (readLevel way (ifPlace flake) (ifInputs flake) (pnOverrides pending) (heldBelow Unsettled) (lvAnew level))
  | otherwise = withInputs Nothing (heldLevel way (lvPlace level) (pnOverrides pending) (heldBelow Settled) (lvAnew level))
  where
    way = pnWay pending
    level = pnLevel pending
    held = lvHeld level
    heldBelow standing = held {hdInputs = nodeInputs node, hdStanding = standing, hdAbove = Set.insert key (hdAbove held)}
    withInputs place next = (\inputs -> (node {nodeInputs = inputs}, place)) <$> enter sources next
    -- An entry does not say what an input was before it followed another, or
    -- was given a relative path, so where nothing said since does that, only
    -- the flake can tell.  Below a flake that was not read this has been
    -- asked, and nothing of it was so.
    mustRead =
      updatedBelow (pnPath pending) (updatedPaths request)
        || (hdStanding held == Unsettled && (any unexplained (Map.toList (nodeInputs node)) || startsElsewhere (srcContext sources) held way (pnOverrides pending) (key, node)))
    unexplained (name, input) = case input of
      Follows _ -> isNothing (Map.lookup name (pnOverrides pending) >>= ovStatement)
      LeadsTo _ -> False

-- | Whether an entry, given the way to it, has a relative input at any depth
-- that does not start at its own flake ('startsAt'), though nothing said from
-- above gives it another reference.  A flake above once gave the path, or
-- still does, or the entry is of an input's own lock file.  Upstream looks for
-- such an input beside the flake it read last, and may lock what is not there
-- when the lock file is used.  One of an own lock file counts too where a
-- flake above is known to give it a path, as it is not kept for that either.
--
-- The flake such an input is of has to be read, and so has each on the way
-- there, as no entry holds what a flake says of the inputs of its inputs.
-- That something is said of an input on the way changes nothing about that.
startsElsewhere :: InputContext -> Held -> Way -> Overrides place -> (NodeKey, LockedNode NodeKey) -> Bool
startsElsewhere ctx held = go (hdAbove held)
  where
    go above way said (key, node) =
      or
        [ (isRelative ctx (nodeOriginal input) && maybe (not (startsAt held input (wayPath way))) givenPath (override >>= ovStatement))
            -- An entry that leads back to one above it is asked where it
            -- starts as any other, and followed no further.
            || (Set.notMember next onTheWay && go onTheWay (name : way) (maybe Map.empty ovBelow override) (next, input))
        | (name, LeadsTo next) <- Map.toList (nodeInputs node),
          let override = Map.lookup name said,
          Just input <- [Map.lookup next (lockNodes (hdLock held))]
        ]
      where
        onTheWay = Set.insert key above
    givenPath statementAbove = hdPath held /= InputPath [] && isPath (stSource statementAbove)
    isPath source = case source of
      Just (FromReference ref) -> isRelative ctx ref
      _ -> False

-- | The inputs asked for by their paths that are to be updated.
updatedPaths :: LockRequest -> Set (NonEmpty InputName)
updatedPaths request = case lrUpdates request of
  EveryInput -> Set.empty
  TheseInputs paths -> paths

-- | Whether an input below the one at a path is to be updated.  In the order
-- of paths, those below one come right after it.
updatedBelow :: NonEmpty InputName -> Set (NonEmpty InputName) -> Bool
updatedBelow path = maybe False (NonEmpty.toList path `NonEmpty.isPrefixOf`) . Set.lookupGT path

-- | The node of an input that is locked anew.  An entry made for the command
-- line's reference is given the flake's own as the original, so that it is
-- kept from then on, unless the flake's is a relative path or it gives none.
lockAnew :: (Monad m) => Sources m place -> LockRequest -> Pending place -> FlakeRef -> m (LockedNode (Pending place), Maybe place)
lockAnew sources request pending ref = do
  when (lrUnlocked request == RefuseUnlocked && not relative) $ do
    locked <- checked sources (inputLocked ctx (flakeInput ref))
    unless locked $ srcRefuse sources ("cannot update unlocked flake input '" <> inputPathText (wayPath way) <> "' in pure mode")
  if dcIsFlake (pnDeclared pending) then lockFlakeInput else lockTree
  where
    ctx = srcContext sources
    way = pnWay pending
    said = pnStatement pending
    level = pnLevel pending
    relative = isRelative ctx ref
    node locked = LockedNode locked original (dcIsFlake (pnDeclared pending)) (parentOf ctx pending ref)
    original = case (stBy said, stSource (dcStatement (pnDeclared pending))) of
      (SaidByCommandLine, Just (FromReference own)) -> own
      _ -> ref
    lockTree = case relativePath ctx ref of
      Just from -> (node ref Map.empty, Nothing) <$ srcTreeBeside sources (stPlace said) from
      Nothing -> (\(locked, place) -> (node locked Map.empty, Just place)) <$> srcTree sources ref
    lockFlakeInput = do
      (locked, flake) <- case relativePath ctx ref of
        Just from -> (,) ref <$> srcBeside sources (stPlace said) from ref
        Nothing -> srcFlake sources (stBy said) ref
      when (ref `elem` lvAnew level) $
        checked sources (flakeRefToString ctx ref) >>= \shown -> srcRefuse sources ("found circular import of flake '" <> bytesToTextLossy shown <> "'")
      own <- srcLockFile sources (ifPlace flake)
      inputs <- enter sources (readLevel way (ifPlace flake) (ifInputs flake) (pnOverrides pending) (heldBy way own) (ref : lvAnew level))
      pure (node locked inputs, Just (ifPlace flake))

-- | What the command line asks of inputs that have no node of their own at
-- the end, given the paths of those that do.
unmatched :: InputContext -> LockRequest -> Set InputPath -> Checked [Text]
unmatched ctx request nodes = (++ updates) <$> overrides
  where
    overrides = traverse override [(path, ref) | (names, ref) <- Map.toList (lrOverrides request), Just path <- [missing names]]
    updates = ["'" <> inputPathText path <> "' does not match any input of this flake" | Just path <- map missing (Set.toList (updatedPaths request))]
    override (path, ref) = do
      shown <- flakeRefToString ctx ref
      pure ("the flag '--override-input " <> inputPathText path <> " " <> bytesToTextLossy shown <> "' does not match any input")
    missing names
      | Set.member path nodes = Nothing
      | otherwise = Just path
      where
        path = InputPath (NonEmpty.toList names)

-- ---------------------------------------------------------------------------
-- Effects
-- ---------------------------------------------------------------------------

-- | Name an input, given the way to it, and those it is an input of, in what
-- fails.
whileLocking :: Sources m place -> Way -> m a -> m a
whileLocking sources way =
  srcWithin sources ["while updating the flake input '" <> inputPathText (wayPath to) <> "'" | to@(_ : _) <- reverse (tails way)]

-- | A checked step's result, its warnings given and its refusal raised.
checked :: (Monad m) => Sources m place -> Checked a -> m a
checked sources step = traverse_ (srcWarn sources) warnings >> either (srcRefuse sources) pure outcome
  where
    (outcome, warnings) = runChecked step
