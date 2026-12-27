{-# LANGUAGE LambdaCase #-}

-- | Make a change to a PC, or take it back.
--
-- A change is made whole or not at all.  The record says what is under way
-- before anything is changed, and the record that says it is done replaces it
-- in one step.  A run that fails takes back its own steps, the last first,
-- and a run that was stopped, by a crash or by the user, leaves them to the
-- next one, which takes them back the same way ('undoChange').  Nothing is
-- ever carried on with: there is one direction to go in, from any point.
--
-- == What is on the disk before what
--
-- The order below holds through a loss of power as well as a stopped run, and
-- each function of a t'Machine' says what it flushes:
--
-- 1. The record with the change in it, before anything else the change
--    makes.  So a name that keeps a file of the user's is always written
--    down before it is made.
-- 2. Each file of the user's that the change replaces, under the name that
--    keeps it, before the first step.
-- 3. The contents of a file nova-nix writes, before it is renamed to its
--    path.
-- 4. The registry, before the record that says the change is done.
--
-- The programs that run are told after that record, since nothing bounds how
-- long they take to answer: a run that is stopped meanwhile has made its
-- change.
--
-- == Somebody else's changes
--
-- A step is made only where the item still is in the state the step starts
-- from, and is taken back only where the item is in the state the step left.
-- An item in any other state was changed by somebody else, and stays.  Between
-- the look and the change another program can still write the same item:
-- Windows has no call that does both, for a registry value or for a path.
--
-- After a stop, an item in neither state may be one that the change never
-- reached.  Steps are made in order, so a later one that was made shows that
-- it did.  Where none does, what is there is taken to be the user's own, and
-- nova-nix does not come to hold it.
module Nix.Pc.Run
  ( -- * The PC
    Machine (..),
    KeptAs (..),
    Purpose (..),

    -- * Comparing
    compareNow,

    -- * Making a change
    Next (..),
    Outcome (..),
    applyChange,
    leftBehind,

    -- * Taking a change back
    Undoing (..),
    Ending (..),
    undoChange,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (filterM, foldM, unless, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError, withExceptT)
import Control.Monad.Trans (lift)
import Data.Either (fromRight)
import Data.Foldable (for_, toList, traverse_)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Traversable (mapAccumM)
import Nix.Pc.Compare (Comparison (..), HandChanges, compareFound, editedPath, fileClaims, valueClaims, wantedEntries)
import Nix.Pc.PathList (Variables, inverseEdit)
import Nix.Pc.Plan (About (..), Item (..), Plan, itemText)
import Nix.Pc.ProfilePath (ProfilePath, foldersAbove, pathText)
import Nix.Pc.Registry (RegistryPlace, RegistryValue, enclosingKeys, mouseArea, movesMouse, pathPlace, variableName)
import Nix.Pc.State (Container (..), ContentHash, FileState (..), GenerationMade, Held (..), HeldFile (..), HeldPath (..), HeldValue (..), KeptName, OriginalFile (..), Pending (..), State (..), Step (..), fileContents, heldItems, itemContainers, stepItems)
import Nix.Profile.Generation (GenerationNumber)

-- ---------------------------------------------------------------------------
-- The PC
-- ---------------------------------------------------------------------------

-- | What a run does to a PC, one effect at a time, each of which happens or
-- does not.  One that cannot be done answers why.
data Machine m = Machine
  { -- | The contents of the file at a path, if there is one.  Anything else
    -- there, a folder or a link, is a refusal.
    fileAt :: !(ProfilePath -> ExceptT Text m (Maybe ContentHash)),
    -- | Put a new file with these contents at a path, in place of any that is
    -- there, in one step.  Its contents are flushed first.
    placeFile :: !(ContentHash -> ProfilePath -> ExceptT Text m ()),
    -- | Remove the file at a path.
    deleteFile :: !(ProfilePath -> ExceptT Text m ()),
    -- | Give the file at a path a second name, which keeps nothing yet, and
    -- flush it.
    keepFile :: !(ProfilePath -> KeptName -> ExceptT Text m ()),
    -- | The contents of the file that a name keeps, if it keeps one.
    contentsUnder :: !(KeptName -> ExceptT Text m (Maybe ContentHash)),
    -- | What a name keeps, beside the file at a path.
    keptFile :: !(KeptName -> ProfilePath -> ExceptT Text m KeptAs),
    -- | Rename a kept file to a path, in place of any that is there, in one
    -- step.
    returnFile :: !(KeptName -> ProfilePath -> ExceptT Text m ()),
    -- | Remove a name that keeps a file.  The file goes only with its last
    -- name.
    dropKept :: !(KeptName -> ExceptT Text m ()),
    -- | The registry value at a place, if there is one.
    valueAt :: !(RegistryPlace -> ExceptT Text m (Maybe RegistryValue)),
    -- | Set the registry value at a place, or remove it.
    setValue :: !(RegistryPlace -> Maybe RegistryValue -> ExceptT Text m ()),
    -- | The variables that can be put in an entry of a @PATH@.
    variablesNow :: !(m Variables),
    -- | Flush the user's registry to the disk.
    flushRegistry :: !(ExceptT Text m ()),
    -- | Whether a key or folder is there.  A file in the place of a folder is
    -- a refusal.
    containerThere :: !(Container -> ExceptT Text m Bool),
    -- | Make a key or folder in one that is there.
    makeContainer :: !(Container -> ExceptT Text m ()),
    -- | Remove a key or folder, if it is there and has nothing in it.
    removeIfEmpty :: !(Container -> ExceptT Text m ()),
    -- | Replace the record in one step, with the new one flushed first.
    writeState :: !(State -> ExceptT Text m ()),
    -- | Tell running programs that these areas of the settings changed, one
    -- after the other, and put in force what no program does.
    announce :: !([Text] -> m ())
  }

-- | What a name keeps, beside the file at a path.
data KeptAs
  = -- | Nothing: there is no such name.
    KeepsNothing
  | -- | The very file at the path.
    KeepsSameFile
  | -- | Another file, or there is none at the path.
    KeepsAnother
  deriving (Eq, Show)

-- | What a run is for.
data Purpose
  = -- | To look at a PC and at its record, and to change nothing.
    ToLook
  | -- | To change it.
    ToChange
  | -- | To go back on changes that are recorded.  Where there is no record
    -- there are none, and nothing is made.
    ToGoBack
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Comparing
-- ---------------------------------------------------------------------------

-- | Compare a plan with the PC as it is.
compareNow :: (Monad m) => Machine m -> HandChanges -> State -> Plan ContentHash -> m Comparison
compareNow machine hand state plan = do
  files <- Map.traverseWithKey (looked fileInFolders) (fileClaims held plan)
  values <- Map.traverseWithKey (looked (valueAt machine)) (valueClaims held plan)
  path <-
    if null entries && null (heldPath held)
      then pure (Right Nothing)
      else runExceptT (valueAt machine pathPlace)
  variables <- variablesNow machine
  pure (compareFound hand state variables files values entries path)
  where
    held = stateHeld state
    entries = wantedEntries plan
    looked look item claim = (,) claim <$> runExceptT (look item)
    fileInFolders path = do
      for_ (inTheWay path) $ \other ->
        throwError ("it cannot be there together with " <> pathText other <> ", which nova-nix holds; it takes two switches, the first to a plan with neither")
      traverse_ (containerThere machine) (itemContainers (FileItem path))
      fileAt machine path
    -- The held file that a path is inside, or one that is inside the path.
    inTheWay path = find (`Map.member` heldFiles held) (foldersAbove path) <|> Map.lookup path heldInside
    heldInside = Map.fromList [(folder, file) | file <- Map.keys (heldFiles held), folder <- foldersAbove file]

-- ---------------------------------------------------------------------------
-- Making a change
-- ---------------------------------------------------------------------------

-- | What a change leads to.
data Next = Next
  { nextComparison :: !Comparison,
    -- | The generation that is then in force.
    nextCurrent :: !(Maybe GenerationNumber),
    -- | The generations there then are.
    nextGenerations :: ![GenerationMade]
  }
  deriving (Eq, Show)

-- | What became of a change.
data Outcome
  = -- | Nothing was changed, for this reason.
    NotBegun !Text
  | -- | It is made, and this is the record.  The names still keep files that
    -- nothing gives back: the user put the first contents of each back, and
    -- the kept file was changed since.
    Changed !State ![KeptName]
  | -- | It failed, for this reason, and was taken back.
    Undone !Text !Undoing
  deriving (Eq, Show)

-- | Make a change, given the record, which has none under way.
--
-- The record with the change in it is written first, then every file that the
-- change replaces gets the name that keeps it, and only then is the first
-- step made.  A run stopped after the record leaves names that the record
-- lists, or none.  Were the names made first, a run stopped before the record
-- would leave some that nothing lists, and a later run could remove them only
-- because it does not know them.  In either order each file is kept, and that
-- is on the disk, before anything takes its place.
applyChange :: (Monad m) => Machine m -> State -> Next -> m Outcome
applyChange machine state (Next comparison current generations) =
  runExceptT begin >>= \case
    Left why -> pure (NotBegun why)
    Right (under, pending) ->
      runExceptT (change under pending) >>= \case
        Left why -> Undone why <$> undoChange machine under pending
        Right after -> do
          staying <- filterM staysKept (Map.toAscList (comparedRedundant comparison))
          tell machine steps
          pure (Changed after (map fst staying))
  where
    steps = comparedSteps comparison
    held = comparedHeld comparison
    begin = do
      missing <- filterM (fmap not . containerThere machine) (toList (containersOf (concatMap stepItems steps)))
      let pending = Pending steps (Set.fromList missing)
          under = state {stateRun = stateRun state + 1, statePending = Just pending}
      record machine under
      pure (under, pending)
    change under pending = do
      traverse_ (keepReplaced machine) steps
      traverse_ (makeStep machine) steps
      made <- lift (tidy machine held (stateMade state <> pendingMade pending))
      flushed machine
      let after = under {stateCurrent = current, stateGenerations = generations, stateHeld = held, stateMade = made, statePending = Nothing}
      after <$ record machine after
    -- The change is made, and a file with these contents is at the path, so
    -- the name is one too many, unless its file has other contents by now.
    staysKept (name, contents) = fmap (fromRight True) . runExceptT $ do
      found <- contentsUnder machine name
      if found == Just contents then False <$ dropKept machine name else pure (isJust found)

-- | Keep the user's file that a step replaces, and hold that it is the file
-- the comparison read.
keepReplaced :: (Monad m) => Machine m -> Step -> ExceptT Text m ()
keepReplaced machine step = case step of
  FileStep path (TheirFile name contents) _ -> naming step (keepAs machine path name contents)
  _ -> pure ()

-- | Give the file at a path a name that keeps it, and hold that it has these
-- contents.
keepAs :: (Monad m) => Machine m -> ProfilePath -> KeptName -> ContentHash -> ExceptT Text m ()
keepAs machine path name contents = do
  keepFile machine path name
  found <- contentsUnder machine name
  unless (found == Just contents) (throwError changedMeanwhile)

makeStep :: (Monad m) => Machine m -> Step -> ExceptT Text m ()
makeStep machine step = naming step $ do
  makeContainers machine New step
  move machine step Old New

-- | Take a step's item from one of its states to the other: look that it is in
-- the one, right before it is written, and that it reads back as the other.
move :: (Monad m) => Machine m -> Step -> Side -> Side -> ExceptT Text m ()
move machine step from to = do
  holdsAt from changedMeanwhile
  put machine to step
  holdsAt to notAsWritten
  where
    holdsAt side refusal = do
      found <- position machine step
      unless (found == At side) (throwError refusal)

changedMeanwhile, notAsWritten :: Text
changedMeanwhile = "another program changed it meanwhile"
notAsWritten = "it does not read back as it was written"

-- | Say in a refusal which item it is about.
naming :: (Monad m) => Step -> ExceptT Text m a -> ExceptT Text m a
naming step = withExceptT ((stepText <> ": ") <>)
  where
    stepText = case step of
      FileStep path _ _ -> itemText (FileItem path)
      ValueStep place _ _ _ -> itemText (ValueItem place)
      PathStep {} -> "the user's PATH"

-- ---------------------------------------------------------------------------
-- The states of a step
-- ---------------------------------------------------------------------------

-- | Which of a step's two states.
data Side = Old | New
  deriving (Eq, Show)

-- | Where an item is, beside a step: in one of its states or in neither.
data Position = At !Side | Elsewhere
  deriving (Eq, Show)

position :: (Monad m) => Machine m -> Step -> ExceptT Text m Position
position machine step = case step of
  FileStep path old new -> beside (fileContents old) (fileContents new) <$> fileAt machine path
  ValueStep place old new _ -> beside old new <$> valueAt machine place
  PathStep old new _ -> beside old new <$> valueAt machine pathPlace
  where
    beside old new now
      | now == old = At Old
      | now == new = At New
      | otherwise = Elsewhere

-- | A step's state on a side.
onSide :: Side -> state -> state -> state
onSide Old old _ = old
onSide New _ new = new

-- | Put an item into one of its step's states, in keys and folders that are
-- there.
put :: (Monad m) => Machine m -> Side -> Step -> ExceptT Text m ()
put machine side step = case step of
  FileStep path old new -> case onSide side old new of
    NoFile -> deleteFile machine path
    OurFile contents -> placeFile machine contents path
    TheirFile name _ -> returnFile machine name path
  ValueStep place old new _ -> setValue machine place (onSide side old new)
  PathStep old new _ -> setValue machine pathPlace (onSide side old new)

-- | Make the keys and folders that an item is in and that are not there,
-- unless there is nothing to put in them.
makeContainers :: (Monad m) => Machine m -> Side -> Step -> ExceptT Text m ()
makeContainers machine side step = unless leavesNothing $
  for_ (concatMap itemContainers (stepItems step)) $ \container -> do
    there <- containerThere machine container
    unless there (makeContainer machine container)
  where
    leavesNothing = case step of
      FileStep _ old new -> onSide side old new == NoFile
      ValueStep _ old new _ -> isNothing (onSide side old new)
      PathStep old new _ -> isNothing (onSide side old new)

-- | What the items are in, the outermost first.
containersOf :: [Item] -> Set Container
containersOf = Set.fromList . concatMap itemContainers

-- | The keys and folders that nova-nix made and could not remove yet: nothing
-- that it holds is in them.
leftBehind :: State -> Set Container
leftBehind state = stateMade state `Set.difference` containersOf (heldItems (stateHeld state))

-- | Remove each of the keys and folders nova-nix made that no held item is in
-- any more, if it is empty, the innermost first, and answer those that are
-- still nova-nix's to remove.  An empty folder that a program works in cannot
-- be removed, which is no reason to give up a change: it stays among them, and
-- so does what it is in, for a later run.
tidy :: (Monad m) => Machine m -> Held -> Set Container -> m (Set Container)
tidy machine held made = (needed <>) . Set.intersection unneeded <$> foldM removing Set.empty (Set.toDescList unneeded)
  where
    (needed, unneeded) = Set.partition (`Set.member` containersOf (heldItems held)) made
    removing stuck container
      | container `Set.member` stuck = pure stuck
      | otherwise = either (const (stuck <> Set.fromList (container : around container))) (const stuck) <$> runExceptT (removeIfEmpty machine container)
    around container = case container of
      KeyContainer key -> map KeyContainer (enclosingKeys key)
      FolderContainer path -> map FolderContainer (foldersAbove path)

-- | Replace the record, or say that it is the record that failed.
record :: (Monad m) => Machine m -> State -> ExceptT Text m ()
record machine = withExceptT ("nova-nix's record could not be written: " <>) . writeState machine

-- | Flush the registry, or say that this is what failed.
flushed :: (Monad m) => Machine m -> ExceptT Text m ()
flushed = withExceptT ("the registry could not be put on the disk: " <>) . flushRegistry

-- | Tell the programs that run what the steps set, the user's variables last.
-- Told of the variables while a new theme is in the registry and not yet
-- announced, the taskbar gives its text the new colour, and then its
-- background keeps the old one when the theme is announced.
tell :: (Monad m) => Machine m -> [Step] -> m ()
tell machine steps = announce machine (toList others <> toList variables)
  where
    (variables, others) = Set.partition (== environmentArea) (foldMap areas steps)
    areas step = case step of
      FileStep {} -> Set.empty
      ValueStep place _ _ about -> Set.fromList ([environmentArea | isJust (variableName place)] <> [mouseArea | movesMouse place] <> toList (aboutArea about))
      PathStep {} -> Set.singleton environmentArea

-- | The word that tells programs that the user's variables changed.
environmentArea :: Text
environmentArea = "Environment"

-- ---------------------------------------------------------------------------
-- Taking a change back
-- ---------------------------------------------------------------------------

-- | What taking a change back came to.
data Undoing = Undoing
  { -- | The record as it is now.  The change is still in it where part of it
    -- could not be taken back, for the next run to try again.
    undoingState :: !State,
    -- | What became of each step, in the order they were taken back.
    undoingEndings :: ![(Step, Ending)],
    -- | What kept the record from being brought up to date, if something did.
    undoingFailure :: !(Maybe Text)
  }
  deriving (Eq, Show)

-- | What became of a step that was taken back.
data Ending
  = -- | The old state was put back.
    PutBack
  | -- | The step had not been made.
    NeverMade
  | -- | Somebody else changed the item since, and it stays as it is.  A file
    -- the step replaced is under this name.
    LeftToOthers !(Maybe KeptName)
  | -- | It could not be put back, for this reason.
    NotPutBack !Text
  deriving (Eq, Show)

-- | Take back the change under way in the record, as far as it was made.  It
-- may be stopped and begun again at any point.
undoChange :: (Monad m) => Machine m -> State -> Pending -> m Undoing
undoChange machine under pending = do
  undone <- snd <$> mapAccumM undoNext PerhapsReached (reverse steps)
  let endings = zip (reverse steps) (map fst undone)
      held = foldl' (flip snd) (stateHeld under) undone
  finished <- runExceptT (finish endings held)
  tell machine steps
  pure $ case finished of
    Left why -> Undoing under endings (Just why)
    Right after -> Undoing after endings Nothing
  where
    steps = pendingSteps pending
    undoNext reached step = do
      undone <- undoStep machine (stateHeld under) reached step
      pure (if fst undone == PutBack then SurelyReached else reached, undone)
    finish endings held = do
      made <- if whole then lift (tidy machine held (stateMade under <> pendingMade pending)) else pure (stateMade under)
      flushed machine
      -- What is held is recorded in any case: a step that is taken back shows
      -- the next run no longer that the change reached those before it.
      let after = under {stateHeld = held, stateMade = made, statePending = if whole then Nothing else Just pending}
      after <$ record machine after
      where
        whole = null [() | (_, NotPutBack _) <- endings]

-- | Whether a change reached a step, as the later ones say.
data Reached = PerhapsReached | SurelyReached

-- | Take back one step, given what is held, and say how what is held then
-- differs.  It differs only for an item that somebody else changed after the
-- step: what was there first stays recorded, so that it can still be given
-- back.
undoStep :: (Monad m) => Machine m -> Held -> Reached -> Step -> m (Ending, Held -> Held)
undoStep machine held reached step = either (\why -> (NotPutBack why, id)) id <$> runExceptT (naming step undo)
  where
    undo =
      position machine step >>= \case
        At Old -> forgetKept *> neverMade
        At New -> case step of
          -- The step takes a path only from a file that a name keeps.  With
          -- none kept, somebody else wrote the same contents.
          FileStep path old@(TheirFile name _) new -> do
            replaced <- keptFile machine name path
            if replaced == KeepsAnother then putBack else undoOthersFile machine reached path old new
          _ -> putBack
        Elsewhere -> case step of
          FileStep path old new -> undoOthersFile machine reached path old new
          ValueStep place old new about -> pure (LeftToOthers Nothing, maybe id (holdValue place old about) (ifReached new))
          PathStep old _ edit -> do
            now <- valueAt machine pathPlace
            variables <- lift (variablesNow machine)
            case editedPath variables (maybe old pathBefore (heldPath held)) (inverseEdit edit) now of
              Nothing -> pure (LeftToOthers Nothing, id)
              Just value
                | value == now -> pure (NeverMade, id)
                | otherwise -> do
                    setValue machine pathPlace value
                    found <- valueAt machine pathPlace
                    unless (found == value) (throwError notAsWritten)
                    pure (PutBack, id)
    -- The step gives a file back only by renaming it, so where no name keeps
    -- the file any more, the step was made and somebody else wrote the path.
    neverMade = case step of
      FileStep path _ (TheirFile name _) -> do
        kept <- stillKept machine name path
        pure (if kept == KeepsAnother then (NeverMade, id) else (LeftToOthers Nothing, released path))
      _ -> pure (NeverMade, id)
    putBack = do
      keepReturned
      makeContainers machine Old step
      (PutBack, id) <$ move machine step New Old
    ifReached new = case reached of
      SurelyReached -> new
      PerhapsReached -> Nothing
    holdValue place old about new holding =
      holding {heldValues = Map.insertWith (\_ already -> already) place (HeldValue old new about) (heldValues holding)}
    -- The user's file is at its path, so it needs no second name.  Where
    -- another file with the same contents is there, the user's own goes back.
    forgetKept = case step of
      FileStep path (TheirFile name _) _ ->
        keptFile machine name path >>= \case
          KeepsNothing -> pure ()
          KeepsSameFile -> dropKept machine name
          KeepsAnother -> returnFile machine name path
      _ -> pure ()
    -- The step gave the user's file back, so it is kept again before the
    -- path is written.
    keepReturned = case step of
      FileStep path _ (TheirFile name contents) ->
        keptFile machine name path >>= \case
          KeepsNothing -> keepAs machine path name contents
          _ -> pure ()
      _ -> pure ()

-- | Take back a step whose path somebody else wrote.  The names that keep the
-- user's files say whether the step was made: it took the path from a file it
-- kept, and gave the path the file that a name kept.  Where there was no file,
-- no name says it.
undoOthersFile :: (Monad m) => Machine m -> Reached -> ProfilePath -> FileState -> FileState -> ExceptT Text m (Ending, Held -> Held)
undoOthersFile machine reached path old new = do
  replaced <- maybe (pure KeepsAnother) (\name -> stillKept machine name path) oldName
  case (replaced, new) of
    (KeepsAnother, OurFile written) -> pure (left, if theirsAlone then id else hold written)
    (KeepsAnother, TheirFile name _) -> do
      kept <- stillKept machine name path
      pure (left, if kept == KeepsAnother then id else released path)
    (KeepsAnother, NoFile) -> pure (left, id)
    -- The path still had the user's own file when the user changed it.
    _ -> pure (NeverMade, id)
  where
    left = LeftToOthers oldName
    theirsAlone = case (old, reached) of
      (NoFile, PerhapsReached) -> True
      _ -> False
    oldName = case old of
      TheirFile name _ -> Just name
      _ -> Nothing
    hold written holding =
      holding {heldFiles = Map.insertWith firstOriginal path (HeldFile original written) (heldFiles holding)}
    -- What was there first is what is held already, unless that was the file
    -- at the path, which the step's name keeps now.
    firstOriginal replacing already = case already of
      HeldFile OriginalInPlace _ -> replacing
      _ -> already
    original = case old of
      TheirFile name contents -> OriginalKept name contents
      _ -> NoOriginal

-- | What a name keeps, which is removed where it is a second name of the file
-- at the path.
stillKept :: (Monad m) => Machine m -> KeptName -> ProfilePath -> ExceptT Text m KeptAs
stillKept machine name path = do
  kept <- keptFile machine name path
  when (kept == KeepsSameFile) (dropKept machine name)
  pure kept

-- | Hold a file no longer: it was given back.
released :: ProfilePath -> Held -> Held
released path held = held {heldFiles = Map.delete path (heldFiles held)}
