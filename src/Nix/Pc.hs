{-# LANGUAGE LambdaCase #-}

-- | @nova-nix pc@: the signed-in user's own settings, brought to a plan and
-- given back.  Each switch to a plan makes a generation, and a rollback goes
-- to the plan of an earlier one.
--
-- A command reaches the PC, its record and its output through a t'Session'
-- alone.  It first takes back what a run that was stopped left, then compares
-- the plan with the PC, and changes something only when it can change all of
-- it.
module Nix.Pc
  ( -- * What a command works on
    Session (..),

    -- * Reading a plan
    planFromJson,

    -- * The commands
    showPlan,
    switchTo,
    rollBack,
    showGenerations,
    giveBack,
  )
where

import Control.Exception (displayException)
import Control.Monad (unless)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (find)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Hash (sha256Hex)
import Nix.Json (parseJsonBytes, refusalText)
import Nix.Pc.Compare (Comparison (..), HandChanges (..), LeftBecause (..))
import Nix.Pc.Plan (FileSource (..), Item, Plan (..), readPlan)
import Nix.Pc.Report (counted, generationLines, leftLine, madeLines, numberText, stepLines, undoingLines)
import Nix.Pc.Run (Machine (..), Next (..), Outcome (..), Undoing (..), applyChange, compareNow, undoChange)
import Nix.Pc.State (ContentHash (..), GenerationMade (..), KeptName, State (..), heldItems)
import Nix.Profile.Generation (EpochSeconds, GenerationNumber (..))
import System.IO.Error (tryIOError)

-- ---------------------------------------------------------------------------
-- What a command works on
-- ---------------------------------------------------------------------------

-- | A PC that no other run changes meanwhile, what nova-nix records of it, and
-- where a command says what it does.
data Session m = Session
  { sessionMachine :: !(Machine m),
    -- | The name of the account whose settings these are.
    sessionAccount :: !Text,
    -- | The record, or why it cannot be read.
    sessionState :: !(m (Either Text State)),
    -- | Keep the contents of a file that a plan sets, and answer their hash.
    sessionKeep :: !(ByteString -> m ContentHash),
    -- | Keep the plan of a generation.
    sessionSavePlan :: !(GenerationNumber -> Plan ContentHash -> m ()),
    -- | The plan of a generation, if it is there, or why it cannot be read.
    sessionPlanOf :: !(GenerationNumber -> m (Either Text (Maybe (Plan ContentHash)))),
    -- | Where a name keeps a file of the user's.
    sessionKeptAt :: !(KeptName -> Text),
    sessionTime :: !(m EpochSeconds),
    -- | Say these lines to the user.
    sessionSay :: !([Text] -> m ())
  }

say :: (Monad m) => Session m -> [Text] -> ExceptT Text m ()
say session = lift . sessionSay session

-- | The PC, with a word to the user before the programs that run are told of a
-- change: each window is waited for, and nothing bounds the wait for them all.
machineOf :: (Monad m) => Session m -> Machine m
machineOf session = machine {announce = \areas -> unless (null areas) (sessionSay session [waiting]) *> announce machine areas}
  where
    machine = sessionMachine session
    waiting = "telling the programs that run; each window that is slow to answer can hold this up for a second"

-- ---------------------------------------------------------------------------
-- Reading a plan
-- ---------------------------------------------------------------------------

-- | The plan that an evaluation printed as JSON, with the contents of its
-- files, or why it cannot be read.
planFromJson :: ByteString -> IO (Either Text (Plan ByteString))
planFromJson json = runExceptT (liftEither (first refusalText (parseJsonBytes json) >>= readPlan) >>= traverse contents)
  where
    contents source = case source of
      SourceText text -> pure (TE.encodeUtf8 text)
      SourcePath path -> ExceptT (first (unreadable path) <$> tryIOError (BS.readFile (T.unpack path)))
    unreadable path failure = "a file is to have what is in " <> path <> ", which cannot be read: " <> T.pack (displayException failure)

-- ---------------------------------------------------------------------------
-- Before a change
-- ---------------------------------------------------------------------------

-- | The record, once what a run that was stopped left is taken back.
recovered :: (Monad m) => Session m -> ExceptT Text m State
recovered session = do
  state <- ExceptT (sessionState session)
  case statePending state of
    Nothing -> pure state
    Just pending -> do
      say session ["a run was stopped before it was done, and is taken back first"]
      undoing <- lift (undoChange (machineOf session) state pending)
      let after = undoingState undoing
          told = undoingLines (sessionKeptAt session) undoing
      if isNothing (statePending after)
        then after <$ say session told
        else throwError (T.intercalate "\n" ("not all of it could be taken back, and nothing else was changed" : told))

-- | Compare a plan with the PC, and refuse it where an item of it would be
-- left as it is.
comparedWhole :: (Monad m) => Session m -> HandChanges -> State -> Plan ContentHash -> ExceptT Text m Comparison
comparedWhole session hand state plan = do
  comparison <- lift (compareNow (sessionMachine session) hand state plan)
  let left = comparedLeft comparison
  unless (null left) $
    throwError (T.intercalate "\n" ("nothing was changed, because of:" : map leftLine left <> [forceHint | changedByHand left]))
  pure comparison
  where
    forceHint = "put the change into your file of settings, or give --force, which replaces it and keeps a file that is replaced"

changedByHand :: [(Item, LeftBecause)] -> Bool
changedByHand = any ((== ChangedByHand) . snd)

-- | Whether a comparison leaves the PC and what is held of it as they are.
changesNothing :: State -> Comparison -> Bool
changesNothing state comparison = null (comparedSteps comparison) && comparedHeld comparison == stateHeld state

-- | Make a change, saying what it changes and what there is to know then.
carryOut :: (Monad m) => Session m -> State -> Next -> ExceptT Text m ()
carryOut session state next = do
  say session (stepLines steps)
  lift (applyChange (machineOf session) state next) >>= \case
    NotBegun why -> throwError ("nothing was changed: " <> why)
    Undone why undoing -> throwError (T.intercalate "\n" (why : undoingLines keptAt undoing))
    Changed after staying -> say session (madeLines keptAt after staying steps)
  where
    steps = comparedSteps (nextComparison next)
    keptAt = sessionKeptAt session

-- ---------------------------------------------------------------------------
-- The commands
-- ---------------------------------------------------------------------------

-- | Say what a switch to a plan would change.
showPlan :: (Monad m) => Session m -> Plan ByteString -> m (Either Text ())
showPlan session plan = runExceptT $ do
  state <- ExceptT (sessionState session)
  say session =<< case statePending state of
    Just _ -> pure ["a run was stopped before it was done; the next nova-nix pc switch, rollback or remove first takes back what it changed"]
    Nothing -> report <$> lift (compareNow (sessionMachine session) LeaveHandChanges state (contentHash <$> plan))
  where
    report comparison =
      settingsOf session
        : stepLines (comparedSteps comparison)
          <> stopping (comparedLeft comparison)
          <> [counted (comparedSteps comparison) <> "; nothing was changed"]
    stopping left
      | null left = []
      | otherwise = "a switch is refused because of:" : map leftLine left

-- | Bring the PC to a plan, as a new generation where that changes anything.
switchTo :: (Monad m) => Session m -> HandChanges -> Plan ByteString -> m (Either Text ())
switchTo session hand plan = runExceptT $ do
  state <- recovered session
  say session [settingsOf session]
  comparison <- comparedWhole session hand state (contentHash <$> plan)
  case stateCurrent state of
    Just current | changesNothing state comparison -> say session [nothingToChange current]
    _ -> do
      kept <- lift (traverse (sessionKeep session) plan)
      now <- lift (sessionTime session)
      let number = nextNumber state
      lift (sessionSavePlan session number kept)
      carryOut session state (Next comparison (Just number) (stateGenerations state <> [GenerationMade number now]))
      say session [isCurrent number]

-- | Bring the PC to the plan of a generation: the one given, or the one
-- before the current one.
rollBack :: (Monad m) => Session m -> HandChanges -> Maybe GenerationNumber -> m (Either Text ())
rollBack session hand given = runExceptT $ do
  state <- recovered session
  say session [settingsOf session]
  number <- liftEither (generationBack state given)
  plan <- ExceptT (sessionPlanOf session number) >>= maybe (throwError ("the plan of generation " <> numberText number <> " is gone")) pure
  comparison <- comparedWhole session hand state plan
  if stateCurrent state == Just number && changesNothing state comparison
    then say session [nothingToChange number]
    else do
      carryOut session state (Next comparison (Just number) (stateGenerations state))
      say session [isCurrent number]

-- | Say which generations there are.
showGenerations :: (Monad m) => Session m -> m (Either Text ())
showGenerations session = runExceptT (say session . generationLines =<< ExceptT (sessionState session))

-- | Give back all that nova-nix set.  What somebody changed since stays, and
-- is named as the failure.
giveBack :: (Monad m) => Session m -> HandChanges -> m (Either Text ())
giveBack session hand = runExceptT $ do
  state <- recovered session
  say session [settingsOf session]
  let held = length (heldItems (stateHeld state))
  if held == 0 && isNothing (stateCurrent state) && null (stateMade state)
    then say session ["nothing to give back; nova-nix holds no setting of yours"]
    else do
      comparison <- lift (compareNow (sessionMachine session) hand state (Plan []))
      let left = comparedLeft comparison
      carryOut session state (Next comparison Nothing (stateGenerations state))
      say session [if held == 0 then "nova-nix holds no setting of yours" else "given back: " <> T.pack (show (held - length left)) <> " of " <> T.pack (show held) <> " settings"]
      unless (null left) $
        throwError (T.intercalate "\n" ("these stay as they are:" : map leftLine left <> ["nova-nix pc remove --force gives back what was there before nova-nix" | changedByHand left]))

contentHash :: ByteString -> ContentHash
contentHash = ContentHash . sha256Hex

-- | The number of the next generation, which no earlier one had.
nextNumber :: State -> GenerationNumber
nextNumber state = GenerationNumber (1 + foldl' max 0 [number | GenerationMade (GenerationNumber number) _ <- stateGenerations state])

-- | The generation to go back to, or why there is none.
generationBack :: State -> Maybe GenerationNumber -> Either Text GenerationNumber
generationBack state given = case (given, stateCurrent state) of
  (Just number, _)
    | number `elem` numbers -> Right number
    | otherwise -> Left ("there is no generation " <> numberText number)
  (Nothing, Nothing) -> Left "no generation is current; name the one to go to with --to"
  (Nothing, Just current) -> maybe (Left ("there is no generation before " <> numberText current)) Right (find (< current) (reverse numbers))
  where
    numbers = map madeNumber (stateGenerations state)

-- ---------------------------------------------------------------------------
-- What the commands say
-- ---------------------------------------------------------------------------

settingsOf :: Session m -> Text
settingsOf session = "settings of " <> sessionAccount session

nothingToChange, isCurrent :: GenerationNumber -> Text
nothingToChange number = "nothing to change; " <> isCurrent number
isCurrent number = "generation " <> numberText number <> " is current"
