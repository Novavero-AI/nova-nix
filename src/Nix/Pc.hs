{-# LANGUAGE LambdaCase #-}

-- | @nova-nix pc@: the signed-in user's own settings, brought to a plan and
-- given back.  Each switch to a plan makes a generation, and a rollback goes
-- to the plan of an earlier one.
--
-- A command reaches the PC, its record and its output through a t'Session'
-- alone, and the packages of a plan through a t'Supply'.  It first takes back
-- what a run that was stopped left, then compares the plan with the PC, has the
-- packages in the store, and changes something only when it can change all of
-- it.  A dry run says what the comparison comes to and changes nothing.
module Nix.Pc
  ( -- * What a command works on
    Session (..),

    -- * Reading a plan
    planFromJson,

    -- * The commands
    switchTo,
    rollBack,
    showGenerations,
    giveBack,
    giveBackLeavingHandChanges,
  )
where

import Control.Exception (displayException)
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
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
import Nix.Pc.Packages (Supply (..), checkTogether, packageNames)
import Nix.Pc.Plan (FileSource (..), Item, Package (..), Plan (..), planPackages, readPlan)
import Nix.Pc.Report (counted, generationLines, leftLine, madeLines, numberText, stepLines, stoppedLines, undoingLines)
import Nix.Pc.Run (Machine (..), Next (..), Outcome (..), Undoing (..), applyChange, compareNow, undoChange)
import Nix.Pc.State (ContentHash (..), GenerationMade (..), KeptName, Pending, State (..), heldItems)
import Nix.Profile.Generation (Changes (..), EpochSeconds, GenerationNumber (..))
import Nix.Store.Path (StoreDir)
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
    -- Its packages are at their places in this store directory.
    sessionPlanOf :: !(StoreDir -> GenerationNumber -> m (Either Text (Maybe (Plan ContentHash)))),
    -- | Where a name keeps a file of the user's.
    sessionKeptAt :: !(KeptName -> Text),
    -- | The folder of the files that keep a generation's packages.
    sessionPackagesAt :: !(GenerationNumber -> FilePath),
    -- | Remove the files that keep the packages of all generations.
    sessionFreePackages :: !(m (Either Text ())),
    -- | Whether files keep the packages of a generation.
    sessionKeepsPackages :: !(m Bool),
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
-- files and the places of its packages in a store directory, or why it cannot
-- be read.
planFromJson :: StoreDir -> ByteString -> IO (Either Text (Plan ByteString))
planFromJson storeDir json = runExceptT (liftEither (first refusalText (parseJsonBytes json) >>= readPlan storeDir) >>= traverse contents)
  where
    contents source = case source of
      SourceText text -> pure (TE.encodeUtf8 text)
      SourcePath path -> ExceptT (first (unreadable path) <$> tryIOError (BS.readFile (T.unpack path)))
    unreadable path failure = "a file is to have what is in " <> path <> ", which cannot be read: " <> T.pack (displayException failure)

-- ---------------------------------------------------------------------------
-- Before a change
-- ---------------------------------------------------------------------------

-- | Run a command, of this name, on the record once what a run that was stopped
-- left is taken back.  A dry run takes nothing back and says that the command
-- would.  It goes no further, since what is changed after that depends on what
-- can be taken back.
onRecord :: (Monad m) => Session m -> Text -> Changes -> a -> (State -> ExceptT Text m a) -> m (Either Text a)
onRecord session command changes wouldAnswer run = runExceptT $ do
  state <- ExceptT (sessionState session)
  case statePending state of
    Nothing -> begin state
    Just pending -> case changes of
      DryRun -> wouldAnswer <$ say session (stoppedLines command pending)
      MakeChanges -> takenBack session state pending >>= begin
  where
    begin settled = say session [settingsOf session] *> run settled

-- | The record, once the change under way in it is taken back.
takenBack :: (Monad m) => Session m -> State -> Pending -> ExceptT Text m State
takenBack session state pending = do
  say session ["a run was stopped before it was done, and is taken back first"]
  undoing <- lift (undoChange (machineOf session) state pending)
  let after = undoingState undoing
      told = undoingLines (sessionKeptAt session) undoing
  if isNothing (statePending after)
    then after <$ say session told
    else throwError (T.intercalate "\n" ("not all of it could be taken back, and nothing else was changed" : told))

-- | What a change to a plan comes to, as far as that shows before a package is
-- fetched or built.  A dry run says it, and the command goes by it.
data Outlook = Outlook
  { outlookComparison :: !Comparison,
    -- | The packages of the plan that the store lacks.
    outlookLacked :: ![Package],
    -- | Whether those that it has can stand together, or why not.
    outlookTogether :: !(Either Text ())
  }

-- | Look at what a change to a plan comes to on the PC as it is.
outlookOf :: (Monad m) => Session m -> Supply m -> HandChanges -> State -> Plan ContentHash -> m Outlook
outlookOf session supply hand state plan = do
  comparison <- compareNow (sessionMachine session) hand state plan
  (had, lacked) <- if null packages then pure ([], []) else supplyHas supply packages
  Outlook comparison lacked <$> checkTogether supply had
  where
    packages = planPackages plan

-- | What makes the command refuse, a line for each.
refusals :: Outlook -> [Text]
refusals outlook = map leftLine (comparedLeft (outlookComparison outlook)) <> ["  " <> why | Left why <- [outlookTogether outlook]]

-- | What a dry run says of a change to a plan, given what a message calls the
-- command.
outlookLines :: Text -> Outlook -> [Text]
outlookLines command outlook =
  unmadeLines (outlookComparison outlook) $
    ["the store lacks " <> packageNames lacked <> "; " <> command <> " first fetches or builds what it lacks, and is refused where it cannot" | not (null lacked)]
      <> [command <> " is refused because of:" | not (null refused)]
      <> refused
  where
    lacked = outlookLacked outlook
    refused = refusals outlook

-- | The changes that a dry run does not make, with what else there is to say
-- of them.
unmadeLines :: Comparison -> [Text] -> [Text]
unmadeLines comparison notes = stepLines steps <> notes <> [counted steps <> "; nothing was changed"]
  where
    steps = comparedSteps comparison

-- | The comparison to make a change by, once the packages of the plan are in
-- the store.  What is refused is refused before a package is built, and the PC
-- is looked at again afterwards, since a build can take long.  The store is
-- looked at again too: a plan can name a path that its derivation does not
-- make.
comparedWithPackages :: (Monad m) => Session m -> Supply m -> HandChanges -> State -> Plan ContentHash -> Outlook -> ExceptT Text m Comparison
comparedWithPackages session supply hand state plan outlook = do
  comparison <- unlessRefused outlook
  if null packages
    then pure comparison
    else do
      unless (null lacked) (say session ["fetching or building what the store lacks: " <> packageNames lacked])
      withExceptT nothingChanged (ExceptT (supplyObtain supply packages))
      afterwards <- lift (outlookOf session supply hand state plan)
      unless (null (outlookLacked afterwards)) $
        throwError (nothingChanged ("the store still lacks " <> packageNames (outlookLacked afterwards) <> " after fetching and building"))
      unlessRefused afterwards
  where
    packages = planPackages plan
    lacked = outlookLacked outlook

-- | The comparison of an outlook, or the refusal where something of the plan
-- cannot be had: a change is made whole or not at all.
unlessRefused :: (Monad m) => Outlook -> ExceptT Text m Comparison
unlessRefused outlook
  | null refused = pure comparison
  | otherwise = throwError (T.intercalate "\n" ("nothing was changed, because of:" : refused <> [forceHint | changedByHand (comparedLeft comparison)]))
  where
    comparison = outlookComparison outlook
    refused = refusals outlook
    forceHint = "put the change into your file of settings, or give --force, which replaces it and keeps a file that is replaced"

-- | Keep the packages of a plan from collection for a generation, and no
-- others.
keepPackages :: (Monad m) => Session m -> Supply m -> GenerationNumber -> Plan file -> ExceptT Text m ()
keepPackages session supply number =
  withExceptT nothingChanged . ExceptT . supplyKeep supply (sessionPackagesAt session number) . map packagePath . planPackages

nothingChanged :: Text -> Text
nothingChanged = ("nothing was changed: " <>)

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
    NotBegun why -> throwError (nothingChanged why)
    Undone why undoing -> throwError (T.intercalate "\n" (why : undoingLines keptAt undoing))
    Changed after staying -> say session (madeLines keptAt after staying steps)
  where
    steps = comparedSteps (nextComparison next)
    keptAt = sessionKeptAt session

-- ---------------------------------------------------------------------------
-- The commands
-- ---------------------------------------------------------------------------

-- | Bring the PC to a plan, as a new generation where that changes anything, or
-- say what that would change.
switchTo :: (Monad m) => Session m -> Supply m -> HandChanges -> Plan ByteString -> Changes -> m (Either Text ())
switchTo session supply hand plan changes = onRecord session "switch" changes () $ \state -> do
  let wanted = contentHash <$> plan
  outlook <- lift (outlookOf session supply hand state wanted)
  case changes of
    DryRun -> say session (outlookLines "a switch" outlook)
    MakeChanges -> do
      comparison <- comparedWithPackages session supply hand state wanted outlook
      case stateCurrent state of
        Just current | changesNothing state comparison -> do
          keepPackages session supply current plan
          say session [nothingToChange current]
        _ -> do
          let number = nextNumber state
          keepPackages session supply number plan
          kept <- lift (traverse (sessionKeep session) plan)
          now <- lift (sessionTime session)
          lift (sessionSavePlan session number kept)
          carryOut session state (Next comparison (Just number) (stateGenerations state <> [GenerationMade number now]))
          say session [isCurrent number]

-- | Bring the PC to the plan of a generation, the one given or the one before
-- the current one, or say what that would change.
rollBack :: (Monad m) => Session m -> Supply m -> HandChanges -> Maybe GenerationNumber -> Changes -> m (Either Text ())
rollBack session supply hand given changes = onRecord session "rollback" changes () $ \state -> do
  number <- liftEither (generationBack state given)
  plan <- ExceptT (sessionPlanOf session (supplyStoreDir supply) number) >>= maybe (throwError ("the plan of generation " <> numberText number <> " is gone")) pure
  outlook <- lift (outlookOf session supply hand state plan)
  case changes of
    DryRun -> say session (("a rollback goes to generation " <> numberText number) : outlookLines "a rollback" outlook)
    MakeChanges -> do
      comparison <- comparedWithPackages session supply hand state plan outlook
      keepPackages session supply number plan
      if stateCurrent state == Just number && changesNothing state comparison
        then say session [nothingToChange number]
        else do
          carryOut session state (Next comparison (Just number) (stateGenerations state))
          say session [isCurrent number]

-- | Say which generations there are.
showGenerations :: (Monad m) => Session m -> m (Either Text ())
showGenerations session = runExceptT (say session . generationLines =<< ExceptT (sessionState session))

-- | Give back all that nova-nix set, and then let go of the packages of every
-- generation, or say what that would change.  What somebody changed since
-- stays, and is named as the failure.
giveBack :: (Monad m) => Session m -> HandChanges -> Changes -> m (Either Text ())
giveBack session hand changes = (>>= whole) <$> removal session hand changes
  where
    whole (left, said)
      | changes == MakeChanges, not (null left) = Left said
      | otherwise = Right ()

-- | 'giveBack' for a caller that lets what somebody changed by hand since
-- stay: it answers a line that names each of those.  Anything else that stays
-- is a failure, in a dry run too.
giveBackLeavingHandChanges :: (Monad m) => Session m -> Changes -> m (Either Text [Text])
giveBackLeavingHandChanges session changes = (>>= byHand) <$> removal session LeaveHandChanges changes
  where
    byHand (left, said)
      | all ((== ChangedByHand) . snd) left = Right (map leftLine left)
      | otherwise = Left said

-- | Give back what can be, or say what that would be, and answer what stays
-- and what is said of it.  A dry run that meets a change under way says so,
-- and answers that nothing stays.
removal :: (Monad m) => Session m -> HandChanges -> Changes -> m (Either Text ([(Item, LeftBecause)], Text))
removal session hand changes = onRecord session "remove" changes ([], T.empty) $ \state -> do
  let held = length (heldItems (stateHeld state))
  if held == 0 && isNothing (stateCurrent state) && null (stateMade state)
    then do
      say session ["nothing to give back; nova-nix holds no setting of yours"]
      when (changes == MakeChanges) freed
      pure ([], T.empty)
    else do
      comparison <- lift (compareNow (sessionMachine session) hand state (Plan []))
      keepsPackages <- lift (sessionKeepsPackages session)
      let left = comparedLeft comparison
          staying
            | null left = []
            | otherwise = "these stay as they are:" : map leftLine left <> ["nova-nix pc remove --force gives back what was there before nova-nix" | changedByHand left] <> [packagesStay | keepsPackages]
      case changes of
        DryRun -> say session (unmadeLines comparison staying)
        MakeChanges -> do
          carryOut session state (Next comparison Nothing (stateGenerations state))
          say session [if held == 0 then "nova-nix holds no setting of yours" else "given back: " <> T.pack (show (held - length left)) <> " of " <> T.pack (show held) <> " settings"]
          when (null left) freed
      pure (left, T.intercalate "\n" staying)
  where
    freed = withExceptT ("the packages are still kept from collection: " <>) (ExceptT (sessionFreePackages session))
    packagesStay = "the packages of every generation stay kept from collection until a remove leaves nothing"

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
