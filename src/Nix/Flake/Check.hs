{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}

-- | What @flake check@ says of a flake's outputs, given as a value: each
-- output is evaluated and held to the rules its name gives it
-- ("Nix.Flake.Output"), and the checks of the local system are left to the
-- caller to build.
--
-- What is being checked, what was found and what is warned of goes to the
-- evaluator's log as the check reaches it.  A name in it is a flake's, so
-- its control characters are escaped ('escapedControls').  Outputs are
-- checked in the order their set holds them, which is the order the
-- evaluator first met their names in and not the order of the names, and so
-- are the attributes below them.  It decides which failure comes first.
module Nix.Flake.Check
  ( -- * Checking
    checkOutputs,
    CheckEffects (..),

    -- * What a check gives
    Checked (..),
    Verdict (..),
    omittedSystemsWarning,
  )
where

import Control.Monad (join, unless, void, when, (>=>))
import Control.Monad.Except (ExceptT (..), catchError, runExceptT)
import Control.Monad.Reader (ReaderT (..), asks, mapReaderT)
import Control.Monad.State.Strict (StateT (..), modify')
import Control.Monad.Trans (lift)
import Data.Bifunctor (first)
import Data.Foldable (find, for_, traverse_)
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Void (Void, absurd)
import Nix.ErrorText (escapedControls)
import Nix.Eval (AttrSet, MonadEval (..), NixValue (..), PathExistence (..), Thunk, attrSetKeys, attrSetLookup, coerceToPath, force, forceStringNoCtx, typeName)
import Nix.Eval.AttrPath (selectAttrPath)
import Nix.Eval.AutoCall (autoCallFunction)
import Nix.Eval.EvalFormals (EvalFormals (..))
import Nix.Eval.GetDrvs (getDerivation, isDerivation, queryDrvPath)
import Nix.Eval.Operator (expectedFailure)
import Nix.Eval.SourcePos (printPos)
import Nix.Eval.Symbol (symbolText)
import Nix.Eval.Types (AttrEntry (..), attrSetEntries, warnMessage)
import Nix.Expr.Print (printSymbol)
import Nix.Flake.Output (Content (..), DerivationUse (..), OutputKind (..), Shape (..), Systems (..), covers, outputKind)
import Nix.Logger (Level (LevelInfo))
import Nix.Store.Path (StorePath, defaultStoreDir, storePathToText)

-- ---------------------------------------------------------------------------
-- What a check gives and takes
-- ---------------------------------------------------------------------------

-- | What a check leaves to the command that asked for it.
data CheckEffects m = CheckEffects
  { -- | Answer a failure, given as the action that raises it.  Raising it
    -- ends the check with it, under a line for each thing it was found in;
    -- returning goes on with what is left to check.
    answerFailure :: !(m Void -> m ()),
    -- | Evaluate with import from derivation refused, as Hydra evaluates its
    -- jobs, unless the user's settings say what is to be done.
    withoutImports :: !(forall a. m a -> m a)
  }

-- | What a check of a flake's outputs found.
data Checked = Checked
  { -- | The derivations to build, every output of each, with the attribute
    -- paths of the checks each one is.
    checkedBuilds :: !(Map StorePath (NonEmpty Text)),
    -- | The systems whose outputs were left out.
    checkedOmitted :: !(Set Text),
    checkedVerdict :: !Verdict
  }
  deriving (Eq, Show)

-- | Whether everything held to its rules.
data Verdict
  = AllPassed
  | -- | Something failed, and 'answerFailure' went on past it.
    SomeFailed
  deriving (Eq, Show)

-- | The warning a check that passed ends with when it left systems out.
omittedSystemsWarning :: Checked -> Maybe Text
omittedSystemsWarning checked
  | Set.null omitted = Nothing
  | otherwise =
      Just $
        "The check omitted these incompatible systems: "
          <> T.intercalate ", " (map escapedControls (Set.toAscList omitted))
          <> "\nUse '--all-systems' to check all."
  where
    omitted = checkedOmitted checked

-- ---------------------------------------------------------------------------
-- The check as it runs
-- ---------------------------------------------------------------------------

-- | A part of a check.  What it has found is kept when it fails, and its
-- failure is the action that raises it again.
type Checking m = ReaderT (CheckEnv m) (ExceptT (m Void) (StateT Checked m))

data CheckEnv m = CheckEnv
  { envSystems :: !Systems,
    envEffects :: !(CheckEffects m)
  }

-- | Run a step in the evaluator.
evaluating :: (MonadEval m) => m a -> Checking m a
evaluating step = lift (ExceptT (lift (handleEvalFailure (pure . Left) (Right <$> step))))

-- | Run a part of a check in the evaluator as the function runs an action.
-- A failure of the function's own, which refuses to run the part, is the
-- part's.
within :: (MonadEval m) => (forall b. m b -> m b) -> Checking m a -> Checking m a
within run = mapReaderT $ \part -> ExceptT . StateT $ \found ->
  handleEvalFailure (\failure -> pure (Left failure, found)) (run (runStateT (runExceptT part) found))

-- | Give a failure to the command.  When it goes on, so does the check.
report :: (MonadEval m) => m Void -> Checking m ()
report failure = do
  answer <- asks (answerFailure . envEffects)
  evaluating (answer failure)
  modify' (\found -> found {checkedVerdict = SomeFailed})

-- | Run a part of a check, whose failure is reported under a line that says
-- what it checked.  Nothing comes of a part that failed.
reportedUnder :: (MonadEval m) => Text -> Checking m a -> Checking m (Maybe a)
reportedUnder line part = (Just <$> part) `catchError` (\failure -> Nothing <$ report (addErrorTrace line failure))

-- | Say what is about to be checked.
starting :: (MonadEval m) => Text -> Checking m ()
starting what = evaluating (inform (what <> "..."))

inform :: (MonadEval m) => Text -> m ()
inform = logMessageAt LevelInfo . TE.encodeUtf8

-- ---------------------------------------------------------------------------
-- Outputs
-- ---------------------------------------------------------------------------

-- | Check a flake's outputs, of the systems given.
checkOutputs :: (MonadEval m) => Systems -> CheckEffects m -> NixValue -> m Checked
checkOutputs systems effects outputs = do
  entries <- addErrorTrace "while evaluating the outputs of a flake" (expectSet outputs) >>= members
  (result, found) <- runStateT (runExceptT (runReaderT (checkEach entries) (CheckEnv systems effects))) (Checked Map.empty Set.empty AllPassed)
  either (fmap absurd) (\() -> pure found {checkedBuilds = Map.map NE.reverse (checkedBuilds found)}) result
  where
    -- Hydra's jobs come first, while nothing they share with the other
    -- outputs has been evaluated with import from derivation allowed.
    checkEach = traverse_ (uncurry checkOutput) . uncurry (<>) . partition (isHydras . outputKind . fst)

-- | Whether an output is Hydra's jobs, which Hydra evaluates with import
-- from derivation refused.
isHydras :: OutputKind -> Bool
isHydras = (== Derivation Job) . kindContent

checkOutput :: (MonadEval m) => Text -> AttrEntry -> Checking m ()
checkOutput name entry = do
  starting ("checking flake output '" <> shown <> "'")
  effects <- asks envEffects
  void . (if isHydras kind then within (withoutImports effects) else id) . reportedUnder ("while checking flake output '" <> shown <> "'") $ do
    evaluating (void (force output))
    traverse_ (evaluating . warnMessage . deprecated) (kindReplacement kind)
    checkShape (kindShape kind) (kindContent kind) shown output
  where
    shown = escapedControls name
    kind = outputKind name
    output = entryThunk entry
    deprecated new = "flake output attribute '" <> name <> "' is deprecated; use '" <> new <> "' instead"

-- | Check each thing in an output, or below one, by where they are.
checkShape :: (MonadEval m) => Shape -> Content -> Text -> Thunk -> Checking m ()
checkShape shape content path thunk = case (shape, content) of
  (Itself, _) -> checkContent content path thunk
  (ByName, _) -> eachMember path thunk (const (checkContent content))
  (BySystem, _) -> eachSystem path thunk (const (checkContent content))
  (BySystemAndName, Derivation Check) -> eachSystem path thunk (\system _ set -> let below = path `at` system in eachMember below set (checkToBuild system below))
  (BySystemAndName, _) -> eachSystem path thunk (\_ below set -> eachMember below set (const (checkContent content)))
  (AnyDepth, _) -> checkJobs path thunk

-- | Check each attribute of a set, given its name, its path as a message
-- shows it, the name quoted where Nix would have to quote it, and its value.
eachMember :: (MonadEval m) => Text -> Thunk -> (Text -> Text -> Thunk -> Checking m ()) -> Checking m ()
eachMember path thunk check = do
  entries <- evaluating (forceSet thunk >>= members)
  for_ entries (\(name, entry) -> check name (path `at` printSymbol name) (entryThunk entry))

-- | 'eachMember' for the systems the command looks at.  A name that cannot
-- be a system's is refused, and checked like any other where the command
-- goes on.
eachSystem :: (MonadEval m) => Text -> Thunk -> (Text -> Text -> Thunk -> Checking m ()) -> Checking m ()
eachSystem path thunk check = do
  entries <- evaluating (forceSet thunk >>= members)
  systems <- asks envSystems
  for_ entries $ \(system, entry) -> do
    unless ("-" `T.isInfixOf` system) $
      report (printPos (entryPos entry) >>= \pos -> throwEvalError ("'" <> escapedControls system <> "' is not a valid system type, at " <> pos))
    if covers systems system
      then check system (path `at` printSymbol system) (entryThunk entry)
      else modify' (\found -> found {checkedOmitted = Set.insert system (checkedOmitted found)})

-- | The path of an attribute of the set at a path, its name as given but
-- for a control character in it.
at :: Text -> Text -> Text
at path name = path <> "." <> escapedControls name

-- ---------------------------------------------------------------------------
-- Things
-- ---------------------------------------------------------------------------

-- | Check one thing, given its path.
checkContent :: (MonadEval m) => Content -> Text -> Thunk -> Checking m ()
checkContent content path thunk = case content of
  Derivation _ -> void (checkDerivation path thunk)
  App -> checking "app" "app definition" (checkApp path)
  Bundler -> checking "bundler" "template" checkBundler
  Overlay -> checking "overlay" "overlay" checkOverlay
  Module -> checking "NixOS module" "NixOS module" (void . force)
  Configuration -> checking "NixOS configuration" "NixOS configuration" checkConfiguration
  Template -> checking "template" "template" (checkTemplate path)
  PackageTree -> pure ()
  Unchecked -> pure ()
  Unknown -> evaluating (warnMessage ("unknown flake output '" <> path <> "'"))
  where
    -- What a thing is called as its check starts and as it fails, which
    -- upstream words apart, a bundler's as a template's.
    checking started failed check = do
      starting ("checking " <> started <> " '" <> path <> "'")
      void (reportedUnder ("while checking the " <> failed <> " '" <> path <> "'") (evaluating (check thunk)))

-- | Check a derivation, and give the path of its @.drv@ if it has one.
checkDerivation :: (MonadEval m) => Text -> Thunk -> Checking m (Maybe StorePath)
checkDerivation path thunk = do
  starting ("checking derivation " <> path)
  fmap join . reportedUnder ("while checking the derivation '" <> path <> "'") . evaluating $ do
    package <- force thunk >>= getDerivation >>= maybe (throwEvalError ("flake attribute '" <> path <> "' is not a derivation")) pure
    drvPath <- queryDrvPath package
    drvPath <$ traverse_ (inform . ("derivation evaluated to " <>) . storePathToText defaultStoreDir) drvPath

-- | Check a derivation among a system's checks, whose set is at the path
-- given, and leave it to be built if the system is the local one.
checkToBuild :: (MonadEval m) => Text -> Text -> Text -> Text -> Thunk -> Checking m ()
checkToBuild system systemPath name path thunk =
  checkDerivation path thunk >>= \case
    Nothing -> report (throwEvalError ("'" <> systemPath <> ".drvPath' does not exist"))
    Just drvPath -> do
      local <- asks (localSystem . envSystems)
      -- A failed build names the check so, where every message before quotes
      -- its name.
      let !plainPath = systemPath `at` name
      when (system == local) $
        modify' (\found -> found {checkedBuilds = Map.insertWith (\_ (latest :| earlier) -> plainPath :| latest : earlier) drvPath (plainPath :| []) (checkedBuilds found)})

-- | Check a set of Hydra's jobs and the sets inside it, each a call deeper,
-- so that a set that holds itself ends at the evaluator's limit.
checkJobs :: (MonadEval m) => Text -> Thunk -> Checking m ()
checkJobs path thunk = within withCallFrame $ do
  startingJob path
  void . reportedUnder ("while checking the Hydra jobset '" <> path <> "'") $ do
    jobs <- evaluating $ do
      jobs <- forceSet thunk
      isJob <- isDerivation jobs
      when isJob (throwEvalError "jobset should not be a derivation at top-level")
      members jobs
    for_ jobs $ \(name, entry) -> do
      let inner = path `at` name
      isJob <- evaluating (forceSet (entryThunk entry) >>= isDerivation)
      if isJob
        then startingJob inner *> void (checkDerivation inner (entryThunk entry))
        else checkJobs inner (entryThunk entry)
  where
    startingJob job = starting ("checking Hydra job '" <> job <> "'")

-- ---------------------------------------------------------------------------
-- The rules of each content
-- ---------------------------------------------------------------------------

checkApp :: (MonadEval m) => Text -> Thunk -> m ()
checkApp path thunk = do
  app <- forceSet thunk
  _ <- required subject "type" app >>= forceStringNoCtx
  required subject "program" app >>= force >>= expectString
  attrSetLookup "meta" app >>= maybe (lacking "meta") (forceSet >=> checkMeta)
  onlyAttributes subject ["type", "program", "meta"] app
  where
    subject = "app '" <> path <> "'"
    lacking = warnMessage . lacksAttribute subject
    checkMeta meta = attrSetLookup "description" meta >>= maybe (lacking "meta.description") (void . forceStringNoCtx)
    expectString = \case
      VStr _ _ -> pure ()
      other -> expectedFailure "a string" other

checkBundler :: (MonadEval m) => Thunk -> m ()
checkBundler thunk =
  force thunk >>= \case
    VLambda {} -> pure ()
    _ -> throwEvalError "bundler must be a function"

-- | An overlay is known by the name of its first argument alone.
checkOverlay :: (MonadEval m) => Thunk -> m ()
checkOverlay thunk =
  force thunk >>= \case
    VLambda _ (EFName argument) _ | symbolText argument `elem` ["final", "_final", "_"] -> pure ()
    VLambda {} -> throwEvalError "overlay does not take an argument named 'final'"
    other -> throwEvalError ("overlay is not a function, but " <> typeName other <> " instead")

checkConfiguration :: (MonadEval m) => Thunk -> m ()
checkConfiguration thunk = do
  toplevel <- force thunk >>= selectAttrPath (autoCallFunction Map.empty) toplevelPath >>= either throwEvalError pure
  isSystem <- case toplevel of
    VAttrs attrs -> isDerivation attrs
    _ -> pure False
  unless isSystem (throwEvalError ("attribute '" <> toplevelPath <> "' is not a derivation"))
  where
    toplevelPath = "config.system.build.toplevel"

checkTemplate :: (MonadEval m) => Text -> Thunk -> m ()
checkTemplate path thunk = do
  template <- forceSet thunk
  source <- required subject "path" template >>= force >>= coerceToPath
  present <- doesPathExist ExistsInPlace source
  unless present (throwEvalError (subject <> " refers to a non-existent path '" <> escapedControls source <> "'"))
  _ <- required subject "description" template >>= forceStringNoCtx
  onlyAttributes subject ["path", "description", "welcomeText"] template
  where
    subject = "template '" <> path <> "'"

-- ---------------------------------------------------------------------------
-- Sets
-- ---------------------------------------------------------------------------

forceSet :: (MonadEval m) => Thunk -> m AttrSet
forceSet thunk = force thunk >>= expectSet

expectSet :: (MonadEval m) => NixValue -> m AttrSet
expectSet = \case
  VAttrs attrs -> pure attrs
  other -> expectedFailure "a set" other

-- | A set's attributes in the order it holds them.
members :: (MonadEval m) => AttrSet -> m [(Text, AttrEntry)]
members attrs = map (first symbolText) <$> attrSetEntries attrs

-- | An attribute the thing a message calls by the name given must have.
required :: (MonadEval m) => Text -> Text -> AttrSet -> m Thunk
required subject name attrs = attrSetLookup name attrs >>= maybe (throwEvalError (lacksAttribute subject name)) pure

lacksAttribute :: Text -> Text -> Text
lacksAttribute subject name = subject <> " lacks attribute '" <> name <> "'"

-- | Refuse the first attribute that is none of those given.
onlyAttributes :: (MonadEval m) => Text -> [Text] -> AttrSet -> m ()
onlyAttributes subject known attrs = attrSetKeys attrs >>= traverse_ unsupported . find (`notElem` known)
  where
    unsupported name = throwEvalError (subject <> " has unsupported attribute '" <> escapedControls name <> "'")
