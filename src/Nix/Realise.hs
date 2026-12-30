{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | Deciding how to realise a derivation graph: what to substitute, what to
-- build, and in what order, root first.
--
-- Upstream tries a derivation's outputs before its inputs, so a package a
-- cache holds never pulls in what it was built from
-- (@DerivationGoal::haveDerivation@ at 2.24.9).  A substituted path needs its
-- references instead, and those arrive first, so the store stays closed under
-- references at every step (@PathSubstitutionGoal::init@).  The references
-- realised are the ones the cache the path then comes from declares.  Each
-- output asked for is substituted on its own, as upstream gives each a goal
-- of its own, so one a cache holds arrives though another has to be built,
-- and the build leaves it as the store holds it.
--
-- A cache that lacks a path and one that fails are told apart, as upstream
-- tells them apart.  What no cache holds builds.  A substitute that a cache
-- offers and fails to deliver passes the path to the caches after it, and
-- when none of them delivers it the build stops, unless 'BuildFromSource'
-- (upstream's @fallback@) says to build instead.  A cache that cannot be
-- asked is reported and the next one asked, and the failure of the last
-- one asked stops the build ('QueryFailed'), unless 'BuildFromSource' has
-- the caller pass it over too, so that it arrives here only as a refusal
-- to substitute at all ('noWriteAccessMessage'), or as a trust check that
-- cannot be made, such as a trusted key that does not read, and each stops
-- the build too.
--
-- A derivation whose @allowSubstitutes@ attribute is false builds here even
-- when a cache holds its outputs, unless @always-allow-substitutes@ is set,
-- and under @substitute = false@ every derivation does, with no cache asked
-- ('substitutesAllowed').  Its attributes are read first, as upstream Nix
-- reads them ('derivationAttrs'), then its options, whatever the settings
-- say and whether or not its outputs are valid ('derivationOptions'), and
-- then its outputs have to make a kind of derivation
-- ('Nix.Derivation.derivationType').
--
-- A derivation that is to be built has its inputs realised first, and then
-- its input sources made valid, each one the store does not hold
-- substituted as a path, as upstream's goal for the build substitutes them
-- after the goals for its inputs are done ('sourcesRealised').  Under
-- @substitute = false@ a source the store does not hold stops the call.
--
-- Under 'BuildCheck' the derivation asked for is not realised but checked:
-- built again beside its valid outputs, each compared with the one the
-- store holds, once the outputs asked of it are valid ('checkRoot').
-- This is upstream's @bmCheck@, which @nix-build --check@ selects, and it
-- covers that derivation alone: its inputs are realised as under
-- 'BuildNormal'.
--
-- Several derivations can be realised in one call, each for the outputs a
-- request asks of it, as upstream's @Store::buildPaths@ realises several
-- requests with one worker ('realiseRequests').
--
-- Every effect is a record field, so the decisions run in tests over a fake
-- cache and store.  "Nix.Builder" supplies the real ones.
module Nix.Realise
  ( -- * Substituting a closure
    SubstEffects (..),
    Offer (..),
    FetchOutcome (..),
    Undelivered (..),
    ClosureOutcome (..),
    substituteClosure,
    noWriteAccessMessage,
    PathEnsured (..),
    EnsureFailure (..),
    ensureFailureMessage,

    -- * Whether a derivation may be substituted
    SubstitutesSetting (..),
    Substitutes (..),
    substitutesAllowed,

    -- * Realising a graph
    Fallback (..),
    BuildMode (..),
    RealiseSettings (..),
    RealiseEffects (..),
    CheckVerdict (..),
    DifferingRebuild (..),
    checkedOutputPath,
    Realised (..),
    RealiseFailure (..),
    FailedBuild (..),
    BuildFault (..),
    realiseFailureMessage,
    noOutputsMessage,
    cannotBuildMessage,
    dependenciesFailed,
    refusedBuildMessage,
    LogCommand (..),
    buildLogTailMessage,
    dependencyFailedMessage,
    realiseFailureStatus,
    faultStatus,
    ordinaryFailureStatus,
    hashMismatchStatus,
    statusExitCode,
    realise,

    -- * Realising several requests
    RequestsFailure (..),
    FailureSite (..),
    GoalError (..),
    goalErrorText,
    requestsFailureMessage,
    requestsFailureStatus,
    requestsFailureLog,
    realiseRequests,
    RequestOutcome (..),
    requestOutcomeLog,
    realiseEach,

    -- * What realising would take
    Wanted (..),
    OutputSelection (..),
    MissingEffects (..),
    MissingPaths (..),
    planMissing,
  )
where

import Control.Monad (filterM, join)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.State.Strict (State, evalState, gets, modify')
import Data.Bifunctor (bimap, first)
import Data.Bool (bool)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Data.Containers.ListUtils (nubOrd)
import Data.Functor ((<&>))
import Data.List (find, sortOn)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import Nix.DependencyGraph (DepGraph (..), DepNode (..), transitiveDeps)
import Nix.Derivation (Derivation (..), DerivationOutput (..), absentOutputMessage, derivationType)
import Nix.Derivation.Options (DerivationOptions (..), attributeRefusal, derivationAttrs, derivationOptions)
import Nix.Store.Path (StoreDir, StorePath (spName), defaultStoreDir, storePathToFilePath, storePathToText)
import System.Exit (ExitCode (..))

-- ---------------------------------------------------------------------------
-- Substituting a closure
-- ---------------------------------------------------------------------------

-- | What substitution needs from the store and the caches.  A cache that
-- offers a path hands over a substitute @s@ with the references it
-- declares, and the path is fetched from that substitute, so what arrives
-- first and the path that names it are the same cache's account.
-- Upstream's substitution goal copies a path from the substituter whose
-- path info it realised the references of (@PathSubstitutionGoal::init@
-- and @tryToRun@ at 2.24.9).
data SubstEffects s m = SubstEffects
  { -- | Is this path already valid in the store?
    seValid :: !(StorePath -> m Bool),
    -- | What the first cache that serves a path says about it, before
    -- anything is fetched.
    seReferences :: !(StorePath -> m (Offer s)),
    -- | What the caches after this substitute's say about the path, asked
    -- once the substitute did not arrive.  Only caches after the given
    -- one are asked, so a path runs out of caches.
    seNextOffer :: !(StorePath -> s -> m (Offer s)),
    -- | Fetch a path from its substitute and register it, once what it
    -- references is valid, as upstream's goal for the path copies it into
    -- the store (@PathSubstitutionGoal::tryToRun@ at 2.24.9).
    seFetch :: !(StorePath -> s -> m FetchOutcome)
  }

-- | What the caches answer for one path, before anything is fetched.
data Offer s
  = -- | A cache serves the path with these references, and this substitute
    -- fetches it from that cache.
    Offered !s ![StorePath]
  | -- | No cache serves it.
    NotOffered
  | -- | A cache could not be asked, and why.  Upstream throws the failed
    -- narinfo query of the last substituter it asks unless @fallback@ is
    -- set, which ends the whole build (@PathSubstitutionGoal::init@ at
    -- 2.36.0), and a refusal to substitute or a trust check that cannot be
    -- made ends it whatever @fallback@ says.
    QueryFailed !Text
  deriving (Eq, Show)

-- | How fetching a path ended.
data FetchOutcome
  = -- | It arrived and is valid.
    Fetched
  | -- | It did not arrive from its substitute, for this reason, and nothing
    -- was registered.
    NotFetched !Undelivered
  deriving (Eq, Show)

-- | Why a path did not arrive from the cache that offered it.
data Undelivered
  = -- | The cache no longer holds it.  Upstream treats such a substitute
    -- as one that never existed (@SubstituteGone@ in
    -- @PathSubstitutionGoal::tryToRun@ at 2.24.9).
    Gone
  | -- | The cache failed to deliver it, or its registration was refused:
    -- upstream's @substituterFailed@.
    DeliveryFailed
  deriving (Eq, Show)

-- | How an attempt to substitute a set of paths ended ('substituteClosure'),
-- ordered by how far it fell short, the worst of the paths' outcomes being
-- the set's.  Upstream's derivation goal weighs the goals for its outputs
-- so: a failed substitute stops the build unless @fallback@ is set,
-- whatever the others came to, and any other path that did not arrive
-- builds the derivation.
data ClosureOutcome
  = -- | The paths and everything they reference are valid.
    ClosureComplete
  | -- | Each path that is not valid is one a cache has, short of something
    -- it references that no cache supplied and that its goal counted
    -- ('countedFailures'), whether or not the substitute for another thing
    -- it references failed.  A derivation builds as it does for a path no
    -- cache has ('ClosureUnavailable'), and only the failure of a path
    -- made valid on its own tells the two apart
    -- ('ReferencesUnsubstituted').
    ClosureIncomplete
  | -- | No cache supplied one of the paths, no path's own substitute
    -- failed, and none lost something it references to a failed one
    -- ('ClosureReferenceFailed'), though a substitute may have failed for
    -- something that an incomplete one references ('ClosureIncomplete').
    ClosureUnavailable
  | -- | The substitute for something one of the paths references failed,
    -- where that path's goal counted no hole among what it references
    -- ('countedFailures'), and no path's own substitute failed.  A
    -- derivation stops as it does for a path whose own substitute failed
    -- ('ClosureFailed'), and only the failure of a path made valid on its
    -- own tells the two apart ('ReferencesUnsubstituted').
    ClosureReferenceFailed
  | -- | A substitute for one of the paths failed ('DeliveryFailed') and no
    -- later cache delivered it.
    ClosureFailed
  | -- | A cache could not be asked about one of the paths, or about
    -- something they reference ('QueryFailed').
    ClosureQueryFailed !Text
  deriving (Eq, Ord, Show)

-- | Substitute paths with their closure, each path on its own, as upstream
-- gives each a goal of its own (@PathSubstitutionGoal@ at 2.24.9 and
-- 2.36.0): what a path references arrives first, then the path, which is
-- registered whatever becomes of the others, so one that arrives stays
-- valid though another does not.  A path that another references, or that
-- two of them reference, is substituted once ('Reach').  A reference that
-- lands before a later failure stays too, a valid path like any other, and
-- so can leave its own derivation with only some outputs valid.
--
-- The caches are asked about every path before any is fetched, in
-- 'substitutionOrder', as upstream's worker at 2.24.9 starts the goal for
-- each, which asks about its path, before any of them has fetched one
-- (@Worker::run@ in worker.cc); a cache that cannot be asked ends the
-- attempt there, so the first cache that fails, or the first refusal, is
-- the one upstream reports.  The goals then run in that order
-- ('goalsFor').
--
-- The outcome is the worst of the paths' ('ClosureOutcome').
substituteClosure :: (Monad m) => SubstEffects s m -> [StorePath] -> m ClosureOutcome
substituteClosure effects paths = either ClosureQueryFailed (foldr (max . snd) ClosureComplete) . fst <$> goalsFor effects Map.empty paths

-- | The paths a substitution has reached, each with where its goal stands.
type Reached s = Map StorePath (Reach s)

-- | Where the goal for a path stands.  Upstream's worker keeps one goal for
-- a path, which every goal that needs the path waits on
-- (@Worker::makePathSubstitutionGoal@ in worker.cc), so a path is
-- substituted once however many paths reference it, and each of them
-- learns how it ended.
data Reach s
  = -- | The caches were asked about it and answered this, and its goal has
    -- not started.
    Asked !(Offer s)
  | -- | What it references is being realised, so reaching it again closes
    -- a cycle a cache declared, since a cache's declared references are
    -- not trusted to be acyclic: the cycle ends there, and the
    -- registration it reaches refuses the referent that is not valid.
    UnderWay
  | -- | Its goal ended with this outcome, after waiting last on the goals
    -- of these paths it references: those its last offer named, when what
    -- they came to ended the goal short of a fetch, and none otherwise.
    Ended !ClosureOutcome ![StorePath]

-- | Run the goals for several paths, as upstream's worker runs the goals
-- another goal waits on, and say how each ended, each path with its
-- outcome, in the 'substitutionOrder' of the paths given, which is the
-- order their goals run in.  Each path not reached already is reached in
-- 'substitutionOrder' ('reach'), so the caches are asked about every one
-- that is not valid, and then each goal runs to its end in that order.
-- A cache that cannot be asked ends them where it does ('Left'), as
-- upstream's goal throws then, which ends the build.
--
-- Without @keep-going@, which a realisation here does not take, the goal
-- waiting on these stops waiting at the first of them that fails and drops
-- the rest (@Goal::waiteeDone@ at 2.24.9, @Goal::work@ in goal.cc at
-- 2.36.0).  A dropped goal already copying its path finishes the copy, and
-- one still waiting on what its path references is cancelled, so timing
-- decides only whether those land.  Running each goal to its end is the
-- reading where every copy has started by the time one fails, and every one
-- lands.
goalsFor :: (Monad m) => SubstEffects s m -> Reached s -> [StorePath] -> m (Either Text [(StorePath, ClosureOutcome)], Reached s)
goalsFor effects reached paths = do
  found <- runExceptT (traverse (\path -> (,) path <$> ExceptT (reach effects path)) [path | path <- ordered, Map.notMember path reached])
  either (\failure -> pure (Left failure, reached)) (\reaches -> inTurn (Map.union reached (Map.fromList reaches)) ordered) found
  where
    ordered = sortOn substitutionOrder (Set.toList (Set.fromList paths))
    inTurn known [] = pure (Right [], known)
    inTurn known (path : rest) = do
      (outcome, deeper) <- goalFor effects known path
      case outcome of
        ClosureQueryFailed failure -> pure (Left failure, deeper)
        _ -> first (fmap ((path, outcome) :)) <$> inTurn deeper rest

-- | Reach a path for the first time: a valid one has ended complete, and
-- the caches are asked about any other, which is the 'Left' when one of
-- them cannot be asked.
reach :: (Monad m) => SubstEffects s m -> StorePath -> m (Either Text (Reach s))
reach effects path =
  seValid effects path >>= \case
    True -> pure (Right (Ended ClosureComplete []))
    False ->
      seReferences effects path <&> \case
        QueryFailed failure -> Left failure
        offer -> Right (Asked offer)

-- | The goal for a path, whether a substitution was given it or reached it
-- as something a path references, reaching it first if it has not been
-- ('reach').  One that ended answers as it ended, and one under way closes
-- a cycle ('UnderWay') and is complete.  Any other is substituted from
-- what the caches answered about it.
goalFor :: (Monad m) => SubstEffects s m -> Reached s -> StorePath -> m (ClosureOutcome, Reached s)
goalFor effects reached path = case Map.lookup path reached of
  Just (Ended outcome _) -> pure (outcome, reached)
  Just UnderWay -> pure (ClosureComplete, reached)
  Just (Asked offer) -> do
    (outcome, waitedOn, deeper) <- fromOffer effects (Map.insert path UnderWay reached) path NoneFailed offer
    pure (outcome, Map.insert path (Ended outcome waitedOn) deeper)
  Nothing -> reach effects path >>= either (\failure -> pure (ClosureQueryFailed failure, reached)) (\found -> goalFor effects (Map.insert path found reached) path)

-- | Whether a cache has failed to deliver a path, which upstream's goal for
-- the path records as @substituterFailed@.
data Attempts = NoneFailed | SomeFailed

-- | Substitute a path that is not valid from what a cache offered, as
-- upstream's goal for it does (@PathSubstitutionGoal::init@ and
-- @tryToRun@ at 2.24.9).  What that cache says the path references is
-- realised first, then the path is fetched from it and registered.  A path
-- that does not arrive is asked of the caches after that one, and the
-- next that offers it is tried the same way, its own references first.
-- Once no cache is left the path failed if a cache failed to deliver it,
-- and is otherwise unavailable, as a path no cache delivers and none
-- failed to counts as one no cache offered.  A reference that cannot be
-- realised ends the goal, whatever later caches offer, as upstream's goal
-- for a path is done once a reference's goal fails; the paths whose goals
-- it waited on then come with the outcome, and none otherwise.
fromOffer :: (Monad m) => SubstEffects s m -> Reached s -> StorePath -> Attempts -> Offer s -> m (ClosureOutcome, [StorePath], Reached s)
fromOffer effects reached path attempts = \case
  NotOffered -> pure (ranOut attempts, [], reached)
  QueryFailed failure -> pure (ClosureQueryFailed failure, [], reached)
  Offered substitute references -> do
    (held, deeper) <- referencesOf effects reached path references
    case held of
      ClosureComplete ->
        seFetch effects path substitute >>= \case
          Fetched -> pure (ClosureComplete, [], deeper)
          NotFetched why -> seNextOffer effects path substitute >>= fromOffer effects deeper path (attemptsAfter why attempts)
      _ -> pure (held, referenced path references, deeper)

-- | A path's attempts once a cache has not delivered it, for this reason.
attemptsAfter :: Undelivered -> Attempts -> Attempts
attemptsAfter DeliveryFailed _ = SomeFailed
attemptsAfter Gone attempts = attempts

-- | What a path no cache is left to offer comes to: failed when a cache
-- failed to deliver it, and otherwise unavailable.
ranOut :: Attempts -> ClosureOutcome
ranOut SomeFailed = ClosureFailed
ranOut NoneFailed = ClosureUnavailable

-- | Realise what a path references, every one of them ('goalsFor'), and
-- say what that comes to for the path's goal, as upstream's goal reads the
-- goals it waited on (@PathSubstitutionGoal::tryToRun@ at 2.24.9,
-- @PathSubstitutionGoal::substitute@ at 2.36.0), from those it counted
-- ('countedFailures'): complete when it counted none, as each landed;
-- otherwise incomplete when one it counted had no substitute, or lacked
-- something of its own; and otherwise a reference failed, as its own
-- substitute or one for something it references failed.  A failed query
-- is passed on.  A path's reference to itself is none.
referencesOf :: (Monad m) => SubstEffects s m -> Reached s -> StorePath -> [StorePath] -> m (ClosureOutcome, Reached s)
referencesOf effects reached path references = do
  (outcomes, deeper) <- goalsFor effects reached (referenced path references)
  pure (either ClosureQueryFailed (heldBy . countedFailures deeper) outcomes, deeper)
  where
    heldBy = \case
      Counted [] Nothing -> ClosureComplete
      Counted (_ : _) _ -> ClosureIncomplete
      Counted [] (Just _) -> ClosureReferenceFailed

-- | What a path references, less the path itself, which is no reference
-- its goal waits on.
referenced :: StorePath -> [StorePath] -> [StorePath]
referenced path = filter (/= path)

-- | How a goal waiting on a path's goal takes the way it ended, as
-- upstream's goal counts the goals it waits on.
data Ending
  = -- | The path landed, or was valid already.
    EndedComplete
  | -- | No cache supplied the path or something it references: counted as
    -- failed, and the wait for the others goes on.
    EndedLacking
  | -- | The path's substitute, or one for something it references, failed:
    -- counted as failed, and the wait ends there.  A failed query ends it
    -- too, as it ends the call.
    EndedFailing

-- | How a goal waiting on a path's goal takes an outcome ('Ending').
endingOf :: ClosureOutcome -> Ending
endingOf = \case
  ClosureComplete -> EndedComplete
  ClosureUnavailable -> EndedLacking
  ClosureIncomplete -> EndedLacking
  ClosureReferenceFailed -> EndedFailing
  ClosureFailed -> EndedFailing
  ClosureQueryFailed _ -> EndedFailing

-- | The goals a goal counts as failed once those it waited on are done
-- ('countedFailures'): those that wanted a substitute, in the order their
-- goals ran, and the failure that ended the wait, if one did.
data Counted = Counted ![StorePath] !(Maybe StorePath)

-- | The goals a goal counts as failed once those it waited on are done, as
-- upstream's goal counts them, given the paths the substitution reached
-- and each path waited on with how its goal ended, in the order their
-- goals ran ('goalsFor').  A goal that ends tells each goal waiting on it,
-- every one before any of them runs again: each counts it if it did not
-- land, and one that failed ends the wait, so that the waiting goal
-- counts nothing that ends after it.  So the first that failed is
-- counted, and none after it, and with none failed every goal that wanted
-- a substitute is.  One that wanted a substitute is not counted where it
-- ends after a failure the waiting goal took, and is counted otherwise
-- ('mayEndBefore'): in the reading 'goalsFor' takes, it ended before the
-- failure, as a goal no cache can supply ends once the caches have
-- answered, before any substitute fails.
countedFailures :: Reached s -> [(StorePath, ClosureOutcome)] -> Counted
countedFailures reached waited = case failing of
  [] -> Counted lacking Nothing
  firstFailure : _ -> Counted (mayEndBefore reached (Set.fromList failing) lacking) (Just firstFailure)
  where
    failing = [path | (path, outcome) <- waited, EndedFailing <- [endingOf outcome]]
    lacking = [path | (path, outcome) <- waited, EndedLacking <- [endingOf outcome]]

-- | Of the paths given last, those whose goals, in a substitution that
-- reached these paths, may end before a goal among the failures given has
-- ended: every one but those that end after one of them however the
-- goals' work interleaves.  A goal is woken by the first goal it waits on
-- to fail, or where none fails by the last of them, and ends only after
-- it is woken.  So it ends after one of the failures when each goal it
-- waits on that fails is one of them or ends after one, and, where none
-- fails, when any goal it waits on is or does.  A goal that waited on
-- nothing short of its fetch ends after none, and so does one a cycle a
-- cache declared reaches again.
mayEndBefore :: Reached s -> Set StorePath -> [StorePath] -> [StorePath]
mayEndBefore reached failures = (`evalState` Map.empty) . filterM (fmap not . visit)
  where
    -- A path's answer is kept once it is known; while it is being found
    -- it reads False, which is what a cycle reaching the path again gets.
    visit :: StorePath -> State (Map StorePath Bool) Bool
    visit path =
      gets (Map.lookup path) >>= \case
        Just known -> pure known
        Nothing -> do
          modify' (Map.insert path False)
          after <- case Map.lookup path reached of
            Just (Ended _ waitedOn) -> following waitedOn
            _ -> pure False
          after <$ modify' (Map.insert path after)
    following waitedOn = case [path | path <- waitedOn, EndedFailing <- [endingAt path]] of
      [] -> or <$> traverse atOrAfter waitedOn
      failed -> and <$> traverse atOrAfter failed
    atOrAfter path
      | Set.member path failures = pure True
      | otherwise = visit path
    endingAt path = case Map.lookup path reached of
      Just (Ended outcome _) -> endingOf outcome
      _ -> EndedComplete

-- | The paths whose goals a goal that waited on them counts as failed once
-- they are done ('countedFailures').
failedGoals :: Reached s -> [(StorePath, ClosureOutcome)] -> [StorePath]
failedGoals reached waited = case countedFailures reached waited of
  Counted lacking failure -> lacking ++ maybeToList failure

-- | The order upstream's worker runs the substitution goals of several
-- paths in: by key, @a$@ then the path's name, @$@ and the path
-- (@PathSubstitutionGoal::key@ in substitution-goal.hh, @Worker::run@ in
-- worker.cc).  A @$@ sorts before every character a store path name may
-- hold, so the keys sort as the names do and then as the paths do.
substitutionOrder :: StorePath -> (Text, StorePath)
substitutionOrder path = (spName path, path)

-- | Upstream's refusal to substitute a path where nothing may be written,
-- which its substitution goal throws in a read-only evaluation before it
-- asks any cache (@PathSubstitutionGoal::init@ in substitution-goal.cc).
-- The path is named under the logical store directory, as upstream's
-- @printStorePath@ names it.
noWriteAccessMessage :: StorePath -> Text
noWriteAccessMessage path = "cannot substitute path '" <> storePathToText defaultStoreDir path <> "' - no write access to the Nix store"

-- | How a path was made valid ('Nix.Builder.ensurePath'), as upstream's
-- goal for substituting a path reports a success.
data PathEnsured
  = -- | The store held it already.
    PathWasValid
  | -- | It was substituted, with what it references.
    PathSubstituted
  deriving (Eq, Show)

-- | Why a path could not be made valid, as upstream's goal for
-- substituting it fails (@PathSubstitutionGoal::substitute@ in
-- substitution-goal.cc at 2.36.0) and its worker's @ensurePath@ then
-- throws (@Worker::ensurePath@ in build\/entry-points.cc).
data EnsureFailure
  = -- | No cache offers the path, or none that offers it delivered it:
    -- upstream's @NoSubstituters@.
    NoSubstituter !StorePath
  | -- | A cache offers the path, and something it references could not
    -- be substituted, as no cache supplied it or its substitute failed:
    -- upstream's @DependencyFailed@.
    ReferencesUnsubstituted !StorePath
  | -- | A cache could not be asked, with why, which upstream's goal
    -- throws.
    CacheUnasked !Text
  deriving (Eq, Show)

-- | An 'EnsureFailure' in upstream's words, the path named under the
-- logical store directory, as upstream's @printStorePath@ names it.
ensureFailureMessage :: EnsureFailure -> Text
ensureFailureMessage = \case
  NoSubstituter path -> "path '" <> storePathToText defaultStoreDir path <> "' is required, but there is no substituter that can build it"
  ReferencesUnsubstituted path -> "some references of path '" <> storePathToText defaultStoreDir path <> "' could not be realised"
  CacheUnasked why -> why

-- ---------------------------------------------------------------------------
-- Whether a derivation may be substituted
-- ---------------------------------------------------------------------------

-- | Upstream's @substitute@ and @always-allow-substitutes@ settings, which
-- together decide whether a derivation's outputs may be substituted
-- (@DerivationGoal::haveDerivation@ in derivation-goal.cc).
data SubstitutesSetting
  = -- | A derivation's @allowSubstitutes@ attribute decides, upstream's
    -- default.
    HeedAllowSubstitutes
  | -- | Every derivation may be substituted, whatever its attribute says.
    AlwaysAllowSubstitutes
  | -- | No derivation may be substituted, whatever its attribute says:
    -- upstream's @substitute = false@.
    NoSubstitutes
  deriving (Eq, Show)

-- | Whether a derivation's own outputs may come from a cache.
data Substitutes
  = MaySubstitute
  | MustBuild
  deriving (Eq, Show)

-- | Whether a derivation's own outputs may come from a cache, given its
-- options ('derivationOptions') and upstream's @substitute@ and
-- @always-allow-substitutes@ settings.  Under 'NoSubstitutes' none may,
-- as upstream starts no substitution for a derivation's outputs while
-- @substitute@ is false, and under 'AlwaysAllowSubstitutes' every one
-- may; otherwise @allowSubstitutes@ decides.  The options are read before
-- the settings are asked, so one that cannot be read is refused under
-- either of those settings too.
--
-- The rule covers a derivation's own outputs alone.  A path that another
-- substituted output references is substituted as a path, whichever
-- derivation built it: upstream's goal for a path never reads the
-- attribute.
substitutesAllowed :: SubstitutesSetting -> DerivationOptions -> Substitutes
substitutesAllowed NoSubstitutes _ = MustBuild
substitutesAllowed AlwaysAllowSubstitutes _ = MaySubstitute
substitutesAllowed HeedAllowSubstitutes options = bool MustBuild MaySubstitute (optionsAllowSubstitutes options)

-- ---------------------------------------------------------------------------
-- Realising a graph
-- ---------------------------------------------------------------------------

-- | What a failed substitute leads to: upstream's @fallback@ setting, which
-- its @--fallback@ flag turns on.
data Fallback
  = -- | The build stops and names @--fallback@, upstream's default.
    NoFallback
  | -- | The derivation builds from source instead.
    BuildFromSource
  deriving (Eq, Show)

-- | What a build does with the derivation it was asked for: upstream's
-- @BuildMode@, less @bmRepair@.
data BuildMode
  = -- | Make its outputs valid, upstream's @bmNormal@.
    BuildNormal
  | -- | Build it again beside its valid outputs and compare each with the
    -- one the store holds: upstream's @bmCheck@.
    BuildCheck
  deriving (Eq, Show)

-- | The settings that decide how a graph is realised, as upstream's
-- @fallback@, @substitute@ and @always-allow-substitutes@ do.  What is
-- done with the derivation asked for is the 'BuildMode' a call to
-- 'realise' is given, as upstream's @Store::buildPaths@ is given its mode
-- with each call.
data RealiseSettings = RealiseSettings
  { rsFallback :: !Fallback,
    rsSubstitutes :: !SubstitutesSetting
  }
  deriving (Eq, Show)

-- | Why realising a graph stopped.
data RealiseFailure
  = -- | A derivation failed to build, or was refused a build before any
    -- builder ran, with what upstream records of that and the report, as
    -- bytes, since a builder's report may end in lines it wrote
    -- ('buildLogTailMessage').
    BuildFailed !BuildFault !ByteString
  | -- | A cache could not be asked about a path ('QueryFailed').
    CacheQueryFailed !Text
  | -- | A substitute for this derivation's outputs, or for something they
    -- reference, failed under 'NoFallback'.
    SubstitutesFailed !StorePath
  | -- | A derivation's attributes or options could not be read
    -- ('derivationAttrs', 'derivationOptions'), or its outputs make no kind
    -- of derivation ('Nix.Derivation.derivationType').
    InvalidDerivation !Text
  | -- | Under 'BuildCheck', an output asked of this derivation is not
    -- valid and no cache supplied it, so a rebuild has nothing to be
    -- compared with.
    OutputsNotValid !StorePath
  | -- | Under 'BuildCheck', rebuilding this derivation gave this output
    -- other contents than the store holds, and the rebuild was kept or
    -- discarded ('OutputDiffers').
    NotDeterministic !StorePath !StorePath !DifferingRebuild
  | -- | Under 'BuildCheck', the graph holds no derivation at the root, so
    -- nothing was built again or compared.
    MissingDerivation !StorePath
  | -- | A dependent asked this derivation for outputs it does not have,
    -- named in order.
    MissingOutputs !StorePath !(NonEmpty Text)
  | -- | A fixed-output derivation's output was refused, with what
    -- upstream records of that and the builder's report.
    FixedOutputRejected !BuildFault !Text
  | -- | Under 'NoSubstitutes', this input source of the derivation at
    -- this path, which was to be built, is not valid.  It ends the call
    -- ('failureReach'), as upstream's goal throws it.
    MissingSource !StorePath !StorePath
  | -- | The derivation, at this path and as given, was not built because
    -- these of its input sources did not arrive: those the goal that
    -- waited on their substitution counted as failed ('failedGoals').
    SourcesFailed !StorePath !Derivation !(NonEmpty StorePath)
  | -- | An error ended the build that upstream's goals throw, as a build
    -- that could not be set up or finished does, with its message, as
    -- bytes.  It ends the call ('failureReach').
    BuildErrored !ByteString
  deriving (Eq, Show)

-- | How a derivation's build failed ('reBuild', 'reCheck').
data FailedBuild
  = -- | The builder failed, what it left was refused, or the build was
    -- refused before any builder ran ('InputRejectedFault'), with what
    -- upstream records of that and the report, as bytes ('BuildFailed').
    BuilderStopped !BuildFault !ByteString
  | -- | A fixed output had other contents than the derivation fixes, or
    -- referenced a store path, with what upstream records of that and the
    -- report.
    FixedOutputMismatch !BuildFault !Text
  | -- | An error that upstream's goals throw ended the build, with its
    -- message, as bytes: the build could not be set up or finished, which
    -- is not a builder's failure.
    BuildThrew !ByteString
  deriving (Eq, Show)

-- | What upstream's worker records of a failed build, which the exit
-- status of the call is composed from ('realiseFailureStatus') and the
-- kind of failure a daemon's result gives it: whether the builder failed
-- for good, or for a reason that may not recur, whether it ran past a
-- limit, whether a fixed output's hash was wrong, and whether the outputs
-- were refused.
data BuildFault
  = -- | Upstream's @PermanentFailure@: the builder of a derivation upstream
    -- sandboxes failed.
    PermanentFault
  | -- | Upstream's @TransientFailure@: the builder of a derivation upstream
    -- does not sandbox failed, of which it records nothing.
    TransientFault
  | -- | Upstream's @HashMismatch@: a fixed output's hash was not the one
    -- its derivation fixes.
    HashMismatchFault
  | -- | Upstream's @OutputRejected@: the builder ended well and what it made
    -- was refused for another reason, of which upstream records nothing.
    OutputRejectedFault
  | -- | Upstream's @InputRejected@: the build was refused before a builder
    -- was run, which upstream also counts a permanent failure.
    InputRejectedFault
  | -- | Upstream's @TimedOut@: the builder ran past @timeout@ or
    -- @max-silent-time@ and was killed ("Nix.Builder.Timeout").
    TimedOutFault
  deriving (Eq, Show)

-- | The failure a failed build stops a realisation with.
buildFailure :: FailedBuild -> RealiseFailure
buildFailure = \case
  BuilderStopped fault report -> BuildFailed fault report
  FixedOutputMismatch fault report -> FixedOutputRejected fault report
  BuildThrew report -> BuildErrored report

-- | A failure as the build reports it, given the directory the store's
-- files are in, each in upstream's words: a failed substitute less the
-- space upstream's message ends in, a check that cannot start, a check
-- that found a difference, with each path in double quotes as upstream
-- quotes a path and the rebuilt output named where it was kept, a root
-- the graph does not hold as upstream reports a derivation it cannot
-- load, an output asked of a derivation that does not have it, an input
-- source that is not valid where substitution is disabled, and a
-- derivation not built for input sources that were not substituted,
-- which counts them ('dependenciesFailed').
--
-- Of several outputs asked that a derivation does not have the message
-- names the first alone, in the order of the outputs' names: upstream
-- has a goal for each output asked, and the first of them ends the call
-- (@DerivationGoal::checkPathValidity@ in derivation-goal.cc at 2.36.0;
-- 2.34.9's goal refuses the name as it is made, saying @does not have
-- output@, and 2.24.9 has one goal, which names them all).
--
-- A check that cannot start is followed by the two lines of upstream's
-- hint, each a line of the message as upstream's format string has them
-- (@DerivationGoal::haveDerivation@ in derivation-goal.cc at 2.34.9 and
-- 2.36.0; 2.24.9 gives the first line alone), the second indented under
-- the first's text.  Whatever prints the message lays its lines out
-- under its lead ("Nix.Logger"), and a daemon sends it as it is.
--
-- A @.drv@ is named under the logical store directory, wherever the
-- store's files live, as upstream names one: a store kept elsewhere
-- still has @/nix/store@ as its store directory, and only the directory
-- its files are in moves.  The output that differs is named where its
-- files are, as upstream names it, which is also how a build prints the
-- output it made.
realiseFailureMessage :: StoreDir -> RealiseFailure -> ByteString
realiseFailureMessage realDir failure = case failure of
  BuildFailed _ report -> report
  FixedOutputRejected _ report -> TE.encodeUtf8 report
  BuildErrored report -> report
  CacheQueryFailed queryFailure -> TE.encodeUtf8 queryFailure
  InvalidDerivation problem -> TE.encodeUtf8 problem
  SubstitutesFailed drvPath ->
    TE.encodeUtf8 $
      "some substitutes for the outputs of derivation '"
        <> logical drvPath
        <> "' failed (usually happens due to networking issues); try '--fallback' to build derivation from source"
  OutputsNotValid drvPath ->
    TE.encodeUtf8 $
      "some outputs of '"
        <> logical drvPath
        <> "' are not valid, so checking is not possible\n"
        <> "Hint: --rebuild and --check error if the derivation was not previously built and cannot be substituted.\n"
        <> "      Remove it to perform a fresh build, or use --repair to rewrite missing or corrupted builds in the store."
  NotDeterministic drvPath output rebuild ->
    TE.encodeUtf8 $
      "derivation '"
        <> logical drvPath
        <> "' may not be deterministic: output "
        <> quotedPath (storePathToFilePath realDir output)
        <> " differs"
        <> case rebuild of
          RebuildDiscarded -> ""
          RebuildKept -> " from " <> quotedPath (checkedOutputPath realDir output)
  MissingDerivation drvPath ->
    TE.encodeUtf8 ("cannot build missing derivation '" <> logical drvPath <> "'")
  MissingOutputs drvPath names ->
    TE.encodeUtf8 (absentOutputMessage drvPath (NE.head names))
  MissingSource source drvPath ->
    TE.encodeUtf8 ("dependency '" <> logical source <> "' of '" <> logical drvPath <> "' does not exist, and substitution is disabled")
  SourcesFailed drvPath drv sources -> TE.encodeUtf8 (cannotBuildMessage drvPath (Just drv) (dependenciesFailed (length sources)))
  where
    logical = storePathToText defaultStoreDir
    quotedPath path = "\"" <> T.pack path <> "\""

-- | The failure for a derivation that defines no output, which a build of
-- it ends in, and a check asked for every output of it, which is none.
noOutputsMessage :: Text
noOutputsMessage = "no outputs defined"

-- | Upstream's report that a derivation cannot be built, for the reason
-- given, which has no full stop of its own: the derivation named under the
-- logical store directory, as 'realiseFailureMessage' names one, then the
-- reason, then the paths of its outputs, each on a line of its own and in
-- order.  Upstream reports a builder that failed and a dependency that
-- failed so.  After a builder that failed it adds the tail of the build
-- log ('buildLogTailMessage'), only when its logger has not printed the
-- log: the command line prints every line, so no tail follows there, and
-- a daemon's report has one.  The message is plain, as the messages
-- nova-nix composes are ("Nix.Daemon.Ops"): upstream puts red around the
-- builder's ending and magenta around the derivation's name, and neither
-- is here.  The tail's lines are a builder's own bytes and keep theirs.
cannotBuildMessage :: StorePath -> Maybe Derivation -> Text -> Text
cannotBuildMessage drvPath drv reason =
  "Cannot build '" <> spelled drvPath <> "'.\nReason: " <> reason <> "." <> foldMap outputPaths drv
  where
    spelled = storePathToText defaultStoreDir
    outputPaths built = case Set.toAscList (Set.fromList (map doPath (drvOutputs built))) of
      [] -> ""
      paths -> "\nOutput paths:" <> foldMap (("\n  " <>) . spelled) paths

-- | The report of a build refused before any builder runs, given the
-- derivation, why it is refused and what to do about it: the derivation
-- named under the logical store directory as 'cannotBuildMessage' names one,
-- then a @Reason:@ line and a @Hint:@ line, which is the layout of
-- upstream's refusal of a build because local builds are disabled
-- (@max-jobs = 0@).  It lists no output paths and ends without a full
-- stop.  The message is plain, as 'cannotBuildMessage' is.
refusedBuildMessage :: StorePath -> Text -> Text -> Text
refusedBuildMessage drvPath reason hint =
  "Cannot build '" <> storePathToText defaultStoreDir drvPath <> "'.\nReason: " <> reason <> "\nHint: " <> hint

-- | The command that shows a build's whole log: upstream's @nix log@ when
-- its @nix-command@ experimental feature is enabled, and otherwise
-- @nix-store -l@.
data LogCommand
  = NixLog
  | NixStoreLog
  deriving (Eq, Show)

-- | What upstream adds to the report that a builder failed when its logger
-- has not printed the build log, given the command that shows the log, the
-- derivation and the last lines of its log, oldest first: a line that
-- counts them, each of them after @> @, and the command, which names the
-- derivation under the logical store directory, on a line of its own.
-- Nothing is added where the builder wrote no line.  A line is the
-- builder's own bytes and goes into the report as they are, which is why
-- a report is bytes.  The command is plain, as the rest of the report is
-- ('cannotBuildMessage').
buildLogTailMessage :: LogCommand -> StorePath -> [ByteString] -> ByteString
buildLogTailMessage command drvPath = \case
  [] -> ""
  tailLines ->
    "\nLast "
      <> BS8.pack (show (length tailLines))
      <> " log lines:\n"
      <> foldMap (\line -> "> " <> line <> "\n") tailLines
      <> "For full logs, run:\n  "
      <> commandName
      <> " "
      <> TE.encodeUtf8 (storePathToText defaultStoreDir drvPath)
  where
    commandName = case command of
      NixLog -> "nix log"
      NixStoreLog -> "nix-store -l"

-- | Upstream's report that a derivation was not built because one it needs
-- failed ('cannotBuildMessage').  It counts the dependencies that failed:
-- a failed goal ends every other its dependent waits on unless
-- @keep-going@ is set, which a realisation here does not take, so the count
-- is one.
dependencyFailedMessage :: StorePath -> Maybe Derivation -> Text
dependencyFailedMessage drvPath drv = cannotBuildMessage drvPath drv (dependenciesFailed 1)

-- | Upstream's reason a derivation was not built, given how many of the
-- goals it waited on failed: the count, then @dependency@ for one and
-- @dependencies@ for any other count.
dependenciesFailed :: Int -> Text
dependenciesFailed count = T.pack (show count) <> noun <> " failed"
  where
    noun
      | count == 1 = " dependency"
      | otherwise = " dependencies"

-- | Upstream's exit status for a build whose one failure is a check that
-- found a difference: the check-mismatch bit and the two bits every
-- failing status carries, @0x08 | 0x60@.
checkMismatchStatus :: Int
checkMismatchStatus = 104

-- | Upstream's exit status for a build whose one failure is a permanent
-- one: the build-failure bit and the two bits, @0x04 | 0x60@.
permanentFailureStatus :: Int
permanentFailureStatus = 100

-- | Upstream's exit status for a build whose one failure is a hash
-- mismatch: the hash-mismatch bit, the build-failure bit a hash mismatch
-- also sets, and the two bits, @0x02 | 0x04 | 0x60@.
hashMismatchStatus :: Int
hashMismatchStatus = 102

-- | Upstream's exit status for a build whose one failure is a builder that
-- ran past a limit: the timeout bit, @0x01@, the build-failure bit,
-- @0x04@, which a timeout also sets, and the two bits every failing status
-- carries, @0x60@.
timedOutStatus :: Int
timedOutStatus = 101

-- | The exit status of every failure that is not one of a build's recorded
-- by upstream's worker: an error a command reports bare, a build that
-- could not be set up, a refused output.
ordinaryFailureStatus :: Int
ordinaryFailureStatus = 1

-- | The exit code a command exits with for a failure's status.  A daemon
-- before protocol 1.26 sends the status of its own error, which may be
-- zero, and upstream exits with it as it is, a success.
statusExitCode :: Int -> ExitCode
statusExitCode status
  | status == 0 = ExitSuccess
  | otherwise = ExitFailure status

-- | The exit status of a build that stopped with this failure, as
-- upstream composes it from what its worker recorded: a check that found
-- a difference, a permanent failure, a builder that ran past a limit and
-- a hash mismatch each exit with upstream's status for it, so a caller can
-- tell them apart, and every other failure exits 1.
realiseFailureStatus :: RealiseFailure -> Int
realiseFailureStatus failure = case failure of
  NotDeterministic {} -> checkMismatchStatus
  BuildFailed fault _ -> faultStatus fault
  FixedOutputRejected fault _ -> faultStatus fault
  BuildErrored _ -> ordinaryFailureStatus
  CacheQueryFailed _ -> ordinaryFailureStatus
  SubstitutesFailed _ -> ordinaryFailureStatus
  InvalidDerivation _ -> ordinaryFailureStatus
  OutputsNotValid _ -> ordinaryFailureStatus
  MissingDerivation _ -> ordinaryFailureStatus
  MissingOutputs _ _ -> ordinaryFailureStatus
  MissingSource _ _ -> ordinaryFailureStatus
  SourcesFailed {} -> ordinaryFailureStatus

-- | The exit status of a build whose one failure upstream records so.
faultStatus :: BuildFault -> Int
faultStatus = \case
  PermanentFault -> permanentFailureStatus
  HashMismatchFault -> hashMismatchStatus
  TransientFault -> ordinaryFailureStatus
  OutputRejectedFault -> ordinaryFailureStatus
  InputRejectedFault -> permanentFailureStatus
  TimedOutFault -> timedOutStatus

-- | How one derivation came to be realised.
data Realised
  = -- | Every output asked of it was already valid.
    AlreadyValid
  | -- | Every output asked of it that was not valid came from a cache.
    Substituted
  | -- | The derivation was built here, for an output asked of it that no
    -- cache supplied.  Others asked of it may have come from a cache
    -- first, and upstream reports the derivation built then too: at
    -- 2.24.9 its one goal for the derivation ends built
    -- (@DerivationGoal::buildDone@), and at 2.36.0 it reports the least of
    -- what became of each output (@DerivationTrampolineGoal::haveDerivation@).
    Built
  | -- | The derivation was built again here, and every output came out as
    -- the store holds it ('BuildCheck').
    Checked
  deriving (Eq, Show)

-- | What building a derivation again beside its valid outputs found.
data CheckVerdict
  = -- | Every output came out as the store holds it.
    OutputsMatch
  | -- | This output came out with other contents, and its rebuild was
    -- kept or discarded.  It is the first that did, in the order the
    -- outputs are compared in.
    OutputDiffers !StorePath !DifferingRebuild
  deriving (Eq, Show)

-- | What became of a rebuilt output that differs from the valid one.
data DifferingRebuild
  = -- | It was discarded with everything else the rebuild wrote.
    RebuildDiscarded
  | -- | It was kept beside the valid output ('checkedOutputPath'), as
    -- upstream keeps it under @keep-failed@.
    RebuildKept
  deriving (Eq, Show)

-- | Where a check keeps the rebuild of an output that differs, given the
-- directory the store's files are in: the output's path with @.check@
-- after it, where upstream keeps it.  Nothing registers it, so it is not
-- a valid path.
checkedOutputPath :: StoreDir -> StorePath -> FilePath
checkedOutputPath realDir output = storePathToFilePath realDir output <> ".check"

-- | What realising a graph needs from the outside.
data RealiseEffects s m = RealiseEffects
  { -- | The store and caches, which also say whether an output is valid.
    reSubst :: !(SubstEffects s m),
    -- | Build one derivation, whose inputs are realised and whose input
    -- sources are valid, given its @.drv@ path and the outputs the request
    -- that led to the build asks of it.  A build makes every output that
    -- is not valid, and leaves one that is, such as one a cache supplied
    -- first, as the store holds it, as upstream's builder does; so the
    -- store's builder leaves the outputs asked unread, and they say what
    -- the build was for.
    reBuild :: !(Derivation -> StorePath -> Set Text -> m (Either FailedBuild ())),
    -- | Build one derivation, whose inputs are realised and whose input
    -- sources are valid, again beside its valid outputs, given its @.drv@
    -- path and the outputs asked of it, at least one, each of them valid,
    -- and compare each valid output with what the store holds.  It
    -- registers nothing, and keeps nothing it built but a rebuild that
    -- differs, where the verdict says it was kept.
    reCheck :: !(Derivation -> StorePath -> NonEmpty DerivationOutput -> m (Either FailedBuild CheckVerdict))
  }

-- | Realise a graph from its root, or under 'BuildCheck' check the root
-- ('checkRoot').  Every other derivation in the graph is realised as
-- under 'BuildNormal', whatever the mode.  A derivation that is valid or
-- substituted takes its inputs out of the work, and what remains builds
-- leaves first.
--
-- Each derivation is realised for the outputs asked of it, as upstream's
-- goal for it is (@DerivationGoal@'s @wantedOutputs@ at 2.24.9): the root
-- for every output, and each input for the outputs its dependent names
-- ('dnDeps').  Only those are checked for validity and substituted
-- (@checkPathValidity@, @haveDerivation@), so an output nothing asks for
-- is neither fetched nor a reason to build, and asking for one the
-- derivation does not have fails ('MissingOutputs').  Each is substituted
-- on its own ('substituteClosure'), as upstream gives each a goal of its
-- own (@DerivationGoal@ for one output at 2.36.0), so one a cache holds
-- arrives though another is short, and the derivation is built only while
-- one is.  A build makes every output.
--
-- The graph has to be acyclic ('Nix.DependencyGraph.topoSort' decides that).
realise :: (Monad m) => RealiseSettings -> BuildMode -> RealiseEffects s m -> DepGraph -> StorePath -> m (Either RealiseFailure ())
realise settings mode effects graph root = case mode of
  BuildNormal -> bimap stoppedFailure (const ()) <$> realiseNode settings effects graph nothingRealised (root, everyOutput)
  BuildCheck -> first stoppedFailure <$> checkRoot settings effects graph (root, everyOutput)
  where
    everyOutput = maybe Set.empty (outputNames . dnDerivation) (Map.lookup root (unDepGraph graph))

-- | What has been realised so far: the outputs of each derivation, those
-- a request for them found valid or substituted and every output of one
-- that was built, and how each derivation was last realised.
data RealisedOutputs = RealisedOutputs
  { roOutputs :: !(Map StorePath (Set Text)),
    roStatuses :: !(Map StorePath Realised)
  }

-- | Nothing realised yet.
nothingRealised :: RealisedOutputs
nothingRealised = RealisedOutputs Map.empty Map.empty

-- | Record outputs of a derivation as realised.
withOutputs :: StorePath -> Set Text -> RealisedOutputs -> RealisedOutputs
withOutputs node outputs realised = realised {roOutputs = Map.insertWith Set.union node outputs (roOutputs realised)}

-- | Where realising stopped: the derivation whose own realisation
-- failed, why, what had been realised by then, and the derivations whose
-- inputs were being realised when it did, outermost first, each of which
-- waited on the one it needed.
data Stopped = Stopped !StorePath !RealiseFailure !RealisedOutputs ![DepNode]

-- | Why realising stopped.
stoppedFailure :: Stopped -> RealiseFailure
stoppedFailure (Stopped _ failure _ _) = failure

-- | Where realising stopped when a derivation, whose input it was, waited
-- on the input.
waitingOn :: DepNode -> Stopped -> Stopped
waitingOn depNode (Stopped failedAt failure progress through) = Stopped failedAt failure progress (depNode : through)

-- | The names of a derivation's outputs.
outputNames :: Derivation -> Set Text
outputNames = Set.fromList . map doName . drvOutputs

-- | The paths of a derivation's outputs that have one of the names.
namedOutputPaths :: Set Text -> Derivation -> [StorePath]
namedOutputPaths names drv = [doPath output | output <- drvOutputs drv, doName output `Set.member` names]

-- | Whether every one of the paths is valid.
allValid :: (Monad m) => RealiseEffects s m -> [StorePath] -> m Bool
allValid effects = fmap and . traverse (seValid (reSubst effects))

-- | Check the root for the outputs asked of it: upstream's
-- @DerivationGoal@ under @bmCheck@ (derivation-goal.cc at 2.24.9 and
-- 2.36.0), which @nix-build --check@ asks for the output it selected.
--
-- Asking for an output the derivation does not have fails the check, and
-- so does asking for none ('askedOutputs').  An output asked for that is
-- not valid is substituted first, each on its own, as under any mode
-- (@haveDerivation@ starts the substitution goals before it looks at the
-- mode again), and a derivation still short of one cannot be checked
-- (@outputsSubstitutionTried@ at 2.24.9), though the outputs that arrived
-- stay valid.  That error comes before any input is looked at.  An output
-- nothing asks for need not be valid, and no cache is asked for it.
--
-- With the outputs asked for valid the inputs are realised as under
-- 'BuildNormal' (@gaveUpOnSubstitution@ gives each input's goal
-- @bmNormal@): the rebuild needs them, and a root that was substituted
-- never fetched them.  Then its input sources are made valid, as for a
-- build ('sourcesRealised'), and the derivation is built again and
-- compared ('reCheck').
--
-- The derivation's options and kind are read before its outputs are
-- looked at, as 'realiseNode' reads them ('goalOptions').
--
-- A root the graph does not hold fails the check, where 'realiseNode' has
-- nothing to realise for such a node: a check that compared nothing has
-- not passed.
checkRoot :: (Monad m) => RealiseSettings -> RealiseEffects s m -> DepGraph -> (StorePath, Set Text) -> m (Either Stopped ())
checkRoot settings effects graph (root, wanted) = case Map.lookup root (unDepGraph graph) of
  Nothing -> pure (rootFailed (MissingDerivation root))
  Just depNode ->
    let drv = dnDerivation depNode
     in either (pure . rootFailed) (uncurry (checkAllowed depNode)) $ do
          options <- first InvalidDerivation (goalOptions root drv)
          (,) (substitutesAllowed (rsSubstitutes settings) options) <$> askedOutputs root drv wanted
  where
    rootFailed failure = Left (Stopped root failure nothingRealised [])
    checkAllowed depNode allowed asked = do
      let outputs = map doPath (NE.toList asked)
      valid <- allValid effects outputs
      if valid
        then rebuild depNode asked
        else do
          substituted <- outputsFromCaches effects allowed outputs
          case (substituted, substitutionStop (rsFallback settings) root substituted) of
            (ClosureComplete, _) -> rebuild depNode asked
            (_, Just failure) -> pure (rootFailed failure)
            (_, Nothing) -> pure (rootFailed (OutputsNotValid root))
    rebuild depNode asked = do
      let drv = dnDerivation depNode
      inputs <- realiseAll settings effects graph (withOutputs root (outputNames drv) nothingRealised) (Map.toList (dnDeps depNode))
      case inputs of
        Left stopped -> pure (Left (waitingOn depNode stopped))
        Right _ -> runExceptT (ExceptT (sourcesRealised settings effects root drv) *> ExceptT (first buildFailure <$> reCheck effects drv root asked)) <&> either rootFailed checked
    checked OutputsMatch = Right ()
    checked (OutputDiffers output differing) = rootFailed (NotDeterministic root output differing)

-- | The outputs of a derivation that a check is asked for by name, as
-- 'reCheck' takes them: the derivation's own, and at least one.  A name
-- the derivation has no output of fails the check ('MissingOutputs'), as
-- upstream's @checkPathValidity@ refuses it, so nothing past here is
-- asked for one.  So does asking for none, as a build that makes no
-- output fails ('noOutputsMessage'): a check that compared nothing has not
-- passed, and upstream's goal for a derivation takes at least one output
-- asked of it as given (@DerivationTrampolineGoal::haveDerivation@ in
-- derivation-trampoline-goal.cc at 2.36.0).  Only a caller of
-- 'realiseEach' can ask for none: a client names at least one output, and
-- a derivation with no outputs is refused before this ('goalOptions').
askedOutputs :: StorePath -> Derivation -> Set Text -> Either RealiseFailure (NonEmpty DerivationOutput)
askedOutputs root drv wanted = case NE.nonEmpty (Set.toAscList (wanted `Set.difference` outputNames drv)) of
  Just absent -> Left (MissingOutputs root absent)
  Nothing -> maybe (Left (BuildErrored (TE.encodeUtf8 noOutputsMessage))) Right (NE.nonEmpty [output | output <- drvOutputs drv, doName output `Set.member` wanted])

-- | Substitute outputs of a derivation, each on its own
-- ('substituteClosure'), if it may be substituted.  One that must build
-- asks no cache, which leaves it where one that no cache
-- holds is: upstream starts no substitution for it.
outputsFromCaches :: (Monad m) => RealiseEffects s m -> Substitutes -> [StorePath] -> m ClosureOutcome
outputsFromCaches _ MustBuild _ = pure ClosureUnavailable
outputsFromCaches effects MaySubstitute outputs = substituteClosure (reSubst effects) outputs

-- | Where a request for some of a derivation's outputs stands before
-- anything is substituted or built for it.
data Assessment
  = -- | Nothing is left to realise: the graph does not hold the
    -- derivation, or the outputs asked of it are realised already.
    NothingToRealise
  | -- | Every output asked of the derivation is valid.
    OutputsValid
  | -- | Some output asked of the derivation is not valid.  The paths are
    -- those of every output asked, and the derivation may or may not be
    -- substituted.
    OutputsWanted !DepNode ![StorePath] !Substitutes

-- | Assess a request against what has been realised so far, reading what
-- upstream's goal for it reads before it asks any cache: the derivation's
-- options and kind ('goalOptions'), whether it has every output asked,
-- whether those are valid, and, when one is not, whether the derivation
-- may be substituted.  A node outside the graph has nothing to realise.
assess ::
  (Monad m) =>
  RealiseSettings ->
  RealiseEffects s m ->
  DepGraph ->
  RealisedOutputs ->
  (StorePath, Set Text) ->
  m (Either RealiseFailure Assessment)
assess settings effects graph realised (node, wanted) = case Map.lookup node (unDepGraph graph) of
  Nothing -> pure (Right NothingToRealise)
  Just depNode
    | wanted `Set.isSubsetOf` Map.findWithDefault Set.empty node (roOutputs realised) -> pure (Right NothingToRealise)
    | otherwise -> either (pure . Left . InvalidDerivation) (parsed depNode) (goalOptions node (dnDerivation depNode))
  where
    parsed depNode options = case NE.nonEmpty (Set.toAscList (wanted `Set.difference` outputNames drv)) of
      Just absent -> pure (Left (MissingOutputs node absent))
      Nothing -> do
        valid <- allValid effects outputs
        pure . Right $
          if valid
            then OutputsValid
            else OutputsWanted depNode outputs (substitutesAllowed (rsSubstitutes settings) options)
      where
        drv = dnDerivation depNode
        outputs = namedOutputPaths wanted drv

-- | What upstream's goal for a derivation reads of it as it starts, before
-- it looks at the outputs, whatever the settings say: its options
-- ('readOptions'), and then the kind of derivation its outputs make, which
-- refuses outputs that make none ('derivationType').
goalOptions :: StorePath -> Derivation -> Either Text DerivationOptions
goalOptions drvPath drv = readOptions drvPath drv <* derivationType drv

-- | The options of the derivation at a @.drv@ path ('derivationOptions'),
-- read from its attributes ('derivationAttrs'), with a refusal reported
-- under the derivation's name as upstream's goal for it and its query of
-- what realising it would take report one ('attributeRefusal').
readOptions :: StorePath -> Derivation -> Either Text DerivationOptions
readOptions drvPath drv = derivationAttrs drvPath drv >>= first (attributeRefusal drvPath) . derivationOptions

-- | Realise one node for the outputs asked of it, threading what has been
-- realised so far.  A request for outputs already realised does nothing,
-- so a derivation several others ask the same of is realised once.  One
-- asking for an output not yet realised realises the node again, for the
-- outputs it asks for: upstream's worker drops a goal once it is done
-- (@Goal::amDone@ at 2.24.9), so a later request for the derivation starts
-- a goal of its own (@Worker::makeDerivationGoalCommon@).  A request is
-- recorded before the inputs are realised, so a cycle, which
-- 'Nix.DependencyGraph.topoSort' refuses, still ends.
--
-- An output asked of it that does not arrive builds the derivation once
-- its inputs are realised and then its input sources made valid
-- ('sourcesRealised'), unless its substitution stops the build
-- ('substitutionStop'), and no cache is asked about the outputs again, as
-- upstream's goal for the derivation asks none again, though an input may
-- have made valid what a substitute lacked.
realiseNode ::
  (Monad m) =>
  RealiseSettings ->
  RealiseEffects s m ->
  DepGraph ->
  RealisedOutputs ->
  (StorePath, Set Text) ->
  m (Either Stopped RealisedOutputs)
realiseNode settings effects graph realised request@(node, wanted) =
  assess settings effects graph realised request >>= either (pure . failedWith realised) realiseAssessed
  where
    failedWith done failure = Left (Stopped node failure done [])
    seen = withOutputs node wanted realised
    stopFor = substitutionStop (rsFallback settings) node
    realisedAs status done = Right done {roStatuses = Map.insert node status (roStatuses done)}
    realiseAssessed NothingToRealise = pure (Right realised)
    realiseAssessed OutputsValid = pure (realisedAs AlreadyValid seen)
    realiseAssessed (OutputsWanted depNode outputs allowed) = substituteOrBuild depNode outputs allowed
    substituteOrBuild depNode outputs allowed = do
      substituted <- outputsFromCaches effects allowed outputs
      case (substituted, stopFor substituted) of
        (ClosureComplete, _) -> pure (realisedAs Substituted seen)
        (_, Just failure) -> pure (failedWith realised failure)
        (_, Nothing) -> buildFromInputs depNode
    buildFromInputs depNode = do
      let drv = dnDerivation depNode
      inputs <- realiseAll settings effects graph seen (Map.toList (dnDeps depNode))
      case inputs of
        Left stopped -> pure (Left (waitingOn depNode stopped))
        Right done ->
          runExceptT (ExceptT (sourcesRealised settings effects node drv) *> ExceptT (first buildFailure <$> reBuild effects drv node wanted))
            <&> either (failedWith done) (\() -> realisedAs Built done {roOutputs = Map.insert node (outputNames drv) (roOutputs done)})

-- | The failure a substitution attempt for a derivation stops the build
-- with, if it stops it: a failed query always, and a failed substitute,
-- of an output or of something it references, unless the derivation may
-- build from source.
substitutionStop :: Fallback -> StorePath -> ClosureOutcome -> Maybe RealiseFailure
substitutionStop fallback drvPath outcome = case outcome of
  ClosureQueryFailed failure -> Just (CacheQueryFailed failure)
  ClosureFailed -> substitutesFailed
  ClosureReferenceFailed -> substitutesFailed
  ClosureComplete -> Nothing
  ClosureUnavailable -> Nothing
  ClosureIncomplete -> Nothing
  where
    substitutesFailed = case fallback of
      NoFallback -> Just (SubstitutesFailed drvPath)
      BuildFromSource -> Nothing

-- | Make valid the input sources of a derivation that is to be built, at
-- a @.drv@ path, once the outputs of its inputs are realised, as
-- upstream's goal that builds a derivation does before it builds it.  A
-- source the store holds is left as it is, and every other is substituted
-- with what it references, each on its own ('goalsFor'), whatever the
-- derivation's @allowSubstitutes@ says.  A cache that cannot be asked
-- stops the call ('CacheQueryFailed').  A source that does not arrive,
-- whether no cache supplied it or its substitute failed, leaves the
-- derivation unbuilt ('SourcesFailed'), counted as upstream's goal counts
-- the sources it waited on ('failedGoals'): 'BuildFromSource' has no
-- source to build it from.  Under 'NoSubstitutes' no cache is asked, and the first source
-- that is not valid, in the order of their paths, stops the call
-- ('MissingSource').
sourcesRealised :: (Monad m) => RealiseSettings -> RealiseEffects s m -> StorePath -> Derivation -> m (Either RealiseFailure ())
sourcesRealised settings effects drvPath drv = do
  missing <- filterM (fmap not . seValid substituting) (Set.toAscList (Set.fromList (drvInputSrcs drv)))
  case (missing, rsSubstitutes settings) of
    ([], _) -> pure (Right ())
    (source : _, NoSubstitutes) -> pure (Left (MissingSource source drvPath))
    (_, _) ->
      goalsFor substituting Map.empty missing <&> \case
        (Left failure, _) -> Left (CacheQueryFailed failure)
        (Right outcomes, reached) -> maybe (Right ()) (Left . SourcesFailed drvPath drv) (NE.nonEmpty (failedGoals reached outcomes))
  where
    substituting = reSubst effects

-- | Realise nodes in order, each for the outputs asked of it, stopping at
-- the first failure.
realiseAll ::
  (Monad m) =>
  RealiseSettings ->
  RealiseEffects s m ->
  DepGraph ->
  RealisedOutputs ->
  [(StorePath, Set Text)] ->
  m (Either Stopped RealisedOutputs)
realiseAll _ _ _ realised [] = pure (Right realised)
realiseAll settings effects graph realised (request : rest) = do
  outcome <- realiseNode settings effects graph realised request
  case outcome of
    Left stopped -> pure (Left stopped)
    Right deeper -> realiseAll settings effects graph deeper rest

-- ---------------------------------------------------------------------------
-- Realising several requests
-- ---------------------------------------------------------------------------

-- | Why realising several requests stopped, as upstream reports it.  Its
-- worker ends once a requested goal fails, so a failure rises from the
-- derivation it arose in through each derivation that waited on it, up to
-- the first request on the way, which is the request that stopped the
-- call.
data RequestsFailure
  = -- | The call failed with this, reported as it is: a failure that ends
    -- the whole call, as one upstream's goals throw does, or one that ended
    -- a request when every other request was realised.
    FailedWith !RealiseFailure
  | -- | The request for this derivation stopped the call with this
    -- failure, from where, and the requests for these others were not
    -- finished.  Upstream's goals log what they logged as the failure
    -- rose, and the call logs the failure of the request, then fails
    -- naming every request its worker did not finish
    -- ('requestsFailureLog').
    FailedLeaving !RealiseFailure !FailureSite !StorePath !(NonEmpty StorePath) ![GoalError]
  | -- | The request for this derivation could not be built, because one
    -- it needs, which no request asked for, failed with this, and every
    -- other request was realised.  Upstream's goals log what they logged as
    -- the failure rose, then the call fails with the report that the
    -- request's derivation was not built because a dependency failed
    -- ('dependencyFailedMessage').
    FailedBeneath !StorePath !Derivation !RealiseFailure ![GoalError]
  deriving (Eq, Show)

-- | Where a failure arose, as the request it stopped is placed to it.
data FailureSite
  = -- | In the request's own derivation, which is the one failed.
    InRequest
  | -- | In an input no other request asked for, so that the request's
    -- derivation, which this is, was not built.
    InInput !Derivation
  deriving (Eq, Show)

-- | An error an upstream goal logs as it fails while another goal waits on
-- it, as one does for each derivation a failure rises through: a goal that
-- nothing waits on, such as the one for a request no other request needs,
-- logs nothing.
data GoalError
  = -- | The failure of the derivation it arose in.
    GoalFailed !RealiseFailure
  | -- | The report that a derivation, at this path, was not built because
    -- a derivation it needs failed ('dependencyFailedMessage').
    GoalNotBuilt !StorePath !Derivation
  deriving (Eq, Show)

-- | The text of an error a goal logs, given the directory the store's
-- files are in ('realiseFailureMessage').
goalErrorText :: StoreDir -> GoalError -> ByteString
goalErrorText realDir = \case
  GoalFailed failure -> realiseFailureMessage realDir failure
  GoalNotBuilt drvPath drv -> TE.encodeUtf8 (dependencyFailedMessage drvPath (Just drv))

-- | A failure as the call reports it, given the directory the store's
-- files are in: the failure's own message ('realiseFailureMessage'), or
-- upstream's @build of %s failed@, which names the request that failed
-- and the others it left unfinished in the order of their paths, as
-- upstream's sorted set of them lists them, each under the logical store
-- directory.  The failure that left them is what upstream logs before it.
requestsFailureMessage :: StoreDir -> RequestsFailure -> ByteString
requestsFailureMessage realDir (FailedWith failure) = realiseFailureMessage realDir failure
requestsFailureMessage _ (FailedLeaving _ _ failed others _) =
  TE.encodeUtf8 ("build of " <> T.intercalate ", " (map quoted (Set.toAscList (Set.fromList (failed : NE.toList others)))) <> " failed")
  where
    quoted drvPath = "'" <> storePathToText defaultStoreDir drvPath <> "'"
requestsFailureMessage _ (FailedBeneath request drv _ _) = TE.encodeUtf8 (dependencyFailedMessage request (Just drv))

-- | The exit status of a call that stopped with this failure: the
-- failure's own ('realiseFailureStatus'), however it is reported.
-- Upstream gives a failed request's report the status its worker composes
-- from what failed in the call (@Worker::failingExitStatus@ in worker.cc
-- at 2.24.9, @ExitStatusFlags::failingExitStatus@ in build-result.cc at
-- 2.36.0), and a call here stops at its first failure, so that is the one
-- failure's.  An error upstream's goals throw keeps its own status, 1
-- (@ErrorInfo@'s @status@ in error.hh), which 'realiseFailureStatus'
-- gives each of them.
requestsFailureStatus :: RequestsFailure -> Int
requestsFailureStatus (FailedWith failure) = realiseFailureStatus failure
requestsFailureStatus (FailedLeaving failure _ _ _ _) = realiseFailureStatus failure
requestsFailureStatus (FailedBeneath _ _ failure _) = realiseFailureStatus failure

-- | What a call logs, as errors in this order, before it fails with
-- 'requestsFailureMessage': what the goals logged as the failure rose, and
-- then, for a call that leaves requests unfinished, the failure of the
-- request that stopped it, which is the failure itself or, when it arose
-- in an input, the report that the request was not built because a
-- dependency failed.  A call that fails with one failure alone logs
-- nothing of the second.  Upstream's call also logs, for each request its
-- worker never finished, the failure it records for it, which has no
-- message; nothing is logged for those here.  The directory is the one the
-- store's files are in ('realiseFailureMessage').
requestsFailureLog :: StoreDir -> RequestsFailure -> [ByteString]
requestsFailureLog realDir failure = map (goalErrorText realDir) $ case failure of
  FailedWith _ -> []
  FailedBeneath _ _ _ logged -> logged
  FailedLeaving cause site request _ logged -> logged ++ [stoppedBy cause site request]

-- | The error the call logs for the request that stopped it.
stoppedBy :: RealiseFailure -> FailureSite -> StorePath -> GoalError
stoppedBy cause site request = case site of
  InRequest -> GoalFailed cause
  InInput drv -> GoalNotBuilt request drv

-- | How far a failure reaches in upstream's worker.
data FailureReach
  = -- | It ends the request it arose in, and with it the call, as a failed
    -- goal does, and @Store::buildPaths@ reports it among the requests
    -- its worker left unrealised.
    EndsRequest
  | -- | It ends the call where it arises, as an error upstream's goals
    -- throw does: its worker does not catch one (@Worker::run@ in
    -- worker.cc), so it leaves @buildPaths@ as it is.
    EndsCall

-- | How far a failure reaches.  A cache that cannot be asked ends the
-- call, as do attributes that cannot be read, an output a derivation does
-- not have, a check of outputs that are not valid, an input source that is
-- not valid where substitution is disabled, and an error that ends a build
-- other than by its builder's status or its outputs, such as one in its
-- setup: no goal catches them.  A failed build or check, a failed
-- substitute, input sources that were not substituted and a derivation
-- that cannot be loaded end their request.
failureReach :: RealiseFailure -> FailureReach
failureReach failure = case failure of
  BuildFailed _ _ -> EndsRequest
  FixedOutputRejected _ _ -> EndsRequest
  BuildErrored _ -> EndsCall
  SubstitutesFailed _ -> EndsRequest
  NotDeterministic {} -> EndsRequest
  MissingDerivation _ -> EndsRequest
  CacheQueryFailed _ -> EndsCall
  InvalidDerivation _ -> EndsCall
  MissingOutputs _ _ -> EndsCall
  OutputsNotValid _ -> EndsCall
  MissingSource _ _ -> EndsCall
  SourcesFailed {} -> EndsRequest

-- | Realise several derivations, each for the outputs a request asks of
-- it, with one record of what is realised, so that a derivation is not
-- realised again for outputs one request, or an input of one, has
-- already realised.  Upstream's @Store::buildPaths@ makes a goal for each
-- request and runs them with one worker (entry-points.cc at 2.24.9),
-- which keeps one goal for a derivation: requests that name the same
-- derivation share it, and it wants every output any of them asks for
-- (@Worker::makeDerivationGoalCommon@ in worker.cc at 2.24.9).  Such
-- requests are realised here as one request for all those outputs.
--
-- Every request is assessed before any is realised, as the worker's first
-- pass works every goal until it waits for a substitute, an input or a
-- build (@Worker::run@ in worker.cc): one whose outputs are valid is realised
-- there, and one whose derivation's attributes or options cannot be read
-- or whose outputs make no kind of derivation, or that asks for an output
-- the derivation does not have, stops the call before any substitute or
-- build has finished, as upstream's goal reads all of that as it starts,
-- before it waits for anything.  Both passes take the requests in the order
-- upstream's worker takes their goals, by the derivation's name and then its
-- path (@DerivationGoal::key@ in derivation-goal.cc), so a failure two
-- requests could report is the one upstream's reports.
--
-- The first failure stops the call, as a failed goal ends every other
-- unless @keep-going@ is set (@Worker::removeGoal@ in worker.cc), which a
-- realisation here does not take.  One that upstream's goals throw, such as a
-- cache that cannot be asked, is reported as it is.  Any other is
-- reported as it is when every other request was realised, unless it arose
-- in an input no request asked for, which is reported beneath the request
-- that needed it ('FailedBeneath'), and otherwise
-- with the request that failed and each after it whose outputs are not
-- valid, which upstream's worker had not finished (@Store::buildPaths@ in
-- entry-points.cc at 2.24.9).  That worker runs the goals that wait for
-- substitutes and builds together, so which of them it has finished when one
-- fails depends on how their work interleaves; realising them in turn answers
-- as upstream does when each request's work ends before the next one's
-- begins.
--
-- The requests are realised and never checked, as import from derivation
-- builds its requests under @bmNormal@ (@EvalState::realiseContext@ in
-- primops.cc): a check is of one derivation, which 'realise' checks
-- under 'BuildCheck'.  A derivation the graph does not hold has nothing
-- to realise, as for 'realise', and the graph has to be acyclic.
realiseRequests ::
  (Monad m) =>
  RealiseSettings ->
  RealiseEffects s m ->
  DepGraph ->
  [(StorePath, Set Text)] ->
  m (Either RequestsFailure ())
realiseRequests settings effects graph requests = maybe (Right ()) Left . runStop <$> realiseRun settings effects graph requests

-- | How a request ended.
data RequestOutcome
  = -- | Its outputs were realised, as this says.
    RequestRealised !Realised
  | -- | It failed with this, which its goal logged where another goal
    -- waited on it.
    RequestFailed !RealiseFailure ![GoalError]
  | -- | The derivation at this path, one it needs, failed with this, so it
    -- was not realised.  The goals logged what these say as the failure
    -- rose.
    RequestDependencyFailed !StorePath !RealiseFailure ![GoalError]
  deriving (Eq, Show)

-- | What a request's ending logs, as errors, as 'requestsFailureLog' does
-- for a call: what the goals logged as the failure rose.
requestOutcomeLog :: StoreDir -> RequestOutcome -> [ByteString]
requestOutcomeLog realDir = \case
  RequestDependencyFailed _ _ logged -> map (goalErrorText realDir) logged
  RequestFailed _ logged -> map (goalErrorText realDir) logged
  RequestRealised _ -> []

-- | Realise several requests as 'realiseRequests' does, and say how each
-- derivation asked for ended, as upstream's results for them say: realised,
-- as the last of its realisations in the call says, which for one built
-- as another's input is built; failed; or not realised because a
-- derivation it needs failed.  Under 'BuildCheck' each derivation is
-- checked instead, for the outputs the requests ask of it ('checkRoot'),
-- in the order the requests are realised in.  A request left unrealised when
-- another failed is not there, as upstream leaves out of its results a
-- goal that never finished, and neither is one that needs a derivation
-- another request asked for that failed.  A failure that ends the whole
-- call, as one upstream's goals throw does, is the answer itself.
realiseEach ::
  (Monad m) =>
  RealiseSettings ->
  BuildMode ->
  RealiseEffects s m ->
  DepGraph ->
  [(StorePath, Set Text)] ->
  m (Either RealiseFailure (Map StorePath RequestOutcome))
realiseEach settings mode effects graph requests = case mode of
  BuildNormal -> outcomesOf <$> realiseRun settings effects graph requests
  BuildCheck -> checkInTurn Map.empty (sortOn (goalOrder . fst) (Map.toList (Map.fromListWith Set.union requests)))
  where
    outcomesOf run = case runStop run of
      Just (FailedWith failure) | EndsCall <- failureReach failure -> Left failure
      _ -> Right (runOutcomes run)
    checkInTurn outcomes [] = pure (Right outcomes)
    checkInTurn outcomes (request@(root, _) : rest) =
      checkRoot settings effects graph request >>= \case
        Left (Stopped failedAt failure _ through)
          | EndsCall <- failureReach failure -> pure (Left failure)
          | otherwise -> pure (Right (Map.insert root (failedOutcome (riseOf graph (Set.singleton root) root [] failedAt failure through) failedAt failure) outcomes))
        Right () -> checkInTurn (Map.insert root (RequestRealised Checked) outcomes) rest

-- | The order upstream's worker takes derivations' goals in: by the
-- derivation's name, then its path.
goalOrder :: StorePath -> (Text, StorePath)
goalOrder drvPath = (spName drvPath, drvPath)

-- | What realising several requests came to: how each derivation asked
-- for that ended did, and the failure that stopped the call, if one did.
data RequestsRun = RequestsRun
  { runOutcomes :: !(Map StorePath RequestOutcome),
    runStop :: !(Maybe RequestsFailure)
  }

-- | Realise several requests ('realiseRequests'), keeping how each ended.
realiseRun ::
  (Monad m) =>
  RealiseSettings ->
  RealiseEffects s m ->
  DepGraph ->
  [(StorePath, Set Text)] ->
  m RequestsRun
realiseRun settings effects graph requests = do
  firstPass <- runExceptT (traverse assessRequest (sortOn (goalOrder . fst) (Map.toList (Map.fromListWith Set.union requests))))
  case firstPass of
    Left (node, failure) -> pure (RequestsRun (Map.singleton node (RequestFailed failure [])) (Just (FailedWith failure)))
    Right assessments -> do
      let valid = Map.fromList [request | (request, OutputsValid) <- assessments]
      inTurn
        (RealisedOutputs valid (AlreadyValid <$ valid))
        (RequestRealised AlreadyValid <$ valid)
        [(request, outputs) | (request, OutputsWanted _ outputs _) <- assessments]
  where
    assessRequest request@(node, _) = (,) request <$> ExceptT (first (node,) <$> assess settings effects graph nothingRealised request)
    asked = Set.fromList (map fst requests)
    inTurn _ outcomes [] = pure (RequestsRun outcomes Nothing)
    inTurn realised outcomes ((request@(node, _), _) : rest) =
      realiseNode settings effects graph realised request >>= \case
        Left (Stopped failedAt failure progress through) -> do
          unrealised <- case failureReach failure of
            EndsCall -> pure []
            EndsRequest -> map (fst . fst) <$> filterM (fmap not . allValid effects . snd) rest
          let rising = riseOf graph asked node unrealised failedAt failure through
              ended = Map.insert (riseRequest rising) (failedOutcome rising failedAt failure) (finishedAmong progress rest outcomes)
          pure (RequestsRun ended (Just (stoppedWith failure rising)))
        Right advanced -> inTurn advanced (Map.insert node (RequestRealised (statusOf node advanced)) outcomes) rest
    -- A request with nothing to realise has its outputs valid already.
    statusOf node = Map.findWithDefault AlreadyValid node . roStatuses
    -- The requests after a failure whose outputs were realised already,
    -- as inputs of earlier ones or of the one that failed, which
    -- upstream's goals for them finished.
    finishedAmong realised rest outcomes =
      foldr
        (\((node, wanted), _) -> if wanted `Set.isSubsetOf` Map.findWithDefault Set.empty node (roOutputs realised) then Map.insert node (RequestRealised (statusOf node realised)) else id)
        outcomes
        rest
    -- What a failure that ends a request stops the call with: as it is
    -- when it ends the whole call, as one upstream's goals throw does;
    -- otherwise the failure of the request it stopped when every other
    -- request was realised, or a failure that names the requests it left
    -- unfinished.
    stoppedWith failure rising = case failureReach failure of
      EndsCall -> FailedWith failure
      EndsRequest -> case (NE.nonEmpty (riseUnfinished rising), riseSite rising) of
        (Just others, site) -> FailedLeaving failure site (riseRequest rising) others (riseLogged rising)
        (Nothing, InRequest) -> FailedWith failure
        (Nothing, InInput drv) -> FailedBeneath (riseRequest rising) drv failure (riseLogged rising)

-- | How a failure rose, in upstream's worker, from the derivation it arose
-- in to the first request on the way up, where the worker stops because a
-- requested goal failed.
data Rise = Rise
  { -- | The request it stopped: the derivation it arose in when a request
    -- asked for that, and otherwise the deepest request among those that
    -- waited on it.
    riseRequest :: !StorePath,
    -- | Where it arose, as that request is placed to it.
    riseSite :: !FailureSite,
    -- | What the goals logged as it rose.
    riseLogged :: ![GoalError],
    -- | The other requests whose goals it left unfinished.
    riseUnfinished :: ![StorePath]
  }

-- | How a failure rose, given the graph, the derivations the requests ask
-- for, the request being realised, the others after it that are not
-- realised, the derivation it arose in and the failure, and the
-- derivations that waited on it, outermost first, as a t'Stopped' holds
-- them.  Each derivation it rose through had a goal that logged as it
-- failed, since another goal waited on it, and so does the request it
-- stopped where another goal waits on that: the goal of a request that is
-- also an input of another request, or of the request being realised when
-- the failure arose beneath it.  The goals of the other requests that were
-- not realised were left unfinished.
--
-- Upstream keys the goal for a request by the outputs it asks for and an
-- input's by the one output it needs, so a request is the goal of an input
-- only when it names that one output alone, and a request for any other
-- set of outputs is a goal of its own there, which no input waits on.
-- Here a request is taken for the goal of an input whenever another
-- request's derivation needs any output of it, whatever outputs the
-- request names, so such a request's failure is logged by the goal and
-- again by the call, where upstream's goal for it logs nothing.
riseOf :: DepGraph -> Set StorePath -> StorePath -> [StorePath] -> StorePath -> RealiseFailure -> [DepNode] -> Rise
riseOf graph asked node unrealised failedAt failure through =
  Rise
    { riseRequest = stopped,
      riseSite = site,
      riseLogged = [GoalFailed failure | awaited || risen] ++ map notBuilt between ++ foldMap (\atRequest -> [notBuilt atRequest | awaited]) requestNode,
      riseUnfinished = [node | stopped /= node] ++ others
    }
  where
    deepestFirst = reverse through
    stopped = fromMaybe node (find (`Set.member` asked) (failedAt : map dnDrvPath deepestFirst))
    others = filter (/= stopped) unrealised
    awaited = stopped /= node || any (Set.member stopped . transitiveDeps graph) others
    risen = stopped /= failedAt
    between = if risen then takeWhile ((/= stopped) . dnDrvPath) deepestFirst else []
    requestNode = if risen then Map.lookup stopped (unDepGraph graph) else Nothing
    site = maybe InRequest (InInput . dnDerivation) requestNode
    notBuilt depNode = GoalNotBuilt (dnDrvPath depNode) (dnDerivation depNode)

-- | How a request ended when a failure stopped it: the failure is its own
-- when it arose in the request's derivation, and otherwise the request was
-- not realised because a derivation it needs failed.
failedOutcome :: Rise -> StorePath -> RealiseFailure -> RequestOutcome
failedOutcome rising failedAt failure
  | riseRequest rising == failedAt = RequestFailed failure (riseLogged rising)
  | otherwise = RequestDependencyFailed failedAt failure (riseLogged rising)

-- ---------------------------------------------------------------------------
-- What realising would take
-- ---------------------------------------------------------------------------

-- | Something to realise: a store path as it is, or outputs of the
-- derivation at a path.
data Wanted
  = WantedPath !StorePath
  | WantedOutputs !StorePath !OutputSelection
  deriving (Eq, Ord, Show)

-- | Which outputs of a derivation.
data OutputSelection
  = EveryOutput
  | TheseOutputs !(Set Text)
  deriving (Eq, Ord, Show)

-- | What working out what realising would take asks: whether a path is
-- valid, the derivation at a path the store holds, what the caches answer
-- about each of some paths ('seReferences'), and how many bytes a substitute
-- downloads and unpacks.  The answers are in the order of the paths, and may
-- leave out paths after the first failed query.
data MissingEffects s m = MissingEffects
  { meValid :: !(StorePath -> m Bool),
    meDerivation :: !(StorePath -> m (Either Text Derivation)),
    meOffers :: !([StorePath] -> m [(StorePath, Offer s)]),
    meSizes :: !(s -> (Word64, Word64))
  }

-- | What realising some paths would take: the derivations to build, the
-- paths to substitute, and those neither valid nor offered, with the
-- bytes substituting downloads and unpacks.
data MissingPaths = MissingPaths
  { mpBuild :: !(Set StorePath),
    mpSubstitute :: !(Set StorePath),
    mpUnknown :: !(Set StorePath),
    mpDownloadSize :: !Word64,
    mpNarSize :: !Word64
  }
  deriving (Eq, Show)

-- | What something wanted comes to, once the caches have answered about it.
data Step s
  = -- | It is valid already.
    StepNone
  | -- | This path is neither valid nor offered, or is a derivation the store
    -- does not hold.
    StepUnknown !StorePath
  | -- | Each of these paths is substituted, and has these references.
    StepSubstitute ![(StorePath, (s, [StorePath]))]
  | -- | The derivation at this path is built.
    StepBuild !StorePath !Derivation

-- | Work out what realising some paths would take, as upstream's
-- @queryMissing@ does, over the closure of what each needs.  A valid path
-- needs nothing; another one a cache offers is substituted, and what it
-- references is needed too; one no cache offers is unknown.  A
-- derivation's outputs need nothing when the wanted ones are valid, and
-- are substituted when a cache offers every one that is not and the
-- derivation allows substitutes ('substitutesAllowed'); otherwise the
-- derivation is built, and the outputs of the derivations it takes as
-- inputs are needed.  A derivation the store does not hold is unknown.
-- A cache that could not be asked, or a derivation or its attributes
-- that cannot be read, stops the work with why, and so does a derivation
-- with a wanted output that is not valid whose options cannot be read,
-- whatever the settings say ('derivationOptions').
--
-- The closure is walked a generation at a time: what is wanted, then
-- everything that needs, and so on.  The caches are asked about the paths of
-- a generation in one call ('meOffers'), so that it can ask about many at
-- once, and about each path once.  A derivation's outputs are asked about
-- together, as upstream asks, though one that is not offered is enough to
-- build it.  Where several queries fail, the failure is that of the first in
-- the order the paths were asked about.
planMissing :: (Monad m) => SubstitutesSetting -> MissingEffects s m -> [Wanted] -> m (Either Text MissingPaths)
planMissing setting effects = runExceptT . walk Set.empty Map.empty (MissingPaths Set.empty Set.empty Set.empty 0 0)
  where
    walk !visited !answers !plan wanted = case filter (`Set.notMember` visited) (nubOrd wanted) of
      [] -> pure plan
      generation -> do
        looks <- traverse look generation
        answered <- asked answers (concatMap fst looks)
        let steps = [decide answered | (_, decide) <- looks]
        walk (Set.union visited (Set.fromList generation)) answered (foldl' advanced plan steps) (concatMap neededBy steps)
    valid = ExceptT . fmap Right . meValid effects
    -- The paths to ask the caches about, and what their answers make of what
    -- is wanted.
    look = \case
      WantedPath path -> bool (asking [path] (StepUnknown path)) (known StepNone) <$> valid path
      WantedOutputs drvPath selection ->
        valid drvPath >>= \case
          False -> pure (known (StepUnknown drvPath))
          True -> do
            drv <- ExceptT (meDerivation effects drvPath)
            invalid <- filterM (fmap not . valid) [doPath output | output <- drvOutputs drv, selected selection (doName output)]
            case invalid of
              [] -> pure (known StepNone)
              _ ->
                ExceptT (pure (substitutesAllowed setting <$> readOptions drvPath drv)) <&> \case
                  MustBuild -> known (StepBuild drvPath drv)
                  MaySubstitute -> asking invalid (StepBuild drvPath drv)
    known step = ([], const step)
    asking paths unlessOffered = (paths, \answers -> maybe unlessOffered StepSubstitute (traverse (\path -> (path,) <$> join (Map.lookup path answers)) paths))
    selected EveryOutput _ = True
    selected (TheseOutputs names) name = name `Set.member` names
    -- The answers had, with those about the paths not asked about before.
    asked answers paths = case filter (`Map.notMember` answers) (nubOrd paths) of
      [] -> pure answers
      unasked -> ExceptT (fmap (Map.union answers . Map.fromList) . traverse answer <$> meOffers effects unasked)
    answer (path, offer) = case offer of
      Offered substitute references -> Right (path, Just (substitute, references))
      NotOffered -> Right (path, Nothing)
      QueryFailed why -> Left why
    advanced plan = \case
      StepNone -> plan
      StepUnknown path -> plan {mpUnknown = Set.insert path (mpUnknown plan)}
      StepSubstitute offers -> foldl' substituting plan offers
      StepBuild drvPath _ -> plan {mpBuild = Set.insert drvPath (mpBuild plan)}
    -- A path wanted as itself and as an output counts once.
    substituting plan (path, (substitute, _))
      | path `Set.member` mpSubstitute plan = plan
      | otherwise =
          let (download, unpacked) = meSizes effects substitute
           in plan
                { mpSubstitute = Set.insert path (mpSubstitute plan),
                  mpDownloadSize = mpDownloadSize plan + download,
                  mpNarSize = mpNarSize plan + unpacked
                }
    neededBy = \case
      StepNone -> []
      StepUnknown _ -> []
      StepSubstitute offers -> [WantedPath reference | (_, (_, references)) <- offers, reference <- references]
      StepBuild _ drv -> [WantedOutputs input (TheseOutputs (Set.fromList outputs)) | (input, outputs) <- Map.toList (drvInputDrvs drv)]
