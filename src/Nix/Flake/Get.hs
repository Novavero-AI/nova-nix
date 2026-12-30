{-# LANGUAGE LambdaCase #-}

-- | @builtins.getFlake@: the value of the flake that a reference or a path
-- names.
--
-- The flake is called with the lock file its inputs come to over the one it
-- has ("Nix.Flake.Lock.Walk"), which is never written.  Outside pure
-- evaluation an input with no entry is locked for this evaluation alone.
module Nix.Flake.Get
  ( getFlake,
  )
where

import Control.Monad (when)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.Eval (EvalPolicy (..), MonadEval (..), NixValue (..), inputStep, noContextString, toStorePath)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.SourcePos (noPos, printPos)
import Nix.Eval.Types (bytesToTextLossy, throwOutside, warnMessage)
import Nix.ExperimentalFeature (flakesFeature, requireFeature)
import Nix.Fetch.Attrs (AttrValue (..))
import Nix.Fetch.Input (Input (..), Scheme (..), TreeRequirement (..), inputLocked)
import Nix.Flake.Callable (FlakeStanding (..), LockTerms (..), callableValue, lockedFlake)
import Nix.Flake.Lock.Plan (usedInMemory)
import Nix.Flake.Lock.Walk (LockRequest (..), UnlockedInputs (..), UpdatedInputs (..))
import Nix.Flake.Open (OpenFlake, fetchFlake, flakeInStore, flakeLock, throughRegistries)
import Nix.Flake.Ref (FlakeRef (..), flakeRefToString, parseFlakeRef)
import Nix.Flake.Registry (RegistryUse (..))

-- | The value of the flake that the argument names: a path value, the path
-- of a flake in the store, or a string, a reference, which in pure
-- evaluation must be locked.
getFlake :: (MonadEval m) => NixValue -> m NixValue
getFlake = \case
  VPath path -> resolveSymlinks path >>= (`flakeGiven` "")
  argument -> do
    given <- addErrorTrace "while evaluating the argument passed to builtins.getFlake" (noContextString argument)
    ref <- inputStep (\ctx -> parseFlakeRef ctx RequireTree given)
    pureEval <- epPureEval <$> evalPolicy
    locked <- inputStep (`inputLocked` flakeInput ref)
    when (pureEval && not locked) $ do
      at <- printPos noPos
      throwOutside ("cannot call 'getFlake' on unlocked flake reference '" <> bytesToTextLossy given <> "', at " <> at <> " (use --impure to override)")
    inFetchedTree ref >>= maybe (referred ref) (uncurry flakeGiven)
  where
    referred ref = do
      registries <- registriesFor AllRegistries <$> evalPolicy
      flake <- throughRegistries registries ref >>= fetchFlake
      shown <- inputStep (`flakeRefToString` ref)
      openFlakeValue (bytesToTextLossy shown) flake

-- | The value of a flake at a path, or in a directory below it, which has no
-- reference: messages name it by one that says where it was asked for.
flakeGiven :: (MonadEval m) => Text -> Text -> m NixValue
flakeGiven path subdir = flakeInStore given path subdir >>= openFlakeValue given
  where
    given = "flake:get-flake"

-- | The path a @path@ reference gives and the directory it names below that,
-- where the path is in a tree that this evaluation has fetched.  Such a flake
-- is the one in that tree, as a path value names it, and not a copy of its
-- directory.
inFetchedTree :: (MonadEval m) => FlakeRef -> m (Maybe (Text, Text))
inFetchedTree ref = case (inputScheme (flakeInput ref), Map.lookup "path" (inputAttrs (flakeInput ref))) of
  (Just SchemePath, Just (AttrString given))
    | Right path <- canonPathValue <$> TE.decodeUtf8' given,
      Right subdir <- TE.decodeUtf8' (flakeSubdir ref),
      Just (Right tree) <- toStorePath path ->
        (\fetched -> if fetched then Just (path, subdir) else Nothing) <$> isInputTree tree
  _ -> pure Nothing

-- | The value of an open flake, which messages call by the reference it was
-- asked for by.  In pure evaluation no input is locked at what its reference
-- names now, and none is looked up in a registry, which may change.
openFlakeValue :: (MonadEval m) => Text -> OpenFlake -> m NixValue
openFlakeValue asked flake = do
  policy <- evalPolicy
  either throwOutside pure (requireFeature flakesFeature (epExperimentalFeatures policy))
  let unlocked = if epPureEval policy then RefuseUnlocked else LockUnlocked
      terms = LockTerms (registriesFor FlagsAndGlobal policy) (LockRequest Map.empty (TheseInputs Set.empty) unlocked) flakeLock usedOnly
  lockedFlake terms asked flake >>= callableValue
  where
    -- An evaluation writes no lock file.
    usedOnly held lock =
      inputStep (\ctx -> usedInMemory ctx asked held lock)
        >>= maybe (pure AsFetched) (\warning -> WithOtherLock <$ warnMessage warning)

-- | The registries an evaluation looks a reference up in, of those that hold
-- for who gives it: none in pure evaluation, as a registry may change, nor
-- where the @use-registries@ setting is off.
registriesFor :: RegistryUse -> EvalPolicy -> RegistryUse
registriesFor use policy
  | epPureEval policy || not (epUseRegistries policy) = NoRegistries
  | otherwise = use
