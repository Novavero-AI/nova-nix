{-# LANGUAGE LambdaCase #-}

-- | A flake that can be called: one that was opened, with the lock file its
-- inputs come to.
--
-- Whoever asks for the flake says what may be locked and which registries
-- its inputs are looked up in, and what is to become of a lock file that is
-- not the one the flake has.  Nothing here writes one.
module Nix.Flake.Callable
  ( CallableFlake (..),
    lockedFlake,
    callableValue,
  )
where

import Data.Functor (void)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Nix.Eval (MonadEval (..), NixValue, inputStep)
import Nix.Eval.Types (bytesToTextLossy, warnMessage)
import Nix.Fetch.Input (InputContext, finalInput)
import Nix.Flake.Call (callFlake, withoutRevision)
import Nix.Flake.File (FlakeFile (..))
import Nix.Flake.Lock (LockFile, NodeKey)
import Nix.Flake.Lock.Walk (InputFlake (..), LockRequest, Locking (..), SaidBy (..), Sources (..), lockFlake)
import Nix.Flake.Open (FlakeLocation, OpenFlake (..), fetchFlake, fetchSource, flakeBeside, flakeLock, flakePlace, lockedReference, pathBeside, throughRegistries)
import Nix.Flake.Ref (FlakeRef (..), flakeRefToString)
import Nix.Flake.Registry (RegistryUse (..))

-- | An open flake and what calling it takes.
data CallableFlake = CallableFlake
  { cfFlake :: !OpenFlake,
    -- | The lock file the flake has, or that of a flake with no inputs where
    -- it has none.
    cfHeld :: !LockFile,
    -- | The lock file its inputs come to.
    cfLock :: !LockFile,
    -- | Where the nodes are that were fetched or read to lock them.
    cfPlaces :: !(Map NodeKey FlakeLocation)
  }

-- | Lock an open flake over the lock file it has, looking its inputs up in
-- the registries given.  The text is what the flake was asked for as, which
-- a failure names a flake by that was given by its path.
lockedFlake :: (MonadEval m) => RegistryUse -> LockRequest -> Text -> OpenFlake -> m CallableFlake
lockedFlake registries request asked flake = do
  ctx <- inputStep pure
  named <- maybe (pure asked) (fmap bytesToTextLossy . inputStep . flip flakeRefToString) (lockedReference location)
  addErrorTrace ("while updating the lock file of flake '" <> named <> "'") $ do
    held <- flakeLock location
    locking <- lockFlake (evaluationSources ctx registries) request location (ffInputs (ofFile flake)) held
    pure (CallableFlake flake held (lkLock locking) (lkPlaces locking))
  where
    location = ofLocation flake

-- | What locking takes from outside, in an evaluation.
evaluationSources :: (MonadEval m) => InputContext -> RegistryUse -> Sources m FlakeLocation
evaluationSources ctx registries =
  Sources
    { srcContext = ctx,
      srcFlake = \by ref -> (\flake -> (lockedAt ref (ofLocation flake), inputFlake flake)) <$> (throughRegistries (registriesOf by) ref >>= fetchFlake),
      srcLocked = \ref -> inputFlake <$> fetchFlake ref {flakeInput = finalInput (flakeInput ref)},
      srcBeside = \from path ref -> inputFlake <$> flakeBeside from path ref,
      srcTreeBeside = \from path -> void (pathBeside from path),
      srcLockFile = flakeLock,
      -- An input that is no flake is a tree, so the directory a registry
      -- gives for the flake its entry names is not the input's.
      srcTree = \ref -> do
        direct <- throughRegistries registries ref
        (\location -> (lockedAt ref location, location)) <$> fetchSource direct {flakeSubdir = flakeSubdir ref},
      srcWarn = warnMessage,
      srcRefuse = throwEvalError,
      srcWithin = \given -> handleEvalFailure (\raise -> foldr addErrorTrace raise given)
    }
  where
    registriesOf = \case
      SaidByCommandLine -> AllRegistries
      SaidByFlake _ -> registries
    lockedAt ref = fromMaybe ref . lockedReference
    inputFlake flake = InputFlake (ofLocation flake) (ffInputs (ofFile flake))

-- | The value of a flake, called with the lock file its inputs come to.
-- Where that is not the one the flake has, the flake is of no revision, as
-- its tree is not what a revision holds.
callableValue :: (MonadEval m) => CallableFlake -> m NixValue
callableValue callable =
  callFlake (if cfLock callable == cfHeld callable then root else withoutRevision root) (Map.map flakePlace (cfPlaces callable)) (cfLock callable)
  where
    root = flakePlace (ofLocation (cfFlake callable))
