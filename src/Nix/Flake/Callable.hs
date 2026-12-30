{-# LANGUAGE LambdaCase #-}

-- | A flake that can be called: one that was opened, with the lock file its
-- inputs come to.
--
-- Whoever asks for the flake says, in its t'LockTerms', which lock file its
-- inputs are locked over, what may be locked, which registries they are looked
-- up in, and what is to become of the lock file they come to.  Nothing here
-- writes one.
module Nix.Flake.Callable
  ( LockTerms (..),
    FlakeStanding (..),
    CallableFlake (..),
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
import Nix.Eval.Types (bytesToTextLossy, throwOutside, warnMessage)
import Nix.Fetch.Input (InputContext, finalInput)
import Nix.Flake.Call (callFlake, withoutRevision)
import Nix.Flake.File (FlakeFile (..))
import Nix.Flake.Lock (LockFile, NodeKey)
import Nix.Flake.Lock.Walk (InputFlake (..), LockRequest, Locking (..), SaidBy (..), Sources (..), lockFlake)
import Nix.Flake.Open (FlakeLocation, OpenFlake (..), fetchFlake, fetchSource, flakeBeside, flakeLock, flakePlace, lockedReference, pathBeside, throughRegistries)
import Nix.Flake.Ref (FlakeRef (..), flakeRefToString)
import Nix.Flake.Registry (RegistryUse (..))

-- | What whoever asks for a flake says of the locking of its inputs.
data LockTerms m = LockTerms
  { -- | The registries that what the flakes say is looked up in.
    ltRegistries :: !RegistryUse,
    ltRequest :: !LockRequest,
    -- | The lock file the inputs are locked over, for the flake at a
    -- location: 'flakeLock' for the one it has.
    ltHeld :: !(FlakeLocation -> m LockFile),
    -- | What is done with the lock file the inputs come to, given the one
    -- they were locked over and then it.
    ltSettle :: !(LockFile -> LockFile -> m FlakeStanding)
  }

-- | What a flake is once its lock file is settled.
data FlakeStanding
  = -- | What its tree holds.
    AsFetched
  | -- | Its tree with another lock file, which no revision holds.
    WithOtherLock
  deriving (Eq, Show)

-- | An open flake and what calling it takes.
data CallableFlake = CallableFlake
  { cfFlake :: !OpenFlake,
    cfStanding :: !FlakeStanding,
    -- | The lock file its inputs come to.
    cfLock :: !LockFile,
    -- | Where the nodes are that were fetched or read to lock them.
    cfPlaces :: !(Map NodeKey FlakeLocation)
  }

-- | Lock an open flake's inputs, and settle its lock file.  The text is what
-- the flake was asked for as, which a failure names a flake by that was given
-- by its path.
lockedFlake :: (MonadEval m) => LockTerms m -> Text -> OpenFlake -> m CallableFlake
lockedFlake terms asked flake = do
  ctx <- inputStep pure
  named <- maybe (pure asked) (fmap bytesToTextLossy . inputStep . flip flakeRefToString) (lockedReference location)
  addErrorTrace ("while updating the lock file of flake '" <> named <> "'") $ do
    held <- ltHeld terms location
    locking <- lockFlake (evaluationSources ctx (ltRegistries terms)) (ltRequest terms) location (ffInputs (ofFile flake)) held
    standing <- ltSettle terms held (lkLock locking)
    pure (CallableFlake flake standing (lkLock locking) (lkPlaces locking))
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
      srcRefuse = throwOutside,
      srcWithin = \given -> handleEvalFailure (\raise -> foldr addErrorTrace raise given)
    }
  where
    registriesOf = \case
      SaidByCommandLine -> AllRegistries
      SaidByFlake _ -> registries
    lockedAt ref = fromMaybe ref . lockedReference
    inputFlake flake = InputFlake (ofLocation flake) (ffInputs (ofFile flake))

-- | The value of a flake, called with the lock file its inputs come to.
callableValue :: (MonadEval m) => CallableFlake -> m NixValue
callableValue callable =
  callFlake self (Map.map flakePlace (cfPlaces callable)) (cfLock callable)
  where
    self = case cfStanding callable of
      AsFetched -> root
      WithOtherLock -> withoutRevision root
    root = flakePlace (ofLocation (cfFlake callable))
