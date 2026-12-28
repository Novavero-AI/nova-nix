{-# LANGUAGE LambdaCase #-}

-- | Carrying out the steps of a plan of a @nova-nix self@ command, for any
-- type of step.  How a step is done is the caller's, so the same order of
-- events runs on a machine and on a model of one.
--
-- The steps only go forward.  One that fails ends the run, which answers
-- what was done and what was not, and the next run looks at the machine
-- again and does what is left.
module Nix.Cli.Self.Run
  ( Machine (..),
    holdUnchanged,
    Ended (..),
    runSteps,
  )
where

import Data.Text (Text)

-- | A machine as a command uses it: a look at it for what is asked, which
-- answers what is found, and the doing of each step.
data Machine asked found step = Machine
  { machineLook :: !(asked -> IO found),
    -- | Keep any other run that changes the same things out, or say why that
    -- cannot be done.
    machineHold :: !(IO (Either Text ())),
    machinePerform :: !(step -> IO (Either Text ())),
    -- | Give back what 'machineHold' took, which may be called again.
    machineLetGo :: !(IO ())
  }

-- | Hold the machine and look at it again, and answer why the steps of the
-- plan that was shown are not to be carried out: the machine cannot be held,
-- or a look at it as it is held plans other steps or refuses.
holdUnchanged :: (Eq step) => Machine asked found step -> asked -> (found -> Either refusal [step]) -> [step] -> IO (Either Text ())
holdUnchanged machine asked planned shown =
  machineHold machine >>= \case
    Left why -> pure (Left why)
    Right () -> do
      found <- machineLook machine asked
      pure $
        if either (const False) (== shown) (planned found)
          then Right ()
          else Left "something changed meanwhile, and nothing was changed; run the command again"

-- | How a run ended.
data Ended step
  = -- | Every step was done.
    Finished
  | -- | A step failed: those done before it, the step, why, and those after
    -- it, which were not begun.
    Stopped ![step] !step !Text ![step]
  deriving (Eq, Show)

-- | Do the steps in order, up to the first that fails, given how one is done
-- or why it could not all be.
runSteps :: (Monad m) => (step -> m (Either Text ())) -> [step] -> m (Ended step)
runSteps perform = from []
  where
    from _ [] = pure Finished
    from done (step : rest) =
      perform step >>= \case
        Right () -> from (step : done) rest
        Left why -> pure (Stopped (reverse done) step why rest)
