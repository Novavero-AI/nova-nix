{-# LANGUAGE LambdaCase #-}

-- | Carrying out the steps of a plan of a @nova-nix self@ command, for any
-- type of step.  How a step is done is the caller's, and so is how Windows is
-- asked for administrator rights, so the same order of events runs on a
-- machine and on a model of one.
--
-- The steps only go forward.  One that fails ends the run, which answers
-- what was done and what was not, and the next run looks at the machine
-- again and does what is left.
module Nix.Cli.Self.Run
  ( Machine (..),
    holdUnchanged,
    Ended (..),
    runSteps,

    -- * Administrator rights
    Rights (..),
    Course (..),
    courseOf,
    Prompted (..),
    Elevation (..),
    elevate,
  )
where

import Data.Text (Text)
import Nix.Profile.Generation (Changes (..))
import System.Exit (ExitCode)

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

-- | The administrator rights a process has for what a command is to do.
data Rights
  = -- | All that it takes.
    RightsHeld
  | -- | Not yet: the user is an administrator, and Windows' prompt gives the
    -- same account its rights.
    RightsOfOwnAccount
  | -- | Not at all: Windows' prompt takes another account, which the work is
    -- then done as.
    RightsOfOtherAccount
  deriving (Eq, Show)

-- | How a command goes on from a plan that passed its checks.
data Course
  = -- | There is no step, so nothing is asked and Windows is not either.
    NothingToDo
  | -- | A dry run, which takes no rights.
    SayOnly
  | DoHere
  | -- | Windows is asked for rights, and another process does the steps.
    DoElevated
  deriving (Eq, Show)

-- | The course of a run, given whether it is a dry run, the rights it has and
-- the steps of its plan.
courseOf :: Changes -> Rights -> [step] -> Course
courseOf changes rights steps
  | null steps = NothingToDo
  | changes == DryRun = SayOnly
  | rights == RightsHeld = DoHere
  | otherwise = DoElevated

-- | What came of asking Windows for rights.
data Prompted
  = -- | The program ran with them, and ended so.
    PromptRan !ExitCode
  | -- | The user said no.
    PromptDeclined
  | -- | Windows gave the rights to another account than the command has to run
    -- as, and nothing was run.
    PromptOtherAccount
  | -- | Windows did not give them, and why.
    PromptFailed !Text
  deriving (Eq, Show)

-- | How a run that asks for rights ended.
data Elevation step
  = -- | The run with rights ended so, and said what it did, after the steps
    -- done before the prompt.
    WithRights ![step] !ExitCode
  | -- | A step that comes before the prompt failed, and nothing was asked.
    Unfinished !(Ended step)
  | -- | No rights: the steps done before the prompt, and why, where it was
    -- not the user who said no.
    NoRights ![step] !(Maybe Text)
  | -- | The rights were another account's: the steps done before the prompt.
    OtherAccount ![step]
  deriving (Eq, Show)

-- | Do the steps that are the user's own, which take no rights and have to be
-- done without them, and then ask for the rights the rest takes.
elevate :: (Monad m) => (step -> m (Either Text ())) -> [step] -> m Prompted -> m (Elevation step)
elevate perform own ask =
  runSteps perform own >>= \case
    Finished ->
      ask >>= \case
        PromptRan status -> pure (WithRights own status)
        PromptDeclined -> pure (NoRights own Nothing)
        PromptFailed why -> pure (NoRights own (Just why))
        PromptOtherAccount -> pure (OtherAccount own)
    stopped -> pure (Unfinished stopped)
