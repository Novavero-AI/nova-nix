-- | The commands on a flake itself, and how their arguments are read.
module Nix.Cli.Flake
  ( FlakeCommand (..),
    flakeCommands,
    flakeLocker,
    flakeArgument,
  )
where

import Nix.Cli.Locking (Locker (..))

-- | What is asked of a flake, given by its reference as the command line
-- spells it, or the one of the working directory where none is.
data FlakeCommand
  = -- | @flake lock@: its lock file is completed.
    FlakeLock !(Maybe String)
  | -- | @flake update@: the inputs at the paths given are locked anew, or
    -- every one where there is none.
    FlakeUpdate !(Maybe String) ![String]
  deriving (Eq, Show)

-- | The commands by the word that names each, before any argument is read.
flakeCommands :: [(String, FlakeCommand)]
flakeCommands = [("lock", FlakeLock Nothing), ("update", FlakeUpdate Nothing [])]

-- | What a command locks the flake for.
flakeLocker :: FlakeCommand -> Locker
flakeLocker command = case command of
  FlakeLock _ -> LocksInputs
  FlakeUpdate _ _ -> UpdatesInputs

-- | Read a command's own argument, the first of those that are left, which
-- is no flag that commands share, and give the arguments after it.  The
-- operand of @flake lock@ is its flake, and those of @flake update@ are
-- inputs, whose flake is @--flake@'s.
flakeArgument :: FlakeCommand -> String -> [String] -> Either String (FlakeCommand, [String])
flakeArgument command argument rest = case (command, argument, rest) of
  (FlakeUpdate _ inputs, "--flake", given : after) -> Right (FlakeUpdate (Just given) inputs, after)
  (FlakeUpdate _ _, "--flake", []) -> Left "--flake requires a value"
  (FlakeLock _, '-' : _, _) -> Left ("unknown flake lock flag: " ++ argument)
  (FlakeUpdate _ _, '-' : _, _) -> Left ("unknown flake update flag: " ++ argument)
  (FlakeLock Nothing, _, _) -> Right (FlakeLock (Just argument), rest)
  (FlakeLock (Just _), _, _) -> Left "flake lock takes one FLAKE, not two"
  (FlakeUpdate flake inputs, _, _) -> Right (FlakeUpdate flake (inputs ++ [argument]), rest)
