-- | The commands on a flake itself, and how their arguments are read.
module Nix.Cli.Flake
  ( FlakeCommand (..),
    flakeCommands,
    flakeLocker,
    evaluatesOutputs,
    flakeArgument,
  )
where

import Data.Maybe (isJust)
import Nix.Cli.FlakeOutputs (CheckFlags, ShowFlags, checkFlag, defaultCheckFlags, defaultShowFlags, showFlag)
import Nix.Cli.FlakeTrees (JsonFlags, defaultJsonFlags, jsonFlag)
import Nix.Cli.Locking (Locker (..))

-- | What is asked of a flake, given by its reference as the command line
-- spells it, or the one of the working directory where none is.
data FlakeCommand
  = -- | @flake lock@: its lock file is completed.
    FlakeLock !(Maybe String)
  | -- | @flake update@: the inputs at the paths given are locked anew, or
    -- every one where there is none.
    FlakeUpdate !(Maybe String) ![String]
  | -- | @flake check@: its outputs are held to what they are to be, and its
    -- checks are built.
    FlakeCheck !(Maybe String) !CheckFlags
  | -- | @flake show@: its outputs are listed.
    FlakeShow !(Maybe String) !ShowFlags
  | -- | @flake metadata@: what is known of its tree and its inputs is told.
    FlakeMetadata !(Maybe String) !JsonFlags
  deriving (Eq, Show)

-- | The commands by the word that names each, before any argument is read.
flakeCommands :: [(String, FlakeCommand)]
flakeCommands =
  [ ("lock", FlakeLock Nothing),
    ("update", FlakeUpdate Nothing []),
    ("check", FlakeCheck Nothing defaultCheckFlags),
    ("show", FlakeShow Nothing defaultShowFlags),
    ("metadata", FlakeMetadata Nothing defaultJsonFlags)
  ]

-- | What a command locks the flake for.
flakeLocker :: FlakeCommand -> Locker
flakeLocker command = case command of
  FlakeLock _ -> LocksInputs
  FlakeUpdate _ _ -> UpdatesInputs
  FlakeCheck _ _ -> UsesFlake
  FlakeShow _ _ -> UsesFlake
  FlakeMetadata _ _ -> UsesFlake

-- | Whether a command evaluates what the flake's outputs hold, and so takes
-- the flags of an evaluation and of the builds one can ask for.
evaluatesOutputs :: FlakeCommand -> Bool
evaluatesOutputs command = case command of
  FlakeLock _ -> False
  FlakeUpdate _ _ -> False
  FlakeCheck _ _ -> True
  FlakeShow _ _ -> True
  FlakeMetadata _ _ -> False

-- | Read a command's own argument, the first of those that are left, which
-- is no flag that commands share, and give the arguments after it.  The
-- operand of a command is its flake, but those of @flake update@ are inputs,
-- whose flake is @--flake@'s.
flakeArgument :: FlakeCommand -> String -> [String] -> Either String (FlakeCommand, [String])
flakeArgument command argument rest = case command of
  FlakeLock given -> operand "lock" FlakeLock given
  FlakeUpdate given inputs -> case (argument, rest) of
    ("--flake", flake : after) -> Right (FlakeUpdate (Just flake) inputs, after)
    ("--flake", []) -> Left "--flake requires a value"
    ('-' : _, _) -> unknown "update"
    _ -> Right (FlakeUpdate given (inputs ++ [argument]), rest)
  FlakeCheck given flags -> case checkFlag (argument : rest) of
    Just flag -> (\(change, after) -> (FlakeCheck given (change flags), after)) <$> flag
    Nothing -> operand "check" (`FlakeCheck` flags) given
  FlakeShow given flags -> case showFlag argument of
    Just change -> Right (FlakeShow given (change flags), rest)
    Nothing -> operand "show" (`FlakeShow` flags) given
  FlakeMetadata given flags -> case jsonFlag argument of
    Just change -> Right (FlakeMetadata given (change flags), rest)
    Nothing -> operand "metadata" (`FlakeMetadata` flags) given
  where
    unknown word = Left ("unknown flake " ++ word ++ " flag: " ++ argument)
    -- A command's one operand, the flake.
    operand word named given = case argument of
      '-' : _ -> unknown word
      _
        | isJust given -> Left ("flake " ++ word ++ " takes one FLAKE, not two")
        | otherwise -> Right (named (Just argument), rest)
