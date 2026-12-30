-- | The flags of @flake check@, beside those that every command on a flake
-- takes.
module Nix.Cli.FlakeOutputs
  ( -- * Checking
    CheckFlags (..),
    ChecksBuilt (..),
    PathsPrinted (..),
    defaultCheckFlags,
    checkFlag,
  )
where

import Nix.Flake.Check.Build (AfterFailure (..))
import Nix.Flake.Output (Coverage (..))

-- ---------------------------------------------------------------------------
-- Checking
-- ---------------------------------------------------------------------------

-- | What @flake check@ is asked to do.
data CheckFlags = CheckFlags
  { cfChecks :: !ChecksBuilt,
    cfCoverage :: !Coverage,
    cfAfterFailure :: !AfterFailure,
    cfPaths :: !PathsPrinted,
    -- | The path the links to the checks' outputs are named from.
    cfOutLink :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | Whether the checks are built once the outputs were checked.
data ChecksBuilt
  = BuildChecks
  | -- | Under @--no-build@.
    LeaveChecks
  deriving (Eq, Show)

-- | Whether the paths of the checks' outputs are printed.
data PathsPrinted
  = PrintNoPaths
  | -- | Under @--print-out-paths@.
    PrintOutPaths
  deriving (Eq, Show)

defaultCheckFlags :: CheckFlags
defaultCheckFlags = CheckFlags BuildChecks LocalSystem StopBuilding PrintNoPaths Nothing

-- | The flag of @flake check@ at the head of the arguments, if one is: what
-- it makes of the flags before it, and the arguments after it.
checkFlag :: [String] -> Maybe (Either String (CheckFlags -> CheckFlags, [String]))
checkFlag arguments = case arguments of
  "--no-build" : rest -> given (\flags -> flags {cfChecks = LeaveChecks}) rest
  "--all-systems" : rest -> given (\flags -> flags {cfCoverage = AllSystems}) rest
  "--keep-going" : rest -> given (\flags -> flags {cfAfterFailure = BuildTheRest}) rest
  "--print-out-paths" : rest -> given (\flags -> flags {cfPaths = PrintOutPaths}) rest
  flag : rest | flag `elem` ["-o", "--out-link"] -> case rest of
    path : after -> given (\flags -> flags {cfOutLink = Just path}) after
    [] -> Just (Left (flag ++ " requires a value"))
  _ -> Nothing
  where
    given change rest = Just (Right (change, rest))
