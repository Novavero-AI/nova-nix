-- | The flags of the commands that go over a flake's outputs, @flake check@
-- and @flake show@, beside those that every command on a flake takes.
module Nix.Cli.FlakeOutputs
  ( -- * Checking
    CheckFlags (..),
    ChecksBuilt (..),
    PathsPrinted (..),
    defaultCheckFlags,
    checkFlag,

    -- * Showing
    ShowFlags (..),
    ShownAs (..),
    defaultShowFlags,
    showFlag,
  )
where

import Nix.Cli.JsonLayout (JsonLayout (..), layoutFlag)
import Nix.Flake.Check.Build (AfterFailure (..))
import Nix.Flake.Output (Coverage (..))
import Nix.Flake.Show (LegacyPackages (..))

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

-- ---------------------------------------------------------------------------
-- Showing
-- ---------------------------------------------------------------------------

-- | What @flake show@ is asked to show.
data ShowFlags = ShowFlags
  { sfCoverage :: !Coverage,
    sfLegacy :: !LegacyPackages,
    sfShownAs :: !ShownAs,
    -- | How JSON is laid out, whether it is asked for or not.
    sfLayout :: !JsonLayout
  }
  deriving (Eq, Show)

-- | What the outputs are shown as.
data ShownAs
  = ShownAsLines
  | -- | Under @--json@.
    ShownAsJson
  deriving (Eq, Show)

defaultShowFlags :: ShowFlags
defaultShowFlags = ShowFlags LocalSystem OmitLegacyPackages ShownAsLines IndentedOnTerminal

-- | 'checkFlag' for @flake show@, none of whose flags takes a value.
showFlag :: String -> Maybe (ShowFlags -> ShowFlags)
showFlag flag = case flag of
  "--all-systems" -> Just (\flags -> flags {sfCoverage = AllSystems})
  "--legacy" -> Just (\flags -> flags {sfLegacy = ShowLegacyPackages})
  "--json" -> Just (\flags -> flags {sfShownAs = ShownAsJson})
  _ -> (\layout flags -> flags {sfLayout = layout}) <$> layoutFlag flag
