-- | The flags of the commands that tell of a flake's trees, fetch them or
-- make files of them, beside those that every command on a flake takes.
module Nix.Cli.FlakeTrees
  ( -- * Printing JSON
    JsonFlags (..),
    defaultJsonFlags,
    jsonFlag,

    -- * Fetching
    PrefetchFlags (..),
    defaultPrefetchFlags,
    prefetchFlag,
    ArchiveFlags (..),
    defaultArchiveFlags,
    archiveFlag,

    -- * Making files
    templateFlag,
    destinationFlag,
  )
where

import Nix.Cli.FlakeOutputs (ShownAs (..))
import Nix.Cli.JsonLayout (JsonLayout (..), layoutFlag)
import Nix.Profile.Generation (Changes (..))

-- | What a command has to say is told in JSON or as it is for a reader, who
-- may be told nothing.
data JsonFlags = JsonFlags
  { jfShownAs :: !ShownAs,
    -- | How JSON is laid out, whether it is asked for or not.
    jfLayout :: !JsonLayout
  }
  deriving (Eq, Show)

-- | What a command does with none of these flags.
defaultJsonFlags :: JsonFlags
defaultJsonFlags = JsonFlags ShownAsLines IndentedOnTerminal

-- | What a flag makes of the flags before it, if it is one of these.
jsonFlag :: String -> Maybe (JsonFlags -> JsonFlags)
jsonFlag flag = case flag of
  "--json" -> Just (\flags -> flags {jfShownAs = ShownAsJson})
  _ -> (\layout flags -> flags {jfLayout = layout}) <$> layoutFlag flag

-- | A command's own flag at the head of the arguments, if one is: what it
-- makes of the flags before it, and the arguments after it.
type OwnFlag flags = [String] -> Maybe (Either String (flags -> flags, [String]))

-- | The flags of @flake prefetch@.
data PrefetchFlags = PrefetchFlags
  { pfJson :: !JsonFlags,
    -- | The path of a link to the tree that keeps it in the store.
    pfOutLink :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | What @flake prefetch@ does with no flag.
defaultPrefetchFlags :: PrefetchFlags
defaultPrefetchFlags = PrefetchFlags defaultJsonFlags Nothing

-- | A flag of @flake prefetch@.
prefetchFlag :: OwnFlag PrefetchFlags
prefetchFlag arguments = case valued ["-o", "--out-link"] arguments of
  Just given -> Just ((\(path, rest) -> (\flags -> flags {pfOutLink = Just path}, rest)) <$> given)
  Nothing -> case arguments of
    flag : rest | Just change <- jsonFlag flag -> Just (Right (\flags -> flags {pfJson = change (pfJson flags)}, rest))
    _ -> Nothing

-- | The flags of @flake archive@.
data ArchiveFlags = ArchiveFlags
  { afJson :: !JsonFlags,
    -- | Under @--dry-run@ no input is fetched.
    afChanges :: !Changes
  }
  deriving (Eq, Show)

-- | What @flake archive@ does with no flag.
defaultArchiveFlags :: ArchiveFlags
defaultArchiveFlags = ArchiveFlags defaultJsonFlags MakeChanges

-- | A flag of @flake archive@.
archiveFlag :: OwnFlag ArchiveFlags
archiveFlag arguments = case arguments of
  "--dry-run" : rest -> Just (Right (\flags -> flags {afChanges = DryRun}, rest))
  flag : rest | Just change <- jsonFlag flag -> Just (Right (\flags -> flags {afJson = change (afJson flags)}, rest))
  _ -> Nothing

-- | The template that @flake init@ and @flake new@ are given, with the
-- arguments after it.
templateFlag :: [String] -> Maybe (Either String (String, [String]))
templateFlag = valued ["-t", "--template"]

-- | The directory that @flake clone@ is to make, with the arguments after it.
destinationFlag :: [String] -> Maybe (Either String (FilePath, [String]))
destinationFlag = valued ["-f", "--dest"]

-- | The value of the flag at the head of the arguments, if it has one of
-- these names.
valued :: [String] -> [String] -> Maybe (Either String (String, [String]))
valued names arguments = case arguments of
  flag : rest | flag `elem` names -> Just $ case rest of
    value : after -> Right (value, after)
    [] -> Left (flag ++ " requires a value")
  _ -> Nothing
