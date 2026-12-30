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
import Nix.Cli.FlakeTrees (ArchiveFlags, JsonFlags, PrefetchFlags, archiveFlag, defaultArchiveFlags, defaultJsonFlags, defaultPrefetchFlags, destinationFlag, jsonFlag, prefetchFlag, templateFlag)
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
  | -- | @flake info@: the same, under a name that is deprecated.
    FlakeInfo !(Maybe String) !JsonFlags
  | -- | @flake prefetch@: its tree is put into the store.
    FlakePrefetch !(Maybe String) !PrefetchFlags
  | -- | @flake prefetch-inputs@: the trees of its inputs are.
    FlakePrefetchInputs !(Maybe String)
  | -- | @flake archive@: its tree is, and those of its inputs.
    FlakeArchive !(Maybe String) !ArchiveFlags
  | -- | @flake clone@: its repository is cloned into a directory.
    FlakeClone !(Maybe String) !(Maybe FilePath)
  | -- | @flake init@: the files of a template are made in the working
    -- directory.
    FlakeInit !(Maybe String)
  | -- | @flake new@: they are in a directory, which is made for them.
    FlakeNew !(Maybe FilePath) !(Maybe String)
  deriving (Eq, Show)

-- | The commands by the word that names each, before any argument is read.
flakeCommands :: [(String, FlakeCommand)]
flakeCommands =
  [ ("lock", FlakeLock Nothing),
    ("update", FlakeUpdate Nothing []),
    ("check", FlakeCheck Nothing defaultCheckFlags),
    ("show", FlakeShow Nothing defaultShowFlags),
    ("metadata", FlakeMetadata Nothing defaultJsonFlags),
    ("info", FlakeInfo Nothing defaultJsonFlags),
    ("prefetch", FlakePrefetch Nothing defaultPrefetchFlags),
    ("prefetch-inputs", FlakePrefetchInputs Nothing),
    ("archive", FlakeArchive Nothing defaultArchiveFlags),
    ("clone", FlakeClone Nothing Nothing),
    ("init", FlakeInit Nothing),
    ("new", FlakeNew Nothing Nothing)
  ]

-- | What a command locks the flake for, where it takes the flags that say how
-- one is locked.  Those that only fetch a tree lock nothing, and the flake of
-- a template is no one's to lock here.
flakeLocker :: FlakeCommand -> Maybe Locker
flakeLocker command = case command of
  FlakeLock _ -> Just LocksInputs
  FlakeUpdate _ _ -> Just UpdatesInputs
  FlakeCheck _ _ -> Just UsesFlake
  FlakeShow _ _ -> Just UsesFlake
  FlakeMetadata _ _ -> Just UsesFlake
  FlakeInfo _ _ -> Just UsesFlake
  FlakePrefetchInputs _ -> Just UsesFlake
  FlakeArchive _ _ -> Just UsesFlake
  FlakePrefetch _ _ -> Nothing
  FlakeClone _ _ -> Nothing
  FlakeInit _ -> Nothing
  FlakeNew _ _ -> Nothing

-- | Whether a command evaluates what the flake's outputs hold, and so takes
-- the flags of an evaluation and of the builds one can ask for.
evaluatesOutputs :: FlakeCommand -> Bool
evaluatesOutputs command = case command of
  FlakeLock _ -> False
  FlakeUpdate _ _ -> False
  FlakeCheck _ _ -> True
  FlakeShow _ _ -> True
  FlakeInit _ -> True
  FlakeNew _ _ -> True
  FlakeMetadata _ _ -> False
  FlakeInfo _ _ -> False
  FlakePrefetch _ _ -> False
  FlakePrefetchInputs _ -> False
  FlakeArchive _ _ -> False
  FlakeClone _ _ -> False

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
  FlakeMetadata given flags -> told "metadata" FlakeMetadata given flags
  FlakeInfo given flags -> told "info" FlakeInfo given flags
  FlakePrefetch given flags -> own prefetchFlag (FlakePrefetch given) flags (operand "prefetch" (`FlakePrefetch` flags) given)
  FlakePrefetchInputs given -> operand "prefetch-inputs" FlakePrefetchInputs given
  FlakeArchive given flags -> own archiveFlag (FlakeArchive given) flags (operand "archive" (`FlakeArchive` flags) given)
  FlakeClone given to -> case destinationFlag (argument : rest) of
    Just named -> (\(path, after) -> (FlakeClone given (Just path), after)) <$> named
    Nothing -> operand "clone" (`FlakeClone` to) given
  FlakeInit _ -> case templateFlag (argument : rest) of
    Just named -> (\(template, after) -> (FlakeInit (Just template), after)) <$> named
    Nothing -> case argument of
      '-' : _ -> unknown "init"
      _ -> Left "flake init writes to the working directory and takes no other; use flake new for one"
  FlakeNew to template -> case templateFlag (argument : rest) of
    Just named -> (\(given, after) -> (FlakeNew to (Just given), after)) <$> named
    Nothing -> case argument of
      '-' : _ -> unknown "new"
      _
        | isJust to -> Left "flake new takes one DIRECTORY, not two"
        | otherwise -> Right (FlakeNew (Just argument) template, rest)
  where
    -- What a command takes that has only the flags of JSON.
    told word named given flags = case jsonFlag argument of
      Just change -> Right (named given (change flags), rest)
      Nothing -> operand word (`named` flags) given
    -- One of the flags a command has to itself, or what else it takes.
    own flag named flags other = maybe other (fmap (\(change, after) -> (named (change flags), after))) (flag (argument : rest))
    unknown word = Left ("unknown flake " ++ word ++ " flag: " ++ argument)
    -- A command's one operand, the flake.
    operand word named given = case argument of
      '-' : _ -> unknown word
      _
        | isJust given -> Left ("flake " ++ word ++ " takes one FLAKE, not two")
        | otherwise -> Right (named (Just argument), rest)
