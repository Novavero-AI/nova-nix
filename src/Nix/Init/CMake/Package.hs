-- | What the package of a CMake project holds: what the project's install
-- rules put there, and the programs and DLLs that they leave out and that the
-- recipe copies.
module Nix.Init.CMake.Package
  ( Contents (..),
    Installing (..),
    packageContents,
    builtTargets,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Init.CMake.Facts (Build (..), Owner (..), Rule (..), RuleKind (..), Target (..), TargetKind (..))
import Nix.Init.Recipe (asciiLower)

-- | What the package holds, and what of the build it does not.
data Contents = Contents
  { contentsInstalling :: !Installing,
    -- | The files that the recipe copies, by their paths in the build folder.
    contentsCopied :: ![Text],
    -- | Those that it does not, since it copies another of the same name.
    contentsTwins :: ![Text],
    -- | The names of the programs and DLLs that are left out, each with the
    -- project that builds it, or with the root where the package is that of
    -- every project.
    contentsLeft :: ![(Owner, Text)],
    -- | The names of the root project's libraries that no install rule takes.
    contentsUninstalled :: ![Text],
    -- | Whether it holds a program, or where an install rule stops, whether
    -- the project builds one.
    contentsHasProgram :: !Bool
  }
  deriving (Eq, Show)

-- | What the project's install rules do.
data Installing
  = InstallsNothing
  | InstallsFiles
  | -- | One stops where the look tries it, with this message.
    InstallStops !Text
  deriving (Eq, Show)

-- | A program or a DLL that is built, with its path in the build folder.
data Built = Built
  { builtTarget :: !Target,
    builtFile :: !Text
  }

-- | The programs and DLLs of a build.  A target that is excluded from the
-- build is none of them.
built :: Build -> [Built]
built build =
  [ Built target file
  | target <- buildTargets build,
    targetKind target `elem` [Program, DynamicLibrary],
    any (`Set.member` buildFiles build) (targetArtifacts target),
    file <- targetArtifacts target,
    Just (T.takeWhileEnd (/= '/') file) == targetFileName target
  ]

-- | The targets of those, whose link lines the build runs.
builtTargets :: Build -> [Target]
builtTargets = map builtTarget . built

-- | What the package of a build holds.
--
-- It is the root project's own, or that of every project in it where the root
-- has no program or DLL: a library that a project brings along builds programs
-- of its own.  Where only a project that it brings along has install rules,
-- they are for that one, and the recipe does not run them.
packageContents :: Build -> Contents
packageContents build = case installing of
  InstallStops _ -> Contents installing [] [] [] [] (any isProgram everything)
  _ ->
    Contents
      { contentsInstalling = installing,
        contentsCopied = map (builtFile . NE.head) wanted,
        contentsTwins = concatMap (map builtFile . NE.tail) wanted,
        contentsLeft = [(if isOwn (builtTarget one) then RootProject else targetOwner (builtTarget one), nameOf one) | one <- everything, not (isPacked one), not (isInstalled one)],
        contentsUninstalled = [targetName target | target <- buildTargets build, targetOwner target == RootProject, targetKind target `elem` [StaticLibrary, DynamicLibrary], not (hasInstalled target)],
        contentsHasProgram = any (\one -> isProgram one && (isPacked one || isInstalled one)) everything
      }
  where
    everything = built build
    isProgram = (== Program) . targetKind . builtTarget
    hasRoot = any ((== RootProject) . targetOwner . builtTarget) everything
    isOwn target = not hasRoot || targetOwner target == RootProject
    rules = [rule | rule <- buildRules build, not hasRoot || ruleOwner rule == RootProject]
    installed = if null rules then Set.empty else buildInstalled build
    installing = case buildStopped build of
      Just message | not (null rules) -> InstallStops message
      _ | Set.null installed -> InstallsNothing
      _ -> InstallsFiles
    isInstalled one = Set.member (builtFile one) installed
    hasInstalled = any (`Set.member` installed) . targetArtifacts
    -- Rules that install what a target of the project makes, or the CMake files
    -- of a library, say what of the build is to be installed.  Others may be
    -- for data alone.
    decided = any hasInstalled (filter isOwn (buildTargets build)) || any ((== ExportRule) . ruleKind) rules
    start = Set.fromList [targetId (builtTarget one) | one <- everything, isOwn (builtTarget one), not decided || isInstalled one]
    -- Those with the DLLs that they need, of whichever project.
    needed = needs (buildTargets build) start
    isPacked one = Set.member (targetId target) start || targetKind target /= Program && Set.member (targetId target) needed
      where
        target = builtTarget one
    -- Those that no rule installs are copied into one folder, which has room
    -- for one of a name.
    wanted = Map.elems (byName [one | one <- everything, isPacked one, not (isInstalled one)])

nameOf :: Built -> Text
nameOf = T.takeWhileEnd (/= '/') . builtFile

byName :: [Built] -> Map Text (NonEmpty Built)
byName files = Map.fromListWith (flip (<>)) [(asciiLower (nameOf file), file :| []) | file <- files]

-- | These targets and all that they need, by their ids.
needs :: [Target] -> Set Text -> Set Text
needs targets = \start -> go start (Set.toList start)
  where
    go seen [] = seen
    go seen (target : others) = go (Set.union seen next) (Set.toList next <> others)
      where
        next = Set.difference (Map.findWithDefault Set.empty target byId) seen
    byId = Map.fromList [(targetId target, Set.fromList (targetNeeds target)) | target <- targets]
