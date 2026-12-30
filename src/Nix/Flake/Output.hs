-- | What the outputs of a flake are, by name: which names have a meaning,
-- how deep below each the things it holds are, and what those things are.
-- "Nix.Flake.Check" checks outputs by it and "Nix.Flake.Show" shows them.
module Nix.Flake.Output
  ( -- * Kinds of output
    OutputKind (..),
    Shape (..),
    Content (..),
    DerivationUse (..),
    outputKind,

    -- * Systems
    Systems (..),
    Coverage (..),
    covers,
  )
where

import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)

-- ---------------------------------------------------------------------------
-- Kinds of output
-- ---------------------------------------------------------------------------

-- | What an output is, by its name.
data OutputKind = OutputKind
  { -- | Where below the output its things are.
    kindShape :: !Shape,
    -- | What each of them is.
    kindContent :: !Content,
    -- | What to write in the output's place, where its name is an old one.
    kindReplacement :: !(Maybe Text)
  }
  deriving (Eq, Show)

-- | Where below an output its things are.
data Shape
  = -- | The output is the thing.
    Itself
  | -- | A set of things by name.
    ByName
  | -- | A set of one thing for each system.
    BySystem
  | -- | A set for each system of things by name.
    BySystemAndName
  | -- | Sets inside sets, with a thing wherever one stops.
    AnyDepth
  deriving (Eq, Show)

-- | What a thing in an output is.
data Content
  = Derivation !DerivationUse
  | App
  | Bundler
  | -- | A Nixpkgs overlay.
    Overlay
  | -- | A NixOS module.
    Module
  | -- | A NixOS configuration.
    Configuration
  | -- | What @flake init@ copies.
    Template
  | -- | A system's packages as Nixpkgs lays them out, sets inside sets that
    -- are too many to evaluate unasked.
    PackageTree
  | -- | A thing with a meaning to other tools alone.
    Unchecked
  | -- | A thing under a name with no meaning.
    Unknown
  deriving (Eq, Show)

-- | What a derivation is there for.
data DerivationUse
  = Package
  | DevelopmentEnvironment
  | -- | One that @flake check@ builds.
    Check
  | -- | One that Hydra builds.
    Job
  deriving (Eq, Show)

-- | What the output of a name is.
outputKind :: Text -> OutputKind
outputKind name = case name of
  "apps" -> current BySystemAndName App
  "bundlers" -> current BySystemAndName Bundler
  "checks" -> current BySystemAndName (Derivation Check)
  "devShells" -> current BySystemAndName (Derivation DevelopmentEnvironment)
  "formatter" -> current BySystem (Derivation Package)
  "hydraJobs" -> current AnyDepth (Derivation Job)
  "legacyPackages" -> current BySystem PackageTree
  "nixosConfigurations" -> current ByName Configuration
  "nixosModules" -> current ByName Module
  "overlays" -> current ByName Overlay
  "packages" -> current BySystemAndName (Derivation Package)
  "templates" -> current ByName Template
  "defaultApp" -> old BySystem App "apps.<system>.default"
  "defaultBundler" -> old BySystem Bundler "bundlers.<system>.default"
  "defaultPackage" -> old BySystem (Derivation Package) "packages.<system>.default"
  "defaultTemplate" -> old Itself Template "templates.default"
  "devShell" -> old BySystem (Derivation DevelopmentEnvironment) "devShells.<system>.default"
  "nixosModule" -> old Itself Module "nixosModules.default"
  "overlay" -> old Itself Overlay "overlays.default"
  _
    | name `Set.member` otherToolsOutputs -> current Itself Unchecked
    | otherwise -> current Itself Unknown
  where
    current shape content = OutputKind shape content Nothing
    old shape content = OutputKind shape content . Just

-- | The outputs whose meaning is another tool's.
otherToolsOutputs :: Set Text
otherToolsOutputs =
  Set.fromList
    [ "darwinConfigurations",
      "darwinModules",
      "flakeModule",
      "flakeModules",
      "herculesCI",
      "homeConfigurations",
      "homeModule",
      "homeModules",
      "lib",
      "nixopsConfigurations"
    ]

-- ---------------------------------------------------------------------------
-- Systems
-- ---------------------------------------------------------------------------

-- | The systems whose outputs a command looks at.
data Systems = Systems
  { -- | The system the command runs for.
    localSystem :: !Text,
    systemsCovered :: !Coverage
  }
  deriving (Eq, Show)

-- | Whether a command looks past the outputs of its own system.
data Coverage
  = LocalSystem
  | -- | Under @--all-systems@.
    AllSystems
  deriving (Eq, Show)

-- | Whether a command looks at the outputs of a system.
covers :: Systems -> Text -> Bool
covers (Systems local coverage) system = coverage == AllSystems || system == local
