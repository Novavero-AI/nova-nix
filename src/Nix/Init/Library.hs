-- | The libraries that a package set has, by the names that a project asks
-- for them by.
module Nix.Init.Library
  ( LibraryNames,
    readLibraryNames,
    Asked (..),
    Provider (..),
    provider,
  )
where

import Control.Applicative ((<|>))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Nix.Init.Recipe (asciiLower)
import Nix.Json (Json (..))

-- | How a project names a library.
data Asked
  = -- | As a CMake package.
    CMakePackage
  | -- | As a module of pkg-config.
    PkgConfigModule
  | -- | As a linker does, after @-l@.
    LinkedLibrary
  deriving (Eq, Show)

-- | What has a library.
data Provider
  = -- | The toolchain, so that a recipe needs no package for it.
    Toolchain
  | -- | The package of this name.
    Package !Text
  deriving (Eq, Show)

-- | The provider of each name.
data LibraryNames = LibraryNames
  { cmakePackages :: !(Map Text Provider),
    -- | The same by their names in lower case.
    cmakePackagesInAnyCase :: !(Map Text Provider),
    pkgConfigModules :: !(Map Text Provider),
    linkedLibraries :: !(Map Text Provider)
  }

-- | The names as a package set lists them: under @cmake@, @pkg-config@ and
-- @link@ an object each, of a package by name, or null for the toolchain.
readLibraryNames :: Json -> Either Text LibraryNames
readLibraryNames json = maybe (Left "the package set lists its libraries in a form that this nova-nix does not read") Right $ do
  kinds <- members json
  packages <- under "cmake" kinds
  LibraryNames packages (Map.mapKeysWith (\_ first -> first) asciiLower packages) <$> under "pkg-config" kinds <*> under "link" kinds
  where
    under kind kinds = Map.lookup kind kinds >>= members >>= traverse providerOf
    members (JsonObject object) = Just object
    members _ = Nothing
    providerOf JsonNull = Just Toolchain
    providerOf (JsonString package) = Just (Package package)
    providerOf _ = Nothing

-- | The provider of the first of these names that has one.  A CMake package
-- is found whatever the case of its name, as Windows finds the package's
-- file.
provider :: LibraryNames -> Asked -> [Text] -> Maybe Provider
provider names asked = listToMaybe . mapMaybe known
  where
    known name = case asked of
      CMakePackage -> Map.lookup name (cmakePackages names) <|> Map.lookup (asciiLower name) (cmakePackagesInAnyCase names)
      PkgConfigModule -> Map.lookup name (pkgConfigModules names)
      LinkedLibrary -> Map.lookup name (linkedLibraries names)
