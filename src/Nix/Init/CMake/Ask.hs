-- | The libraries that a CMake project asks for, each with the package that
-- the set has for it.
module Nix.Init.CMake.Ask
  ( Ask (..),
    Found (..),
    asksOf,
    linksOf,
    isFetching,
    unfoundFiles,

    -- * What the set lacks
    lacking,
    mentions,
    missingParts,
  )
where

import Data.Char (isAlphaNum, isAscii)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Init.CMake.Facts (Build (..), Call (..), Facts (..), Target (..), callPlace, fetchContentModule, headed)
import Nix.Init.Library (Asked (..), LibraryNames, Provider (..), provider)
import Nix.Init.Recipe (asciiLower, headOr, pieces)

-- | An ask for one library.
data Ask = Ask
  { -- | What the project calls it.
    askLibrary :: !Text,
    -- | The variable that is to hold it.
    askVariable :: !Text,
    -- | Where the project asks for it.
    askPlace :: !Text,
    askFound :: !Found,
    askProvider :: !(Maybe Provider)
  }
  deriving (Eq, Show)

-- | Whether CMake, or the linker, finds what it looks for.
data Found = Found | NotFound
  deriving (Eq, Show)

-- | What the calls of a project ask for.
asksOf :: LibraryNames -> Facts -> [Ask]
asksOf names facts = concatMap asked (factsCalls facts)
  where
    asked call = libraries <> concatMap component (named <> used)
      where
        (variable, options) = headed call
        libraries = case callCommand call of
          "find_package" -> [ask CMakePackage [variable] variable (if Set.member variable (factsNotFound facts) then NotFound else Found)]
          -- The other arguments, folders and options, have no package.
          "find_library" -> [ask LinkedLibrary (soughtIn options) variable (if isNotFound facts variable then NotFound else Found)]
          -- One that the set does not have is no library, and is named with the
          -- files that the project does not find.
          "find_program" -> [ask ProgramFile (soughtIn options) variable Found | isNotFound facts variable, isJust (provider names ProgramFile (soughtIn options))]
          "pkg_check_modules" -> pkgConfig : [ask PkgConfigModule [name] name modulesFound | name <- modules]
          "pkg_search_module" -> pkgConfig : [ask PkgConfigModule modules variable modulesFound | not (null modules)]
          _ -> []
        ask kind wanted holder found = Ask (headOr holder wanted) holder (callPlace call) found (provider names kind wanted)
        -- A component that the set has in a package of its own goes by the name
        -- of the target that CMake's module makes for it.
        named = [variable <> "::" <> option | callCommand call == "find_package", option <- options]
        used = [target | (target, holder) <- vulkanPrograms, any (\word -> any (`T.isInfixOf` word) [target, holder]) (callArguments call)]
        component target = [ask CMakePackage [target] target Found | isJust (provider names CMakePackage [target])]
        -- A project may include CMake's module for it with no find_package.
        pkgConfig = ask CMakePackage ["PkgConfig"] variable Found
        modules = filter (not . T.null) (map withoutVersion (filter (`Set.notMember` pkgConfigOptions) options))
        withoutVersion = T.takeWhile (`notElem` ['<', '>', '=', ' '])
        modulesFound = if Map.lookup (variable <> "_FOUND") (factsCache facts) == Just "" then NotFound else Found
    pkgConfigOptions = Set.fromList ["REQUIRED", "QUIET", "NO_CMAKE_PATH", "NO_CMAKE_ENVIRONMENT_PATH", "IMPORTED_TARGET", "GLOBAL"]

-- | The programs that CMake's module for Vulkan looks for though no component
-- names them, each by its target and the variable that holds its path.  A
-- project that asks for Vulkan alone may use them, and the module finds
-- Vulkan without them.  CMake writes the variable's own name in the value of
-- one that it does not find, so a call that uses the value has the name too.
vulkanPrograms :: [(Text, Text)]
vulkanPrograms =
  [ ("Vulkan::glslc", "Vulkan_GLSLC_EXECUTABLE"),
    ("Vulkan::glslangValidator", "Vulkan_GLSLANG_VALIDATOR_EXECUTABLE")
  ]

-- | What the link lines of these targets name, the build does not make, and
-- only the linker looks for, in vain.
linksOf :: LibraryNames -> Build -> [Target] -> [Ask]
linksOf names build targets =
  [ Ask library library ("linked by " <> targetName target) NotFound (provider names LinkedLibrary [library])
  | target <- targets,
    library <- concatMap (mapMaybe (T.stripPrefix "-l") . pieces (== ' ')) (targetLinks target),
    Set.member library (buildUnlinked build),
    not (any (`Set.member` made) ["lib" <> library <> ".a", "lib" <> library <> ".dll.a", library <> ".lib"])
  ]
  where
    made = Set.map (T.takeWhileEnd (/= '/')) (buildFiles build)

-- | Whether FetchContent asks.  Where it finds nothing it downloads, so the
-- library is a download and named so.
isFetching :: Ask -> Bool
isFetching ask = (fetchContentModule <> ":") `T.isPrefixOf` askPlace ask

-- | The programs and files that the project's own calls do not find.  Of a
-- check for several headers it is the variable that CMake sets for them all.
unfoundFiles :: Facts -> [Text]
unfoundFiles facts = concatMap unfound (factsCalls facts)
  where
    unfound call
      | command `elem` ["check_include_file", "check_include_file_cxx", "check_include_files", "check_include_files_cxx"] =
          [if [option] == take 1 options then variable else option | option <- options, Map.lookup option (factsCache facts) == Just ""]
      | command `elem` ["find_program", "find_path", "find_file"] && isNotFound facts variable = [headOr variable (soughtIn options)]
      | otherwise = []
      where
        command = callCommand call
        (variable, options) = headed call

soughtIn :: [Text] -> [Text]
soughtIn = filter (`notElem` ["NAMES", ""])

isNotFound :: Facts -> Text -> Bool
isNotFound facts variable = Map.lookup variable (factsCache facts) == Just (variable <> "-NOTFOUND")

-- ---------------------------------------------------------------------------
-- What the set lacks
-- ---------------------------------------------------------------------------

-- | The asks for what the set does not have, the first for each library.
lacking :: [Ask] -> [Ask]
lacking = firsts Set.empty . filter (\ask -> isNothing (askProvider ask) && not (isFetching ask))
  where
    firsts _ [] = []
    firsts seen (ask : others)
      | Set.member library seen = firsts seen others
      | otherwise = ask : firsts (Set.insert library seen) others
      where
        library = asciiLower (askLibrary ask)

-- | Whether a message of CMake or ninja has every word of a name.  An
-- apostrophe in a word of the message is of it, and one around it a quote.
mentions :: Text -> Text -> Bool
mentions message = \name -> let named = wordsWith [] name in not (null named) && all (`Set.member` said) named
  where
    said = Set.fromList (map (T.dropAround (== '\'')) (wordsWith ['\''] message))
    wordsWith besides = pieces (\c -> not (isAscii c && isAlphaNum c || c == '_' || c `elem` besides))

-- | The parts that CMake, stopping with this message, does not find of the
-- libraries whose package it has.
missingParts :: Text -> [Ask] -> [(Ask, Text)]
missingParts message asks =
  [ (ask, T.strip parts)
  | ask@Ask {askProvider = Just (Package _)} <- asks,
    (askPlace ask <> " ") `T.isInfixOf` said,
    report <- drop 1 (T.splitOn "Could NOT find " said),
    Just parts <- [T.takeWhile (/= ')') <$> T.stripPrefix (askLibrary ask <> " (missing:") report]
  ]
  where
    -- CMake breaks its lines anywhere between two words.
    said = T.unwords (T.words message)
