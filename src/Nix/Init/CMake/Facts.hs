-- | What CMake says of a project: the files of a look, which the package set
-- makes by configuring the project as its recipe does
-- (@init/cmake-look.nix@ of the set).
--
-- The files are text in UTF-8, decoded where the evaluator hands them over.
-- A project's own files need not be, and two marks stand for bytes that are
-- not: CMake writes U+FFFD in its trace and its answers, and the look a
-- question mark in what CMake and ninja print, so such bytes in a message
-- cost no project its recipe.
module Nix.Init.CMake.Facts
  ( lookVersion,
    readFacts,
    Facts (..),
    Outcome (..),

    -- * Calls
    Call (..),
    callPlace,
    headed,
    callsOf,
    fetchContentModule,

    -- * The build
    Build (..),
    Owner (..),
    Target (..),
    TargetKind (..),
    Rule (..),
    RuleKind (..),
  )
where

import Control.Monad ((>=>))
import Data.Bits (toIntegralSized)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Init.Recipe (asciiLower, pieces)
import Nix.Json (Json (..), parseJson)

-- | The version of a look that this module reads.
lookVersion :: Int
lookVersion = 1

-- | What one look says.
data Facts = Facts
  { -- | The calls in the project's own files and in CMake's module
    -- FetchContent, in the order that CMake makes them.
    factsCalls :: ![Call],
    -- | The contents that FetchContent would download, by their names.
    factsFetched :: ![Text],
    -- | The packages that @find_package@ does not find.
    factsNotFound :: !(Set Text),
    -- | The values of CMake's cache.
    factsCache :: !(Map Text Text),
    factsOutcome :: !Outcome
  }
  deriving (Eq, Show)

-- | Whether CMake configures the project.
data Outcome
  = -- | What CMake or ninja says where one of them stops.
    Stopped !Text
  | Configured !Build
  deriving (Eq, Show)

-- | A call of a CMake command.
data Call = Call
  { -- | The command, in lower case.
    callCommand :: !Text,
    -- | The file with the call, relative to the project's folder.
    callFile :: !Text,
    callLine :: !Integer,
    -- | The arguments, each item of a list by itself.
    callArguments :: ![Text]
  }
  deriving (Eq, Show)

-- | Where a call is, as a message says it.
callPlace :: Call -> Text
callPlace call = callFile call <> ":" <> T.pack (show (callLine call))

-- | The first argument of a call, empty where a variable leaves it none, and
-- the others.
headed :: Call -> (Text, [Text])
headed call = case callArguments call of
  [] -> ("", [])
  first : others -> (first, others)

-- | The file of the calls in CMake's module FetchContent, wherever CMake has
-- it.
fetchContentModule :: Text
fetchContentModule = "FetchContent.cmake"

-- | The arguments of the calls of a command, given in lower case.
callsOf :: Text -> Facts -> [(Text, [Text])]
callsOf command facts = [headed call | call <- factsCalls facts, callCommand call == command]

-- | The build that CMake writes, and what the look's trials of it say.  Every
-- path is relative to the build folder.
data Build = Build
  { buildTargets :: ![Target],
    buildRules :: ![Rule],
    -- | The files that building the project makes or reads.
    buildFiles :: !(Set Text),
    -- | Those that the install rules put into the package, and a dot where
    -- they put anything there.
    buildInstalled :: !(Set Text),
    -- | What CMake says of the install rule that stops, if one does.
    buildStopped :: !(Maybe Text),
    -- | The libraries of the link lines that the linker does not find.
    buildUnlinked :: !(Set Text)
  }
  deriving (Eq, Show)

-- | The project that a target or a rule is of.
data Owner
  = RootProject
  | -- | One that the root project brings along, by its name.
    InnerProject !Text
  deriving (Eq, Show)

-- | Something that the project builds.
data Target = Target
  { targetId :: !Text,
    targetName :: !Text,
    targetKind :: !TargetKind,
    targetOwner :: !Owner,
    -- | The name of its file, if it has one.
    targetFileName :: !(Maybe Text),
    targetArtifacts :: ![Text],
    -- | The targets that it needs, by their ids.
    targetNeeds :: ![Text],
    -- | The pieces of its link line.
    targetLinks :: ![Text]
  }
  deriving (Eq, Show)

-- | What a target is, as far as a package differs by it.
data TargetKind = Program | DynamicLibrary | StaticLibrary | OtherTarget
  deriving (Eq, Show)

-- | An install rule.
data Rule = Rule
  { ruleOwner :: !Owner,
    ruleKind :: !RuleKind
  }
  deriving (Eq, Show)

-- | What an install rule is, as far as a package differs by it.
data RuleKind
  = -- | It installs the files by which CMake finds the project as a package.
    ExportRule
  | OtherRule
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- From the files
-- ---------------------------------------------------------------------------

-- | The facts in the files of a look, given by their paths, or which file
-- cannot be read.
readFacts :: Map Text Text -> Either Text Facts
readFacts files = do
  status <- file files "status"
  calls <- traverse (json "trace" callOf) . lineList =<< file files "trace"
  fetched <- lineList <$> file files "fetched"
  notFound <- pieces (== ';') <$> file files "not-found"
  cache <- file files "cache"
  outcome <- if status == "0\n" then Configured <$> readBuild files else Stopped <$> file files "errors"
  pure
    Facts
      { factsCalls = calls,
        factsFetched = fetched,
        factsNotFound = Set.fromList notFound,
        factsCache = Map.fromList (concatMap cacheEntry (lineList cache)),
        factsOutcome = outcome
      }

readBuild :: Map Text Text -> Either Text Build
readBuild files = do
  model <- json modelFile modelOf =<< file files modelFile
  targets <- traverse (\(owner, path) -> reply path (targetOf owner)) (modelTargets model)
  rules <- traverse (\(owner, path) -> reply path (rulesOf owner)) (modelDirectories model)
  made <- file files "built"
  installed <- file files "installed"
  stopped <- T.words <$> file files "stopped"
  unlinked <- file files "unlinked"
  pure
    Build
      { buildTargets = targets,
        buildRules = concat rules,
        buildFiles = Set.fromList (lineList made),
        buildInstalled = Set.fromList (lineList installed),
        buildStopped = if null stopped then Nothing else Just (T.unwords stopped),
        buildUnlinked = Set.fromList (lineList unlinked)
      }
  where
    modelFile = "codemodel.json"
    reply path form = json name form =<< file files name
      where
        name = "reply/" <> path

file :: Map Text Text -> Text -> Either Text Text
file files name = maybe (Left ("the package set's look at the project has no file " <> name)) Right (Map.lookup name files)

-- | The value of a JSON text of a file, in the form that the reader takes.
json :: Text -> (Json -> Maybe a) -> Text -> Either Text a
json name form = either (Left . unread) (maybe (Left (unread "it has another form")) Right . form) . parseJson
  where
    unread why = "this nova-nix cannot read the file " <> name <> " of the package set's look at the project: " <> why

lineList :: Text -> [Text]
lineList = pieces (`elem` ['\r', '\n'])

-- | An entry @NAME:TYPE=VALUE@ of the cache, whose other lines are comments.
cacheEntry :: Text -> [(Text, Text)]
cacheEntry line
  | any (`T.isPrefixOf` line) ["#", "//"] || T.null assigned = []
  | otherwise = [(name, T.drop 1 assigned)]
  where
    (name, typed) = T.breakOn ":" line
    assigned = snd (T.breakOn "=" typed)

-- ---------------------------------------------------------------------------
-- From CMake's JSON
-- ---------------------------------------------------------------------------

callOf :: Json -> Maybe Call
callOf =
  members >=> \call ->
    Call . asciiLower
      <$> at "cmd" text call
      <*> at "file" text call
      <*> at "line" integer call
      <*> (concatMap items <$> listAt "args" text call)
  where
    -- A variable that is not set leaves a call no argument, and one that is
    -- empty an empty one.
    items argument
      | T.null argument = [argument]
      | otherwise = pieces (== ';') argument

-- | The targets and the folders of a build, each with its project and the
-- file of CMake's answer that says more of it.
data Model = Model
  { modelTargets :: ![(Owner, Text)],
    modelDirectories :: ![(Owner, Text)]
  }

-- | A build of one configuration, as ninja has.
modelOf :: Json -> Maybe Model
modelOf =
  members >=> listAt "configurations" members >=> listToMaybe >=> \configuration -> do
    projects <- listAt "projects" (members >=> at "name" text) configuration
    let owned entry = (,) <$> (at "projectIndex" integer entry >>= owner projects) <*> at "jsonFile" text entry
    Model <$> listAt "targets" (members >=> owned) configuration <*> listAt "directories" (members >=> owned) configuration
  where
    owner projects index
      | index == 0 = Just RootProject
      | otherwise = InnerProject <$> (toIntegralSized index >>= \place -> listToMaybe (drop place projects))

targetOf :: Owner -> Json -> Maybe Target
targetOf owner =
  members >=> \target ->
    Target
      <$> at "id" text target
      <*> at "name" text target
      <*> (kind <$> at "type" text target)
      <*> pure owner
      <*> traverse text (Map.lookup "nameOnDisk" target)
      <*> listAt "artifacts" (members >=> at "path" text) target
      <*> listAt "dependencies" (members >=> at "id" text) target
      <*> maybe (Just []) (members >=> listAt "commandFragments" (members >=> at "fragment" text)) (Map.lookup "link" target)
  where
    kind name = case name of
      "EXECUTABLE" -> Program
      "SHARED_LIBRARY" -> DynamicLibrary
      "MODULE_LIBRARY" -> DynamicLibrary
      "STATIC_LIBRARY" -> StaticLibrary
      _ -> OtherTarget

rulesOf :: Owner -> Json -> Maybe [Rule]
rulesOf owner = members >=> listAt "installers" (members >=> at "type" (fmap (Rule owner . kind) . text))
  where
    kind name = if name == "export" then ExportRule else OtherRule

members :: Json -> Maybe (Map Text Json)
members (JsonObject object) = Just object
members _ = Nothing

text :: Json -> Maybe Text
text (JsonString value) = Just value
text _ = Nothing

integer :: Json -> Maybe Integer
integer (JsonInt value) = Just value
integer _ = Nothing

-- | The member of a name, in a form.
at :: Text -> (Json -> Maybe a) -> Map Text Json -> Maybe a
at name form object = Map.lookup name object >>= form

-- | The items of the array of a name, each in a form.  CMake leaves out an
-- array that would be empty.
listAt :: Text -> (Json -> Maybe a) -> Map Text Json -> Maybe [a]
listAt name form object = case Map.lookup name object of
  Nothing -> Just []
  Just (JsonArray values) -> traverse form values
  Just _ -> Nothing
