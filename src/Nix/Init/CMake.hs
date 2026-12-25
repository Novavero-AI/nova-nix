-- | Projects that CMake builds.
--
-- CMake says itself what a project needs and builds.  A look is a build of the
-- package set's that configures the project as its recipe does and keeps what
-- CMake says.  The packages of the libraries that the project asks for, and
-- what it downloads, are in the next look, until one asks for no more, and
-- the recipe is that of the last look.
module Nix.Init.CMake
  ( cmakeDetector,
    cmakeRecipe,
  )
where

import Control.Monad (filterM)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (mapAccumM)
import Nix.Bundle (defaultFolder)
import Nix.Eval.DirEntry (NodeKind (..))
import Nix.Init.CMake.Ask (Ask (..), Found (..), asksOf, isFetching, lacking, linksOf, mentions, missingParts, unfoundFiles)
import Nix.Init.CMake.Download (Checked (..), Commit (..), Download (..), Options (..), Origin (..), Sources (..), contentName, downloadBindings, downloadChecked, downloadCopies, downloadLabel, downloadName, fetchContentFolder, optionsOf, pinContent, pinFile)
import Nix.Init.CMake.Facts (Build (..), Call (..), Facts (..), Outcome (..), Owner (..), callPlace, callsOf, fetchContentModule, lookVersion, readFacts)
import Nix.Init.CMake.Package (Contents (..), Installing (..), builtTargets, packageContents)
import Nix.Init.Library (LibraryNames, Provider (..), readLibraryNames)
import Nix.Init.Recipe (Attribute (..), Definition, Detector (..), Folder (..), Looks (..), Recipe (..), RecipeSource (..), asciiLower, attribute, callLines, definitionFlag, definitionName, enumerated, headOr, letLines, nixString, pieces, shellWord, storeName, textLines)
import Nix.Json (Json (..))

-- | CMake projects.
cmakeDetector :: Detector
cmakeDetector =
  Detector
    { detectorProject = "CMake",
      detectorMarker = "CMakeLists.txt",
      detectorRecipe = FromLooks cmakeRecipe
    }

-- | The recipe of the CMake project in a folder, or why there is none.
cmakeRecipe :: (Monad m) => [Definition] -> Folder m -> Looks m -> m (Either Text Recipe)
cmakeRecipe definitions folder looks = runExceptT $ do
  mapM_ (throwError . reserved) (take 1 (filter (`Set.member` lookVariables) (map variableOf definitions)))
  project <- lift (readProject folder)
  settle folder looks project (Given Set.empty (map definitionFlag definitions) Map.empty)
  where
    variableOf = T.takeWhile (/= ':') . definitionName
    reserved variable = "-D" <> variable <> " cannot be given: init sets " <> variable <> " itself to look at the project"

-- | The variables that a look gives CMake after all others, so that it would
-- not have a person's value, and the recipe would.
lookVariables :: Set Text
lookVariables = Set.fromList ["CMAKE_PROJECT_INCLUDE", "CMAKE_PROJECT_TOP_LEVEL_INCLUDES", "FETCHCONTENT_FULLY_DISCONNECTED"]

-- ---------------------------------------------------------------------------
-- The project's folder
-- ---------------------------------------------------------------------------

-- | What the project's folder says besides CMake.
data Project = Project
  { projectName :: !Text,
    -- | CMake's folder for the build, or another where a file has that name.
    projectBuildFolder :: !Text,
    -- | The folders of git submodules that hold nothing.
    projectEmptySubmodules :: ![Text],
    -- | The note on the project's presets, if it has any.
    projectPresets :: ![Text]
  }

readProject :: (Monad m) => Folder m -> m Project
readProject folder = do
  entries <- folderEntries folder ""
  kinds <- traverse (folderKind folder) (filter ((== defaultBuildFolder) . asciiLower . T.pack) entries)
  modules <- maybe [] (mapMaybe submodulePath . T.lines) . (either (const Nothing) Just . TE.decodeUtf8' =<<) <$> folderFile folder ".gitmodules"
  emptied <- filterM (fmap null . folderEntries folder . T.unpack) modules
  presets <- folderKind folder presetsFile
  pure
    Project
      { projectName = folderName folder,
        projectBuildFolder = if Just RegularNode `elem` kinds then "build-cmake" else defaultBuildFolder,
        projectEmptySubmodules = emptied,
        projectPresets = ["the project has a " <> T.pack presetsFile <> ", whose presets the recipe does not use; nova-nix init -DNAME=VALUE gives CMake an option of one" | isJust presets]
      }
  where
    presetsFile = "CMakePresets.json"
    submodulePath line = case T.breakOn "=" line of
      (key, value) | T.strip key == "path", path <- T.strip (T.drop 1 value), not (T.null path) -> Just path
      _ -> Nothing

defaultBuildFolder :: Text
defaultBuildFolder = "build"

-- ---------------------------------------------------------------------------
-- The looks
-- ---------------------------------------------------------------------------

-- | What a look and a recipe give CMake.
data Given = Given
  { givenInputs :: !(Set Text),
    givenFlags :: ![Text],
    -- | By their names in the recipe.
    givenDownloads :: !(Map Text Download)
  }
  deriving (Eq)

-- | What a look says, and what is made of its downloads.
data Look = Look
  { lookGiven :: !Given,
    lookFacts :: !Facts,
    lookAsks :: ![Ask],
    -- | The libraries of its link lines that are not found.
    lookLinks :: ![Ask],
    -- | The contents that CMake would download and the recipe does not have
    -- where CMake looks.
    lookAbsent :: !(Set Text),
    -- | Each content, and each file that a call downloads, by what the project
    -- calls it.
    lookContents :: ![(Text, Pin)],
    lookFiles :: ![(Text, Pin)],
    -- | What the project takes from outside its folder, each with the call.
    lookOutside :: ![Text]
  }

-- | A download, or why the recipe cannot have it.
type Pin = Either Text Download

-- | The looks at which a download is gone that the look before asked for, after
-- which the project is taken to choose another each time that CMake runs.  Any
-- other look brings the project further, and there is no limit to those: CMake
-- may stop at each package and each content that is missing.
mostGone :: Int
mostGone = 5

-- | The recipe from a look with what it is given, or from one with what that
-- look asks for besides.
settle :: (Monad m) => Folder m -> Looks m -> Project -> Given -> ExceptT Text m Recipe
settle folder looks project = go 0 Map.empty []
  where
    -- The looks so far at which a download is gone, the pins of earlier looks
    -- by the arguments of their calls, and the downloads that this look is the
    -- first to have.  With the pins a file is fetched once, and a branch that
    -- moves between two looks does not ask for a third.
    go !gone pins new given = do
      answer <- ExceptT (looksEvaluate looks (toList (lookExpression project given)))
      (names, facts) <- liftEither (readLook answer)
      (known, look) <- readDownloads folder looks project pins given names facts
      let next = nextGiven look
          counted = if any (isGone project look) new then gone + 1 else gone
      case news given next of
        [] | next == given -> liftEither (settled project look)
        others@(_ : _)
          | counted >= mostGone ->
              throwError ("the project downloads something else each time that CMake runs, this time " <> T.intercalate ", " others <> ", so no recipe can pin it; give each download a name and an address that stay the same")
        others -> go counted known others next

-- | The look at the project as the package set makes it.
lookExpression :: Project -> Given -> NonEmpty Text
lookExpression project given =
  letLines [attribute "look" "nova-pkgs + \"/init/cmake-look.nix\""] $
    toList
      ( callLines
          "if builtins.pathExists look then import look"
          [ attribute "version" (T.pack (show lookVersion)),
            Attribute [] Nothing "recipe" (derivation project "project" [attribute "name" (nixString "cmake-look")] given [])
          ]
      )
      <> ["else", "  { refusal = " <> nixString older <> "; }"]
  where
    older = "this commit of nova-pkgs is older than nova-nix init needs for a CMake project; name a newer one with --nova-pkgs, or leave the flag out for the newest"

readLook :: Json -> Either Text (LibraryNames, Facts)
readLook answer = case answer of
  JsonObject fields
    | Just (JsonString refusal) <- Map.lookup "refusal" fields -> Left refusal
    | Just names <- Map.lookup "names" fields,
      Just (JsonObject files) <- Map.lookup "files" fields,
      Just texts <- traverse text files ->
        (,) <$> readLibraryNames names <*> readFacts texts
  _ -> Left "the package set answers in a form this nova-nix does not read, so it is for another version of nova-nix"
  where
    text (JsonString contents) = Just contents
    text _ = Nothing

-- | A look with its downloads pinned, and every pin that is known then.
readDownloads :: (Monad m) => Folder m -> Looks m -> Project -> Map [Text] Pin -> Given -> LibraryNames -> Facts -> ExceptT Text m (Map [Text] Pin, Look)
readDownloads folder looks project pins given names facts = do
  (withContents, contents) <- mapAccumM pinOnce pins (map contentPin wanted)
  (known, files) <- mapAccumM pinOnce withContents [filePin url others | ("DOWNLOAD", url : others) <- callsOf "file" facts]
  outside <- lift (takenFromOutside folder project facts)
  pure
    ( known,
      Look
        { lookGiven = given,
          lookFacts = facts,
          lookAsks = asks,
          lookLinks = case factsOutcome facts of
            Configured build -> linksOf names build (builtTargets build)
            Stopped _ -> [],
          lookAbsent = Set.fromList absent,
          lookContents = contents,
          lookFiles = files,
          lookOutside = outside
        }
    )
  where
    asks = asksOf names facts
    declared = declarations facts
    absent = absentContents project given facts declared
    -- CMake takes the first declaration of a content, which may be one in
    -- another content.  Only a look that has the other one has that, so each
    -- look reads the declarations of all that it has.
    held = [content | Content content _ <- Map.elems (givenDownloads given), Map.member content declared]
    wanted = nubOrd (filter (`Set.notMember` sought) absent <> held)
    -- CMake looks for these as packages first, and the next look is the first
    -- to have the package.
    sought = Set.fromList [asciiLower (askLibrary ask) | ask@Ask {askProvider = Just (Package package)} <- asks, Set.notMember package (givenInputs given)]
    sources = Sources {sourcesFolder = folder, sourcesBuildFolder = projectBuildFolder project, sourcesServers = looksServers looks}
    contentPin content = case Map.lookup content declared of
      Just options | T.all isContentName content -> (content, content : options, pinContent sources content options)
      _ -> (content, [content], pure (Left "it has no declaration to read"))
    isContentName c = isAsciiLower c || isDigit c || c `elem` ['.', '_', '+', '-']
    filePin url others = (url, "DOWNLOAD" : url : others, pinFile sources url (headOr "" others) (drop 1 others))
    pinOnce known (label, call, pin) = case Map.lookup call known of
      Just earlier -> pure (known, (label, earlier))
      Nothing -> do
        result <- pin
        pure (Map.insert call result known, (label, result))

-- | What the project's own calls take from outside its folder, each with the
-- call.  A path in a call starts from the folder of the call's file, or from
-- the project's where the project gives it in full, so it is the one of the two
-- that is there.
takenFromOutside :: (Monad m) => Folder m -> Project -> Facts -> m [Text]
takenFromOutside folder project facts = concat <$> sequence [outside call path | call <- factsCalls facts, isOwn project call, path <- sourcesIn call, ".." `elem` T.split (== '/') path]
  where
    outside call path = do
      there <- filterM (fmap isJust . folderKind folder . T.unpack) [T.dropWhileEnd (/= '/') (callFile call) <> path, path]
      pure [because path (callPlace call) | any leadsOut (take 1 there)]
    sourcesIn call
      | callCommand call `elem` ["add_subdirectory", "configure_file", "include"] = take 1 (callArguments call)
      | callCommand call `elem` ["add_executable", "add_library", "include_directories", "link_directories", "target_include_directories", "target_link_directories", "target_sources"] = callArguments call
      | otherwise = []

-- | Whether a path that starts from a folder leads out of it.
leadsOut :: Text -> Bool
leadsOut = any (< 0) . scanl step (0 :: Int) . T.split (== '/')
  where
    step depth part
      | part == ".." = depth - 1
      | part `elem` ["", "."] = depth
      | otherwise = depth + 1

-- | The options of the first declaration of each content, by its name in lower
-- case.
declarations :: Facts -> Map Text [Text]
declarations facts = Map.fromListWith (\_ earlier -> earlier) [(asciiLower name, options) | (name, options) <- callsOf "fetchcontent_declare" facts]

-- | The contents that CMake would download and the recipe does not have where
-- CMake looks.  CMake names those that have no folder, and takes one to be
-- there whose folder the project has made, for a file or for nothing.
absentContents :: Project -> Given -> Facts -> Map Text [Text] -> [Text]
absentContents project given facts declared =
  map asciiLower (factsFetched facts)
    <> [ content
       | (name, "SOURCE_DIR" : folder : _) <- callsOf "fetchcontent_setpopulated" facts,
         let content = asciiLower name,
         maybe True isDownload (Map.lookup content declared),
         not (isPinned content folder),
         Set.notMember ("fetchcontent_source_dir_" <> content, folder) folders
       ]
  where
    -- A declaration that only says where a content is downloads nothing.
    isDownload options = any (`Map.member` optionsGiven (optionsOf options)) (["URL", "DOWNLOAD_COMMAND"] <> repositoryOptions)
    isPinned content folder =
      Map.member (contentName content) (givenDownloads given)
        && pieces (== '/') folder == [projectBuildFolder project, fetchContentFolder, contentName content]
    -- The folders that the project gives for contents, which CMake then does
    -- not download.
    folders = Set.fromList [(asciiLower variable, folder) | (variable, folder : _) <- callsOf "set" facts]

repositoryOptions :: [Text]
repositoryOptions = ["GIT_REPOSITORY", "HG_REPOSITORY", "SVN_REPOSITORY", "CVS_REPOSITORY"]

-- | What the next look is given.
nextGiven :: Look -> Given
nextGiven look =
  Given
    { givenInputs = Set.union (givenInputs given) (Set.fromList [package | Ask {askProvider = Just (Package package)} <- lookAsks look <> links]),
      givenFlags = givenFlags given <> (if any isPolicyFlag (givenFlags given) then [] else flags),
      givenDownloads = Map.union (askedDownloads look) (givenDownloads given)
    }
  where
    given = lookGiven look
    -- A content that is not there is linked by its name alone.
    links = if Set.null (lookAbsent look) then lookLinks look else []
    -- CMake names the flag to a project that is written for a CMake too old.
    flags = case factsOutcome (lookFacts look) of
      Configured _ -> []
      Stopped message -> take 1 (filter isPolicyFlag (T.words message))
    isPolicyFlag word = case T.stripPrefix "-DCMAKE_POLICY_VERSION_MINIMUM=" word of
      Just version -> not (T.null version) && T.all (\c -> isDigit c || c == '.') version
      Nothing -> False

-- | The downloads that the project's calls ask for, by their names in the recipe.
askedDownloads :: Look -> Map Text Download
askedDownloads look = Map.fromListWith (\_ earlier -> earlier) [(downloadName download, download) | (_, Right download) <- lookContents look <> lookFiles look]

-- | Whether the project does not ask for a download of this name that the look
-- has, or asks for another.  A call that it makes only where there is no file
-- is not there, and the condition that has the file's path is.
isGone :: Project -> Look -> Text -> Bool
isGone project look = \name -> case Map.lookup name asked of
  Just download -> Map.lookup name (givenDownloads (lookGiven look)) /= Just download
  Nothing -> Set.notMember (projectBuildFolder project <> "/" <> name) named
  where
    asked = askedDownloads look
    named = Set.fromList (concatMap callArguments (factsCalls (lookFacts look)))

-- | The downloads that the next look has and this one has not, or has
-- otherwise.
news :: Given -> Given -> [Text]
news given next = [name | (name, download) <- Map.toList (givenDownloads next), Map.lookup name (givenDownloads given) /= Just download]

-- ---------------------------------------------------------------------------
-- The answer
-- ---------------------------------------------------------------------------

-- | The recipe from a look that asks for no more, or why there is none.
settled :: Project -> Look -> Either Text Recipe
settled project look = case factsOutcome (lookFacts look) of
  Stopped message -> refused (reasons project look) ["the project does not build:\n\n" <> message]
  Configured build
    | why@(_ : _) <- reasons project look -> refused why []
    | contentsInstalling contents == InstallsNothing && null (contentsCopied contents) -> refused [emptied] []
    | otherwise ->
        Right
          Recipe
            { recipeFound = T.unwords ("a CMake project," : name : [version | not (T.null version)]),
              recipeNotes = notes project look contents,
              recipeHasProgram = contentsHasProgram contents,
              recipeExpression = toList (derivation project "./." title (lookGiven look) {givenDownloads = pinned look} (phases contents))
            }
    where
      contents = packageContents build
      emptied =
        "the project builds no program and no DLL and installs no file, so its package would be empty"
          <> case contentsUninstalled contents of
            [] -> ""
            libraries -> "; a rule of the project's own, install(TARGETS " <> T.unwords libraries <> "), puts its libraries there"
  where
    refused why end = Left (T.intercalate "\n" (why <> projectPresets project <> end))
    cached variable = Map.findWithDefault "" variable (factsCache (lookFacts look))
    -- CMake calls a project that does not name itself Project.
    name = headOr "project" (filter (not . T.null) (map (storeName "") (filter (/= "Project") [cached "CMAKE_PROJECT_NAME"] <> [projectName project])))
    version = storeName "" (cached "CMAKE_PROJECT_VERSION")
    title
      | T.null version = [attribute "name" (nixString name)]
      | otherwise = [attribute "pname" (nixString name), attribute "version" (nixString version)]

-- | Why a project has no recipe, besides that CMake stops.
reasons :: Project -> Look -> [Text]
reasons project look =
  enumerated "nova-pkgs does not have what the project needs" missing
    <> emptied
    <> outside
    <> enumerated "the project downloads these when it is configured or built, which nova-nix init does not pin" unpinned
  where
    unpinned = notPinned project look
    placed what = because what . askPlace
    missing = case factsOutcome (lookFacts look) of
      -- A library that is linked by name alone may be one of a download.
      Configured _ -> [placed (askLibrary ask) ask | null unpinned, ask <- lacking (lookLinks look)]
      Stopped message ->
        [placed (askLibrary ask) ask | ask <- lacking (filter (\ask -> any (mentions message) [askLibrary ask, askVariable ask]) (lookAsks look))]
          <> [placed (parts <> " of " <> askLibrary ask) ask | (ask, parts) <- missingParts message (lookAsks look)]
    emptied = case factsOutcome (lookFacts look) of
      Stopped message | any (mentions message . T.takeWhileEnd (/= '/')) (projectEmptySubmodules project) -> submodules project
      _ -> []
    outside = case factsOutcome (lookFacts look) of
      Stopped _ -> outsiders look
      Configured _ -> []

-- | What to do about the project's git submodules that are not there.
submodules :: Project -> [Text]
submodules project = map (<> "; git submodule update --init --recursive fills them in a clone of the project") (enumerated "the folders of these git submodules are empty" (projectEmptySubmodules project))

-- | What to do about what the project takes from outside its folder.
outsiders :: Look -> [Text]
outsiders look = map (<> "; move them into it, or run nova-nix init on a folder that holds them too and has a CMakeLists.txt") (enumerated "these are outside this folder, and the build sees only this folder" (lookOutside look))

-- | What the project downloads and the recipe cannot have, each with why.
notPinned :: Project -> Look -> [Text]
notPinned project look =
  [ because content reason
  | (content, pin) <- lookContents look,
    Just reason <- [either Just (const (if Set.member content (lookAbsent look) then Just elsewhere else Nothing)) pin]
  ]
    <> [because name "ExternalProject_Add downloads it during the build" | (name, options) <- callsOf "externalproject_add" facts, isRemote options, isFetched name]
    <> [because name "FetchContent_Populate with a source downloads it each time" | (name, options) <- callsOf "fetchcontent_populate" facts, isRemote options]
    <> case factsOutcome facts of
      Stopped _ -> loose look
      Configured _ -> []
  where
    facts = lookFacts look
    elsewhere = "the project does not look for it in " <> projectBuildFolder project <> "/" <> fetchContentFolder
    -- The URL of an archive may be a file of the project.
    isRemote = any (\word -> word `elem` repositoryOptions || hasScheme word)
    hasScheme word = case T.breakOn "://" word of
      (scheme, rest) -> not (T.null scheme || T.null rest) && T.all (\c -> isAsciiLower c || isAsciiUpper c) scheme
    -- A step of ExternalProject_Add writes a file of this name.
    isFetched name = case factsOutcome facts of
      Stopped _ -> True
      Configured build -> any ((== name <> "-download") . T.takeWhileEnd (/= '/')) (buildFiles build)

because :: Text -> Text -> Text
because what reason = what <> " (" <> reason <> ")"

-- | The files that a call downloads each time, or that the recipe cannot have,
-- each with why.
loose :: Look -> [Text]
loose look = [because url reason | (url, pin) <- lookFiles look, Just reason <- [either Just repeated pin]]
  where
    repeated download
      | isRepeated look download = Just "it gives no hash, so CMake downloads it each time"
      | otherwise = Nothing

-- | Whether CMake downloads a file again that the look has.  It leaves one
-- alone that has the hash of the call.  A call that gives none is one that the
-- project makes only where there is no file, or it downloads the file again.
isRepeated :: Look -> Download -> Bool
isRepeated look download = downloadChecked download == Unchecked && Map.member (downloadName download) (givenDownloads (lookGiven look))

-- | The downloads that the recipe has.
pinned :: Look -> Map Text Download
pinned look = Map.withoutKeys (givenDownloads (lookGiven look)) (Set.fromList [downloadName file | (_, Right file) <- lookFiles look, isRepeated look file])

-- ---------------------------------------------------------------------------
-- The notes
-- ---------------------------------------------------------------------------

-- | What a person is to know of the recipe.
notes :: Project -> Look -> Contents -> [Text]
notes project look contents =
  concat
    [ outsiders look,
      enumerated "CMake does not find these, and configures the project without them" ([askLibrary ask | ask <- lookAsks look, askFound ask == NotFound, not (isFetching ask)] <> unfoundFiles facts),
      enumerated "the project builds these, which its install rules leave out" [file | (RootProject, file) <- contentsLeft contents],
      enumerated "the project builds these for a project inside it, and they are not in the package" [because file inner | (InnerProject inner, file) <- contentsLeft contents],
      enumerated "the project builds more than one program or DLL of a name, and these are not in the package" (contentsTwins contents),
      enumerated "no install rule takes these libraries of the project, so the package has nothing to link with them" (filter (`Set.member` offered) (contentsUninstalled contents)),
      projectPresets project,
      ["the project has tests, which the recipe does not build; the line doCheck = true; builds and runs them, and init does not look at what they need besides" | hasTests project facts],
      case contentsInstalling contents of
        InstallsFiles -> []
        InstallStops message -> ["the project's install rules need more than init can try them with, so what they leave out is not known: " <> message]
        InstallsNothing -> ["no install rule of the project's own puts a file in the package, so it holds the programs and DLLs alone, and no file that they read when they run"],
      enumerated "the project downloads these when it is configured, which the recipe does not pin" (loose look),
      enumerated "the project takes the newest commit of these branches, and the recipe that of today" [because content branch | Content content (GitCommit Commit {commitBranch = Just branch}) <- Map.elems (givenDownloads (lookGiven look))],
      enumerated "the project gives no hash of these downloads, and the recipe has them as they are today" [downloadLabel download | download <- Map.elems (pinned look), downloadChecked download == Unchecked],
      submodules project
    ]
  where
    facts = lookFacts look
    -- A project that gives a library a name of its own namespace means it for
    -- other projects.
    offered = Set.fromList [target | (name, "ALIAS" : target : _) <- callsOf "add_library" facts, "::" `T.isInfixOf` name]

-- | Whether a call is in the project's own files, and not in those of its
-- downloads.
isOwn :: Project -> Call -> Bool
isOwn project call = not (any (`T.isPrefixOf` callFile call) [projectBuildFolder project <> "/", fetchContentModule])

-- | Whether the project's own files say that it has tests.
hasTests :: Project -> Facts -> Bool
hasTests project = any isTest . filter (isOwn project) . factsCalls
  where
    isTest call = case callCommand call of
      "enable_testing" -> True
      "add_test" -> True
      "include" -> listToMaybe (callArguments call) == Just "CTest"
      "if" -> "BUILD_TESTING" `elem` callArguments call
      _ -> False

-- ---------------------------------------------------------------------------
-- The recipe
-- ---------------------------------------------------------------------------

-- | The lines of a derivation of the project, whose folder is this expression,
-- with these attributes before and after what CMake is given.
derivation :: Project -> Text -> [Attribute] -> Given -> [Attribute] -> NonEmpty Text
derivation project folder title given after = case downloadBindings downloads of
  [] -> call
  bindings -> letLines bindings (toList call)
  where
    downloads = Map.elems (givenDownloads given)
    flags = ["-DFETCHCONTENT_FULLY_DISCONNECTED=ON" | not (null downloads)] <> givenFlags given
    (tools, libraries) = Set.partition (== "pkg-config") (givenInputs given)
    call =
      callLines "pkgs.stdenv.mkDerivation" $
        title
          <> [Attribute [] Nothing "src" source, listed "nativeBuildInputs" (map package (["cmake", "ninja"] <> Set.toList tools))]
          <> [listed "buildInputs" (map package (Set.toList libraries)) | not (null libraries)]
          <> [listed "cmakeFlags" (map nixString flags) | not (null flags)]
          <> [attribute "cmakeBuildDir" (nixString buildFolder) | buildFolder /= defaultBuildFolder]
          <> downloadCopies buildFolder downloads
          <> after
    buildFolder = projectBuildFolder project
    package = ("pkgs." <>)
    listed name items = attribute name (T.unwords (["["] <> items <> ["]"]))
    source =
      callLines
        "builtins.path"
        [ attribute "name" (nixString "source"),
          attribute "path" folder,
          Attribute
            [ "Without git's files, a bundle, a recipe beside a CMakeLists.txt, as this",
              "one is, the link to an earlier result and any build folder, which is one",
              "that holds a CMakeCache.txt."
            ]
            Nothing
            "filter"
            ( ""
                :| [ "  path: type:",
                     "  !(builtins.elem (baseNameOf path) [ \".git\" \"CMakeCache.txt\" " <> nixString (T.pack defaultFolder) <> " ])",
                     "  && !(baseNameOf path == \"default.nix\" && builtins.pathExists (dirOf path + \"/CMakeLists.txt\"))",
                     "  && !(type == \"symlink\" && baseNameOf path == \"result\")",
                     "  && !(builtins.pathExists (path + \"/CMakeCache.txt\"))"
                   ]
            )
        ]

-- | The phase that copies what no install rule takes.
phases :: Contents -> [Attribute]
phases contents
  | null (contentsCopied contents) = []
  | contentsInstalling contents == InstallsNothing = [phase "installPhase" (["runHook preInstall"] <> copies <> ["runHook postInstall"])]
  | otherwise = [phase "postInstall" copies]
  where
    phase name = Attribute [] Nothing name . textLines
    copies = "mkdir -p \"$out/bin\"" : ["cp " <> shellWord file <> " \"$out/bin\"" | file <- contentsCopied contents]
