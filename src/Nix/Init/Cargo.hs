-- | Cargo: a Rust project, whose @default.nix@ calls the package set's
-- @rustPlatform.buildRustPackage@.  The recipe reads @Cargo.lock@ at each
-- build and gives the build the project's folder and nothing above it, so
-- what is refused here is what that build would fail on.  Its files do not say
-- which libraries a build script looks for, so where one may, the package set
-- looks at the project.
module Nix.Init.Cargo
  ( cargoDetector,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (filterM, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.ByteString (ByteString)
import Data.Char (isAsciiUpper, isHexDigit)
import Data.Foldable (for_, traverse_)
import Data.List (find, isPrefixOf, isSuffixOf, sort)
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Bundle (defaultFolder)
import Nix.Init.Cargo.Look (Crate (..), Inputs (..), featureLinkers, finders, linkers, neededInputs, noInputs, unasked)
import Nix.Init.Recipe (Above (..), Attribute (..), Detector (..), Draft (..), Folder (..), Recipe (..), RecipeSource (..), attribute, callLines, nixString, packageList, storeName)
import Nix.Toml (TOMLValue (..), parseTOML)

-- | The detector of a Cargo project.
cargoDetector :: Detector
cargoDetector =
  Detector
    { detectorProject = "Rust",
      detectorMarker = manifestFile,
      detectorRecipe = FromFiles (runExceptT . cargoDraft)
    }

manifestFile, lockFile, sourceDirectory, programsDirectory, mainSource, librarySource :: FilePath
manifestFile = "Cargo.toml"
lockFile = "Cargo.lock"
sourceDirectory = "src"
programsDirectory = "bin"
mainSource = "main.rs"
librarySource = "lib.rs"

-- | The version Cargo gives a package that states none.
absentVersion :: Text
absentVersion = "0.0.0"

-- | The source Cargo records for a crate from crates.io.
cratesIoSource :: Text
cratesIoSource = "registry+https://github.com/rust-lang/crates.io-index"

-- | Whether a crate's source is a git repository as Cargo records one: its
-- URL, the branch, tag or revision Cargo.toml names, if any, and the commit
-- the crate was taken from.
fromGit :: Text -> Bool
fromGit source = case T.breakOn "#" <$> T.stripPrefix "git+" source of
  Just (place, commit) ->
    let (repository, reference) = T.breakOn "?" place
     in not (T.null repository)
          && (T.null reference || any (`names` reference) ["?branch=", "?tag=", "?rev="])
          && T.length commit > 1
          && T.all isCommitDigit (T.drop 1 commit)
  Nothing -> False
  where
    names kind = maybe False (not . T.null) . T.stripPrefix kind
    isCommitDigit c = isHexDigit c && not (isAsciiUpper c)

-- | The tables of a manifest that name the crates a build of it takes, and
-- those that name the crates of its tests, in the spellings Cargo reads.
buildTables, testTables :: [Text]
buildTables = ["dependencies", "build-dependencies", "build_dependencies"]
testTables = ["dev-dependencies", "dev_dependencies"]

type Table = Map Text TOMLValue

-- | A directory in the project's folder, by the names that lead to it: none
-- for the folder itself.
type Directory = [Text]

type Reading m = ExceptT Text m

-- | The workspace a package's folder lies in, above it.
newtype Enclosing = Enclosing Text

cargoDraft :: (Monad m) => Folder m -> Reading m (Draft m)
cargoDraft folder = do
  manifest <- maybe (throwError (T.pack manifestFile <> " is missing")) (ExceptT . pure . tomlFile manifestFile) =<< lift (folderFile folder manifestFile)
  package <- tableAt "package" manifest
  workspace <- tableAt "workspace" manifest
  shared <- maybe (pure Nothing) (tableAt "package") workspace
  lockBytes <- lift (folderFile folder lockFile)
  enclosing <- case (package, workspace) of
    (Just declared, Nothing) -> lift (enclosingWorkspace folder declared)
    _ -> pure Nothing
  -- Cargo keeps a member's lock and shared settings in its workspace's
  -- folder, which a build of this folder does not see.
  for_ enclosing $ \found ->
    when (isNothing lockBytes || inherits manifest) $
      throwError (inWorkspace found)
  (name, version) <- ExceptT . pure $ case (package, workspace) of
    (Just declared, _) -> (,) <$> packageName declared <*> packageVersion declared shared
    (Nothing, Just _) -> (,) (folderName folder) <$> maybe (pure absentVersion) (versionOf "[workspace.package]") (shared >>= Map.lookup "version")
    (Nothing, Nothing) -> Left "Cargo.toml has neither a [package] nor a [workspace] table, so it names nothing to build"
  packages <- Map.filter (Map.member "package") <$> localPackages folder enclosing manifest workspace
  built <- lift (builtPackages folder manifest workspace packages)
  for_ built (checkPrograms folder name manifest workspace packages)
  bytes <- maybe (throwError "Cargo.lock is missing; run cargo generate-lockfile to write it, then run nova-nix init again") pure lockBytes
  locked <- ExceptT (pure (lockedPackages =<< tomlFile lockFile bytes))
  ExceptT (pure (traverse_ checkCrate locked))
  let pname = storeName "rust-project" name
      storeVersion = storeName absentVersion version
      build = buildRustPackage pname storeVersion
      recipe inputs notes =
        Recipe
          { recipeFound = "a Rust project, " <> pname <> " " <> storeVersion,
            recipeNotes = notes,
            recipeHasProgram = True,
            recipeExpression = toList (build InRecipe inputs)
          }
      look crates looks = runExceptT (uncurry recipe <$> neededInputs looks (detectorProject cargoDetector) crates (build InLook))
  pure $ case lookingCrates manifest workspace packages built locked of
    [] -> Draft (recipe noInputs []) Nothing
    crates -> Draft (recipe noInputs (unasked crates "the package set asks them on Windows only, for a project on a drive of the machine")) (Just (look crates))

-- | A file's TOML document.  Cargo reads past a byte order mark, as the
-- decoder does.
tomlFile :: FilePath -> ByteString -> Either Text Table
tomlFile file bytes = case TE.decodeUtf8' bytes of
  Left _ -> Left (T.pack file <> " is not valid UTF-8")
  Right text -> case parseTOML text of
    Right (TOMLTable table) -> Right table
    Right _ -> Left (T.pack file <> " is not a TOML table")
    Left err -> Left (T.pack file <> " cannot be read as TOML: " <> err)

tableAt :: (Monad m) => Text -> Table -> Reading m (Maybe Table)
tableAt key table = case Map.lookup key table of
  Nothing -> pure Nothing
  Just (TOMLTable found) -> pure (Just found)
  Just _ -> throwError (key <> " in Cargo.toml is not a table")

subtable :: Text -> Table -> Table
subtable key table = case Map.lookup key table of
  Just (TOMLTable found) -> found
  _ -> Map.empty

strings :: Text -> Table -> Maybe [Text]
strings key table = case Map.lookup key table of
  Just (TOMLArray values) -> Just [text | TOMLStr text <- values]
  _ -> Nothing

packageName :: Table -> Either Text Text
packageName package = case Map.lookup "name" package of
  Just (TOMLStr name) | not (T.null name) -> Right name
  Just _ -> Left "name in [package] of Cargo.toml is not a string that names the package"
  Nothing -> Left "[package] in Cargo.toml has no name; add one"

-- | A package's version: its own, the workspace's when it takes that, or
-- the one Cargo gives a package with none.
packageVersion :: Table -> Maybe Table -> Either Text Text
packageVersion package shared = case Map.lookup "version" package of
  Nothing -> Right absentVersion
  Just (TOMLTable inherited)
    | takesWorkspace inherited ->
        maybe
          (Left "Cargo.toml takes its version from [workspace.package], which gives none; add version there")
          (versionOf "[workspace.package]")
          (shared >>= Map.lookup "version")
  Just value -> versionOf "[package]" value

versionOf :: Text -> TOMLValue -> Either Text Text
versionOf table value = case value of
  TOMLStr version -> Right version
  _ -> Left ("version in " <> table <> " of Cargo.toml is not a string")

-- ---------------------------------------------------------------------------
-- Workspaces
-- ---------------------------------------------------------------------------

takesWorkspace :: Table -> Bool
takesWorkspace table = Map.lookup "workspace" table == Just (TOMLBool True)

-- | The crates a manifest names in these tables, each with what it says of it.
dependenciesIn :: [Text] -> Table -> [(Text, TOMLValue)]
dependenciesIn tables manifest =
  [ named
  | scope <- manifest : [target | TOMLTable target <- Map.elems (subtable "target" manifest)],
    key <- tables,
    named <- Map.toList (subtable key scope)
  ]

-- | Those of all its tables of which it says more than a version.
dependencies :: Table -> [(Text, Table)]
dependencies manifest = [(name, spec) | (name, TOMLTable spec) <- dependenciesIn (buildTables <> testTables) manifest]

-- | What a workspace says of the crates that its members take from it.
sharedDependencies :: Maybe Table -> Table
sharedDependencies = maybe Map.empty (subtable "dependencies")

-- | Whether a manifest takes anything from its workspace.
inherits :: Table -> Bool
inherits manifest =
  any takesWorkspace [value | TOMLTable value <- Map.elems (subtable "package" manifest)]
    || any (takesWorkspace . snd) (dependencies manifest)
    || takesWorkspace (subtable "lints" manifest)

-- | The workspace above a package's folder: the one the package names, or
-- the nearest one that does not exclude the folder, as Cargo looks for it.
enclosingWorkspace :: (Monad m) => Folder m -> Table -> m (Maybe Enclosing)
enclosingWorkspace folder package = do
  above <- folderAbove folder manifestFile
  pure $ case Map.lookup "workspace" package of
    Just (TOMLStr root) -> Just (Enclosing root)
    _ -> Enclosing . abovePath <$> find takesIn above
  where
    takesIn found = case tomlFile manifestFile (aboveContents found) of
      Right manifest
        | Just (TOMLTable workspace) <- Map.lookup "workspace" manifest ->
            not (excluded workspace (aboveBelow found))
      _ -> False

-- | Whether a workspace leaves a directory out.  One it lists as a member
-- by name is in, whatever it excludes.
excluded :: Table -> Directory -> Bool
excluded workspace directory =
  any leadsTo (listed "exclude") && not (any ((== Just directory) . resolve []) (listed "members"))
  where
    listed key = concat (strings key workspace)
    leadsTo path = maybe False (`isPrefixOf` directory) (resolve [] path)

inWorkspace :: Enclosing -> Text
inWorkspace (Enclosing root) =
  "this package belongs to the Cargo workspace in "
    <> root
    <> ", which holds its Cargo.lock and shared settings; run nova-nix init on that folder instead"

-- ---------------------------------------------------------------------------
-- The crates in the folder
-- ---------------------------------------------------------------------------

-- | A path a manifest names, from the directory of that manifest, or
-- nothing when it leaves the project's folder.  An absolute path does: the
-- build's copy of the folder lies elsewhere.
resolve :: Directory -> Text -> Maybe Directory
resolve from path
  | any (`T.isPrefixOf` path) ["/", "\\"] || T.take 1 (T.drop 1 path) == ":" = Nothing
  | otherwise = reverse <$> go (reverse from) (T.split (\c -> c == '/' || c == '\\') path)
  where
    go walked parts = case parts of
      [] -> Just walked
      part : rest
        | part == "" || part == "." -> go walked rest
        | part == ".." -> case walked of
            [] -> Nothing
            _ : outer -> go outer rest
        | otherwise -> go (part : walked) rest

relativePath :: Directory -> FilePath -> FilePath
relativePath directory name = concatMap (\part -> T.unpack part <> "/") directory <> name

-- | The directories a workspace's pattern names, or nothing when the
-- pattern is of a kind not expanded here.
expand :: (Monad m) => Folder m -> Directory -> m (Maybe [Directory])
expand folder glob
  | any unexpanded glob = pure Nothing
  | otherwise = Just <$> go [] glob
  where
    unexpanded part = "**" `T.isInfixOf` part || T.any (== '[') part
    -- The names walked are held deepest first.
    go walked parts = case parts of
      [] -> pure [reverse walked]
      part : rest
        | T.any (\c -> c == '*' || c == '?') part -> do
            entries <- folderEntries folder (relativePath (reverse walked) "")
            let matching = [name | name <- map T.pack (sort entries), matches part name]
            concat <$> traverse (\name -> go (name : walked) rest) matching
        | otherwise -> go (part : walked) rest

-- | Whether a name matches a glob of one part of a path, in which @*@
-- stands for any run of characters and @?@ for one.
matches :: Text -> Text -> Bool
matches glob name = case T.uncons glob of
  Nothing -> T.null name
  Just ('*', rest) -> any (matches rest) (T.tails name)
  Just (wanted, rest) -> case T.uncons name of
    Just (c, more) -> (wanted == '?' || wanted == c) && matches rest more
    Nothing -> False

-- | The packages of the project in its folder: the root's, the workspace's
-- members and every crate one of them depends on by path.  A crate outside
-- the folder is refused, since the build does not see it.
localPackages :: (Monad m) => Folder m -> Maybe Enclosing -> Table -> Maybe Table -> Reading m (Map Directory Table)
localPackages folder enclosing manifest workspace = do
  members <- traverse member (concatMap (\key -> concat (workspace >>= strings key)) ["members", "default-members"])
  overrides <- traverse (dependency [] manifestFile) replacements
  walk Map.empty ([] : concat members <> concat overrides)
  where
    shared = sharedDependencies workspace
    replacements =
      [(name, spec) | TOMLTable source <- Map.elems (subtable "patch" manifest), (name, TOMLTable spec) <- Map.toList source]
        <> [(name, spec) | (name, TOMLTable spec) <- Map.toList (subtable "replace" manifest)]
    member path = case resolve [] path of
      Nothing -> outside manifestFile ("the workspace member " <> path)
      Just glob -> do
        directories <- lift (expand folder glob)
        pure [directory | directory <- concat directories, maybe True (\table -> not (excluded table directory)) workspace]
    dependency from file (name, spec)
      | takesWorkspace spec = case Map.lookup name shared of
          Just (TOMLTable inherited) -> byPath [] manifestFile name inherited
          _ -> pure []
      | otherwise = byPath from file name spec
    byPath from file name spec = case Map.lookup "path" spec of
      Just (TOMLStr path) -> case resolve from path of
        Nothing -> outside file ("the crate " <> name <> " at " <> path)
        Just directory -> pure [directory]
      _ -> pure []
    outside :: (Monad n) => FilePath -> Text -> Reading n a
    outside file what =
      throwError $
        maybe
          (T.pack file <> " names " <> what <> ", which is outside this folder, and the build sees only this folder; move the crate into it, or depend on a release of it on crates.io")
          inWorkspace
          enclosing
    walk found queue = case queue of
      [] -> pure found
      directory : rest
        | Map.member directory found -> walk found rest
        | otherwise -> do
            let file = relativePath directory manifestFile
            contents <- lift (folderFile folder file)
            case contents of
              Nothing -> walk found rest
              Just bytes -> do
                table <- ExceptT (pure (tomlFile file bytes))
                named <- traverse (dependency directory file) (dependencies table)
                walk (Map.insert directory table found) (concat named <> rest)

-- ---------------------------------------------------------------------------
-- Programs
-- ---------------------------------------------------------------------------

-- | The packages that @cargo build@ builds, as the builder runs it: those of a
-- workspace's @default-members@, else the root's package, else every member.
-- They are not known where a pattern is of a kind not expanded here.
builtPackages :: (Monad m) => Folder m -> Table -> Maybe Table -> Map Directory Table -> m (Maybe [Directory])
builtPackages folder manifest workspace packages = case workspace >>= strings "default-members" of
  Just globs -> directoriesOf globs
  Nothing
    | Map.member "package" manifest -> pure (Just [[]])
    | otherwise -> fmap (const (Map.keys packages)) <$> directoriesOf (concat (workspace >>= strings "members"))
  where
    directoriesOf globs = fmap concat . sequence <$> traverse (maybe (pure Nothing) (expand folder) . resolve []) globs

-- | Refuse a project of which @cargo build@ makes no program, by the packages
-- that it builds.
checkPrograms :: (Monad m) => Folder m -> Text -> Table -> Maybe Table -> Map Directory Table -> [Directory] -> Reading m ()
checkPrograms folder name manifest workspace packages built = do
  programs <- lift (filterM (holdsProgram folder packages) built)
  when (null programs) $ do
    elsewhere <- lift (filterM (holdsProgram folder packages) (Map.keys packages))
    library <- lift (holdsLibrary folder manifest)
    throwError (refusal elsewhere library)
  where
    refusal elsewhere library = case elsewhere of
      member : _
        | path <- T.intercalate "/" member,
          not (null member) ->
            "cargo build in this folder makes no program: it builds "
              <> (if isJust (workspace >>= strings "default-members") then "the default-members of the workspace" else name <> " alone")
              <> "; to build the program of "
              <> path
              <> ", set default-members = ["
              <> nixString path
              <> "] under [workspace] in Cargo.toml"
      _
        | Map.size packages > 1 || not (Map.member "package" manifest) ->
            "no package of this workspace has a program to install, and the Rust builder installs programs; add src/main.rs or a [[bin]] target to one"
        | library -> name <> " is a library, with no program to install, and the Rust builder installs programs; add src/main.rs or a [[bin]] target"
        | otherwise -> name <> " has no target that makes a program; add src/main.rs or a [[bin]] target"

-- | Whether the package of a directory has a program: a @[[bin]]@ target,
-- or a source Cargo takes for one unless @autobins@ is off.
holdsProgram :: (Monad m) => Folder m -> Map Directory Table -> Directory -> m Bool
holdsProgram folder packages directory = case Map.lookup directory packages of
  Nothing -> pure False
  Just manifest
    | Just (TOMLArray (_ : _)) <- Map.lookup "bin" manifest -> pure True
    | Map.lookup "autobins" (subtable "package" manifest) == Just (TOMLBool False) -> pure False
    | otherwise -> do
        sources <- folderEntries folder (relativePath directory sourceDirectory)
        if mainSource `elem` sources
          then pure True
          else do
            programs <- folderEntries folder (relativePath directory sourceDirectory <> "/" <> programsDirectory)
            if any (".rs" `isSuffixOf`) programs
              then pure True
              else not . null <$> filterM holdsMain programs
  where
    holdsMain program = elem mainSource <$> folderEntries folder (relativePath directory sourceDirectory <> "/" <> programsDirectory <> "/" <> program)

holdsLibrary :: (Monad m) => Folder m -> Table -> m Bool
holdsLibrary folder manifest
  | Map.member "lib" manifest = pure True
  | otherwise = elem librarySource <$> folderEntries folder sourceDirectory

-- ---------------------------------------------------------------------------
-- The crates of a build
-- ---------------------------------------------------------------------------

-- | What a build of a package may take, by its manifest.
data Manifest = Manifest
  { manifestFeatures :: !Table,
    manifestDependencies :: ![Dependency]
  }

-- | A crate that a package depends on.
data Dependency = Dependency
  { -- | What the manifest calls it.
    dependencyKey :: !Text,
    dependencyCrate :: !Text,
    -- | Whether only a feature has the build take it.
    dependencyOptional :: !Bool,
    -- | The features that it is taken with.
    dependencyFeatures :: ![Text],
    -- | Its directory, where it is a package of the project.
    dependencyDirectory :: !(Maybe Directory)
  }

-- | A part of the project that a build may take, by the directory of its package.
data Part
  = PackageOf !Directory
  | FeatureOf !Directory !Text
  | -- | What the package calls so.
    DependencyOf !Directory !Text
  | -- | A feature that is asked of a crate from outside the project.  Which of the
    -- crates below that one it reaches is not known, so it has its name alone.
    FeatureOutside !Text
  deriving (Eq, Ord)

-- | The feature that a package is built with unless its user turns it off.
defaultFeature :: Text
defaultFeature = "default"

-- | What a feature has before the name of a dependency that it turns on.
dependencyPrefix :: Text
dependencyPrefix = "dep:"

-- | The manifest of the package in a directory, with what its workspace says of
-- the crates that it takes from it, as far as these of its tables say.
readManifest :: [Text] -> Table -> Directory -> Table -> Manifest
readManifest tables shared directory manifest = Manifest (subtable "features" manifest) (map dependency (dependenciesIn tables manifest))
  where
    dependency (key, value) =
      Dependency
        { dependencyKey = key,
          dependencyCrate = case Map.lookup "package" said of
            Just (TOMLStr name) -> name
            _ -> key,
          dependencyOptional = Map.lookup "optional" own == Just (TOMLBool True),
          -- A member can turn the default features on, and not off.
          dependencyFeatures = [defaultFeature | saysOfDefaults said /= Just (TOMLBool False) || saysOfDefaults own == Just (TOMLBool True)] <> concatMap (concat . strings "features") [own, said],
          dependencyDirectory = case Map.lookup "path" said of
            Just (TOMLStr path) -> resolve from path
            _ -> Nothing
        }
      where
        own = specification value
        (from, said)
          | takesWorkspace own = ([], maybe Map.empty specification (Map.lookup key shared))
          | otherwise = (directory, own)
    saysOfDefaults = Map.lookup "default-features"
    specification value = case value of
      TOMLTable table -> table
      _ -> Map.empty

-- | The parts that a build takes with a part.
partsOf :: Map Directory Manifest -> Part -> [Part]
partsOf manifests part = case part of
  PackageOf at -> [DependencyOf at (dependencyKey one) | one <- dependenciesOf at, not (dependencyOptional one)]
  -- An optional dependency is a feature too, of its own name.
  FeatureOf at name -> concatMap (turnedOn at) (fromMaybe [dependencyPrefix <> name] (strings name . manifestFeatures =<< Map.lookup at manifests))
  DependencyOf at key -> concat [map PackageOf (maybeToList (dependencyDirectory one)) <> featuresOf one | one <- called at key]
  FeatureOutside _ -> []
  where
    dependenciesOf at = maybe [] manifestDependencies (Map.lookup at manifests)
    called at key = [one | one <- dependenciesOf at, dependencyKey one == key]
    turnedOn at value = case T.breakOn "/" value of
      (name, "") -> [maybe (FeatureOf at name) (DependencyOf at) (T.stripPrefix dependencyPrefix name)]
      -- With a question mark, only where something else takes the dependency.
      (name, feature) -> case T.stripSuffix "?" name of
        Just key -> behind at key feature
        Nothing -> DependencyOf at name : FeatureOf at name : behind at name feature
    behind at key feature = [featureOf one (T.drop 1 feature) | one <- called at key]

-- | The features that a crate is taken with.
featuresOf :: Dependency -> [Part]
featuresOf one = map (featureOf one) (dependencyFeatures one)

-- | A feature of a crate that a package depends on.
featureOf :: Dependency -> Text -> Part
featureOf = maybe FeatureOutside FeatureOf . dependencyDirectory

-- | The tables of a package, besides those of its build, whose features cargo
-- build turns on too: those of its tests with the first version of cargo's
-- resolver.  A project has that one where it says so, and where it names no
-- version and has no package of the 2021 edition or a newer one at its root.
unitedTables :: Table -> Maybe Table -> [Text]
unitedTables root workspace
  | maybe (edition `elem` olderEditions) (== TOMLStr "1") resolver = testTables
  | otherwise = []
  where
    resolver = Map.lookup "resolver" (fromMaybe Map.empty workspace) <|> Map.lookup "resolver" (subtable "package" root)
    edition = case Map.lookup "edition" (subtable "package" root) of
      Just (TOMLTable _) -> Map.lookup "edition" (maybe Map.empty (subtable "package") workspace)
      stated -> stated
    olderEditions = [Nothing, Just (TOMLStr "2015"), Just (TOMLStr "2018")]

-- | What these lead to, themselves included, by what each leads to.
reached :: (Ord a) => (a -> [a]) -> [a] -> Set a
reached next = go Set.empty
  where
    go !found queue = case queue of
      [] -> found
      one : rest
        | Set.member one found -> go found rest
        | otherwise -> go (Set.insert one found) (next one <> rest)

-- | The crates whose build scripts may look for a library or a program, of a
-- build of the packages in these directories, or of the whole lock where they
-- are not known.  The lock has each crate that any feature of the project takes,
-- so what its packages take is by their manifests.  Below them each crate of the
-- lock counts, as no manifest is there to say less: one too many costs a look,
-- and changes no recipe.
lookingCrates :: Table -> Maybe Table -> Map Directory Table -> Maybe [Directory] -> [Table] -> [Crate]
lookingCrates root workspace packages built locked = filter isLooking (Set.toList (maybe (Set.fromList (map fst crates)) (reached needsOf . rootsOf) built))
  where
    shared = sharedDependencies workspace
    manifests = Map.mapWithKey (readManifest buildTables shared) packages
    parts = reached (partsOf manifests) (concatMap partsBuilt (concat built))
    partsBuilt at = [PackageOf at, FeatureOf at defaultFeature] <> concatMap featuresOf (maybe [] (manifestDependencies . readManifest (unitedTables root workspace) shared at) (Map.lookup at packages))
    -- A package that stands in for a release has the features that are asked of
    -- the release too, so all that it may take counts.
    standIns = Set.fromList [name | TOMLTable source <- Map.elems (subtable "patch" root), name <- Map.keys source]
    namesAt at = [name | Just package <- [Map.lookup at packages], Just (TOMLStr name) <- [Map.lookup "name" (subtable "package" package)]]
    -- The crates that each package of the project takes, by their names.
    taken =
      Map.fromListWith
        Set.union
        [ (name, Set.fromList [dependencyCrate one | one <- manifestDependencies manifest, Set.member (DependencyOf at (dependencyKey one)) parts])
        | (at, manifest) <- Map.toList manifests,
          Set.member (PackageOf at) parts,
          name <- namesAt at,
          Set.notMember name standIns
        ]
    crates = [(Crate name version, package) | package <- locked, Just (TOMLStr name) <- [Map.lookup "name" package], Just (TOMLStr version) <- [Map.lookup "version" package]]
    isOwn = Map.notMember "source"
    rootsOf directories =
      let names = Set.fromList (concatMap namesAt directories)
       in [crate | (crate, package) <- crates, isOwn package, Set.member (crateName crate) names]
    versions = Map.fromListWith (<>) [(crateName crate, [crate]) | (crate, _) <- crates]
    needs = Map.fromListWith (<>) [(crate, concatMap (filter (isTaken crate package) . named . T.words) (concat (strings "dependencies" package))) | (crate, package) <- crates]
    needsOf crate = Map.findWithDefault [] crate needs
    isTaken crate package needed = case Map.lookup (crateName crate) taken of
      Just names | isOwn package -> Set.member (crateName needed) names
      _ -> True
    -- The version is behind the name where the lock has more than one.
    named wanted = case wanted of
      name : version : _ -> [Crate name version]
      [name] -> Map.findWithDefault [] name versions
      [] -> []
    isLooking crate =
      Set.notMember (crateName crate) finders
        && (Set.member (crateName crate) linkers || maybe False isAsked (Map.lookup (crateName crate) featureLinkers) || any ((`Set.member` finders) . crateName) (needsOf crate))
    isAsked feature = isNothing built || Set.member (FeatureOutside feature) parts

-- ---------------------------------------------------------------------------
-- The lock and the recipe
-- ---------------------------------------------------------------------------

-- | The packages that a lock has, each as its table.
lockedPackages :: Table -> Either Text [Table]
lockedPackages lock = case Map.lookup "package" lock of
  Nothing -> Right []
  Just (TOMLArray packages) -> traverse table packages
  Just _ -> Left malformedLock
  where
    table value = case value of
      TOMLTable package -> Right package
      _ -> Left malformedLock

malformedLock :: Text
malformedLock = "Cargo.lock is not one cargo wrote; write it again with cargo generate-lockfile"

-- | Refuse a crate the build refuses: the package set's importCargoLock
-- takes a package with no source as one of the project's own, and otherwise
-- takes only one from a git repository, by its commit, or from crates.io, by
-- its checksum.  The two sets of rules are to stay the same.
checkCrate :: Table -> Either Text ()
checkCrate package = maybe (Right ()) checkSource (Map.lookup "source" package)
  where
    checkSource source = case (Map.lookup "name" package, Map.lookup "version" package, source) of
      (Just (TOMLStr name), Just (TOMLStr version), TOMLStr from)
        | fromGit from -> Right ()
        | from /= cratesIoSource ->
            Left
              ( "the crate "
                  <> name
                  <> " "
                  <> version
                  <> " comes from "
                  <> from
                  <> ", and only crates from crates.io, or from a git repository by its branch, tag or commit, can be built; depend on a release of it on crates.io, or keep its source in the project and depend on it by path"
              )
        | not (Map.member "checksum" package) ->
            Left ("Cargo.lock records no checksum for the crate " <> name <> " " <> version <> "; run cargo update --workspace, which adds it and keeps the locked versions, then run nova-nix init again")
        | otherwise -> Right ()
      _ -> Left malformedLock

-- | Where an expression has the project's folder: a recipe lies in it, and a look
-- has it by the name @project@.
data Place = InRecipe | InLook

-- | The package set's builder on the project's folder, without what a
-- build of cargo's own or of nova-nix's leaves at its root, and without the
-- recipe there, an edit of which is no change of the project.  The root is
-- known by its Cargo.lock: the filter is given paths with every link
-- resolved, which a path written in the recipe is not.
buildRustPackage :: Text -> Text -> Place -> Inputs -> NonEmpty Text
buildRustPackage pname version place inputs =
  callLines "pkgs.rustPlatform.buildRustPackage" $
    [ attribute "pname" (nixString pname),
      attribute "version" (nixString version),
      Attribute [] Nothing "src" $
        callLines
          "builtins.path"
          [ attribute "name" (nixString (pname <> "-source")),
            attribute "path" folder,
            attribute "filter" ("path: type: !(baseNameOf path == \".git\" || builtins.elem (baseNameOf path) [ \"target\" \"result\" " <> nixString (T.pack defaultFolder) <> " \"default.nix\" ] && builtins.pathExists (dirOf path + \"/Cargo.lock\"))")
          ],
      attribute "cargoLock.lockFile" lock
    ]
      <> [packageList name (Set.toList packages) | (name, packages) <- [("nativeBuildInputs", inputTools inputs), ("buildInputs", inputLibraries inputs)], not (null packages)]
  where
    (folder, lock) = case place of
      InRecipe -> ("./.", "./Cargo.lock")
      InLook -> ("project", "project + \"/Cargo.lock\"")
