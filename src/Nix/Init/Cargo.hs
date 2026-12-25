-- | Cargo: a Rust project, whose @default.nix@ calls the package set's
-- @rustPlatform.buildRustPackage@.  The recipe reads @Cargo.lock@ at each
-- build and gives the build the project's folder and nothing above it, so
-- what is refused here is what that build would fail on.
module Nix.Init.Cargo
  ( cargoDetector,
  )
where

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
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Bundle (defaultFolder)
import Nix.Init.Recipe (Above (..), Attribute (..), Detector (..), Folder (..), Recipe (..), RecipeSource (..), attribute, callLines, nixString, storeName)
import Nix.Toml (TOMLValue (..), parseTOML)

-- | The detector of a Cargo project.
cargoDetector :: Detector
cargoDetector =
  Detector
    { detectorProject = "Rust",
      detectorMarker = manifestFile,
      detectorRecipe = FromFiles (runExceptT . cargoRecipe)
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

-- | The tables of a manifest that name the crates it depends on, in the
-- spellings Cargo reads.
dependencyTables :: [Text]
dependencyTables = ["dependencies", "dev-dependencies", "build-dependencies", "dev_dependencies", "build_dependencies"]

type Table = Map Text TOMLValue

-- | A directory in the project's folder, by the names that lead to it: none
-- for the folder itself.
type Directory = [Text]

type Reading m = ExceptT Text m

-- | The workspace a package's folder lies in, above it.
newtype Enclosing = Enclosing Text

cargoRecipe :: (Monad m) => Folder m -> Reading m Recipe
cargoRecipe folder = do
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
  checkPrograms folder name manifest workspace =<< localPackages folder enclosing manifest workspace
  bytes <- maybe (throwError "Cargo.lock is missing; run cargo generate-lockfile to write it, then run nova-nix init again") pure lockBytes
  ExceptT (pure (checkLock =<< tomlFile lockFile bytes))
  let pname = storeName "rust-project" name
      storeVersion = storeName absentVersion version
  pure
    Recipe
      { recipeFound = "a Rust project, " <> pname <> " " <> storeVersion,
        recipeNotes = [],
        recipeHasProgram = True,
        recipeExpression = toList (buildRustPackage pname storeVersion)
      }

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

-- | The crates a manifest names, each with what it says of it.
dependencies :: Table -> [(Text, Table)]
dependencies manifest =
  [ (name, spec)
  | scope <- manifest : [target | TOMLTable target <- Map.elems (subtable "target" manifest)],
    key <- dependencyTables,
    (name, TOMLTable spec) <- Map.toList (subtable key scope)
  ]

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
  members <- traverse member (concat (workspace >>= strings "members"))
  overrides <- traverse (dependency [] manifestFile) replacements
  walk Map.empty ([] : concat members <> concat overrides)
  where
    shared = maybe Map.empty (subtable "dependencies") workspace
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

-- | Refuse a project of which @cargo build@, as the builder runs it, makes
-- no program: it builds a workspace's @default-members@, else the root's
-- package, else every member.
checkPrograms :: (Monad m) => Folder m -> Text -> Table -> Maybe Table -> Map Directory Table -> Reading m ()
checkPrograms folder name manifest workspace found = do
  built <- case workspace >>= strings "default-members" of
    Just globs -> do
      expanded <- traverse (maybe (pure Nothing) (lift . expand folder) . resolve []) globs
      pure (concat <$> sequence expanded)
    Nothing
      | Map.member "package" manifest -> pure (Just [[]])
      | otherwise -> pure (Just (Map.keys packages))
  -- What a pattern that is not expanded names is not known.
  for_ built $ \directories -> do
    programs <- lift (filterM (holdsProgram folder packages) directories)
    when (null programs) $ do
      elsewhere <- lift (filterM (holdsProgram folder packages) (Map.keys packages))
      library <- lift (holdsLibrary folder manifest)
      throwError (refusal elsewhere library)
  where
    packages = Map.filter (Map.member "package") found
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
-- The lock and the recipe
-- ---------------------------------------------------------------------------

-- | Refuse the crates the build refuses: the package set's importCargoLock
-- takes a package with no source as one of the project's own, and otherwise
-- takes only one from a git repository, by its commit, or from crates.io, by
-- its checksum.  The two sets of rules are to stay the same.
checkLock :: Table -> Either Text ()
checkLock lock = case Map.lookup "package" lock of
  Nothing -> Right ()
  Just (TOMLArray packages) -> traverse_ checkCrate packages
  Just _ -> malformed
  where
    checkCrate value = case value of
      TOMLTable package
        | Just source <- Map.lookup "source" package -> checkSourced package source
        | otherwise -> Right ()
      _ -> malformed
    checkSourced package source = case (Map.lookup "name" package, Map.lookup "version" package, source) of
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
      _ -> malformed
    malformed = Left "Cargo.lock is not one cargo wrote; write it again with cargo generate-lockfile"

-- | The package set's builder on the project's folder, without what a
-- build of cargo's own or of nova-nix's leaves at its root, and without the
-- recipe there, an edit of which is no change of the project.  The root is
-- known by its Cargo.lock: the filter is given paths with every link
-- resolved, which a path written in the recipe is not.
buildRustPackage :: Text -> Text -> NonEmpty Text
buildRustPackage pname version =
  callLines
    "pkgs.rustPlatform.buildRustPackage"
    [ attribute "pname" (nixString pname),
      attribute "version" (nixString version),
      Attribute [] Nothing "src" $
        callLines
          "builtins.path"
          [ attribute "name" (nixString (pname <> "-source")),
            attribute "path" "./.",
            attribute "filter" ("path: type: !(baseNameOf path == \".git\" || builtins.elem (baseNameOf path) [ \"target\" \"result\" " <> nixString (T.pack defaultFolder) <> " \"default.nix\" ] && builtins.pathExists (dirOf path + \"/Cargo.lock\"))")
          ],
      attribute "cargoLock.lockFile" "./Cargo.lock"
    ]
