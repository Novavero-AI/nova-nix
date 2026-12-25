-- | What a CMake project downloads: read from its calls, pinned by a commit
-- or a hash, and put where CMake looks for it before it downloads.
module Nix.Init.CMake.Download
  ( -- * Downloads
    Download (..),
    Origin (..),
    Commit (..),
    Submodules (..),
    RemoteFile (..),
    Checked (..),
    downloadName,
    downloadLabel,
    fetchContentFolder,

    -- * From the project's calls
    Sources (..),
    FileHashes (..),
    hashesOf,
    Options (..),
    optionsOf,
    pinContent,
    pinFile,

    -- * In a recipe
    downloadBindings,
    downloadCopies,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (foldM)
import Control.Monad.Except (ExceptT (..))
import Control.Monad.Trans (lift)
import Data.ByteString (ByteString)
import Data.Char (isAsciiUpper, isDigit, isHexDigit)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Eval.DirEntry (NodeKind (..))
import Nix.Expr.Print (printSymbol)
import Nix.Hash (bytesToHexText, hashAlgoBytes, rawHashWithAlgo, sha256Hex)
import Nix.Init.GitRefs (Refs, branchCommit, isDefaultBranch, readRefs, refsUrl, tagCommit)
import Nix.Init.Recipe (Attribute (..), Folder (..), asciiLower, attribute, callLines, nixString, pieces, setLines, shellWord, textLines)

-- ---------------------------------------------------------------------------
-- Downloads
-- ---------------------------------------------------------------------------

-- | A download that a recipe can have.
data Download
  = -- | A content of FetchContent, by its name in lower case, whose folder is
    -- @_deps/NAME-src@ in the build folder.
    Content !Text !Origin
  | -- | A file that a call puts at this path in the build folder.
    BuildFile !Text !RemoteFile
  deriving (Eq, Show)

-- | Where a content comes from.  CMake unpacks one that is a file.
data Origin
  = GitCommit !Commit
  | Remote !RemoteFile
  | -- | A file of the project, by its path in it.
    ProjectFile !Text
  | -- | A folder of the project, by its path in it.
    ProjectFolder !Text
  deriving (Eq, Show)

-- | A commit of a git repository.
data Commit = Commit
  { commitRepository :: !Text,
    commitHash :: !Text,
    -- | What the project names it by.
    commitTag :: !Text,
    -- | The branch whose newest commit it is, where the project names one.
    commitBranch :: !(Maybe Text),
    commitSubmodules :: !Submodules
  }
  deriving (Eq, Show)

-- | Whether a commit comes with the submodules of its repository.
data Submodules = WithSubmodules | WithoutSubmodules
  deriving (Eq, Show)

-- | A file on a server.
data RemoteFile = RemoteFile
  { remoteUrl :: !Text,
    -- | Its hash, in hex.
    remoteSha256 :: !Text,
    remoteChecked :: !Checked
  }
  deriving (Eq, Show)

-- | Whether the project gives a file's hash.
data Checked = Checked | Unchecked
  deriving (Eq, Show)

-- | The name of a download in a recipe.
downloadName :: Download -> Text
downloadName download = case download of
  Content name _ -> name <> "-src"
  BuildFile path _ -> path

-- | The folder in the build folder that has those of the contents.
fetchContentFolder :: Text
fetchContentFolder = "_deps"

-- | What the project calls a download.
downloadLabel :: Download -> Text
downloadLabel download = case download of
  Content name _ -> name
  BuildFile _ remote -> remoteUrl remote

-- ---------------------------------------------------------------------------
-- The options of a call
-- ---------------------------------------------------------------------------

-- | What the options of a call that downloads say.
data Options = Options
  { -- | The value of each option that has one.
    optionsGiven :: !(Map Text Text),
    -- | The options that a recipe cannot heed.
    optionsRefused :: ![Text],
    optionsSubmodules :: !Submodules
  }
  deriving (Eq, Show)

-- | The options in these arguments.  CMake tells an option by its name alone,
-- and one that is not known here may change what is downloaded.  What follows
-- @FIND_PACKAGE_ARGS@ is for @find_package@.
optionsOf :: [Text] -> Options
optionsOf arguments =
  Options
    { optionsGiven = given,
      optionsRefused = filter isRefused ours,
      optionsSubmodules = if ("GIT_SUBMODULES", "") `elem` pairs then WithoutSubmodules else WithSubmodules
    }
  where
    ours = takeWhile (/= "FIND_PACKAGE_ARGS") arguments
    pairs = zip ours (drop 1 ours)
    given = Map.fromListWith (\_ earlier -> earlier) [pair | pair@(_, value) <- pairs, not (T.null value), Set.notMember value knownOptions]
    -- Values that the project chooses, which may be in capitals.
    chosen = Set.fromList (Map.elems (Map.restrictKeys given (Set.fromList ["GIT_TAG", "SOURCE_SUBDIR", "URL_MD5", "EXPECTED_MD5", "LOG", "STATUS"])))
    isRefused word
      | word `elem` ["PATCH_COMMAND", "UPDATE_COMMAND"] = Map.member word given
      | word == "GIT_SUBMODULES_RECURSE" = maybe True ((`notElem` ["1", "on", "true", "yes"]) . asciiLower) (Map.lookup word given)
      | otherwise = isOptionName word && all (Set.notMember word) [knownOptions, chosen, Set.fromList ["TRUE", "FALSE", "YES", "OFF"]]
    isOptionName word = T.length word > 2 && T.all (\c -> isAsciiUpper c || isDigit c || c == '_') word && T.all isAsciiUpper (T.take 1 word)

-- | The options that are read here, and those that do not change what is
-- downloaded.
knownOptions :: Set Text
knownOptions =
  Set.fromList . concatMap T.words $
    [ "GIT_REPOSITORY GIT_TAG GIT_SUBMODULES GIT_SUBMODULES_RECURSE",
      "PATCH_COMMAND UPDATE_COMMAND UPDATE_DISCONNECTED GIT_SHALLOW GIT_PROGRESS",
      "URL URL_HASH URL_MD5 EXPECTED_HASH EXPECTED_MD5",
      "DOWNLOAD_NAME DOWNLOAD_EXTRACT_TIMESTAMP DOWNLOAD_NO_PROGRESS SHOW_PROGRESS",
      "TIMEOUT INACTIVITY_TIMEOUT TLS_VERIFY TLS_VERSION TLS_CAINFO LOG STATUS",
      "LOG_DOWNLOAD LOG_UPDATE LOG_PATCH",
      "USES_TERMINAL_DOWNLOAD USES_TERMINAL_UPDATE USES_TERMINAL_PATCH",
      "CONFIGURE_COMMAND BUILD_COMMAND INSTALL_COMMAND TEST_COMMAND",
      "PREFIX BINARY_DIR SOURCE_SUBDIR EXCLUDE_FROM_ALL SYSTEM",
      "OVERRIDE_FIND_PACKAGE FIND_PACKAGE_ARGS"
    ]

-- ---------------------------------------------------------------------------
-- From a call to a download
-- ---------------------------------------------------------------------------

-- | What a download is pinned from.
data Sources m = Sources
  { sourcesFolder :: !(Folder m),
    -- | The project's build folder, in lower case.
    sourcesBuildFolder :: !Text,
    -- | What a server has at a URL, or a refusal that says what it answers.
    sourcesFetch :: Text -> m (Either Text ByteString),
    -- | The hashes of the file that a server has at a URL, which may be too
    -- large to hold, or such a refusal.
    sourcesHashes :: Text -> m (Either Text FileHashes)
  }

-- | The hashes of a file, in lower-case hex.
data FileHashes = FileHashes
  { fileSha256 :: !Text,
    -- | Its hash by an algorithm that "Nix.Hash" knows, by the name there.
    fileHash :: Text -> Maybe Text
  }

-- | The hashes of a file with these contents.
hashesOf :: ByteString -> FileHashes
hashesOf contents = FileHashes (sha256Hex contents) (\algorithm -> bytesToHexText <$> rawHashWithAlgo algorithm contents)

-- | The download of a content, by its name in lower case, that a call of
-- @FetchContent_Declare@ with these options declares, or why a recipe cannot
-- have it.
pinContent :: (Monad m) => Sources m -> Text -> [Text] -> ExceptT Text m (Either Text Download)
pinContent sources content arguments
  | Map.member "GIT_SUBMODULES" given = refused "GIT_SUBMODULES names some of its submodules, and init takes all or none"
  | unheeded : _ <- optionsRefused options = refused ("it uses " <> unheeded)
  | isAddress repository && isCommit = pure (Right (commitOf (asciiLower tag) Nothing))
  | isAddress repository = listed . readRefs <$> ExceptT (sourcesFetch sources (refsUrl repository))
  | Map.member url given && isNothing hash = refused "its URL is a list without a hash, of which CMake takes the first that answers"
  | T.null repository && isAddress url = fmap (Content content . Remote) <$> remoteFile sources url hash
  | T.null repository = fmap (Content content) <$> lift (projectOrigin sources url hash)
  | otherwise = refused elsewhere
  where
    refused = pure . Left
    options = optionsOf arguments
    given = optionsGiven options
    option name = Map.findWithDefault "" name given
    repository = option "GIT_REPOSITORY"
    tag = Map.findWithDefault "master" "GIT_TAG" given
    isCommit = T.length tag == commitLength && T.all isHexDigit tag
    -- A SHA-1 in hex.
    commitLength = 40
    commitOf commit branch = Content content (GitCommit (Commit repository commit tag branch (optionsSubmodules options)))
    listed answer = case answer of
      Nothing -> Left (refsUrl repository <> " answers with something else than git's list of branches and tags")
      Just refs -> maybe (Left unnamed) (Right . uncurry commitOf) (named tag refs)
    unnamed = repository <> " has no tag and no branch " <> tag <> ", so GIT_TAG has to be a whole commit"
    url = option "URL"
    hash = statedHash "URL_HASH" "URL_MD5" given

-- | Why a content that is nowhere init looks is not pinned.
elsewhere :: Text
elsewhere = "init pins what is at an http address, in git or as a file, or in the project"

-- | The download of a file from a URL to a path that a call of
-- @file(DOWNLOAD)@ with these options makes, or why a recipe cannot have it.
pinFile :: (Monad m) => Sources m -> Text -> Text -> [Text] -> ExceptT Text m (Either Text Download)
pinFile sources url path arguments
  | not (isAddress url) = pure (Left "init pins what is at an http address")
  | otherwise = case T.stripPrefix (sourcesBuildFolder sources <> "/") path of
      Nothing -> pure (Left "its path does not start with CMAKE_BINARY_DIR")
      Just inside
        | unheeded : _ <- optionsRefused options -> pure (Left ("it uses " <> unheeded))
        | otherwise -> fmap (BuildFile inside) <$> remoteFile sources url (statedHash "EXPECTED_HASH" "EXPECTED_MD5" (optionsGiven options))
  where
    options = optionsOf arguments

isAddress :: Text -> Bool
isAddress url = any (`T.isPrefixOf` asciiLower url) ["http://", "https://"]

-- | The commit that git takes a name for, and the branch if it is one's
-- newest.  git takes a tag before a branch, but for the branch that a clone
-- checks out, which the clone has as its own.
named :: Text -> Refs -> Maybe (Text, Maybe Text)
named name refs = case tagCommit refs name of
  Just commit | not (isDefaultBranch refs name) -> Just (commit, Nothing)
  _ -> do
    commit <- branchCommit refs branch
    pure (commit, Just branch)
  where
    branch = fromMaybe name (T.stripPrefix "origin/" name)

-- | The hash that options of these names give a file, as CMake writes one:
-- @ALGORITHM=DIGITS@.
statedHash :: Text -> Text -> Map Text Text -> Maybe Text
statedHash anyHash md5 given = Map.lookup anyHash given <|> ("MD5=" <>) <$> Map.lookup md5 given

remoteFile :: (Monad m) => Sources m -> Text -> Maybe Text -> ExceptT Text m (Either Text RemoteFile)
remoteFile sources url hash = case hashCheck hash of
  Left refusal -> pure (Left refusal)
  Right check -> pin check <$> ExceptT (sourcesHashes sources url)
  where
    pin check hashes = RemoteFile url (fileSha256 hashes) <$> check hashes

-- | How a file is checked against the hash that the project gives it, which
-- says why the file is not to be used, or why no file can be.
hashCheck :: Maybe Text -> Either Text (FileHashes -> Either Text Checked)
hashCheck hash = case T.breakOn "=" <$> hash of
  Just (name, stated)
    | T.length stated <= 1 -> Right (const (Right Unchecked))
    | isNothing (hashAlgoBytes algorithm) -> Left ("init cannot check the " <> name <> " hash that the project gives it")
    | otherwise -> Right (\hashes -> if fileHash hashes algorithm == Just digits then Right Checked else Left ("it does not have the " <> name <> " hash that the project gives it"))
    where
      algorithm = asciiLower name
      digits = asciiLower (T.drop 1 stated)
  Nothing -> Right (const (Right Unchecked))

-- | What the project has at a path, which a recipe can have if it is in the
-- project's folder and not in its build folder, whose files are of an earlier
-- build, nor in git's, whose files can hold a password.
projectOrigin :: (Monad m) => Sources m -> Text -> Maybe Text -> m (Either Text Origin)
projectOrigin sources path hash = case reverse <$> foldM step [] (pieces (== '/') path) of
  Just names@(top : _)
    | asciiLower top /= sourcesBuildFolder sources && ".git" `notElem` map asciiLower names -> do
        let inside = T.intercalate "/" names
        kind <- sourceKind (sourcesFolder sources) names
        case kind of
          Just DirectoryNode -> pure (Right (ProjectFolder inside))
          Just RegularNode -> maybe (Left elsewhere) (\bytes -> ProjectFile inside <$ (hashCheck hash >>= ($ hashesOf bytes))) <$> folderFile (sourcesFolder sources) (T.unpack inside)
          _ -> pure (Left elsewhere)
  _ -> pure (Left elsewhere)
  where
    step names name = case (name, names) of
      (".", _) -> Just names
      ("..", _ : above) -> Just above
      ("..", []) -> Nothing
      _ -> Just (name : names)

-- | What these names lead to from the project's folder, if the recipe's source
-- has it, which has no build folder.  A link is not followed, since it may lead
-- out of the project, and each name is one that its folder lists, since Windows
-- has others for a file, such as @GIT~1@.
sourceKind :: (Monad m) => Folder m -> [Text] -> m (Maybe NodeKind)
sourceKind folder = go ""
  where
    go _ [] = pure (Just DirectoryNode)
    go above (name : below) = do
      entries <- folderEntries folder above
      let path = above <> (if null above then "" else "/") <> T.unpack name
      if asciiLower name `notElem` map (asciiLower . T.pack) entries
        then pure Nothing
        else do
          kind <- folderKind folder path
          cache <- folderKind folder (path <> "/CMakeCache.txt")
          case kind of
            Just DirectoryNode | isNothing cache -> go path below
            Just RegularNode | null below -> pure kind
            _ -> pure Nothing

-- ---------------------------------------------------------------------------
-- In a recipe
-- ---------------------------------------------------------------------------

-- | The binding of what a recipe downloads, if it does.
downloadBindings :: [Download] -> [Attribute]
downloadBindings downloads =
  [Attribute ["What CMake would download."] Nothing downloadsName (setLines fetched) | not (null fetched)]
  where
    fetched = [Attribute [] Nothing (attributeOf download) fetcher | download <- downloads, Just fetcher <- [fetcherOf download]]

downloadsName :: Text
downloadsName = "downloads"

-- | The attribute of a download, as Nix source.
attributeOf :: Download -> Text
attributeOf download = case download of
  Content _ _ -> printSymbol (downloadName download)
  BuildFile _ _ -> nixString (downloadName download)

-- | The call that fetches what is not in the project.
fetcherOf :: Download -> Maybe (NonEmpty Text)
fetcherOf download = case download of
  BuildFile _ remote -> Just (fetchFile remote)
  Content _ (Remote remote) -> Just (fetchFile remote)
  Content _ (GitCommit commit) -> Just (fetchCommit commit)
  Content _ (ProjectFile _) -> Nothing
  Content _ (ProjectFolder _) -> Nothing
  where
    fetchFile remote =
      callLines
        "pkgs.fetchurl"
        [ attribute "name" (nixString "download"),
          attribute "url" (nixString (remoteUrl remote)),
          attribute "sha256" (nixString (remoteSha256 remote))
        ]
    fetchCommit commit =
      callLines "builtins.fetchGit" $
        [ attribute "url" (nixString (commitRepository commit)),
          (attribute "rev" (nixString (commitHash commit)))
            { attributeRemark = if commitHash commit == asciiLower (commitTag commit) then Nothing else Just (nixString (commitTag commit))
            },
          attribute "shallow" "true"
        ]
          <> case commitSubmodules commit of
            WithSubmodules -> [attribute "submodules" "true"]
            -- A checkout has the files that .gitattributes keeps out of an
            -- archive.
            WithoutSubmodules -> [attribute "submodules" "false", attribute "exportIgnore" "false"]

-- | The attribute that puts them into the build folder, in which an earlier
-- build may have left others.  A file may be for the folder of a content.
downloadCopies :: Text -> [Download] -> [Attribute]
downloadCopies buildFolder downloads =
  [ Attribute ["CMake looks here first.  They are copies, which the build may write to."] Nothing "preConfigure" (textLines commands)
  | not (null downloads)
  ]
  where
    commands = (if null contents then [] else contentCommands) <> concat [putFile path (fetched download) | download@(BuildFile path _) <- downloads]
    contents = [(copying (fetched download) origin, downloadName download) | download@(Content _ origin) <- downloads]
    -- What is in the project is in the source that the build has unpacked.
    copying place origin = case origin of
      ProjectFile path -> (Unpack, "\"$PWD\"/" <> shellWord path)
      ProjectFolder path -> (CopyFolder, "\"$PWD\"/" <> shellWord path)
      Remote _ -> (Unpack, place)
      GitCommit _ -> (CopyFolder, place)
    contentCommands =
      (if any ((== Unpack) . fst . fst) contents then unpackFunction else [])
        <> ["rm -rf " <> contentsFolder, "mkdir -p " <> contentsFolder]
        <> [T.unwords [command way, place, contentsFolder <> "/" <> name] | ((way, place), name) <- contents]
        <> ["chmod -R u+w " <> contentsFolder]
    command way = case way of
      Unpack -> "unpack"
      CopyFolder -> "cp -r"
    contentsFolder = buildFolder <> "/" <> fetchContentFolder
    putFile path place =
      [ "mkdir -p " <> shellWord (T.dropEnd 1 (T.dropWhileEnd (/= '/') target)),
        T.unwords ["cp", place, shellWord target],
        "chmod u+w " <> shellWord target
      ]
      where
        target = buildFolder <> "/" <> path
    fetched download = "\"${" <> downloadsName <> "." <> attributeOf download <> "}\""

-- | How a content gets into its folder.
data Copying = Unpack | CopyFolder
  deriving (Eq)

-- | The shell function @unpack ARCHIVE FOLDER@.
unpackFunction :: [Text]
unpackFunction =
  [ "# As CMake, without the folder that is all that the archive holds.  A",
    "# .DS_Store does not count.",
    "unpack() (",
    "  mkdir \"$2-archive\"",
    "  cmake -E chdir \"$2-archive\" cmake -E tar xf \"$1\"",
    "  GLOBIGNORE=$2-archive/.DS_Store",
    "  set -- \"$2\" \"$2-archive\"/*",
    "  [ $# = 2 ] && [ -d \"$2\" ] || set -- \"$1\" \"$1-archive\"",
    "  mv \"$2\" \"$1\"",
    ")"
  ]
