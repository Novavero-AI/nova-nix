{-# LANGUAGE ScopedTypeVariables #-}

-- | @nova-nix init@: work out how to build the project in a folder, and write
-- its @default.nix@, which pins the package set.  A build tool is one entry of
-- 'detectors', whose module holds its rules, as functions of what it is given
-- to read.  This module reads the folder, the servers and the package set's
-- looks for it.
module Nix.Init
  ( -- * Writing a project's recipe
    initProject,
    InitOptions (..),
    Overwrite (..),
    SetCommit,
    setCommit,
    Initialised (..),
    novaPkgs,
    initialisedLines,

    -- * Pure pieces (exported for tests)
    detectors,
    detect,
    Pin (..),
    renderDefaultNix,
    onNetworkShare,
    projectFolder,
    pinnedBranch,
  )
where

import Control.Exception (IOException, bracket, try)
import Control.Monad (filterM, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum)
import Data.Foldable (toList)
import Data.List (find, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.CacheDirectory (writeCacheFile)
import Nix.Eval.CanonPath (canonPathValueOn)
import Nix.Eval.DirEntry (classifyNode)
import Nix.Eval.IO (newScratchDirectory)
import Nix.Fetch.Archive (DatedTree (..), FetchFailure (..), unpackArchive)
import Nix.Fetch.Download (DownloadSource (..), downloadBytes, withUrlBody)
import Nix.Fetch.Tree (treeNarHash)
import Nix.Host (Host (..))
import Nix.Http (TransferPolicy)
import Nix.Init.CMake (cmakeDetector)
import Nix.Init.Cargo (cargoDetector)
import Nix.Init.GitRefs (branchCommit, isWholeCommit, readRefs, refsUrl)
import Nix.Init.Recipe (Above (..), Attribute (..), Definition, Detector (..), Draft (..), FileHashes (..), Folder (..), Looks (..), Recipe (..), RecipeSource (..), Servers (..), attribute, callLines, fetchedName, fileAlgorithms, letLines, nixString, setLines)
import Nix.Json (Json (..), parseJsonBytes, refusalText)
import Nix.Logger (Logger, logMessage)
import Nix.Store.Tree (removeTemporary)
import qualified NovaCache.Base64 as B64
import qualified NovaCache.Hash as Hash
import qualified System.Directory as Dir
import System.FilePath (dropTrailingPathSeparator, takeDirectory, takeFileName, (</>))

-- | The build tools a recipe can be written for, the first whose file a
-- folder holds being the folder's.
detectors :: [Detector]
detectors = [cargoDetector, cmakeDetector]

-- | The build tool of a folder that holds the files the predicate says it
-- does.
detect :: (FilePath -> Bool) -> Either Text Detector
detect present = maybe (Left unknown) Right (find (present . detectorMarker) detectors)
  where
    unknown = "no project of a build tool nova-nix knows; it looks for " <> T.intercalate ", " (map looked detectors)
    looked detector = T.pack (detectorMarker detector) <> " (" <> detectorProject detector <> ")"

-- ---------------------------------------------------------------------------
-- The package set
-- ---------------------------------------------------------------------------

-- | The repository of the package set a recipe pins.
novaPkgs :: Text
novaPkgs = "https://github.com/Novavero-AI/nova-pkgs"

-- | The branch a recipe pins the head of where no commit is given, whose
-- toolchain the public cache holds.
pinnedBranch :: Text
pinnedBranch = "nova-pkgs-unstable"

-- | The package set at one commit: its archive, and the hash
-- @builtins.fetchTarball@ holds what it unpacks to.
data Pin = Pin
  { pinUrl :: !Text,
    pinHash :: !Text
  }
  deriving (Eq, Show)

-- | A commit of the package set, in lower case.
newtype SetCommit = SetCommit Text
  deriving (Eq, Show)

-- | The commit of a whole name, or that a name is not one.
setCommit :: Text -> Either Text SetCommit
setCommit name
  | isWholeCommit name = Right (SetCommit (T.toLower name))
  | otherwise = Left ("--nova-pkgs takes a whole commit of nova-pkgs, 40 hexadecimal digits, and not " <> name)

-- | The pin of a commit, or of the one that the repository's 'pinnedBranch' is
-- at.  Its hash is that of the tree @builtins.fetchTarball@ unpacks from the
-- archive, by its own code.
pinPackageSet :: Logger -> TransferPolicy -> Text -> Maybe SetCommit -> IO (Either Text Pin)
pinPackageSet logger policy repository given = case given of
  Just (SetCommit commit) -> pinCommit commit
  Nothing -> do
    let listingUrl = refsUrl repository
    listing <- downloadBytes logger policy listingUrl (RemoteUrl listingUrl)
    case listing of
      Left message -> pure (Left (unreachable message))
      Right bytes -> maybe (pure (Left (unlisted listingUrl))) pinCommit ((`branchCommit` pinnedBranch) =<< readRefs bytes)
  where
    unlisted url =
      unpinned (url <> " answered, but the ref listing names no branch " <> pinnedBranch <> "; check that nothing on the network answers in its place, then run nova-nix init again")
    unpinned = ("cannot pin the package set: " <>)
    pinCommit commit = do
      let url = repository <> "/archive/" <> commit <> ".tar.gz"
      bracket (newScratchDirectory "nova-nix-init-") (removeTemporary logger) $ \scratch -> do
        fetched <- withUrlBody logger policy url (RemoteUrl url) (unpackArchive scratch)
        case fetched of
          Left message -> pure (Left (unreachable message))
          Right (_, Left (FetchFailure _ message)) -> pure (Left (unpinned message))
          Right (_, Right unpacked) -> do
            Hash.NixHash digest <- treeNarHash scratch (datedTree unpacked)
            pure (Right (Pin url ("sha256-" <> B64.encode digest)))
    unreachable message = "cannot fetch the package set to pin it: " <> message

-- ---------------------------------------------------------------------------
-- The project's folder
-- ---------------------------------------------------------------------------

-- | A folder's own path, which no link leads through.
canonicalFolder :: FilePath -> IO FilePath
canonicalFolder = fmap dropTrailingPathSeparator . Dir.canonicalizePath

-- | Whether a folder's own path on Windows is on a network share, which no
-- path of the Nix language names.
onNetworkShare :: FilePath -> Bool
onNetworkShare = isPrefixOf "\\\\"

-- | A folder on disk, given by its own path, as a detector reads it.
projectFolder :: FilePath -> Folder IO
projectFolder canonical =
  Folder
    { folderName = T.pack (takeFileName canonical),
      folderFile = readIfThere . inside,
      folderEntries = listIfThere . inside,
      folderKind = kindIfThere . inside,
      folderAbove = above canonical []
    }
  where
    -- A path in the project's files may start with a slash, a drive or the
    -- name of another machine, and '</>' would leave the folder for it.
    inside path = canonical <> "/" <> path
    readIfThere path = do
      there <- Dir.doesFileExist path
      if there then Just <$> BS.readFile path else pure Nothing
    listIfThere path = do
      there <- Dir.doesDirectoryExist path
      if there then Dir.listDirectory path else pure []
    kindIfThere path = either (\(_ :: IOException) -> Nothing) Just <$> try (classifyNode path)
    -- A root is its own parent.
    above inner below file
      | parent == inner = pure []
      | otherwise = do
          found <- readIfThere (parent </> file)
          rest <- above parent names file
          pure (maybe rest (\contents -> Above (T.pack parent) names contents : rest) found)
      where
        parent = takeDirectory inner
        names = T.pack (takeFileName inner) : below

-- ---------------------------------------------------------------------------
-- Looks
-- ---------------------------------------------------------------------------

-- | The servers, and the looks of a pinned package set at the project in the
-- folder of this path.
looksWith :: (Text -> IO ByteString) -> Host -> Logger -> TransferPolicy -> FilePath -> Pin -> Looks IO
looksWith evaluate host logger policy canonical pin =
  Looks
    { looksServers =
        Servers
          { serversFetch = \url -> first ("cannot pin what the project downloads: " <>) <$> downloadBytes logger policy url (RemoteUrl url),
            serversHashes = \url -> (hashesIn url =<<) <$> value (hashesExpression url)
          },
      looksEvaluate = value . withPackageSet pin [attribute "project" project]
    }
  where
    value = fmap (first unread . parseJsonBytes) . evaluate
    unread refusal = "cannot read what the package set answers: " <> refusalText refusal
    hashesIn url answer = maybe (Left ("cannot read the hashes of " <> url)) Right $ do
      hashes <- case answer of
        JsonObject fields -> Just (Map.mapMaybe hashText fields)
        _ -> Nothing
      sha256 <- Map.lookup "sha256" hashes
      pure (FileHashes sha256 (`Map.lookup` hashes))
    hashText hash = case hash of
      JsonString text -> Just text
      _ -> Nothing
    project = "/. + " <> nixString (canonPathValueOn host (T.pack canonical))

-- | The expression of the hashes of the file at a URL, by the names of their
-- algorithms.  It puts the file into the store, where the recipe's own fetch
-- finds it.
hashesExpression :: Text -> Text
hashesExpression url =
  T.unlines . toList $
    letLines
      [Attribute [] Nothing "file" (callLines "builtins.fetchurl" [attribute "name" (nixString fetchedName), attribute "url" (nixString url)])]
      (toList (setLines [attribute algorithm ("builtins.hashFile " <> nixString algorithm <> " file") | algorithm <- fileAlgorithms]))

-- ---------------------------------------------------------------------------
-- The recipe
-- ---------------------------------------------------------------------------

-- | The text of a @default.nix@.
renderDefaultNix :: Pin -> Recipe -> Text
renderDefaultNix pin = withPackageSet pin [] . recipeExpression

-- | An expression of these lines, in which @nova-pkgs@ is the folder of the
-- pinned package set and @pkgs@ the set, with these bindings besides.
withPackageSet :: Pin -> [Attribute] -> [Text] -> Text
withPackageSet pin others =
  T.unlines
    . toList
    . letLines
      ( [ Attribute [] Nothing "nova-pkgs" $
            callLines
              "builtins.fetchTarball"
              [ attribute "url" (nixString (pinUrl pin)),
                attribute "sha256" (nixString (pinHash pin))
              ],
          attribute "pkgs" "import nova-pkgs { }"
        ]
          <> others
      )

-- | Whether a @default.nix@ already there is replaced.
data Overwrite = KeepExisting | ReplaceExisting
  deriving (Eq, Show)

-- | What a person chooses of what 'initProject' does.
data InitOptions = InitOptions
  { initOverwrite :: !Overwrite,
    -- | The commit of the package set to pin, the newest where none is given.
    initSetCommit :: !(Maybe SetCommit),
    -- | What CMake is given in each look and in the recipe.
    initDefinitions :: ![Definition]
  }
  deriving (Eq, Show)

-- | What 'initProject' did.
data Initialised = Initialised
  { -- | What it found, as a message says it.
    initialisedFound :: !Text,
    -- | What the user is to know of the recipe, a message each.
    initialisedNotes :: ![Text],
    -- | Whether what the recipe builds has a program to run.
    initialisedHasProgram :: !Bool,
    -- | The file it wrote.
    initialisedFile :: !FilePath,
    -- | What the file pins.
    initialisedPin :: !Pin
  }
  deriving (Eq, Show)

-- | What is said of a recipe written for the folder the command named, on
-- a host: what was found, the notes on the recipe, the file and its pin, the
-- command that builds it, and where on Windows the result is then.
initialisedLines :: Host -> FilePath -> Initialised -> [Text]
initialisedLines host folder done =
  ["found " <> initialisedFound done]
    <> map ("note: " <>) (initialisedNotes done)
    <> [ "wrote " <> T.pack (initialisedFile done) <> ", which pins " <> pinUrl (initialisedPin done),
         next,
         "then the result is in .\\result" <> if initialisedHasProgram done then "; look for its programs in .\\result\\bin" else ""
       ]
  where
    next = case host of
      WindowsHost -> "next: nova-nix build " <> quoted (T.pack (dropTrailingPathSeparator folder))
      -- A path of this system names nothing on Windows.
      PosixHost -> "the package set builds for Windows only; next, on Windows, in a copy of this folder: nova-nix build ."
    -- A shell of Windows splits a path at a space and reads other
    -- punctuation as its own.
    quoted path
      | T.all plain path = path
      | otherwise = "\"" <> path <> "\""
    plain c = isAlphaNum c || c `elem` ['\\', '/', '.', '_', '-', ':', '~']

recipeFile :: FilePath
recipeFile = "default.nix"

-- | Write the @default.nix@ of the project in a folder, pinning the package
-- set of the repository at a URL, or say why nothing was written.  The
-- file is written whole or not at all.  The evaluator gives the JSON of what
-- an expression evaluates to and runs the builds that takes, and the host is
-- the one nova-nix runs on.
initProject :: (Text -> IO ByteString) -> Host -> Logger -> TransferPolicy -> Text -> InitOptions -> FilePath -> IO (Either Text Initialised)
initProject evaluate host logger policy repository options folder = do
  isFolder <- Dir.doesDirectoryExist folder
  if not isFolder
    then pure (Left (T.pack folder <> " is not a directory"))
    else do
      refused <- existing
      maybe readProject (pure . Left) refused
  where
    target = folder </> recipeFile
    existing = do
      isDirectory <- Dir.doesDirectoryExist target
      if isDirectory
        then pure (Just (T.pack target <> " is a folder, where nova-nix init writes a file; rename or remove it, then run nova-nix init again"))
        else case initOverwrite options of
          ReplaceExisting -> pure Nothing
          KeepExisting -> do
            there <- Dir.doesPathExist target
            -- A link to nothing is an entry too.
            link <- either (\(_ :: IOException) -> False) id <$> try (Dir.pathIsSymbolicLink target)
            pure $
              if there || link
                then Just (T.pack target <> " already exists; run nova-nix init --force to replace it")
                else Nothing
    readProject = do
      markers <- filterM (Dir.doesFileExist . (folder </>)) (map detectorMarker detectors)
      either (pure . Left) (runExceptT . initialise) (detect (`elem` markers))
    initialise detector = do
      canonical <- lift (canonicalFolder folder)
      let project = projectFolder canonical
      -- What can be refused with no package set is, before one is fetched.
      recipeWith <- case detectorRecipe detector of
        FromFiles draftOf
          | null (initDefinitions options) -> do
              draft <- ExceptT (draftOf project)
              pure $ case draftLook draft of
                Just recipeOf | host == WindowsHost, not (onNetworkShare canonical) -> looking canonical recipeOf
                _ -> const (pure (draftRecipe draft))
          | otherwise -> throwError ("-D sets a variable of CMake, and this is a " <> detectorProject detector <> " project")
        FromLooks recipeOf -> case host of
          WindowsHost -> do
            when (onNetworkShare canonical) $
              throwError (T.pack canonical <> " is on a network share, where the package set cannot read a project; run nova-nix init in a copy of it on a drive of this machine")
            pure (looking canonical (recipeOf (initDefinitions options) project))
          PosixHost ->
            throwError ("this is a " <> detectorProject detector <> " project, and the package set runs " <> detectorProject detector <> " on it to write its recipe, which it does on Windows only; run nova-nix init there, in a copy of this folder")
      pin <- ExceptT (pinPackageSet logger policy repository (initSetCommit options))
      recipe <- recipeWith pin
      ExceptT (write recipe pin)
    looking canonical recipeOf pin = do
      lift (logMessage logger "looking at what the project needs, which can take a few minutes")
      ExceptT (recipeOf (looksWith evaluate host logger policy canonical pin))
    write recipe pin = do
      -- Looked for again: the fetch takes long enough for a file to appear.
      refused <- existing
      case refused of
        Just message -> pure (Left message)
        Nothing -> do
          writeCacheFile target (TE.encodeUtf8 (renderDefaultNix pin recipe))
          pure (Right (Initialised (recipeFound recipe) (recipeNotes recipe) (recipeHasProgram recipe) target pin))
