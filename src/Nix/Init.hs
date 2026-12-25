{-# LANGUAGE ScopedTypeVariables #-}

-- | @nova-nix init@: work out how to build the project in a folder, from its
-- files or by the package set, and write its @default.nix@, which pins the
-- set.  A build tool is one entry of 'detectors'.
--
-- "Nix.Init.Cargo" writes a Rust project's recipe.  A CMake project's is
-- written by the package set, in @init/cmake.nix@ of nova-pkgs.
module Nix.Init
  ( -- * Writing a project's recipe
    initProject,
    Overwrite (..),
    Initialised (..),
    novaPkgs,
    initialisedLines,

    -- * Pure pieces (exported for tests)
    detectors,
    detect,
    Pin (..),
    renderDefaultNix,
    onNetworkShare,
    advertisedCommit,
    pinnedBranch,
  )
where

import Control.Exception (IOException, bracket, try)
import Control.Monad (filterM, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAlphaNum, isHexDigit)
import Data.List (find, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.CacheDirectory (writeCacheFile)
import Nix.Eval.CanonPath (canonPathValueOn)
import Nix.Eval.IO (newScratchDirectory)
import Nix.Fetch.Archive (FetchFailure (..), unpackArchive)
import Nix.Fetch.Download (DownloadSource (..), downloadBytes, withUrlBody)
import Nix.Fetch.Tree (treeNarHash)
import Nix.Host (Host (..))
import Nix.Http (TransferPolicy)
import Nix.Init.Cargo (cargoDetector)
import Nix.Init.Recipe (Above (..), Attribute (..), Detector (..), Folder (..), Recipe (..), RecipeSource (..), attribute, callLines, letLines, nixString)
import Nix.Json (Json (..), parseJsonBytes)
import Nix.Logger (Logger, logMessage)
import Nix.Store.Tree (removeTemporary)
import qualified NovaCache.Base64 as B64
import qualified NovaCache.Hash as Hash
import Numeric (readHex)
import qualified System.Directory as Dir
import System.FilePath (dropTrailingPathSeparator, takeDirectory, takeFileName, (</>))

-- | The build tools a recipe can be written for, the first whose file a
-- folder holds being the folder's.
detectors :: [Detector]
detectors = [cargoDetector, cmakeDetector]

-- | A CMake project.  CMake alone knows what its files come to, so the
-- package set runs it.
cmakeDetector :: Detector
cmakeDetector =
  Detector
    { detectorProject = "CMake",
      detectorMarker = "CMakeLists.txt",
      detectorRecipe = FromPackageSet "init/cmake.nix"
    }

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

-- | The branch a recipe pins the head of, whose toolchain the public cache
-- holds.
pinnedBranch :: Text
pinnedBranch = "nova-pkgs-unstable"

-- | The package set at one commit: its archive, and the hash
-- @builtins.fetchTarball@ holds what it unpacks to.
data Pin = Pin
  { pinUrl :: !Text,
    pinHash :: !Text
  }
  deriving (Eq, Show)

-- | The commit a repository's ref listing gives 'pinnedBranch', the listing
-- being what Git's smart HTTP protocol answers @info/refs@ with: packets,
-- each a length of four hex digits, which counts itself, and that many
-- bytes.  A ref's packet is its commit, a space and its name, which a NUL
-- or a newline ends.
advertisedCommit :: ByteString -> Either Text Text
advertisedCommit listing = maybe (Left unnamed) Right (listToMaybe (mapMaybe branchCommit (packets listing)))
  where
    unnamed = "the ref listing names no branch " <> pinnedBranch
    wanted = "refs/heads/" <> TE.encodeUtf8 pinnedBranch
    branchCommit packet = do
      let (commit, rest) = BC.break (== ' ') packet
          name = BC.takeWhile (\c -> c /= '\0' && c /= '\n') (BS.drop 1 rest)
      if name == wanted && BS.length commit `elem` commitLengths && BC.all isHexDigit commit
        then either (const Nothing) Just (TE.decodeUtf8' commit)
        else Nothing
    -- SHA-1's and SHA-256's, in hex.
    commitLengths = [40, 64]
    packets bytes
      | BS.length bytes < lengthDigits = []
      | otherwise = case readHex (BC.unpack (BS.take lengthDigits bytes)) of
          [(size, "")]
            -- A length too short to count itself marks the end of a
            -- section and holds nothing.
            | size < lengthDigits -> packets (BS.drop lengthDigits bytes)
            | otherwise -> BS.take (size - lengthDigits) (BS.drop lengthDigits bytes) : packets (BS.drop size bytes)
          _ -> []
    lengthDigits = 4

-- | The pin of the commit the repository's 'pinnedBranch' is at.  The
-- commit is read from Git's ref listing, which counts against no limit of
-- a hosting service's API, and the hash is that of the tree
-- @builtins.fetchTarball@ unpacks from the archive, by its own code.
pinPackageSet :: Logger -> TransferPolicy -> Text -> IO (Either Text Pin)
pinPackageSet logger policy repository = do
  let listingUrl = repository <> "/info/refs?service=git-upload-pack"
  listing <- downloadBytes logger policy listingUrl (RemoteUrl listingUrl)
  case listing of
    Left message -> pure (Left (unreachable message))
    Right bytes -> either (pure . Left . unlisted listingUrl) pinCommit (advertisedCommit bytes)
  where
    unlisted url message =
      unpinned (url <> " answered, but " <> message <> "; check that nothing on the network answers in its place, then run nova-nix init again")
    unpinned = ("cannot pin the package set: " <>)
    pinCommit commit = do
      let url = repository <> "/archive/" <> commit <> ".tar.gz"
      bracket (newScratchDirectory "nova-nix-init-") (removeTemporary logger) $ \scratch -> do
        fetched <- withUrlBody logger policy url (RemoteUrl url) (unpackArchive scratch)
        case fetched of
          Left message -> pure (Left (unreachable message))
          Right (_, Left (FetchFailure _ message)) -> pure (Left (unpinned message))
          Right (_, Right tree) -> do
            Hash.NixHash digest <- treeNarHash scratch tree
            pure (Right (Pin url ("sha256-" <> B64.encode digest)))
    unreachable message = "cannot fetch the package set to pin it, which needs the network: " <> message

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

-- | The folder on disk, as a detector reads it.
projectFolder :: FilePath -> IO (Folder IO)
projectFolder folder = do
  canonical <- canonicalFolder folder
  pure
    Folder
      { folderName = T.pack (takeFileName canonical),
        folderFile = readIfThere . (folder </>),
        folderEntries = listIfThere . (folder </>),
        folderAbove = above canonical []
      }
  where
    readIfThere path = do
      there <- Dir.doesFileExist path
      if there then Just <$> BS.readFile path else pure Nothing
    listIfThere path = do
      there <- Dir.doesDirectoryExist path
      if there then Dir.listDirectory path else pure []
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
-- The recipe
-- ---------------------------------------------------------------------------

-- | The text of a @default.nix@.
renderDefaultNix :: Pin -> Recipe -> Text
renderDefaultNix pin = withPackageSet pin . recipeExpression

-- | An expression of these lines, in which @nova-pkgs@ is the folder of the
-- pinned package set and @pkgs@ the set.
withPackageSet :: Pin -> [Text] -> Text
withPackageSet pin =
  T.unlines
    . letLines
      [ Attribute [] "nova-pkgs" $
          callLines
            "builtins.fetchTarball"
            [ attribute "url" (nixString (pinUrl pin)),
              attribute "sha256" (nixString (pinHash pin))
            ],
        attribute "pkgs" "import nova-pkgs { }"
      ]

-- | The recipe that a function of the package set makes for the project in a
-- folder, given by its own path, or why it makes none.
askPackageSet :: (Text -> IO ByteString) -> Host -> Text -> FilePath -> Pin -> IO (Either Text Recipe)
askPackageSet evaluate host function canonical pin =
  recipeAnswer
    <$> evaluate
      ( withPackageSet
          pin
          [ "let function = nova-pkgs + " <> nixString ("/" <> function) <> "; in",
            "if builtins.pathExists function then",
            "  import function {",
            "    project = " <> nixString (canonPathValueOn host (T.pack canonical)) <> ";",
            "    name = " <> nixString (T.pack (takeFileName canonical)) <> ";",
            "  }",
            "else",
            "  { refusal = " <> nixString ("the package set " <> pinUrl pin <> " has no " <> function <> ", which writes the recipe of such a project") <> "; }"
          ]
      )

-- | The answer of such a function: a @refusal@, or what was @found@, the
-- @notes@ on the recipe and its @expression@.
recipeAnswer :: ByteString -> Either Text Recipe
recipeAnswer answer = case parseJsonBytes answer of
  Right (JsonObject fields)
    | Just (JsonString refusal) <- Map.lookup "refusal" fields -> Left refusal
    | Just (JsonString found) <- Map.lookup "found" fields,
      Just (JsonArray notes) <- Map.lookup "notes" fields,
      Just messages <- traverse message notes,
      Just (JsonString expression) <- Map.lookup "expression" fields ->
        Right (Recipe found messages (T.lines expression))
  _ -> Left "the package set answers in a form this nova-nix does not read, so it is for another version of nova-nix"
  where
    message (JsonString text) = Just text
    message _ = Nothing

-- | Whether a @default.nix@ already there is replaced.
data Overwrite = KeepExisting | ReplaceExisting
  deriving (Eq, Show)

-- | What 'initProject' did.
data Initialised = Initialised
  { -- | What it found, as a message says it.
    initialisedFound :: !Text,
    -- | What the user is to know of the recipe, a message each.
    initialisedNotes :: ![Text],
    -- | The file it wrote.
    initialisedFile :: !FilePath,
    -- | What the file pins.
    initialisedPin :: !Pin
  }
  deriving (Eq, Show)

-- | What is said of a recipe written for the folder the command named, on
-- a host: what was found, the notes on the recipe, the file and its pin, and
-- the command that builds it.
initialisedLines :: Host -> FilePath -> Initialised -> [Text]
initialisedLines host folder done =
  ["found " <> initialisedFound done]
    <> map ("note: " <>) (initialisedNotes done)
    <> [ "wrote " <> T.pack (initialisedFile done) <> ", which pins " <> pinUrl (initialisedPin done),
         next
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
initProject :: (Text -> IO ByteString) -> Host -> Logger -> TransferPolicy -> Text -> Overwrite -> FilePath -> IO (Either Text Initialised)
initProject evaluate host logger policy repository overwrite folder = do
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
        else case overwrite of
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
      -- What can be refused with no package set is, before one is fetched.
      recipeWith <- case detectorRecipe detector of
        FromFiles recipeOf -> const . pure <$> ExceptT (projectFolder folder >>= recipeOf)
        FromPackageSet function -> case host of
          WindowsHost -> do
            canonical <- lift (canonicalFolder folder)
            when (onNetworkShare canonical) $
              throwError (T.pack canonical <> " is on a network share, where the package set cannot read a project; run nova-nix init in a copy of it on a drive of this machine")
            pure $ \pin -> do
              lift (logMessage logger ("asking " <> detectorProject detector <> " what the project needs and builds, which can take a few minutes"))
              ExceptT (askPackageSet evaluate host function canonical pin)
          PosixHost ->
            throwError ("this is a " <> detectorProject detector <> " project, and the package set runs " <> detectorProject detector <> " on it to write its recipe, which it does on Windows only; run nova-nix init there, in a copy of this folder")
      pin <- ExceptT (pinPackageSet logger policy repository)
      recipe <- recipeWith pin
      ExceptT (write recipe pin)
    write recipe pin = do
      -- Looked for again: the fetch takes long enough for a file to appear.
      refused <- existing
      case refused of
        Just message -> pure (Left message)
        Nothing -> do
          writeCacheFile target (TE.encodeUtf8 (renderDefaultNix pin recipe))
          pure (Right (Initialised (recipeFound recipe) (recipeNotes recipe) target pin))
