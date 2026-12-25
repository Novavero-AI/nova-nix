{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | Optimising the store: replacing the files of its paths that hold the
-- same bytes by hard links to one of them, so the store keeps each content
-- once, as upstream's optimisation does.
--
-- == The links directory
--
-- The store keeps one name of each content it has linked in its links
-- directory, @.links@ in the store's directory ('linksDirectory'), which
-- the store makes as it opens ("Nix.Store.DB").  An entry is named by the
-- nix-base32 SHA-256 of the NAR of the file alone ('linkName'), which holds
-- its bytes and whether it is executable, so an executable file and a
-- plain one with the same bytes are never linked, which would change one's
-- mode, and a symlink is named by the NAR of the link, its target.  A
-- collection removes an entry whose file has no other name
-- ('deleteUnusedLinks').
--
-- == Optimising a path
--
-- 'optimisePath' walks a path's tree, links never followed, as upstream's
-- walks it.  A directory's entries are visited in turn, but for one whose
-- file the links directory held when the directory was listed, so a file
-- with two names in the directory is linked by both.  A regular file is
-- linked, and so is a symlink on Linux, where a hard link to a symlink is
-- the link itself; macOS's @link@ follows a symlink, and upstream built
-- there links none, and on Windows a link is a reparse point, which
-- nova-nix leaves as it is.  A regular file its owner may write, on
-- Windows one without the read-only attribute, is not a canonical one, and
-- is passed over with upstream's warning.  On macOS nothing inside an
-- application bundle's @Contents@ is linked, since the file system refuses
-- links to some of its files ('inAppBundle').
--
-- A file to link is hashed, as the store's NAR of it is made, its
-- executable flag read where the store keeps it ("Nix.Store.ExecBit"),
-- and its entry in the links directory looked for.  An entry of another
-- size holds another content than its name says: it is a corrupted one,
-- removed with upstream's warnings ('holdsAlike').  Where there is none,
-- the file is given that name, and is then the one its content is kept
-- as.  Otherwise the file is replaced by a new name of the entry's file: a
-- temporary link in the store's directory, renamed over the file in one
-- step, with the file's directory made writable for it and canonical again
-- after it ('Nix.Store.Metadata.whileEntriesChange').  Each file replaced
-- counts its size as freed.  A file whose content has as many names as its
-- volume allows is left as it is, as is one whose entry a collection
-- removed meanwhile.  Any other refusal of a link or a rename fails the
-- optimisation in upstream's words, which end with the system's.
--
-- Upstream says, at its talkative level, which inodes it loaded, which
-- file it links to which entry and which unused link it deletes; nova-nix
-- has no level above upstream's info and says none of them.
--
-- On Windows the links are made through the handles of the file and of the
-- directory the name goes in (@Nix.Store.Node@), and the store's access
-- control holds as it is: a link is one more name of a file whose owner and
-- access list are a valid path's, which every name shares, and the links
-- directory is the service's alone ('Nix.Store.Access.StateAccess'), so no
-- build account can put a file of its own there for a store path to be
-- linked to.  The executable bit, which the file's stream holds
-- ("Nix.Store.ExecBit"), is the file's and goes with every name.  A file
-- another process holds open without sharing its deletion, or runs as a
-- program or a library, cannot be replaced there; it is passed over with a
-- warning, and a later optimisation links it.  Where a volume lacks the
-- POSIX rename, such as a share, the plain rename, which refuses a
-- read-only file, replaces the file once it is made writable
-- (@Nix.Store.Node@), and it then refuses one any other handle holds
-- open, which is passed over the same way.
--
-- == When the store is optimised
--
-- 'optimiseStore' optimises every valid path, each where the store keeps
-- it by its name, as @nix-store --optimise@ and @nix store optimise@ do,
-- and says what it freed.  Where the store
-- optimises what it adds ('Nix.Store.Handle.OptimisesAdded', upstream's
-- @auto-optimise-store@), each path a write registers that was not valid
-- is optimised once it is registered ('registerAdded'), as upstream
-- optimises a path it adds or builds.  Upstream optimises it just before
-- the registration; after it, a path a failure leaves partly linked is
-- valid with the bytes it had, where before it, on Windows, a tree a
-- later write met unregistered holds a file with two names, which the
-- service does not take as its own.  A path that is written under its lock
-- is optimised under it too, by a writer that held it until then or takes
-- it again ('registerReleased').
module Nix.Store.Optimise
  ( -- * The links directory
    linksDirectory,
    linkName,

    -- * Optimising
    OptimiseStats (..),
    optimiseStore,
    optimisePath,
    registerAdded,
    registerReleased,
    notYetValid,
    optimiseAdded,
    optimiseSummaryLine,
    inAppBundle,

    -- * Links no path uses
    deleteUnusedLinks,

    -- * Which file a name is (exposed for testing)
    FileIdentity,
    fileNames,
  )
where

import Control.Exception (catch, onException, throwIO)
import Control.Monad (filterM, foldM, unless, when)
import Data.Foldable (for_, traverse_)
import Data.List (isPrefixOf, tails)
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import GHC.IO.Exception (IOException (..))
import Nix.Logger (logMessage, logWarning)
import Nix.Store.CaseSensitive (volumeCaseHack)
import Nix.Store.DB (PathRegistration (..), isValidPath, linksDirName, queryAllValidPaths, registerPaths)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Handle (AutoOptimise (..), Store (..))
import Nix.Store.Lock (withPathLock)
import Nix.Store.Metadata (whileEntriesChange)
import Nix.Store.Path (StoreDir (..), StorePath, storePathFromBaseName, storePathToFilePath)
import Nix.Store.Size (renderSize)
import Nix.Store.Tree (removeTree)
import Nix.Store.Upstream (UpstreamHazard (..), upstreamManagedRefusal)
import qualified NovaCache.Base32 as Base32
import NovaCache.Hash (NixHash (..))
import qualified System.Directory as Dir
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Error (isDoesNotExistError)
import qualified System.Info
import System.Random (randomIO)

#if defined(mingw32_HOST_OS)

import Control.Exception (try)
import Data.Bits (shiftL, (.&.), (.|.))
import Data.Void (absurd)
import Nix.Store.Node (NodeFailure, NodeInfo (..), accessDelete, accessReadAttributes, accessWriteAttributes, attributeReadOnly, errorAccessDenied, errorAlreadyExists, errorDiskFull, errorSharingViolation, errorTooManyLinks, failNode, linkNode, nodeIdentity, nodeInfo, nodeSize, tryReplaceNode, withNodeAtAs)
import Nix.Store.TreeWalk (TreeKind (..), kindOfAttributes)
import System.Win32.Types (ErrCode)

#else

import Data.Bits ((.&.))
import Foreign.C.Error (Errno (..), eEXIST, eMLINK, eNOENT, eNOSPC)
import System.Posix.Files (FileStatus, createLink, deviceID, fileBlocks, fileID, fileMode, fileSize, getFileStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, linkCount, ownerWriteMode, rename)

#endif

-- ---------------------------------------------------------------------------
-- The links directory
-- ---------------------------------------------------------------------------

-- | A store's links directory: 'linksDirName' in its directory.
linksDirectory :: StoreDir -> FilePath
linksDirectory dir = unStoreDir dir </> linksDirName

-- | The name of the links directory's entry for a file, given the
-- SHA-256 of the file's NAR: the hash in nix-base32, with no algorithm
-- before it, as upstream names it.
linkName :: NixHash -> FilePath
linkName (NixHash digest) = T.unpack (Base32.encode digest)

-- ---------------------------------------------------------------------------
-- Messages
-- ---------------------------------------------------------------------------

-- | A path as upstream's optimisation shows one: between double quotes,
-- with nothing inside escaped.
quoted :: FilePath -> Text
quoted path = "\"" <> T.pack path <> "\""

-- | Upstream's warning for a file in the store its owner may write.
writableFileWarning :: FilePath -> Text
writableFileWarning path = "skipping suspicious writable file '" <> quoted path <> "'"

-- | Upstream's two warnings for an entry of the links directory whose
-- size is not its content's.
corruptedLinkWarnings :: FilePath -> [Text]
corruptedLinkWarnings link =
  [ "removing corrupted link " <> quoted link,
    "There may be more corrupted paths.\nYou should run `nix-store --verify --check-contents --repair` to fix them all"
  ]

-- | Upstream's line for a file whose entry cannot be made for want of
-- room, which leaves that file as it is, ending with the system's words
-- for the failure.
noRoomMessage :: FilePath -> FilePath -> IOException -> Text
noRoomMessage link path failure = "cannot link " <> quoted link <> " to '" <> quoted path <> "': " <> T.pack (ioe_description failure)

-- | Upstream's words for a link it fails to make, before the two paths.
creatingLink :: Text
creatingLink = "creating hard link from"

-- | Upstream's line for a content that has as many names as its volume
-- allows.
maximumLinksMessage :: FilePath -> Text
maximumLinksMessage link = quoted link <> " has maximum number of links"

-- | The warning for a file another process holds open, which Windows does
-- not let a link replace, and which a later optimisation links.
inUseWarning :: FilePath -> Text
inUseWarning path = "cannot replace " <> quoted path <> " by a link while another process holds it open; a later optimisation links it"

-- | Upstream's line before a collection removes the links no path uses.
deletingUnusedLinksMessage :: Text
deletingUnusedLinksMessage = "deleting unused links..."

-- | Upstream's line for what the links save, given the bytes.
savingMessage :: Integer -> Text
savingMessage bytes = "note: hard linking is currently saving " <> renderSize bytes

-- | Upstream's summary of an optimisation of the store.
optimiseSummaryLine :: OptimiseStats -> Text
optimiseSummaryLine stats =
  renderSize (osBytesFreed stats) <> " freed by hard-linking " <> T.pack (show (osFilesLinked stats)) <> " files"

-- ---------------------------------------------------------------------------
-- Optimising
-- ---------------------------------------------------------------------------

-- | What an optimisation did: how many files it replaced by a link to an
-- identical one, and the bytes those files held, which the store keeps
-- once now.
data OptimiseStats = OptimiseStats
  { -- | The files replaced by a link.
    osFilesLinked :: !Integer,
    -- | The bytes those files held.
    osBytesFreed :: !Integer
  }
  deriving (Eq, Show)

instance Semigroup OptimiseStats where
  OptimiseStats files bytes <> OptimiseStats moreFiles moreBytes = OptimiseStats (files + moreFiles) (bytes + moreBytes)

instance Monoid OptimiseStats where
  mempty = OptimiseStats 0 0

-- | Where an optimisation has got to: the files the links directory holds,
-- which are linked already, and what it has done.
data Progress = Progress !(Set FileIdentity) !OptimiseStats

-- | Optimise every valid path of the store ('optimisePath'), and say what
-- that freed with upstream's line to the handle's logger, and answer it.
-- Each path is walked where the store keeps it, by its name in the store's
-- directory, as upstream walks each valid path in its real store
-- directory: a row of the database names its path under the directory the
-- store was opened at when it was registered ("Nix.Store.DB"), which may
-- be another spelling of the store's directory or one the store was moved
-- from.  The paths are walked once each, in the order of their names, as
-- upstream walks its set of them, and a row that names no store path fails
-- the optimisation before anything is linked, as upstream's reading of the
-- valid paths fails.  The handle keeps a collection from running
-- meanwhile, as its lease or, for a daemon's, the gate a write holds keeps
-- one off, so no path goes while it is linked.  A store directory upstream
-- Nix's database also manages is refused before anything is read
-- ('upstreamManagedRefusal'): the paths upstream registers have no row
-- here, so none of them would be optimised, and the answer is the
-- refusal's words.
optimiseStore :: Store -> IO (Either Text OptimiseStats)
optimiseStore store = upstreamManagedRefusal SkipsUpstreamPaths (stDir store) >>= maybe (Right <$> optimised) (pure . Left)
  where
    optimised = do
      rows <- queryAllValidPaths (stDB store)
      paths <- either (ioError . userError . T.unpack) (pure . Set.toAscList . Set.fromList) (traverse rowPath rows)
      linked <- linkedFiles (stDir store)
      Progress _ stats <- foldM (\progress path -> optimiseTree store progress (storePathToFilePath (stDir store) path)) (Progress linked mempty) paths
      logMessage (stLogger store) (optimiseSummaryLine stats)
      pure stats

-- | The store path a row of the database names, by the last component of
-- the row, whatever directory it spells before it.
rowPath :: Text -> Either Text StorePath
rowPath row = storePathFromBaseName (T.pack (takeFileName (T.unpack row)))

-- | Optimise one path of the store, given its tree's path, as each path
-- added is ('optimiseAdded'): its files are linked to the identical files
-- the store holds, none taken to be linked already, and the answer is what
-- that freed.
optimisePath :: Store -> FilePath -> IO OptimiseStats
optimisePath store path = do
  Progress _ stats <- optimiseTree store (Progress Set.empty mempty) path
  pure stats

-- | Register paths whose trees the store holds ('registerPaths'), and then,
-- where the store optimises what it adds, optimise each that was not
-- valid before ('optimiseAdded').
registerAdded :: Store -> [PathRegistration] -> IO ()
registerAdded store registrations = do
  added <- notYetValid store registrations
  registerPaths (stDB store) registrations
  optimiseAdded store added

-- | 'registerAdded' for what an evaluation made, whose locks the caller does
-- not hold: the paths it wrote and its derivations, registered together, as
-- either may reference the other.
--
-- Each path it wrote is optimised under its lock.  A process that asked
-- whether the path is valid before it was registered reads the tree and makes
-- it canonical under that lock, which would refuse a link made in one of its
-- directories at that moment, and so would another process that links the same
-- files.  A caller that holds a path's lock calls 'registerAdded', as the lock
-- cannot be taken twice.
--
-- A derivation is optimised without its lock.  It is one file, written with no
-- lock, in the store's own directory, which stays open to changes, so the lock
-- would guard nothing, and its file, which stays in the store, would lie beside
-- each derivation of a package set.
registerReleased :: Store -> [PathRegistration] -> [PathRegistration] -> IO ()
registerReleased store written derivations = do
  addedPaths <- notYetValid store written
  addedDerivations <- notYetValid store derivations
  registerPaths (stDB store) (written <> derivations)
  for_ addedPaths $ \path -> withPathLock (stLogger store) (stDir store) path (const (optimiseAdded store [path]))
  optimiseAdded store addedDerivations

-- | The paths of the registrations given that are not valid, which a
-- registration of them adds, where the store optimises what it adds, and
-- none where it does not, which asks the database nothing.
notYetValid :: Store -> [PathRegistration] -> IO [StorePath]
notYetValid store registrations = case stAutoOptimise store of
  LeavesAdded -> pure []
  OptimisesAdded -> filterM (fmap not . isValidPath (stDB store)) (map prPath registrations)

-- | Optimise each path given ('optimisePath') where the store optimises
-- what it adds, and none where it does not.
optimiseAdded :: Store -> [StorePath] -> IO ()
optimiseAdded store paths = case stAutoOptimise store of
  LeavesAdded -> pure ()
  OptimisesAdded -> traverse_ (optimisePath store . storePathToFilePath (stDir store)) paths

-- | Whether a path lies inside an application bundle's @Contents@, which
-- upstream does not link on macOS: its pattern @\\.app/Contents/.+$@ is
-- found in the path, @.app/Contents/@ followed by at least one character,
-- none of them a line feed or a carriage return, to the end.
inAppBundle :: FilePath -> Bool
inAppBundle path = any bundled (tails path)
  where
    marker = ".app/Contents/"
    bundled rest = marker `isPrefixOf` rest && endsLine (drop (length marker) rest)
    endsLine after = not (null after) && all (`notElem` ("\n\r" :: String)) after

-- | Whether this system's application bundles keep some of their files
-- from being linked, as macOS's do.
bundlesRefuseLinks :: Bool
bundlesRefuseLinks = System.Info.os == "darwin"

-- | Whether this system links a symlink, where a hard link to one is the
-- link itself: on Linux.  macOS's @link@ follows a symlink, and a Windows
-- link is a reparse point.
linksSymlinks :: Bool
linksSymlinks = System.Info.os == "linux"

-- | Optimise the tree at a path, from the progress given, and answer the
-- progress after it.
optimiseTree :: Store -> Progress -> FilePath -> IO Progress
optimiseTree store progress path = do
  status <- nodeStatus path
  optimiseNode store progress path status

-- | Optimise one node, read already, as upstream's optimisation visits it.
optimiseNode :: Store -> Progress -> FilePath -> NodeStatus -> IO Progress
optimiseNode store progress@(Progress linked _) path status
  | bundlesRefuseLinks && inAppBundle path = pure progress
  | otherwise = case nsKind status of
      DirectoryNode -> do
        names <- Dir.listDirectory path
        foldM visit progress names
      RegularNode
        | nsOwnerWrites status -> progress <$ logWarning (stLogger store) (writableFileWarning path)
        | otherwise -> linkedOnce
      SymlinkNode
        | linksSymlinks -> linkedOnce
      _ -> pure progress
  where
    -- An entry of a directory whose file the links directory held when the
    -- directory was listed is passed over, as upstream's listing leaves it
    -- out; one whose file an earlier entry's link adds to it is visited,
    -- and linked where it is that file's last name in the store.
    visit before name = do
      let child = path </> name
      childStatus <- nodeStatus child
      if Set.member (nsIdentity childStatus) linked
        then pure before
        else optimiseNode store before child childStatus
    linkedOnce
      | nsNames status > 1 && Set.member (nsIdentity status) linked = pure progress
      | otherwise = linkFile store progress path status

-- | Link a file to its content's entry in the links directory, making the
-- entry where there is none.
linkFile :: Store -> Progress -> FilePath -> NodeStatus -> IO Progress
linkFile store (Progress linked stats) path status = do
  hash <- ExecBit.narHashOfPath (volumeCaseHack (stCaseSensitivity store)) path
  let link = linksDirectory (stDir store) </> linkName hash
  existing <- maybeNodeStatus link
  unless (all (holdsAlike status) existing) $ do
    traverse_ (logWarning (stLogger store)) (corruptedLinkWarnings link)
    removeTree link
  present <- isPresent link
  entered <-
    if present
      then pure (Just linked)
      else
        makeLink path link >>= \case
          Right () -> pure (Just (Set.insert (nsIdentity status) linked))
          Left (Refused NameTaken _) -> pure (Just linked)
          Left (Refused NoRoom failure) -> Nothing <$ logMessage (stLogger store) (noRoomMessage link path failure)
          Left refused -> refusedName creatingLink link path refused
  case entered of
    Nothing -> pure (Progress linked stats)
    Just known ->
      maybeNodeStatus link >>= \case
        -- A collection may remove the entry once it is looked for, and a
        -- later optimisation links the file.
        Nothing -> pure (Progress known stats)
        Just entry
          | nsIdentity entry == nsIdentity status -> pure (Progress known stats)
          -- Another process may make the entry once it is looked for.
          | holdsAlike status entry -> replaceByLink store (Progress known stats) path status link
          | otherwise -> pure (Progress known stats)

-- | Whether an entry of the links directory holds what a file to be linked
-- to it does, as far as its node tells without reading it: its size is the
-- file's, which is what upstream compares, and it is a node of the file's
-- kind, as a name of the file must be.  The NAR an entry is named by says
-- whether the file is executable, so an executable file and a plain one
-- never share an entry: the flag is the file's on every platform, its mode
-- or on Windows its stream, and every name of the file has it.
holdsAlike :: NodeStatus -> NodeStatus -> Bool
holdsAlike status entry = nsSize entry == nsSize status && nsKind entry == nsKind status

-- | Replace a file by a new name of its content's entry, made under a
-- temporary name in the store's directory and renamed over the file, with
-- the file's directory open for the change, unless it is the store's own.
replaceByLink :: Store -> Progress -> FilePath -> NodeStatus -> FilePath -> IO Progress
replaceByLink store progress@(Progress linked stats) path status link = changing $ do
  temporary <- temporaryLinkPath (stDir store)
  makeLink link temporary >>= \case
    Left (Refused TooManyNames _) -> progress <$ when (nsSize status > 0) (logMessage (stLogger store) (maximumLinksMessage link))
    -- A collection removed the entry since it was looked at.
    Left (Refused SourceGone _) -> pure progress
    Left refused -> refusedName creatingLink link temporary refused
    Right () ->
      renameOver temporary path `onException` removeTree temporary >>= \case
        Right () -> pure (Progress (Set.insert (nsIdentity status) linked) (stats <> OptimiseStats 1 (nsSize status)))
        Left refused@(Refused refusal _) -> do
          removeTree temporary
          case refusal of
            -- A volume that counts the names a rename makes for a moment
            -- can refuse it where the link was let through.
            TooManyNames -> pure progress
            InUse -> progress <$ logWarning (stLogger store) (inUseWarning path)
            _ -> refusedName "renaming" temporary path refused
  where
    directory = takeDirectory path
    changing
      | directory == unStoreDir (stDir store) = id
      | otherwise = whileEntriesChange directory

-- | A name for a temporary link in the store's directory, which no other
-- process picks: upstream's prefix with a random number.
temporaryLinkPath :: StoreDir -> IO FilePath
temporaryLinkPath dir = do
  number <- randomIO :: IO Word64
  pure (unStoreDir dir </> ".tmp-link-" <> show number)

-- | Whether anything is at a path, a link that leads nowhere included.
isPresent :: FilePath -> IO Bool
isPresent path = isJust <$> maybeNodeStatus path

-- | What is at a path, read without following a link, or nothing.
maybeNodeStatus :: FilePath -> IO (Maybe NodeStatus)
maybeNodeStatus path = (Just <$> nodeStatus path) `catch` absent
  where
    absent :: IOException -> IO (Maybe NodeStatus)
    absent failure
      | isDoesNotExistError failure = pure Nothing
      | otherwise = throwIO failure

-- | Why a new name could not be given to a file, as far as the walk tells
-- one refusal from another.
data LinkRefusal
  = -- | Something has the name.
    NameTaken
  | -- | The file has as many names as its volume allows.
    TooManyNames
  | -- | The volume has no room for the name.
    NoRoom
  | -- | The file is gone.
    SourceGone
  | -- | Another process holds the file a rename would replace open, which
    -- on Windows keeps it from being replaced.
    InUse
  | -- | Anything else.
    OtherRefusal
  deriving (Eq, Show)

-- | A refused name: why, and the failure the system raised for it, whose
-- words end upstream's report of a refusal it does not expect.
data Refused = Refused !LinkRefusal !IOException

-- | Fail as upstream fails for a link or a rename it does not expect to be
-- refused: its words for what was asked, the two paths in its order, and
-- the system's words for why.
refusedName :: Text -> FilePath -> FilePath -> Refused -> IO a
refusedName asked from to (Refused _ failure) =
  ioError (userError (T.unpack (asked <> " " <> quoted from <> " to " <> quoted to <> ": " <> T.pack (ioe_description failure))))

-- ---------------------------------------------------------------------------
-- Links no path uses
-- ---------------------------------------------------------------------------

-- | Remove each entry of the links directory whose file has no other name,
-- which no path of the store uses, with upstream's lines, and say what
-- the links save: the bytes of the names beyond the first of each file
-- that has others, less the entries' own files and the directory's own
-- blocks (none on Windows, whose directories report no blocks).  A
-- collection runs this as it ends, once it has deleted what it deletes,
-- under the collector lock, so no optimisation adds a name meanwhile.
-- The bytes freed are not counted here: a file's removal counted them,
-- for a file with two names, as freed ('Nix.Store.TreeWalk.freesBytes').
deleteUnusedLinks :: Store -> IO ()
deleteUnusedLinks store = do
  logMessage (stLogger store) deletingUnusedLinksMessage
  names <- Dir.listDirectory links
  (actual, unshared) <- foldM visit (0, 0) names
  overhead <- directoryBlocksBytes links
  logMessage (stLogger store) (savingMessage (unshared - actual - overhead))
  where
    links = linksDirectory (stDir store)
    visit (!actual, !unshared) name = do
      let entry = links </> name
      status <- nodeStatus entry
      if nsNames status /= 1
        then pure (actual + nsSize status, unshared + (nsNames status - 1) * nsSize status)
        else (actual, unshared) <$ removeTree entry

-- ---------------------------------------------------------------------------
-- Nodes
-- ---------------------------------------------------------------------------

-- | Which file a node is, for as long as it exists: on POSIX its device
-- and inode numbers, on Windows its volume's serial number and its 128-bit
-- file ID.
data FileIdentity = FileIdentity !Integer !Integer
  deriving (Eq, Ord, Show)

-- | What a node is to an optimisation.
data NodeKind = RegularNode | DirectoryNode | SymlinkNode | OtherNode
  deriving (Eq, Show)

-- | What an optimisation reads of a node, without following a link.
data NodeStatus = NodeStatus
  { nsKind :: !NodeKind,
    nsIdentity :: !FileIdentity,
    -- | How many names the file has.
    nsNames :: !Integer,
    -- | Its size in bytes.
    nsSize :: !Integer,
    -- | Whether its owner may write it: on Windows, whether it lacks the
    -- read-only attribute.
    nsOwnerWrites :: !Bool
  }

-- | Which file a name is, read without following a link, and how many
-- names that file has.
fileNames :: FilePath -> IO (FileIdentity, Integer)
fileNames path = (\status -> (nsIdentity status, nsNames status)) <$> nodeStatus path

-- | Read a node without following a link.  A node that is not there fails
-- with an 'IOException' that 'isDoesNotExistError' recognises.
nodeStatus :: FilePath -> IO NodeStatus

-- | Give a file another name, which nothing may have.
makeLink :: FilePath -> FilePath -> IO (Either Refused ())

-- | Rename a file over another in one step.
renameOver :: FilePath -> FilePath -> IO (Either Refused ())

-- | The bytes a directory's own blocks take.
directoryBlocksBytes :: FilePath -> IO Integer

#if defined(mingw32_HOST_OS)

nodeStatus path = withNodeAtAs accessReadAttributes path $ \node -> do
  info <- nodeInfo path node
  (volume, low, high) <- nodeIdentity path node
  let kind = case kindOfAttributes (niAttributes info) of
        TreeFile -> RegularNode
        TreeDirectory -> DirectoryNode
        TreeLink -> SymlinkNode
  size <- if kind == RegularNode then toInteger <$> nodeSize path node else pure 0
  pure
    NodeStatus
      { nsKind = kind,
        nsIdentity = FileIdentity (toInteger volume) (toInteger high `shiftL` 64 .|. toInteger low),
        nsNames = toInteger (niNames info),
        nsSize = size,
        nsOwnerWrites = niAttributes info .&. attributeReadOnly == 0
      }

makeLink existing new =
  opened `catch` gone
  where
    opened =
      withNodeAtAs accessWriteAttributes existing $ \file ->
        withNodeAtAs accessReadAttributes (takeDirectory new) $ \directory ->
          linkNode file directory (takeFileName new) >>= either (refusedAs existing linkRefusal) (pure . Right)
    linkRefusal code
      | code == errorAlreadyExists = NameTaken
      | code == errorTooManyLinks = TooManyNames
      | code == errorDiskFull = NoRoom
      | otherwise = OtherRefusal
    gone failure
      | isDoesNotExistError failure = pure (Left (Refused SourceGone failure))
      | otherwise = throwIO failure

-- A file another process holds open without sharing delete access, or has
-- mapped as a program or a library it runs, refuses to be replaced, and
-- where the volume has only the plain rename, so does one any other handle
-- holds open.  The file replaced is read-only, as every file of a valid
-- path is, which the replacement handles ('tryReplaceNode').
renameOver from to =
  withNodeAtAs accessDelete from $ \file ->
    withNodeAtAs accessReadAttributes (takeDirectory to) $ \directory ->
      tryReplaceNode to file directory (takeFileName to) >>= either (refusedAs from renameRefusal) (pure . Right)
  where
    renameRefusal code
      | code == errorSharingViolation || code == errorAccessDenied = InUse
      | code == errorTooManyLinks = TooManyNames
      | otherwise = OtherRefusal

-- | A refusal of the kind its code says, with the failure 'failNode'
-- raises for it, naming the path.
refusedAs :: FilePath -> (ErrCode -> LinkRefusal) -> NodeFailure -> IO (Either Refused a)
refusedAs path kind failure@(_, code) = Left . Refused (kind code) . either id absurd <$> try (failNode path failure)

directoryBlocksBytes _ = pure 0

#else

nodeStatus path = statusOf <$> getSymbolicLinkStatus path

-- | What an optimisation reads of a node's @lstat@.
statusOf :: FileStatus -> NodeStatus
statusOf status =
  NodeStatus
    { nsKind = kind,
      nsIdentity = FileIdentity (toInteger (deviceID status)) (toInteger (fileID status)),
      nsNames = toInteger (linkCount status),
      nsSize = toInteger (fileSize status),
      nsOwnerWrites = fileMode status .&. ownerWriteMode /= 0
    }
  where
    kind
      | isRegularFile status = RegularNode
      | isDirectory status = DirectoryNode
      | isSymbolicLink status = SymlinkNode
      | otherwise = OtherNode

makeLink existing new = refusedBy (createLink existing new)

renameOver from to = refusedBy (rename from to)

-- | Run a call that makes a name, and answer how it was refused, by the
-- error number it failed with, and the failure it raised.
refusedBy :: IO () -> IO (Either Refused ())
refusedBy call = (Right () <$ call) `catch` (pure . Left . refused)
  where
    refused failure = Refused (maybe OtherRefusal (refusalOf . Errno) (ioe_errno failure)) failure
    refusalOf errno
      | errno == eEXIST = NameTaken
      | errno == eMLINK = TooManyNames
      | errno == eNOSPC = NoRoom
      | errno == eNOENT = SourceGone
      | otherwise = OtherRefusal

directoryBlocksBytes path = maybe 0 ((* 512) . toInteger) . fileBlocks <$> getFileStatus path

#endif

-- ---------------------------------------------------------------------------
-- The files the links directory holds
-- ---------------------------------------------------------------------------

-- | The identity of every file the links directory holds, which an
-- optimisation of the whole store passes over as linked already.
linkedFiles :: StoreDir -> IO (Set FileIdentity)
linkedFiles dir = do
  names <- Dir.listDirectory links
  Set.fromList <$> traverse (fmap nsIdentity . nodeStatus . (links </>)) names
  where
    links = linksDirectory dir
