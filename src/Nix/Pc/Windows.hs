{-# LANGUAGE LambdaCase #-}

-- | The PC of the signed-in user, as "Nix.Pc.Run" looks at it and changes it,
-- and the folder in which nova-nix keeps what it records of it.
--
-- == Files
--
-- A file is reached from the profile folder a name at a time, each folder on
-- the way opened by its name in the one before.  A link on the way or at the
-- end, a junction or a file that a cloud service keeps among them, is refused
-- by name: what is behind it is not the profile's own.  A file of the user's
-- is kept by a second name in nova-nix's folder, which the file system has to
-- allow: both on one volume, and that one NTFS.  Its access list, its streams
-- and the times it was made and written belong to the file and not to a name,
-- so they are there again when it is.  The time it was last read may be
-- nova-nix's, which reads it.
--
-- A new file is written in nova-nix's folder and renamed to its path, so that
-- a run that is stopped leaves no part of a file in the user's folders.  It
-- has the access list of nova-nix's folder, and not that of the folder it goes
-- in, which can be a stricter one.
--
-- == What is on the disk before what
--
-- A new file's bytes are flushed before it is renamed.  Each rename, link and
-- deletion is made through a handle by which NTFS puts it on the disk before
-- the call returns.  So what a function of 'pcMachine' does to a file, the
-- record among them, is on the disk when it returns.  What is set in the
-- registry is there once 'flushRegistry' returns.
--
-- Windows only: the module is built on Windows alone.
module Nix.Pc.Windows
  ( -- * The user's PC
    PcPlaces (..),
    userPlaces,
    keptAt,
    Pc,
    withPc,
    pcMachine,
    withPcSession,

    -- * What is recorded of it
    readRecord,
    readRecordBelow,
    recordFileLimit,
    saveContents,
    savePlan,
    readSavedPlan,

    -- * What keeps the packages of its generations
    packagesAt,
    freePackages,
    keepsPackages,

    -- * Removing what is recorded
    removeRecord,
  )
where

import Control.Exception (onException, tryJust)
import Control.Monad (guard, join, unless, void, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.Bifunctor (bimap, first)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.Either (fromRight, isLeft)
import Data.Foldable (traverse_)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word64)
import Foreign.Ptr (nullPtr)
import Nix.ErrorText (ioFailureMessage)
import Nix.Hash (sha256Hex)
import Nix.Json (Json, parseJsonBytes, renderJson)
import Nix.Pc (Session (..))
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Pc.Plan (Plan)
import Nix.Pc.ProfilePath (ProfilePath, pathNames, recordedPath)
import Nix.Pc.Record (planJson, readRecordedPlan, readState, stateJson)
import Nix.Pc.Registry (keyPath, mouseArea, mouseMotion, placeKey, placeName)
import Nix.Pc.Run (KeptAs (..), Machine (..), Purpose (..))
import Nix.Pc.State (Container (..), ContentHash (..), KeptName (..), State (..), emptyState, holdsSettings)
import Nix.Pc.Win32 (flushUserRegistry, keyThere, makeKey, readValue, removeEmptyKey, removeValue, setMouse, tellSettingsChanged, writeValue)
import Nix.Profile.Generation (GenerationNumber (..), currentEpochSeconds)
import Nix.Store.Access (errorFileNotFound, errorPathNotFound)
import Nix.Store.Node (Node (..), NodeFailure, NodeInfo (..), accessDelete, accessListDirectory, accessReadAttributes, accessReadData, accessSynchronize, accessWriteAttributes, accessWriteData, deleteNode, failNode, linkNode, nodeBytes, nodeBytesWithin, nodeChildren, nodeIdentity, nodeInfo, tryReplaceNode, withCreatedDirectory, withDurableEntry, withNewDurableFile, withNodeAtAs, writeNodeBytes)
import Nix.Store.Path (StoreDir)
import Nix.Store.TreeWalk (TreeKind (..), kindOfAttributes)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removeDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (getEnvironment, lookupEnv)
import System.FileLock (SharedExclusive (..), withTryFileLock)
import System.FilePath (equalFilePath, (</>))
import System.IO.Error (isDoesNotExistError, tryIOError)
import System.Win32.File (flushFileBuffers, getFileAttributes)
import System.Win32.Info (getUserName)
import System.Win32.Shell (cSIDL_LOCAL_APPDATA, cSIDL_PROFILE, sHGFP_TYPE_CURRENT, sHGetFolderPath)

-- ---------------------------------------------------------------------------
-- The user's PC
-- ---------------------------------------------------------------------------

-- | Where the settings of a PC are.
data PcPlaces = PcPlaces
  { -- | The folder that the paths of a plan's files start from.
    profileFolder :: !FilePath,
    -- | The folder of what nova-nix records and keeps.
    recordFolder :: !FilePath,
    -- | What comes before the path of each registry key: nothing, or a key of
    -- a test's own with a backslash after it.
    keyPrefix :: !Text
  }

-- | Where the signed-in user's settings are, or why they are not set from
-- here.  Windows finds the AppData folders, but not the profile folder, by the
-- variable @USERPROFILE@.  Where that names another folder, the record would
-- be another one of the same settings.
userPlaces :: IO (Either Text PcPlaces)
userPlaces = do
  profile <- known cSIDL_PROFILE
  variable <- lookupEnv "USERPROFILE"
  same <- maybe (pure True) (\named -> equalFilePath <$> canonicalizePath named <*> canonicalizePath profile) variable
  if same
    then do
      local <- known cSIDL_LOCAL_APPDATA
      pure (Right (PcPlaces profile (recordBelow local) T.empty))
    else
      pure . Left $
        "the variable USERPROFILE does not name your profile folder, " <> T.pack profile <> ", and what nova-nix keeps for you is found by it; set it to that folder, or run nova-nix pc in a new window"
  where
    known folder = sHGetFolderPath nullPtr folder nullPtr sHGFP_TYPE_CURRENT

-- | The folder of what nova-nix records and keeps of a user's PC, given their
-- Local AppData folder.
recordBelow :: FilePath -> FilePath
recordBelow local = local </> "nova-nix" </> "pc"

-- | A PC that no other run of nova-nix changes meanwhile, with its profile
-- folder open.
data Pc = Pc
  { pcPlaces :: !PcPlaces,
    pcProfile :: !Node,
    -- | Whether nova-nix's folder was there as the run began, so that the run
    -- holds its lock.
    pcRecorded :: !Bool
  }

-- | Run an action on a PC, or answer that another run is at work on it.  Only
-- a run that is to change the PC makes nova-nix's folder, and where there is
-- none, no other run is.
withPc :: Purpose -> PcPlaces -> (Pc -> IO a) -> IO (Maybe a)
withPc purpose places action = do
  begun <- isThere (recordFolder places)
  when (purpose == ToChange || purpose == ToGoBack && begun) $
    traverse_ (createDirectoryIfMissing True . (recordFolder places </>)) [originalsName, contentsName, plansName]
  let there = begun || purpose == ToChange
  record <- canonicalizePath (recordFolder places)
  profile <- canonicalizePath (profileFolder places)
  let onPc = withFolder profile (\node -> action (Pc places {recordFolder = record} node there))
  if there
    then withTryFileLock (record </> lockName) Exclusive $ \_ -> do
      -- What a run that was stopped as it wrote a new file left.
      left <- doesFileExist (record </> stagedName)
      when (left && purpose /= ToLook) (removeFile (record </> stagedName))
      onPc
    else Just <$> onPc

-- | One of nova-nix's folders.
ownFolder :: Pc -> FilePath -> FilePath
ownFolder pc name = recordFolder (pcPlaces pc) </> name

-- | Where a name keeps a file of the user's.
keptAt :: Pc -> KeptName -> FilePath
keptAt pc (KeptName name) = ownFolder pc originalsName </> T.unpack name

-- | The names in nova-nix's folder: the files that are kept, the contents of
-- those a plan sets, the plans of the generations, the files that keep the
-- generations' packages, the record, the lock, and a new file until it is
-- renamed.
originalsName, contentsName, plansName, packagesName, recordName, lockName, stagedName :: FilePath
originalsName = "originals"
contentsName = "contents"
plansName = "generations"
packagesName = "packages"
recordName = "state.json"
lockName = "lock"
stagedName = "new"

-- | What a run does to the PC.
pcMachine :: Pc -> Machine IO
pcMachine pc =
  Machine
    { fileAt = \path -> atFile pc path readAccess contentsOf,
      placeFile = \contents path -> do
        bytes <- keptContents pc contents
        inFolderOf pc path (\folder name -> effect (replaceEntry pc folder name bytes)),
      deleteFile = \path -> found =<< atFile pc path deleteAccess delete,
      keepFile = \path kept ->
        found =<< atFile pc path linkAccess (\name file -> effect (withFolder originals (\folder -> linkNode file folder (keptName kept)) >>= orFail name)),
      contentsUnder = \kept -> atKept kept readAccess contentsOf,
      keptFile = \kept path -> do
        keeps <- atKept kept accessReadAttributes identityOf
        there <- atFile pc path accessReadAttributes identityOf
        pure (maybe KeepsNothing (\file -> if Just file == there then KeepsSameFile else KeepsAnother) keeps),
      returnFile = \kept path ->
        found =<< atKept kept deleteAccess (\_ file -> inFolderOf pc path (\folder name -> effect (tryReplaceNode name file folder name >>= orFail name))),
      dropKept = \kept -> found =<< atKept kept deleteAccess delete,
      valueAt = effect . valueOf,
      setValue = \place -> effect . maybe (removeValue (keyAt (placeKey place)) (nameAt place)) (writeValue (keyAt (placeKey place)) (nameAt place)),
      variablesNow = Map.fromList . map (bimap (AnyCase . T.pack) T.pack) <$> getEnvironment,
      flushRegistry = effect flushUserRegistry,
      containerThere = \case
        KeyContainer key -> effect (keyThere (keyAt key))
        FolderContainer path -> isJust . join <$> withFolderOf pc path (\folder name -> onEntry folder name accessReadAttributes isFolder),
      makeContainer = \case
        KeyContainer key -> effect (makeKey (keyAt key))
        FolderContainer path -> inFolderOf pc path $ \folder name ->
          effect (withCreatedDirectory folder name nullPtr accessReadAttributes (const (pure ())) >>= orFail name),
      removeIfEmpty = \case
        KeyContainer key -> effect (removeEmptyKey (keyAt key))
        FolderContainer path -> void (withFolderOf pc path (\folder name -> onEntry folder name removeAccess deleteEmpty)),
      writeState = effect . writeRecord pc,
      announce = traverse_ $ \area -> do
        when (area == mouseArea) (mouseMotion valueOf >>= setMouse)
        tellSettingsChanged (T.unpack area)
    }
  where
    keyAt key = T.unpack (keyPrefix (pcPlaces pc) <> keyPath key)
    nameAt = T.unpack . anyCaseText . placeName
    valueOf place = readValue (keyAt (placeKey place)) (nameAt place)
    keptName (KeptName name) = T.unpack name
    originals = ownFolder pc originalsName
    atKept kept = onOwn originals (keptName kept)
    contentsOf name file = ContentHash . sha256Hex <$> bytesOf name file
    identityOf name file = effect (nodeIdentity name file)
    delete name file = effect (deleteNode name file)
    isFolder name entry =
      kindOf name entry >>= \case
        TreeDirectory -> pure ()
        TreeFile -> throwError (T.pack name <> " is a file, and it has to be a folder")
        TreeLink -> refuseLink name
    deleteEmpty name entry = do
      kind <- kindOf name entry
      when (kind == TreeDirectory) $ do
        entries <- effect (nodeChildren name entry)
        when (null entries) (delete name entry)

-- | What an entry is opened for: to be read, to be renamed or removed, to be
-- given another name, and, a folder, to be listed and removed.
readAccess, deleteAccess, linkAccess, removeAccess, listAccess :: Word32
readAccess = accessReadData .|. accessReadAttributes .|. accessSynchronize
deleteAccess = accessDelete .|. accessReadAttributes
linkAccess = accessWriteAttributes .|. accessReadAttributes
removeAccess = accessListDirectory .|. accessDelete .|. accessReadAttributes .|. accessSynchronize
listAccess = accessListDirectory .|. accessReadAttributes .|. accessSynchronize

-- | Run a command of @nova-nix pc@ on the settings at these places, given what
-- it is for and how it says lines to the user, or answer why it cannot run.
withPcSession :: Purpose -> PcPlaces -> ([Text] -> IO ()) -> (Session IO -> IO (Either Text a)) -> IO (Either Text a)
withPcSession purpose places tell command = do
  account <- T.pack <$> getUserName
  fromMaybe (Left "another nova-nix pc is at work on these settings") <$> withPc purpose places (command . session account)
  where
    session account pc =
      Session
        { sessionMachine = pcMachine pc,
          sessionAccount = account,
          sessionState = readRecord pc,
          sessionKeep = saveContents pc,
          sessionSavePlan = savePlan pc,
          sessionPlanOf = readSavedPlan pc,
          sessionKeptAt = T.pack . keptAt pc,
          sessionPackagesAt = packagesAt pc,
          sessionFreePackages = freePackages pc,
          sessionKeepsPackages = keepsPackages pc,
          sessionTime = currentEpochSeconds,
          sessionSay = tell
        }

-- ---------------------------------------------------------------------------
-- What is recorded of it
-- ---------------------------------------------------------------------------

-- | The record of the PC, which is empty before the first change.  It is
-- never taken to be empty while there are plans or files of the user's that it
-- was kept with: what nova-nix set would then pass for the user's own.  A run
-- without the lock takes it to be empty, whatever another run writes meanwhile.
readRecord :: Pc -> IO (Either Text State)
readRecord pc
  | pcRecorded pc = runExceptT (fromMaybe emptyState <$> inOwn folder (\node -> Just <$> readRecordIn noFileLimit node folder))
  | otherwise = pure (Right emptyState)
  where
    folder = recordFolder (pcPlaces pc)

-- | The record in a folder, given the most bytes of it that are read, and the
-- folder's node and path.  It is read through the node alone.
readRecordIn :: Word64 -> Node -> FilePath -> ExceptT Text IO State
readRecordIn limit node folder = readJsonIn limit node folder recordName readState startAnew >>= maybe unrecorded pure
  where
    unrecorded = do
      kept <- traverse holdsAny [originalsName, plansName]
      when (or kept) . throwError $
        "nova-nix's record of this PC, " <> T.pack (folder </> recordName) <> ", is gone, though nova-nix has set this PC" <> startAnew
      pure emptyState
    holdsAny name = fmap (fromMaybe False) . onEntry node name listAccess $ \known entry ->
      kindOf known entry >>= \case
        TreeDirectory -> not . null <$> effect (nodeChildren known entry)
        _ -> pure True
    startAnew =
      ". Put it back from a backup. If there is none, rename the folder "
        <> T.pack folder
        <> ": nova-nix then starts anew and takes what is set now for your own, and the files of yours that it replaced are in "
        <> T.pack originalsName
        <> " in the renamed folder. Then switch before the next nova-nix store gc, which deletes the packages that the renamed folder kept, and take the entries below the store that you no longer need out of your Path by hand"

-- | The record of another user's PC, below their profile folder, or why it
-- cannot be read, and 'Nothing' where it cannot be reached: there is none, or a
-- folder on the way cannot be opened or is a link, which is never followed.  A
-- profile folder that is a link itself has nothing in it to be reached.  It
-- takes no lock and writes nothing.
readRecordBelow :: FilePath -> IO (Maybe (Either Text State))
readRecordBelow profile =
  fromRight Nothing <$> tryIOError (withFolder profile (\node -> fromRight Nothing <$> runExceptT (reached node)))
  where
    record = recordBelow "AppData\\Local"
    reached node =
      withFolderOf (Pc (PcPlaces profile (profile </> record) T.empty) node True) (recordedPath (T.pack (record </> recordName))) $ \folder _ ->
        lift (runExceptT (readRecordIn recordFileLimit folder (profile </> record)))

writeRecord :: Pc -> State -> IO ()
writeRecord pc = replaceOwn pc (recordFolder (pcPlaces pc)) recordName . renderJson . stateJson

-- | Keep the contents of a file that a plan sets, by their hash.  Those that
-- are kept already are not written again.
saveContents :: Pc -> ByteString -> IO ContentHash
saveContents pc bytes = do
  kept <- runExceptT (keptContents pc (ContentHash hash))
  when (isLeft kept) (replaceOwn pc (ownFolder pc contentsName) (T.unpack hash) bytes)
  pure (ContentHash hash)
  where
    hash = sha256Hex bytes

-- | The contents that 'saveContents' kept.
keptContents :: Pc -> ContentHash -> ExceptT Text IO ByteString
keptContents pc (ContentHash hash) = do
  kept <- onOwn (ownFolder pc contentsName) (T.unpack hash) readAccess bytesOf
  case kept of
    Just bytes | sha256Hex bytes == hash -> pure bytes
    _ -> throwError ("the contents nova-nix kept for it, " <> hash <> ", are gone or changed")

-- | Keep the plan of a generation.  The first one comes after a record, so
-- that a plan without a record always means that the record was lost.
savePlan :: Pc -> GenerationNumber -> Plan ContentHash -> IO ()
savePlan pc number plan = do
  recorded <- doesFileExist (ownFolder pc recordName)
  unless recorded (writeRecord pc emptyState)
  replaceOwn pc (ownFolder pc plansName) (planName number) (renderJson (planJson plan))

-- | The plan that 'savePlan' kept, if there is one, for packages in a store
-- directory, or why it cannot be read.
readSavedPlan :: Pc -> StoreDir -> GenerationNumber -> IO (Either Text (Maybe (Plan ContentHash)))
readSavedPlan pc storeDir number = runExceptT (readJson (ownFolder pc plansName) (planName number) (readRecordedPlan storeDir) "")

planName :: GenerationNumber -> FilePath
planName (GenerationNumber number) = show number <> ".json"

-- | The folder of the files that keep a generation's packages from collection.
packagesAt :: Pc -> GenerationNumber -> FilePath
packagesAt pc (GenerationNumber number) = ownFolder pc packagesName </> show number

-- | Remove the files that keep the packages of all generations.
freePackages :: Pc -> IO (Either Text ())
freePackages pc = runExceptT . effect $ do
  there <- doesDirectoryExist folder
  when there (removeDirectoryRecursive folder)
  where
    folder = ownFolder pc packagesName

-- | Whether files keep the packages of a generation: the first one makes the
-- folder, and 'freePackages' removes it with them all.
keepsPackages :: Pc -> IO Bool
keepsPackages pc = doesDirectoryExist (ownFolder pc packagesName)

-- | Remove nova-nix's folder of a PC where nothing of the user's depends on
-- it: the record holds no setting and no change under way, and no file of the
-- user's is kept there.  Answers why the folder stays, if it does, and fails
-- where another run is at work.  A removal that fails raises, and can be tried
-- again.
--
-- The record goes after the rest, so that a run that is stopped here leaves a
-- folder that still reads.  The lock goes once it is given back.
removeRecord :: PcPlaces -> IO (Either Text (Maybe Text))
removeRecord places = do
  there <- isThere folder
  if there
    then withPc ToGoBack places emptyOut >>= maybe (pure (Left "another run of nova-nix pc is at work")) (fmap Right . maybe removeRest (pure . Just))
    else pure (Right Nothing)
  where
    folder = recordFolder places
    emptyOut pc =
      readRecord pc >>= \case
        Left why -> pure (Just why)
        Right state
          | holdsSettings state -> pure (Just "it records settings that nova-nix pc holds")
          | otherwise -> do
              kept <- listDirectory (ownFolder pc originalsName)
              if null kept
                then do
                  traverse_ (removeDirectoryRecursive . ownFolder pc) [contentsName, plansName]
                  packaged <- keepsPackages pc
                  when packaged (removeDirectoryRecursive (ownFolder pc packagesName))
                  removeDirectory (ownFolder pc originalsName)
                  recorded <- doesFileExist (ownFolder pc recordName)
                  when recorded (removeFile (ownFolder pc recordName))
                  pure Nothing
                else pure (Just ("its folder " <> T.pack originalsName <> " holds files of yours that nova-nix pc replaced"))
    removeRest = do
      removeFile (folder </> lockName)
      others <- listDirectory folder
      if null others
        then Nothing <$ removeDirectory folder
        else pure (Just "it holds more than nova-nix put there")

-- | The most bytes of another user's record that are read.  It is read with
-- administrator rights, and the parser goes a level deeper at each bracket, so
-- a larger one is not read, and counts as one that cannot be.
recordFileLimit :: Word64
recordFileLimit = 1024 * 1024

-- | The limit of the user's own files, which are read however large they are:
-- nothing limits what is written.
noFileLimit :: Word64
noFileLimit = maxBound

-- | Read a file of nova-nix's own, if it is there, with what to do about one
-- that holds something else.
readJson :: FilePath -> FilePath -> (Json -> Maybe a) -> Text -> ExceptT Text IO (Maybe a)
readJson folder name reading remedy = inOwn folder (\node -> readJsonIn noFileLimit node folder name reading remedy)

-- | 'readJson' in the folder of this node, of a file of at most this many
-- bytes.  A larger one is not read, and is not one of nova-nix's.
readJsonIn :: Word64 -> Node -> FilePath -> FilePath -> (Json -> Maybe a) -> Text -> ExceptT Text IO (Maybe a)
readJsonIn limit node folder name reading remedy = onEntryKnownBy (folder </> name) node name readAccess $ \path file -> do
  bytes <- effect (nodeBytesWithin limit path file) >>= maybe (throwError (unknown path)) pure
  maybe (throwError (unknown path)) pure (reading =<< either (const Nothing) Just (parseJsonBytes bytes))
  where
    unknown path = "nova-nix's own file " <> T.pack path <> " is not one that this nova-nix reads: it is damaged, or another version wrote it" <> remedy

-- ---------------------------------------------------------------------------
-- Entries of folders
-- ---------------------------------------------------------------------------

-- | An effect, with the words of the error where it fails.
effect :: IO a -> ExceptT Text IO a
effect = ExceptT . fmap (first ioFailureMessage) . tryIOError

orFail :: FilePath -> Either NodeFailure a -> IO a
orFail name = either (failNode name) pure

-- | Run an action on a folder's node.
withFolder :: FilePath -> (Node -> IO a) -> IO a
withFolder = withNodeAtAs listAccess

-- | 'onEntry' in the folder at a path, which need not be there.  The entry is
-- known by its whole path, since the user has not named it.
onOwn :: FilePath -> FilePath -> Word32 -> (FilePath -> Node -> ExceptT Text IO a) -> ExceptT Text IO (Maybe a)
onOwn path name access action = inOwn path (\folder -> onEntryKnownBy (path </> name) folder name access action)

-- | Run an action on the node of the folder at a path, which need not be
-- there.
inOwn :: FilePath -> (Node -> ExceptT Text IO (Maybe a)) -> ExceptT Text IO (Maybe a)
inOwn path action = effect (ifThere (withFolder path (runExceptT . action))) >>= maybe (pure Nothing) liftEither

-- | Whether anything is at a path.  A failure to look raises, and is not
-- taken for nothing there.
isThere :: FilePath -> IO Bool
isThere = fmap isJust . ifThere . getFileAttributes

-- | The answer of an effect on a file or folder, if that is there.
ifThere :: IO a -> IO (Maybe a)
ifThere = fmap (either (const Nothing) Just) . tryJust (guard . isDoesNotExistError)

-- | Run an action on an entry of a folder and its name, or answer that there
-- is none.  A link is opened as itself.
onEntry :: Node -> FilePath -> Word32 -> (FilePath -> Node -> ExceptT Text IO a) -> ExceptT Text IO (Maybe a)
onEntry folder name = onEntryKnownBy name folder name

-- | 'onEntry', where the action and a failure know the entry by the first
-- argument.
onEntryKnownBy :: FilePath -> Node -> FilePath -> Word32 -> (FilePath -> Node -> ExceptT Text IO a) -> ExceptT Text IO (Maybe a)
onEntryKnownBy known folder name access action = do
  opened <- effect (withDurableEntry folder name access (runExceptT . action known))
  case opened of
    Right result -> Just <$> liftEither result
    Left failure@(_, code)
      | code `elem` [errorFileNotFound, errorPathNotFound] -> pure Nothing
      | otherwise -> effect (failNode known failure)

-- | Run an action on the folder a path is in and the last name of the path,
-- or answer that the folder is not there.
withFolderOf :: Pc -> ProfilePath -> (Node -> FilePath -> ExceptT Text IO a) -> ExceptT Text IO (Maybe a)
withFolderOf pc path action = descend (pcProfile pc) (map T.unpack (NE.init names))
  where
    names = pathNames path
    descend folder above = case above of
      [] -> Just <$> action folder (T.unpack (NE.last names))
      outer : inner -> join <$> onEntry folder outer accessReadAttributes (enter inner)
    enter inner name entry =
      kindOf name entry >>= \case
        TreeDirectory -> descend entry inner
        TreeFile -> pure Nothing
        TreeLink -> refuseLink name

-- | 'withFolderOf' where the folder has to be there.
inFolderOf :: Pc -> ProfilePath -> (Node -> FilePath -> ExceptT Text IO a) -> ExceptT Text IO a
inFolderOf pc path action = withFolderOf pc path action >>= maybe (throwError "the folder it goes in is not there any more") pure

-- | Run an action on the name and the node of the file at a path, or answer
-- that there is none.
atFile :: Pc -> ProfilePath -> Word32 -> (FilePath -> Node -> ExceptT Text IO a) -> ExceptT Text IO (Maybe a)
atFile pc path access action = join <$> withFolderOf pc path (\folder name -> onEntry folder name access plain)
  where
    plain name entry =
      kindOf name entry >>= \case
        TreeFile -> action name entry
        TreeDirectory -> throwError "a folder is there"
        TreeLink -> refuseLink name

-- | What an entry that has to be there gave.
found :: Maybe a -> ExceptT Text IO a
found = maybe (throwError "it is not there any more") pure

kindOf :: FilePath -> Node -> ExceptT Text IO TreeKind
kindOf name entry = kindOfAttributes . niAttributes <$> effect (nodeInfo name entry)

refuseLink :: FilePath -> ExceptT Text IO a
refuseLink name = throwError (T.pack name <> " is a link, or is kept by a cloud service, and nova-nix changes plain files and folders alone; move it away, or put a plain one in its place")

bytesOf :: FilePath -> Node -> ExceptT Text IO ByteString
bytesOf name file = effect (nodeBytes name file)

-- | Put a new file with these bytes in a folder, in place of any of its name,
-- in one step: it is written in nova-nix's folder, flushed, and renamed.  A
-- failure names the file it was to be, since nobody knows the one it is.
replaceEntry :: Pc -> Node -> FilePath -> ByteString -> IO ()
replaceEntry pc folder name bytes = withFolder (recordFolder (pcPlaces pc)) (\record -> withNewDurableFile record stagedName newAccess place) >>= orFail name
  where
    newAccess = accessWriteData .|. deleteAccess .|. accessSynchronize
    place file@(Node handle) =
      (writeNodeBytes name file bytes *> flushFileBuffers handle *> (tryReplaceNode name file folder name >>= orFail name))
        `onException` discard file
    -- The failure that is raised is the one that left the file.
    discard file = void (tryIOError (deleteNode stagedName file))

-- | 'replaceEntry' in the folder at a path.
replaceOwn :: Pc -> FilePath -> FilePath -> ByteString -> IO ()
replaceOwn pc path name bytes = withFolder path (\folder -> replaceEntry pc folder name bytes)
