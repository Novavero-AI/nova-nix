{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | @nova-nix upgrade@: the install that nova-nix runs from, exchanged for
-- another release.
--
-- A release is downloaded, checked against the hash it lists for its archive,
-- unpacked inside the install's folder and started once, all before anything
-- of the install is touched.  The exchange itself is renames alone: each
-- entry of @bin@ by itself and every other entry whole, with the program
-- last.  Windows renames a program while it runs, but no folder that a
-- terminal is in, and a terminal is often in @bin@, so @bin@ stays where it
-- is.  Where a rename is refused, those before it are taken back, so an
-- upgrade that comes to an end of its own leaves one release or the other and
-- never a part of each.
--
-- One that is cut short from outside, by a loss of power or the end of its
-- process, can leave parts of both.  The folder a release arrives in is there
-- from before the first rename until the install is known to be whole, so an
-- upgrade that finds it puts a whole release in, whatever the version.
--
-- Beside the release, the install's folder has what an upgrade needs: the
-- lock that a second upgrade is refused by, the folder a release arrives in,
-- and the folder the old one is moved to.  Windows deletes no program that
-- runs, so an old release's program stays in the last one until an upgrade
-- finds that it has ended.
module Nix.Cli.Upgrade
  ( -- * Releases
    releaseName,
    parseRelease,
    releaseOfTag,
    archiveFor,
    listedHash,
    Wanted (..),
    wantedRelease,
    nothingToDo,
    upgradedLines,

    -- * Finding and downloading a release
    Download,
    Offer (..),
    newestRelease,
    findRelease,
    downloadRelease,

    -- * The install
    InstallFolders (..),
    Install (..),
    installOf,
    runningInstall,
    upgradable,
    ownedByUser,
    InstallState (..),
    installState,
    stateWarnings,

    -- * The exchange
    Move (..),
    RefusedMove (..),
    exchangeMoves,
    runMoves,

    -- * An upgrade
    describeUpgrade,
    Steps (..),
    installRelease,
    saysRelease,
    programSays,
    recordRelease,
    recordIn,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, catch, displayException, fromException, mask_, onException, throwIO, try, uninterruptibleMask_)
import Control.Monad (filterM, unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.Trans (lift)
import Data.Bifunctor (first)
import Data.Bits (toIntegralSized)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.Foldable (traverse_)
import Data.List (partition)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Version (Version, makeVersion, showVersion)
import Data.Void (Void)
import GHC.IO.Exception (IOException (ioe_description))
import Nix.Fetch.Archive (FetchFailure (..), unpackArchiveFile)
import Nix.Fetch.Download (DownloadSource (RemoteUrl), withUrlBodyConditional)
import Nix.Fetch.Tree (Blob, Tree (..), blobFile)
import Nix.Hash (hexToBytes, sha256Digest)
import Nix.Host (Host (..), currentHost)
import Nix.Http (Delivery (..), ETag, Provenance (..), TransferPolicy)
import Nix.Logger (Logger)
import Nix.Process (readCreateProcessWithExitCode)
import Nix.Store.EntryName (entryNamePath)
import Nix.Store.Tree (flushFile)
import System.Directory (canonicalizePath, copyFile, createDirectoryIfMissing, doesPathExist, exeExtension, getHomeDirectory, listDirectory, removePathForcibly, renamePath)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FileLock (SharedExclusive (Exclusive), withTryFileLock)
import System.FilePath (equalFilePath, takeDirectory, takeFileName, (<.>), (</>))
import System.IO.Error (isPermissionError)
import System.OsPath (decodeFS)
import System.Process (proc)
import Text.Read (readMaybe)
#if defined(mingw32_HOST_OS)
import Nix.Pc.Registry (textValue, valueText)
import Nix.Pc.Win32 (readValue, writeValue)
#else
import System.Posix.Files (fileOwner, getFileStatus, setFileMode)
import System.Posix.User (getEffectiveUserID)
#endif

-- ---------------------------------------------------------------------------
-- Releases
-- ---------------------------------------------------------------------------

-- | A release as @nova-nix --version@ prints it.
releaseName :: Version -> Text
releaseName version = "nova-nix " <> T.pack (showVersion version)

-- | The version a person names: numbers between dots, with or without the
-- @v@ that a release's tag starts with.
parseRelease :: Text -> Maybe Version
parseRelease given = makeVersion <$> traverse number (T.splitOn "." (fromMaybe given (T.stripPrefix "v" given)))
  where
    number digits
      | T.all isDigit digits = readMaybe (T.unpack digits) >>= \value -> toIntegralSized (value :: Integer)
      | otherwise = Nothing

-- | The page with every release, below which GitHub has each release's page
-- and files.
releasesUrl :: Text
releasesUrl = "https://github.com/Novavero-AI/nova-nix/releases"

-- | The release whose page a URL names, as GitHub answers a request for the
-- newest one with a redirect to its page.
releaseOfTag :: Text -> Maybe Version
releaseOfTag url = T.stripPrefix (releasesUrl <> "/tag/") url >>= parseRelease

-- | Where a file of a release is.
releaseFile :: Version -> Text -> Text
releaseFile version name = releasesUrl <> "/download/v" <> T.pack (showVersion version) <> "/" <> name

-- | The archive that holds a release for a system, by the names that
-- "System.Info" has for the system and the processor.
archiveFor :: String -> String -> Maybe Text
archiveFor os arch = case (os, arch) of
  ("mingw32", "x86_64") -> Just "nova-nix-windows-x64.zip"
  ("darwin", "aarch64") -> Just "nova-nix-macos-arm64.tar.gz"
  ("linux", "x86_64") -> Just "nova-nix-linux-x64.tar.gz"
  _ -> Nothing

-- | The SHA-256 digest that a list of hashes, as @sha256sum@ writes one, has
-- for a file: 'Nothing' unless exactly one line names the file.
listedHash :: Text -> Text -> Maybe ByteString
listedHash name list = case [digest | [digest, file] <- map T.words (T.lines list), fromMaybe file (T.stripPrefix "*" file) == name] of
  [digest] -> hexToBytes digest
  _ -> Nothing

-- | The release an upgrade goes to.
data Wanted
  = -- | The newest one, given none.
    NewestRelease !Version
  | -- | The one the command line names.
    NamedRelease !Version
  deriving (Eq, Show)

-- | The version of the release an upgrade goes to.
wantedRelease :: Wanted -> Version
wantedRelease (NewestRelease version) = version
wantedRelease (NamedRelease version) = version

-- | Why an upgrade of the release that runs has nothing to do, where it has
-- nothing.  It goes to an older release only where that is named.  The version
-- that runs says nothing of the rest of an install that is not whole, which
-- always has something to do.
nothingToDo :: InstallState -> Version -> Wanted -> Maybe Text
nothingToDo CutShort _ _ = Nothing
nothingToDo Whole running wanted = case wanted of
  NewestRelease newest
    | running == newest -> Just (releaseName running <> " is installed, and it is the newest release.")
    | running > newest -> Just (releaseName running <> " is installed, and the newest release is " <> T.pack (showVersion newest) <> ".")
  NamedRelease named
    | running == named -> Just (releaseName running <> " is installed already.")
  _ -> Nothing

-- | The newest release that has no @upgrade@ command, so that nobody is told
-- to go back with a command that is not there.
lastWithoutUpgrade :: Version
lastWithoutUpgrade = makeVersion [0, 22, 0, 0]

-- | What a finished upgrade from one release to another says.  The two are
-- the same where an install that was not whole is so again.
upgradedLines :: Version -> Version -> [Text]
upgradedLines from to
  | from == to = [releaseName to <> " is installed again, whole."]
  | otherwise =
      [ releaseName to <> " is installed in the place of " <> T.pack (showVersion from) <> ".",
        if to > lastWithoutUpgrade
          then "To go back, run: nova-nix upgrade " <> T.pack (showVersion from)
          else releaseName to <> " has no upgrade command. To come back, run the installer: " <> installerUrl
      ]

-- | Where the installer is.
installerUrl :: Text
installerUrl = "https://github.com/Novavero-AI/install-nova-nix"

-- ---------------------------------------------------------------------------
-- Finding and downloading a release
-- ---------------------------------------------------------------------------

-- | Reads what is at a URL, whole, or says why it could not.
type Download = Text -> IO (Either Text ByteString)

-- | A release that is there to be downloaded.
data Offer = Offer
  { offerRelease :: !Version,
    -- | The name of its archive for this system.
    offerArchive :: !Text,
    -- | The SHA-256 digest the release lists for the archive.
    offerDigest :: !ByteString
  }
  deriving (Eq, Show)

-- | The version of the newest release, read from the page that GitHub leads
-- to: the page itself is not read, and no API with a limit on requests is
-- asked.
newestRelease :: Logger -> TransferPolicy -> IO (Either Text Version)
newestRelease logger policy = (>>= named) <$> withUrlBodyConditional logger policy noneHeld newest (RemoteUrl newest) (const (pure ()))
  where
    newest = releasesUrl <> "/latest"
    noneHeld :: Maybe (ETag, Void)
    noneHeld = Nothing
    -- With nothing held, no answer says that it is unchanged.
    named :: Delivery Void () -> Either Text Version
    named (Delivered from ()) = maybe (Left (newest <> " led to " <> page <> ", which names no release")) Right (releaseOfTag page)
      where
        page = NE.last (pvUrls from)

-- | A release's offer of an archive.
findRelease :: Download -> Text -> Version -> IO (Either Text Offer)
findRelease download archive version = either (Left . (("cannot find " <> releaseName version <> ": ") <>)) offered <$> download (releaseFile version sums)
  where
    sums = "SHA256SUMS"
    offered list =
      maybe
        (Left (releaseFile version sums <> " does not have one hash for " <> archive))
        (Right . Offer version archive)
        (listedHash archive (TE.decodeUtf8Lenient list))

-- | A release's archive, refused unless it has the hash the release lists.
downloadRelease :: Download -> Offer -> IO (Either Text ByteString)
downloadRelease download offer = (>>= held) <$> download url
  where
    url = releaseFile (offerRelease offer) (offerArchive offer)
    held bytes
      | sha256Digest bytes == offerDigest offer = Right bytes
      | otherwise = Left (url <> " does not have the hash that the release lists for it")

-- ---------------------------------------------------------------------------
-- The install
-- ---------------------------------------------------------------------------

-- | The folders the installer puts nova-nix in, where the system has them.
data InstallFolders = InstallFolders
  { -- | For one user.
    ownFolder :: !(Maybe FilePath),
    -- | For every user of the machine.
    sharedFolder :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | How the nova-nix that runs was installed.
data Install
  = -- | By the installer for one user, in this folder.
    OwnInstall !FilePath
  | -- | By the installer for every user, in this folder.
    SharedInstall !FilePath
  | -- | In some other way, with the program at this path.
    OtherInstall !FilePath
  deriving (Eq, Show)

-- | The install that a program is of.  The paths are canonical.
installOf :: InstallFolders -> FilePath -> Install
installOf folders program
  | isIn (ownFolder folders) = OwnInstall root
  | isIn (sharedFolder folders) = SharedInstall root
  | otherwise = OtherInstall program
  where
    root = takeDirectory (takeDirectory program)
    isIn = any (\folder -> equalFilePath (folder </> programEntry) program)

-- | The install this process runs from.
runningInstall :: IO Install
runningInstall = installOf <$> folders <*> (getExecutablePath >>= canonicalizePath)
  where
    folders = case currentHost of
      WindowsHost -> InstallFolders <$> below "LOCALAPPDATA" ("Programs" </> "nova-nix") <*> below "ProgramW6432" "nova-nix"
      PosixHost -> do
        home <- getHomeDirectory
        InstallFolders <$> canonical (Just (home </> ".nova-nix")) <*> canonical (Just "/nix/var/nova-nix")
    below variable folder = lookupEnv variable >>= canonical . fmap (</> folder)
    canonical = traverse canonicalizePath

-- | The folder of an install that @nova-nix upgrade@ works on, or why it
-- leaves the install alone.
upgradable :: Install -> Either Text FilePath
upgradable = \case
  OwnInstall root -> Right root
  SharedInstall root ->
    Left ("nova-nix is installed for every user of this machine, in " <> T.pack root <> ". Run the installer again with " <> everyUser <> " to upgrade it: " <> installerUrl <> "/blob/main/docs/guides/multi-user.md")
  OtherInstall program ->
    Left (T.pack program <> " is not where the installer puts nova-nix for one user. Upgrade it the way it was installed.")
  where
    everyUser = case currentHost of
      WindowsHost -> "-Daemon"
      PosixHost -> "--daemon"

-- | Refuse an install that is not the user's who runs this.  On macOS @sudo@
-- leaves @HOME@ as it was, so root would find the user's install and leave
-- files in it that the user can neither upgrade nor remove.
ownedByUser :: FilePath -> IO (Either Text ())
#if defined(mingw32_HOST_OS)
ownedByUser _ = pure (Right ())
#else
ownedByUser root = verdict . fileOwner <$> getFileStatus root <*> getEffectiveUserID
  where
    verdict owner user
      | owner == user = Right ()
      | otherwise = Left (T.pack root <> " belongs to uid " <> T.pack (show owner) <> ", not to uid " <> T.pack (show user) <> "; leaving it in place. Run the upgrade as the user who installed nova-nix, without sudo.")
#endif

-- | Whether an install's folder holds one release.
data InstallState
  = -- | It does.
    Whole
  | -- | An upgrade that was cut short may have left parts of two there.
    CutShort
  deriving (Eq, Show)

-- | The state of the install in a folder, told by whether the folder that a
-- release arrives in is there.
installState :: FilePath -> IO InstallState
installState root = (\there -> if there then CutShort else Whole) <$> doesPathExist (root </> nextName)

-- | What to warn of before an upgrade of an install in a state.
stateWarnings :: InstallState -> [Text]
stateWarnings = \case
  Whole -> []
  CutShort -> ["an earlier upgrade was cut short, and may have left parts of two releases"]

-- | The folder of an install that holds the programs, the program in it, and
-- the names in an install's folder that are no part of a release: where a
-- release arrives, where the old one goes, the lock, and what the installer
-- puts beside a release on Windows.
binFolder, programEntry, nextName, previousName, lockName, uninstallerName :: FilePath
binFolder = "bin"
programEntry = binFolder </> "nova-nix" <.> exeExtension
nextName = "next"
previousName = "previous"
lockName = "upgrade.lock"
uninstallerName = "uninstall.ps1"

-- | What a release is moved by, given the names in its @bin@ and in its
-- folder: each entry of @bin@, and every other entry of the folder.
releaseEntries :: [FilePath] -> [FilePath] -> [FilePath]
releaseEntries programs others = map (binFolder </>) programs <> filter (`notElem` [binFolder, nextName, previousName, lockName, uninstallerName]) others

-- ---------------------------------------------------------------------------
-- The exchange
-- ---------------------------------------------------------------------------

-- | A rename, from a path to one where nothing is, or where the file is that
-- it replaces.
data Move = Move
  { moveFrom :: !FilePath,
    moveTo :: !FilePath
  }
  deriving (Eq, Show)

-- | An exchange that stopped at a move.
data RefusedMove = RefusedMove
  { refusedMove :: !Move,
    -- | Why the system refused it, or 'Nothing' where an interrupt stopped it.
    refusedFor :: !(Maybe IOException),
    -- | The moves before it that could not be taken back.
    refusedLeft :: ![Move]
  }
  deriving (Eq, Show)

-- | The moves that put a new release in the place of an old one, given the
-- install's folder, the folder the old release goes to, the folder the new
-- one is in, and the entries of the old and of the new one.  The program is
-- exchanged last.  POSIX renames the new one over the old one, so there is
-- always a program: without one the installer takes the folder for no install
-- of its own.  Windows replaces no program that runs, so there the old one
-- goes out first, and the program is missing between the last two moves.
exchangeMoves :: Host -> FilePath -> FilePath -> FilePath -> [FilePath] -> [FilePath] -> [Move]
exchangeMoves host root outgoing incoming oldEntries newEntries =
  map out oldOthers <> map enter newOthers <> programOut <> map enter newProgram
  where
    (oldProgram, oldOthers) = partition (== programEntry) oldEntries
    (newProgram, newOthers) = partition (== programEntry) newEntries
    programOut = case host of
      WindowsHost -> map out oldProgram
      PosixHost -> []
    out entry = Move (root </> entry) (outgoing </> entry)
    enter entry = Move (incoming </> entry) (root </> entry)

-- | Make every move in order and then finish, or make none: where a move
-- fails, those before it are taken back, the latest first.  Interrupts are
-- held off until the end, so one that comes once the last move is made cannot
-- keep the finish from saying so.  The exception is a rename that waits for
-- its next try.  An interrupt there takes the moves back too, and goes on once
-- everything is as it was; where something is not, that is answered in its
-- place, since the person has to know it.
runMoves :: (Move -> IO ()) -> IO () -> [Move] -> IO (Either RefusedMove ())
runMoves rename finish = mask_ . go []
  where
    go _ [] = Right <$> finish
    go made (move : rest) =
      try (rename move) >>= \case
        Right () -> go (move : made) rest
        Left (failure :: SomeException) -> do
          left <- uninterruptibleMask_ (catMaybes <$> traverse takeBack made)
          case fromException failure of
            Nothing | null left -> throwIO failure
            refusal -> pure (Left (RefusedMove move refusal left))
    takeBack move = (Nothing <$ rename (Move (moveTo move) (moveFrom move))) `catch` \(_ :: IOException) -> pure (Just move)

-- | Do what an open file may refuse on Windows, where a virus scanner or the
-- indexer has a new file open for a moment: a failure of the kind to wait for
-- is tried again, and the first wait names the path it is for.
patiently :: (Text -> IO ()) -> (IOException -> Bool) -> FilePath -> IO () -> IO ()
patiently say waitsFor path act = go $ case currentHost of
  WindowsHost -> zipWith (*>) (say waiting : repeat (pure ())) (map threadDelay openFileWaits)
  PosixHost -> []
  where
    waiting = "Waiting for another program to let go of " <> T.pack path <> "."
    go waits =
      try act >>= \case
        Right () -> pure ()
        Left failure
          | wait : later <- waits, waitsFor failure -> wait *> go later
          | otherwise -> throwIO failure

-- | The waits between the tries of what an open file refuses, in
-- microseconds: 9.5 seconds in all.  Where the program that has the file open
-- shares it with nobody, the Win32 package repeats each of the eight tries of a
-- rename or a removal for 2 seconds by itself, which makes that 25.5 seconds.
openFileWaits :: [Int]
openFileWaits = map (* 100000) [1, 2, 4, 8, 16, 32, 32]

-- | What to say of an exchange that stopped.
refusedText :: RefusedMove -> Text
refusedText refused = case refusedLeft refused of
  [] -> stopped <> " Nothing was changed." <> hint
  left -> stopped <> " These could not be moved back: " <> T.intercalate ", " [moved move | move <- left] <> ". Run the upgrade again to put a whole release there, or the installer where nova-nix does not run: " <> installerUrl
  where
    stopped = "cannot move " <> T.pack (moveFrom (refusedMove refused)) <> " (" <> reason <> ")."
    reason = maybe "interrupted" (T.dropWhileEnd (== '.') . T.pack . ioe_description) (refusedFor refused)
    moved move = T.pack (moveFrom move) <> ", now " <> T.pack (moveTo move)
    hint = case currentHost of
      WindowsHost | any isPermissionError (refusedFor refused) -> " Close the program that has it open, or the terminal that is in it, and run the command again."
      _ -> ""

-- ---------------------------------------------------------------------------
-- An upgrade
-- ---------------------------------------------------------------------------

-- | What an upgrade of the install in a folder changes, a line each.
describeUpgrade :: FilePath -> Version -> Offer -> [Text]
describeUpgrade root from offer =
  [ "downloading " <> releaseFile (offerRelease offer) (offerArchive offer),
    "putting " <> releaseName (offerRelease offer) <> " in the place of " <> T.pack (showVersion from) <> " in " <> T.pack root
  ]

-- | What an upgrade does besides changing the install's folder.
data Steps = Steps
  { -- | Reads the release's archive.
    readArchive :: !(IO (Either Text ByteString)),
    -- | Checks the release's program, at this path, once it is unpacked.
    checkProgram :: !(FilePath -> IO (Either Text ())),
    -- | Says that the upgrade waits.
    sayWaiting :: !(Text -> IO ()),
    -- | Records and reports the release, once it is in place and before an
    -- interrupt can come.
    finishUpgrade :: !(IO ())
  }

-- | Put another release in the place of the one in an install's folder.  A
-- refusal leaves the install as it was, unless it says otherwise, and so does
-- an upgrade of the same install that is running already.
installRelease :: Steps -> FilePath -> IO (Either Text ())
installRelease steps root =
  fromMaybe (Left ("another upgrade of the nova-nix in " <> T.pack root <> " is running"))
    <$> withTryFileLock (root </> lockName) Exclusive (const upgrade)
  where
    next = root </> nextName
    archive = next </> "archive"
    unpacked = next </> "unpacked"
    release = next </> "release"
    upgrade = do
      before <- installState root
      outcome <- runExceptT (withExceptT (before,) arrive >>= exchange steps before root release) `onException` leave before
      leave (either fst (const Whole) outcome)
      pure (first snd outcome)
    -- The next upgrade knows by this folder that the install is not whole, so
    -- the folder is emptied and never away for a moment.
    empty = listDirectory next >>= traverse_ (removePathForcibly . (next </>))
    leave = \case
      Whole -> tidy (sayWaiting steps) next (removePathForcibly next)
      CutShort -> tidy (sayWaiting steps) next empty
    -- Answers what a whole release has in its folder and in its @bin@.
    arrive = do
      lift (createDirectoryIfMissing True next *> patiently (sayWaiting steps) (const True) next empty *> createDirectoryIfMissing True unpacked)
      bytes <- ExceptT (readArchive steps)
      lift (BS.writeFile archive bytes)
      tree <- ExceptT (first fetchMessage . snd <$> unpackArchiveFile unpacked archive)
      placed <- placeTree (sayWaiting steps) unpacked release tree
      unless (programEntry `elem` placed) (throwError ("the release's archive does not hold " <> T.pack programEntry))
      ExceptT (checkProgram steps (release </> programEntry))
      gone <- lift (filterM (fmap not . doesPathExist . (release </>)) placed)
      unless (null gone) (throwError ("another program, such as a virus scanner, took these files of the new release away, so nothing was changed: " <> T.intercalate ", " (map T.pack gone)))
      let entriesOf folder = [takeFileName path | path <- placed, takeDirectory path == folder]
      pure (releaseEntries (entriesOf binFolder) (entriesOf "."))

-- | Exchange the release in an install's folder, which is in this state, for
-- the one in another folder, given the new one's entries.  A failure comes
-- with the state it leaves.  The old release goes to a numbered folder of its
-- own: an old release's program may still run from an earlier one, which is
-- then not removed.
exchange :: Steps -> InstallState -> FilePath -> FilePath -> [FilePath] -> ExceptT (InstallState, Text) IO ()
exchange steps before root incoming newEntries = do
  (outgoing, oldEntries) <- lift $ do
    removeWhatGoes previous
    inUse <- listDirectory previous `catch` \(_ :: IOException) -> pure []
    let outgoing = previous </> show (1 + foldl' max 0 (mapMaybe readMaybe inUse) :: Int)
    createDirectoryIfMissing True (outgoing </> binFolder)
    entries <- releaseEntries <$> listDirectory (root </> binFolder) <*> listDirectory root
    pure (outgoing, entries)
  let rename (Move from to) = patiently (sayWaiting steps) isPermissionError from (renamePath from to)
      -- The old program is the one that runs this, which Windows removes only
      -- once it has ended, so no wait is for it.
      removeOld = do
        tidy (sayWaiting steps) outgoing (traverse_ (removePathForcibly . (outgoing </>)) (filter (/= programEntry) oldEntries))
        removeWhatGoes previous
  outcome <- lift (runMoves rename (finishUpgrade steps) (exchangeMoves currentHost root outgoing incoming oldEntries newEntries) `onException` removeOld)
  case outcome of
    Right () -> lift removeOld
    Left refused
      | null (refusedLeft refused) -> lift removeOld *> throwError (before, refusedText refused)
      -- What could not be moved back is still there for the person who is told.
      | otherwise -> throwError (CutShort, refusedText refused)
  where
    previous = root </> previousName

-- | Remove what is at a path, waiting for what has it open, and leave what
-- does not go.
tidy :: (Text -> IO ()) -> FilePath -> IO () -> IO ()
tidy say path remove = patiently say (const True) path remove `catch` \(_ :: IOException) -> pure ()

-- | Remove a folder, or as much of it as goes at once: Windows keeps a program
-- that runs, and the next upgrade removes what is left.
removeWhatGoes :: FilePath -> IO ()
removeWhatGoes path = removePathForcibly path `catch` \(_ :: IOException) -> pure ()

-- | Write an unpacked archive's tree in a folder, and answer the path in that
-- folder of every file and folder written.  A file is copied, not moved, since
-- two names of a tree may share the file they were unpacked to, and flushed, so
-- that a power cut after the renames leaves no file without its bytes.  A
-- release holds no link, so one is refused.
placeTree :: (Text -> IO ()) -> FilePath -> FilePath -> Tree Blob -> ExceptT Text IO [FilePath]
placeTree say unpacked folder = place ""
  where
    place path = \case
      TreeFile executable blob -> lift $ do
        let file = folder </> path
        copyFile (blobFile unpacked blob) file
        when executable (makeExecutable file)
        [] <$ patiently say isPermissionError file (flushFile file)
      TreeSymlink _ -> throwError ("the release's archive holds a link, at " <> T.pack path)
      TreeDirectory entries -> do
        lift (createDirectoryIfMissing True (folder </> path))
        concat <$> traverse (placeEntry path) (Map.toList entries)
    placeEntry path (name, entry) = do
      spelled <- ExceptT (entryNamePath name) >>= lift . decodeFS
      let below = path </> spelled
      (below :) <$> place below entry

-- | Let every user run a file, as the archive's mode does.  A build user runs
-- the shell and the network helper of a Linux release, so the owner's right
-- alone is not enough.
makeExecutable :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
makeExecutable _ = pure ()
#else
makeExecutable path = setFileMode path 0o755
#endif

-- | Start a program with @--version@, and refuse one that does not say it is
-- the release: a release that this machine cannot run takes no other's place.
saysRelease :: Version -> FilePath -> IO (Either Text ())
saysRelease version program = programSays version <$> try (readCreateProcessWithExitCode (proc program ["--version"]) "")

-- | Whether a program is a release, by how its start with @--version@ ended.
programSays :: Version -> Either IOException (ExitCode, String, String) -> Either Text ()
programSays version = \case
  Right (ExitSuccess, printed, _) | T.strip (T.pack printed) == releaseName version -> Right ()
  Right (_, printed, errors) -> refuse (T.strip (T.pack (printed <> errors)))
  Left failure -> refuse (T.pack (displayException failure))
  where
    refuse said = Left (releaseName version <> " does not run on this machine, so nothing was changed: " <> said)

-- | Have Windows' list of installed apps show the release that is now in an
-- install's folder, where the list has the install, and answer what to warn
-- of.  Other systems have no such list.
recordRelease :: FilePath -> Version -> IO [Text]
#if defined(mingw32_HOST_OS)
recordRelease root version = ([] <$ recordIn readText writeText root version) `catch` \(failure :: IOException) -> pure ["the list of installed apps does not show " <> releaseName version <> ": " <> T.pack (displayException failure)]
  where
    readText name = (>>= valueText) <$> readValue appKey name
    writeText name = writeValue appKey name . textValue
    -- The key the installer makes, below HKEY_CURRENT_USER.
    appKey = "Software\\Microsoft\\Windows\\CurrentVersion\\Uninstall\\nova-nix"
#else
recordRelease _ _ = pure []
#endif

-- | Write a release's version in the entry that the installer makes in the
-- list of installed apps, given what reads and what writes a text of the
-- entry.  An entry that is for an install in another folder is left alone.
recordIn :: (String -> IO (Maybe Text)) -> (String -> Text -> IO ()) -> FilePath -> Version -> IO ()
recordIn readText writeText root version = do
  listed <- readText "InstallLocation"
  folder <- traverse (canonicalizePath . T.unpack) listed
  when (any (equalFilePath root) folder) (writeText "DisplayVersion" (T.pack (showVersion version)))
