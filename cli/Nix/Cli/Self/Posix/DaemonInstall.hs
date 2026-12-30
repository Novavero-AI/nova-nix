{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | @nova-nix self install --daemon@ on Linux and macOS: the look at the
-- machine, which answers what "Nix.Cli.Self.Posix.DaemonInstallPlan" plans
-- by, and the doing of each step, all of it root's.  A release goes into the
-- daemon's folder by the exchange of "Nix.Cli.Exchange".
module Nix.Cli.Self.Posix.DaemonInstall
  ( rootPart,

    -- * A machine at places of its own
    Places (..),
    machineAt,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, catch)
import Control.Monad (filterM, join, void)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (bimap)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.Foldable (traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import Data.Version (Version)
import Data.Word (Word32)
import GHC.Clock (getMonotonicTimeNSec)
import Nix.Cli.Daemon.Command (asTheService)
import qualified Nix.Cli.Daemon.Posix as Daemon
import qualified Nix.Cli.Daemon.Posix.Host as Host
import qualified Nix.Cli.Daemon.Posix.Plan as DaemonPlan
import Nix.Cli.Exchange (Service (..), Steps (..), askDaemon, binFolder, copyRelease, installRelease, posixInstallName, programAt, programEntry)
import Nix.Cli.Release (releaseName, saysRelease)
import Nix.Cli.Self.Plan (EncryptAsked, Prepared (..), carryOnText, refusedWith)
import qualified Nix.Cli.Self.Posix as OneUser
import qualified Nix.Cli.Self.Posix.Daemon as Uninstall
import Nix.Cli.Self.Posix.DaemonInstallPlan (Found (..), RootPlan (..), StartupFound (..), Step (..), rootPlan, rootSelfPlan, startupChange, startupWritten)
import Nix.Cli.Self.Posix.DaemonPlan (SystemFile (..), systemFile)
import Nix.Cli.Self.Posix.Files (attempt)
import Nix.Cli.Self.Posix.Plan (insideStore)
import Nix.Cli.Self.Run (Machine (..))
import Nix.Daemon.ServiceInstall (ServiceState (..))
import qualified System.Directory as Dir
import System.Environment (getExecutablePath)
import System.FilePath (takeDirectory, takeFileName, (</>))
import qualified System.Posix.Files as Posix
import qualified System.Posix.User as User

-- | Where the parts of an install for every user are.
data Places = Places
  { placeDaemon :: !Host.Places,
    -- | Whether a path is no link, and root alone can change it and every
    -- folder above it.
    placeRootAlone :: !(FilePath -> IO Bool),
    -- | The program that runs.
    placeProgram :: !FilePath,
    placeVersion :: !Version,
    placeEncrypt :: !EncryptAsked,
    -- | @build-users-group@ as the daemon would read it, with the files read
    -- for it.
    placeSettings :: !(IO (Either Text (Maybe Text, [FilePath]))),
    -- | Whether the program at a path runs and is this release.
    placeRuns :: !(FilePath -> IO (Either Text ())),
    -- | Which release the daemon says it is, in the time given in
    -- microseconds.
    placeAsk :: !(Int -> IO (Either Text Text)),
    -- | The home folder of the user with an id.
    placeHomeOf :: !(Word32 -> IO (Maybe FilePath)),
    -- | How long a daemon that is starting has to answer, in microseconds.
    placeWait :: !Int
  }

-- | Root's part, for the store of the user with this id.
rootPart :: EncryptAsked -> Version -> IO (Either Text (Maybe Text, [FilePath])) -> Word32 -> (Text -> IO ()) -> IO (Prepared again)
rootPart asked version settings owner say = do
  -- What this makes is for every user to read.
  void (Posix.setFileCreationMask 0o022)
  asTheService
  program <- getExecutablePath >>= Dir.canonicalizePath
  let daemon = Daemon.thisMachine say
      socket = DaemonPlan.socketDirIn (Host.placeNix daemon) </> "socket"
      places =
        Places
          { placeDaemon = daemon,
            placeRootAlone = Uninstall.rootAlone daemon,
            placeProgram = program,
            placeVersion = version,
            placeEncrypt = asked,
            placeSettings = settings,
            placeRuns = saysRelease version,
            placeAsk = \wait -> askDaemon wait (TE.encodeUtf8 (T.pack socket)),
            placeHomeOf = \user ->
              (Just . User.homeDirectory <$> User.getUserEntryForID (fromIntegral user))
                `catch` \(_ :: IOException) -> pure Nothing,
            placeWait = startWait
          }
  machine <- machineAt say places owner
  pure (Prepared machine () (bimap (refusedWith id) rootSelfPlan . rootPlan))

-- | The install at the places given, for the store of the user with this id.
machineAt :: (Text -> IO ()) -> Places -> Word32 -> IO (Machine () Found Step)
machineAt say places owner = do
  -- The steps that make the store's folder, the plan of the last look, and the
  -- steps of it that turn out to be done once that folder is made.
  making <- newIORef []
  agreed <- newIORef []
  done <- newIORef []
  let looked () = do
        (found, actions) <- look places owner
        writeIORef making actions
        writeIORef agreed (either (const []) rootSteps (rootPlan found))
        pure found
      -- The folder of the store is another thing once it is made, so the rest
      -- is planned again.
      planAgain = do
        (found, _) <- look places owner
        shown <- readIORef agreed
        case rootPlan found of
          Left why -> pure (Left (T.intercalate "; " (toList why)))
          Right plan
            | all (`elem` shown) (rootSteps plan) -> do
                writeIORef done [step | step <- shown, not (isMaking step), step `notElem` rootSteps plan]
                pure (Right ())
            | otherwise -> pure (Left ("the store's folder holds more than could be seen before it was made. " <> carryOnText))
      isMaking = \case
        MakeStore _ _ -> True
        _ -> False
      one = \case
        MakeStore nth _ -> do
          actions <- readIORef making
          case drop nth actions of
            action : rest ->
              action >>= \case
                Right () | null rest -> planAgain
                ran -> pure ran
            [] -> pure (Left "there is no such step")
        step -> do
          skipped <- readIORef done
          if step `elem` skipped then pure (Right ()) else perform say places step
  pure
    Machine
      { machineLook = looked,
        machineHold = pure (Right ()),
        machinePerform = \step -> join <$> attempt (one step),
        machineLetGo = pure ()
      }

-- ---------------------------------------------------------------------------
-- Looking
-- ---------------------------------------------------------------------------

-- | What there is, for the owner with the id given, and how each step that
-- makes the store's folder is done.
look :: Places -> Word32 -> IO (Found, [IO (Either Text ())])
look places owner = do
  let system = placeDaemon places
      root = programFolder places
      installed = root </> programEntry
  settings <- placeSettings places
  daemon <- Daemon.lookToInstall system owner installed settings
  making <- Host.hostMakeNix (Host.placeHost system) (placeEncrypt places) owner
  canonical <- Dir.canonicalizePath root
  program <- programAt (==) insideStore (canonical </> programEntry) root (placeProgram places)
  folder <- OneUser.placeAt root
  there <- Dir.doesFileExist installed
  startup <- lookStartup places
  answer <- placeAsk places (placeWait places)
  home <- placeHomeOf places owner
  own <- filterM (Dir.doesFileExist . (</> programEntry)) [at </> posixInstallName | Just at <- [home]]
  pure
    ( Found
        { foundDaemon = daemon,
          foundMaking = map fst <$> making,
          foundPlace = folder,
          foundProgram = program,
          foundVersion = placeVersion places,
          foundInstalled = there,
          foundStartup = startup,
          foundAnswers = answer == Right (releaseName (placeVersion places)),
          foundOwnInstall = case own of
            first : _ -> Just first
            [] -> Nothing
        },
      either (const []) (map snd) making
    )

-- | The startup files of the system that an install writes to.
lookStartup :: Places -> IO [StartupFound]
lookStartup places = do
  let paths = Host.placeStartup (placeDaemon places)
      contents path = OneUser.readStartup path >>= either (ioError . userError . T.unpack) (pure . fromMaybe BS.empty)
  there <- filterM Dir.doesPathExist (concatMap (take 3 . iterate takeDirectory) paths)
  localRead <- or <$> for [path | path <- paths, takeFileName path == "bash.bashrc"] (fmap (BS.isInfixOf (TE.encodeUtf8 "bash.bashrc.local")) . contents)
  for (filter (startupWritten (`elem` there) localRead) (map systemFile paths)) $ \file ->
    StartupFound file <$> placeRootAlone places (systemPath file) <*> contents (systemPath file)

programFolder :: Places -> FilePath
programFolder = DaemonPlan.programDirIn . Host.placeNix . placeDaemon

-- ---------------------------------------------------------------------------
-- Performing
-- ---------------------------------------------------------------------------

perform :: (Text -> IO ()) -> Places -> Step -> IO (Either Text ())
perform say places = \case
  -- 'machineAt' holds the actions of these.
  MakeStore _ _ -> pure (Right ())
  Daemon step -> attempt (Daemon.perform system step)
  StopDaemon -> attempt (Host.hostStopService host system)
  PlaceRelease from -> place say places Nothing from
  Exchange from steps old -> place say places (Just (service places steps old)) from
  WriteStartup file -> attempt (void (OneUser.putStartup (systemPath file) (startupChange (programFolder places) file)))
  StartDaemon -> start places (Just (releaseName (placeVersion places)))
  where
    system = placeDaemon places
    host = Host.placeHost system

-- | Put the release in a folder in the daemon's folder, with root's owner and
-- the modes of a release, whatever those of the copy it is taken from.
place :: (Text -> IO ()) -> Places -> Maybe Service -> FilePath -> IO (Either Text ())
place say places served from = do
  let root = programFolder places
      fill to = do
        placed <- copyRelease say (const False) from to
        liftIO (traverse_ (setMode . (to </>)) placed)
        pure placed
      setMode path = do
        status <- Posix.getFileStatus path
        let runs = Posix.isDirectory status || Posix.fileMode status .&. Posix.ownerExecuteMode /= 0
        Posix.setFileMode path (if runs then 0o755 else 0o644)
  Dir.createDirectoryIfMissing True (root </> binFolder)
  installRelease
    Steps
      { fillRelease = fill,
        checkProgram = placeRuns places,
        sayWaiting = say,
        servedBy = served,
        finishUpgrade = pure (),
        runAgain = carryOnText
      }
    root

-- | The daemon's service as the exchange of releases drives it, given the
-- steps that set it up and its files as they are.
service :: Places -> [DaemonPlan.Step] -> [DaemonPlan.ServiceFile] -> Service
service places steps old =
  Service
    { called = "The daemon",
      leftDown = "is stopped until then, or until the machine starts again",
      disableIt = pure (Right (pure (Right ()))),
      -- It is started whether or not it ran.
      stopIt = fmap (const ServiceRunning) <$> attempt (Host.hostStopService (Host.placeHost system) system),
      setItUp = setUp steps,
      setOldUp = setUp (map DaemonPlan.WriteUnit old <> [DaemonPlan.EnableUnit]),
      startOld = start places Nothing,
      startNew = start places (Just (releaseName (placeVersion places))),
      byHand = Host.hostStartText (Host.placeHost system) system,
      wholeAgain = carryOnText
    }
  where
    system = placeDaemon places
    setUp = attempt . traverse_ (Daemon.perform system)

-- | Start the daemon and wait until it answers, with the release given where
-- one is.  A system need not say when a daemon it starts is ready.  One that
-- answers as another release is not going to change its mind.
start :: Places -> Maybe Text -> IO (Either Text ())
start places release =
  attempt (Host.hostStartService host system) >>= either (pure . Left . logged) (const (getMonotonicTimeNSec >>= wait))
  where
    system = placeDaemon places
    host = Host.placeHost system
    logged why = why <> "; the daemon's log: " <> Host.hostLogText host system
    wait began = do
      now <- getMonotonicTimeNSec
      let left = placeWait places - fromIntegral ((now - began) `div` 1000)
      placeAsk places (max 0 left) >>= \case
        Right said
          | maybe True (== said) release -> pure (Right ())
          | otherwise -> pure (Left (logged ("the daemon says it is " <> said)))
        Left why
          | left > askPause -> threadDelay askPause >> wait began
          | otherwise -> pure (Left (logged ("the daemon did not answer: " <> why)))

-- | How long a daemon that is starting has to answer, and the time between two
-- asks, in microseconds.
startWait, askPause :: Int
startWait = 60 * 1000000
askPause = 200000
