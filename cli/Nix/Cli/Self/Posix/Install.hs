{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | @nova-nix self install@ on a POSIX machine: the look at it, which answers
-- what "Nix.Cli.Self.Posix.InstallPlan" plans by, and the doing of each step.
-- A release goes into the install's folder by the exchange of
-- "Nix.Cli.Exchange".
module Nix.Cli.Self.Posix.Install
  ( thisMachine,

    -- * A machine at places of its own
    Places (..),
    machineAt,

    -- * What @daemon install@ asks too
    privateGroup,
  )
where

import Control.Exception (IOException, catch, try)
import Control.Monad (filterM, foldM, join, unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.List.NonEmpty (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (Version)
import Nix.Cli.Exchange (Install (..), Steps (..), binFolder, copyRelease, posixInstallName, programAt, programEntry, putWholeAgain, replaceRelease)
import Nix.Cli.Release (saysRelease)
import Nix.Cli.Self.Plan (EncryptAsked, Place (..), Scope (..), StorePart (..))
import Nix.Cli.Self.Posix (CommonPlaces (..), asRoot, attempt, commonPlaces, holdFolder, kindAt, kindOf, leftAsItWas, letGoFolder, ownHome, placeAt, putStartup, readStartup, runStorePart, statusAt, unclaimedRoot)
import Nix.Cli.Self.Posix.InstallPlan (Flaw (..), Found (..), InstallFound (..), Node (..), Position (..), Refusal (..), Step (..), StoreFound (..), flawOf, groupIsPrivate, pathFolders, refusalText)
import Nix.Cli.Self.Posix.Plan (insideStore)
import qualified Nix.Cli.Self.Posix.Volume as Volume
import qualified Nix.Cli.Self.Posix.VolumePlan as Volumes
import Nix.Cli.Self.Run (Machine (..))
import Nix.Cli.Self.StartupFile (StartupFile (..), Written (..), installerLines, strayNotes, withInstallerLine)
import Nix.Store.Path (StoreDir (..))
import Nix.Store.Tree (removeTree)
import Nix.Store.TreeWalk (TreeKind (..))
import Nix.Store.Upstream (UpstreamHazard (..), upstreamManagedRefusal)
import qualified System.Directory as Dir
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Error (isDoesNotExistError)
import qualified System.Posix.Files as Posix
import System.Posix.Types (GroupID, UserID)
import qualified System.Posix.User as User

-- | Where the store and the install are.
data Places = Places
  { placeCommon :: !CommonPlaces,
    placeScope :: !Scope,
    placeEncrypt :: !EncryptAsked,
    -- | The shells installed, of those whose startup files are written only
    -- where they are.
    placeShells :: ![String],
    -- | The user's shell.
    placeShell :: !(Maybe String),
    placeVersion :: !Version,
    -- | The group that is the user's alone, where they have one.
    placePrivateGroup :: !(Maybe GroupID),
    -- | Whether the program at a path runs and is that release.
    placeRuns :: !(FilePath -> IO (Either Text ()))
  }

-- | This machine, given what is installed, when the store's volume is
-- encrypted, the release of the running program and where to say what a step
-- leaves.
thisMachine :: Scope -> EncryptAsked -> Version -> (Text -> IO ()) -> IO (Either Text (Machine () Found Step))
thisMachine scope asked version say =
  commonPlaces say >>= \case
    Left why -> pure (Left why)
    Right common -> do
      shell <- fmap takeFileName <$> lookupEnv "SHELL"
      shells <- filterM (fmap isJust . Dir.findExecutable) ["zsh", "fish"]
      private <- privateGroup (placeUser common) =<< User.getEffectiveGroupID
      Right
        <$> machineAt
          say
          Places
            { placeCommon = common,
              placeScope = scope,
              placeEncrypt = asked,
              placeShells = shells,
              placeShell = shell,
              placeVersion = version,
              placePrivateGroup = private,
              placeRuns = saysRelease version
            }

-- | A user's primary group, the one given, where it is theirs alone
-- ('groupIsPrivate').  A group that cannot be looked up is taken for a shared
-- one.
privateGroup :: UserID -> GroupID -> IO (Maybe GroupID)
privateGroup user group =
  ( do
      entry <- User.getGroupEntryForID group
      name <- User.userName <$> User.getUserEntryForID user
      accounts <- User.getAllUserEntries
      let primaries = [(User.userName account, fromIntegral (User.userGroupID account)) | account <- accounts]
      pure $
        if groupIsPrivate name (fromIntegral group) (User.groupName entry) (User.groupMembers entry) primaries
          then Just group
          else Nothing
  )
    `catch` \(_ :: IOException) -> pure Nothing

-- | The install at the places given.  An install holds the lock of its folder,
-- which is made where it is not there, and removed again where nothing was put
-- in it.
machineAt :: (Text -> IO ()) -> Places -> IO (Machine () Found Step)
machineAt say places = do
  held <- newIORef Nothing
  made <- newIORef False
  let root = installFolder places
      hold = case placeScope places of
        StoreOnly -> pure (Right ())
        WholeInstall _ -> do
          there <- kindAt root
          when (isNothing there) $ Dir.createDirectory root >> writeIORef made True
          holdFolder held root
  pure
    Machine
      { machineLook = \() -> look say places,
        machineHold = join <$> attempt hold,
        machinePerform = \step -> join <$> attempt (runExceptT (perform say places step)),
        -- The folder a run made goes while its lock is held, so that it is no
        -- other run's by then.
        machineLetGo = do
          ours <- readIORef made
          locked <- isJust <$> readIORef held
          place <- if ours && locked then placeAt root else pure NoFolder
          when (place == EmptyFolder) (removeTree root)
          letGoFolder held
      }

installFolder :: Places -> FilePath
installFolder places = placeHome (placeCommon places) </> posixInstallName

-- ---------------------------------------------------------------------------
-- Looking
-- ---------------------------------------------------------------------------

look :: (Text -> IO ()) -> Places -> IO Found
look say places = do
  let common = placeCommon places
      nixRoot = takeDirectory (placeStoreDir common)
  ownsHome <- ownHome common
  -- What is in a folder that the user may not enter is told by none of the
  -- looks below.
  there <- kindAt nixRoot
  closed <- if there == Just TreeDirectory then not <$> Posix.fileAccess nixRoot False False True else pure False
  everyUser <- if closed then pure False else any isJust <$> traverse statusAt (placeEveryUser common)
  store <- if closed then pure (Standing [(Unreadable, nixRoot)]) else lookStore say places
  install <- case placeScope places of
    StoreOnly -> pure Nothing
    WholeInstall _ -> Just <$> lookInstall places
  pure
    Found
      { foundHome = placeHome common,
        foundOwnHome = ownsHome,
        foundEveryUser = everyUser,
        foundStoreDir = placeStoreDir common,
        foundStore = store,
        foundInstall = install
      }

lookStore :: (Text -> IO ()) -> Places -> IO StoreFound
lookStore say places = do
  above <- statusAt root
  -- Nothing is below a plain file, so none of upstream's is there.
  upstream <-
    if fmap kindOf above == Just TreeFile
      then pure Nothing
      else upstreamManagedRefusal ReplacesUpstreamPaths (StoreDir store)
  case upstream of
    Just why -> pure (UpstreamManaged why)
    Nothing -> case placeVolume common of
      Nothing -> lookFolder
      Just system ->
        Volume.lookVolume system Volume.AsUser (placeUser common) >>= \case
          Left why -> pure (VolumeRefused (pure why))
          Right facts -> case Volumes.setUpSteps (Volume.systemNix system) (placeEncrypt places) facts of
            Left refusals -> pure (VolumeRefused (Volumes.refusalText <$> refusals))
            Right [] -> lookFolder
            Right steps
              | placeUser common == rootUser -> pure (VolumeRefused (pure Volumes.rootAccountText))
              | otherwise -> pure (VolumeToSetUp (Volumes.setUpWork facts steps))
  where
    common = placeCommon places
    rootUser = placeRootUser common
    store = placeStoreDir common
    root = takeDirectory store
    lookFolder = do
      above <- statusAt root
      unclaimed <- unclaimedRoot rootUser (placeUser common) root
      case above of
        Nothing -> pure ToMake
        Just status
          -- Another account could make the store in it while root is asked
          -- for.
          | isJust unclaimed ->
              pure $
                if flawOf (fromIntegral rootUser) Nothing Top (nodeOf status) == Just OpenToOthers
                  then Standing [(OpenToOthers, root)]
                  else ToMake
          | otherwise -> do
              let top = judged Top root status Map.empty
              -- Every file in the store is looked at, which takes a while
              -- where it holds many.
              holds <- (== Just TreeDirectory) <$> kindAt store
              when holds $ say ("Looking over the store in " <> T.pack store <> ".")
              Standing . Map.toList <$> if kindOf status == TreeDirectory then walk Top top store else pure top
    -- The flaws found, with this node's where it is the first of its flaw.
    noted path flaw = Map.insertWith (\_ earlier -> earlier) flaw path
    judged position path status found =
      maybe found (\flaw -> noted path flaw found) (flawOf (fromIntegral (placeUser common)) (fromIntegral <$> placePrivateGroup places) position (nodeOf status))
    -- Forced as it goes: put off, each node's judgement would hold its path and
    -- status until the whole store was walked.
    walk position !found path =
      try (statusAt path) >>= \case
        Left (_ :: IOException) -> pure (noted path Unreadable found)
        Right Nothing -> pure found
        Right (Just status)
          | kindOf status /= TreeDirectory -> pure here
          | otherwise ->
              try (Dir.listDirectory path) >>= \case
                Left failure
                  | isDoesNotExistError failure -> pure here
                  | otherwise -> pure (noted path Unreadable here)
                Right names -> foldM (\so name -> walk Below so (path </> name)) here (sort names)
          where
            here = judged position path status found

nodeOf :: Posix.FileStatus -> Node
nodeOf status =
  Node
    { nodeKind = kindOf status,
      nodeOwner = fromIntegral (Posix.fileOwner status),
      nodeGroup = fromIntegral (Posix.fileGroup status),
      nodeMode = fromIntegral (Posix.fileMode status)
    }

lookInstall :: Places -> IO InstallFound
lookInstall places = do
  place <- placeAt root
  canonical <- Dir.canonicalizePath root
  program <- programAt (==) insideStore (canonical </> programEntry) root (placeProgram common)
  chosen <- filterM written (placeStartup common)
  startup <- traverse startupAt chosen
  let covered = ["sh", "bash", "dash", "ksh", "zsh"] <> filter (== "fish") (placeShells places)
  pure
    InstallFound
      { installRoot = root,
        installPlace = place,
        installProgram = program,
        installVersion = placeVersion places,
        installStartup = [file | (file, True, _) <- startup],
        installStartupNotes = concat [notes | (_, _, notes) <- startup],
        installUnservedShell = case placeShell places of
          Just shell | not (null shell), shell `notElem` covered -> Just shell
          _ -> Nothing
      }
  where
    common = placeCommon places
    root = installFolder places
    written file = case startupWritten file of
      Always -> pure True
      WhereThere -> Dir.doesFileExist (startupPath file)
      WithShell shell -> pure (shell `elem` placeShells places)
      Never -> pure False
    -- A startup file, whether an install would change it, and what is to be
    -- said of it.
    startupAt file@(StartupFile path dialect _) =
      readStartup path >>= \case
        Left why -> pure (file, False, [why <> byHand places])
        Right found -> do
          let bytes = fromMaybe BS.empty found
          pure (file, withInstallerLine dialect bytes /= bytes, strayNotes (installerLines dialect) path bytes)

-- | What to add to what is said of a startup file that is left.
byHand :: Places -> Text
byHand places = "; add " <> pathFolders (placeHome (placeCommon places)) (installFolder places) <> " to the front of PATH there yourself"

-- ---------------------------------------------------------------------------
-- Performing
-- ---------------------------------------------------------------------------

perform :: (Text -> IO ()) -> Places -> Step -> ExceptT Text IO ()
perform say places = \case
  MakeNixRoot root -> do
    -- One command makes the folder, or gives root's empty one to the user.
    let install = "/usr/bin/install"
        arguments = ["-d", "-m", "0755", "-o", show (placeUser (placeCommon places)), root]
    ran <- liftIO (asRoot (placeCommon places) install arguments)
    unless ran $
      throwError ("it was not done; to do it another way, run as root: " <> T.pack (unwords (install : arguments)))
    liftIO (lookStore say places) >>= stands root
  SetUpVolume _ -> do
    ExceptT (runStorePart (placeCommon places) (SetUpStore (placeEncrypt places)))
    liftIO (lookStore say places) >>= stands (takeDirectory (placeStoreDir (placeCommon places)))
  PlaceRelease _ from root -> ExceptT $ do
    Dir.createDirectoryIfMissing True (root </> binFolder)
    replaceRelease
      Steps
        { fillRelease = \_ to -> copyRelease say (const False) from to,
          checkProgram = placeRuns places,
          sayWaiting = say,
          servedBy = Nothing,
          finishUpgrade = pure (),
          runAgain = putWholeAgain (OwnInstall root)
        }
      root
  WriteStartupLine (StartupFile path dialect _) ->
    liftIO . leftAsItWas (say . (<> byHand places)) path . void $ putStartup path (withInstallerLine dialect)

-- | The store has to be the user's once root is done, given what is there now.
stands :: FilePath -> StoreFound -> ExceptT Text IO ()
stands root = \case
  Standing [] -> pure ()
  Standing flaws -> throwError (T.intercalate "; " [refusalText (StoreRefused flaw path) | (flaw, path) <- flaws])
  ToMake -> notYet
  VolumeToSetUp _ -> notYet
  VolumeRefused refusals -> throwError (T.intercalate "; " (toList refusals))
  UpstreamManaged why -> throwError why
  where
    notYet = throwError (T.pack root <> " is still not yours")
