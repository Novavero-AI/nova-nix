{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix self install --daemon@ does on Linux and macOS, given what
-- it found: the plan of @daemon install@
-- ("Nix.Cli.Daemon.Posix.InstallPlan"), with the release put in the daemon's
-- folder before the service is written, the startup lines, and the daemon
-- started.  Nothing here touches a machine
-- ("Nix.Cli.Self.Posix.DaemonInstall" does), so every case is a value.
module Nix.Cli.Self.Posix.DaemonInstallPlan
  ( -- * The startup files of the system
    startupWritten,
    startupChange,

    -- * The plan
    Found (..),
    StartupFound (..),
    Step (..),
    RootPlan (..),
    rootPlan,
    rootSelfPlan,

    -- * The words
    describeStep,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Version (Version)
import qualified Nix.Cli.Daemon.Posix.InstallPlan as Daemon
import qualified Nix.Cli.Daemon.Posix.Plan as Daemon
import Nix.Cli.Exchange (InstallState (..), ProgramFound (..))
import Nix.Cli.Release (releaseName)
import Nix.Cli.Self.Plan (Consent (..), Place (..), SelfPlan (..))
import Nix.Cli.Self.Posix.DaemonPlan (SystemFile (..), systemLines)
import qualified Nix.Cli.Self.Posix.InstallPlan as OneUser
import Nix.Cli.Self.StartupFile (LineAt (..), withLine)
import System.FilePath.Posix (takeDirectory, takeFileName)

-- ---------------------------------------------------------------------------
-- The startup files of the system
-- ---------------------------------------------------------------------------

-- | Whether an install writes to a startup file, given which paths are there
-- and whether @\/etc\/bash.bashrc@ reads a @.local@ file beside it, which
-- then takes the line in its place.
startupWritten :: (FilePath -> Bool) -> Bool -> SystemFile -> Bool
startupWritten there localRead (SystemFile path _ own)
  | takeFileName path == "bash.bashrc.local" = localRead
  | takeFileName path == "bash.bashrc" = there path && not localRead
  | takeFileName path == "nova-nix.fish" = there (takeDirectory (takeDirectory path))
  | own = there (takeDirectory path)
  | otherwise = there path

-- | What an install makes of the bytes of a startup file, given the folder of
-- the daemon's program.  A file of @\/etc\/paths.d@ holds a folder alone, and
-- one that holds anything else is left.
startupChange :: FilePath -> SystemFile -> ByteString -> ByteString
startupChange program file bytes = case systemLines program file of
  [folder]
    | BS.null bytes -> folder <> BS.singleton 10
    | otherwise -> bytes
  new : old -> withLine (if systemOwn file then AtEnd else AtStart) new old bytes
  [] -> bytes

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | A startup file that an install writes to.
data StartupFound = StartupFound
  { startupFile :: !SystemFile,
    -- | Whether it is no link, and root alone can change it and every folder
    -- above it.
    startupRootAlone :: !Bool,
    -- | What it holds, empty where it is not there.
    startupBytes :: !ByteString
  }
  deriving (Eq, Show)

-- | What a look at the machine found.
data Found = Found
  { -- | What @daemon install@ looks at, for the daemon's program.
    foundDaemon :: !Daemon.InstallFound,
    -- | The steps that make the folder of the store, or why none do.
    foundMaking :: !(Either Text [Text]),
    foundPlace :: !Place,
    foundProgram :: !ProgramFound,
    -- | The release of the program that runs.
    foundVersion :: !Version,
    -- | Whether the daemon's program is there.
    foundInstalled :: !Bool,
    foundStartup :: ![StartupFound],
    -- | Whether the daemon answers that it is this release.
    foundAnswers :: !Bool,
    -- | The folder of the owner's own install for one user, where there is one.
    foundOwnInstall :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | One thing an install does.  Each can be done again after it was cut short.
data Step
  = -- | One of the steps that make the folder of the store, by its place among
    -- them.
    MakeStore !Int !Text
  | Daemon !Daemon.Step
  | StopDaemon
  | -- | Put the release in this folder in the daemon's folder.
    PlaceRelease !FilePath
  | -- | Put it in the place of the one there with the daemon stopped, write the
    -- service and start it, and go back where it does not answer.  It has the
    -- service's steps and its files as they are.
    Exchange !FilePath ![Daemon.Step] ![Daemon.ServiceFile]
  | WriteStartup !SystemFile
  | -- | Start the daemon, and wait until it answers.
    StartDaemon
  deriving (Eq, Show)

data RootPlan = RootPlan
  { rootConvention :: !Daemon.Convention,
    rootVersion :: !Version,
    rootSteps :: ![Step],
    rootNotes :: ![Text]
  }
  deriving (Eq, Show)

-- | The plan of an install, or every reason there is to refuse it.
rootPlan :: Found -> Either (NonEmpty Text) RootPlan
rootPlan found = case (Daemon.installPlan judged, own, foundMaking found) of
  (Right steps, [], Right making) -> Right (RootPlan (Daemon.foundConvention seen) (foundVersion found) (planned making steps) notes)
  (Right _, why : more, making) -> Left (why NE.:| (more <> either pure (const []) making))
  (Right _, [], Left why) -> Left (pure why)
  (Left refused, _, making) ->
    let texts = NE.map Daemon.refusalText refused
     in Left (maybe texts (texts <>) (nonEmpty (own <> either pure (const []) making)))
  where
    daemon = foundDaemon found
    seen = Daemon.installSeen daemon
    nix = Daemon.foundNixPath seen
    root = Daemon.programDirIn nix
    from = case foundProgram found of
      ReleaseProgram folder [] -> Just folder
      _ -> Nothing
    -- A release that is put there is judged whole by itself, and what is at
    -- the daemon's program before it says nothing of its helper.
    judged = maybe daemon (const daemon {Daemon.installNoHelper = Nothing}) from
    own =
      [OneUser.refusalText (OneUser.NotAnInstall root) | foundPlace found == HoldsSomethingElse]
        <> case foundProgram found of
          LooseProgram program -> [OneUser.refusalText (OneUser.NoRelease program)]
          ReleaseProgram folder lacking -> [OneUser.refusalText (OneUser.IncompleteRelease folder missing) | Just missing <- [nonEmpty lacking]]
          InstalledProgram _ -> []
    -- The installer's script writes the file that the service's manager reads,
    -- and no other.
    served = any (isJust . snd) (take 1 (reverse (Daemon.installService daemon)))
    old = [file {Daemon.serviceFileMode = mode, Daemon.serviceFileText = text} | (file, Just (mode, text)) <- Daemon.installService daemon]
    planned making steps =
      [MakeStore place said | (place, said) <- zip [0 ..] making]
        <> map Daemon before
        <> release
        <> [WriteStartup (startupFile file) | file <- foundStartup found, startupRootAlone file, changes file]
        <> [StartDaemon | not exchanged, starts]
      where
        (service, before) = partition ofService (Daemon.stepsAfterMaking making steps)
        exchanged = served && foundInstalled found && isJust from
        starts = any writes service || isJust from || not (foundAnswers found)
        release = case from of
          Just folder
            | exchanged -> Exchange folder service old : []
          _ ->
            [StopDaemon | starts, served]
              <> [PlaceRelease folder | Just folder <- [from]]
              <> map Daemon service
    ofService = \case
      Daemon.WriteUnit _ -> True
      Daemon.EnableUnit -> True
      Daemon.MarkInstalled _ -> True
      _ -> False
    writes = \case
      Daemon.WriteUnit _ -> True
      _ -> False
    changes file = startupChange root (startupFile file) (startupBytes file) /= startupBytes file
    notes =
      concatMap startupNotes (foundStartup found)
        <> ["Files of the release may be missing in " <> T.pack root <> "; nova-nix self install --daemon of a release unpacked elsewhere puts a whole one there." | foundProgram found == InstalledProgram CutShort]
        <> [ "nova-nix is also installed for you in " <> T.pack folder <> ". Which of the two a shell finds first depends on its startup files; nova-nix self uninstall removes yours."
           | Just folder <- [foundOwnInstall found]
           ]
    startupNotes file@(StartupFound (SystemFile path _ _) rootAlone bytes) = case systemLines root (startupFile file) of
      [folder]
        | rootAlone, not (BS.null bytes), bytes /= folder <> BS.singleton 10 -> [T.pack path <> " holds more than the installer writes, so it is left as it is"]
      line : _
        | not rootAlone,
          changes file ->
            [T.pack path <> " is a symbolic link, or accounts other than root can change it or a folder above it, so it is left; add to it: " <> TE.decodeUtf8Lenient line]
      _ -> []

-- | What the command says of its plan.
rootSelfPlan :: RootPlan -> SelfPlan Step again
rootSelfPlan plan =
  SelfPlan
    { selfVerb = "install",
      selfSteps = steps,
      selfDescribe = describe,
      selfChanges = const [],
      selfNothing = (release <> " is installed for every user of this machine already; nothing was changed.") : notes,
      selfNotes = notes,
      selfConsent = UnlessNo,
      selfQuestion = ("This installs " <> release <> " for every user of this machine:") : map (("  " <>) . describe) steps <> notes,
      selfFinished = notes <> [release <> " is installed for every user of this machine. Open a new shell to use it."],
      selfAfter = pure (),
      selfEscalation = Nothing
    }
  where
    release = releaseName (rootVersion plan)
    steps = rootSteps plan
    notes = rootNotes plan
    describe = describeStep (rootConvention plan) (rootVersion plan)

-- ---------------------------------------------------------------------------
-- The words
-- ---------------------------------------------------------------------------

-- | A step as a line of the plan, of a dry run and of the progress.
describeStep :: Daemon.Convention -> Version -> Step -> Text
describeStep convention version = \case
  MakeStore _ said -> said
  Daemon step -> Daemon.describeStep convention step
  StopDaemon -> "stop the daemon, which ends its builds"
  PlaceRelease _ -> "put " <> releaseName version <> " in the daemon's folder"
  Exchange {} -> "put " <> releaseName version <> " in the place of the daemon's program, and start the daemon again, which ends its builds"
  WriteStartup file -> "have " <> T.pack (systemPath file) <> " put nova-nix and each user's profile on PATH"
  StartDaemon -> "start the daemon"
