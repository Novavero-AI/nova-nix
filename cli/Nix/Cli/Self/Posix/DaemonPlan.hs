{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix self uninstall --daemon@ does on Linux and macOS, given
-- what it found: a plan made of that of @daemon uninstall@
-- ("Nix.Cli.Daemon.Posix.Plan").  Nothing here touches a machine
-- ("Nix.Cli.Self.Posix.Daemon" does), so every case is a value.
module Nix.Cli.Self.Posix.DaemonPlan
  ( -- * The startup files of the system
    SystemFile (..),
    systemFile,
    systemLines,
    FileFound (..),
    fileFound,

    -- * The plan
    Found (..),
    VolumeFound (..),
    StateBy (..),
    everyUserInstall,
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
import Data.Either (fromLeft, fromRight)
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import qualified Nix.Cli.Daemon.Posix.Plan as Daemon
import Nix.Cli.Self.Plan (Consent (..), SelfPlan (..), StoreFate (..))
import qualified Nix.Cli.Self.Posix.Plan as OneUser
import qualified Nix.Cli.Self.Posix.VolumePlan as Volumes
import Nix.Cli.Self.StartupFile (Dialect (..), strayNotes, systemInstallerLines, withoutLines)
import System.FilePath.Posix (takeExtension, takeFileName, (</>))

-- ---------------------------------------------------------------------------
-- The startup files of the system
-- ---------------------------------------------------------------------------

-- | A startup file of the system that an install writes to.
data SystemFile = SystemFile
  { systemPath :: !FilePath,
    systemDialect :: !Dialect,
    -- | Whether it is a file of nova-nix's own, which goes once nothing is
    -- left in it.
    systemOwn :: !Bool
  }
  deriving (Eq, Show)

-- | What the file at a path is, by its name.
systemFile :: FilePath -> SystemFile
systemFile path =
  SystemFile
    path
    (if takeExtension path == ".fish" then Fish else PosixShell)
    (takeFileName path `elem` ["nova-nix.sh", "nova-nix.fish", pathsName])

-- | The lines that are nova-nix's in a startup file of the system, given the
-- folder of the daemon's program.
systemLines :: FilePath -> SystemFile -> [ByteString]
systemLines program (SystemFile path dialect _)
  | takeFileName path == pathsName = [programs]
  | otherwise = systemInstallerLines dialect programs
  where
    programs = encoded (program </> "bin")

encoded :: FilePath -> ByteString
encoded = TE.encodeUtf8 . T.pack

-- | The name of the file in @\/etc\/paths.d@ on macOS, which holds a folder
-- to a line and no comment.
pathsName :: FilePath
pathsName = "nova-nix"

-- | What an uninstall makes of a startup file of the system.
data FileFound = FileFound
  { -- | Whether nova-nix's lines are taken out of it.
    fileChanges :: !Bool,
    -- | Whether it still names the folder of the daemon's programs once they
    -- are.
    fileNames :: !Bool,
    fileNotes :: ![Text]
  }
  deriving (Eq, Show)

-- | Judge a startup file, given the folder of the daemon's program, whether it
-- is no link and root alone can change it and every folder above it, and its
-- bytes.
fileFound :: FilePath -> SystemFile -> Bool -> ByteString -> FileFound
fileFound program file@(SystemFile path _ own) rootAlone bytes =
  FileFound
    { fileChanges = changes,
      fileNames = encoded (program </> "") `BS.isInfixOf` (if changes then removed else bytes),
      fileNotes =
        [ T.pack path <> " is a symbolic link, or accounts other than root can change it or a folder above it, so it is left; take out of it: " <> T.intercalate " and " (map TE.decodeUtf8Lenient present)
        | ours,
          not rootAlone,
          not (null present)
        ]
          <> [T.pack path <> " holds more than the installer writes, so it is left as it is" | paths, removed /= bytes, not (BS.null removed)]
          <> [note | not paths, note <- strayNotes ourLines path bytes]
    }
  where
    paths = takeFileName path == pathsName
    ourLines = systemLines program file
    removed = withoutLines ourLines bytes
    present = [line | line <- ourLines, line `elem` BS.split newline bytes]
    -- The file of paths.d is the installer's only where it holds nothing else,
    -- and an empty file of its own is what a run cut short leaves.
    ours = removed /= bytes && (not paths || BS.null removed) || own && BS.null bytes
    changes = ours && rootAlone
    newline = 10

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | What a look at the machine found.
data Found = Found
  { foundDaemon :: !Daemon.Found,
    foundStartup :: ![(SystemFile, FileFound)],
    foundStore :: !Bool,
    -- | Whether a volume is mounted on the store.
    foundStoreMounted :: !Bool,
    -- | Whether the folder of the store is root's and empty, and no mount.
    foundEmptyNix :: !Bool,
    foundRunsFromStore :: !Bool,
    -- | Whether the program runs from the store's volume, which is not
    -- deleted while it does.
    foundRunsFromVolume :: !Bool,
    -- | The store's volume, where the system keeps the store on one.
    foundVolume :: !(Maybe VolumeFound)
  }
  deriving (Eq, Show)

data VolumeFound = VolumeFound
  { -- | The id of the user the volume is, which is root's where it holds the
    -- store of an install for every user.
    volumeUser :: !Word32,
    -- | Whether it holds the daemon's record or its program, which are out of
    -- sight at the folder of the store while it is not mounted there.
    volumeEveryUser :: !Bool,
    -- | The steps that remove the volume and what mounts it, or why they
    -- cannot.
    volumeSteps :: !(Either [Text] [Volumes.Step]),
    -- | Whether the store goes with them.
    volumeTakesStore :: !Bool
  }
  deriving (Eq, Show)

-- | Which run removes the user's own state: this one, or that of the user's
-- which started it.
data StateBy = ByThisRun | ByTheUsersRun
  deriving (Eq, Show)

-- | One thing an uninstall does.  Each can be done again after it was cut
-- short.
data Step
  = -- | Go on from a copy of the program that is not on the volume.
    LeaveVolume
  | Daemon !Daemon.Step
  | TakeOutLines !SystemFile
  | -- | The daemon's program, or what the installer's script left beside it.
    RemoveProgram !FilePath
  | RemoveStoreFiles !FilePath
  | -- | The folder of the store, where nothing is in it.
    RemoveNix !FilePath
  | -- | A step for the volume of the user with this id.
    OnVolume !Word32 !Volumes.Step
  | -- | The profiles, fetches and downloads kept for the user, which root does
    -- not reach into another's home folder for.
    RemoveOwnState !StateBy
  deriving (Eq, Show)

data RootPlan = RootPlan
  { rootConvention :: !Daemon.Convention,
    rootSteps :: ![Step],
    rootNotes :: ![Text]
  }
  deriving (Eq, Show)

-- | Whether nova-nix is installed for every user, by the daemon's traces or by
-- its program.  The lines of a startup file alone do not say so: what is in
-- @\/nix@ may be one user's.
everyUserInstall :: Daemon.Found -> Bool
everyUserInstall daemon = Daemon.installTraces daemon || not (null (programsOf daemon))

-- | The daemon's program and what the installer's script left beside it, from
-- a @var@ of root's alone, which no other account can swap for a link.
programsOf :: Daemon.Found -> [FilePath]
programsOf daemon = [Daemon.varDirIn nix </> name | Just names <- [Daemon.foundVar daemon], name <- names, isProgram nix name]
  where
    nix = Daemon.foundNixPath daemon

isProgram :: FilePath -> FilePath -> Bool
isProgram nix name = name == program || any (`isPrefixOf` name) [program <> ".new.", program <> ".previous."]
  where
    program = takeFileName (Daemon.programDirIn nix)

-- | The plan of an uninstall, or every reason there is to refuse it.
rootPlan :: StoreFate -> StateBy -> Found -> Either (NonEmpty Text) RootPlan
rootPlan fate stateBy found = case (Daemon.uninstallPlan planned, own) of
  (Left refused, _) -> let texts = NE.map Daemon.refusalText refused in Left (maybe texts (texts <>) (nonEmpty own))
  (Right plan, []) -> Right (RootPlan (Daemon.foundConvention daemon) (steps (Daemon.planSteps plan)) (notes (Daemon.planNotes plan)))
  (Right _, why : more) -> Left (why NE.:| more)
  where
    removes = fate == RemoveStore
    daemon = foundDaemon found
    nix = Daemon.foundNixPath daemon
    store = Daemon.storeIn nix
    programs = programsOf daemon
    files = [file | (file, judged) <- foundStartup found, fileChanges judged]
    installed = everyUserInstall daemon || maybe False volumeEveryUser (foundVolume found)
    -- With no install for every user, a store and a volume are one user's.
    takesStore = removes && installed
    onVolume = case foundVolume found of
      Just volume | takesStore -> map (OnVolume (volumeUser volume)) <$> volumeSteps volume
      _ -> Right []
    volumeTakes = takesStore && maybe False volumeTakesStore (foundVolume found)
    own =
      [T.pack store <> " has a volume mounted on it, which has to be unmounted first" | takesStore, foundStoreMounted found]
        <> fromLeft [] onVolume
        <> [OneUser.refusalText OneUser.RunsFromStore | takesStore, foundRunsFromStore found]
    present = installed || not (null files) || removes && foundEmptyNix found
    -- The user's profiles lead into the store, so they go only with it.
    stateGoes = removes && (installed || not (foundStore found) && maybe True noVolume (foundVolume found))
    noVolume = either (const False) (\volume -> null [() | Volumes.DeleteVolume _ <- volume]) . volumeSteps
    -- What @daemon uninstall@ finds once the lines and the program are gone.
    -- A record that says so keeps a run that is cut short from being taken for
    -- a machine with no install.
    planned =
      daemon
        { Daemon.foundRecord = if installed then Daemon.RecordedRemoving else Daemon.foundRecord daemon,
          Daemon.foundVar = filter (not . isProgram nix) <$> Daemon.foundVar daemon,
          -- A store that is removed is given to no one.
          Daemon.foundHolds =
            if removes
              then []
              else
                [systemPath file | (file, judged) <- foundStartup found, fileNames judged]
                  <> [folder | null programs, folder <- Daemon.foundHolds daemon, folder == Daemon.programDirIn nix],
          Daemon.foundSurvey = if removes then Daemon.cleanSurvey else Daemon.foundSurvey daemon,
          Daemon.foundUnmounted = not removes && Daemon.foundUnmounted daemon
        }
    held = not (null (Daemon.foundHolds planned))
    -- The volume goes before the accounts, which say that it was the daemon's
    -- where the run is cut short, and takes what is in the folder of the store
    -- with it.  Elsewhere the program goes just before what needs it gone, so
    -- that the installed one can nearly always finish such a run.
    steps daemonSteps =
      [LeaveVolume | takesStore, foundRunsFromVolume found]
        <> [Daemon (Daemon.MarkRemoving (Daemon.recordIn nix)) | installed, isJust (Daemon.foundNix daemon), Daemon.foundRecord daemon /= Daemon.RecordedRemoving]
        <> [Daemon Daemon.RemoveService | Daemon.RemoveService `elem` daemonSteps]
        <> map TakeOutLines files
        <> [RemoveStoreFiles store | takesStore, foundStore found, not volumeTakes]
        <> fromRight [] onVolume
        <> [Daemon step | step <- left, not (needsProgramGone step)]
        <> [RemoveProgram program | not volumeTakes, program <- programs]
        <> [Daemon step | step <- left, needsProgramGone step, not (removes && gives step)]
        <> [RemoveNix nix | takesStore || removes && foundEmptyNix found, isNothing (foundVolume found), isJust (Daemon.foundNix daemon)]
        <> [RemoveOwnState stateBy | stateGoes]
      where
        left = [step | step <- daemonSteps, step /= Daemon.RemoveService, isAccounts step || not volumeTakes]
    isAccounts = \case
      Daemon.RemoveUsers _ -> True
      Daemon.RemoveGroup -> True
      _ -> False
    needsProgramGone = \case
      Daemon.RemoveEmptyDir folder -> folder == Daemon.varDirIn nix
      Daemon.GiveNixDir _ _ -> True
      Daemon.RemoveRecord _ -> True
      _ -> False
    gives = \case
      Daemon.GiveNixDir _ _ -> True
      _ -> False
    notes daemonNotes =
      [note | note <- daemonNotes, note `notElem` dropped]
        <> concatMap (fileNotes . snd) (foundStartup found)
        <> [ T.pack nix
               <> " stays root's, since its new owner could put a program of their own where every user's PATH leads, which is named by: "
               <> T.intercalate ", " (map T.pack (Daemon.foundHolds planned))
               <> ". Take that out, then as that user run nova-nix self uninstall --daemon of an unpacked release."
           | installed,
             Just owner <- [Daemon.foundOwner daemon],
             Daemon.ownerUser owner /= Daemon.foundRootUser daemon,
             isJust (Daemon.foundNix daemon),
             held
           ]
        <> ["nova-nix is not installed for every user of this machine." | removes, not present]
        <> ["Other users keep their profiles and caches, and a profile that led into the store leads nowhere now." | takesStore]
        <> [ "The store in "
               <> T.pack store
               <> " is kept, and is "
               <> whose owner
               <> " from now on; nova-nix self uninstall "
               <> (if held then "--daemon " else "")
               <> "--remove-store of an unpacked release removes it."
           | not removes,
             installed,
             foundStore found,
             Just owner <- [Daemon.foundOwner daemon]
           ]
    dropped = Daemon.programNotes planned <> (if removes then Daemon.newOwnerNotes planned else [])
    whose owner
      | Daemon.ownerUser owner == Daemon.foundRootUser daemon = "root's"
      | otherwise = "the user with id " <> T.pack (show (Daemon.ownerUser owner)) <> "'s"

-- | What the command says of its plan.
rootSelfPlan :: RootPlan -> SelfPlan Step again
rootSelfPlan plan =
  SelfPlan
    { selfVerb = "uninstall",
      selfSteps = steps,
      selfDescribe = describe,
      selfChanges = const [],
      selfNothing = "nova-nix is not installed for every user of this machine; nothing was changed." : notes,
      selfNotes = notes,
      selfConsent = OnlyOnYes,
      selfQuestion = "This will be done:" : map (("  " <>) . describe) steps <> notes,
      selfFinished = "Done." : notes,
      selfAfter = pure (),
      selfEscalation = Nothing
    }
  where
    steps = rootSteps plan
    notes = rootNotes plan
    describe = describeStep (rootConvention plan)

-- ---------------------------------------------------------------------------
-- The words
-- ---------------------------------------------------------------------------

-- | A step as a line of the plan, of a dry run and of the progress.
describeStep :: Daemon.Convention -> Step -> Text
describeStep convention = \case
  LeaveVolume -> "go on from a copy of this program that is not on the volume"
  Daemon step -> Daemon.describeStep convention step
  TakeOutLines file -> "take nova-nix's lines out of " <> T.pack (systemPath file) <> (if systemOwn file then ", and remove it where nothing is left" else "")
  RemoveProgram folder -> "remove " <> T.pack folder
  RemoveStoreFiles store -> "remove the store in " <> T.pack store
  RemoveNix nix -> "remove " <> T.pack nix <> " where nothing is in it"
  OnVolume _ step -> Volumes.describeStep step
  RemoveOwnState ByThisRun -> OneUser.describeStep OneUser.RemoveUserState
  RemoveOwnState ByTheUsersRun -> "have your own run " <> OneUser.describeStep OneUser.RemoveUserState
