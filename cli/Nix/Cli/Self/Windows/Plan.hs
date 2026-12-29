{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix self uninstall@ does on Windows, given what it found: the
-- steps, the reasons to refuse, and the words for both.  Nothing here touches
-- a machine ("Nix.Cli.Self.Windows" does), so every case is a value.
module Nix.Cli.Self.Windows.Plan
  ( -- * What was found
    Found (..),
    StoreFound (..),
    SettingsFound (..),
    ProgramAt (..),
    PathFound (..),

    -- * The plan
    Step (..),
    Plan,
    planSteps,
    planChanges,
    planNotes,
    planPreviewNotes,
    Refusal (..),
    uninstallPlan,
    selfPlan,

    -- * A service that cannot be read
    unreadChanges,

    -- * The words
    describeStep,
    refusalText,
    refusedLines,
    otherAccountText,
    questionLines,
    finishedLines,
    keptByHandLines,
    unpackedIsEnough,

    -- * The user's Path
    profilePathEntry,
    binPathEntry,
    pathEntriesIn,
    pathWithout,

    -- * What is kept for a user
    Folder (..),
    UserFolders (..),
    Kept (..),
    userFolders,
    emptiedFolders,
    offDriveFolders,
    linkHop,
    insideFolder,
    sameFolderPath,
  )
where

import Data.Char (isAsciiLower, isAsciiUpper)
import Data.Either (fromRight)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty, toList)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Cli.Exchange (binFolder)
import Nix.Cli.Self.Elevate (Again (..))
import Nix.Cli.Self.Plan (Audience (..), Consent (..), Escalation (..), Place (..), SelfPlan (..), StoreFate (..), refusedWith, scriptUninstall, stillInstalledText)
import Nix.Cli.Self.Run (Rights (..))
import Nix.Daemon.BuildAccounts (Described (..))
import Nix.Daemon.Service (serviceName)
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Pc.PathList (Variables, hasEntry, recordedEntry, removeEntry)
import qualified System.FilePath.Windows as Windows

-- ---------------------------------------------------------------------------
-- What was found
-- ---------------------------------------------------------------------------

-- | What there is of the store.  Whose it is, is looked at only where it is
-- to be removed and no service is to be taken down, which may own it until
-- then.
data StoreFound
  = -- | There is no root folder of a store.
    NoStoreRoot
  | -- | The root folder is there, with no store directory in it.
    RootWithoutStore
  | StoreThere
  | -- | Something in it is not this user's to remove, and why.
    StoreNotOurs !Text
  deriving (Eq, Show)

-- | Whether @nova-nix pc@ holds settings of this user's, or a change that a
-- stopped run left.
data SettingsFound
  = NoSettings
  | -- | It holds some, and a line names each that stays because the user
    -- changed it by hand.
    HoldsSettings ![Text]
  | -- | It holds some, which cannot be given back, and why.
    SettingsRefused !Text
  | -- | It holds only what the user changed by hand since, which stays, a line
    -- each, and this process changes no settings.
    SettingsKeptByHand ![Text]
  | -- | Its record could not be read, and why.
    SettingsUnread !Text
  deriving (Eq, Show)

-- | Where the program that runs is, as far as it matters.
data ProgramAt
  = -- | In the store, and the installed program where there is one.
    FromStore !(Maybe FilePath)
  | FromElsewhere
  deriving (Eq, Show)

-- | What the user's Path has of the installer's.
data PathFound
  = -- | The entries of the installer's that it has.
    PathEntries ![Text]
  | -- | It is no text, so nothing in it is looked for.
    PathNoText
  deriving (Eq, Show)

-- | What a look at the machine found.
data Found = Found
  { -- | The folder of the install.
    foundRoot :: !FilePath,
    foundOwn :: !Place,
    -- | Whether there is an install for the other 'Audience'.
    foundOtherInstall :: !Bool,
    -- | The rights the process has to remove the install.
    foundRights :: !Rights,
    -- | What taking the service down would change, which is nothing for an
    -- install for one user, or why the service is not this command's to take
    -- down.
    foundService :: !(Either Text Described),
    -- | The store directory.
    foundStoreDir :: !FilePath,
    foundStore :: !StoreFound,
    foundPath :: !PathFound,
    -- | The folder that the entry in Installed apps names, if there is one.
    foundListed :: !(Maybe FilePath),
    foundSettings :: !SettingsFound,
    foundProgram :: !ProgramAt,
    -- | The names of the other accounts that keep settings of @nova-nix pc@,
    -- where the look is at an install for every user with the rights to read
    -- their folders.
    foundOthers :: ![Text]
  }
  deriving (Eq, Show)

-- | What taking a service down is planned by where the process has no rights
-- to read what that changes: its registration alone, given the command line it
-- is registered with.
unreadChanges :: Maybe command -> Described
unreadChanges = maybe (Described [] []) (const (Described ["what this changes is left out, since only an administrator can read it"] []))

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | One thing an uninstall does.  Each can be done again after it was cut
-- short.
data Step
  = -- | What @nova-nix pc@ set, as @pc remove@ gives it back, but that a
    -- hand change that stays is no failure.
    GiveSettingsBack
  | -- | The service, its build accounts and the handing back of its store.
    TakeDownService
  | -- | The store directory, and its root folder once that holds nothing.
    RemoveStoreTree !FilePath
  | -- | The profiles, fetches and downloads kept for the user, and the record
    -- of @nova-nix pc@ where nothing of the user's depends on it.
    RemoveUserState
  | -- | Take these entries out of the Path of the user, or of the machine.
    EditPath !Audience !(NonEmpty Text)
  | -- | Everything in the install's folder but what removes nova-nix.
    RemoveFiles !FilePath
  | -- | The entry in Installed apps.
    UnlistApp
  | -- | The program, the script beside it, and the install's folder.
    RemoveProgram !FilePath
  deriving (Eq, Show)

-- | The steps of an uninstall that passed every check, and what else there
-- is to say.  Only 'uninstallPlan' makes one.
data Plan = Plan
  { plannedSteps :: ![Step],
    plannedNotes :: ![Text],
    -- | What to know before the answer and not after the run.
    plannedBefore :: ![Text],
    -- | A line for each change that taking the service down makes.
    plannedChanges :: ![Text],
    -- | Whether there was an install, as against a store or files alone.
    plannedInstall :: !Bool,
    -- | What the other accounts keep once the install is gone.
    plannedOthers :: ![Text]
  }
  deriving (Eq, Show)

-- | The steps, in the order they are done.  There are none where nothing of
-- an install is there.
planSteps :: Plan -> [Step]
planSteps = plannedSteps

-- | What @self uninstall@ says of a plan, given the rights of the process.
selfPlan :: Audience -> StoreFate -> Rights -> Plan -> SelfPlan Step Again
selfPlan audience fate rights plan =
  SelfPlan
    { selfVerb = "uninstall",
      selfSteps = planSteps plan,
      selfDescribe = describeStep,
      selfChanges = planChanges plan,
      selfNothing = "nova-nix is not installed for " <> whose <> "; nothing was changed." : planNotes plan,
      selfNotes = planPreviewNotes plan,
      selfConsent = OnlyOnYes,
      selfQuestion = questionLines plan,
      selfFinished = finishedLines plan,
      selfAfter = pure (),
      -- The user's settings take no rights.
      selfEscalation =
        if rights == RightsHeld
          then Nothing
          else Just (Escalation rights (== GiveSettingsBack) (UninstallEveryUser fate))
    }
  where
    whose = case audience of
      OneUser -> "you"
      EveryUser -> "every user"

-- | What stays, and how to remove it.
planNotes :: Plan -> [Text]
planNotes = plannedNotes

-- | The changes a step is made of, one line each, which a dry run lists below
-- the step and the question leaves out, a line for each build account being
-- too many to read before an answer.  They are what a look found, and can
-- differ at the next one while the steps stay the same.
planChanges :: Plan -> Step -> [Text]
planChanges plan = \case
  TakeDownService -> plannedChanges plan
  _ -> []

-- | What the question and a dry run say after the steps: what will stay, what
-- is judged later, the notes, and what the other accounts keep.
planPreviewNotes :: Plan -> [Text]
planPreviewNotes plan = plannedBefore plan <> planNotes plan <> plannedOthers plan

-- | A reason an uninstall changes nothing.
data Refusal
  = -- | The install is for every user.
    InstalledForEveryUser
  | -- | The only install is for one user.
    NoInstallForEveryUser
  | -- | The service cannot be taken down, and why.
    ServiceStays !Text
  | -- | The install is for every user, and the store is to go to the account
    -- that removes it, which has no administrator rights of its own.
    NoAdministratorRights
  | -- | The install's place holds something else.
    NotAnInstall !FilePath
  | -- | The settings that are to be given back first cannot be, and why.
    SettingsNotGivenBack !Text
  | SettingsUnknown !Text
  | -- | The store is not this user's to remove.
    StoreUntrusted !Text
  | -- | The program that runs is in the store it was asked to remove, and
    -- the installed program where there is one.
    RunsFromStore !Audience !(Maybe FilePath)
  deriving (Eq, Show)

-- | The plan of an uninstall, or every reason there is to refuse it.
uninstallPlan :: Audience -> StoreFate -> Found -> Either (NonEmpty Refusal) Plan
uninstallPlan audience fate found = maybe (Right (Plan steps notes before serviceChanges hasOwnInstall others)) Left (nonEmpty refusals)
  where
    root = foundRoot found
    listedHere = maybe False (sameFolderPath root) (foundListed found)
    pathEntries = case foundPath found of
      PathEntries entries -> entries
      PathNoText -> []
    Described serviceChanges serviceNotes = fromRight (Described [] []) (foundService found)
    hasOwnInstall = foundOwn found `elem` [HoldsInstall, EmptyFolder] || listedHere || any (samePathEntry (binPathEntry root)) pathEntries || not (null serviceChanges)
    removesStore = fate == RemoveStore
    others
      | audience == EveryUser, hasOwnInstall = keptByOthersLines (sortOn AnyCase (foundOthers found))
      | otherwise = []
    -- What stays by hand of the settings that are held, where some are.
    settingsKept = case foundSettings found of
      HoldsSettings named -> Just named
      _ -> Nothing
    byHand = case foundSettings found of
      HoldsSettings named@(_ : _) -> keptByHandLines named <> ["To have back what was there before, run nova-nix pc remove --force first."]
      SettingsKeptByHand named -> keptByHandLines named
      _ -> []
    before =
      byHand
        <> serviceNotes
        <> ["The install for one user stays, and its store is this one, which is removed too." | audience == EveryUser, removesStore, foundOtherInstall found, foundStore found /= NoStoreRoot]
        <> ["Whether the store is this account's to remove is judged once the service has handed it back, before any of it is removed." | removesStore, not (null serviceChanges), foundStore found /= NoStoreRoot]
    steps =
      catMaybes
        [ GiveSettingsBack <$ settingsKept,
          only (not (null serviceChanges)) TakeDownService,
          only (removesStore && foundStore found /= NoStoreRoot) (RemoveStoreTree (foundStoreDir found)),
          only removesStore RemoveUserState,
          EditPath audience <$> nonEmpty pathEntries,
          only (foundOwn found == HoldsInstall) (RemoveFiles root),
          only listedHere UnlistApp,
          only (foundOwn found `elem` [HoldsInstall, EmptyFolder]) (RemoveProgram root)
        ]
    refusals =
      catMaybes
        [ case audience of
            OneUser -> only (foundOtherInstall found && (removesStore || not hasOwnInstall)) InstalledForEveryUser
            EveryUser -> only (foundOtherInstall found && not hasOwnInstall) NoInstallForEveryUser,
          only (audience == EveryUser && foundRights found == RightsOfOtherAccount) NoAdministratorRights,
          either (Just . ServiceStays) (const Nothing) (foundService found),
          -- A drive's root is never removed, whatever it holds.
          only (foundOwn found == HoldsSomethingElse || foundOwn found /= NoFolder && isDriveRoot root) (NotAnInstall root),
          case foundSettings found of
            SettingsRefused why -> Just (SettingsNotGivenBack why)
            SettingsUnread why | not (null steps) -> Just (SettingsUnknown why)
            _ -> Nothing,
          case foundStore found of
            StoreNotOurs why | removesStore -> Just (StoreUntrusted why)
            _ -> Nothing,
          case foundProgram found of
            FromStore installed | removesStore -> Just (RunsFromStore audience installed)
            _ -> Nothing
        ]
    notes =
      catMaybes
        [ only (not removesStore && foundStore found == StoreThere) keptStore,
          only (foundPath found == PathNoText && not (null steps)) leftPath,
          case foundListed found of
            Just listed | not listedHere -> Just ("The entry in Installed apps for the install in " <> T.pack listed <> " stays.")
            _ -> Nothing
        ]
    keptStore
      | audience == OneUser, foundOtherInstall found = "The store in " <> storeText <> " is kept; it is the install's for every user."
      -- Taking the service down hands its store back.
      | audience == EveryUser, not (null serviceChanges) = "The store in " <> storeText <> " is kept, and is this account's from now on; " <> scriptUninstall <> " -RemoveStore removes it once nova-nix is gone."
      | otherwise = "The store in " <> storeText <> " is kept; nova-nix self uninstall" <> (if audience == EveryUser then " --daemon" else "") <> " --remove-store removes it, or " <> scriptUninstall <> " -RemoveStore once nova-nix is gone."
    leftPath =
      (case audience of OneUser -> "Your"; EveryUser -> "The machine's")
        <> " Path is not a text that can be edited, and it is left as it is; where it has "
        <> profilePathEntry
        <> " or "
        <> binPathEntry root
        <> ", take it out yourself."
    storeText = T.pack (foundStoreDir found)
    only condition value = if condition then Just value else Nothing

-- ---------------------------------------------------------------------------
-- The words
-- ---------------------------------------------------------------------------

-- | A step as a line of the plan, of a dry run and of the progress.
describeStep :: Step -> Text
describeStep = \case
  GiveSettingsBack -> "give back the settings nova-nix pc holds, but for what you changed by hand since"
  TakeDownService -> "take down the service " <> serviceName <> ", with its build accounts and their groups, and hand its store back to you"
  RemoveStoreTree store -> "remove the store in " <> T.pack store <> ", and " <> T.pack (Windows.takeDirectory store) <> " where nothing else is in it"
  RemoveUserState -> "remove the profiles, fetches and downloads nova-nix keeps for you, and the record of nova-nix pc where nothing of yours depends on it"
  EditPath audience entries ->
    "take " <> T.intercalate " and " (toList entries) <> " out of " <> case audience of
      OneUser -> "your Path"
      EveryUser -> "the machine's Path"
  RemoveFiles root -> "remove nova-nix's files in " <> T.pack root
  UnlistApp -> "remove nova-nix from Installed apps"
  RemoveProgram root -> "remove the program and the folder " <> T.pack root

-- | Why an uninstall is refused.
refusalText :: Refusal -> Text
refusalText = \case
  InstalledForEveryUser ->
    "nova-nix is installed for every user of this machine, and its store belongs to its service; remove that install with nova-nix self uninstall --daemon"
  NoInstallForEveryUser ->
    "there is no install of nova-nix for every user of this machine; nova-nix self uninstall removes the one for you"
  ServiceStays why -> why
  NoAdministratorRights ->
    "the store of the install for every user goes to the account that removes it, and this account is no administrator; run nova-nix self uninstall --daemon signed in as an administrator"
  NotAnInstall root -> T.pack root <> " does not hold a nova-nix install; leaving it in place"
  SettingsNotGivenBack why -> "nova-nix pc holds settings of yours, which are to be given back first: " <> why
  SettingsUnknown why -> "whether nova-nix pc holds settings of yours cannot be told: " <> why
  StoreUntrusted why -> why <> "; leave out --remove-store to keep the store"
  RunsFromStore audience installed ->
    let flags = case audience of
          OneUser -> " self uninstall --remove-store"
          EveryUser -> " self uninstall --daemon --remove-store"
     in "this nova-nix runs from the store that is to be removed; run "
          <> maybe ("bin\\nova-nix.exe" <> flags <> " from an unpacked release") (\program -> T.pack program <> flags) installed

-- | What a refused uninstall says, every reason on a line of its own.
refusedLines :: NonEmpty Refusal -> Text
refusedLines = refusedWith refusalText

-- | What an uninstall says where Windows gave the rights to another account,
-- given the steps done before the prompt.
otherAccountText :: [step] -> Text
otherAccountText done
  | null done = refusedWith id (why :| [])
  | otherwise = why <> "\n" <> stillInstalledText
  where
    why = "the store goes to the account that removes the install, and Windows gave the rights to another account; run this again with your own account's password, or signed in as the account that is to have the store"

-- | The plan as it is shown before it is carried out.
questionLines :: Plan -> [Text]
questionLines plan = heading : map (("  " <>) . describeStep) (planSteps plan) <> planPreviewNotes plan
  where
    heading = if plannedInstall plan then "This removes nova-nix:" else "This will be done:"

-- | What a run that did every step says.  Only where there was an install is
-- it said to be uninstalled.
finishedLines :: Plan -> [Text]
finishedLines plan = done <> planNotes plan <> plannedOthers plan
  where
    done
      | plannedInstall plan = ["nova-nix is uninstalled."]
      | otherwise = "Done:" : map (("  " <>) . describeStep) (planSteps plan)

-- | What stays because the user changed it by hand, given a line for each.
keptByHandLines :: [Text] -> [Text]
keptByHandLines named
  | null named = []
  | otherwise = "these stay as you changed them:" : named

-- | What follows a command that is to be run once nova-nix is gone.
unpackedIsEnough :: Text
unpackedIsEnough = ", for which the nova-nix.exe of an unpacked release is enough"

-- | What is said of the accounts that keep settings of @nova-nix pc@.
keptByOthersLines :: [Text] -> [Text]
keptByOthersLines = \case
  [] -> []
  [name] -> [said "This account keeps" name "that account"]
  names -> [said "These accounts keep" (T.intercalate ", " names) "each of them"]
  where
    said subject names whom = subject <> " the settings that nova-nix pc changed: " <> names <> ". To put them back, run nova-nix pc remove as " <> whom <> unpackedIsEnough <> "."

-- ---------------------------------------------------------------------------
-- The user's Path
-- ---------------------------------------------------------------------------

-- | The entry the installer adds for the programs of the user's profile,
-- with the variable unexpanded.
profilePathEntry :: Text
profilePathEntry = "%USERPROFILE%\\.nix-profile\\bin"

-- | The entry the installer adds for the install in a folder.
binPathEntry :: FilePath -> Text
binPathEntry root = T.pack (root Windows.</> binFolder)

samePathEntry :: Text -> Text -> Bool
samePathEntry left right = AnyCase left == AnyCase right

-- | Those of the given entries that a Path has, with the variables it may
-- name them by.
pathEntriesIn :: Variables -> [Text] -> Text -> [Text]
pathEntriesIn variables targets path = filter (\target -> hasEntry variables (recordedEntry target) path) targets

-- | A Path with every occurrence of the given entries taken out, and every
-- other entry, the empty ones among them, as it was.
pathWithout :: Variables -> [Text] -> Text -> Text
pathWithout variables targets path = foldl' (flip (every . recordedEntry)) path targets
  where
    every entry text
      | hasEntry variables entry text = every entry (removeEntry variables entry text)
      | otherwise = text

-- ---------------------------------------------------------------------------
-- What is kept for a user
-- ---------------------------------------------------------------------------

-- | A folder that nova-nix keeps things in, as it is named.
data Folder
  = OnDrive !FilePath
  | -- | Named by something that is no path on a drive, such as a share.
    -- Nothing is looked for there.
    OffDrive !FilePath
  deriving (Eq, Show)

-- | Where nova-nix keeps what it keeps for a user besides the store.
data UserFolders = UserFolders
  { -- | The folder @nova-nix@ of the user cache folder, which holds the
    -- fetches.
    fetchCacheFolder :: !Folder,
    -- | The cache folder upstream Nix uses, which holds the downloads, and
    -- the folders that are made for it, the innermost first.
    downloadCacheFolders :: !(NonEmpty Folder),
    homeFolder :: !Folder,
    -- | The state folder, which holds the profiles, and the folders that are
    -- made for it, the innermost first.
    stateFolders :: !(NonEmpty Folder)
  }
  deriving (Eq, Show)

-- | A folder of nova-nix's, by how it is named.
data Kept
  = -- | A variable names it, and no folder above it is nova-nix's to remove.
    NamedByVariable !FilePath
  | -- | It is in the folder @nix@ that is made for it.
    MadeInNix !FilePath

-- | The folders, given the folder of the fetches, the cache folder, the home
-- and the state folder.
userFolders :: FilePath -> Kept -> FilePath -> Kept -> UserFolders
userFolders fetches downloads home state =
  UserFolders
    { fetchCacheFolder = folder (Windows.takeDirectory fetches),
      downloadCacheFolders = made downloads,
      homeFolder = folder home,
      stateFolders = made state
    }
  where
    made = \case
      NamedByVariable path -> folder path :| []
      MadeInNix path -> folder path :| [folder (Windows.takeDirectory path)]
    folder path = maybe (OffDrive path) OnDrive (onDrive path)

driveFolder :: Folder -> Maybe FilePath
driveFolder = \case
  OnDrive path -> Just path
  OffDrive _ -> Nothing

-- | The folders that are removed once they hold nothing, the innermost first.
-- A drive's root is not one of them.
emptiedFolders :: UserFolders -> [FilePath]
emptiedFolders folders =
  sortOn (Down . length) . distinct . filter (not . isDriveRoot) $
    catMaybes [driveFolder (fetchCacheFolder folders)]
      <> mapMaybe driveFolder (toList (downloadCacheFolders folders))
      <> [state Windows.</> "profiles" | Just state <- [driveFolder (NE.head (stateFolders folders))]]
      <> mapMaybe driveFolder (toList (stateFolders folders))
  where
    distinct = foldr (\path rest -> path : filter (not . sameFolderPath path) rest) []

-- | The folders that are not looked into, being on no drive.
offDriveFolders :: UserFolders -> [FilePath]
offDriveFolders folders =
  [ path
  | OffDrive path <- [fetchCacheFolder folders, NE.head (downloadCacheFolders folders), homeFolder folders, NE.head (stateFolders folders)]
  ]

-- | Whether a path is a drive letter, a colon and a separator, and more or
-- not.
isDrivePath :: FilePath -> Bool
isDrivePath = \case
  letter : ':' : separator : _ -> (isAsciiUpper letter || isAsciiLower letter) && Windows.isPathSeparator separator
  _ -> False

driveRootLength :: Int
driveRootLength = 3

isDriveRoot :: FilePath -> Bool
isDriveRoot path = isDrivePath path && length (Windows.normalise path) == driveRootLength

-- | A path on a drive with no separator at its end, the drive's root aside.
onDrive :: FilePath -> Maybe FilePath
onDrive path
  | isDrivePath path = Just (trimmed (Windows.normalise path))
  | otherwise = Nothing
  where
    trimmed full = if length full > driveRootLength then Windows.dropTrailingPathSeparator full else full

-- | Where a link leads in one step, given the link and the target it holds,
-- or 'Nothing' for a target that cannot be followed by its text: an empty
-- one, one rooted without a drive, or one with a @.@ or @..@, which Windows
-- resolves before it looks at the links between.
linkHop :: FilePath -> FilePath -> Maybe FilePath
linkHop link target
  | null plain || any (`elem` [".", ".."]) (Windows.splitDirectories plain) = Nothing
  | isDrivePath plain = onDrive plain
  | Windows.isPathSeparator `any` take 1 plain = Nothing
  | otherwise = onDrive (Windows.takeDirectory link Windows.</> plain)
  where
    -- A target may be held with the prefix of an extended-length path.
    plain = fromMaybe normal (stripExtended normal)
    normal = Windows.normalise target
    stripExtended path = case path of
      '\\' : '?' : '?' : '\\' : rest -> Just rest
      '\\' : '\\' : '?' : '\\' : rest -> Just rest
      _ -> Nothing

-- | Whether a path is below a folder, in any case.  One with a @.@ or @..@ is
-- not, since it could lead out again.
insideFolder :: FilePath -> FilePath -> Bool
insideFolder folder path =
  all (`notElem` [".", ".."]) parts
    && length parts > length folderParts
    && map folded (take (length folderParts) parts) == map folded folderParts
  where
    parts = components path
    folderParts = components folder

-- | Whether two paths name one folder: in any case, with either separator,
-- with or without one at the end.  No link is followed.
sameFolderPath :: FilePath -> FilePath -> Bool
sameFolderPath left right = map folded (components left) == map folded (components right)

components :: FilePath -> [FilePath]
components = map Windows.dropTrailingPathSeparator . Windows.splitDirectories . Windows.normalise

folded :: FilePath -> AnyCase
folded = AnyCase . T.pack
