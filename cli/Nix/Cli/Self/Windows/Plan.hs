{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix self uninstall@ does on Windows, given what it found: the
-- steps, the reasons to refuse, and the words for both.  Nothing here touches
-- a machine ("Nix.Cli.Self.Windows" does), so every case is a value.
module Nix.Cli.Self.Windows.Plan
  ( -- * What is asked
    StoreFate (..),
    Confirmation (..),

    -- * What was found
    Found (..),
    Place (..),
    EveryUser (..),
    StoreFound (..),
    SettingsFound (..),
    ProgramAt (..),
    PathFound (..),
    everyUserOf,

    -- * The plan
    Step (..),
    Plan,
    planSteps,
    planNotes,
    Refusal (..),
    uninstallPlan,

    -- * The words
    describeStep,
    refusalText,
    refusedLines,
    questionLines,
    questionPrompt,
    agreed,
    stoppedLines,
    finishedLines,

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
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty, toList)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Cli.Exchange (binFolder)
import Nix.Cli.Self.Run (Ended (..))
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Pc.PathList (Variables, hasEntry, recordedEntry, removeEntry)
import qualified System.FilePath.Windows as Windows

-- ---------------------------------------------------------------------------
-- What is asked
-- ---------------------------------------------------------------------------

-- | What becomes of the store and of what nova-nix keeps for the user.
data StoreFate = KeepStore | RemoveStore
  deriving (Eq, Show)

-- | Whether the plan is shown and agreed to before it is carried out.
data Confirmation = AskFirst | AssumeYes
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- What was found
-- ---------------------------------------------------------------------------

-- | What is where the install for one user goes.
data Place
  = NoFolder
  | -- | A folder with nothing in it.
    EmptyFolder
  | -- | A folder that holds the program, or the script that installed it.
    HoldsInstall
  | -- | Anything else: a file, a link, or a folder of something else.
    HoldsSomethingElse
  deriving (Eq, Show)

-- | Whether the machine has any mark of an install for every user: its
-- service, its folder, its entry in Installed apps, or a store handed to the
-- service.
data EveryUser = NoEveryUser | HasEveryUser
  deriving (Eq, Show)

-- | What there is of the store.  Whose it is, is looked at only where it is
-- to be removed.
data StoreFound
  = -- | There is no root folder of a store.
    NoStoreRoot
  | -- | The root folder is there, with no store directory in it.
    RootWithoutStore
  | StoreThere
  | -- | Something in it is not this user's to remove, and why.
    StoreNotOurs !Text
  deriving (Eq, Show)

-- | Whether @nova-nix pc@ holds settings of this user's, which only it can
-- give back.
data SettingsFound
  = NoSettings
  | HoldsSettings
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

-- | Whether there is an install for every user, given a look for each mark of
-- one.  The looks are taken in order, up to the first that finds its mark.
everyUserOf :: (Monad m) => [m Bool] -> m EveryUser
everyUserOf = foldr (\look rest -> look >>= \marked -> if marked then pure HasEveryUser else rest) (pure NoEveryUser)

-- | What a look at the machine found.
data Found = Found
  { -- | The folder of the install for one user.
    foundRoot :: !FilePath,
    foundOwn :: !Place,
    foundEveryUser :: !EveryUser,
    -- | The store directory.
    foundStoreDir :: !FilePath,
    foundStore :: !StoreFound,
    foundPath :: !PathFound,
    -- | The folder that the entry in Installed apps names, if there is one.
    foundListed :: !(Maybe FilePath),
    foundSettings :: !SettingsFound,
    foundProgram :: !ProgramAt
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | One thing an uninstall does.  Each can be done again after it was cut
-- short.
data Step
  = -- | The store directory, and its root folder once that holds nothing.
    RemoveStoreTree !FilePath
  | -- | The profiles, fetches and downloads kept for the user.
    RemoveUserState
  | -- | Take these entries out of the user's Path.
    EditPath !(NonEmpty Text)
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
    -- | Whether this user had an install, as against a store or files alone.
    plannedInstall :: !Bool
  }
  deriving (Eq, Show)

-- | The steps, in the order they are done.  There are none where nothing of
-- an install is there.
planSteps :: Plan -> [Step]
planSteps = plannedSteps

-- | What stays, and how to remove it.
planNotes :: Plan -> [Text]
planNotes = plannedNotes

-- | A reason an uninstall changes nothing.
data Refusal
  = -- | The install is for every user.
    InstalledForEveryUser
  | -- | The install's place holds something else.
    NotAnInstall !FilePath
  | SettingsHeld
  | SettingsUnknown !Text
  | -- | The store is not this user's to remove.
    StoreUntrusted !Text
  | -- | The program that runs is in the store it was asked to remove, and
    -- the installed program where there is one.
    RunsFromStore !(Maybe FilePath)
  deriving (Eq, Show)

-- | The plan of an uninstall, or every reason there is to refuse it.
uninstallPlan :: StoreFate -> Found -> Either (NonEmpty Refusal) Plan
uninstallPlan fate found = maybe (Right (Plan steps notes hasOwnInstall)) Left (nonEmpty refusals)
  where
    root = foundRoot found
    listedHere = maybe False (sameFolderPath root) (foundListed found)
    pathEntries = case foundPath found of
      PathEntries entries -> entries
      PathNoText -> []
    hasOwnInstall = foundOwn found `elem` [HoldsInstall, EmptyFolder] || listedHere || any (samePathEntry (binPathEntry root)) pathEntries
    removesStore = fate == RemoveStore
    steps =
      catMaybes
        [ only (removesStore && foundStore found /= NoStoreRoot) (RemoveStoreTree (foundStoreDir found)),
          only removesStore RemoveUserState,
          EditPath <$> nonEmpty pathEntries,
          only (foundOwn found == HoldsInstall) (RemoveFiles root),
          only listedHere UnlistApp,
          only (foundOwn found `elem` [HoldsInstall, EmptyFolder]) (RemoveProgram root)
        ]
    refusals =
      catMaybes
        [ only (foundEveryUser found == HasEveryUser && (removesStore || not hasOwnInstall)) InstalledForEveryUser,
          -- A drive's root is never removed, whatever it holds.
          only (foundOwn found == HoldsSomethingElse || foundOwn found /= NoFolder && isDriveRoot root) (NotAnInstall root),
          if null steps
            then Nothing
            else case foundSettings found of
              NoSettings -> Nothing
              HoldsSettings -> Just SettingsHeld
              SettingsUnread why -> Just (SettingsUnknown why),
          case foundStore found of
            StoreNotOurs why | removesStore -> Just (StoreUntrusted why)
            _ -> Nothing,
          case foundProgram found of
            FromStore installed | removesStore -> Just (RunsFromStore installed)
            _ -> Nothing
        ]
    notes =
      catMaybes
        [ only (not removesStore && foundStore found == StoreThere) (keptStore (foundEveryUser found)),
          only (foundPath found == PathNoText && not (null steps)) leftPath,
          case foundListed found of
            Just listed | not listedHere -> Just ("The entry in Installed apps for the install in " <> T.pack listed <> " stays.")
            _ -> Nothing
        ]
    keptStore = \case
      NoEveryUser -> "The store in " <> storeText <> " is kept; nova-nix self uninstall --remove-store removes it, or " <> scriptUninstall <> " -RemoveStore once nova-nix is gone."
      HasEveryUser -> "The store in " <> storeText <> " is kept; it is the install's for every user."
    leftPath =
      "Your Path is not a text that can be edited, and it is left as it is; where it has "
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
  RemoveStoreTree store -> "remove the store in " <> T.pack store <> ", and " <> T.pack (Windows.takeDirectory store) <> " where nothing else is in it"
  RemoveUserState -> "remove the profiles, fetches and downloads nova-nix keeps for you"
  EditPath entries -> "take " <> T.intercalate " and " (toList entries) <> " out of your Path"
  RemoveFiles root -> "remove nova-nix's files in " <> T.pack root
  UnlistApp -> "remove nova-nix from Installed apps"
  RemoveProgram root -> "remove the program and the folder " <> T.pack root

-- | The install script's uninstall, for what this program does not do.
scriptUninstall :: Text
scriptUninstall = "install.ps1 of https://github.com/Novavero-AI/install-nova-nix with -Uninstall"

-- | Why an uninstall is refused.
refusalText :: Refusal -> Text
refusalText = \case
  InstalledForEveryUser ->
    "nova-nix is installed for every user of this machine, and its store belongs to its service; remove that install with "
      <> scriptUninstall
      <> " -Daemon, from an elevated PowerShell"
  NotAnInstall root -> T.pack root <> " does not hold a nova-nix install; leaving it in place"
  SettingsHeld -> "nova-nix pc holds settings of yours, which nothing can give back once nova-nix is gone; run nova-nix pc remove first"
  SettingsUnknown why -> "whether nova-nix pc holds settings of yours cannot be told: " <> why
  StoreUntrusted why -> why
  RunsFromStore installed ->
    "this nova-nix runs from the store that is to be removed; run "
      <> maybe (scriptUninstall <> " -RemoveStore") (\program -> T.pack program <> " self uninstall --remove-store") installed

-- | What a refused uninstall says, every reason on a line of its own.
refusedLines :: NonEmpty Refusal -> Text
refusedLines refusals = T.intercalate "\n" ("nothing was changed:" : map (("  " <>) . refusalText) (toList refusals))

-- | The plan as it is shown before it is carried out.
questionLines :: Plan -> [Text]
questionLines plan = heading : map (("  " <>) . describeStep) (planSteps plan) <> planNotes plan
  where
    heading = if plannedInstall plan then "This removes nova-nix:" else "This will be done:"

-- | What a run that did every step says.  Only where there was an install is
-- it said to be uninstalled.
finishedLines :: Plan -> [Text]
finishedLines plan = done <> planNotes plan
  where
    done
      | plannedInstall plan = ["nova-nix is uninstalled."]
      | otherwise = "Done:" : map (("  " <>) . describeStep) (planSteps plan)

-- | The question after 'questionLines'.
questionPrompt :: Text
questionPrompt = "Continue? [y/N] "

-- | Whether an answer to 'questionPrompt' is yes.  Anything else, and no
-- answer at all, is no.
agreed :: Text -> Bool
agreed answer = T.toLower (T.strip answer) `elem` ["y", "yes"]

-- | What a run that stopped says, given the command that carries on, if one
-- can be named.
stoppedLines :: Maybe Text -> Ended Step -> [Text]
stoppedLines again = \case
  Finished -> []
  Stopped done failed why left ->
    ["could not " <> describeStep failed <> ": " <> why]
      <> listed "Done:" done
      <> listed "Not done:" (failed : left)
      <> ["To carry on, run: " <> command | Just command <- [again]]
  where
    listed _ [] = []
    listed title steps = title : map (("  " <>) . describeStep) steps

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
