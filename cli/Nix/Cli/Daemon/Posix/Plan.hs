{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix daemon uninstall@ does on Linux and macOS, given what it found, and
-- what it shares with @daemon install@ ("Nix.Cli.Daemon.Posix.InstallPlan"):
-- the accounts, the paths, the rules a walk of the store goes by, the steps,
-- the reasons to refuse and the words for them.  Nothing here touches a
-- machine ("Nix.Cli.Daemon.Posix" does), so every case is a value.
module Nix.Cli.Daemon.Posix.Plan
  ( -- * Who is asked for, and by whom
    Caller (..),
    ownerAsked,

    -- * What the systems differ by
    Convention (..),
    linuxConvention,
    macConvention,

    -- * The build users
    buildGroupName,
    buildUserNumbers,
    buildUserName,
    buildUserId,
    buildUserNote,
    isOurAccount,

    -- * Paths
    storeIn,
    recordIn,
    socketDirIn,
    poolDirIn,
    stateDirIn,
    varDirIn,
    programDirIn,
    mountInfo,
    refusedMounts,
    ownMounts,
    covers,

    -- * The nodes of a store
    Kind (..),
    Node (..),
    Should (..),
    Rule (..),
    Order (..),
    Fault (..),
    handBackRule,
    handBackStore,
    takeOutsideRule,
    takeStoreRule,
    takeTop,
    takeStoreTop,
    buildsIn,
    sharedStoreMode,
    faultOf,
    installTraces,
    entered,

    -- * What was found
    Found (..),
    Record (..),
    NixDir (..),
    Owner (..),
    Account (..),
    Group (..),
    Survey (..),
    cleanSurvey,

    -- * The plan
    ServiceFile (..),
    Step (..),
    Plan,
    planSteps,
    planNotes,
    planInstalled,
    Refusal (..),
    uninstallPlan,
    newOwnerNotes,
    programNotes,

    -- * The words
    describeStep,
    refusalText,
  )
where

import Data.Bits (complement, (.&.))
import Data.List (nub, partition, sort)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word64)
import Nix.Builder.BuildDir (buildsDirName)
import Nix.Cli.Exchange (posixDaemonFolder, posixDaemonRecord)
import Nix.Cli.Reference (shellQuote)
import Nix.Profile.Generation (Changes (..))
import Nix.Store.DB (metaDirName)
import System.FilePath.Posix (splitDirectories, takeFileName, (</>))
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- Who is asked for, and by whom
-- ---------------------------------------------------------------------------

-- | The process that runs the command.
data Caller = Caller
  { callerUser :: !Word32,
    -- | @SUDO_UID@, which @sudo@ sets to the id of who ran it.
    callerSudoUser :: !(Maybe String),
    callerProgram :: !FilePath
  }

-- | The id @--owner@ names, or root's where it names none, for the @daemon@
-- command of the word given, or why the command does not go on.  Under @sudo@
-- the owner is not guessed: it would be root, and not who ran it.
ownerAsked :: Text -> Caller -> Changes -> Maybe Word32 -> Either Text Word32
ownerAsked verb caller changes named
  | callerUser caller /= rootId =
      Left ("this takes root; run: " <> command (fromMaybe (callerUser caller) named))
  | otherwise = case (named, callerSudoUser caller) of
      (Just owner, _) -> Right owner
      (Nothing, Nothing) -> Right rootId
      (Nothing, Just sudoUser) -> case readMaybe sudoUser of
        Just owner
          | owner == rootId -> Right rootId
          | otherwise -> Left ("under sudo, name whose store it is with --owner; run: " <> command owner)
        Nothing -> Left "under sudo, name whose store it is with --owner UID"
  where
    rootId = 0
    command owner =
      T.unwords $
        ["sudo", shellQuote (T.pack (callerProgram caller)), "daemon", verb, "--owner", T.pack (show owner)]
          <> ["--dry-run" | changes == DryRun]

-- ---------------------------------------------------------------------------
-- What the systems differ by
-- ---------------------------------------------------------------------------

-- | What the plans of Linux and macOS differ by.
data Convention = Convention
  { -- | What the name of a build user begins with.
    conventionUserPrefix :: !Text,
    -- | The id of the build users' group, which their ids follow.
    conventionGroupId :: !Word32,
    -- | What starts the daemon with the machine.
    conventionManager :: !Text,
    -- | Whether the build users are made before the folder of the store is
    -- taken, so that a system that refuses to make them leaves it as it was.
    conventionAccountsFirst :: !Bool
  }
  deriving (Eq, Show)

linuxConvention, macConvention :: Convention
linuxConvention = Convention "nixbld" 30000 "systemd" False
macConvention = Convention "_nixbld" 350 "launchd" True

-- ---------------------------------------------------------------------------
-- The build users
-- ---------------------------------------------------------------------------

-- | The group of the build users.
buildGroupName :: Text
buildGroupName = "nixbld"

buildUserCount :: Word32
buildUserCount = 32

-- | The build users an install makes, by number.
buildUserNumbers :: [Word32]
buildUserNumbers = [1 .. buildUserCount]

buildUserName :: Convention -> Word32 -> Text
buildUserName convention number = conventionUserPrefix convention <> T.pack (show number)

-- | The id of a build user: the ids follow the group's.
buildUserId :: Convention -> Word32 -> Word32
buildUserId convention number = conventionGroupId convention + number

-- | An account of the user database.
data Account = Account
  { accountUser, accountGroup :: !Word32,
    accountNote :: !Text
  }
  deriving (Eq, Show)

-- | Whether the account of a build user's name is the one an install makes:
-- its id, its group and its note.
isOurAccount :: Convention -> Word32 -> Account -> Bool
isOurAccount convention number account =
  account == Account (buildUserId convention number) (conventionGroupId convention) (buildUserNote number)

-- | The note an install gives a build user, by which it knows its own.
buildUserNote :: Word32 -> Text
buildUserNote number = "nova-nix build user " <> T.pack (show number)

-- ---------------------------------------------------------------------------
-- Paths
-- ---------------------------------------------------------------------------

-- | The parts of the folder that holds the store, given that folder.
storeIn, recordIn, socketDirIn, poolDirIn, stateDirIn, varDirIn :: FilePath -> FilePath
storeIn nix = nix </> "store"
recordIn nix = nix </> takeFileName posixDaemonRecord
socketDirIn nix = stateDirIn nix </> "daemon-socket"
poolDirIn nix = stateDirIn nix </> "userpool"
stateDirIn nix = varDirIn nix </> "nix"
varDirIn nix = nix </> "var"

-- | The folder of the daemon's program, whose @bin@ an install puts on
-- every user's @PATH@.
programDirIn :: FilePath -> FilePath
programDirIn nix = varDirIn nix </> takeFileName posixDaemonFolder

-- | The mount points of the text of @\/proc\/self\/mountinfo@, each with its
-- file system.
mountInfo :: Text -> [(FilePath, Text)]
mountInfo = mapMaybe (entry . T.words) . T.lines
  where
    entry = \case
      _ : _ : _ : _ : point : rest
        | _ : kind : _ <- dropWhile (/= "-") rest -> Just (T.unpack point, kind)
      _ -> Nothing

-- | The mounts that keep a store from being handed over, given the folder of
-- the store and the mount points with their file systems, "fuse" among which
-- is one an account other than root can make.  A mount inside the
-- store, or inside a folder that is removed, would be walked into.  One at
-- @\/nix@, @\/nix\/var@ or the store itself is the machine's own unless it is
-- a FUSE mount, which an account other than root can make.
refusedMounts :: FilePath -> [(FilePath, Text)] -> [FilePath]
refusedMounts nix table =
  nub [point | (point, kind) <- table, refused point kind]
  where
    refused point kind =
      any (\folder -> folder `covers` point && folder /= point) [storeIn nix, socketDirIn nix, poolDirIn nix]
        || point `elem` [socketDirIn nix, poolDirIn nix]
        || fuse kind && point `elem` [nix, varDirIn nix, stateDirIn nix, storeIn nix]
    fuse kind = kind == "fuse" || "fuse." `T.isPrefixOf` kind

-- | Which of the folders an uninstall removes once empty are mounts of
-- their own, which stay.
ownMounts :: FilePath -> [(FilePath, Text)] -> [FilePath]
ownMounts nix table =
  nub [point | (point, _) <- table, point `elem` [varDirIn nix, stateDirIn nix]]

-- | Whether the path is the folder or is under it.
covers :: FilePath -> FilePath -> Bool
covers folder path =
  take (length parts) (splitDirectories path) == parts
  where
    parts = splitDirectories folder

-- ---------------------------------------------------------------------------
-- The nodes of a store
-- ---------------------------------------------------------------------------

data Kind = Directory | File | Link | Device | Other
  deriving (Eq, Show)

-- | A node as itself.
data Node = Node
  { nodeKind :: !Kind,
    nodeMode, nodeUser, nodeGroup :: !Word32,
    nodeDevice, nodeInode, nodeNames :: !Word64
  }
  deriving (Eq, Show)

-- | What a node is to be: its owner and group, and the mode of a folder or
-- a file.
data Should = Should
  { shouldOwner :: !Owner,
    shouldMode :: !Word32,
    -- | Whether what the node carries beside its mode is removed: on Linux
    -- its extended attributes, ACLs among them.  macOS removes an ACL from
    -- every node it changes and keeps the attributes.
    shouldStrip :: !Bool
  }
  deriving (Eq, Show)

-- | What a walk of a store goes by.
data Rule = Rule
  { -- | The ids whose nodes may be changed.
    ruleAllowed :: !(Set.Set Word32),
    -- | The device of the folder walked.
    ruleDevice :: !Word64,
    -- | The folders that are mounts of the machine's own.
    ruleMounts :: ![FilePath],
    ruleShould :: !(FilePath -> Node -> Should),
    -- | What else is at fault with a node, given its path and the folder that
    -- holds it.
    ruleMore :: !(FilePath -> Node -> Node -> Maybe Fault),
    ruleOrder :: !Order
  }

-- | Whether a folder changes hands before what it holds, so that its owner
-- can change nothing in it while it is read, or after, so that a run cut
-- short can tell what it has given.
data Order = FolderFirst | FolderLast
  deriving (Eq, Show)

-- | Why a node keeps the store from being changed.
data Fault
  = -- | Neither root's, the owner's nor a build user's.
    Foreign
  | -- | A file that has a name outside the store too.
    LinkedOutside
  | DeviceNode
  | -- | A socket that cannot be held open, as on macOS.
    SocketNode
  | -- | A folder on another device than the store, which a walk does not
    -- enter.
    OtherDevice
  | -- | Another account's than the folder that holds it.
    Strayed
  | -- | Everyone can change it.
    WorldWritable
  | -- | Outside the store, neither a file nor a folder, and not root's.
    NotPlain
  deriving (Eq, Ord, Show)

-- | The rule of handing the store back to an owner, given root's id, the
-- ids of the build users and the store's device.  The owner gets every node,
-- with no write access for the group or others and no set-id bit.
--
-- An account can move a file that is not its own into a folder that is, one
-- of root's among them, and giving that away would give away whatever it is.
-- So a folder that is not root's is to hold its owner's nodes, which is all
-- that a build leaves in one, and those that are the new owner's already, as
-- an uninstall cut short leaves them, since a folder changes hands after what
-- it holds.  Where root is the owner nothing is given away.
handBackRule :: Owner -> Word32 -> [Word32] -> Word64 -> Rule
handBackRule owner rootUser builders device =
  Rule (Set.fromList (ownerUser owner : rootUser : builders)) device [] should strayed FolderLast
  where
    should _ node = Should owner (nodeMode node .&. complement closedBits) False
    strayed _ folder node
      | ownerUser owner /= rootUser,
        nodeUser folder /= rootUser,
        nodeUser node `notElem` [nodeUser folder, ownerUser owner] =
          Just Strayed
      | otherwise = Nothing
    closedBits = 0o6022

-- | What the store's own folder is to be.
handBackStore :: Owner -> Should
handBackStore owner = Should owner 0o755 False

-- | The rules of an install, which takes the folder of the store for root
-- from whoever's it is: the owner given, or root.  Everything goes to root
-- with no write access for the group or others and no set-id bit, on Linux
-- with no extended attribute and on macOS with no ACL, and each folder changes
-- hands before what it holds is read.
-- What everyone can change is refused.
--
-- Outside the store is what the daemon reads and runs as root, so there
-- another account's link, socket or pipe is refused too.
takeOutsideRule :: Owner -> Owner -> [FilePath] -> Word64 -> Rule
takeOutsideRule root owner mounts device =
  Rule (Set.fromList [ownerUser root, ownerUser owner]) device mounts (\_ -> taken root) refused FolderFirst
  where
    refused _ _ node
      | nodeUser node /= ownerUser root, nodeKind node `notElem` [File, Directory] = Just NotPlain
      | otherwise = worldWritable node

-- | The rule of the store, given the build users' ids and the folder of the
-- builds.  What a build user made in that folder stays theirs, as a build cut
-- short leaves it, and what is in it is not looked at for who can change it.
takeStoreRule :: Owner -> Owner -> [Word32] -> FilePath -> Word64 -> Rule
takeStoreRule root owner builders builds device =
  Rule (Set.fromList (ownerUser root : ownerUser owner : builders)) device [] should refused FolderFirst
  where
    should path node
      | builds `covers` path, nodeUser node `elem` builders = Should (Owner (nodeUser node) (nodeGroup node)) (nodeMode node) False
      | otherwise = taken root node
    refused path _ node
      | builds `covers` path = Nothing
      | otherwise = worldWritable node

worldWritable :: Node -> Maybe Fault
worldWritable node
  | nodeKind node /= Link, nodeMode node .&. 0o002 /= 0 = Just WorldWritable
  | otherwise = Nothing

taken :: Owner -> Node -> Should
taken root node = Should root (nodeMode node .&. complement 0o6022) True

-- | What the folder of the store is to be once taken.
takeTop :: Owner -> Should
takeTop root = Should root 0o755 True

-- | What the store's own folder is to be once taken: as it is where the build
-- users may add to it, which 'ShareStore' sees to, and closed otherwise.
takeStoreTop :: Owner -> Word32 -> Node -> Should
takeStoreTop root builders node
  | Node Directory mode user group _ _ _ <- node,
    mode == sharedStoreMode,
    user == ownerUser root,
    group == builders =
      Should (Owner user group) mode True
  | otherwise = takeTop root

-- | The mode of a store the build users add to: each removes only what is
-- theirs.
sharedStoreMode :: Word32
sharedStoreMode = 0o1775

-- | The folder of the store's builds, given the folder of the store.
buildsIn :: FilePath -> FilePath
buildsIn nix = storeIn nix </> metaDirName </> buildsDirName

-- | The fault of the node at a path, given the folder that holds it, as that
-- was before the walk changed it, or 'Nothing' for the folder walked.  A
-- file's device is not looked at: an overlay gives its files another than its
-- folders'.
faultOf :: Rule -> FilePath -> Maybe Node -> Node -> Maybe Fault
faultOf rule path folder node
  | not (Set.member (nodeUser node) (ruleAllowed rule)) = Just Foreign
  | nodeKind node == Device = Just DeviceNode
  | nodeKind node == Directory && not (entered rule path node) = Just OtherDevice
  | otherwise = folder >>= \above -> ruleMore rule path above node

-- | Whether a walk goes into the folder at the path.
entered :: Rule -> FilePath -> Node -> Bool
entered rule path node = nodeDevice node == ruleDevice rule || path `elem` ruleMounts rule

-- ---------------------------------------------------------------------------
-- What was found
-- ---------------------------------------------------------------------------

-- | The record in the folder of the store that root keeps of why it is
-- root's.  A file of that name that root did not write is none.
data Record = NoRecord | RecordedConverting | RecordedInstalled | RecordedRemoving
  deriving (Eq, Show)

-- | Whose a folder is and its mode: the folder that holds the store, or one of
-- the daemon's in it.
data NixDir = NixDir
  { nixUser, nixGroup, nixMode :: !Word32
  }
  deriving (Eq, Show)

-- | Who the store is given to: an account and its primary group.
data Owner = Owner
  { ownerUser, ownerGroup :: !Word32
  }
  deriving (Eq, Show)

data Group = Group
  { groupId :: !Word32,
    -- | Those listed in it, and those whose primary group it is.
    groupMembers :: ![Text],
    -- | Those listed in it, from whom a build user is taken.
    groupListed :: ![Text]
  }
  deriving (Eq, Show)

-- | What a walk of the store found.
data Survey = Survey
  { -- | Whether anything is not yet as it should be.
    surveyToGive :: !Bool,
    -- | One refusal for each kind of fault found.
    surveyRefusals :: ![Refusal]
  }
  deriving (Eq, Show)

-- | A store with nothing to give and nothing to refuse.
cleanSurvey :: Survey
cleanSurvey = Survey False []

-- | What a look at the machine found.
data Found = Found
  { foundConvention :: !Convention,
    -- | The folder that holds the store.
    foundNixPath :: !FilePath,
    foundOwnerId :: !Word32,
    -- | 'Nothing' where the id names no account.
    foundOwner :: !(Maybe Owner),
    foundRootUser :: !Word32,
    -- | Whether the service's unit file is there, or the service runs.
    foundService :: !Bool,
    foundRecord :: !Record,
    -- | The accounts that have a build user's name, with its number.
    foundUsers :: ![(Word32, Account)],
    -- | The numbers of the build users that an install left unfinished: they
    -- have its note, and no id or no group.
    foundUnfinished :: ![Word32],
    foundGroup :: !(Maybe Group),
    -- | 'Nothing' where there is no folder of the store.
    foundNix :: !(Maybe NixDir),
    -- | Whether the folder of the store is the empty one that its volume is
    -- mounted on, the volume not being mounted.
    foundUnmounted :: !Bool,
    -- | Which of the folder and the store is a link or no folder.
    foundLinks :: ![FilePath],
    -- | Upstream Nix's database for the store, where it is there.
    foundUpstream :: !(Maybe FilePath),
    foundMounts :: ![FilePath],
    -- | Which of @var@ and @var\/nix@ are mounts of their own.
    foundOwnMounts :: ![FilePath],
    -- | Whether systemd runs the machine.
    foundSystemd :: !Bool,
    foundSurvey :: !Survey,
    -- | The daemon's folders that are there.
    foundDaemonDirs :: ![FilePath],
    -- | The names in @var@ and @var\/nix@, where each is a folder of root's.
    foundVar, foundState :: !(Maybe [FilePath]),
    -- | What is there of the daemon's program and of the system's startup
    -- files that name its folder.
    foundHolds :: ![FilePath]
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | A file that makes the daemon's service, as an install writes it.
data ServiceFile = ServiceFile
  { serviceFilePath :: !FilePath,
    serviceFileMode :: !Word32,
    serviceFileText :: !Text
  }
  deriving (Eq, Show)

-- | One thing an install or an uninstall does.  Each can be done again after it was cut
-- short.
data Step
  = -- | Write in the record that the install is being removed.
    MarkRemoving !FilePath
  | RemoveService
  | GiveStore !FilePath !Owner
  | -- | The build users with these numbers, in order.
    RemoveUsers !(NonEmpty Word32)
  | RemoveGroup
  | RemoveDaemonDir !FilePath
  | RemoveEmptyDir !FilePath
  | GiveNixDir !FilePath !Owner
  | RemoveRecord !FilePath
  | MakeNixDir !FilePath
  | MarkConverting !FilePath
  | -- | Take the folder of the store and all in it for root, given who may
    -- have owned what is there.
    TakeNix !FilePath !Owner
  | MakeGroup
  | MakeUsers !(NonEmpty Word32)
  | -- | List these build users in the group.
    JoinGroup !(NonEmpty Word32)
  | ShareStore !FilePath
  | MakeDaemonDir !FilePath
  | WriteUnit !ServiceFile
  | -- | Have the service's manager start the daemon with the machine.
    EnableUnit
  | MarkInstalled !FilePath
  deriving (Eq, Show)

-- | The steps of an uninstall that passed every check.  Only 'uninstallPlan'
-- makes one.
data Plan = Plan
  { plannedSteps :: ![Step],
    plannedNotes :: ![Text],
    plannedInstall :: !Bool
  }
  deriving (Eq, Show)

planSteps :: Plan -> [Step]
planSteps = plannedSteps

-- | What stays, and why.
planNotes :: Plan -> [Text]
planNotes = plannedNotes

-- | Whether there is an install for every user, or what is left of one.
planInstalled :: Plan -> Bool
planInstalled = plannedInstall

-- | A reason an install or an uninstall changes nothing.
data Refusal
  = NotAFolder !FilePath
  | UpstreamStore !FilePath
  | NixOfAnother !FilePath
  | NoSuchOwner !Word32
  | Unfit !Fault !FilePath
  | Mounted !FilePath
  | NoSystemd
  | -- | Systemd does not run the machine, which may be one of WSL's.
    SystemdOff !Bool
  | NixOSMachine
  | SelinuxEnforcing
  | NoProgram !Text
  | CannotWrite !FilePath
  | OthersWrite !FilePath
  | AnotherTool !FilePath
  | ForeignUser !Text
  | -- | The id, the build user it is for, and who has it.
    UserIdTaken !Word32 !Text !Text
  | ForeignGroup !Text
  | ConfigGroup !Text
  | ConfigUnread !Text
  | -- | What the daemon runs, or a folder above it, can be changed by
    -- accounts other than root.
    ProgramOpen !(NonEmpty FilePath)
  | NoHelper !FilePath
  | ProgramInStore !FilePath
  | ProgramName !FilePath
  | -- | A file the daemon takes settings from, and what lets others change it.
    ConfigOpen !FilePath !(NonEmpty FilePath)
  deriving (Eq, Show)

-- | Whether anything of an install for every user is there: its service, its
-- record, a build user, or the build users' group with no one in it but build
-- users that are gone.
installTraces :: Found -> Bool
installTraces found =
  foundService found
    || foundRecord found /= NoRecord
    || any (uncurry (isOurAccount convention)) (foundUsers found)
    || not (null (foundUnfinished found))
    || any (\group -> groupId group == conventionGroupId convention && all (`elem` goneUsers found) (groupMembers group)) (foundGroup found)
  where
    convention = foundConvention found

-- | The names of build users that no account has.  A removal cut short leaves
-- them in the group, and on macOS every removal of a user does.
goneUsers :: Found -> [Text]
goneUsers found = [buildUserName (foundConvention found) number | number <- buildUserNumbers, number `notElem` map fst (foundUsers found)]

-- | The plan of an uninstall, or every reason there is to refuse it.  Where
-- there is nothing of an install, there is nothing to
-- do, and nothing to refuse.
uninstallPlan :: Found -> Either (NonEmpty Refusal) Plan
uninstallPlan found
  | not installed = Right (Plan [] ["The volume of " <> T.pack nix <> " is not mounted, so what is on it was not looked at." | foundUnmounted found] False)
  | otherwise = maybe (Right (Plan steps notes True)) Left (nonEmpty refusals)
  where
    nix = foundNixPath found
    convention = foundConvention found
    userName = buildUserName convention
    (mine, another) = partition (uncurry (isOurAccount convention)) (foundUsers found)
    removed = sort (map fst mine <> foundUnfinished found)
    ours = map userName removed
    others = map (userName . fst) another
    installed = installTraces found
    refusals =
      map NotAFolder (foundLinks found)
        <> catMaybes
          [ UpstreamStore <$> foundUpstream found,
            case (foundNix found, foundOwner found) of
              (Just dir, owner)
                | nixUser dir /= foundRootUser found && Just (nixUser dir) /= fmap ownerUser owner -> Just (NixOfAnother nix)
              _ -> Nothing,
            if isNothing (foundOwner found) then Just (NoSuchOwner (foundOwnerId found)) else Nothing
          ]
        <> surveyRefusals (foundSurvey found)
        <> map Mounted (foundMounts found)
        <> [NoSystemd | foundService found, not (foundSystemd found)]
    -- The group goes once no one is in it but the build users that go.
    strangers = maybe [] (filter (`notElem` (ours <> goneUsers found)) . groupMembers) (foundGroup found)
    removesGroup = fmap groupId (foundGroup found) == Just (conventionGroupId convention) && null strangers
    stateStays = maybe [] (filter (`notElem` map (takeFileName . ($ nix)) [socketDirIn, poolDirIn])) (foundState found)
    ownMount folder = folder `elem` foundOwnMounts found
    removesState = isJust (foundState found) && null stateStays && not (ownMount (stateDirIn nix))
    varStays = maybe [] (filter (\name -> not (name == "nix" && removesState))) (foundVar found)
    removesVar = isJust (foundVar found) && null varStays && not (ownMount (varDirIn nix))
    steps = case foundOwner found of
      Nothing -> []
      Just owner ->
        [MarkRemoving (recordIn nix) | isJust (foundNix found), foundRecord found /= RecordedRemoving]
          <> [RemoveService | foundService found]
          <> [GiveStore (storeIn nix) owner | surveyToGive (foundSurvey found)]
          <> foldMap (pure . RemoveUsers) (nonEmpty removed)
          <> [RemoveGroup | removesGroup]
          <> map RemoveDaemonDir (foundDaemonDirs found)
          <> [RemoveEmptyDir (stateDirIn nix) | removesState]
          <> [RemoveEmptyDir (varDirIn nix) | removesVar]
          <> [ GiveNixDir nix owner
             | not (held found owner),
               Just dir <- [foundNix found],
               dir /= NixDir (ownerUser owner) (ownerGroup owner) nixRootMode
             ]
          <> [RemoveRecord (recordIn nix) | isJust (foundNix found), not (held found owner)]
    notes =
      newOwnerNotes found
        <> programNotes found
        <> [ "The store on the volume at " <> T.pack nix <> " stays root's until the volume is mounted and this command is run again."
           | foundUnmounted found
           ]
        <> [left (T.pack folder) "it is a mount of its own" | folder <- foundOwnMounts found]
        <> [left ("the user " <> name) "nova-nix did not make it" | name <- others]
        <> [ left ("the group " <> buildGroupName) why
           | Just group <- [foundGroup found],
             Just why <- [groupStays group]
           ]
        <> [ left (T.pack (folder </> name)) "the daemon does not keep it, and it stays root's"
           | (folder, names) <- [(stateDirIn nix, stateStays), (varDirIn nix, filter (`notElem` ["nix", takeFileName (programDirIn nix)]) varStays)],
             name <- names
           ]
    groupStays group
      | groupId group /= conventionGroupId convention = Just ("its id is " <> T.pack (show (groupId group)) <> ", not " <> T.pack (show (conventionGroupId convention)))
      | not (null strangers) = Just ("it holds " <> T.intercalate ", " strangers)
      | otherwise = Nothing
    left what why = "Left " <> what <> " in place: " <> why <> "."
    nixRootMode = 0o755

-- | Whether the folder of the store stays root's: an owner who is not root
-- could put a program of their own where the startup files of every user,
-- root's too, look for the daemon's.
held :: Found -> Owner -> Bool
held found owner = ownerUser owner /= foundRootUser found && not (null (foundHolds found))

-- | What a plan says where an owner other than root is given the store.
newOwnerNotes :: Found -> [Text]
newOwnerNotes found =
  [ "The new owner can change every program in the store, those in root's and other users' profiles included."
  | Just owner <- [foundOwner found],
    ownerUser owner /= foundRootUser found
  ]

-- | What a plan says of the daemon's program and @PATH@ lines, which it
-- leaves.
programNotes :: Found -> [Text]
programNotes found = case foundOwner found of
  _ | null (foundHolds found) -> []
  Just owner
    | held found owner,
      isJust (foundNix found) ->
        [ T.pack (foundNixPath found)
            <> " stays root's, since its new owner could put a program of their own where every user's PATH leads: "
            <> holding
            <> ". To finish, run "
            <> removes
            <> " as that user."
        ]
  _ -> ["The daemon's program and PATH lines stay: " <> holding <> ". " <> removes <> " removes them."]
  where
    holding = T.intercalate ", " (map T.pack (foundHolds found))
    removes = "nova-nix self uninstall --daemon"

-- ---------------------------------------------------------------------------
-- The words
-- ---------------------------------------------------------------------------

-- | The build users with these numbers, as one line names them: the first and
-- the last where they are all of those between.
usersText :: Convention -> NonEmpty Word32 -> Text
usersText convention numbers = case numbers of
  only :| [] -> "user " <> userName only
  first :| _
    | NE.toList numbers == [first .. NE.last numbers] ->
        "users " <> userName first <> " to " <> userName (NE.last numbers)
    | otherwise -> "users " <> T.intercalate ", " (map userName (NE.toList numbers))
  where
    userName = buildUserName convention

-- | A step as a line of the plan, of a dry run and of the progress.
describeStep :: Convention -> Step -> Text
describeStep convention = \case
  MarkRemoving record -> "record in " <> T.pack record <> " that the install is being removed"
  RemoveService -> "stop the daemon, which ends its builds, and remove its service"
  GiveStore store owner -> "give " <> T.pack store <> " and all in it to " <> who owner
  RemoveUsers numbers -> "remove the build " <> usersText convention numbers
  RemoveGroup -> "remove the group " <> buildGroupName
  RemoveDaemonDir folder -> "remove " <> T.pack folder
  RemoveEmptyDir folder -> "remove the empty folder " <> T.pack folder
  GiveNixDir nix owner -> "give " <> T.pack nix <> " to " <> who owner
  RemoveRecord record -> "remove " <> T.pack record
  MakeNixDir nix -> "make " <> T.pack nix
  MarkConverting record -> "record in " <> T.pack record <> " that the install is being made"
  TakeNix nix _ -> "give " <> T.pack nix <> " and all in it to root, closed to every other account"
  MakeGroup -> "make the group " <> buildGroupName
  MakeUsers numbers -> "make the build " <> usersText convention numbers
  JoinGroup numbers -> "add the build " <> usersText convention numbers <> " to the group " <> buildGroupName
  ShareStore store -> "let the build users add to " <> T.pack store
  MakeDaemonDir folder -> "make " <> T.pack folder
  WriteUnit file -> "write " <> T.pack (serviceFilePath file)
  EnableUnit -> "have " <> conventionManager convention <> " start the daemon when the machine starts"
  MarkInstalled record -> "record in " <> T.pack record <> " that the install is made"
  where
    who owner = "the user with id " <> T.pack (show (ownerUser owner))

refusalText :: Refusal -> Text
refusalText = \case
  NotAFolder path -> T.pack path <> " is a symbolic link or no folder"
  UpstreamStore database -> "upstream Nix manages the store: " <> T.pack database <> " is there"
  NixOfAnother nix -> T.pack nix <> " is neither root's nor the owner's"
  NoSuchOwner owner -> "no account has the id " <> T.pack (show owner)
  Unfit Foreign path -> T.pack path <> " is neither root's, the owner's nor a build user's"
  Unfit LinkedOutside path -> T.pack path <> " also has a name elsewhere, so changing its owner or mode would change that file there too"
  Unfit DeviceNode path -> T.pack path <> " is a device, which its owner could open"
  Unfit SocketNode path -> T.pack path <> " is a socket, which this system cannot open to hold it while it changes hands; stop what uses it and remove it"
  Unfit OtherDevice path -> T.pack path <> " is on another device than the store, as a mount or a subvolume is"
  Unfit Strayed path -> T.pack path <> " belongs to another account than the folder it is in, so it may have been moved there; remove it, or give it to the folder's owner, first"
  Mounted path -> "there is a mount at " <> T.pack path <> ", which has to be unmounted first"
  NoSystemd -> "the service cannot be removed without systemd running, and /run/systemd/system is not there"
  Unfit WorldWritable path -> T.pack path <> " can be changed by everyone, so what it holds cannot be trusted"
  Unfit NotPlain path -> T.pack path <> " is no file or folder and not root's, so root could be led or answered by it"
  SystemdOff wsl ->
    "the daemon runs as a systemd service, and systemd does not run this machine"
      <> (if wsl then "; in WSL2, set systemd=true under [boot] in /etc/wsl.conf and run: wsl --shutdown" else "")
  NixOSMachine -> "this is NixOS, which has a daemon of its own"
  SelinuxEnforcing -> "SELinux is enforcing, and the install writes no policy for the daemon"
  NoProgram name -> "this system has no " <> name
  CannotWrite path -> T.pack path <> " cannot be written on this system"
  OthersWrite path -> "accounts other than its owner can change " <> T.pack path
  AnotherTool nix -> T.pack nix <> " is root's and holds something, with no record, service or build user of nova-nix, so another tool may have made it; if it is root's own store, name root with --owner 0"
  ForeignUser name -> "the user " <> name <> " exists and nova-nix did not make it"
  UserIdTaken number user holder -> "the id " <> T.pack (show number) <> " of the build user " <> user <> " belongs to " <> holder
  ForeignGroup why -> "the group " <> buildGroupName <> " cannot be used: " <> why
  ConfigGroup group -> "the system's configuration sets build-users-group to '" <> group <> "', and the build users are in " <> buildGroupName
  ConfigUnread why -> "the system's configuration cannot be read: " <> why
  ProgramOpen paths -> "the daemon would run programs that accounts other than root can change, through " <> pathList paths <> "; put nova-nix where only root can change it, with every file root's"
  NoHelper helper -> "the sandbox helper " <> T.pack helper <> " does not exist, and every sandboxed build runs through it"
  ProgramInStore program -> "the daemon would run " <> T.pack program <> ", a program in the store, which a garbage collection can remove; put nova-nix outside it"
  ProgramName program -> "the service's unit cannot name " <> T.pack program <> ", which holds white space, a control character, a quote, a backslash, % or $; put nova-nix at another path"
  ConfigOpen file paths -> "the daemon would take settings from " <> T.pack file <> ", which accounts other than root can change through " <> pathList paths

pathList :: NonEmpty FilePath -> Text
pathList = T.intercalate ", " . map T.pack . NE.toList
