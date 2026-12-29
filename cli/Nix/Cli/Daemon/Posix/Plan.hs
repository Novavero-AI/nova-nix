{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix daemon uninstall@ does on Linux, given what it found:
-- the steps, the reasons to refuse, and the words for both.  Nothing here
-- touches a machine ("Nix.Cli.Daemon.Posix" does), so every case is a
-- value.
module Nix.Cli.Daemon.Posix.Plan
  ( -- * Who is asked for, and by whom
    Caller (..),
    ownerAsked,

    -- * The build users
    buildGroupName,
    buildUserNumbers,
    buildUserName,
    buildUserId,
    isOurAccount,

    -- * Paths
    storeIn,
    recordIn,
    socketDirIn,
    poolDirIn,
    stateDirIn,
    varDirIn,
    programDirIn,
    refusedMounts,
    ownMounts,
    covers,

    -- * The nodes of a store
    Kind (..),
    Node (..),
    Should (..),
    Rule (..),
    Fault (..),
    handBackRule,
    handBackStore,
    faultOf,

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
    Step (..),
    Plan,
    planSteps,
    planNotes,
    planInstalled,
    Refusal (..),
    uninstallPlan,

    -- * The words
    describeStep,
    refusalText,
  )
where

import Data.Bits (complement, (.&.))
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word64)
import Nix.Cli.Exchange (posixDaemonFolder, posixDaemonRecord)
import Nix.Cli.Reference (shellQuote)
import Nix.Cli.Self.Plan (posixScriptUninstall)
import Nix.Profile.Generation (Changes (..))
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

-- | The id of the user the store is to be given to, given the one @--owner@
-- names, or why the command does not go on.  Under @sudo@ the owner is not
-- guessed: root would be given the store of the user who installed.
ownerAsked :: Caller -> Changes -> Maybe Word32 -> Either Text Word32
ownerAsked caller changes named
  | callerUser caller /= rootId =
      Left ("this takes root; run: " <> command (fromMaybe (callerUser caller) named))
  | otherwise = case (named, callerSudoUser caller) of
      (Just owner, _) -> Right owner
      (Nothing, Nothing) -> Right rootId
      (Nothing, Just sudoUser) -> case readMaybe sudoUser of
        Just owner
          | owner == rootId -> Right rootId
          | otherwise -> Left ("under sudo, name the user the store goes to with --owner; run: " <> command owner)
        Nothing -> Left "under sudo, name the user the store goes to with --owner UID"
  where
    rootId = 0
    command owner =
      T.unwords $
        ["sudo", shellQuote (T.pack (callerProgram caller)), "daemon", "uninstall", "--owner", T.pack (show owner)]
          <> ["--dry-run" | changes == DryRun]

-- ---------------------------------------------------------------------------
-- The build users
-- ---------------------------------------------------------------------------

-- | The group of the build users.
buildGroupName :: Text
buildGroupName = "nixbld"

buildGroupId, buildUserCount :: Word32
buildGroupId = 30000
buildUserCount = 32

-- | The build users an install makes, by number.
buildUserNumbers :: [Word32]
buildUserNumbers = [1 .. buildUserCount]

buildUserName :: Word32 -> Text
buildUserName number = buildGroupName <> T.pack (show number)

-- | The id of a build user: the ids follow the group's.
buildUserId :: Word32 -> Word32
buildUserId number = buildGroupId + number

-- | An account of the user database.
data Account = Account
  { accountUser, accountGroup :: !Word32,
    accountNote :: !Text
  }
  deriving (Eq, Show)

-- | Whether the account of a build user's name is the one an install makes:
-- its id, its group and its note.
isOurAccount :: Word32 -> Account -> Bool
isOurAccount number account =
  account == Account (buildUserId number) buildGroupId ("nova-nix build user " <> T.pack (show number))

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

-- | The mounts that keep a store from being handed over, given the folder of
-- the store and the text of @\/proc\/self\/mountinfo@.  A mount inside the
-- store, or inside a folder that is removed, would be walked into.  One at
-- @\/nix@, @\/nix\/var@ or the store itself is the machine's own unless it is
-- a FUSE mount, which an account other than root can make.
refusedMounts :: FilePath -> Text -> [FilePath]
refusedMounts nix table =
  nub [point | (point, kind) <- mounted table, refused point kind]
  where
    refused point kind =
      any (\folder -> folder `covers` point && folder /= point) [storeIn nix, socketDirIn nix, poolDirIn nix]
        || point `elem` [socketDirIn nix, poolDirIn nix]
        || fuse kind && point `elem` [nix, varDirIn nix, stateDirIn nix, storeIn nix]
    fuse kind = kind == "fuse" || "fuse." `T.isPrefixOf` kind

-- | Which of the folders an uninstall removes once empty are mounts of
-- their own, which stay.
ownMounts :: FilePath -> Text -> [FilePath]
ownMounts nix table =
  nub [point | (point, _) <- mounted table, point `elem` [varDirIn nix, stateDirIn nix]]

-- | The mount points of a table of mounts, each with its file system.
mounted :: Text -> [(FilePath, Text)]
mounted = mapMaybe (entry . T.words) . T.lines
  where
    entry = \case
      _ : _ : _ : _ : point : rest
        | _ : kind : _ <- dropWhile (/= "-") rest -> Just (T.unpack point, kind)
      _ -> Nothing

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
    shouldMode :: !Word32
  }
  deriving (Eq, Show)

-- | What a walk of a store goes by.
data Rule = Rule
  { -- | The ids whose nodes may be changed.
    ruleAllowed :: !(Set.Set Word32),
    -- | The device of the store's own folder.
    ruleDevice :: !Word64,
    ruleShould :: !(Node -> Should),
    -- | Root's id, where a folder that is not root's is to hold its owner's
    -- nodes alone.
    ruleRoot :: !(Maybe Word32)
  }

-- | Why a node keeps the store from being changed.
data Fault
  = -- | Neither root's, the owner's nor a build user's.
    Foreign
  | -- | A file that has a name outside the store too.
    LinkedOutside
  | DeviceNode
  | -- | A folder on another device than the store, which a walk does not
    -- enter.
    OtherDevice
  | -- | Another account's than the folder that holds it.
    Strayed
  deriving (Eq, Ord, Show)

-- | The rule of an uninstall, given who the store goes to, root's id, the
-- ids of the build users and the store's device.  The owner gets every node,
-- with no write access for the group or others and no set-id bit.
--
-- An account can move a file that is not its own into a folder that is, one
-- of root's among them, and giving that away would give away whatever it is.
-- So a folder that is not root's is to hold its owner's nodes alone, which
-- is all that a build leaves in one, and all that an uninstall cut short
-- does, since a folder changes hands after what it holds.  Where root is the
-- owner nothing is given away.
handBackRule :: Owner -> Word32 -> [Word32] -> Word64 -> Rule
handBackRule owner rootUser builders device =
  Rule (Set.fromList (ownerUser owner : rootUser : builders)) device should strays
  where
    should node = Should owner (nodeMode node .&. complement closedBits)
    strays = if ownerUser owner == rootUser then Nothing else Just rootUser
    closedBits = 0o6022

-- | What the store's own folder is to be.
handBackStore :: Owner -> Should
handBackStore owner = Should owner 0o755

-- | The fault of a node, given the folder that holds it, as that was before
-- the walk changed it, or 'Nothing' for the store's own folder.  A file's
-- device is not looked at: an overlay gives its files another than its
-- folders'.
faultOf :: Rule -> Maybe Node -> Node -> Maybe Fault
faultOf rule folder node
  | not (Set.member (nodeUser node) (ruleAllowed rule)) = Just Foreign
  | nodeKind node == Device = Just DeviceNode
  | nodeKind node == Directory && nodeDevice node /= ruleDevice rule = Just OtherDevice
  | Just rootUser <- ruleRoot rule,
    Just above <- nodeUser <$> folder,
    above /= rootUser,
    nodeUser node /= above =
      Just Strayed
  | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- What was found
-- ---------------------------------------------------------------------------

-- | The record in the folder of the store that root keeps of why it is
-- root's.  A file of that name that root did not write is none.
data Record = NoRecord | Recorded | RecordedRemoving
  deriving (Eq, Show)

-- | The folder that holds the store.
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
    groupMembers :: ![Text]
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
  { -- | The folder that holds the store.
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
    foundGroup :: !(Maybe Group),
    -- | 'Nothing' where there is no folder of the store.
    foundNix :: !(Maybe NixDir),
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

-- | One thing the uninstall does.  Each can be done again after it was cut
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

-- | A reason an uninstall changes nothing.
data Refusal
  = NotAFolder !FilePath
  | UpstreamStore !FilePath
  | NixOfAnother !FilePath
  | NoSuchOwner !Word32
  | Unfit !Fault !FilePath
  | Mounted !FilePath
  | NoSystemd
  deriving (Eq, Show)

-- | The plan of an uninstall, or every reason there is to refuse it.  Where
-- there is no unit, record or build user of an install, there is nothing to
-- do, and nothing to refuse.
uninstallPlan :: Found -> Either (NonEmpty Refusal) Plan
uninstallPlan found
  | not installed = Right (Plan [] [] False)
  | otherwise = maybe (Right (Plan steps notes True)) Left (nonEmpty refusals)
  where
    nix = foundNixPath found
    ours = [buildUserName number | (number, account) <- foundUsers found, isOurAccount number account]
    others = [buildUserName number | (number, account) <- foundUsers found, not (isOurAccount number account)]
    installed = foundService found || foundRecord found /= NoRecord || not (null ours)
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
    -- An owner who is not root could put a program of their own where the
    -- startup files of every user, root's too, look for the daemon's.
    held owner = ownerUser owner /= foundRootUser found && not (null (foundHolds found))
    -- The group goes once no one is in it but the build users that go.
    -- A build user's name with no account is what a removal cut short
    -- leaves in the group.
    gone = [buildUserName number | number <- buildUserNumbers, number `notElem` map fst (foundUsers found)]
    strangers = maybe [] (filter (`notElem` (ours <> gone)) . groupMembers) (foundGroup found)
    removesGroup = fmap groupId (foundGroup found) == Just buildGroupId && null strangers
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
          <> foldMap (pure . RemoveUsers) (nonEmpty [number | (number, account) <- foundUsers found, isOurAccount number account])
          <> [RemoveGroup | removesGroup]
          <> map RemoveDaemonDir (foundDaemonDirs found)
          <> [RemoveEmptyDir (stateDirIn nix) | removesState]
          <> [RemoveEmptyDir (varDirIn nix) | removesVar]
          <> [ GiveNixDir nix owner
             | not (held owner),
               Just dir <- [foundNix found],
               dir /= NixDir (ownerUser owner) (ownerGroup owner) nixRootMode
             ]
          <> [RemoveRecord (recordIn nix) | isJust (foundNix found), not (held owner)]
    holding = T.intercalate ", " (map T.pack (foundHolds found))
    scriptRemoves = posixScriptUninstall <> " --daemon"
    programNotes = case foundOwner found of
      _ | null (foundHolds found) -> []
      Just owner
        | held owner,
          isJust (foundNix found) ->
            [ T.pack nix
                <> " stays root's, since its new owner could put a program of their own where every user's PATH leads: "
                <> holding
                <> ". To finish, run "
                <> scriptRemoves
                <> " as that user."
            ]
      _ -> ["The daemon's program and PATH lines stay: " <> holding <> ". " <> scriptRemoves <> " removes them."]
    notes =
      [ "The new owner can change every program in the store, those in root's and other users' profiles included."
      | Just owner <- [foundOwner found],
        ownerUser owner /= foundRootUser found
      ]
        <> programNotes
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
      | groupId group /= buildGroupId = Just ("its id is " <> T.pack (show (groupId group)) <> ", not " <> T.pack (show buildGroupId))
      | not (null strangers) = Just ("it holds " <> T.intercalate ", " strangers)
      | otherwise = Nothing
    left what why = "Left " <> what <> " in place: " <> why <> "."
    nixRootMode = 0o755

-- ---------------------------------------------------------------------------
-- The words
-- ---------------------------------------------------------------------------

-- | The build users with these numbers, as one line names them: the first and
-- the last where they are all of those between.
usersText :: NonEmpty Word32 -> Text
usersText numbers = case numbers of
  only :| [] -> "user " <> buildUserName only
  first :| _
    | NE.toList numbers == [first .. NE.last numbers] ->
        "users " <> buildUserName first <> " to " <> buildUserName (NE.last numbers)
    | otherwise -> "users " <> T.intercalate ", " (map buildUserName (NE.toList numbers))

-- | A step as a line of the plan, of a dry run and of the progress.
describeStep :: Step -> Text
describeStep = \case
  MarkRemoving record -> "record in " <> T.pack record <> " that the install is being removed"
  RemoveService -> "stop the daemon, which ends its builds, and remove its service"
  GiveStore store owner -> "give " <> T.pack store <> " and all in it to " <> who owner
  RemoveUsers numbers -> "remove the build " <> usersText numbers
  RemoveGroup -> "remove the group " <> buildGroupName
  RemoveDaemonDir folder -> "remove " <> T.pack folder
  RemoveEmptyDir folder -> "remove the empty folder " <> T.pack folder
  GiveNixDir nix owner -> "give " <> T.pack nix <> " to " <> who owner
  RemoveRecord record -> "remove " <> T.pack record
  where
    who owner = "the user with id " <> T.pack (show (ownerUser owner))

refusalText :: Refusal -> Text
refusalText = \case
  NotAFolder path -> T.pack path <> " is a symbolic link or no folder"
  UpstreamStore database -> "upstream Nix manages the store: " <> T.pack database <> " is there"
  NixOfAnother nix -> T.pack nix <> " is neither root's nor the owner's"
  NoSuchOwner owner -> "no account has the id " <> T.pack (show owner)
  Unfit Foreign path -> T.pack path <> " is neither root's, the owner's nor a build user's"
  Unfit LinkedOutside path -> T.pack path <> " has another name outside the store, so giving it away would give that file away"
  Unfit DeviceNode path -> T.pack path <> " is a device, which its owner could open"
  Unfit OtherDevice path -> T.pack path <> " is on another device than the store, as a mount or a subvolume is"
  Unfit Strayed path -> T.pack path <> " belongs to another account than the folder it is in, so it may have been moved there; remove it, or give it to the folder's owner, first"
  Mounted path -> "there is a mount at " <> T.pack path <> ", which has to be unmounted first"
  NoSystemd -> "the service cannot be removed without systemd running, and /run/systemd/system is not there"
