{-# LANGUAGE LambdaCase #-}

-- | The store of macOS, which is @\/nix@ on an APFS volume of its own: what
-- is read of the machine, whose a volume is, the steps that set the volume up
-- or remove it, and the words for them.  Nothing here touches a machine
-- ("Nix.Cli.Self.Posix.Volume" does), so every case is a value.
--
-- The steps are root's.  Each can be done again after it was cut short, and a
-- plan holds only those that are not done.
module Nix.Cli.Self.Posix.VolumePlan
  ( -- * Names
    volumeLabel,
    volumeFilesystem,
    bootLabel,
    supportFolder,
    passwordName,
    systemFolders,

    -- * What the programs print
    DiskInfo (..),
    Encryption (..),
    readDiskInfo,
    readVolumes,
    holders,
    isVolumeUuid,

    -- * The files
    fstabLines,
    lineUuid,
    fstabLine,
    ownFstab,
    bootScript,
    bootPlist,

    -- * Whose a volume is
    Whose (..),
    whoseRoot,
    Held (..),
    Volume (..),

    -- * What was found
    NixFolder (..),
    Boot (..),
    Facts (..),

    -- * The plans
    Step (..),
    VolumeWork (..),
    setUpWork,
    Refusal (..),
    setUpSteps,
    removeSteps,
    selfPlan,

    -- * The words
    describeStep,
    refusalText,
    rootAccountText,
  )
where

import Control.Monad (mfilter, (>=>))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isHexDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import Nix.Cli.Self.Plan (Consent (..), EncryptAsked (..), SelfPlan (..), StorePart (..), posixEveryUserText, refusedWith)
import Nix.Json (Json (..), parseJsonBytes)

-- ---------------------------------------------------------------------------
-- Names
-- ---------------------------------------------------------------------------

-- | The label and filesystem of the store's volume, which the installer's
-- script gives it too, and the name of the job that mounts it at boot.
volumeLabel, volumeFilesystem, bootLabel :: String
volumeLabel = "nova-nix Store"
volumeFilesystem = "Case-sensitive APFS"
bootLabel = "ai.novavero.nova-nix.store"

-- | nova-nix's folder, below @/@, and the file in it that holds the password
-- of an encrypted volume, which root alone reads.
supportFolder, passwordName :: FilePath
supportFolder = "Library/Application Support/nova-nix"
passwordName = "volume-password"

-- | The options fstab mounts the volume with.
fstabOptions :: ByteString
fstabOptions = "rw,noatime,noauto,nobrowse,nosuid,owners"

-- | What macOS puts in a volume by itself.
systemFolders :: [FilePath]
systemFolders = [".Trashes", ".fseventsd", ".Spotlight-V100", ".TemporaryItems"]

-- ---------------------------------------------------------------------------
-- What the programs print
-- ---------------------------------------------------------------------------

-- | What @diskutil info@ says of a volume.
data DiskInfo = DiskInfo
  { diskUuid :: !Text,
    diskName :: !Text,
    diskContainer :: !(Maybe Text),
    diskMountPoint :: !(Maybe FilePath),
    -- | Whether the owners of files count, which is said of a mounted volume.
    diskOwnership :: !Bool,
    -- | Nothing where diskutil does not say, as of another filesystem.
    diskEncryption :: !(Maybe Encryption)
  }
  deriving (Eq, Show)

-- | An encrypted volume locks when it is unmounted, and is unlocked before it
-- is mounted again.
data Encryption = Plain | Unlocked | Locked
  deriving (Eq, Show)

object :: Json -> Maybe (Map.Map Text Json)
object = \case
  JsonObject fields -> Just fields
  _ -> Nothing

array :: Json -> Maybe [Json]
array = \case
  JsonArray values -> Just values
  _ -> Nothing

string :: Text -> Map.Map Text Json -> Maybe Text
string key fields = case Map.lookup key fields of
  Just (JsonString value) -> Just value
  _ -> Nothing

document :: ByteString -> Maybe (Map.Map Text Json)
document = either (const Nothing) object . parseJsonBytes

-- | @diskutil info -plist@ as JSON.
readDiskInfo :: ByteString -> Maybe DiskInfo
readDiskInfo bytes = do
  fields <- document bytes
  uuid <- string "VolumeUUID" fields
  name <- string "VolumeName" fields
  pure
    DiskInfo
      { diskUuid = uuid,
        diskName = name,
        diskContainer = string "APFSContainerReference" fields,
        diskMountPoint = mfilter (not . null) (T.unpack <$> string "MountPoint" fields),
        diskOwnership = Map.lookup "GlobalPermissionsEnabled" fields == Just (JsonBool True),
        diskEncryption = case (Map.lookup "Encryption" fields, Map.lookup "Locked" fields) of
          (Just (JsonBool False), _) -> Just Plain
          (Just (JsonBool True), Just (JsonBool locked)) -> Just (if locked then Locked else Unlocked)
          _ -> Nothing
      }

-- | The name and UUID of each volume of @diskutil apfs list -plist@ as JSON.
-- Another shape is no answer, which is not the same as no volume.
readVolumes :: ByteString -> Maybe [(Text, Text)]
readVolumes bytes = do
  containers <- document bytes >>= Map.lookup "Containers" >>= array
  volumes <- traverse (\container -> object container >>= Map.lookup "Volumes" >>= array) containers
  traverse (object >=> named) (concat volumes)
  where
    named fields = (,) <$> string "Name" fields <*> string "APFSVolumeUUID" fields

-- | The processes of @lsof -Fpcn@, each with its id.
holders :: ByteString -> [Text]
holders = nubOrd . from . map (BS.splitAt 1) . BC.lines
  where
    from (("p", pid) : ("c", name) : rest) = (text name <> " (process " <> text pid <> ")") : from rest
    from (_ : rest) = from rest
    from [] = []
    text = TE.decodeUtf8Lenient

isVolumeUuid :: Text -> Bool
isVolumeUuid uuid = map T.length groups == [8, 4, 4, 4, 12] && all (T.all isHexDigit) groups
  where
    groups = T.splitOn "-" uuid

-- ---------------------------------------------------------------------------
-- The files
-- ---------------------------------------------------------------------------

-- | The lines of fstab that mount something at the folder of the store.
fstabLines :: FilePath -> ByteString -> [ByteString]
fstabLines nix = filter mounts . BC.lines
  where
    mounts line = case BC.words line of
      spec : at : _ -> not ("#" `BS.isPrefixOf` spec) && at == BC.pack nix
      _ -> False

-- | The volume, where a line of fstab names one by its UUID.
lineUuid :: ByteString -> Maybe Text
lineUuid line = case BC.words line of
  spec : _ -> mfilter isVolumeUuid (TE.decodeUtf8Lenient <$> BS.stripPrefix "UUID=" spec)
  [] -> Nothing

fstabLine :: FilePath -> Text -> ByteString
fstabLine nix uuid = BC.unwords ["UUID=" <> TE.encodeUtf8 uuid, BC.pack nix, "apfs", fstabOptions]

-- | The lines of fstab that are nova-nix's: those of its volume, and one
-- written as nova-nix writes it whose volume is gone.  Other installers write
-- the same options, so the line of a volume that is there is never theirs by
-- its form.
ownFstab :: FilePath -> Facts -> [ByteString]
ownFstab nix facts = filter own (factFstab facts)
  where
    own line = any (ours line) (lineUuid line)
    ours line uuid =
      uuid `elem` map volumeUuid (factVolumes facts)
        || uuid `elem` factGone facts && line == fstabLine nix uuid

-- | The script the boot job runs, under a name of nova-nix's, which is what
-- macOS lists among the login items, given the password's file where the
-- volume is encrypted.  Its path holds no quote.
bootScript :: FilePath -> Maybe FilePath -> Text -> ByteString
bootScript nix password uuid =
  BC.unlines $
    [ "#!/bin/sh",
      "# Mounts the nova-nix store when macOS starts."
    ]
      -- This fails where the volume is unlocked already, and the mount that
      -- follows is what counts.
      <> ["/usr/sbin/diskutil apfs unlockVolume " <> volume <> " -nomount -stdinpassphrase <'" <> BC.pack file <> "'" | Just file <- [password]]
      <> ["exec /usr/sbin/diskutil mount -mountPoint " <> BC.pack nix <> " " <> volume]
  where
    volume = TE.encodeUtf8 uuid

-- | The property list of the boot job, given the script, whose path holds
-- nothing that XML would read.
bootPlist :: FilePath -> ByteString
bootPlist script =
  BC.unlines
    [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>",
      "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">",
      "<plist version=\"1.0\">",
      "<dict>",
      "  <key>Label</key>",
      "  <string>" <> BC.pack bootLabel <> "</string>",
      "  <key>RunAtLoad</key>",
      "  <true/>",
      "  <key>ProgramArguments</key>",
      "  <array>",
      "    <string>" <> BC.pack script <> "</string>",
      "  </array>",
      "</dict>",
      "</plist>"
    ]

-- ---------------------------------------------------------------------------
-- Whose a volume is
-- ---------------------------------------------------------------------------

data Whose
  = Theirs
  | -- | Root's, with nothing in it but what macOS puts there.
    Unclaimed
  | Anothers
  | -- | Root's, and holding something.
    RootsOwn
  deriving (Eq, Show)

-- | Whose a volume is, given the user, the owner of the volume's root and
-- each name in it with its owner.
whoseRoot :: Word32 -> Word32 -> [(FilePath, Word32)] -> Whose
whoseRoot user owner held
  | owner == user = Theirs
  | owner /= rootUser = Anothers
  | all unused held = Unclaimed
  | otherwise = RootsOwn
  where
    unused (name, by) = name `elem` systemFolders && by == rootUser
    rootUser = 0

-- | What a look into a mounted volume found.
data Held = Held
  { heldOwnership :: !Bool,
    heldWhose :: !Whose,
    -- | Whether upstream Nix keeps a store on the volume too.
    heldUpstream :: !Bool,
    -- | Whether the daemon of an install for every user has its record or its
    -- program on the volume.
    heldEveryUser :: !Bool
  }
  deriving (Eq, Show)

-- | A volume with the store's label, in the container @\/@ is in.
data Volume = Volume
  { volumeUuid :: !Text,
    volumeMount :: !(Maybe FilePath),
    volumeEncryption :: !Encryption,
    -- | Nothing where the volume is not mounted and who looks is not root, or
    -- it is encrypted and there is no password; and where who looks is not
    -- root and may not read the mount point.
    volumeHeld :: !(Maybe Held)
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- What was found
-- ---------------------------------------------------------------------------

data NixFolder = NoNix | NixIsFolder | NixIsLink
  deriving (Eq, Show)

data Boot = Boot
  { -- | Whether there is anything of the job's: a file, or the job as
    -- launchd has it.
    bootPresent :: !Bool,
    -- | The volume of the store for which the job is loaded and written as
    -- nova-nix writes it.
    bootCurrent :: !(Maybe Text)
  }
  deriving (Eq, Show)

data Facts = Facts
  { -- | What is at the folder of the store, a link where synthetic.conf makes
    -- it one.
    factNix :: !NixFolder,
    -- | Whether synthetic.conf has the line that makes the folder, and
    -- whether nova-nix's own file is there.
    factSyntheticLine, factSyntheticFile :: !Bool,
    factVolumes :: ![Volume],
    -- | Another volume, mounted at the folder of the store.
    factOther :: !(Maybe Held),
    -- | The lines of fstab for the folder of the store.
    factFstab :: ![ByteString],
    -- | The volumes those lines name that are not there.
    factGone :: ![Text],
    factBoot :: !Boot,
    -- | Whether FileVault is on.
    factFileVault :: !Bool,
    -- | Whether nova-nix's folder is there, and the password's file in it.
    factSupport, factPassword :: !Bool,
    -- | Whether there is an install for every user, which root's look alone
    -- says.
    factEveryUser :: !Bool
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- The plans
-- ---------------------------------------------------------------------------

data Step
  = MakeNixFolder
  | CreateVolume
  | RecordVolume
  | -- | Mount it at the folder of the store and give it to the user.
    MountVolume
  | EncryptVolume
  | StartAtBoot
  | StopBootJob
  | -- | Remove the volume with this UUID, and all it holds.
    DeleteVolume !Text
  | ForgetNixFolder
  | -- | Take these lines out of fstab.
    ForgetVolume ![ByteString]
  | -- | Remove nova-nix's folder, with the password in it.
    RemoveSupport
  deriving (Eq, Show)

-- | What setting the volume up comes to, as the user's plan says it.
data VolumeWork
  = PlainVolume
  | EncryptedVolume
  | -- | The volume is there, and not all that mounts it at the folder of the
    -- store.
    VolumeInPlace
  | -- | The volume is there, and is to be encrypted.
    EncryptionInPlace
  deriving (Eq, Show)

setUpWork :: [Step] -> VolumeWork
setUpWork steps = case (CreateVolume `elem` steps, EncryptVolume `elem` steps) of
  (True, False) -> PlainVolume
  (True, True) -> EncryptedVolume
  (False, False) -> VolumeInPlace
  (False, True) -> EncryptionInPlace

data Refusal
  = EveryUserStore
  | NixLinked
  | -- | fstab mounts something there with this line, which is not nova-nix's.
    FstabMounts !Text
  | AnotherAtNix
  | TwoVolumes ![Text]
  | VolumeAnothers !Text
  | VolumeRootsOwn !Text
  | -- | Ownership is off on what @diskutil@ names so.
    OwnershipOff !Text
  | -- | Upstream Nix keeps a store on the volume too.
    UpstreamStore !Text
  | -- | The volume is encrypted, and there is no password for it.
    PasswordMissing !Text
  | -- | Encryption is asked for, and the volume at the folder is not
    -- nova-nix's to encrypt.
    EncryptsOwnAlone
  deriving (Eq, Show)

-- | Why one of the store's volumes is not the user's.
heldRefusals :: Volume -> [Refusal]
heldRefusals volume = case volumeHeld volume of
  Nothing -> []
  Just held
    | not (heldOwnership held) -> [OwnershipOff (volumeUuid volume)]
    | otherwise -> case heldWhose held of
        Anothers -> [VolumeAnothers (volumeUuid volume)]
        RootsOwn -> [VolumeRootsOwn (volumeUuid volume)]
        Theirs -> []
        Unclaimed -> []

volumeRefusals :: Facts -> [Refusal]
volumeRefusals facts =
  [EveryUserStore | factEveryUser facts]
    <> [TwoVolumes (map volumeUuid (factVolumes facts)) | length (factVolumes facts) > 1]
    <> concatMap heldRefusals (factVolumes facts)

planned :: [Refusal] -> [Step] -> Either (NonEmpty Refusal) [Step]
planned refusals steps = maybe (Right steps) Left (nonEmpty refusals)

-- | The steps that set the store's volume up, given the folder it is mounted
-- at.  A volume of the user's own that is mounted there is used as it is.
setUpSteps :: FilePath -> EncryptAsked -> Facts -> Either (NonEmpty Refusal) [Step]
setUpSteps nix asked facts = planned refusals (if isJust (factOther facts) then [] else steps)
  where
    ours = factVolumes facts
    refusals =
      [NixLinked | factNix facts == NixIsLink]
        <> [FstabMounts (TE.decodeUtf8Lenient line) | line <- factFstab facts, line `notElem` ownFstab nix facts]
        <> [AnotherAtNix | Just held <- [factOther facts], heldWhose held /= Theirs]
        <> [OwnershipOff (T.pack nix) | Just held <- [factOther facts], not (heldOwnership held)]
        <> [EncryptsOwnAlone | asked == EncryptAnyway, isJust (factOther facts)]
        <> volumeRefusals facts
        -- It could not be mounted after a restart.
        <> [PasswordMissing (volumeUuid volume) | not (factPassword facts), volume <- ours, volumeEncryption volume /= Plain]
    encrypting = asked == EncryptAnyway || factFileVault facts
    encryption = [EncryptVolume | encrypting, undone ((/= Plain) . volumeEncryption)]
    -- What is not done for this volume, or for the one to be made.
    undone done = case ours of
      [volume] -> not (done volume)
      _ -> True
    steps =
      [MakeNixFolder | factNix facts == NoNix || not (factSyntheticLine facts || factSyntheticFile facts)]
        <> [CreateVolume | null ours]
        <> [RecordVolume | undone (\volume -> factFstab facts == [fstabLine nix (volumeUuid volume)])]
        <> [MountVolume | undone (\volume -> volumeMount volume == Just nix && fmap heldWhose (volumeHeld volume) == Just Theirs)]
        <> encryption
        -- The job's script is another for an encrypted volume.
        <> [StartAtBoot | not (null encryption) || undone (\volume -> bootCurrent (factBoot facts) == Just (volumeUuid volume))]

-- | The steps that remove the store's volume and what mounts it, given the
-- folder it is mounted at.  The folder stays declared where something else
-- uses it.  A volume that upstream Nix manages a store on is left.
removeSteps :: FilePath -> Facts -> Either (NonEmpty Refusal) [Step]
removeSteps nix facts = planned (volumeRefusals facts <> upstream <> unreadable) steps
  where
    ours = factVolumes facts
    own = ownFstab nix facts
    upstream = [UpstreamStore (volumeUuid volume) | volume <- ours, any heldUpstream (volumeHeld volume)]
    -- Whose an encrypted volume is cannot be read without its password once
    -- it is unmounted, which locks it.
    unreadable = [PasswordMissing (volumeUuid volume) | not (factPassword facts), volume <- ours, volumeEncryption volume /= Plain, isNothing (volumeMount volume)]
    present = not (null ours && null own) || bootPresent (factBoot facts) || factSyntheticFile facts || factSupport facts
    elsewise = isJust (factOther facts) || length own < length (factFstab facts)
    -- The volume goes after its records: where a run was cut short, it still
    -- says that they are nova-nix's.
    steps =
      [StopBootJob | bootPresent (factBoot facts)]
        <> [ForgetNixFolder | present, not elsewise, factSyntheticFile facts || factSyntheticLine facts]
        <> [ForgetVolume own | not (null own)]
        <> map (DeleteVolume . volumeUuid) ours
        -- A password with no volume that goes may be that of one that the look
        -- does not know, such as one renamed, where something else is at the
        -- folder.
        <> [RemoveSupport | factSupport facts, not (factPassword facts && null ours && elsewise)]

-- ---------------------------------------------------------------------------
-- The words
-- ---------------------------------------------------------------------------

describeStep :: Step -> Text
describeStep = \case
  MakeNixFolder -> "have macOS make /nix"
  CreateVolume -> "create the APFS volume " <> label
  RecordVolume -> "record the volume in /etc/fstab"
  MountVolume -> "mount the volume at /nix and make it yours"
  EncryptVolume -> "encrypt nova-nix's volume"
  StartAtBoot -> "have macOS mount the volume at boot"
  StopBootJob -> "remove the job that mounts the volume at boot"
  DeleteVolume uuid -> "delete the volume " <> label <> " (" <> uuid <> "), with the store and everything else on it"
  ForgetNixFolder -> "stop macOS from making /nix"
  ForgetVolume _ -> "take the volume out of /etc/fstab"
  RemoveSupport -> "remove nova-nix's folder in /Library/Application Support, with the volume's password if it has one"
  where
    label = "'" <> T.pack volumeLabel <> "'"

refusalText :: Refusal -> Text
refusalText = \case
  EveryUserStore -> posixEveryUserText
  NixLinked -> "/nix is a symbolic link, or /etc/synthetic.conf makes it one; remove the link or that line, restart, then run this again"
  FstabMounts line -> "/etc/fstab mounts something at /nix that is not nova-nix's, so it is left as it is: " <> line <> " (to remove that line, run: sudo vifs)"
  AnotherAtNix -> "another volume is mounted at /nix, and it is not yours"
  TwoVolumes uuids -> "there is more than one volume named '" <> T.pack volumeLabel <> "' (" <> T.intercalate ", " uuids <> "); delete those not in use with diskutil apfs deleteVolume, then run this again"
  VolumeAnothers uuid -> "the volume " <> uuid <> " belongs to another account"
  VolumeRootsOwn uuid -> "the volume " <> uuid <> " is root's and holds something, so it is left alone"
  OwnershipOff named -> "ownership is off on " <> named <> ", so whose it is cannot be told; to turn it on, run: sudo diskutil enableOwnership " <> named
  UpstreamStore uuid -> "upstream Nix keeps a store on the volume " <> uuid <> " too, so it is not deleted"
  PasswordMissing uuid -> "the volume " <> uuid <> " is encrypted, and " <> passwordFile <> ", which holds its password, is not there, so the volume is left as it is; put the password in that file, with no newline, for root alone and with mode 0600, and run this again. Another macOS system on this disk that uses the volume has the password in the same file of its own. Where the password is lost, to give up the store on the volume, run: sudo diskutil apfs deleteVolume " <> uuid
  EncryptsOwnAlone -> "the volume mounted at /nix is not one nova-nix made, so --encrypt does not apply to it"
  where
    passwordFile = T.pack ("/" <> supportFolder <> "/" <> passwordName)

-- | Why root has no store of one user.
rootAccountText :: Text
rootAccountText = "the store of one user is not root's; run this as the account to install for"

-- | What the part of @self install@ or @self uninstall@ that is root's says of
-- its steps.
selfPlan :: StorePart -> Either (NonEmpty Refusal) [Step] -> Either Text (SelfPlan Step again)
selfPlan part = either (Left . refusedWith refusalText) (Right . plan)
  where
    plan steps =
      SelfPlan
        { selfVerb = verb,
          selfSteps = steps,
          selfDescribe = describeStep,
          selfChanges = const [],
          selfNothing = [nothing],
          selfNotes = [],
          selfConsent = consent,
          selfQuestion = "This will be done:" : map (("  " <>) . describeStep) steps,
          selfFinished = finished steps,
          selfAfter = pure (),
          selfEscalation = Nothing
        }
    (verb, consent, nothing, finished) = case part of
      -- The run of the user's says how an install ended.
      SetUpStore _ -> ("install", UnlessNo, "/nix is set up already; nothing was changed.", encrypted)
      TakeDownStore -> ("uninstall", OnlyOnYes, "Nothing of nova-nix's holds /nix; nothing was changed.", removed)
    encrypted steps = ["macOS goes on encrypting the volume in the background." | EncryptVolume `elem` steps]
    removed steps =
      ["The volume of the store is removed." | any deletes steps]
        <> ["macOS removes the empty /nix at the next restart." | ForgetNixFolder `elem` steps]
    deletes = \case
      DeleteVolume _ -> True
      _ -> False
