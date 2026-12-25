-- | Compare what a plan wants, what nova-nix holds and what is on the PC, and
-- say what has to change.
--
-- An item is in the state nova-nix left it in, or in the one the plan wants,
-- or somebody else changed it.  Only somebody else's change is not
-- nova-nix's to undo: it is left as it is and named, unless the user asks for
-- it to be replaced.  A value the user had first, or a file, is what giving an
-- item back puts there again, however many plans set the item in between.
module Nix.Pc.Compare
  ( -- * What there is to look at
    Claim (..),
    fileClaims,
    valueClaims,
    wantedEntries,

    -- * What has to change
    HandChanges (..),
    LeftBecause (..),
    Comparison (..),
    compareFound,

    -- * Changing a PATH value
    editedPath,
  )
where

import Data.Containers.ListUtils (nubOrdOn)
import Data.Map.Merge.Strict (mapMissing, merge, zipWithMatched)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe, maybeToList)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import Nix.Pc.PathList (PathEdit (..), PathEntry, Variables, applyEdit, hasEntry, namesVariable, withVariables)
import Nix.Pc.Plan (About, Item (..), Plan (..), Setting (..), settingItem)
import Nix.Pc.ProfilePath (ProfilePath)
import Nix.Pc.Registry (RegistryPlace, RegistryValue (..), expandingValue, expandsVariables, valueText, withText)
import Nix.Pc.State (ContentHash, FileState (..), Held (..), HeldFile (..), HeldPath (..), HeldValue (..), KeptName (..), OriginalEntry (..), OriginalFile (..), State (..), Step (..), fileContents, keptOriginals)

-- ---------------------------------------------------------------------------
-- What there is to look at
-- ---------------------------------------------------------------------------

-- | Why an item is looked at.
data Claim held wanted
  = -- | The plan wants it, and nova-nix may hold it already.
    Wanted !(Maybe held) !wanted
  | -- | Nova-nix holds it, and the plan no longer names it.
    Unwanted !held
  deriving (Eq, Show)

claims :: (Ord item) => Map item held -> Map item wanted -> Map item (Claim held wanted)
claims = merge (mapMissing (const Unwanted)) (mapMissing (const (Wanted Nothing))) (zipWithMatched (const (Wanted . Just)))

-- | The files to look at.
fileClaims :: Held -> Plan ContentHash -> Map ProfilePath (Claim HeldFile ContentHash)
fileClaims held plan = claims (heldFiles held) (Map.fromList [(path, contents) | FileSetting path contents <- planSettings plan])

-- | The registry values to look at.
valueClaims :: Held -> Plan ContentHash -> Map RegistryPlace (Claim HeldValue (RegistryValue, About))
valueClaims held plan = claims (heldValues held) (Map.fromList [(place, (value, about)) | ValueSetting place value about <- planSettings plan])

-- | The @PATH@ entries a plan wants, those of its packages among them, in its
-- order.
wantedEntries :: Plan ContentHash -> [PathEntry]
wantedEntries plan = [entry | EntryItem entry <- map settingItem (planSettings plan)]

-- ---------------------------------------------------------------------------
-- What has to change
-- ---------------------------------------------------------------------------

-- | What to do with an item that somebody changed after nova-nix set it.
data HandChanges
  = -- | Leave it and name it.
    LeaveHandChanges
  | -- | Replace it, and keep a file that is replaced.
    ReplaceHandChanges
  deriving (Eq, Show)

-- | Why an item that differs from what is wanted is left as it is.
data LeftBecause
  = -- | Somebody changed it after nova-nix set it.
    ChangedByHand
  | -- | It cannot be read or set, for this reason.
    CannotChange !Text
  deriving (Eq, Show)

-- | What a comparison comes to.
data Comparison = Comparison
  { -- | The changes to make, in order.
    comparedSteps :: ![Step],
    -- | What nova-nix holds once they are made.
    comparedHeld :: !Held,
    -- | The items left as they are, which stay held where they were.
    comparedLeft :: ![(Item, LeftBecause)],
    -- | The kept files that no longer have to be, with the contents each was
    -- kept with: the user put the same contents back.
    comparedRedundant :: !(Map KeptName ContentHash)
  }
  deriving (Eq, Show)

-- | What becomes of one item: what is held of it from now on and the change
-- to make, or why it is left.
data Verdict held change
  = Settled !(Maybe held) !(Maybe change)
  | LeftAlone !LeftBecause

-- | Compare each item with what was found of it: its state, or why that
-- cannot be read or set.
compareFound ::
  HandChanges ->
  State ->
  Variables ->
  Map ProfilePath (Claim HeldFile ContentHash, Either Text (Maybe ContentHash)) ->
  Map RegistryPlace (Claim HeldValue (RegistryValue, About), Either Text (Maybe RegistryValue)) ->
  [PathEntry] ->
  Either Text (Maybe RegistryValue) ->
  Comparison
compareFound hand state variables files values entries path =
  Comparison
    { comparedSteps = steps,
      comparedHeld = after,
      comparedLeft = leftOf FileItem fileVerdicts <> leftOf ValueItem valueVerdicts <> pathLeft,
      comparedRedundant = keptOriginals held `Map.withoutKeys` stillKept
    }
  where
    held = stateHeld state
    fileVerdicts = numbered (\name (claim, found) -> (claim, judged (fileVerdict hand name claim) found)) (stateRun state + 1) files
    valueVerdicts = Map.map (\(claim, found) -> (claim, judged (valueVerdict hand claim) found)) values
    (pathHeld, pathStep, pathLeft) = pathVerdict hand variables (heldPath held) entries path
    after = Held (heldAfter fileVerdicts) (heldAfter valueVerdicts) pathHeld
    steps =
      [FileStep name old new | (name, (_, Settled _ (Just (old, new)))) <- Map.toAscList fileVerdicts]
        <> [ValueStep place old new about | (place, (_, Settled _ (Just (old, new, about)))) <- Map.toAscList valueVerdicts]
        <> maybeToList pathStep
    stillKept = Map.keysSet (keptOriginals after) <> Set.fromList [name | FileStep _ _ (TheirFile name _) <- steps]

judged :: (found -> Verdict held change) -> Either Text found -> Verdict held change
judged = either (LeftAlone . CannotChange)

-- | Give each item a name to keep a file under, which no other file of this
-- run or of an earlier one has.
numbered :: (KeptName -> a -> b) -> Word64 -> Map item a -> Map item b
numbered judge run = snd . Map.mapAccum (\n item -> (n + 1, judge (name n) item)) (1 :: Int)
  where
    name n = KeptName (T.pack (show run <> "-" <> show n))

heldAfter :: Map item (Claim held wanted, Verdict held change) -> Map item held
heldAfter = Map.mapMaybe $ \(claim, verdict) -> case (verdict, claim) of
  (Settled holding _, _) -> holding
  (LeftAlone _, Wanted holding _) -> holding
  (LeftAlone _, Unwanted holding) -> Just holding

leftOf :: (item -> Item) -> Map item (claim, Verdict held change) -> [(Item, LeftBecause)]
leftOf toItem verdicts = [(toItem item, why) | (item, (_, LeftAlone why)) <- Map.toAscList verdicts]

-- ---------------------------------------------------------------------------
-- Files
-- ---------------------------------------------------------------------------

-- | What becomes of a file, given the name to keep it under should it be the
-- user's and be replaced, and the contents at its path now.
fileVerdict :: HandChanges -> KeptName -> Claim HeldFile ContentHash -> Maybe ContentHash -> Verdict HeldFile (FileState, FileState)
fileVerdict hand name claim now = case claim of
  Wanted Nothing wanted
    | now == Just wanted -> Settled (Just (HeldFile OriginalInPlace wanted)) Nothing
    | otherwise -> setTo wanted theirs theirOriginal
  Wanted (Just (HeldFile original written)) wanted
    | now == Just wanted -> Settled (Just (HeldFile (fst (wantedOver original wanted)) wanted)) Nothing
    | now /= Just written, LeaveHandChanges <- hand -> LeftAlone ChangedByHand
    | OriginalInPlace <- original -> setTo wanted theirs theirOriginal
    | otherwise -> setTo wanted (present written) original
  Unwanted (HeldFile original written) -> case original of
    OriginalInPlace -> Settled Nothing Nothing
    NoOriginal -> giveBack written NoFile
    OriginalKept kept contents -> giveBack written (TheirFile kept contents)
  where
    theirs = maybe NoFile (TheirFile name) now
    theirOriginal = maybe NoOriginal (OriginalKept name) now
    -- The file at the path: the one nova-nix wrote, or else the user's.
    present written
      | now == Just written = OurFile written
      | otherwise = theirs
    setTo wanted old original =
      let (from, new) = wantedOver original wanted
       in Settled (Just (HeldFile from wanted)) (Just (old, new))
    giveBack written back
      | now == fileContents back = Settled Nothing Nothing
      | now /= Just written, LeaveHandChanges <- hand = LeftAlone ChangedByHand
      | otherwise = Settled Nothing (Just (present written, back))

-- | How the contents a plan wants come to a path whose original is this one,
-- and what the original is then.  Where they are the original's own, the
-- original goes back.
wantedOver :: OriginalFile -> ContentHash -> (OriginalFile, FileState)
wantedOver original wanted = case original of
  OriginalKept kept contents | contents == wanted -> (OriginalInPlace, TheirFile kept contents)
  _ -> (original, OurFile wanted)

-- ---------------------------------------------------------------------------
-- Registry values
-- ---------------------------------------------------------------------------

-- | What becomes of a registry value, given the one there now.
valueVerdict ::
  HandChanges ->
  Claim HeldValue (RegistryValue, About) ->
  Maybe RegistryValue ->
  Verdict HeldValue (Maybe RegistryValue, Maybe RegistryValue, About)
valueVerdict hand claim now = case claim of
  Wanted Nothing (wanted, about) -> setTo wanted about now
  Wanted (Just (HeldValue original written _)) (wanted, about)
    | byHand [Just wanted, Just written] -> LeftAlone ChangedByHand
    | otherwise -> setTo wanted about original
  Unwanted (HeldValue original written about)
    -- Nothing of nova-nix's is there, whoever set the value since.
    | now == original || original == Just written -> Settled Nothing Nothing
    | byHand [Just written] -> LeftAlone ChangedByHand
    | otherwise -> Settled Nothing (Just (now, original, about))
  where
    byHand known = hand == LeaveHandChanges && now `notElem` known
    setTo wanted about original =
      Settled
        (Just (HeldValue original wanted about))
        (if now == Just wanted then Nothing else Just (now, Just wanted, about))

-- ---------------------------------------------------------------------------
-- PATH entries
-- ---------------------------------------------------------------------------

-- | What becomes of one entry.
data EntryVerdict
  = EntryStays !(Maybe OriginalEntry)
  | EntryAdds !OriginalEntry
  | EntryGoes
  | EntryLeft !LeftBecause

-- | What becomes of the @PATH@: what is held of it from now on, the one
-- change that makes every entry right, and the entries that are left.
pathVerdict ::
  HandChanges ->
  Variables ->
  Maybe HeldPath ->
  [PathEntry] ->
  Either Text (Maybe RegistryValue) ->
  (Maybe HeldPath, Maybe Step, [(Item, LeftBecause)])
pathVerdict hand variables held wanted found = case found of
  Left why -> (held, Nothing, everyEntry why)
  Right now -> case traverse valueText now of
    Nothing -> (held, Nothing, everyEntry "the user's PATH is not a text in the registry")
    Just text ->
      let verdicts = [(entry, claim, entryVerdict hand variables now text entry claim) | (entry, claim) <- claimed]
          edit = PathEdit [writtenIn variables now entry | (entry, _, EntryAdds _) <- verdicts] [entry | (entry, _, EntryGoes) <- verdicts]
          entries = Map.fromList (mapMaybe holding verdicts)
          before = maybe now pathBefore held
       in ( if Map.null entries then Nothing else Just (HeldPath before entries),
            if edit == PathEdit [] [] then Nothing else (\new -> PathStep now new edit) <$> editedPath variables before edit now,
            [(EntryItem entry, why) | (entry, _, EntryLeft why) <- verdicts]
          )
  where
    -- By the folder each names, since this plan may name one by a variable and
    -- the one before it in full.
    folder = withVariables variables
    heldEntries = maybe [] (Map.toAscList . pathEntries) held
    heldFolders = Map.fromList [(folder entry, original) | (entry, original) <- heldEntries]
    wantedFolders = Set.fromList (map folder wanted)
    claimed =
      [(entry, Wanted (Map.lookup (folder entry) heldFolders) ()) | entry <- nubOrdOn folder wanted]
        <> [(entry, Unwanted original) | (entry, original) <- heldEntries, folder entry `Set.notMember` wantedFolders]
    everyEntry why = [(EntryItem entry, CannotChange why) | (entry, _) <- claimed]
    holding (entry, claim, verdict) =
      (,) entry <$> case verdict of
        EntryStays original -> original
        EntryAdds original -> Just original
        EntryGoes -> Nothing
        EntryLeft _ -> case claim of
          Wanted original () -> original
          Unwanted original -> Just original

entryVerdict :: HandChanges -> Variables -> Maybe RegistryValue -> Maybe Text -> PathEntry -> Claim OriginalEntry () -> EntryVerdict
entryVerdict hand variables now text entry claim = case claim of
  Wanted original ()
    | there -> EntryStays (Just (fromMaybe EntryWasThere original))
    | Just _ <- original, LeaveHandChanges <- hand -> EntryLeft ChangedByHand
    | maybe False (not . expandsVariables) now && namesVariable (writtenIn variables now entry) ->
        EntryLeft (CannotChange "the user's PATH is of the type REG_SZ, in which Windows puts in no variables, and the one it names is not set here; write the folder in full")
    | otherwise -> EntryAdds (fromMaybe EntryAdded original)
  Unwanted EntryAdded | there -> EntryGoes
  Unwanted _ -> EntryStays Nothing
  where
    there = maybe False (hasEntry variables entry) text

-- | The user's @PATH@ after a change to its entries, given what it was before
-- nova-nix first set one.  It keeps its type.  With the text it has now it
-- stays the very value it is, and with the text it had first it is that value
-- again, or none.  'Nothing' for a value that holds no text.
editedPath :: Variables -> Maybe RegistryValue -> PathEdit -> Maybe RegistryValue -> Maybe (Maybe RegistryValue)
editedPath variables before (PathEdit added removed) now = edited <$> traverse valueText now
  where
    edited text = case applyEdit variables (PathEdit (map (writtenIn variables now) added) removed) text of
      same | same == text -> now
      changed -> changed >>= valueOf
    valueOf text
      | T.null text && isNothing before = Nothing
      | Just first <- before, valueText first == Just text, valueType first == valueType current = Just first
      | otherwise = Just (withText text current)
    -- A PATH of nova-nix's own is of the type in which variables are put in.
    current = fromMaybe (expandingValue T.empty) now

-- | An entry as it is written in a @PATH@: with the values of its variables
-- where the @PATH@ is of the type in which Windows does not put them in.
writtenIn :: Variables -> Maybe RegistryValue -> PathEntry -> PathEntry
writtenIn variables path
  | maybe True expandsVariables path = id
  | otherwise = withVariables variables
