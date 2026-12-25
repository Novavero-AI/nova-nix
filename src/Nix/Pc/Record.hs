-- | The JSON of what nova-nix records of a PC: the record itself, and the plan
-- of each generation.  Reading takes back what writing gave, and nothing else:
-- what another nova-nix wrote in another form is no record.
module Nix.Pc.Record
  ( stateJson,
    readState,
    planJson,
    readRecordedPlan,
  )
where

import Control.Monad ((>=>))
import Data.Bits (Bits, toIntegralSized)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Nix.Hash (bytesToHexText, hexToBytes)
import Nix.Json (Json (..))
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Pc.PathList (PathEdit (..), entryText, recordedEntry)
import Nix.Pc.Plan (About (..), Package (..), Plan (..), Setting (..), programsEntry)
import Nix.Pc.ProfilePath (pathText, recordedPath)
import Nix.Pc.Registry (RegistryPlace, RegistryValue (..), keyText, placeKey, placeName, recordedKey, recordedPlace)
import Nix.Pc.State (Container (..), ContentHash (..), FileState (..), GenerationMade (..), Held (..), HeldFile (..), HeldPath (..), HeldValue (..), KeptName (..), OriginalEntry (..), OriginalFile (..), Pending (..), State (..), Step (..))
import Nix.Profile.Generation (EpochSeconds (..), GenerationNumber (..))
import Nix.Store.Path (StoreDir, parseStorePathBaseName, storePathBasename)

-- ---------------------------------------------------------------------------
-- The record
-- ---------------------------------------------------------------------------

-- | The forms of the record and of a generation's plan.  A nova-nix that
-- reads another form refuses these, and this one refuses its.
stateForm, recordedPlanForm :: Text
stateForm = "pc-state-1"
recordedPlanForm = "pc-generation-1"

-- | The record as JSON.
stateJson :: State -> Json
stateJson state =
  object
    [ ("form", JsonString stateForm),
      ("run", number (stateRun state)),
      ("current", orNull generationJson (stateCurrent state)),
      ("generations", listJson madeJson (stateGenerations state)),
      ("held", heldJson (stateHeld state)),
      ("made", listJson containerJson (Set.toAscList (stateMade state))),
      ("pending", orNull pendingJson (statePending state))
    ]
  where
    generationJson (GenerationNumber n) = number n
    madeJson (GenerationMade generation (EpochSeconds seconds)) = object [("number", generationJson generation), ("time", number seconds)]

-- | The record that 'stateJson' wrote, or nothing where the JSON is not one.
readState :: Json -> Maybe State
readState value = do
  fields <- formed stateForm value
  State
    <$> at "run" readNumber fields
    <*> at "current" (readOrNull readGeneration) fields
    <*> at "generations" (readEach readMade) fields
    <*> at "held" readHeld fields
    <*> (Set.fromList <$> at "made" (readEach readContainer) fields)
    <*> at "pending" (readOrNull readPending) fields
  where
    readGeneration = fmap GenerationNumber . readNumber
    readMade made = do
      fields <- readObject made
      GenerationMade <$> at "number" readGeneration fields <*> (EpochSeconds <$> at "time" readNumber fields)

heldJson :: Held -> Json
heldJson (Held files values path) =
  object
    [ ("files", listJson fileJson (Map.toAscList files)),
      ("values", listJson valueJson (Map.toAscList values)),
      ("path", orNull pathJson path)
    ]
  where
    fileJson (name, HeldFile original (ContentHash written)) =
      object [("path", JsonString (pathText name)), ("original", originalJson original), ("written", JsonString written)]
    originalJson original = case original of
      NoOriginal -> JsonNull
      OriginalInPlace -> JsonString inPlace
      OriginalKept name contents -> fileStateJson (TheirFile name contents)
    valueJson (place, HeldValue original written about) =
      object (placeFields place <> [("original", orNull registryJson original), ("written", registryJson written), ("about", aboutJson about)])
    pathJson (HeldPath before entries) =
      object [("before", orNull registryJson before), ("entries", listJson entryJson (Map.toAscList entries))]
    entryJson (entry, original) =
      object [("entry", JsonString (entryText entry)), ("added", JsonBool (original == EntryAdded))]

readHeld :: Json -> Maybe Held
readHeld held = do
  fields <- readObject held
  Held . Map.fromList
    <$> at "files" (readEach readHeldFile) fields
    <*> (Map.fromList <$> at "values" (readEach readValue) fields)
    <*> at "path" (readOrNull readPath) fields
  where
    readHeldFile file = do
      fields <- readObject file
      path <- recordedPath <$> at "path" readText fields
      original <- at "original" readOriginal fields
      written <- at "written" readText fields
      pure (path, HeldFile original (ContentHash written))
    readOriginal original = case original of
      JsonString word | word == inPlace -> Just OriginalInPlace
      _ -> do
        state <- readFileState original
        case state of
          NoFile -> Just NoOriginal
          OurFile _ -> Nothing
          TheirFile name contents -> Just (OriginalKept name contents)
    readValue value = do
      fields <- readObject value
      place <- readPlace fields
      (,) place <$> (HeldValue <$> at "original" (readOrNull readRegistry) fields <*> at "written" readRegistry fields <*> at "about" readAbout fields)
    readPath path = do
      fields <- readObject path
      HeldPath <$> at "before" (readOrNull readRegistry) fields <*> (Map.fromList <$> at "entries" (readEach readEntry) fields)
    readEntry entry = do
      fields <- readObject entry
      name <- recordedEntry <$> at "entry" readText fields
      added <- at "added" readFlag fields
      pure (name, if added then EntryAdded else EntryWasThere)

-- | The word that stands for an original that was left where it is.
inPlace :: Text
inPlace = "in place"

pendingJson :: Pending -> Json
pendingJson (Pending steps made) = object [("steps", listJson stepJson steps), ("made", listJson containerJson (Set.toAscList made))]

readPending :: Json -> Maybe Pending
readPending pending = do
  fields <- readObject pending
  Pending <$> at "steps" (readEach readStep) fields <*> (Set.fromList <$> at "made" (readEach readContainer) fields)

stepJson :: Step -> Json
stepJson step = case step of
  FileStep path old new ->
    object [("kind", JsonString "file"), ("path", JsonString (pathText path)), ("old", fileStateJson old), ("new", fileStateJson new)]
  ValueStep place old new about ->
    object (placeFields place <> [("kind", JsonString "value"), ("old", orNull registryJson old), ("new", orNull registryJson new), ("about", aboutJson about)])
  PathStep old new (PathEdit added removed) ->
    object
      [ ("kind", JsonString "path"),
        ("old", orNull registryJson old),
        ("new", orNull registryJson new),
        ("added", listJson entryJson added),
        ("removed", listJson entryJson removed)
      ]
  where
    entryJson = JsonString . entryText

readStep :: Json -> Maybe Step
readStep step = do
  fields <- readObject step
  kind <- at "kind" readText fields
  case kind of
    "file" -> FileStep . recordedPath <$> at "path" readText fields <*> at "old" readFileState fields <*> at "new" readFileState fields
    "value" -> ValueStep <$> readPlace fields <*> at "old" readRegistryOrNone fields <*> at "new" readRegistryOrNone fields <*> at "about" readAbout fields
    "path" -> PathStep <$> at "old" readRegistryOrNone fields <*> at "new" readRegistryOrNone fields <*> (PathEdit <$> at "added" readEntries fields <*> at "removed" readEntries fields)
    _ -> Nothing
  where
    readRegistryOrNone = readOrNull readRegistry
    readEntries = readEach (fmap recordedEntry . readText)

fileStateJson :: FileState -> Json
fileStateJson state = case state of
  NoFile -> JsonNull
  OurFile (ContentHash contents) -> object [("sha256", JsonString contents)]
  TheirFile (KeptName name) (ContentHash contents) -> object [("sha256", JsonString contents), ("kept", JsonString name)]

readFileState :: Json -> Maybe FileState
readFileState JsonNull = Just NoFile
readFileState state = do
  fields <- readObject state
  contents <- ContentHash <$> at "sha256" readText fields
  case Map.lookup "kept" fields of
    Nothing -> Just (OurFile contents)
    Just name -> (`TheirFile` contents) . KeptName <$> readText name

containerJson :: Container -> Json
containerJson container = case container of
  KeyContainer key -> object [("key", JsonString (keyText key))]
  FolderContainer folder -> object [("folder", JsonString (pathText folder))]

readContainer :: Json -> Maybe Container
readContainer container = do
  fields <- readObject container
  case Map.lookup "folder" fields of
    Just folder -> FolderContainer . recordedPath <$> readText folder
    Nothing -> KeyContainer <$> (at "key" readText fields >>= recordedKey)

-- ---------------------------------------------------------------------------
-- A generation's plan
-- ---------------------------------------------------------------------------

-- | A plan as a generation keeps it: each file by its contents, each value as
-- the registry holds it, and each package by its name in a store, wherever the
-- store is.
planJson :: Plan ContentHash -> Json
planJson (Plan settings) = object [("form", JsonString recordedPlanForm), ("changes", listJson settingJson settings)]
  where
    settingJson setting = case setting of
      FileSetting path (ContentHash contents) -> object [("kind", JsonString "file"), ("path", JsonString (pathText path)), ("sha256", JsonString contents)]
      ValueSetting place value about -> object (placeFields place <> [("kind", JsonString "value"), ("value", registryJson value), ("about", aboutJson about)])
      EntrySetting entry -> object [("kind", JsonString "pathEntry"), ("entry", JsonString (entryText entry))]
      PackageSetting (Package derivation output path _) ->
        object
          [ ("kind", JsonString "package"),
            ("derivation", storePathJson derivation),
            ("output", JsonString output),
            ("path", storePathJson path)
          ]
    storePathJson = JsonString . storePathBasename

-- | The plan that 'planJson' wrote, for packages in a store directory, or
-- nothing where the JSON is not one.
readRecordedPlan :: StoreDir -> Json -> Maybe (Plan ContentHash)
readRecordedPlan storeDir value = formed recordedPlanForm value >>= fmap Plan . at "changes" (readEach readSetting)
  where
    readSetting setting = do
      fields <- readObject setting
      kind <- at "kind" readText fields
      case kind of
        "file" -> FileSetting . recordedPath <$> at "path" readText fields <*> (ContentHash <$> at "sha256" readText fields)
        "value" -> ValueSetting <$> readPlace fields <*> at "value" readRegistry fields <*> at "about" readAbout fields
        "pathEntry" -> EntrySetting . recordedEntry <$> at "entry" readText fields
        "package" -> do
          path <- at "path" readStorePath fields
          entry <- either (const Nothing) Just (programsEntry storeDir path)
          derivation <- at "derivation" readStorePath fields
          output <- at "output" readText fields
          pure (PackageSetting (Package derivation output path entry))
        _ -> Nothing
    readStorePath = readText >=> parseStorePathBaseName

-- ---------------------------------------------------------------------------
-- The parts of both
-- ---------------------------------------------------------------------------

placeFields :: RegistryPlace -> [(Text, Json)]
placeFields place = [("key", JsonString (keyText (placeKey place))), ("name", JsonString (anyCaseText (placeName place)))]

readPlace :: Map Text Json -> Maybe RegistryPlace
readPlace fields = do
  key <- at "key" readText fields
  at "name" readText fields >>= recordedPlace key

registryJson :: RegistryValue -> Json
registryJson (RegistryValue kind bytes) = object [("type", number kind), ("hex", JsonString (bytesToHexText bytes))]

readRegistry :: Json -> Maybe RegistryValue
readRegistry value = do
  fields <- readObject value
  RegistryValue <$> at "type" readNumber fields <*> (at "hex" readText fields >>= hexToBytes)

aboutJson :: About -> Json
aboutJson (About option area) = object [("option", orNull JsonString option), ("area", orNull JsonString area)]

readAbout :: Json -> Maybe About
readAbout about = do
  fields <- readObject about
  About <$> at "option" (readOrNull readText) fields <*> at "area" (readOrNull readText) fields

object :: [(Text, Json)] -> Json
object = JsonObject . Map.fromList

listJson :: (a -> Json) -> [a] -> Json
listJson toJson = JsonArray . map toJson

orNull :: (a -> Json) -> Maybe a -> Json
orNull = maybe JsonNull

number :: (Integral a) => a -> Json
number = JsonInt . toInteger

-- | The fields of an object that says it is of a form.
formed :: Text -> Json -> Maybe (Map Text Json)
formed form value = do
  fields <- readObject value
  found <- at "form" readText fields
  if found == form then Just fields else Nothing

-- | Read a field that has to be there.
at :: Text -> (Json -> Maybe a) -> Map Text Json -> Maybe a
at name reading fields = Map.lookup name fields >>= reading

readObject :: Json -> Maybe (Map Text Json)
readObject value = case value of
  JsonObject fields -> Just fields
  _ -> Nothing

readText :: Json -> Maybe Text
readText value = case value of
  JsonString text -> Just text
  _ -> Nothing

readFlag :: Json -> Maybe Bool
readFlag value = case value of
  JsonBool flag -> Just flag
  _ -> Nothing

readNumber :: (Integral a, Bits a) => Json -> Maybe a
readNumber value = case value of
  JsonInt n -> toIntegralSized n
  _ -> Nothing

readEach :: (Json -> Maybe a) -> Json -> Maybe [a]
readEach reading value = case value of
  JsonArray items -> traverse reading items
  _ -> Nothing

readOrNull :: (Json -> Maybe a) -> Json -> Maybe (Maybe a)
readOrNull reading value = case value of
  JsonNull -> Just Nothing
  _ -> Just <$> reading value
