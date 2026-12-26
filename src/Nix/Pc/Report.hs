-- | What a command of @nova-nix pc@ says of a change: the lines of what it
-- changes, what is left as it is and why, and what there is to know when it is
-- done.
module Nix.Pc.Report
  ( -- * Changes
    stepLines,
    counted,
    leftLine,

    -- * Once they are made
    madeLines,

    -- * Once they are taken back
    undoingLines,
    stoppedLines,

    -- * Generations
    generationLines,
    numberText,
  )
where

import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Pc.Compare (LeftBecause (..))
import Nix.Pc.PathList (PathEdit (..), entryText)
import Nix.Pc.Plan (About (..), Item (..), entryPackage, itemText)
import Nix.Pc.ProfilePath (pathText)
import Nix.Pc.Registry (RegistryPlace, keyText, placeShownName, placeText, shownValue, variableName)
import Nix.Pc.Run (Ending (..), Undoing (..), leftBehind)
import Nix.Pc.State (Container (..), FileState (..), GenerationMade (..), KeptName, Pending (..), State (..), Step (..), keptOriginals, stepItems)
import Nix.Profile.Generation (GenerationNumber (..), generationDate)
import Nix.Store.Path (StorePath (spName))

-- ---------------------------------------------------------------------------
-- Changes
-- ---------------------------------------------------------------------------

-- | The changes of some steps, a line for each: what kind of thing it is, its
-- name, and what becomes of it.
stepLines :: [Step] -> [Text]
stepLines steps =
  [T.intercalate "  " [T.justifyLeft kindWidth ' ' kind, T.justifyLeft nameWidth ' ' name, change] | (kind, name, change) <- rows]
  where
    rows = concatMap stepRows steps
    kindWidth = widest [T.length kind | (kind, _, _) <- rows]
    nameWidth = widest [T.length name | (_, name, _) <- rows]
    widest = foldl' max 0

stepRows :: Step -> [(Text, Text, Text)]
stepRows step = case step of
  FileStep path old new -> [("file", pathText path, fileChange old new)]
  ValueStep place old new about -> [valueRow place about (shownOrNone old <> " -> " <> shownOrNone new)]
  PathStep _ _ (PathEdit added removed) ->
    [maybe ("path", entryText entry, "added at the end") (packageRow "added") (entryPackage entry) | entry <- added]
      <> [maybe ("path", entryText entry, "taken out") (packageRow "taken out") (entryPackage entry) | entry <- removed]
  where
    packageRow change package = ("package", spName package, change)
    shownOrNone = maybe "not there" shownValue

valueRow :: RegistryPlace -> About -> Text -> (Text, Text, Text)
valueRow place about change = case (variableName place, aboutOption about) of
  (Just name, _) -> ("variable", name, change)
  (Nothing, Just option) -> ("registry", option, placeShownName place <> ": " <> change)
  (Nothing, Nothing) -> ("registry", placeText place, change)

fileChange :: FileState -> FileState -> Text
fileChange old new = becomes <> kept
  where
    becomes = case (new, old) of
      (NoFile, _) -> "removed"
      (OurFile _, NoFile) -> "a new file"
      (OurFile _, _) -> "new contents"
      (TheirFile _ _, _) -> "your file goes back"
    kept = case old of
      TheirFile _ _ -> ", and the present one is kept"
      _ -> T.empty

-- | How many changes some steps make.
counted :: [Step] -> Text
counted steps = case length (concatMap stepItems steps) of
  1 -> "1 change"
  n -> T.pack (show n) <> " changes"

-- | An item that is left as it is, and why.
leftLine :: (Item, LeftBecause) -> Text
leftLine (item, because) = "  " <> itemText item <> ": " <> why
  where
    why = case because of
      ChangedByHand -> "somebody changed it after nova-nix set it"
      CannotChange reason -> reason

-- ---------------------------------------------------------------------------
-- Once they are made
-- ---------------------------------------------------------------------------

-- | What there is to know once steps are made, given where a name keeps a
-- file, the record now, and the names that stay though nothing gives back what
-- they keep: when the change is seen, each file that is kept but not given back
-- later, and what is still to be removed.
madeLines :: (KeptName -> Text) -> State -> [KeptName] -> [Step] -> [Text]
madeLines keptAt after staying steps =
  ["programs started from now on see the variables; those that run, this window among them, do not" | any setsVariable steps]
    <> [ "kept aside: the file " <> pathText path <> " as it was, in " <> keptAt name
       | FileStep path (TheirFile name _) _ <- steps,
         name `Map.notMember` keptOriginals (stateHeld after)
       ]
    <> ["still kept, though nothing gives it back: " <> keptAt name <> ", which was changed or could not be removed" | name <- staying]
    <> stillThere after
  where
    setsVariable step = case step of
      ValueStep place _ _ _ -> isJust (variableName place)
      PathStep {} -> True
      FileStep {} -> False

-- | The empty keys and folders of nova-nix's that could not be removed.
stillThere :: State -> [Text]
stillThere state = ["still there, since it cannot be removed now: " <> T.intercalate ", " behind <> "; a later change tries again" | not (null behind)]
  where
    behind = map containerText (toList (leftBehind state))
    containerText container = case container of
      KeyContainer key -> "the key " <> keyText key
      FolderContainer path -> "the folder " <> pathText path

-- ---------------------------------------------------------------------------
-- Once they are taken back
-- ---------------------------------------------------------------------------

-- | What taking a change back came to, given where a name keeps a file.
undoingLines :: (KeptName -> Text) -> Undoing -> [Text]
undoingLines keptAt undoing = ("taken back: " <> counted [step | (step, PutBack) <- endings] <> whole) : unfinished
  where
    endings = undoingEndings undoing
    unfinished = concatMap ending endings <> stillThere (undoingState undoing) <> closing
    whole
      | null unfinished = "; everything is as it was before"
      | otherwise = T.empty
    ending (step, how) = case how of
      PutBack -> []
      NeverMade -> []
      LeftToOthers kept -> ["left as it is, since somebody changed it meanwhile: " <> named step <> maybe T.empty (("; the file that was there is " <>) . keptAt) kept]
      NotPutBack why -> ["not taken back: " <> why]
    named = T.intercalate ", " . map itemText . stepItems
    closing = case undoingFailure undoing of
      Just why -> [why, tryAgain]
      Nothing
        | isNothing (statePending (undoingState undoing)) -> []
        | otherwise -> [tryAgain]
    tryAgain = "put that right, and the next nova-nix pc switch, rollback or remove takes back the rest first"

-- | What a dry run says of a change that a stopped run left under way, given the
-- name of the command, which first takes back what was made of it.
stoppedLines :: Text -> Pending -> [Text]
stoppedLines command pending =
  ("a run was stopped before it was done; nova-nix pc " <> command <> " first takes back what it changed" <> (if null items then T.empty else " of these:"))
    : map (("  " <>) . itemText) items
      <> ["what it changes after that shows only then; nothing was changed"]
  where
    items = concatMap stepItems (pendingSteps pending)

-- ---------------------------------------------------------------------------
-- Generations
-- ---------------------------------------------------------------------------

-- | The generations, the oldest first, with the day each was made and which
-- one is current.
generationLines :: State -> [Text]
generationLines state = case stateGenerations state of
  [] -> ["there is no generation yet; nova-nix pc switch makes the first"]
  made -> map line made
  where
    line (GenerationMade number time) = numberText number <> "  " <> generationDate time <> (if Just number == stateCurrent state then "  current" else T.empty)

-- | A generation's number, as a message shows it.
numberText :: GenerationNumber -> Text
numberText (GenerationNumber number) = T.pack (show number)
