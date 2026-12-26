{-# LANGUAGE CPP #-}

-- | @nova-nix pc@ on Windows itself ("Nix.Pc.Windows"): a profile folder and
-- a registry key of the test's own are set and given back, by whole runs and
-- by one that is stopped.  Elsewhere there is nothing to test.
module Test.PcWindows
  ( testPcWindowsIO,
  )
where

#if defined(mingw32_HOST_OS)
import Control.Exception (IOException, bracket_, try)
import Control.Monad (void)
import Control.Monad.Trans (lift)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Text as T
import Nix.Pc.Compare (Comparison (..), HandChanges (..), LeftBecause (..))
import Nix.Pc.PathList (recordedEntry)
import Nix.Pc.Plan (Item (..), Plan (..), Setting (..), noAbout)
import Nix.Pc.ProfilePath (recordedPath)
import Nix.Pc.Registry (RegistryValue (..), dwordValue, expandingValue, recordedPlace, textValue)
import Nix.Pc.Run (Machine (..), Next (..), Outcome (..), Purpose (..), Undoing (..), applyChange, compareNow, undoChange)
import Nix.Pc.State (ContentHash (..), State (..), emptyState)
import Nix.Pc.Win32 (keyThere, makeKey, readValue, writeValue)
import Nix.Pc.Windows (Pc, PcPlaces (..), freePackages, keepsPackages, packagesAt, pcMachine, readRecord, readSavedPlan, saveContents, savePlan, withPc)
import Nix.Profile.Generation (GenerationNumber (..))
import Nix.Store.Path (windowsStoreDir)
import qualified System.Directory as Dir
import System.Environment (getEnv)
import System.FilePath ((</>))
import qualified System.Process as Proc
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, runTestM)

testPcWindowsIO :: IO [Bool]
testPcWindowsIO = do
  putStrLn "pc windows:"
  sequence
    [ runTestM "a PC is set, and all that was there is given back" . onPc $ \places -> do
        before <- look places
        made <- switchWith id settings places
        set <- look places
        removed <- removeAll places
        after <- look places
        kept <- Dir.listDirectory (recordFolder places </> "originals")
        pure $
          isMade made
            `andThen` assertEqual "set" setByPlan set
            `andThen` isMade removed
            `andThen` assertEqual "given back" before after
            `andThen` assertEqual "still kept" [] kept,
      runTestM "the files that keep packages go together, and there may be none" . onPc $ \places -> onRecord places $ \pc _ -> do
        let kept = packagesAt pc (GenerationNumber 2)
        none <- freePackages pc
        before <- keepsPackages pc
        Dir.createDirectoryIfMissing True kept
        BS.writeFile (kept </> "a") ""
        with <- keepsPackages pc
        freed <- freePackages pc
        after <- keepsPackages pc
        there <- Dir.doesPathExist kept
        pure $
          assertEqual "ended" [Right (), Right ()] [none, freed]
            `andThen` assertEqual "kept before, with one and after" [False, True, False] [before, with, after]
            `andThen` assertEqual "there" False there,
      runTestM "contents that are kept already are not written again, and damaged ones are" . onPc $ \places -> onRecord places $ \pc _ -> do
        ContentHash hash <- saveContents pc "ours"
        let kept = recordFolder places </> "contents" </> T.unpack hash
        BS.writeFile (kept <> ":mark") "the same file"
        again <- saveContents pc "ours"
        mark <- attempt (BS.readFile (kept <> ":mark"))
        BS.writeFile kept "damaged"
        mended <- saveContents pc "ours"
        bytes <- BS.readFile kept
        pure $
          assertEqual "hashes" [ContentHash hash, ContentHash hash] [again, mended]
            `andThen` assertEqual "the file" (Just "the same file") (either (const Nothing) Just mark)
            `andThen` assertEqual "mended" "ours" bytes,
      runTestM "a run that was stopped is taken back by the next one" . onPc $ \places -> do
        before <- look places
        stopped <- attempt (switchWith (\machine -> machine {flushRegistry = lift (ioError (userError "stopped"))}) settings places)
        left <- look places
        pending <- onRecord places (\_ state -> pure (statePending state))
        after <- look places
        pure $
          assertEqual "stopped" True (either (const True) (const False) stopped)
            `andThen` assertEqual "left" setByPlan left
            `andThen` assertEqual "under way" Nothing pending
            `andThen` assertEqual "taken back" before after,
      runTestM "a folder that is a link is refused, and nothing is put behind it" . onPc $ \places -> do
        let behind = profileFolder places </> "behind"
            link = profileFolder places </> "link"
            inLink = recordedPath "link\\a"
        Dir.createDirectory behind
        Proc.callCommand ("mklink /J \"" <> link <> "\" \"" <> behind <> "\"")
        ended <- switchWith id (\pc -> Plan . pure . FileSetting inLink <$> saveContents pc "ours") places
        entries <- Dir.listDirectory behind
        pure $ case ended of
          Left [(FileItem path, CannotChange why)]
            | path == inLink && all (`T.isInfixOf` why) ["is a link", "move it away"] -> assertEqual "behind it" [] entries
          _ -> Fail ("ended as " <> T.pack (show ended)),
      runTestM "a second run at once is told that there is one" . onPc $ \places -> do
        second <- withPc ToChange places (\_ -> withPc ToChange places (\_ -> pure ()))
        pure (assertEqual "second" (Just Nothing) second),
      runTestM "a record that is gone is not taken for an empty one" . onPc $ \places -> do
        made <- switchWith id settings places
        Dir.removeFile (recordFolder places </> "state.json")
        record <- withPc ToLook places readRecord
        pure (isMade made `andThen` isLost record),
      runTestM "a record that is gone is missed by the plans too, and a plan alone is no such sign" . onPc $ \places -> do
        let plan = Plan [EntrySetting (recordedEntry "C:\\ours")]
        saved <- withPc ToChange places (\pc -> savePlan pc (GenerationNumber 1) plan)
        begun <- withPc ToLook places readRecord
        made <- switchWith id (const (pure plan)) places
        Dir.removeFile (recordFolder places </> "state.json")
        record <- withPc ToLook places readRecord
        pure $
          assertEqual "saved" (Just ()) saved
            `andThen` assertEqual "before a change" (Just (Right emptyState)) begun
            `andThen` isMade made
            `andThen` isLost record,
      runTestM "a record that is damaged is refused by its path, with what to do" . onPc $ \places -> do
        made <- switchWith id settings places
        BS.writeFile (recordFolder places </> "state.json") "{"
        record <- withPc ToLook places readRecord
        pure (isMade made `andThen` isLost record),
      runTestM "a run that only looks makes nothing" . onPc $ \places -> do
        found <- withPc ToLook places $ \pc -> do
          comparison <- compareNow (pcMachine pc) LeaveHandChanges emptyState (Plan [FileSetting (recordedPath "new\\a") (ContentHash "0")])
          (,,) (length (comparedSteps comparison)) <$> readRecord pc <*> readSavedPlan pc windowsStoreDir (GenerationNumber 1)
        there <- Dir.doesPathExist (recordFolder places)
        pure (assertEqual "found" (Just (1, Right emptyState, Right Nothing)) found `andThen` assertEqual "a folder" False there),
      runTestM "what a stopped run wrote of a new file stays for a run that only looks, and goes with one that changes" . onPc $ \places -> do
        made <- switchWith id settings places
        let part = recordFolder places </> "new"
        BS.writeFile part "part"
        looked <- withPc ToLook places (const (Dir.doesFileExist part))
        changed <- withPc ToChange places (const (Dir.doesFileExist part))
        pure (isMade made `andThen` assertEqual "there" [Just True, Just False] [looked, changed]),
      runTestM "a run that goes back makes nothing where nothing is recorded, and elsewhere is told of another run and of a lost record" . onPc $ \places -> do
        record <- withPc ToGoBack places readRecord
        there <- Dir.doesPathExist (recordFolder places)
        made <- switchWith id settings places
        second <- withPc ToChange places (\_ -> withPc ToGoBack places (\_ -> pure ()))
        Dir.removeFile (recordFolder places </> "state.json")
        lost <- withPc ToGoBack places readRecord
        pure $
          assertEqual "record" (Just (Right emptyState)) record
            `andThen` assertEqual "a folder" False there
            `andThen` isMade made
            `andThen` assertEqual "second" (Just Nothing) second
            `andThen` isLost lost,
      runTestM "a folder that a program works in stays, for a later run to remove" . onPc $ \places -> do
        made <- switchWith id settings places
        removed <- Dir.withCurrentDirectory (profileFolder places </> "new") (removeAll places)
        left <- look places
        again <- removeAll places
        after <- look places
        pure $
          isMade made
            `andThen` isMade removed
            `andThen` assertEqual "the file" [Just "theirs", Just "their stream", Nothing] (seenBytes left)
            `andThen` assertEqual "the folder" [".gitconfig", "new"] (seenEntries left)
            `andThen` isMade again
            `andThen` assertEqual "then none" [".gitconfig"] (seenEntries after),
      runTestM "an entry is still given back once a program wrote the PATH with its variables put in" . onPc $ \places -> do
        profile <- T.pack <$> getEnv "USERPROFILE"
        let key = scratchKey <> "\\Environment"
            inFull = Just (textValue ("C:\\theirs;" <> profile <> "\\ours;"))
            switched = switchWith id (const (pure (Plan [EntrySetting (recordedEntry "%USERPROFILE%\\ours")]))) places
        made <- switched
        set <- readValue key "Path"
        mapM_ (writeValue key "Path") inFull
        removed <- removeAll places
        given <- readValue key "Path"
        again <- switched
        written <- readValue key "Path"
        pure $
          isMade made
            `andThen` assertEqual "by its variable" (Just (expandingValue "C:\\theirs;%USERPROFILE%\\ours;")) set
            `andThen` isMade removed
            `andThen` assertEqual "given back" (Just (textValue "C:\\theirs;")) given
            `andThen` isMade again
            `andThen` assertEqual "in full" inFull written
    ]
  where
    isLost record = case record of
      Just (Left why) | all (`T.isInfixOf` why) ["\\record\\state.json", "rename the folder", "originals", "nova-nix store gc"] -> Pass
      _ -> Fail ("read as " <> T.pack (show record))

-- ---------------------------------------------------------------------------
-- Runs
-- ---------------------------------------------------------------------------

type Ended = Either [(Item, LeftBecause)] Outcome

-- | Take back what a run left under way, as each run does first, and go on.
onRecord :: PcPlaces -> (Pc -> State -> IO a) -> IO a
onRecord places action = withPc ToChange places recovered >>= maybe (fail "another run is at work") pure
  where
    recovered pc = do
      state <- readRecord pc >>= either (fail . T.unpack) pure
      case statePending state of
        Nothing -> action pc state
        Just pending -> undoChange (pcMachine pc) state pending >>= action pc . undoingState

-- | Switch to a plan, on a machine that is changed first.
switchWith :: (Machine IO -> Machine IO) -> (Pc -> IO (Plan ContentHash)) -> PcPlaces -> IO Ended
switchWith changed planned places = onRecord places $ \pc state -> do
  plan <- planned pc
  let machine = changed (pcMachine pc)
  comparison <- compareNow machine LeaveHandChanges state plan
  if null (comparedLeft comparison)
    then Right <$> applyChange machine state (Next comparison Nothing [])
    else pure (Left (comparedLeft comparison))

removeAll :: PcPlaces -> IO Ended
removeAll = switchWith id (const (pure (Plan [])))

isMade :: Ended -> TestResult
isMade ended = case ended of
  Right Changed {} -> Pass
  _ -> Fail ("ended as " <> T.pack (show ended))

attempt :: IO a -> IO (Either IOException a)
attempt = try

-- ---------------------------------------------------------------------------
-- The PC
-- ---------------------------------------------------------------------------

-- | The key that stands for @HKEY_CURRENT_USER@.
scratchKey :: String
scratchKey = "Software\\nova-nix-test-pc"

-- | Run a test on a PC with a file of the user's, which cannot be written and
-- has a second stream, a value whose bytes are no text, and a @PATH@.
onPc :: (PcPlaces -> IO TestResult) -> IO TestResult
onPc test = do
  folder <- (</> "nova-nix-test-pc") <$> Dir.getTemporaryDirectory
  let places = PcPlaces (folder </> "profile") (folder </> "record") (T.pack scratchKey <> "\\")
      clear = do
        forceRemoveIfExists folder
        void (Proc.readProcessWithExitCode "reg" ["delete", "HKCU\\" <> scratchKey, "/f"] "")
      file = profileFolder places </> ".gitconfig"
      lay = do
        Dir.createDirectoryIfMissing True (profileFolder places)
        BS.writeFile file "theirs"
        BS.writeFile (file <> ":mark") "their stream"
        Dir.setPermissions file . Dir.setOwnerWritable False =<< Dir.getPermissions file
        makeKey (scratchKey <> "\\Software\\Example")
        writeValue (scratchKey <> "\\Software\\Example") "Setting" (RegistryValue 1 "odd")
        makeKey (scratchKey <> "\\Environment")
        writeValue (scratchKey <> "\\Environment") "Path" (expandingValue "C:\\theirs;")
  bracket_ (clear *> lay) clear (test places)

-- | A plan of each kind of item, with a folder and keys that are not there.
settings :: Pc -> IO (Plan ContentHash)
settings pc = do
  contents <- saveContents pc "ours"
  pure . Plan $
    [FileSetting (recordedPath path) contents | path <- [".gitconfig", "new\\a"]]
      <> [ValueSetting place (dwordValue 1) noAbout | key <- ["HKCU\\Software\\Example", "HKCU\\Software\\Example\\New\\Inner"], Just place <- [recordedPlace key "Setting"]]
      <> [EntrySetting (recordedEntry "C:\\ours")]

-- | What a user finds on the PC.
data Seen = Seen
  { seenEntries :: ![FilePath],
    seenWritable :: !Bool,
    seenBytes :: ![Maybe ByteString],
    seenValues :: ![Maybe RegistryValue],
    seenNewKey :: !Bool
  }
  deriving (Eq, Show)

look :: PcPlaces -> IO Seen
look places =
  Seen
    <$> (sort <$> Dir.listDirectory profile)
    <*> (Dir.writable <$> Dir.getPermissions (profile </> ".gitconfig"))
    <*> traverse (fmap (either (const Nothing) Just) . attempt . BS.readFile . (profile </>)) [".gitconfig", ".gitconfig:mark", "new\\a"]
    <*> traverse (\(key, name) -> readValue (scratchKey <> "\\" <> key) name) [("Software\\Example", "Setting"), ("Software\\Example\\New\\Inner", "Setting"), ("Environment", "Path")]
    <*> keyThere (scratchKey <> "\\Software\\Example\\New")
  where
    profile = profileFolder places

-- | What there is once 'settings' are in force.
setByPlan :: Seen
setByPlan =
  Seen
    { seenEntries = [".gitconfig", "new"],
      seenWritable = True,
      seenBytes = [Just "ours", Nothing, Just "ours"],
      seenValues = [Just (dwordValue 1), Just (dwordValue 1), Just (expandingValue "C:\\theirs;C:\\ours;")],
      seenNewKey = True
    }
#else
-- | Windows only.
testPcWindowsIO :: IO [Bool]
testPcWindowsIO = pure []
#endif
