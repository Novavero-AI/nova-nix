{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | @nova-nix upgrade@ ("Nix.Cli.Upgrade"): the releases it reads and goes
-- to, the installs it works on, and the exchange of a release for another,
-- on a model of a folder, with and without a service that runs from it, and on
-- folders of its own.
module Test.Upgrade
  ( testUpgrade,
    testUpgradeIO,
  )
where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Archive.Tar.Entry as TarEntry
import Control.Concurrent (forkOn, myThreadId, newEmptyMVar, putMVar, takeMVar, throwTo, yield)
import Control.Exception (AsyncException (UserInterrupt), allowInterrupt, bracket_, throwIO, try)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import Data.Version (Version, makeVersion, showVersion)
import GHC.Conc (BlockReason (BlockedOnException), ThreadStatus (ThreadBlocked), threadStatus)
import qualified Nix.Cli.Args as Cli
import Nix.Cli.Upgrade
  ( FoundService (..),
    Install (..),
    InstallFolders (..),
    InstallState (..),
    Move (..),
    Offer (..),
    RefusedMove (..),
    Service (..),
    Steps (..),
    Wanted (..),
    WhenFound (..),
    describeUpgrade,
    downloadRelease,
    exchangeMoves,
    exchangeServed,
    findRelease,
    installOf,
    installRelease,
    installState,
    listedHash,
    nothingToDo,
    parseRelease,
    patiently,
    programSays,
    recordIn,
    releaseOfTag,
    runMoves,
    saying,
    saysRelease,
    servedStore,
    serviceSays,
    serviceSteps,
    setUpArguments,
    undone,
    upgradable,
    upgradedLines,
  )
import Nix.Daemon.BuildAccounts (AccountPool (..), Slot (..), keptPoolSizes)
import Nix.Daemon.ServiceInstall (ServiceState (..))
import Nix.Hash (sha256Digest, sha256Hex)
import Nix.Host (Host (..), currentHost)
import Nix.Profile.Generation (Changes (..))
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import System.FilePath (isPathSeparator, makeRelative, takeDirectory, (<.>), (</>))
import System.IO.Error (mkIOError, permissionErrorType)
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, assertLeft, forceRemoveIfExists, quickly, runTest, runTestM)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Releases and installs
-- ---------------------------------------------------------------------------

testUpgrade :: IO [Bool]
testUpgrade = do
  putStrLn "upgrade:"
  sequence
    [ runTest "the command takes a version and --dry-run, in any order" $
        allFailures
          [ assertEqual (T.pack (unwords args)) expected (Cli.optCommand <$> Cli.parseArgs ("upgrade" : args))
          | (args, expected) <-
              [ ([], Right (Cli.CmdUpgrade Nothing MakeChanges)),
                (["--dry-run"], Right (Cli.CmdUpgrade Nothing DryRun)),
                (["0.21.0.0", "--dry-run"], Right (Cli.CmdUpgrade (Just "0.21.0.0") DryRun)),
                (["--dry-run", "0.21.0.0"], Right (Cli.CmdUpgrade (Just "0.21.0.0") DryRun)),
                (["0.21.0.0", "0.22.0.0"], Left "upgrade: unexpected argument '0.22.0.0'"),
                (["--force"], Left "unknown upgrade flag: --force")
              ]
          ],
      runTestM "a version reads back as it is printed, with and without a tag's v" $
        quickly $
          QC.forAll (QC.listOf1 (QC.getNonNegative <$> QC.arbitrary)) $ \numbers ->
            let version = makeVersion numbers
                printed = T.pack (showVersion version)
             in (parseRelease printed, parseRelease ("v" <> printed)) QC.=== (Just version, Just version),
      runTest "what is no version is refused" $
        allFailures [assertEqual text Nothing (parseRelease text) | text <- ["", "v", "0.21.", ".21", "0..1", "latest", "0.21.0.0-rc1", "vv1", "-1", "0.21/../..", "1.99999999999999999999"]],
      runTest "the newest release is read from the page GitHub leads to" $
        allFailures
          [ assertEqual url expected (releaseOfTag url)
          | (url, expected) <-
              [ ("https://github.com/Novavero-AI/nova-nix/releases/tag/v0.21.0.0", Just (makeVersion [0, 21, 0, 0])),
                ("https://github.com/Novavero-AI/nova-nix/releases", Nothing),
                ("https://github.com/Novavero-AI/nova-nix/releases/latest", Nothing),
                ("https://example.org/releases/tag/v0.21.0.0", Nothing)
              ]
          ],
      runTest "a file's hash is the one line of the list that names it" $
        let digest = sha256Digest "archive"
            hex = sha256Hex "archive"
            other = sha256Hex "other"
         in allFailures
              [ assertEqual label expected (listedHash "a.zip" list)
              | (label, expected, list) <-
                  [ ("text mode", Just digest, other <> "  b.zip\n" <> hex <> "  a.zip\n"),
                    ("binary mode, with carriage returns", Just digest, hex <> " *a.zip\r\n" <> other <> " *b.zip\r\n"),
                    ("upper case", Just digest, T.toUpper hex <> "  a.zip\n"),
                    ("not listed", Nothing, other <> "  b.zip\n"),
                    ("listed twice", Nothing, hex <> "  a.zip\n" <> other <> "  a.zip\n"),
                    ("part of another name", Nothing, hex <> "  a.zip.sig\n"),
                    ("no hash", Nothing, "archive  a.zip\n")
                  ]
              ],
      runTestM "a release is taken only with the hash it lists" $ do
        let version = makeVersion [1, 2]
            serve files url = pure (maybe (Left "HTTP error 404") Right (Map.lookup url files))
            place name = "https://github.com/Novavero-AI/nova-nix/releases/download/v1.2/" <> name
            listing = (place "SHA256SUMS", TE.encodeUtf8 (sha256Hex "archive" <> "  a.zip\n"))
            taken files = findRelease (serve files) "a.zip" version >>= either (pure . Left) (downloadRelease (serve files))
        right <- taken (Map.fromList [listing, (place "a.zip", "archive")])
        wrong <- taken (Map.fromList [listing, (place "a.zip", "changed")])
        unlisted <- taken (Map.fromList [(place "SHA256SUMS", "")])
        missing <- taken Map.empty
        pure $
          assertEqual "the right bytes" (Right "archive") right
            `andThen` assertEqual "other bytes" (Left (place "a.zip" <> " does not have the hash that the release lists for it")) wrong
            `andThen` assertLeft "an archive that is not listed" unlisted
            `andThen` assertEqual "a release that is not there" (Left "cannot find nova-nix 1.2: HTTP error 404") missing,
      runTest "only a named release is ever an older one" $
        allFailures
          [ assertEqual (T.pack (show wanted)) expected (isNothing (nothingToDo Whole running wanted))
          | (wanted, expected) <-
              [ (NewestRelease newer, True),
                (NewestRelease running, False),
                (NewestRelease older, False),
                (NamedRelease newer, True),
                (NamedRelease running, False),
                (NamedRelease older, True)
              ]
          ],
      runTest "an install that is not whole always has something to do" $
        allFailures
          [ assertEqual (T.pack (show wanted)) Nothing (nothingToDo CutShort running wanted)
          | wanted <- [release version | release <- [NewestRelease, NamedRelease], version <- [older, running, newer]]
          ],
      runTest "a finished upgrade says how to go back, by the upgrade where the release has it" $
        allFailures
          [ assertEqual "to a release with the command" ["nova-nix 0.24.0.0 is installed in the place of 0.23.0.0.", "To go back, run: nova-nix upgrade 0.23.0.0"] (upgradedLines running newer),
            assertEqual "to one without" ["nova-nix 0.22.0.0 is installed in the place of 0.23.0.0.", "nova-nix 0.22.0.0 has no upgrade command. To come back, run the installer: https://github.com/Novavero-AI/install-nova-nix"] (upgradedLines running older),
            assertEqual "to the same one" ["nova-nix 0.23.0.0 is installed again, whole."] (upgradedLines running running)
          ],
      runTestM "a program is the release only if it runs and says so" $ do
        let says = programSays running
            printed = "nova-nix 0.23.0.0\n"
        absent <- saysRelease running ("nowhere" </> programName)
        pure $
          assertEqual "the release" (Right ()) (says (Right (ExitSuccess, printed, "")))
            `andThen` assertEqual "another one" (Left "nova-nix 0.23.0.0 does not run on this machine, so nothing was changed: nova-nix 0.22.0.0") (says (Right (ExitSuccess, "nova-nix 0.22.0.0\n", "")))
            `andThen` assertLeft "one that fails after saying so" (says (Right (ExitFailure 1, printed, "")))
            `andThen` assertLeft "one that cannot be started" (says (Left refusal))
            `andThen` assertLeft "none" absent,
      runTestM "the list of installed apps shows a release where it has this install, and nowhere else" $ do
        folder <- Dir.getTemporaryDirectory >>= Dir.canonicalizePath
        let written location = do
              entry <- newIORef (Map.fromList (("DisplayVersion", "0.23.0.0") : [("InstallLocation", T.pack path) | Just path <- [location]]))
              recordIn (\name -> Map.lookup name <$> readIORef entry) (\name text -> modifyIORef' entry (Map.insert name text)) folder newer
              Map.lookup "DisplayVersion" <$> readIORef entry
        this <- written (Just folder)
        another <- written (Just (folder </> "another"))
        none <- written Nothing
        pure $
          assertEqual "this install" (Just "0.24.0.0") this
            `andThen` assertEqual "one in another folder" (Just "0.23.0.0") another
            `andThen` assertEqual "none" (Just "0.23.0.0") none,
      runTest "an install is known by where its program is" $
        let folders = InstallFolders (Just ("home" </> "own")) (Just ("machine" </> "shared"))
            other = "elsewhere" </> program
            beside = "home" </> "own" </> "next" </> program
         in allFailures
              [ assertEqual "for one user" (OwnInstall ("home" </> "own")) (installOf folders ("home" </> "own" </> program)),
                assertEqual "for every user" (SharedInstall ("machine" </> "shared")) (installOf folders ("machine" </> "shared" </> program)),
                assertEqual "in another way" (OtherInstall other) (installOf folders other),
                assertEqual "deeper in the folder" (OtherInstall beside) (installOf folders beside),
                assertEqual "with no folder to be in" (OtherInstall other) (installOf (InstallFolders Nothing Nothing) other),
                assertEqual "one user's is upgraded" [Right "own", Right "own"] [upgradable host (OwnInstall "own") | host <- [minBound .. maxBound]],
                assertEqual "one for every user is on Windows" (Right "shared") (upgradable WindowsHost (SharedInstall "shared")),
                assertLeft "one for every user is not on POSIX" (upgradable PosixHost (SharedInstall "shared")),
                assertLeft "another is not" (upgradable WindowsHost (OtherInstall other))
              ],
      runTest "a service is the install's only where it serves a store with the install's program" $
        let root = "Program Files" </> "nova-nix"
            command path = "\"" <> path <> "\" daemon --store \"D:\\my nix\\store\""
         in allFailures
              [ assertEqual "the install's" (Right "D:\\my nix\\store") (servedStore root (Just (command (root </> program)))),
                assertLeft "another program's" (servedStore root (Just (command ("elsewhere" </> program)))),
                assertLeft "one with no store" (servedStore root (Just ("\"" <> (root </> program) <> "\" daemon"))),
                assertLeft "none" (servedStore root Nothing)
              ],
      runTest "the service is set up again with its store and its accounts" $
        allFailures
          [ assertEqual (T.pack (show slots)) (["daemon", "install", "--store", "store"] <> counts) (setUpArguments (FoundService Answering "store" (keptPoolSizes slots)))
          | (slots, counts) <-
              [ ([Slot OrdinaryPool 1, Slot OrdinaryPool 3, Slot FixedOutputPool 2], ["--build-accounts", "3", "--fixed-output-accounts", "2"]),
                ([], [])
              ]
          ],
      runTest "a dry run says what becomes of the service" $
        let described found = drop 1 (describeUpgrade "root" running (Offer newer "a.zip" "") ((\doing -> FoundService doing "store" (keptPoolSizes [])) <$> found))
            stopping = "stopping the service nova-nix, which ends any build it runs"
            putting = "putting nova-nix 0.24.0.0 in the place of 0.23.0.0 in root"
            setting = "setting up the service nova-nix again for the store store, and "
         in allFailures
              [ assertEqual "none" [putting] (described Nothing),
                assertEqual "one that runs" [stopping, putting, setting <> "starting it"] (described (Just Silent)),
                assertEqual "one that is stopped" [putting, "setting up the service nova-nix again for the store store, without starting it"] (described (Just NotRunning))
              ],
      runTest "the commands to start the service by hand quote a store with a space" $
        assertEqual
          "the commands"
          "nova-nix daemon install --store \"D:\\my nix\\store\" --build-accounts 3; Start-Service nova-nix"
          (byHand (serviceSteps (const (pure ())) "root" running newer (FoundService Answering "D:\\my nix\\store" (keptPoolSizes [Slot OrdinaryPool 3])))),
      runTestM "a line that cannot be written stops neither a step nor a wait" $ do
        let full = const (throwIO refusal)
            held = userError "held"
        tries <- newIORef (0 :: Int)
        saying full "a line"
        waited <- try . patiently full (const True) "a file" $ do
          count <- readIORef tries
          writeIORef tries (count + 1)
          when (count == 0) (throwIO held)
        -- Only Windows waits for what an open file refuses.
        let expected = case currentHost of
              WindowsHost -> Right ()
              PosixHost -> Left held
        pure (assertEqual "the wait" expected waited),
      runTest "the service is a release only if it says so, but for one that said nothing before" $
        allFailures
          [ assertEqual (T.pack (show (found, answer))) expected (serviceSays running found answer)
          | (found, answer, expected) <-
              [(found, Right "nova-nix 0.23.0.0", Right ()) | found <- [minBound .. maxBound]]
                <> [(found, Right "nova-nix 0.22.0.0", Left "it is nova-nix 0.22.0.0, not nova-nix 0.23.0.0") | found <- [minBound .. maxBound]]
                <> [ (NotRunning, Left "no answer", Left "no answer"),
                     (Answering, Left "no answer", Left "no answer"),
                     (Silent, Left "no answer", Right ())
                   ]
          ],
      runTestM "an upgrade that fails at any step brings the old release and its service back" $
        quickly failureBringsTheServiceBack,
      runTestM "whatever else fails on the way back, a service left stopped is said to be" $
        quickly stoppedServiceIsSaid,
      runTestM "an interrupt stops an upgrade with a service only before the moves are made" $
        quickly interruptAroundTheService,
      runTestM "an interrupt that leaves the service stopped is answered with that" $ do
        (outcome, _, runs, _, _) <- onMachine (Just "old") (Exchange [] Map.empty Map.empty) $ \exchanged ->
          withInterrupt (\interrupt -> exchanged (\step -> if step == 0 then Nothing <$ interrupt else pure (Just Refused)))
        pure $
          assertEqual "the outcome" (Right (Left (Whole, "the upgrade was interrupted. Nothing was changed. The service nova-nix is not as it was before, and may be disabled (refused). To set it up and start it, run: the commands"))) outcome
            `andThen` assertEqual "what the service runs" Nothing runs,
      runTestM "a service that cannot be disabled is left alone, and nothing is said of it" $ do
        let untouched :: IO a
            untouched = throwIO (userError "touched")
            service = Service {disableIt = pure (Left "refused"), stopIt = untouched, setItUp = untouched, startOld = untouched, startNew = untouched, sayStopped = untouched, byHand = ""}
        assertEqual "the outcome" (Left (Whole, "refused. Nothing was changed.")) <$> exchangeServed service Whole untouched untouched untouched,
      runTestM "an exchange puts every entry of the new release in place, or none, wherever it stops" $
        quickly exchangeIsWhole,
      runTestM "an interrupt that comes between the moves waits until the release is in place and reported" $
        quickly interruptWaitsForTheEnd,
      runTestM "on POSIX no move takes the program away" $
        quickly $
          QC.forAll genRelease $ \old -> QC.forAll genRelease $ \new ->
            filter ((== ("root" </> program)) . moveFrom) (exchangeMoves PosixHost "root" "previous" "next" old new) QC.=== [],
      runTestM "an exchange names what it could not take back" $ do
        folder <- newIORef (Map.fromList [("root/a", "old"), ("root/b", "old")])
        let moves = [Move "root/a" "previous/a", Move "root/b" "previous/b", Move "root/c" "previous/c"]
            rename move
              | move `elem` [Move "root/c" "previous/c", Move "previous/a" "root/a"] = throwIO refusal
              | otherwise = renameIn folder move
        outcome <- runMoves rename (pure ()) moves
        after <- readIORef folder
        pure $
          assertEqual "the refusal" (Left (RefusedMove (Move "root/c" "previous/c") (Just refusal) [Move "root/a" "previous/a"])) outcome
            `andThen` assertEqual "the folder" (Map.fromList [("previous/a", "old"), ("root/b", "old")]) after
    ]
  where
    -- The first release with the command, the one before it and the next.
    running, older, newer :: Version
    running = makeVersion [0, 23, 0, 0]
    older = makeVersion [0, 22, 0, 0]
    newer = makeVersion [0, 24, 0, 0]

-- | The name of the program on this system, and where a release has it.
programName, program :: FilePath
programName = "nova-nix" <.> Dir.exeExtension
program = "bin" </> programName

-- | A refusal of a rename.
refusal :: IOError
refusal = mkIOError permissionErrorType "rename" Nothing Nothing

-- | Rename an entry of a folder that is a map from paths to what is there.
-- One that is not there, and a name that is taken by anything but the program
-- that a new one replaces, are a broken exchange, which ends the test.
renameIn :: IORef (Map FilePath Text) -> Move -> IO ()
renameIn folder (Move from to) = do
  entries <- readIORef folder
  case Map.lookup from entries of
    Just entry | Map.notMember to entries || to == "root" </> program -> modifyIORef' folder (Map.insert to entry . Map.delete from)
    _ -> throwIO (userError ("a wrong move, from " <> from <> " to " <> to))

-- | How the move that an exchange stops at ends.
data Stop = Refused | Interrupted
  deriving (Eq, Show, Enum, Bounded)

-- | The entries of any release.
genRelease :: QC.Gen [FilePath]
genRelease = (program :) <$> QC.sublistOf ["share", "libexec", "LICENSE", "bin" </> "helper", "bin" </> "other"]

-- | The moves that exchange any release for any other on any host, the folder
-- before them and the folder after them.  POSIX keeps nothing of the old
-- program.
data Exchange = Exchange ![Move] !(Map FilePath Text) !(Map FilePath Text)
  deriving (Show)

genExchange :: QC.Gen Exchange
genExchange = QC.arbitraryBoundedEnum >>= genExchangeOn

-- | The moves that exchange any release for any other on a host.
genExchangeOn :: Host -> QC.Gen Exchange
genExchangeOn host = do
  old <- genRelease
  new <- genRelease
  let release folder entries text = Map.fromList [(folder </> entry, text) | entry <- entries]
      kept = case host of
        WindowsHost -> old
        PosixHost -> filter (/= program) old
  pure $
    Exchange
      (exchangeMoves host "root" "previous" "next" old new)
      (Map.union (release "root" old "old") (release "next" new "new"))
      (Map.union (release "previous" kept "old") (release "root" new "new"))

-- | An exchange stopped at any move or at none: the folder is then as it was,
-- or has the new release and nothing else, and only then is it finished.
exchangeIsWhole :: QC.Property
exchangeIsWhole =
  QC.forAll genExchange $ \(Exchange moves before whole) ->
    QC.forAll (QC.choose (0, length moves)) $ \stopAt ->
      QC.forAll QC.arbitraryBoundedEnum $ \stop -> QC.ioProperty $ do
        folder <- newIORef before
        tried <- newIORef (0 :: Int)
        finished <- newIORef False
        let rename move = do
              count <- readIORef tried
              modifyIORef' tried (+ 1)
              if count == stopAt then end else renameIn folder move
            end = case stop of
              Refused -> throwIO refusal
              Interrupted -> throwIO UserInterrupt
        outcome <- try (runMoves rename (writeIORef finished True) moves)
        after <- readIORef folder
        ended <- readIORef finished
        pure $ case drop stopAt moves of
          [] -> (outcome, after, ended) QC.=== (Right (Right ()), whole, True)
          stoppedAt : _ -> case stop of
            Refused -> (outcome, after, ended) QC.=== (Right (Left (RefusedMove stoppedAt (Just refusal) [])), before, False)
            Interrupted -> (outcome, after, ended) QC.=== (Left UserInterrupt, before, False)

-- | An exchange that an interrupt comes to at any move, or once the last is
-- made: every move is made and the finish runs, and the interrupt comes after.
interruptWaitsForTheEnd :: QC.Property
interruptWaitsForTheEnd =
  QC.forAll genExchange $ \(Exchange moves before whole) ->
    QC.forAll (QC.choose (0, length moves)) $ \comesAt -> QC.ioProperty $ do
      folder <- newIORef before
      made <- newIORef (0 :: Int)
      finished <- newIORef False
      outcome <- withInterrupt $ \interrupt ->
        let comes = readIORef made >>= \count -> when (count == comesAt) interrupt
            rename move = comes *> renameIn folder move *> modifyIORef' made (+ 1)
         in runMoves rename (comes *> writeIORef finished True) moves
      after <- readIORef folder
      ended <- readIORef finished
      pure ((outcome, after, ended) QC.=== (Left UserInterrupt, whole, True))

-- | What an exchange on a machine with a service leaves: how it ended, the
-- folder, the release that the service runs, if it runs, whether the exchange
-- was finished and whether the service is disabled.
type After a = (a, Map FilePath Text, Maybe Text, Bool, Bool)

-- | Make an exchange on a model of a machine with a service, given the release
-- that the service runs as it is stopped, if it runs.  A start of the service
-- runs a release only if that is in the folder and set the service up, and
-- leaves one that runs as it is.  After a start that fails, Windows starts the
-- service once more by itself, in the middle of the next set-up.  Nothing starts
-- a service that is disabled, which it is until it is set up.
--
-- The steps and the moves are counted, those of the way back too, and each asks
-- by its number how it is stopped.  A stop of a service that is stopped never
-- fails.  A step ends where an interrupt can come in, unless interrupts are held
-- off whatever a thread waits for.
onMachine :: Maybe Text -> Exchange -> (((Int -> IO (Maybe Stop)) -> IO (Either (InstallState, Text) ())) -> IO a) -> IO (After a)
onMachine ran (Exchange moves before _) run = do
  folder <- newIORef before
  runs <- newIORef ran
  setUpBy <- newIORef (Just "old")
  restarts <- newIORef False
  disabled <- newIORef False
  asked <- newIORef (0 :: Int)
  finished <- newIORef False
  let inPlace = Map.lookup ("root" </> program) <$> readIORef folder
      exchanged stops = exchangeServed service Whole (made moves) (made (undone moves)) (writeIORef finished True)
        where
          stopped = readIORef asked >>= \count -> writeIORef asked (count + 1) *> stops count
          step :: IO () -> IO (Either Text b) -> IO (Either Text b)
          step refuses act = (stopped >>= maybe act (const (Left "refused" <$ refuses))) <* allowInterrupt
          made = runMoves rename (pure ())
          rename move =
            stopped >>= \case
              Just Refused -> throwIO refusal
              Just Interrupted -> throwIO UserInterrupt
              Nothing -> renameIn folder move
          stop =
            readIORef runs >>= \case
              Nothing -> Right ServiceNotRunning <$ stopped <* allowInterrupt
              Just _ -> step (pure ()) (Right ServiceRunning <$ writeIORef runs Nothing)
          setUp = do
            inPlace >>= writeIORef setUpBy
            again <- (&&) . not <$> readIORef disabled <*> readIORef restarts
            when again (writeIORef runs (Just "started by Windows"))
            writeIORef restarts False
            Right () <$ writeIORef disabled False
          start release = step (writeIORef restarts True) $ do
            already <- readIORef runs
            releases <- (\there by -> [there, by]) <$> inPlace <*> readIORef setUpBy
            refused <- readIORef disabled
            if isJust already || (not refused && all (== Just release) releases)
              then Right () <$ when (isNothing already) (writeIORef runs (Just release))
              else pure (Left "not this release")
          service =
            Service
              { disableIt = Right (Right <$> writeIORef disabled False) <$ writeIORef disabled True,
                stopIt = stop,
                setItUp = step (pure ()) setUp,
                startOld = start "old",
                startNew = start "new",
                sayStopped = pure (),
                byHand = "the commands"
              }
  outcome <- run exchanged
  (outcome,,,,) <$> readIORef folder <*> readIORef runs <*> readIORef finished <*> readIORef disabled

-- | The release that a service runs, if it runs.
genRan :: QC.Gen (Maybe Text)
genRan = QC.elements [Nothing, Just "old"]

-- | An exchange stopped at any step or move or at none: the folder and the
-- service are then as they were, or both are the new release's, and only then
-- is it finished.  A service that was stopped is so in either case.
failureBringsTheServiceBack :: QC.Property
failureBringsTheServiceBack =
  QC.forAll genRan $ \ran ->
    QC.forAll (genExchangeOn WindowsHost) $ \exchange@(Exchange moves before whole) ->
      -- The stop comes before the moves, and the set-up and the start after.
      -- One that is stopped is neither stopped nor started.
      let firstStep = if isJust ran then 0 else 1
          steps = length moves + (if isJust ran then 3 else 2)
       in QC.forAll (QC.choose (firstStep, steps)) $ \stopAt ->
            QC.forAll QC.arbitraryBoundedEnum $ \stop -> QC.ioProperty $ do
              (outcome, after, runs, ended, disabled) <- onMachine ran exchange $ \exchanged -> try (exchanged (\step -> pure (if step == stopAt then Just stop else Nothing)))
              let asBefore = (after, runs, ended, disabled) QC.=== (before, ran, False, False)
                  nowIs = if isJust ran then "The service nova-nix runs again." else "The service nova-nix was stopped, and the upgrade did not start it."
              pure $ case outcome of
                Right (Right ()) -> (stopAt, after, runs, ended, disabled) QC.=== (steps, whole, "new" <$ ran, True, False)
                Right (Left (state, why)) -> asBefore QC..&&. state QC.=== Whole QC..&&. QC.counterexample (T.unpack why) (nowIs `T.isInfixOf` why)
                Left interrupted -> asBefore QC..&&. (interrupted, stop) QC.=== (UserInterrupt, Interrupted)

-- | An exchange stopped at any number of steps and moves, on the way back too:
-- a service that is left another way than it was is said to be, one that is said
-- to run does, and an install that is said to be whole is.
stoppedServiceIsSaid :: QC.Property
stoppedServiceIsSaid =
  QC.forAll genRan $ \ran ->
    QC.forAll (genExchangeOn WindowsHost) $ \exchange@(Exchange _ before whole) ->
      QC.forAll (QC.listOf (QC.choose (0, 40))) $ \places -> QC.ioProperty $ do
        (outcome, after, runs, ended, disabled) <- onMachine ran exchange $ \exchanged -> exchanged (\step -> pure (if step `elem` places then Just Refused else Nothing))
        pure . QC.counterexample (show (outcome, after, runs)) $ case outcome of
          Right () -> (after, runs, ended, disabled) QC.=== (whole, "new" <$ ran, True, False)
          Left (state, why) ->
            QC.conjoin
              [ ended QC.=== False,
                QC.property (state == CutShort || after == before),
                QC.property (state == Whole || "the installer again with -Daemon" `T.isInfixOf` why),
                QC.property (runs == ran || any (`T.isInfixOf` why) ["is not as it was before", "may not run", "is disabled until then"]),
                QC.property (not disabled || any (`T.isInfixOf` why) ["may be disabled", "may not run", "is disabled until then"]),
                QC.property (runs == Just "old" || not ("runs again" `T.isInfixOf` why))
              ]

-- | An exchange that an interrupt comes to at any step or move: one that comes
-- as the service stops keeps the moves from being made, and any other comes to
-- the caller once the release is in place and its service is as it was.
interruptAroundTheService :: QC.Property
interruptAroundTheService =
  QC.forAll genRan $ \ran ->
    QC.forAll (genExchangeOn WindowsHost) $ \exchange@(Exchange moves before whole) ->
      QC.forAll (QC.choose (0, length moves + (if isJust ran then 2 else 1))) $ \comesAt -> QC.ioProperty $ do
        (outcome, after, runs, ended, disabled) <- onMachine ran exchange $ \exchanged -> withInterrupt (\interrupt -> exchanged (\step -> Nothing <$ when (step == comesAt) interrupt))
        pure $ case comesAt of
          0 -> (outcome, after, runs, ended, disabled) QC.=== (Left UserInterrupt, before, ran, False, False)
          _ -> (outcome, after, runs, ended, disabled) QC.=== (Left UserInterrupt, whole, "new" <$ ran, True, False)

-- | Run an action that is given the means to interrupt itself.
withInterrupt :: (IO () -> IO a) -> IO (Either AsyncException a)
withInterrupt action = do
  outcome <- newEmptyMVar
  _ <- forkOn interruptedOn (try (action sendInterrupt) >>= putMVar outcome)
  takeMVar outcome

-- | Have another thread interrupt this one, and go on once that thread waits for
-- the interrupt to come in, which it does only while interrupts are held off.
-- Both threads stay on one capability, so the interrupt is then in this
-- thread's own queue, and the first place that lets one in raises it.
sendInterrupt :: IO ()
sendInterrupt = do
  target <- myThreadId
  sender <- forkOn interruptedOn (throwTo target UserInterrupt)
  let untilItWaits = threadStatus sender >>= \status -> unless (status == ThreadBlocked BlockedOnException) (yield *> untilItWaits)
  untilItWaits

-- | The capability that a thread and what interrupts it are kept on.
interruptedOn :: Int
interruptedOn = 0

-- ---------------------------------------------------------------------------
-- An upgrade of a folder
-- ---------------------------------------------------------------------------

-- | A release's files, each with what it holds.
type Files = [(FilePath, ByteString)]

oldRelease, newRelease :: Files
oldRelease = sort [(program, "old program"), ("bin" </> "old-helper", "old"), ("share" </> "data", "old"), ("uninstall.ps1", "the installer's")]
newRelease = sort [(program, "new program"), ("bin" </> "new-helper", "new"), ("share" </> "data", "new"), ("LICENSE", "new")]

testUpgradeIO :: IO [Bool]
testUpgradeIO = do
  putStrLn "upgrade of a folder:"
  tmpBase <- Dir.getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-upgrade"
      inRoot = bracket_ (forceRemoveIfExists root *> writeFiles root oldRelease) (forceRemoveIfExists root)
      -- What an upgrade that was cut short leaves.
      cutShort = writeFiles root [("LICENSE", "new"), ("next" </> "release" </> "bin" </> "half", "half")]
      stepsFor archive = Steps {readArchive = pure archive, checkProgram = isNew, sayWaiting = const (pure ()), servedBy = Nothing, finishUpgrade = pure ()}
      toNew = stepsFor (Right (archiveOf newRelease))
      upgradeTo archive = installRelease (stepsFor archive) root
      isNew path = (\bytes -> if bytes == "new program" then Right () else Left "not the new program") <$> BS.readFile path
      isInstalled = assertEqual "the files" (sort (("uninstall.ps1", "the installer's") : newRelease)) <$> filesIn root
      unchanged = andThen . assertEqual "the state" Whole <$> installState root <*> (assertEqual "the files" oldRelease <$> filesIn root)
  sequence
    [ runTestM "a release takes the place of another whole, and what the installer put beside it stays" $
        inRoot $ do
          -- An old release whose program has ended.
          writeFiles root [("previous" </> "1" </> program, "older")]
          outcome <- installRelease toNew root
          files <- isInstalled
          runs <- Dir.executable <$> Dir.getPermissions (root </> program)
          folders <- sort <$> Dir.listDirectory root
          pure $
            assertEqual "the outcome" (Right ()) outcome
              `andThen` files
              `andThen` assertEqual "what is in the folder" ["LICENSE", "bin", "share", "uninstall.ps1", "upgrade.lock"] folders
              `andThen` assertEqual "whether the program can be run" True runs,
      runTestM "an archive that cannot be had, read, placed or run leaves the install as it was" $
        inRoot $ do
          missing <- upgradeTo (Left "HTTP error 404")
          unread <- upgradeTo (Right "no archive")
          linked <- upgradeTo (Right (tarOf [TarEntry.directoryEntry "release", TarEntry.simpleEntry "release/bin" (Tar.SymbolicLink "/")]))
          other <- upgradeTo (Right (archiveOf oldRelease))
          files <- unchanged
          pure $
            assertEqual "an archive that is not there" (Left "HTTP error 404") missing
              `andThen` assertLeft "no archive" unread
              `andThen` assertLeft "an archive with a link" linked
              `andThen` assertEqual "a program that is another release's" (Left "not the new program") other
              `andThen` files,
      runTestM "a program that says it is the release is, whatever bytes it writes besides" $
        inRoot $ do
          let version = makeVersion [0, 23, 0, 0]
              speaks = root </> "speaks"
          writeFiles root [("speaks", "#!/bin/sh\nprintf 'nova-nix 0.23.0.0\\n'\nprintf '\\377' >&2\n")]
          Dir.getPermissions speaks >>= Dir.setPermissions speaks . Dir.setOwnerExecutable True
          -- Windows runs no such script.
          case currentHost of
            WindowsHost -> pure Pass
            PosixHost -> assertEqual "the answer" (Right ()) <$> saysRelease version speaks,
      runTestM "a release without its program is refused" $
        inRoot $ do
          outcome <- installRelease (stepsFor (Right (archiveOf (filter ((/= program) . fst) newRelease)))) {checkProgram = const (pure (Right ()))} root
          andThen (assertLeft "the outcome" outcome) <$> unchanged,
      runTestM "a file of the new release that is taken away before the exchange stops it" $
        fmap allFailures . for (map fst newRelease) $ \file ->
          inRoot $ do
            let takes path = Right () <$ Dir.removeFile (takeDirectory (takeDirectory path) </> file)
            outcome <- installRelease toNew {checkProgram = takes} root
            andThen (assertLeft (T.pack file) outcome) <$> unchanged,
      runTestM "an interrupt that comes once the release is in place waits until that is reported" $
        inRoot $ do
          reported <- newIORef False
          outcome <- withInterrupt $ \interrupt -> installRelease toNew {finishUpgrade = interrupt *> writeIORef reported True} root
          ended <- readIORef reported
          files <- isInstalled
          state <- installState root
          previous <- Dir.doesPathExist (root </> "previous")
          pure $
            assertEqual "the outcome" (Left UserInterrupt) outcome
              `andThen` assertEqual "whether it was reported" True ended
              `andThen` files
              `andThen` assertEqual "the state" Whole state
              `andThen` assertEqual "whether the old release is still there" False previous,
      runTestM "an install that an upgrade was cut short in is so until a whole release is put in" $
        inRoot $ do
          cutShort
          atFirst <- installState root
          refused <- upgradeTo (Left "HTTP error 404")
          thrown <- try (installRelease toNew {readArchive = throwIO refusal} root)
          stillSo <- installState root
          outcome <- installRelease toNew root
          atLast <- installState root
          files <- isInstalled
          pure $
            assertEqual "the state at first" CutShort atFirst
              `andThen` assertEqual "an upgrade that is refused" (Left "HTTP error 404") refused
              `andThen` assertEqual "an upgrade that fails" (Left refusal) thrown
              `andThen` assertEqual "the state after these" CutShort stillSo
              `andThen` assertEqual "the upgrade" (Right ()) outcome
              `andThen` assertEqual "the state after it" Whole atLast
              `andThen` files,
      runTestM "an install with a service gets the release that its service works with, and keeps the old one otherwise" $
        inRoot $ do
          let works = pure (Right ())
              served start = toNew {servedBy = Just Service {disableIt = pure (Right works), stopIt = pure (Right ServiceRunning), setItUp = works, startOld = works, startNew = start, sayStopped = pure (), byHand = ""}}
          refused <- installRelease (served (pure (Left "no answer"))) root
          files <- unchanged
          outcome <- installRelease (served works) root
          installed <- isInstalled
          pure $
            assertEqual "a service that does not work" (Left "the service does not work with the new release. The old one is back in its place. The service nova-nix runs again.\nThe new release failed with: no answer") refused
              `andThen` files
              `andThen` assertEqual "a service that works" (Right ()) outcome
              `andThen` installed,
      runTestM "an upgrade is refused while another one runs, and changes nothing" $
        inRoot $ do
          outcome <- withFileLock (root </> "upgrade.lock") Exclusive (const (installRelease toNew root))
          andThen (assertLeft "a second upgrade" outcome) <$> unchanged
    ]

-- | Write files in a folder, with the folders they are in.
writeFiles :: FilePath -> Files -> IO ()
writeFiles root files = for_ files $ \(name, contents) -> do
  Dir.createDirectoryIfMissing True (takeDirectory (root </> name))
  BS.writeFile (root </> name) contents

-- | Every file in a folder but the lock of an upgrade.
filesIn :: FilePath -> IO Files
filesIn root = sort . filter ((/= "upgrade.lock") . fst) <$> below root
  where
    below path = do
      isFolder <- Dir.doesDirectoryExist path
      if isFolder
        then concat <$> (Dir.listDirectory path >>= traverse (below . (path </>)))
        else (\contents -> [(makeRelative root path, contents)]) <$> BS.readFile path

-- | A release's archive, with its files in one folder, each a program where
-- it is in @bin@.
archiveOf :: Files -> ByteString
archiveOf files = tarOf (TarEntry.directoryEntry "release" : map entry files)
  where
    entry (name, contents) = (TarEntry.fileEntry ("release/" <> map slash name) (BL.fromStrict contents)) {TarEntry.entryPermissions = permissions name}
    slash c = if isPathSeparator c then '/' else c
    permissions name
      | takeDirectory name == "bin" = TarEntry.executableFilePermissions
      | otherwise = TarEntry.ordinaryFilePermissions

tarOf :: [Tar.GenEntry BL.ByteString FilePath FilePath] -> ByteString
tarOf = BL.toStrict . Tar.write . concatMap Tar.encodeLongNames
