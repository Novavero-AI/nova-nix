{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | @nova-nix daemon uninstall@ on Linux: the plans
-- ("Nix.Cli.Daemon.Posix.Plan"), and on POSIX the look and the steps
-- ("Nix.Cli.Daemon.Posix") on a tree of the test's own, with the test
-- user's ids in root's place and the programs recorded and not run.
module Test.DaemonUninstallPosix
  ( testDaemonUninstallPosix,
    testDaemonUninstallPosixIO,

    -- * What the tests of the install use too
    bare,
    installed,
    applied,
    ourAccount,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Nix.Profile.Generation (Changes (..))
import qualified Test.QuickCheck as QC
#if !defined(mingw32_HOST_OS)
import Nix.Cli.Daemon.Posix.Plan (Account (..), Caller (..), Fault (..), Found (..), Group (..), Kind (..), NixDir (..), Node (..), Owner (..), Record (..), Refusal (..), Step (..), Survey (..), buildUserId, buildUserName, cleanSurvey, describeStep, faultOf, handBackRule, linuxConvention, mountInfo, ownMounts, ownerAsked, planNotes, planSteps, refusedMounts, uninstallPlan)
import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Containers.ListUtils (nubOrd)
import Data.Either (fromLeft)
import Data.Foldable (for_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Traversable (for)
import Nix.Cli.Daemon.Posix (Accounts (..), Places (..), lookAt, perform)
import Nix.Cli.Daemon.Posix.Host (Host (..))
import qualified System.Directory as Dir
import System.FilePath ((</>))
import System.IO.Error (isUserError)
import qualified System.Posix.Files as Posix
import qualified System.Posix.User as User
import Test.DaemonTree (noAccounts, nodeAt, onFolder, otherGroup, placesIn, writeNode)
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, quickly, runTest, runTestM)
#else
import Nix.Cli.Daemon.Posix.Plan (Account (..), Caller (..), Fault (..), Found (..), Group (..), Kind (..), NixDir (..), Node (..), Owner (..), Record (..), Refusal (..), Step (..), Survey (..), buildUserName, cleanSurvey, describeStep, faultOf, handBackRule, linuxConvention, mountInfo, ownMounts, ownerAsked, planNotes, planSteps, refusedMounts, uninstallPlan)
import Test.Harness (allFailures, assertEqual, quickly, runTest, runTestM)
#endif

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

installer :: Owner
installer = Owner 1000 1000

ourAccount :: Word32 -> Account
ourAccount number = Account (30000 + number) 30000 ("nova-nix build user " <> T.pack (show number))

-- | An install as the script leaves it, once its program and its @PATH@
-- lines are gone.
installed :: Found
installed =
  Found
    { foundConvention = linuxConvention,
      foundNixPath = "/nix",
      foundOwnerId = 1000,
      foundOwner = Just installer,
      foundRootUser = 0,
      foundService = True,
      foundRecord = RecordedInstalled,
      foundUsers = [(1, ourAccount 1), (2, ourAccount 2)],
      foundUnfinished = [],
      foundGroup = Just (Group 30000 ["nixbld1", "nixbld2"] ["nixbld1", "nixbld2"]),
      foundNix = Just (NixDir 0 0 0o755),
      foundUnmounted = False,
      foundLinks = [],
      foundUpstream = Nothing,
      foundMounts = [],
      foundOwnMounts = [],
      foundSystemd = True,
      foundSurvey = cleanSurvey {surveyToGive = True},
      foundDaemonDirs = ["/nix/var/nix/daemon-socket", "/nix/var/nix/userpool"],
      foundVar = Just ["nix"],
      foundState = Just ["daemon-socket", "userpool"],
      foundHolds = []
    }

bare :: Found
bare =
  installed
    { foundService = False,
      foundRecord = NoRecord,
      foundUsers = [],
      foundGroup = Nothing,
      foundSurvey = cleanSurvey,
      foundDaemonDirs = [],
      foundVar = Nothing,
      foundState = Nothing
    }

allSteps :: [Step]
allSteps =
  [ MarkRemoving "/nix/.nova-nix-daemon",
    RemoveService,
    GiveStore "/nix/store" installer,
    RemoveUsers (1 :| [2]),
    RemoveGroup,
    RemoveDaemonDir "/nix/var/nix/daemon-socket",
    RemoveDaemonDir "/nix/var/nix/userpool",
    RemoveEmptyDir "/nix/var/nix",
    RemoveEmptyDir "/nix/var",
    GiveNixDir "/nix" installer,
    RemoveRecord "/nix/.nova-nix-daemon"
  ]

stepsOf :: Found -> Either [Refusal] [Step]
stepsOf = either (Left . NE.toList) (Right . planSteps) . uninstallPlan

without :: (Step -> Bool) -> [Step]
without gone = filter (not . gone) allSteps

isNixStep :: Step -> Bool
isNixStep = \case
  GiveNixDir _ _ -> True
  RemoveRecord _ -> True
  _ -> False

plans :: [(Text, Found, Either [Refusal] [Step])]
plans =
  [ ("all of it, in order", installed, Right allSteps),
    ("nothing", bare, Right []),
    ("another group and another's account are no install", bare {foundGroup = Just (Group 999 [] []), foundUsers = [(1, Account 30001 30000 "Nix build user 1")], foundLinks = ["/nix"]}, Right []),
    ( "an empty group of the build users' id is what is left of one",
      bare {foundGroup = Just (Group 30000 [] [])},
      Right [MarkRemoving "/nix/.nova-nix-daemon", RemoveGroup, GiveNixDir "/nix" installer, RemoveRecord "/nix/.nova-nix-daemon"]
    ),
    ( "and one that lists build users no account has",
      bare {foundGroup = Just (Group 30000 ["nixbld1", "nixbld32"] ["nixbld1", "nixbld32"])},
      Right [MarkRemoving "/nix/.nova-nix-daemon", RemoveGroup, GiveNixDir "/nix" installer, RemoveRecord "/nix/.nova-nix-daemon"]
    ),
    ("and not one that lists anyone else", bare {foundGroup = Just (Group 30000 ["nixbld1", "me"] ["nixbld1", "me"])}, Right []),
    ("a unit alone", bare {foundService = True}, Right [MarkRemoving "/nix/.nova-nix-daemon", RemoveService, GiveNixDir "/nix" installer, RemoveRecord "/nix/.nova-nix-daemon"]),
    ( "cut short before the last step",
      bare {foundRecord = RecordedRemoving, foundNix = Just (NixDir 1000 1000 0o755)},
      Right [RemoveRecord "/nix/.nova-nix-daemon"]
    ),
    ( "what puts the program on every PATH keeps /nix root's",
      installed {foundHolds = ["/nix/var/nova-nix"], foundVar = Just ["nix", "nova-nix"]},
      Right (filter (/= RemoveEmptyDir "/nix/var") (without isNixStep))
    ),
    ( "which root may be given all the same",
      installed {foundOwnerId = 0, foundOwner = Just (Owner 0 0), foundHolds = ["/nix/var/nova-nix"]},
      Right (MarkRemoving "/nix/.nova-nix-daemon" : RemoveService : GiveStore "/nix/store" (Owner 0 0) : filter (/= GiveNixDir "/nix" installer) (drop 3 allSteps))
    ),
    ( "every reason at once",
      installed
        { foundLinks = ["/nix/store"],
          foundUpstream = Just "db",
          foundNix = Just (NixDir 5 5 0o755),
          foundSurvey = Survey True [Unfit Foreign "f", Unfit LinkedOutside "l"],
          foundMounts = ["m"],
          foundSystemd = False
        },
      Left [NotAFolder "/nix/store", UpstreamStore "db", NixOfAnother "/nix", Unfit Foreign "f", Unfit LinkedOutside "l", Mounted "m", NoSystemd]
    ),
    ("a record alone needs no systemd", bare {foundRecord = RecordedRemoving, foundNix = Just (NixDir 1000 1000 0o755), foundSystemd = False}, Right [RemoveRecord "/nix/.nova-nix-daemon"]),
    ( "a user that left the passwd file and not yet the group's is no stranger",
      installed {foundUsers = [(2, ourAccount 2)]},
      Right (map (\step -> if step == RemoveUsers (1 :| [2]) then RemoveUsers (2 :| []) else step) allSteps)
    ),
    ( "a mount of the machine's own at var/nix stays, and var with it",
      installed {foundOwnMounts = ["/nix/var/nix"]},
      Right (without (`elem` [RemoveEmptyDir "/nix/var/nix", RemoveEmptyDir "/nix/var"]))
    ),
    ( "a mount of the machine's own at var stays",
      installed {foundOwnMounts = ["/nix/var"]},
      Right (without (== RemoveEmptyDir "/nix/var"))
    ),
    ("no account for the owner", installed {foundOwner = Nothing, foundOwnerId = 7}, Left [NoSuchOwner 7])
  ]

-- | A build user of these names with another note, id or group stays, and so
-- does the group it is in.
others :: [Account]
others =
  [ Account 30002 30000 "Nix build user 2",
    Account 40000 30000 "nova-nix build user 2",
    Account 30002 100 "nova-nix build user 2"
  ]

-- ---------------------------------------------------------------------------
-- A model of a machine
-- ---------------------------------------------------------------------------

applied :: Found -> Step -> Found
applied found = \case
  MarkRemoving _ -> found {foundRecord = RecordedRemoving}
  RemoveService -> found {foundService = False}
  GiveStore _ _ -> found {foundSurvey = cleanSurvey}
  -- userdel takes a user out of the group too, and dscl on macOS does not.
  RemoveUsers gone ->
    found
      { foundUsers = filter ((`notElem` gone) . fst) (foundUsers found),
        foundGroup = fmap (\group -> group {groupMembers = filter (`notElem` fmap (buildUserName linuxConvention) gone) (groupMembers group)}) (foundGroup found)
      }
  RemoveGroup -> found {foundGroup = Nothing}
  RemoveDaemonDir gone ->
    found
      { foundDaemonDirs = filter (/= gone) (foundDaemonDirs found),
        foundState = fmap (filter (\name -> "/nix/var/nix/" <> name /= gone)) (foundState found)
      }
  RemoveEmptyDir "/nix/var" -> found {foundVar = Nothing}
  RemoveEmptyDir _ -> found {foundState = Nothing, foundVar = fmap (filter (/= "nix")) (foundVar found)}
  GiveNixDir _ owner -> found {foundNix = Just (NixDir (ownerUser owner) (ownerGroup owner) 0o755)}
  RemoveRecord _ -> found {foundRecord = NoRecord}
  _ -> found

genFound :: QC.Gen Found
genFound = do
  owner <- QC.elements [installer, Owner 0 0]
  holds <- QC.elements [[], ["/nix/var/nova-nix"]]
  users <- QC.sublistOf (foundUsers installed)
  service <- QC.arbitrary
  varExtra <- QC.sublistOf ["nova-nix", "log"]
  stateExtra <- QC.sublistOf ["profiles"]
  pure
    installed
      { foundOwner = Just owner,
        foundOwnerId = ownerUser owner,
        foundHolds = holds,
        foundUsers = users,
        foundService = service,
        foundVar = Just ("nix" : varExtra),
        foundState = Just (["daemon-socket", "userpool"] <> stateExtra)
      }

-- | Cut a run off after any step and run it again.
prop_runAgainDoesTheRest :: QC.Property
prop_runAgainDoesTheRest =
  QC.forAll genFound $ \found -> case stepsOf found of
    Left refusals -> QC.counterexample (show refusals) False
    Right steps ->
      QC.conjoin
        [ stepsOf (foldl' applied found (take count steps)) QC.=== Right (drop count steps)
        | count <- [0 .. length steps]
        ]

notesOf :: Found -> [Text]
notesOf = either (const []) planNotes . uninstallPlan

-- | A folder of the store's device that is root's.
folder :: Node
folder = Node Directory 0o755 0 0 1 2 2

testDaemonUninstallPosix :: IO [Bool]
testDaemonUninstallPosix = do
  putStrLn "daemon uninstall on Linux:"
  sequence
    [ runTest "plans" $ allFailures [assertEqual label expected (stepsOf found) | (label, found, expected) <- plans],
      runTest "a build user of another's note, id or group is left, and the group with it" $
        allFailures
          [ assertEqual
              "steps"
              (Right [if step == RemoveUsers (1 :| [2]) then RemoveUsers (1 :| []) else step | step <- allSteps, step /= RemoveGroup])
              (stepsOf installed {foundUsers = [(1, ourAccount 1), (2, other)]})
          | other <- others
          ],
      runTest "a group with a stranger in it, or of another id, is left" $
        allFailures
          [ assertEqual "steps" (Right (filter (/= RemoveGroup) allSteps)) (stepsOf installed {foundGroup = Just group})
          | group <- [Group 30000 ["nixbld1", "nixbld2", "ada"] [], Group 999 ["nixbld1"] []]
          ],
      runTestM "a run cut short and run again does the rest" (quickly prop_runAgainDoesTheRest),
      runTest "a mount that a walk would enter, or that a user can make, is refused" $
        assertEqual
          "mounts"
          ["/nix/store/x", "/nix/var/nix/userpool", "/nix/var"]
          ( refusedMounts "/nix" . mountInfo . mconcat $
              [ "1 0 8:1 / " <> point <> " rw shared:1 - " <> kind <> " src rw\n"
              | (point, kind) <- [("/nix", "ext4"), ("/nix/store", "ext4"), ("/nix/store/x", "ext4"), ("/nix/store-x", "fuse"), ("/nix/var/nix/userpool", "tmpfs"), ("/nix/var", "fuse.sshfs"), ("/nix/var/log", "ext4")]
              ]
          ),
      runTest "what stays and who can change the store are said" $
        let changes = "The new owner can change every program in the store, those in root's and other users' profiles included."
         in allFailures
              [ assertEqual "another user" [changes] (notesOf installed),
                assertEqual "root" [] (notesOf installed {foundOwnerId = 0, foundOwner = Just (Owner 0 0)}),
                assertEqual "a mount" [changes, "Left /nix/var/nix in place: it is a mount of its own."] (notesOf installed {foundOwnMounts = ["/nix/var/nix"]})
              ],
      runTest "the faults of a node: another's, a device, and a folder alone on another device" $
        let fault = faultOf (handBackRule installer 0 [30001] 1) "p" Nothing
         in allFailures
              [ assertEqual "root's" Nothing (fault folder),
                assertEqual "a build user's" Nothing (fault folder {nodeUser = 30001}),
                assertEqual "another's" (Just Foreign) (fault folder {nodeUser = 5}),
                assertEqual "a device" (Just DeviceNode) (fault folder {nodeKind = Device}),
                assertEqual "a folder elsewhere" (Just OtherDevice) (fault folder {nodeDevice = 9}),
                assertEqual "a file elsewhere" Nothing (fault folder {nodeKind = File, nodeDevice = 9})
              ],
      runTest "what is another account's than the folder it is in may have been moved there" $
        let under owner = faultOf (handBackRule owner 0 [30001] 1) "p" . Just
            owners = folder {nodeUser = 1000}
            builders = folder {nodeUser = 30001}
         in allFailures
              [ assertEqual "root's in the owner's" (Just Strayed) (under installer owners folder {nodeKind = File}),
                assertEqual "a build user's in the owner's" (Just Strayed) (under installer owners builders),
                assertEqual "root's in a build user's" (Just Strayed) (under installer builders folder {nodeKind = File}),
                assertEqual "a build user's own" Nothing (under installer builders builders),
                assertEqual "the owner's in a build user's, as a run cut short leaves" Nothing (under installer builders owners),
                assertEqual "a build user's in root's" Nothing (under installer folder builders),
                assertEqual "the owner's in the owner's" Nothing (under installer owners owners),
                assertEqual "the owner's in root's, as a run cut short leaves" Nothing (under installer folder owners),
                assertEqual "root's in root's" Nothing (under installer folder folder),
                assertEqual "where root is the owner" Nothing (under (Owner 0 0) builders folder)
              ],
      runTest "the build users are removed in one step, named by the ends of a run" $
        allFailures
          [ assertEqual "words" ("remove the build " <> named) (describeStep linuxConvention (RemoveUsers numbers))
          | (numbers, named) <-
              [ (1 :| [2 .. 32], "users nixbld1 to nixbld32"),
                (5 :| [], "user nixbld5"),
                (1 :| [3], "users nixbld1, nixbld3")
              ]
          ],
      runTest "a mount of var or var/nix is the machine's own" $
        assertEqual
          "mounts"
          ["/nix/var", "/nix/var/nix"]
          (ownMounts "/nix" (mountInfo (mconcat ["1 0 8:1 / " <> point <> " rw - ext4 src rw\n" | point <- ["/nix", "/nix/var", "/nix/var/nix", "/nix/var/log"]]))),
      runTest "who the store goes to" $
        let asked user sudo = ownerAsked "uninstall" (Caller user sudo "/p q/nova-nix") MakeChanges
         in allFailures
              [ assertEqual "root itself" (Right 0) (asked 0 Nothing Nothing),
                assertEqual "named" (Right 1000) (asked 0 (Just "1001") (Just 1000)),
                assertEqual "sudo by root" (Right 0) (asked 0 (Just "0") Nothing),
                assertEqual "sudo" (Left "under sudo, name whose store it is with --owner; run: sudo '/p q/nova-nix' daemon uninstall --owner 1000") (asked 0 (Just "1000") Nothing),
                assertEqual "not root" (Left "this takes root; run: sudo '/p q/nova-nix' daemon uninstall --owner 1000 --dry-run") (ownerAsked "uninstall" (Caller 1000 Nothing "/p q/nova-nix") DryRun Nothing)
              ]
    ]

#if !defined(mingw32_HOST_OS)

-- ---------------------------------------------------------------------------
-- A tree of the test's own
-- ---------------------------------------------------------------------------

-- | A store as a daemon keeps it, with links that lead out of it.
install :: FilePath -> IO ()
install base = do
  let store = base </> "nix" </> "store"
  writeNode (base </> "outside/file") 0o666
  writeNode (store </> "a-x/bin/setid") 0o4755
  writeNode (store </> "a-x/open") 0o666
  Posix.createLink (store </> "a-x/open") (store </> "a-x/again")
  Posix.createSymbolicLink (base </> "outside") (store </> "a-x/out")
  Posix.createSymbolicLink (base </> "outside/file") (store </> "a-x/file")
  Posix.setFileMode (base </> "outside") 0o777
  Posix.setFileMode (store </> "a-x") 0o777
  Posix.setFileMode store 0o1775
  writeNode (base </> "nix/var/nix/daemon-socket/socket") 0o666
  writeNode (base </> "nix/var/nix/userpool/30001") 0o600
  writeNode (base </> "unit") 0o644
  Posix.setFileMode (base </> "nix") 0o755

isStrayed :: Refusal -> Bool
isStrayed = \case
  Unfit Strayed _ -> True
  _ -> False

lookedFor :: Places -> IO Found
lookedFor places = User.getEffectiveUserID >>= lookAt places . fromIntegral

testDaemonUninstallPosixIO :: IO [Bool]
testDaemonUninstallPosixIO = do
  putStrLn "daemon uninstall on a tree:"
  sequence
    [ runTestM "hands the store back, following no link, and leaves nothing" $ onFolder $ \base -> do
        install base
        let nix = base </> "nix"
            store = nix </> "store"
        outside <- traverse (nodeAt . (base </>)) ["outside", "outside/file"]
        (places, programs) <- placesIn base
        given <- otherGroup
        found <- lookedFor places
        case uninstallPlan found of
          Left refusals -> pure (Fail (T.pack (show refusals)))
          Right plan -> do
            mapM_ (perform places) (planSteps plan)
            outsideAfter <- traverse (nodeAt . (base </>)) ["outside", "outside/file"]
            nodes <- for ["", "a-x", "a-x/bin", "a-x/bin/setid", "a-x/open", "a-x/out", "a-x/file"] (nodeAt . (store </>))
            nixAfter <- nodeAt nix
            left <- Dir.listDirectory nix
            unit <- Dir.doesFileExist (base </> "unit")
            ran <- programs
            again <- lookedFor places
            pure $
              assertEqual "outside" outside outsideAfter
                `andThen` assertEqual "groups" (replicate 7 given) (map snd nodes)
                `andThen` assertEqual "modes" [0o755, 0o755, 0o755, 0o755, 0o644] (map fst (take 5 nodes))
                `andThen` assertEqual "/nix" (0o755, given) nixAfter
                `andThen` assertEqual "left in /nix" ["store"] left
                `andThen` assertEqual "the unit" False unit
                `andThen` assertEqual
                  "programs"
                  [ ("systemctl", ["disable", "--now", "unit"]),
                    ("systemctl", ["is-failed", "--quiet", "unit"]),
                    ("systemctl", ["daemon-reload"]),
                    ("userdel", ["nixbld1"]),
                    ("groupdel", ["nixbld"])
                  ]
                  (filter ((/= ["is-active"]) . take 1 . snd) ran)
                `andThen` assertEqual "again" (Right []) (stepsOf again),
      runTestM "a file with a name outside the store is refused" $ onFolder $ \base -> do
        install base
        Posix.createLink (base </> "outside/file") (base </> "nix/store/a-x/linked")
        (places, _) <- placesIn base
        found <- lookedFor places
        pure (assertEqual "refused" (Left [Unfit LinkedOutside (base </> "nix/store/a-x/linked")]) (stepsOf found)),
      runTestM "another account's store is refused by the look, and the give on it changes nothing" $ onFolder $ \base -> do
        install base
        let nix = base </> "nix"
            store = nix </> "store"
            nodes = for ["", "a-x", "a-x/bin/setid", "a-x/open", "a-x/out"] (nodeAt . (store </>))
        (places, _) <- placesIn base
        user <- fromIntegral <$> User.getEffectiveUserID
        given <- otherGroup
        -- Neither root's id nor the owner's is the one the tree has.
        let stranger = Owner (user + 2) given
            elsewhere =
              places
                { placeRootUser = user + 1,
                  placeAccounts = (placeAccounts places) {ownerOfId = \_ -> pure (Just stranger)}
                }
        before <- nodes
        found <- lookAt elsewhere (user + 2)
        gave <- try (perform elsewhere (GiveStore store stranger))
        after <- nodes
        let foreignRefusals = [refusal | refusal@(Unfit Foreign _) <- fromLeft [] (stepsOf found)]
        pure $
          assertEqual "refusals of nodes" 1 (length foreignRefusals)
            `andThen` assertEqual "the give" (Left True) (either (Left . isUserError) Right (gave :: Either IOException ()))
            `andThen` assertEqual "nothing changed" before after,
      runTestM "root's file in the owner's folder is refused, and a run cut short in the walk finishes" $ onFolder $ \base -> do
        install base
        let store = base </> "nix/store"
        writeNode (store </> "b-y/inner") 0o644
        (places, _) <- placesIn base
        user <- fromIntegral <$> User.getEffectiveUserID
        given <- otherGroup
        let owner = Owner user given
            rootUser = user + 1
        -- The test user is the owner, and the nodes named are said to be
        -- root's, which a test cannot make them.
        let rootsNodes paths = do
              roots <- for paths $ fmap Posix.fileID . Posix.getSymbolicLinkStatus . (store </>)
              pure
                places
                  { placeRootUser = rootUser,
                    placeUserOf = \status -> if Posix.fileID status `elem` roots then rootUser else user
                  }
        moved <- rootsNodes ["", "a-x/open"]
        before <- nodeAt (store </> "a-x/open")
        refused <- stepsOf <$> lookAt moved user
        gave <- try (perform moved (GiveStore store owner))
        after <- nodeAt (store </> "a-x/open")
        -- One folder given and the rest still root's, each said to be so until
        -- it has the group it is given to.
        claimed <- rootsNodes ["", "b-y", "b-y/inner"]
        let cut = claimed {placeUserOf = \status -> if fromIntegral (Posix.fileGroup status) == given then user else placeUserOf claimed status}
        resumed <- lookAt cut user
        perform cut (GiveStore store owner)
        groups <- traverse (fmap snd . nodeAt . (store </>)) ["", "b-y", "b-y/inner"]
        pure $
          assertEqual "the look" [True] [any isStrayed refusals | Left refusals <- [refused]]
            `andThen` assertEqual "the give" (Left True) (either (Left . isUserError) Right (gave :: Either IOException ()))
            `andThen` assertEqual "nothing changed" before after
            `andThen` assertEqual "cut short" [] (fromLeft [] (stepsOf resumed))
            `andThen` assertEqual "given" [given, given, given] groups,
      runTestM "what a build user left is given where its mode changes, and by a run after one cut short in it" $ onFolder $ \base -> do
        let store = base </> "nix/store"
            left = [store </> "b-y", store </> "b-y/inner", store </> "b-y/last"]
        (places, _) <- placesIn base
        user <- fromIntegral <$> User.getEffectiveUserID
        given <- otherGroup
        outcomes <- for [[], ["b-y/inner"]] $ \givenBefore -> do
          Dir.removePathForcibly (base </> "nix")
          install base
          writeNode (store </> "b-y/inner") 0o664
          Posix.createLink (store </> "b-y/inner") (store </> "b-y/last")
          built <- traverse (fmap Posix.fileID . Posix.getSymbolicLinkStatus) left
          for_ givenBefore $ \name -> Posix.setOwnerAndGroup (store </> name) (-1) (fromIntegral given)
          -- What is not given yet is said to be a build user's in that folder
          -- and root's elsewhere, which a test cannot make it.
          let rootUser = user + 1
              told status
                | fromIntegral (Posix.fileGroup status) == given = user
                | Posix.fileID status `elem` built = buildUserId linuxConvention 1
                | otherwise = rootUser
          perform places {placeRootUser = rootUser, placeUserOf = told} (GiveStore store (Owner user given))
          traverse nodeAt left
        pure (assertEqual "given" (replicate 2 [(0o755, given), (0o644, given), (0o644, given)]) outcomes),
      runTestM "a folder is closed to others before what it holds is given" $ onFolder $ \base -> do
        install base
        let store = base </> "nix/store"
        Posix.setFileMode store 0o777
        (places, _) <- placesIn base
        user <- fromIntegral <$> User.getEffectiveUserID
        given <- otherGroup
        seen <- newIORef []
        let watching =
              places
                { placeHost =
                    (placeHost places)
                      { hostStripAttributes = \_ _ _ -> nodeAt store >>= \(mode, _) -> modifyIORef' seen (mode :)
                      }
                }
        perform watching (GiveStore store (Owner user given))
        assertEqual "modes" [0o755] . nubOrd <$> readIORef seen,
      runTestM "nothing under a refused mount is read, and no systemd is seen" $ onFolder $ \base -> do
        install base
        Posix.createLink (base </> "outside/file") (base </> "nix/store/a-x/linked")
        (places, _) <- placesIn base
        let point = base </> "nix/store"
            fused =
              places
                { placeMounts = pure (mountInfo (T.pack ("1 0 0:1 / " <> point <> " rw - fuse src rw\n"))),
                  placeSystemd = base </> "no-systemd"
                }
        found <- lookedFor fused
        pure (assertEqual "refused" (Left [Mounted point, NoSystemd]) (stepsOf found)),
      runTestM "the record is written beside and renamed, and only root's own file is one" $ onFolder $ \base -> do
        install base
        let record = base </> "nix/.nova-nix-daemon"
        (places, _) <- placesIn base
        -- Neither the record nor the file beside it is written through a link.
        Posix.createSymbolicLink (base </> "outside/file") record
        Posix.createSymbolicLink (base </> "outside/file") (record <> ".new")
        linked <- foundRecord <$> lookedFor places
        perform places (MarkRemoving record)
        written <- foundRecord <$> lookedFor places
        bytes <- BS.readFile record
        outside <- BS.readFile (base </> "outside/file")
        Posix.createLink record (base </> "nix/second")
        twice <- foundRecord <$> lookedFor places
        pure $
          assertEqual "records" [NoRecord, RecordedRemoving, NoRecord] [linked, written, twice]
            `andThen` assertEqual "bytes" "/nix is root's for the nova-nix daemon; nova-nix self uninstall --daemon gives it back\nstate=removing\n" bytes
            `andThen` assertEqual "outside" "x" outside,
      runTestM "the program and a startup file that names it are found" $ onFolder $ \base -> do
        install base
        let program = base </> "nix/var/nova-nix"
        (places, _) <- placesIn base
        none <- foundHolds <$> lookedFor places
        Dir.createDirectory program
        BS.writeFile (base </> "bashrc") ("export PATH=\"" <> BC.pack (program </> "bin") <> ":${PATH}\"\n")
        both <- foundHolds <$> lookedFor places
        pure (assertEqual "holds" [[], [program, base </> "bashrc"]] [none, both]),
      runTestM "a machine with no install changes nothing" $ onFolder $ \base -> do
        (places, programs) <- placesIn base
        found <- lookedFor (noAccounts places)
        ran <- programs
        pure $
          assertEqual "steps" (Right []) (stepsOf found)
            `andThen` assertEqual "asked alone" [("systemctl", ["is-active", "--quiet", "unit"])] ran
    ]

#else

testDaemonUninstallPosixIO :: IO [Bool]
testDaemonUninstallPosixIO = pure []

#endif
