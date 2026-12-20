{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Build users ("Nix.Builder.BuildUser").
--
-- 'testBuildUsersPure' holds the setting, the refusal of a build user's
-- connection and the choice of a member to upstream's rules, the choice
-- over a model of the user database.  The rest needs root and a group of
-- build users: CI's Linux build makes @nixbld@ and two members, then runs
-- 'buildUsersRootChild' under sudo, which builds as them, unsandboxed and
-- in the sandbox, and checks whom a build ran as, what its output is, that
-- a node another user owns fails the build, that a process a build left
-- is killed, and that a build waits for a free member.
module Test.BuildUser
  ( testBuildUsersPure,
    testBuildUsersUnprivilegedIO,
    buildUsersRootFlag,
    buildUsersRootChild,
  )
where

import Control.Monad.State.Strict (State, evalState, gets, modify', runState)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import Nix.Builder.BuildUser (BuildUsers (NoBuildUsers), Member (..), ProcessPrivilege (..), UserDatabase (..), acquireBuildUser, buildUsersFor, changeNotifyPrivilege, checkLogonSid, classifyPrivileges, defaultBuildUsersGroup, fixedOutputUsers, peerInBuildUsersGroup, poolMembers, privilegesBeyondChangeNotify, skippingPassedOver, userPoolDir, waitingForBuildUserMessage, withBuildUser, worldWritableMessage)
import Nix.Builder.Quarantine (quarantineFileName, slotSetAside)
import Nix.Builder.Sandbox (SlotContainment (Uncontained))
import Nix.Daemon.BuildAccounts (AccountPool (..), Slot (..), parseSlotName)
import Nix.Store.Access (Sid, sidFromText, sidText)
import qualified System.Directory as Dir
import System.FilePath ((</>))
import qualified System.Info
import qualified Test.QuickCheck as QC

#if defined(mingw32_HOST_OS)

import Control.Exception (IOException, try)
import System.Directory (doesDirectoryExist, getTemporaryDirectory, removePathForcibly)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Test.Harness (TestResult (..), andThen, assertEqual, giveSlotsBack, runTest, runTestM, testLogger)

#else

import Control.Concurrent.Async (race, wait, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (unless, void, when)
import Data.Bits ((.&.))
import Data.Foldable (traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (catMaybes)
import Foreign.C.Error (Errno (..), eINVAL, ePERM)
import Foreign.C.Types (CInt (..), CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import qualified Nix.Builder as Builder
import Nix.Builder.Protection (NewPrivileges (..))
import qualified Nix.Builder.Sandbox as Sandbox
import qualified Nix.Builder.Sandbox.Spawn as Spawn
import Nix.Logger (plainLogger)
import Nix.Store (Store (..), closeStore, openStore)
import Nix.Store.Path (StoreDir (..), defaultStoreDir, storePathToFilePath, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, doesPathExist, getTemporaryDirectory, removePathForcibly)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FileLock (SharedExclusive (Exclusive), tryLockFile, unlockFile)
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.Posix.Files (fileMode, fileOwner, getSymbolicLinkStatus, setFileMode, setOwnerAndGroup)
import qualified System.Posix.User.ByteString as User
import qualified System.Process as Proc
import Test.Builder (linuxSandboxConfig, nonesuchBuiltinDrv, nonesuchBuiltinLog, pastaChecks, pastaFailureChecks, pastaRunsHere, sandboxPastaVar, withHostPython)
import Test.Harness (TestResult (..), andThen, assertEqual, bytesText, exitedMessage, failedText, giveSlotsBack, mkTestBuildDrv, runTest, runTestM, testDrvPath, testLogger, textLogger)
import Text.Read (readMaybe)

#endif

-- ---------------------------------------------------------------------------
-- Without root
-- ---------------------------------------------------------------------------

-- | The setting, the refusal of a peer, and the choice of a member.
testBuildUsersPure :: IO [Bool]
testBuildUsersPure = do
  putStrLn "builder/build-users"
  sequence
    [ runTest "build-users-group defaults to nixbld for root and for a process that can start one as another account, and to nothing for anyone else, one that holds one of the two privileges included, and builds run as its members only for the first two with it set" $
        assertEqual "root's default" "nixbld" (defaultBuildUsersGroup RunsAsRoot)
          `andThen` assertEqual "a service's default" "nixbld" (defaultBuildUsersGroup CanStartAsAccount)
          `andThen` assertEqual "a process holding one privilege's default" "" (defaultBuildUsersGroup HoldsOneStartPrivilege)
          `andThen` assertEqual "another's default" "" (defaultBuildUsersGroup RunsUnprivileged)
          `andThen` assertEqual "root with a group" supported (buildUsersFor RunsAsRoot pool "nixbld" /= NoBuildUsers)
          `andThen` assertEqual "a service with a group" supported (buildUsersFor CanStartAsAccount pool "nixbld" /= NoBuildUsers)
          `andThen` assertEqual "root with none" NoBuildUsers (buildUsersFor RunsAsRoot pool "")
          `andThen` assertEqual "a service with none" NoBuildUsers (buildUsersFor CanStartAsAccount pool "")
          `andThen` assertEqual "a process holding one privilege with a group" NoBuildUsers (buildUsersFor HoldsOneStartPrivilege pool "nixbld")
          `andThen` assertEqual "another with a group" NoBuildUsers (buildUsersFor RunsUnprivileged pool "nixbld"),
      runTest "a Windows token that holds both privileges that start a process as another account can start one, one that holds either alone holds one, and any other holds none, whatever else it holds" $
        assertEqual "both" CanStartAsAccount (classifyPrivileges [changeNotifyPrivilege, assignPrimaryToken, increaseQuota])
          `andThen` assertEqual "both, in the other order, among others" CanStartAsAccount (classifyPrivileges [increaseQuota, "SeImpersonatePrivilege", assignPrimaryToken])
          `andThen` assertEqual "the first alone" HoldsOneStartPrivilege (classifyPrivileges [changeNotifyPrivilege, assignPrimaryToken])
          `andThen` assertEqual "the second alone, among others" HoldsOneStartPrivilege (classifyPrivileges ["SeDebugPrivilege", increaseQuota])
          `andThen` assertEqual "neither, one privilege" RunsUnprivileged (classifyPrivileges [changeNotifyPrivilege])
          `andThen` assertEqual "neither, others" RunsUnprivileged (classifyPrivileges [changeNotifyPrivilege, "SeImpersonatePrivilege", "SeTcbPrivilege"])
          `andThen` assertEqual "no privilege" RunsUnprivileged (classifyPrivileges [])
          `andThen` assertEqual "both, with the one that creates a symbolic link, which the install grants beside them" CanStartAsAccount (classifyPrivileges [changeNotifyPrivilege, assignPrimaryToken, increaseQuota, createSymbolicLink])
          `andThen` assertEqual "one of the two and the one that creates a link is no more than the one" HoldsOneStartPrivilege (classifyPrivileges [increaseQuota, createSymbolicLink])
          `andThen` assertEqual "the one that creates a link alone starts nothing" RunsUnprivileged (classifyPrivileges [changeNotifyPrivilege, createSymbolicLink]),
      runTestM "a token's class is set by how many of the two privileges that start a process as another account it holds, in any order and with any others, and the privileges beyond SeChangeNotifyPrivilege are the ones held but it" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll (QC.listOf (QC.elements (changeNotifyPrivilege : assignPrimaryToken : increaseQuota : createSymbolicLink : otherPrivileges))) $ \privileges ->
              let startsHeld = length (filter (`elem` privileges) [assignPrimaryToken, increaseQuota])
                  expected = case startsHeld of
                    2 -> CanStartAsAccount
                    0 -> RunsUnprivileged
                    _ -> HoldsOneStartPrivilege
                  beyond = privilegesBeyondChangeNotify privileges
               in classifyPrivileges privileges QC.=== expected
                    QC..&&. classifyPrivileges (reverse privileges) QC.=== expected
                    QC..&&. QC.counterexample "SeChangeNotifyPrivilege is left out" (changeNotifyPrivilege `notElem` beyond)
                    QC..&&. QC.counterexample "nothing else is" (length beyond + length (filter (== changeNotifyPrivilege) privileges) == length privileges)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTest "the user pool is the userpool directory of the state directory it is given" $
        assertEqual "named" ("/s" </> "userpool") (userPoolDir "/s"),
      runTest "the file that sets a slot aside is its SID and a suffix, which the file of its lock never has, so the lock file is never taken for one" $
        case traverse sidFromText ["S-1-5-21-1-2-3-1001", "S-1-5-21-1-2-3-1002"] of
          Just [first, second] ->
            assertEqual "named" "S-1-5-21-1-2-3-1001.quarantine" (quarantineFileName first)
              `andThen` assertEqual "apart from the lock's" True (quarantineFileName first /= T.unpack (sidText first))
              `andThen` assertEqual "one per slot" True (quarantineFileName first /= quarantineFileName second)
          _ -> Fail "the tests' SIDs do not read as SIDs",
      runTestM "a slot is set aside once the file that sets it aside is in the pool, whatever the file is, a link that leads nowhere included, and not otherwise" $
        case sidFromText "S-1-5-21-1-2-3-1001" of
          Just slot -> do
            temporary <- Dir.getTemporaryDirectory
            let setAsidePool = temporary </> "nova-nix-test-set-aside-pool"
                file = setAsidePool </> quarantineFileName slot
            Dir.removePathForcibly setAsidePool
            Dir.createDirectoryIfMissing True setAsidePool
            absent <- slotSetAside setAsidePool slot
            BS.writeFile file "a process remains"
            written <- slotSetAside setAsidePool slot
            Dir.removeFile file
            linked <- try (Dir.createFileLink "leads-nowhere" file)
            dangling <- slotSetAside setAsidePool slot
            Dir.removePathForcibly setAsidePool
            pure $
              assertEqual "no file" False absent
                `andThen` assertEqual "a file" True written
                -- A Windows account that may not make links cannot make this
                -- one, and there is nothing to read of it then.
                `andThen` either (\(_ :: IOException) -> Pass) (const (assertEqual "a link that leads nowhere" True dangling)) linked
          Nothing -> pure (Fail "the tests' SID does not read as a SID"),
      runTest "a peer whose primary group is the build users' is refused, and no other" $
        assertEqual "build user" True (peerInBuildUsersGroup "nixbld" (Just "nixbld"))
          `andThen` assertEqual "another group" False (peerInBuildUsersGroup "nixbld" (Just "users"))
          `andThen` assertEqual "no group" False (peerInBuildUsersGroup "nixbld" Nothing)
          `andThen` assertEqual "no setting" False (peerInBuildUsersGroup "" (Just "")),
      runTest "a group that is missing, has no members or names a missing user is refused in upstream's words" $
        assertEqual "missing" (Left "the group 'nixbld' specified in 'build-users-group' does not exist") (fst (acquired Map.empty Set.empty []))
          `andThen` assertEqual "empty" (Left "the build users group 'nixbld' has no members") (fst (acquired (Map.singleton "nixbld" (buildGid, [])) Set.empty []))
          `andThen` assertEqual "a missing member" (Left "the user 'ghost' in the group 'nixbld' does not exist") (fst (acquired (groupOf ["ghost"]) Set.empty [])),
      runTest "the first member whose lock is free is taken, with its supplementary groups but the build users' own, and those after it are not looked up" $
        let (outcome, model) = acquired (groupOf (memberNames 3)) (Set.singleton (uidOf 1)) []
         in assertEqual "taken" (Right (Just (Member "nixbld2" (uidOf 2) buildGid [kvmGid], uidOf 2))) outcome
              `andThen` assertEqual "locks" (Set.fromList [uidOf 1, uidOf 2]) (modelLocked model)
              `andThen` assertEqual "looked up" ["nixbld2", "nixbld1"] (modelLookedUp model),
      runTest "with every member taken there is none to take, and no lock is held" $
        let locked = Set.fromList (map uidOf [1, 2])
            (outcome, model) = acquired (groupOf (memberNames 2)) locked []
         in assertEqual "none" (Right Nothing) outcome `andThen` assertEqual "locks" locked (modelLocked model),
      runTest "a member that is the user nova-nix runs as is refused in upstream's words, and its lock given back" $
        let (outcome, model) = acquired (groupOf (memberNames 2)) Set.empty [uidOf 1]
         in assertEqual "refused" (Left "the Nix user should not be a member of 'nixbld'") outcome
              `andThen` assertEqual "locks" Set.empty (modelLocked model),
      runTest "a lock file that cannot be opened refuses the build with the reason" $
        assertEqual "refused" (Left unopenableReason) (evalState (acquireBuildUser (modelDatabase (groupOf (memberNames 2)) (Set.singleton (uidOf 1))) [] "nixbld") (Model Set.empty [])),
      runTestM "the member taken is the first in the group's order whose lock is free, and the only lock taken is its own" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll ((,) <$> QC.choose (1, 6) <*> QC.sublistOf (map uidOf [1 .. 6])) $ \(count, lockedList) ->
              let locked = Set.fromList lockedList
                  (outcome, model) = acquired (groupOf (memberNames count)) locked []
                  firstFree = take 1 [uid | n <- [1 .. count], let uid = uidOf n, Set.notMember uid locked]
               in case (outcome, firstFree) of
                    (Right (Just (member, lock)), [uid]) -> memberUid member QC.=== uid QC..&&. lock QC.=== uid QC..&&. modelLocked model QC.=== Set.insert uid locked
                    (Right Nothing, []) -> modelLocked model QC.=== locked
                    _ -> QC.counterexample (show outcome) False
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTest "a build slot is the first member, in the group's order, whose lock is free, as a user is, and the account the service runs as is refused" $
        case traverse sidFromText ["S-1-5-21-1-2-3-1001", "S-1-5-21-1-2-3-1002", "S-1-5-21-1-2-3-1003", "S-1-5-21-1-2-3-1200"] of
          Just [first, second, third, builders] ->
            let group = (builders, [("nixbld1", first), ("nixbld2", second), ("nixbld3", third)])
                slot ownIds locked = runState (acquireBuildUser (sidDatabase group) ownIds "nixbld") (Set.fromList (map sidText locked))
                (taken, heldAfter) = slot [] [first]
                (none, heldFull) = slot [] [first, second, third]
                (own, heldOwn) = slot [second] [first]
             in assertEqual "taken" (Right (Just (Member "nixbld2" second builders [], sidText second))) taken
                  `andThen` assertEqual "locks" (Set.fromList (map sidText [first, second])) heldAfter
                  `andThen` assertEqual "none" (Right Nothing) none
                  `andThen` assertEqual "every lock kept" (Set.fromList (map sidText [first, second, third])) heldFull
                  `andThen` assertEqual "the service's own account" (Left "the Nix user should not be a member of 'nixbld'") own
                  `andThen` assertEqual "its lock given back" (Set.singleton (sidText first)) heldOwn
          _ -> Fail "the tests' SIDs do not read as SIDs",
      runTest "a slot that is passed over once its lock is held, set aside or waiting for a session, is let go and the next is taken, so a slot set aside between the choice and the lock is not used, and one that is not passed over is taken as before; a check that cannot answer fails the choice with its reason, and lets its lock go" $
        case traverse sidFromText ["S-1-5-21-1-2-3-1001", "S-1-5-21-1-2-3-1002", "S-1-5-21-1-2-3-1200"] of
          Just [first, second, builders] ->
            let group = (builders, [("nixbld1", first), ("nixbld2", second)])
                choose passedOver = runState (acquireBuildUser (skippingPassedOver (pure . Right . (`elem` passedOver)) (sidDatabase group)) [] "nixbld") Set.empty
                (skipped, heldSkipped) = choose [first]
                (none, heldNone) = choose [first, second]
                (plain, heldPlain) = choose []
                (unanswered, heldUnanswered) = runState (acquireBuildUser (skippingPassedOver (const (pure (Left "the system would not say"))) (sidDatabase group)) [] "nixbld") Set.empty
             in assertEqual "the first is passed over" (Right (Just (Member "nixbld2" second builders [], sidText second))) skipped
                  `andThen` assertEqual "its lock is given back, and the next is held" (Set.singleton (sidText second)) heldSkipped
                  `andThen` assertEqual "every slot passed over leaves none" (Right Nothing) none
                  `andThen` assertEqual "no lock is kept" Set.empty heldNone
                  `andThen` assertEqual "none passed over, the first is taken" (Right (Just (Member "nixbld1" first builders [], sidText first))) plain
                  `andThen` assertEqual "and held" (Set.singleton (sidText first)) heldPlain
                  `andThen` assertEqual "a check that cannot answer fails the choice" (Left "the system would not say") unanswered
                  `andThen` assertEqual "and its lock is given back" Set.empty heldUnanswered
          _ -> Fail "the tests' SIDs do not read as SIDs",
      runTest "only the members of the group that are build accounts the password file holds a password for are slots, in the group's order" $
        let members = ["Administrator", "nixbld1", "nixbld01", "nixbld2", "nixbld7", "NIXBLD3", "nixbld", "nixbld2x", "nixbld\255"]
         in assertEqual "slots" ["nixbld1", "nixbld2", "NIXBLD3"] (poolMembers OrdinaryPool (ordinary [1, 2, 3]) members)
              `andThen` assertEqual "no accounts in the file" [] (poolMembers OrdinaryPool [] members)
              `andThen` assertEqual "no members" [] (poolMembers OrdinaryPool (ordinary [1, 2, 3]) []),
      runTest "a pool's slots are the members of its own group that are its accounts: the other pool's accounts are no slot of it, though the file holds passwords for them" $
        let members = ["nixfod1", "nixbld1", "nixfod2", "nixbld2", "nixfod3", "Administrator"]
            both = ordinary [1, 2] <> map (Slot FixedOutputPool) [1, 2]
         in assertEqual "fixed-output slots" ["nixfod1", "nixfod2"] (poolMembers FixedOutputPool both members)
              `andThen` assertEqual "ordinary slots" ["nixbld1", "nixbld2"] (poolMembers OrdinaryPool both members)
              `andThen` assertEqual "a fixed-output account in the ordinary group" [] (poolMembers OrdinaryPool [Slot FixedOutputPool 1] ["nixfod1"])
              `andThen` assertEqual "an ordinary account in the fixed-output group" [] (poolMembers FixedOutputPool (ordinary [1]) ["nixbld1"]),
      runTest "a fixed-output build takes its user from the group of fixed-output builds on Windows, where builds run as slots, and from the group every build takes it from elsewhere" $
        let users = buildUsersFor CanStartAsAccount pool "nixbld"
         in assertEqual "no build users" NoBuildUsers (fixedOutputUsers NoBuildUsers)
              `andThen` assertEqual "another group on Windows alone" (System.Info.os == "mingw32") (fixedOutputUsers users /= users),
      runTestM "a member is a slot or not whatever the others are: the slots are what each member alone is, in the group's order, each with a password in the file, and choosing again changes nothing" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll ((,) <$> QC.listOf (QC.choose (1, 40)) <*> QC.listOf (QC.oneof [(\n -> "nixbld" <> BS8.pack (show (n :: Int))) <$> QC.choose (1, 40), BS.pack <$> QC.listOf QC.arbitrary])) $ \(numbers, members) ->
              let accounts = ordinary numbers
                  slots = poolMembers OrdinaryPool accounts members
                  slotOf name = either (const Nothing) Just (TE.decodeUtf8' name) >>= parseSlotName
               in QC.counterexample "each has a password" (all (maybe False (`elem` accounts) . slotOf) slots)
                    QC..&&. (slots QC.=== concatMap (poolMembers OrdinaryPool accounts . pure) members)
                    QC..&&. (poolMembers OrdinaryPool accounts slots QC.=== slots)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTest "a logon that gives another account than the one whose slot was taken is refused, naming both, and one that gives the same is not" $
        case traverse sidFromText ["S-1-5-21-1-2-3-1001", "S-1-5-21-1-2-3-1002"] of
          Just [locked, other] ->
            assertEqual "the same" (Right locked) (checkLogonSid "nixbld1" locked locked)
              `andThen` assertEqual "another" (Left "the build account 'nixbld1' logged on as S-1-5-21-1-2-3-1002, not as S-1-5-21-1-2-3-1001, the account whose slot was taken; it was renamed or made again while the build waited") (checkLogonSid "nixbld1" locked other)
          _ -> Fail "the tests' SIDs do not read as SIDs",
      runTest "the waiting line and the refusal of a directory others may write are upstream's" $
        assertEqual "waiting" "waiting for a free build user ID for '/nix/store/x.drv'" (waitingForBuildUserMessage "/nix/store/x.drv")
          `andThen` assertEqual "world-writable" "Path \"/tmp\" is world-writable or a symlink. That's not allowed for security." (worldWritableMessage "/tmp")
    ]
  where
    pool = "/nix/var/nix/userpool"
    acquired groups locked own = runState (acquireBuildUser (modelDatabase groups Set.empty) own "nixbld") (Model locked [])
    ordinary = map (Slot OrdinaryPool)

-- | Whether this system has build users, as the tests name them: Linux and
-- macOS, and Windows, where they are build slots.
supported :: Bool
supported = System.Info.os `elem` ["linux", "darwin", "mingw32"]

-- | The two privileges that start a process as another account.
assignPrimaryToken, increaseQuota :: T.Text
assignPrimaryToken = "SeAssignPrimaryTokenPrivilege"
increaseQuota = "SeIncreaseQuotaPrivilege"

-- | The privilege that creates a symbolic link, which the service holds
-- and which starts nothing.
createSymbolicLink :: T.Text
createSymbolicLink = "SeCreateSymbolicLinkPrivilege"

-- | Privileges a hand-edited registration of the service could add, that
-- do not start a process as another account.
otherPrivileges :: [T.Text]
otherPrivileges = ["SeImpersonatePrivilege", "SeDebugPrivilege", "SeBackupPrivilege", "SeRestorePrivilege", "SeTakeOwnershipPrivilege", "SeLoadDriverPrivilege", "SeTcbPrivilege", "SeCreateTokenPrivilege"]

-- | What the model of the user database holds of the pool: the uids whose
-- locks are held, and the users looked up, the latest first.
data Model = Model
  { modelLocked :: !(Set Word32),
    modelLookedUp :: ![BS.ByteString]
  }

-- | A user database holding the groups given, whose every member
-- @nixbldN@ is a user with uid 'uidOf' N and the build users' group as its
-- primary group, and is also in @kvm@; the lock file of each uid in the set
-- given cannot be opened.
modelDatabase :: Map.Map BS.ByteString (Word32, [BS.ByteString]) -> Set Word32 -> UserDatabase (State Model) Word32 Word32
modelDatabase groups unopenable =
  UserDatabase
    { udGroup = \name -> pure (Map.lookup name groups),
      udUser = \name -> do
        modify' (\model -> model {modelLookedUp = name : modelLookedUp model})
        pure (Map.lookup name users),
      udGroups = \_ primary -> pure (nub [primary, kvmGid, buildGid]),
      udTryLock = \uid ->
        if Set.member uid unopenable
          then pure (Left unopenableReason)
          else do
            taken <- gets (Set.member uid . modelLocked)
            if taken
              then pure (Right Nothing)
              else Right (Just uid) <$ modify' (\model -> model {modelLocked = Set.insert uid (modelLocked model)}),
      udRelease = \uid -> modify' (\model -> model {modelLocked = Set.delete uid (modelLocked model)})
    }
  where
    users = Map.fromList [(name, (uid, buildGid)) | n <- [1 .. 6], let name = memberName n, let uid = uidOf n]

-- | A user database as Windows gives it to the pool: the build users'
-- group, @nixbld@, with its SID and its members by name, each a user that
-- is its own primary group and keeps no other.  The locks held are SIDs,
-- as text, which a lock file is named by.
sidDatabase :: (Sid, [(BS.ByteString, Sid)]) -> UserDatabase (State (Set T.Text)) Sid T.Text
sidDatabase (group, members) =
  UserDatabase
    { udGroup = \name -> pure (if name == "nixbld" then Just (group, map fst members) else Nothing),
      udUser = \name -> pure ((\sid -> (sid, sid)) <$> lookup name members),
      udGroups = \_ _ -> pure [],
      udTryLock = \sid -> do
        taken <- gets (Set.member (sidText sid))
        if taken
          then pure (Right Nothing)
          else Right (Just (sidText sid)) <$ modify' (Set.insert (sidText sid)),
      udRelease = modify' . Set.delete
    }

-- | The model's reason a lock file cannot be opened.
unopenableReason :: T.Text
unopenableReason = "opening user lock \"/nix/var/nix/userpool/30001\": permission denied"

-- | The build users' group of the model, holding these members.
groupOf :: [BS.ByteString] -> Map.Map BS.ByteString (Word32, [BS.ByteString])
groupOf members = Map.singleton "nixbld" (buildGid, members)

-- | The model's first members, in order.
memberNames :: Int -> [BS.ByteString]
memberNames count = map memberName [1 .. count]

-- | The model's member N.
memberName :: Int -> BS.ByteString
memberName n = "nixbld" <> BS8.pack (show n)

-- | The model's uid of member N.
uidOf :: Int -> Word32
uidOf n = 30000 + fromIntegral n

-- | The model's build users' group and the other group its members are in.
buildGid, kvmGid :: Word32
buildGid = 30000
kvmGid = 78

-- ---------------------------------------------------------------------------
-- Without root, in IO
-- ---------------------------------------------------------------------------

-- | What a process that is not root may not do: kill a build user's
-- processes, which the shim refuses before it forks, since its child could
-- only become the caller and kill the caller's every other process; and
-- take a build user at all, which 'withBuildUser' refuses before it makes
-- the pool, whatever privilege 'buildUsersFor' was told of.  The suite
-- runs as a user that is not root, and as root these are passed over.  On
-- Windows, whose suite runs as an administrator that cannot start a
-- process as another account, there is no shim to ask, and a build slot is
-- refused for that.
testBuildUsersUnprivilegedIO :: IO [Bool]
testBuildUsersUnprivilegedIO = do
  putStrLn "builder/build-users-unprivileged"
  root <- runsAsRoot
  if root
    then sequence [runTest "a process that is not root takes no build user (skipped: running as root)" Pass]
    else do
      temporary <- getTemporaryDirectory
      let scratch = temporary </> "nova-nix-test-build-users-unprivileged"
          pool = scratch </> "userpool"
      sequence
        [ runTestM "the shim refuses to kill a user's processes for a caller that is not root, before it forks" shimRefusal,
          runTestM "giving back the slots set aside removes the files that set one aside and no lock file, and a pool that does not exist has none" $ do
            removePathForcibly scratch
            let sids = traverse sidFromText ["S-1-5-21-1-2-3-1001", "S-1-5-21-1-2-3-1002"]
            absent <- giveSlotsBack pool
            case sids of
              Just [first, second] -> do
                Dir.createDirectoryIfMissing True pool
                let lockFile = pool </> T.unpack (sidText first)
                BS.writeFile lockFile ""
                BS.writeFile (pool </> quarantineFileName first) "a process remains"
                BS.writeFile (pool </> quarantineFileName second) "a process remains"
                cleared <- giveSlotsBack pool
                left <- Dir.listDirectory pool
                again <- giveSlotsBack pool
                removePathForcibly scratch
                pure $
                  assertEqual "no pool" (Right ()) absent
                    `andThen` assertEqual "cleared" (Right ()) cleared
                    `andThen` assertEqual "left" [T.unpack (sidText first)] left
                    `andThen` assertEqual "again" (Right ()) again
              _ -> pure (Fail "the tests' SIDs do not read as SIDs"),
          runTestM "a process that is not root takes no build user, and makes no pool, whatever privilege it named" $ do
            removePathForcibly scratch
            taken <- withBuildUser testLogger (buildUsersFor RunsAsRoot pool "nixbld") Uncontained "/nix/store/x.drv" (const Nothing) (\_ -> pure ())
            made <- doesDirectoryExist pool
            pure $ case taken of
              Left message ->
                assertEqual "refusal" refusal message
                  `andThen` assertEqual "pool made" False made
              Right ()
                | supported -> Fail "a build user was taken by a process that is not root"
                | otherwise -> assertEqual "pool made" False made
        ]
  where
    refusal
      | System.Info.os == "mingw32" = "builds run as the members of 'nixbld' only for a process that can start one as another account, and this process cannot"
      | otherwise = "builds run as the members of 'nixbld' only for root, and this process is not root"

-- | Whether this process runs as root.  Never on Windows.
runsAsRoot :: IO Bool

-- | The shim's refusal, for a caller that is not root, to kill another
-- user's processes, and of uid 0's: each answered before any child is
-- forked, as the errno the shim returns says, where a fork would answer 0
-- and the child's status.  The other user is @nobody@, whom the caller
-- cannot become, so a shim that forked anyway would still kill nothing.
shimRefusal :: IO TestResult

#if defined(mingw32_HOST_OS)

runsAsRoot = pure False

shimRefusal = pure Pass

#else

runsAsRoot = (== 0) <$> User.getEffectiveUserID

shimRefusal = do
  nobody <- User.getUserEntryForName "nobody"
  refused <- alloca $ \statusPtr -> c_nn_kill_user (fromIntegral (User.userID nobody)) statusPtr
  rootRefused <- alloca $ \statusPtr -> c_nn_kill_user 0 statusPtr
  pure (assertEqual "another user" (errnoValue ePERM) refused `andThen` assertEqual "root" (errnoValue eINVAL) rootRefused)
  where
    errnoValue (Errno number) = number

foreign import ccall safe "nn_kill_user"
  c_nn_kill_user :: CUInt -> Ptr CInt -> IO CInt

#endif

-- ---------------------------------------------------------------------------
-- As root
-- ---------------------------------------------------------------------------

-- | The flag that makes the suite the root child that builds as build
-- users, given the sandbox helper, the static busybox, a directory to make
-- and remove that no ancestor of every user may write and every user may
-- search, and the group of build users.
buildUsersRootFlag :: String
buildUsersRootFlag = "--build-users-root"

-- | Run the checks that build as build users, printing each, and exit with
-- a failure when one fails.
buildUsersRootChild :: [String] -> IO ()

#if defined(mingw32_HOST_OS)

buildUsersRootChild _ = hPutStrLn stderr "build users need Linux or macOS" *> exitFailure

#else

buildUsersRootChild arguments = case arguments of
  [helper, busybox, root, group] -> do
    results <- rootChecks helper busybox root (BS8.pack group) `finally` removePathForcibly root
    let failed = length (filter not results)
    putStrLn (show (length results) <> " build-user checks, " <> show failed <> " failed")
    when (failed > 0) exitFailure
  _ -> hPutStrLn stderr ("usage: " <> buildUsersRootFlag <> " HELPER BUSYBOX ROOT GROUP") *> exitFailure

-- | The checks, in a store under the directory given.
rootChecks :: FilePath -> FilePath -> FilePath -> BS.ByteString -> IO [Bool]
rootChecks helper busybox root group = do
  putStrLn "builder/build-users-as-root"
  removePathForcibly root
  createDirectoryIfMissing True root
  setFileMode root 0o755
  members <- memberUids group
  groupId <- User.groupID <$> User.getGroupEntryForName group
  busyboxBytes <- Spawn.filePathBytes busybox
  helperThere <- doesFileExist helper
  nobody <- User.getUserEntryForName "nobody"
  let storeDir = StoreDir (root </> "store")
      pool = root </> "state" </> "userpool"
      unsandboxed store = (Builder.defaultBuildConfig (stDir store)) {Builder.bcBuildUsers = buildUsersFor RunsAsRoot pool group}
      sandboxed store = (unsandboxed store) {Builder.bcSandbox = linuxSandboxConfig helper busyboxBytes}
      sandboxAvailable = System.Info.os == "linux" && helperThere
      outPath letter = StorePath (T.replicate 32 (T.singleton letter))
      onDisk = storePathToFilePath storeDir
      build config store sp script = Builder.buildDerivation config store (mkTestBuildDrv "/bin/sh" sp script) testDrvPath
      rootOwnedReadOnly path = do
        status <- getSymbolicLinkStatus path
        pure (assertEqual "owner" 0 (fileOwner status) `andThen` assertEqual "write bits" 0 (fileMode status .&. 0o222))
  pasta <- lookupEnv sandboxPastaVar
  tun <- doesPathExist "/dev/net/tun"
  storeChecks <- bracket (openStore testLogger storeDir) closeStore $ \store ->
    sequence
      [ runTestM "an unsandboxed build runs as a member of the build users' group, with the group alone, leading a session of its own, and its output is root's and read-only" $ do
          let sp = outPath 'a' "unsandboxed-uid"
          built <- build (unsandboxed store) store sp "{ id -u; id -G; echo $$ $(cut -d ' ' -f 6 /proc/$$/stat); } > $out"
          succeeded built $ do
            written <- BS8.lines <$> BS.readFile (onDisk sp)
            owner <- rootOwnedReadOnly (onDisk sp)
            pure $ case map BS8.words written of
              [[uid], groups, [pid, session]] ->
                assertEqual "a build user's uid" True (maybe False (`elem` members) (readMaybe (BS8.unpack uid)))
                  `andThen` assertEqual "groups" [BS8.pack (show groupId)] (nub groups)
                  `andThen` assertEqual "its own session" pid session
                  `andThen` owner
              _ -> Fail ("the build wrote " <> T.pack (show written)),
        -- Root puts the filter on before the build user's ids are taken, so
        -- it needs no promise that the builder gains no privileges.
        if System.Info.os == "linux"
          then runTestM "an unsandboxed build as a build user gains no privileges and has its system calls filtered, and keeps the filter with allow-new-privileges on" $ do
            let held config sp = do
                  built <- build config store sp "grep -E '^(NoNewPrivs|Seccomp):' /proc/self/status > $out"
                  case built of
                    Builder.BuildSuccess _ -> Right <$> BS.readFile (onDisk sp)
                    Builder.BuildFailure message _ -> pure (Left (bytesText message))
            byDefault <- held (unsandboxed store) (outPath 'm' "protected")
            allowed <- held (unsandboxed store) {Builder.bcNewPrivileges = NewPrivilegesAllowed} (outPath 'n' "privileged")
            pure $
              assertEqual "by default" (Right "NoNewPrivs:\t1\nSeccomp:\t2\n") byDefault
                `andThen` assertEqual "allow-new-privileges" (Right "NoNewPrivs:\t0\nSeccomp:\t2\n") allowed
          else runTest "an unsandboxed build's protections as a build user (skipped: Linux's alone)" Pass,
        if sandboxAvailable
          then runTestM "a sandboxed build runs as the sandbox's user, which maps to a member of the build users' group, and its output is root's and read-only" $ do
            let sp = outPath 'b' "sandboxed-uid"
            built <- build (sandboxed store) store sp "/bin/busybox cat /proc/self/uid_map > $out"
            succeeded built $ do
              mapping <- BS8.words <$> BS.readFile (onDisk sp)
              owner <- rootOwnedReadOnly (onDisk sp)
              pure $ case mapping of
                [inside, outside, count] ->
                  assertEqual "inside" "1000" inside
                    `andThen` assertEqual "a build user's uid" True (maybe False (`elem` members) (readMaybe (BS8.unpack outside)))
                    `andThen` assertEqual "count" "1" count
                    `andThen` owner
                _ -> Fail ("the map was " <> T.pack (show mapping))
          else runTest "a sandboxed build as a build user (skipped: no sandbox helper on Linux here)" Pass,
        if sandboxAvailable
          then runTestM "a sandboxed build as root with no build users is refused" $ do
            built <- build ((sandboxed store) {Builder.bcBuildUsers = NoBuildUsers}) store (outPath 'c' "refused") "echo ran > $out"
            pure $ case built of
              Builder.BuildFailure message _ -> assertEqual "refusal" True ("needs build users" `T.isInfixOf` bytesText message)
              Builder.BuildSuccess _ -> Fail "a sandboxed build ran as root"
          else runTest "a sandboxed build as root with no build users (skipped: no sandbox helper on Linux here)" Pass,
        -- A builtin runs in this process as the invoking user, so the
        -- refusal of a sandboxed builder that would run as root does not
        -- reach it: it ends in its own words, in the build log.
        if sandboxAvailable
          then runTestM "a builtin as root with no build users is not refused, and ends in its own words" $ do
            logged <- newIORef []
            let recording = store {stLogger = plainLogger (\_ _ -> pure ()) (\line -> modifyIORef' logged (line :))}
            let sp = outPath 'e' "builtin"
            built <- Builder.buildDerivation ((sandboxed store) {Builder.bcBuildUsers = NoBuildUsers}) recording (nonesuchBuiltinDrv sp) testDrvPath
            written <- reverse <$> readIORef logged
            pure (assertEqual "build and log" (failedText (exitedMessage testDrvPath 1 [sp]) 1, nonesuchBuiltinLog) (built, written))
          else runTest "a builtin as root with no build users (skipped: no sandbox helper on Linux here)" Pass,
        runTestM "an output holding a node another user owns fails the build, naming the node, which is left as it was" $ do
          let foreignDir = root </> "foreign"
              foreignFile = foreignDir </> "file"
              sp = outPath 'd' "foreign"
          createDirectoryIfMissing True foreignDir
          setFileMode foreignDir 0o755
          BS.writeFile foreignFile "another user's\n"
          setOwnerAndGroup foreignFile (User.userID nobody) (User.userGroupID nobody)
          -- So a build user may link it, as Linux's protected_hardlinks
          -- lets a user link a file it may read and write.
          setFileMode foreignFile 0o666
          built <- build (unsandboxed store) store sp ("mkdir $out && ln " <> T.pack foreignFile <> " $out/linked")
          after <- getSymbolicLinkStatus foreignFile
          pure $ case built of
            Builder.BuildFailure message _ ->
              assertEqual "named" True (("invalid ownership on file '" <> T.pack (onDisk sp </> "linked") <> "'") `T.isInfixOf` bytesText message)
                `andThen` assertEqual "still another's" (User.userID nobody) (fileOwner after)
                `andThen` assertEqual "its mode" 0o666 (fileMode after .&. 0o777)
            Builder.BuildSuccess _ -> Fail "an output holding another user's file was registered",
        runTestM "a build below a directory every user may write is refused in upstream's words" $ do
          let open = root </> "open"
          createDirectoryIfMissing True open
          setFileMode open 0o777
          built <- bracket (openStore testLogger (StoreDir (open </> "store"))) closeStore $ \openedStore ->
            build (unsandboxed openedStore) openedStore (outPath 'h' "under-open") "echo ran > $out"
          pure $ case built of
            Builder.BuildFailure message _ -> assertEqual "refusal" True (worldWritableMessage open `T.isInfixOf` bytesText message)
            Builder.BuildSuccess _ -> Fail "a build below a directory every user may write ran",
        runTestM "a process a build leaves behind is killed once the build ends" $ do
          let sp = outPath 'f' "leftover"
          built <- build (unsandboxed store) store sp "sleep 600 </dev/null >/dev/null 2>&1 & echo $! > $out"
          succeeded built $ do
            pid <- readMaybe . BS8.unpack . BS8.strip <$> BS.readFile (onDisk sp)
            case pid of
              Nothing -> pure (Fail "the build wrote no process id")
              Just number -> assertEqual "ended" 0 <$> c_nova_test_await_exit number leftoverWaitMillis,
        runTestM "a build waits while every build user is taken, says so once, and runs once one is free" $ do
          createDirectoryIfMissing True pool
          held <- catMaybes <$> traverse (\uid -> tryLockFile (pool </> show uid) Exclusive) members
          waiting <- newEmptyMVar
          logged <- newIORef []
          let drvText = storePathToText defaultStoreDir testDrvPath
              logger =
                textLogger
                  ( \_ message -> do
                      modifyIORef' logged (message :)
                      when (message == waitingForBuildUserMessage drvText) (void (tryPutMVar waiting ()))
                  )
                  (const (pure ()))
              sp = outPath 'g' "waited"
          -- A build that ends before it waits ends the check, rather than
          -- leaving it waiting for a line that never comes.
          built <-
            withAsync
              (build (unsandboxed store) store {stLogger = logger} sp "echo ran > $out")
              ( \running -> do
                  first <- race (takeMVar waiting) (wait running)
                  either (\() -> traverse_ unlockFile (take 1 held) *> wait running) pure first
              )
              `finally` traverse_ unlockFile (drop 1 held)
          messages <- readIORef logged
          pure $
            assertEqual "every member held" (length members) (length held)
              `andThen` succeededWith built
              `andThen` assertEqual "said once" 1 (length (filter (== waitingForBuildUserMessage drvText) messages))
      ]
  -- pasta runs as the build user too, keeping the capability it joins the
  -- build's user namespace with, which root owns, so it is checked on its
  -- own as a build user.  A program that fails in pasta's place needs no
  -- pasta.
  let configWith program dir = (Builder.defaultBuildConfig dir) {Builder.bcBuildUsers = buildUsersFor RunsAsRoot pool group, Builder.bcSandbox = (withHostPython (linuxSandboxConfig helper busyboxBytes)) {Sandbox.scPastaPath = Just program}}
  failingResults <-
    if sandboxAvailable && tun && not (null members)
      then pastaFailureChecks (root </> "pasta-failing") configWith
      else [] <$ putStrLn "  SKIP  a fixed-output build whose pasta fails, as a build user: needs the sandbox helper, a TUN device and a build user on Linux"
  pastaResults <- case (pasta, members) of
    (Just named, member : _)
      | sandboxAvailable && tun -> do
          let asBuildUser process = process {Proc.child_user = Just (fromIntegral member), Proc.child_group = Just groupId}
          probed <- pastaRunsHere asBuildUser named
          putStrLn ("pasta on its own, as a build user: " <> T.unpack (either id id probed)) *> hFlush stdout
          case probed of
            Left reason -> (: []) <$> runTest (T.pack named <> " runs on its own as a build user") (Fail reason)
            Right _ -> do
              pastaBytes <- Spawn.filePathBytes named
              pastaChecks (root </> "pasta") (configWith pastaBytes)
    _ -> [] <$ putStrLn "  SKIP  a fixed-output build that pasta connects, as a build user: needs pasta, the sandbox helper, a TUN device and a build user on Linux"
  pure (storeChecks ++ failingResults ++ pastaResults)
  where
    succeeded built check = case built of
      Builder.BuildSuccess _ -> check
      Builder.BuildFailure message code -> pure (Fail ("the build failed (" <> T.pack (show code) <> "): " <> bytesText message))
    succeededWith built = case built of
      Builder.BuildSuccess _ -> Pass
      Builder.BuildFailure message code -> Fail ("the build failed (" <> T.pack (show code) <> "): " <> bytesText message)

-- | The uids of a group's members.
memberUids :: BS.ByteString -> IO [Word32]
memberUids group = do
  entry <- User.getGroupEntryForName group
  users <- traverse User.getUserEntryForName (User.groupMembers entry)
  unless (length users >= 2) (hPutStrLn stderr "the group of build users needs two members for these checks")
  pure (map (fromIntegral . User.userID) users)

-- | How long a process a build left behind is given to end once the build
-- has, which a kill ends at once and a sleep of ten minutes does not.
leftoverWaitMillis :: CInt
leftoverWaitMillis = 10000

foreign import ccall safe "nova_test_await_exit"
  c_nova_test_await_exit :: CInt -> CInt -> IO CInt

#endif
