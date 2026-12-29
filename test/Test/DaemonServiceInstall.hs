-- | Tests of what installing the daemon's service computes
-- ("Nix.Daemon.ServiceInstall"): the command line the service is
-- registered with and its reading back, the account swap that hands a
-- store to the service and back and the directories an install makes of a
-- store that is missing ("Nix.Store.Access"), the arguments of
-- @daemon install@ and @daemon uninstall@, and the refusal on a system with
-- no Windows services.  What those do to a machine, the registration, the
-- store's access lists, the directories made and the removal, is checked by
-- CI's step that installs the service.
module Test.DaemonServiceInstall
  ( testDaemonServiceInstall,
  )
where

import Control.Exception (bracket_)
import Control.Monad.State.Strict (modify', runState)
import Data.Bits ((.&.))
import Data.Char (toUpper)
import Data.Either (fromLeft, isLeft, isRight)
import Data.Functor.Identity (Identity (..), runIdentity)
import Data.List (intercalate, isInfixOf, isPrefixOf, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Word (Word32, Word64, Word8)
import Nix.Builder.BuildUser (ProcessPrivilege (..))
import Nix.Builder.Devices (Device (..))
import Nix.Builder.Settings (helperBeside, helperCandidates)
import Nix.Cli.Args (CliOpts (..), Command (..), parseArgs)
import Nix.Daemon.BuildAccounts (AccountPool (..), Action (..), Described (..), GroupsEnd (..), Plan (..), Step (..), StoreHandBack (..), Uninstall (..), allServicePrivileges, defaultPoolSizes, groupKeptReason)
import Nix.Daemon.Listen (TrustOverride (..))
import Nix.Daemon.ServiceInstall (carryOutInstall, carryOutUninstall, checkServiceHelper, commandLineRefusal, describeInstall, describeUninstall, devicesAccessList, devicesAccount, devicesCommandLine, installService, installSpellingRefusal, installedStore, planInstall, planUninstall, quoteArgument, sameDirectory, serviceAccount, serviceCommandLine, splitCommandLine, uninstallService)
import Nix.Daemon.ServiceInstall.Internal (EventSource (..), InstallPlan (..), ServiceState (..), UninstallPlan (..))
import Nix.Host (Host (..))
import Nix.Profile.Generation (Changes (..))
import Nix.Store.Access (AclEntry (..), CheckedFor (..), ConfigFound (..), ConfigNode (..), ConfigPlace (..), ConfigWayNode (..), DirAccess (..), DirSecurity (..), Distrust (..), DroppedGroup (..), EndedBuilds (..), FolderOrigin (..), Handover (hoEnded), HandoverDirection (..), HandoverLayout (..), HandoverPlan, NodeLink (..), NodePlace (..), NodeShown (..), RootListing (..), RootPlace (..), Sid, Standing (..), StoreAccounts (..), StoreMaking (..), TrustedAccounts (..), Unopened (..), ValidNode (..), WayProblem (..), administratorAccounts, administratorsKeeping, administratorsSid, alsoFrom, ancestorDistrust, binaryDistrust, checkHandover, checkServiceBinary, configFileDistrust, configFolderDistrust, configNodeRefusals, configWay, distrustMessage, driveRootDistrust, driveRootRefusal, entryInherited, entryMayName, handoverEntries, handoverFor, handoverLayout, handoverResult, handoverSddl, handoverUserRefusal, inBuildsDirectory, inStorePath, installedStoreDirectory, linkedInside, localSystemSid, madeDirectories, madeDirectorySddl, mountedVolumeRoot, namesVolumeRoot, noTrustedAccounts, nodeProblem, novaNixServiceSid, plainFinalPath, reparseAsLink, rootForeignEntry, rootHandoverResult, rootHandoverSddl, rootListingGap, rootTrustNames, securityDistrust, sidFromText, sidText, spelledAs, startingTrust, storeCapability, storeDirectoryDistrust, storeDirectoryRefusal, storeDirectorySecurity, storeMaking, storeOwnerDistrust, storeSpellingRefusal, symlinkRefusal, systemConfigFolderSecurity, trustFound, trustedInstallerSid, unlistableDirectory, unlistableRefusal, unopenedRefusal, validPathSddl, volumeOwnEntry, walkableConfigPath, wayMessage, wayPath)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removePathForcibly)
import System.FilePath (takeDirectory, (</>))
import qualified System.FilePath.Windows as Windows
import qualified System.Info as Info
import Test.Harness (TestResult (..), andThen, assertEqual, runTest, runTestM)
import qualified Test.QuickCheck as QC

-- | A QuickCheck property as a test result.
property :: (QC.Testable prop) => prop -> IO TestResult
property prop = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | The tests, over no machine state.
testDaemonServiceInstall :: IO [Bool]
testDaemonServiceInstall = do
  putStrLn "daemon/service-install"
  sequence (pureTests <> helperTests <> refusalTests)

-- | The tests that read nothing of the machine.
pureTests :: [IO Bool]
pureTests =
  [ runTest "the account is the virtual account of the service" $
      assertEqual "account" "NT SERVICE\\nova-nix" serviceAccount,
    runTest "an argument is quoted only when a command line would split it, and as the C runtime reads it back" $
      assertEqual "plain" "daemon" (quoteArgument "daemon")
        `andThen` assertEqual "a path" "C:\\nix\\store" (quoteArgument "C:\\nix\\store")
        `andThen` assertEqual "empty" "\"\"" (quoteArgument "")
        `andThen` assertEqual "a space" "\"D:\\a b\\store\"" (quoteArgument "D:\\a b\\store")
        `andThen` assertEqual "a tab" "\"a\tb\"" (quoteArgument "a\tb")
        `andThen` assertEqual "a trailing backslash is doubled before the closing quote" "\"D:\\a b\\\\\"" (quoteArgument "D:\\a b\\")
        `andThen` assertEqual "a quote is escaped" "\"say \\\"hi\\\"\"" (quoteArgument "say \"hi\"")
        `andThen` assertEqual "backslashes before a quote are doubled, and the quote escaped" "\"a\\\\\\\"b\"" (quoteArgument "a\\\"b"),
    runTest "a command line is split as the C runtime splits it" $
      assertEqual "quoted program" ["C:\\Program Files\\nova-nix.exe", "daemon", "--store", "D:\\a b\\store"] (splitCommandLine "\"C:\\Program Files\\nova-nix.exe\" daemon --store \"D:\\a b\\store\"")
        `andThen` assertEqual "blanks between arguments" ["prog", "a", "b"] (splitCommandLine "  prog \t a   b ")
        `andThen` assertEqual "no escapes in the program's name" ["C:\\dir\\", "x"] (splitCommandLine "\"C:\\dir\\\" x")
        `andThen` assertEqual "backslashes not before a quote are themselves" ["prog", "a\\\\b", "de fg", "h"] (splitCommandLine "prog a\\\\b d\"e f\"g h")
        `andThen` assertEqual "an odd run of backslashes escapes the quote" ["prog", "a\\\"b", "c", "d"] (splitCommandLine "prog a\\\\\\\"b c d")
        `andThen` assertEqual "an even run before a quote is half as many, and the quote opens quotes" ["prog", "a\\\\b c", "d", "e"] (splitCommandLine "prog a\\\\\\\\\"b c\" d e")
        `andThen` assertEqual "two quotes in quotes are one quote and the quotes go on" ["prog", "ab\" c d"] (splitCommandLine "prog a\"b\"\" c d")
        `andThen` assertEqual "an empty argument" ["prog", "", "x"] (splitCommandLine "prog \"\" x")
        `andThen` assertEqual "nothing" [] (splitCommandLine "   "),
    runTestM "what quoteArgument writes, splitCommandLine reads back" $
      property $
        QC.forAll (QC.listOf (stringOf commandCharacters)) $ \arguments ->
          splitCommandLine ("prog " <> unwords (map quoteArgument arguments)) QC.=== "prog" : arguments,
    runTest "the service's command line names the executable quoted, the daemon and the store" $
      assertEqual "plain" "\"C:\\nix\\bin\\nova-nix.exe\" daemon --store C:\\nix\\store" (serviceCommandLine "C:\\nix\\bin\\nova-nix.exe" "C:\\nix\\store")
        `andThen` assertEqual "spaces" "\"C:\\Program Files\\nova-nix\\nova-nix.exe\" daemon --store \"D:\\my store\"" (serviceCommandLine "C:\\Program Files\\nova-nix\\nova-nix.exe" "D:\\my store"),
    runTest "the devices service runs the same executable, quoted as the service's is, with the command and no other argument, as LocalSystem, and its access list names the nova-nix service's SID last" $
      assertEqual "the command line" "\"C:\\Program Files\\nova-nix\\nova-nix.exe\" daemon grant-devices" (devicesCommandLine "C:\\Program Files\\nova-nix\\nova-nix.exe")
        `andThen` assertEqual "the account" "LocalSystem" devicesAccount
        `andThen` assertEqual "the access list" "D:(A;;CCLCSWRPWPDTLOCRRC;;;SY)(A;;CCDCLCSWRPWPDTLOCRSDRCWDWO;;;BA)(A;;CCLCSWLOCRRC;;;AU)(A;;LCRP;;;S-1-5-80-3559003300-525236055-3252912499-3879747958-1619201019)" (devicesAccessList novaNixServiceSid),
    runTest "the store a command line serves is the one after --store of a command line that runs the daemon" $
      assertEqual "installed" (Just "C:\\nix\\store") (installedStore "\"C:\\nix\\bin\\nova-nix.exe\" daemon --store C:\\nix\\store")
        `andThen` assertEqual "quoted" (Just "D:\\my store") (installedStore "\"C:\\a b\\nova-nix.exe\" daemon --store \"D:\\my store\"")
        `andThen` assertEqual "other daemon flags after it" (Just "S") (installedStore "x.exe daemon --store S --socket-path P")
        `andThen` assertEqual "no store" Nothing (installedStore "x.exe daemon")
        `andThen` assertEqual "a flag with no value" Nothing (installedStore "x.exe daemon --store")
        `andThen` assertEqual "another command" Nothing (installedStore "x.exe eval --store S")
        `andThen` assertEqual "no arguments" Nothing (installedStore "x.exe")
        `andThen` assertEqual "nothing" Nothing (installedStore ""),
    runTestM "the store a service is installed with is the store it reads back" $
      property $
        QC.forAll (stringOf pathCharacters `QC.suchThat` (not . null)) $ \store ->
          QC.forAll (stringOf pathCharacters) $ \executable ->
            installedStore (serviceCommandLine executable store) QC.=== Just store,
    runTest "two spellings are one directory when Windows compares them as one" $
      assertEqual "case and separators" True (sameDirectory "C:\\Nix\\Store" "c:/nix/store")
        `andThen` assertEqual "a trailing separator" True (sameDirectory "C:\\nix\\store\\" "C:\\nix\\store")
        `andThen` assertEqual "another directory" False (sameDirectory "C:\\nix\\store" "C:\\nix\\store2")
        `andThen` assertEqual "another drive" False (sameDirectory "C:\\nix\\store" "D:\\nix\\store"),
    runTestM "a directory is the same as itself in other case and with other separators" $
      property $
        QC.forAll (QC.listOf1 (QC.listOf1 (QC.elements ['a' .. 'z']))) $ \names ->
          let path = "C:\\" <> intercalate "\\" names
           in QC.conjoin
                [ sameDirectory path path QC.=== True,
                  sameDirectory path (map toUpper path) QC.=== True,
                  sameDirectory path (map slash path) QC.=== True
                ],
    runTest "daemon install and daemon uninstall are commands of their own, and daemon still takes its flags" $
      assertEqual "install" (Right (CmdDaemonInstall Nothing Nothing Nothing MakeChanges)) (command ["daemon", "install"])
        `andThen` assertEqual "uninstall" (Right (CmdDaemonUninstall Nothing MakeChanges)) (command ["daemon", "uninstall"])
        `andThen` assertEqual "install takes --store" (Right (Just "D:\\nix\\store")) (optStore <$> parseArgs ["daemon", "install", "--store", "D:\\nix\\store"])
        `andThen` assertEqual "install takes --store before the command" (Right (Just "S")) (optStore <$> parseArgs ["--store", "S", "daemon", "install"])
        `andThen` assertEqual "install needs a value for --store" (Left "--store requires a value") (command ["daemon", "install", "--store"])
        `andThen` assertEqual "install takes the number of build accounts as it is written" (Right (CmdDaemonInstall (Just "8") Nothing Nothing MakeChanges)) (command ["daemon", "install", "--build-accounts", "8"])
        `andThen` assertEqual "install takes a number that is out of range, which the command refuses" (Right (CmdDaemonInstall (Just "0") Nothing Nothing MakeChanges)) (command ["daemon", "install", "--build-accounts", "0"])
        `andThen` assertEqual "install takes the number, then the store" (Right (CmdDaemonInstall (Just "2") Nothing Nothing MakeChanges, Just "S")) (commandAndStore ["daemon", "install", "--build-accounts", "2", "--store", "S"])
        `andThen` assertEqual "install takes the store, then the number" (Right (CmdDaemonInstall (Just "2") Nothing Nothing MakeChanges, Just "S")) (commandAndStore ["daemon", "install", "--store", "S", "--build-accounts", "2"])
        `andThen` assertEqual "install takes the number of fixed-output build accounts as it is written, in either order with the other" (Right (CmdDaemonInstall (Just "4") (Just "3") Nothing MakeChanges), Right (CmdDaemonInstall (Just "4") (Just "3") Nothing MakeChanges)) (command ["daemon", "install", "--fixed-output-accounts", "3", "--build-accounts", "4"], command ["daemon", "install", "--build-accounts", "4", "--fixed-output-accounts", "3"])
        `andThen` assertEqual "install takes the fixed-output number alone, and one out of range, which the command refuses" (Right (CmdDaemonInstall Nothing (Just "0") Nothing MakeChanges)) (command ["daemon", "install", "--fixed-output-accounts", "0"])
        `andThen` assertEqual "install needs a value for --fixed-output-accounts" (Left "--fixed-output-accounts requires a value") (command ["daemon", "install", "--fixed-output-accounts"])
        `andThen` assertEqual "install needs a value for --build-accounts" (Left "--build-accounts requires a value") (command ["daemon", "install", "--build-accounts"])
        `andThen` assertEqual "install takes no daemon flag" (Left "unknown daemon install argument: --force-trusted") (command ["daemon", "install", "--force-trusted"])
        `andThen` assertEqual "uninstall takes --store, for a store whose service is gone" (Right (Just "S")) (optStore <$> parseArgs ["daemon", "uninstall", "--store", "S"])
        `andThen` assertEqual "uninstall needs a value for --store" (Left "--store requires a value") (command ["daemon", "uninstall", "--store"])
        `andThen` assertEqual "uninstall takes no daemon flag" (Left "unknown daemon uninstall argument: --socket-path") (command ["daemon", "uninstall", "--socket-path", "P"])
        `andThen` assertEqual "uninstall takes no operand" (Left "unknown daemon uninstall argument: x") (command ["daemon", "uninstall", "x"])
        `andThen` assertEqual "uninstall removes whatever accounts there are, so it takes no number of them" (Left "unknown daemon uninstall argument: --build-accounts") (command ["daemon", "uninstall", "--build-accounts", "2"])
        `andThen` assertEqual "help after install" (Right CmdHelp) (command ["daemon", "install", "--help"])
        `andThen` assertEqual "help after uninstall" (Right CmdHelp) (command ["daemon", "uninstall", "--help"])
        `andThen` assertEqual "the daemon itself" (Right (CmdDaemon ForceUntrusted (Just "P"))) (command ["daemon", "--socket-path", "P", "--force-untrusted"])
        `andThen` assertEqual "an unknown daemon argument" (Left "unknown daemon argument: installed") (command ["daemon", "installed"]),
    runTest "daemon install and daemon uninstall take --dry-run among their other flags, and daemon itself does not" $
      assertEqual "install" (Right (CmdDaemonInstall Nothing Nothing Nothing DryRun)) (command ["daemon", "install", "--dry-run"])
        `andThen` assertEqual "install, among the others" (Right (CmdDaemonInstall (Just "4") (Just "2") Nothing DryRun, Just "S")) (commandAndStore ["daemon", "install", "--build-accounts", "4", "--dry-run", "--fixed-output-accounts", "2", "--store", "S"])
        `andThen` assertEqual "install, given twice" (Right (CmdDaemonInstall Nothing Nothing Nothing DryRun)) (command ["daemon", "install", "--dry-run", "--dry-run"])
        `andThen` assertEqual "uninstall" (Right (CmdDaemonUninstall Nothing DryRun)) (command ["daemon", "uninstall", "--dry-run"])
        `andThen` assertEqual "uninstall, with the store" (Right (CmdDaemonUninstall Nothing DryRun, Just "S")) (commandAndStore ["daemon", "uninstall", "--dry-run", "--store", "S"])
        `andThen` assertEqual "help after it" (Right CmdHelp) (command ["daemon", "install", "--dry-run", "--help"])
        `andThen` assertEqual "the daemon itself" (Left "unknown daemon argument: --dry-run") (command ["daemon", "--dry-run"]),
    runTestM "an install's dry run says each change in the order the install makes it: the system configuration, the stop of the service, the build accounts, and the registration" $
      withNoHandover $ \none ->
        let stopped = ["stopping the service nova-nix"]
            registering devicesVerb verb = [devicesVerb <> " the service nova-nix-devices to run \"C:\\Program Files\\nova-nix\\nova-nix.exe\" daemon grant-devices as LocalSystem", "registering the Event Log source nova-nix", verb <> " the service nova-nix to run \"C:\\Program Files\\nova-nix\\nova-nix.exe\" daemon --store C:\\nix\\store as NT SERVICE\\nova-nix"]
            accounts = ["making the group nixbld", "granting the service's account the privileges SeAssignPrimaryTokenPrivilege, SeIncreaseQuotaPrivilege, SeCreateSymbolicLinkPrivilege"]
            installPlanFor registered state steps = InstallPlan "C:\\Program Files\\nova-nix\\nova-nix.exe" "C:\\nix\\store" registered state none [] steps registered
            somePlan = Plan Map.empty [MakeConfigFolder "C:\\ProgramData\\nix"] [MakeGroup OrdinaryPool, GrantServicePrivileges allServicePrivileges]
            configuring = ["making the system configuration folder C:\\ProgramData\\nix"]
            handoverLines = filter (\line -> any (`T.isPrefixOf` line) ["handing ", "making the directory ", "removing the file "])
         in assertEqual "a first install of a store that is whole" (configuring <> accounts <> registering "registering" "registering") (describeInstall (installPlanFor Nothing ServiceNotRunning somePlan))
              `andThen` assertEqual "an install over a service that is running stops it, after the configuration, and updates it and the devices service" (configuring <> stopped <> accounts <> registering "updating" "updating") (describeInstall (installPlanFor (Just "old command line") ServiceRunning somePlan))
              `andThen` assertEqual "an install over a service that is stopped updates it and stops nothing" (configuring <> accounts <> registering "updating" "updating") (describeInstall (installPlanFor (Just "old command line") ServiceNotRunning somePlan))
              `andThen` assertEqual "an install over a devices service alone registers the service and updates the devices service, which comes first" (registering "updating" "registering") (describeInstall ((installPlanFor Nothing ServiceNotRunning (Plan Map.empty [] [])) {ipDevices = Just "old command line"}))
              `andThen` assertEqual "no configuration to make, and no account to make" (registering "registering" "registering") (describeInstall (installPlanFor Nothing ServiceNotRunning (Plan Map.empty [] [])))
              `andThen` assertEqual "a handover that rewrites no node, makes no directory and gives nothing back is no change" [] (handoverLines (describeInstall (installPlanFor Nothing ServiceNotRunning somePlan)))
              `andThen` assertEqual "the right to list a directory on the way to the store is given after the store is handed over and before the build accounts are made" (configuring <> ["giving the containers builds run in the right to list C:\\", "giving the containers builds run in the right to list C:\\nix"] <> accounts <> registering "registering" "registering") (describeInstall ((installPlanFor Nothing ServiceNotRunning somePlan) {ipListing = ["C:\\", "C:\\nix"]})),
    runTestM "an uninstall's dry run says each change in the order the uninstall makes it, around the build accounts' removal: the stop of the service, the removal, and the deletion of the service and its source, and says what it leaves as notes" $
      withNoHandover $ \none ->
        let target = "C:\\nix\\store"
            removing = ["taking every right from the service's account", "taking every right from the group nixbld", "removing the group nixbld"]
            named = Uninstall [RevokeServiceRights] [RevokeAllRights OrdinaryPool administratorsSid] (GroupsDeleted (StoreHandBack target [] [] [(OrdinaryPool, administratorsSid)] [] none))
            kept = Uninstall [] [RevokeAllRights OrdinaryPool administratorsSid] (GroupsKept [(OrdinaryPool, administratorsSid)])
            bare = Uninstall [] [] (GroupsKept [])
            service = Just "the service's command line"
            described = describedWith Nothing []
            listingNote = ["no store is named, so the right the install gave the containers builds run in to list the drive's root and the directories above the store's root is left in place if there is one; nova-nix daemon uninstall --store DIR takes it off"]
            describedWith devices entries registered state store source removal = let said = describeUninstall (UninstallPlan registered state store source removal [] devices entries) in (describedChanges said, describedNotes said)
         in assertEqual "a service that is running and its store: the hand back of a store with no node to rewrite is no change" (["stopping the service nova-nix"] <> removing <> ["deleting the service nova-nix", "removing the Event Log source nova-nix"], []) (described service ServiceRunning (Just target) SourceRegistered named)
              `andThen` assertEqual "a service that is stopped is deleted and not stopped" (removing <> ["deleting the service nova-nix", "removing the Event Log source nova-nix"], []) (described service ServiceNotRunning (Just target) SourceRegistered named)
              `andThen` assertEqual "the devices service is deleted after the service, and the entry for the capability is taken off the list of each device that holds one, before the source is removed" (["stopping the service nova-nix"] <> removing <> ["deleting the service nova-nix", "deleting the service nova-nix-devices", "taking the entry for nova-nix's store capability off the access list of \\Device\\Null", "taking the entry for nova-nix's store capability off the access list of \\Device\\MountPointManager", "removing the Event Log source nova-nix"], []) (describedWith (Just "the devices command line") [NullDevice, MountPointManager] service ServiceRunning (Just target) SourceRegistered named)
              `andThen` assertEqual "a list that holds no entry is not named, and a devices service that is gone is not deleted" (removing <> ["taking the entry for nova-nix's store capability off the access list of \\Device\\MountPointManager"], []) (describedWith Nothing [MountPointManager] Nothing ServiceNotRunning (Just target) SourceAbsent named)
              `andThen` assertEqual "the right to list a directory above the store's root is taken off while the service that names the store is still there, before it is deleted" (removing <> ["taking the right to list C:\\ off the containers builds run in", "deleting the service nova-nix", "removing the Event Log source nova-nix"], []) (let said = describeUninstall (UninstallPlan service ServiceNotRunning (Just target) SourceRegistered named ["C:\\"] Nothing []) in (describedChanges said, describedNotes said))
              `andThen` assertEqual "a store whose service is gone" (removing <> ["removing the Event Log source nova-nix"], []) (described Nothing ServiceNotRunning (Just target) SourceRegistered named)
              `andThen` assertEqual "a source that is not registered is not removed" (removing, []) (described Nothing ServiceNotRunning (Just target) SourceAbsent named)
              `andThen` assertEqual "no store named: the group it keeps is a note, and no change" ["taking every right from the group nixbld", "removing the Event Log source nova-nix"] (fst (described Nothing ServiceNotRunning Nothing SourceRegistered kept))
              `andThen` assertEqual "and the group is kept for the reason the run gives, then the password file it leaves is said" True (let notes = snd (described Nothing ServiceNotRunning Nothing SourceRegistered kept) in take 1 notes == ["keeping the group nixbld: " <> groupKeptReason] && any (T.isInfixOf "is left in place if there is one") (drop 1 notes))
              `andThen` assertEqual "and the right to list the directories on the way to the store, which it does not know, is left too, and said" True (any (T.isInfixOf "the right the install gave the containers builds run in to list the drive's root") (snd (described Nothing ServiceNotRunning Nothing SourceRegistered kept)))
              `andThen` assertEqual "no account to remove, no file to leave, and the right to list, which the run cannot take off for want of a store, said, as it is after an uninstall that stopped once the service was deleted" (["removing the Event Log source nova-nix"], listingNote) (described Nothing ServiceNotRunning Nothing SourceRegistered bare)
              `andThen` assertEqual "nothing installed, nothing to remove: no change, and the right to list said" ([], listingNote) (described Nothing ServiceNotRunning Nothing SourceAbsent bare)
              `andThen` assertEqual "a run that names the store has nothing of the right to list to say" ([], []) (described Nothing ServiceNotRunning (Just target) SourceAbsent bare),
    runTest "a command line with a percent sign in a path is refused, as Windows expands those in a service's command line" $
      assertEqual "plain" Nothing (commandLineRefusal "C:\\Program Files\\nova-nix\\nova-nix.exe" "C:\\nix\\store")
        `andThen` assertEqual "in the executable" True (isJust (commandLineRefusal "C:\\100%\\nova-nix.exe" "C:\\nix\\store"))
        `andThen` assertEqual "in the store" True (isJust (commandLineRefusal "C:\\nova-nix.exe" "D:\\%TEMP%\\store")),
    runTest "a handover is refused to the accounts every store already trusts" $
      withAccounts $ \user _ _ ->
        assertEqual "a user" Nothing (handoverUserRefusal user)
          `andThen` assertEqual "SYSTEM" True (isJust (handoverUserRefusal localSystemSid))
          `andThen` assertEqual "Administrators" True (isJust (handoverUserRefusal administratorsSid))
          `andThen` assertEqual "the service" True (isJust (handoverUserRefusal novaNixServiceSid)),
    runTest "a handover's layout is the store's parent, with what is above it closed, and the store itself at a drive's root" $
      assertEqual "the default store" (Just (HandoverLayout [] "C:\\nix" "C:\\nix\\store")) (handoverLayout "C:\\nix\\store")
        `andThen` assertEqual "a trailing separator" (Just (HandoverLayout [] "C:\\nix" "C:\\nix\\store")) (handoverLayout "C:\\nix\\store\\")
        `andThen` assertEqual "deeper" (Just (HandoverLayout ["D:\\a"] "D:\\a\\b" "D:\\a\\b\\store")) (handoverLayout "D:\\a\\b\\store")
        `andThen` assertEqual "deeper still" (Just (HandoverLayout ["D:\\a", "D:\\a\\b"] "D:\\a\\b\\c" "D:\\a\\b\\c\\store")) (handoverLayout "D:\\a\\b\\c\\store")
        `andThen` assertEqual "in a drive's root" (Just (HandoverLayout [] "D:\\store" "D:\\store")) (handoverLayout "D:\\store")
        `andThen` assertEqual "a drive's root" Nothing (handoverLayout "D:\\"),
    runTest "a root holds the store's directory alone, whatever the case of its name, unless the root is the store" $
      let layout = HandoverLayout [] "C:\\nix" "C:\\nix\\store"
       in assertEqual "the store alone" Nothing (rootForeignEntry layout ["store"])
            `andThen` assertEqual "the store in another case" Nothing (rootForeignEntry layout ["STORE"])
            `andThen` assertEqual "nothing" Nothing (rootForeignEntry layout [])
            `andThen` assertEqual "the first other entry is named" (Just "var") (rootForeignEntry layout ["store", "var", "other"])
            `andThen` assertEqual "a name that only starts like the store's" (Just "store2") (rootForeignEntry layout ["store2"])
            `andThen` assertEqual "a root that is the store holds the store" Nothing (rootForeignEntry (HandoverLayout [] "D:\\store" "D:\\store") ["ab12-name", ".nova-nix"]),
    runTest "a store's root is the folder a volume is mounted in only where its reparse data and the mount manager name one volume" $
      let name = "Volume{0a1b2c3d-0000-0000-0000-100000000000}\\"
          volume = "\\\\?\\" <> name
       in assertEqual "the volume both name" (Just volume) (mountedVolumeRoot name volume)
            `andThen` assertEqual "in another case" (Just volume) (mountedVolumeRoot (map toUpper name) volume)
            `andThen` assertEqual "a junction to a drive's root" Nothing (mountedVolumeRoot "D:\\" volume)
            `andThen` assertEqual "another volume" Nothing (mountedVolumeRoot "Volume{ffffffff-0000-0000-0000-100000000000}\\" volume)
            `andThen` assertEqual "a directory on the volume" Nothing (mountedVolumeRoot (name <> "store") volume)
            `andThen` assertEqual "the targets that name a volume's root" [True, True, False, False] (map namesVolumeRoot [name, map toUpper name, name <> "store", "D:\\"]),
    runTest "a store refused for the root of a volume mounted at its root names the folder and the volume, and does not say to move either" $
      withBinarySids $ \users _ _ _ _ _ ->
        assertEqual
          "the refusal"
          "C:\\nix is the folder a volume is mounted in, whose root, \\\\?\\Volume{0}\\, lets S-1-5-32-545 change it, so the store in C:\\nix\\store cannot be trusted; let no account but you, SYSTEM and Administrators own or change the volume's root"
          (distrustMessage "C:\\nix" "C:\\nix\\store" (VolumeDistrust "\\\\?\\Volume{0}\\" (WritableBy users))),
    runTest "System Volume Information is Windows' own in a volume's root, and an entry like any other in a directory" $
      assertEqual "in a volume's root" True (volumeOwnEntry VolumeRoot "System Volume Information")
        `andThen` assertEqual "in another case" True (volumeOwnEntry VolumeRoot "SYSTEM VOLUME INFORMATION")
        `andThen` assertEqual "another entry of a volume's root" False (volumeOwnEntry VolumeRoot "store")
        `andThen` assertEqual "in a directory" False (volumeOwnEntry OwnDirectory "System Volume Information"),
    runTest "what an install makes of a store is everything from the first of its root, its directory and its state directory that is missing" $
      let nix = HandoverLayout [] "C:\\nix" "C:\\nix\\store"
          nixState = "C:\\nix\\store\\.nova-nix"
          atDrive = HandoverLayout [] "D:\\store" "D:\\store"
          driveState = "D:\\store\\.nova-nix"
          deeper = HandoverLayout ["D:\\a"] "D:\\a\\b" "D:\\a\\b\\store"
          deeperState = "D:\\a\\b\\store\\.nova-nix"
          deepest = HandoverLayout ["D:\\a", "D:\\a\\b"] "D:\\a\\b\\c" "D:\\a\\b\\c\\store"
          deepestState = "D:\\a\\b\\c\\store\\.nova-nix"
          making layout state there = storeMaking layout state (`elem` there)
       in assertEqual "a store that is whole" (Right MakesNone) (making nix nixState ["C:\\nix", "C:\\nix\\store", nixState])
            `andThen` assertEqual "a state directory that is missing" (Right MakesState) (making nix nixState ["C:\\nix", "C:\\nix\\store"])
            `andThen` assertEqual "a store's directory that is missing" (Right MakesStore) (making nix nixState ["C:\\nix"])
            `andThen` assertEqual "a root that is missing" (Right MakesRoot) (making nix nixState [])
            `andThen` assertEqual "a root that is the store's directory, whole" (Right MakesNone) (making atDrive driveState ["D:\\store", driveState])
            `andThen` assertEqual "a root that is the store's directory, without its state directory" (Right MakesState) (making atDrive driveState ["D:\\store"])
            `andThen` assertEqual "a root that is the store's directory, missing, makes the state directory too and no store of its own" (Right MakesRoot) (making atDrive driveState [])
            `andThen` assertEqual "a root below a directory that is there" (Right MakesRoot) (making deeper deeperState ["D:\\a"])
            `andThen` assertEqual "a root below a directory that is not there is refused, naming the directory" (Left "D:\\a") (making deeper deeperState [])
            `andThen` assertEqual "the first missing directory above the root is the one named" (Left "D:\\a\\b") (making deepest deepestState ["D:\\a"])
            `andThen` assertEqual "a root made below the directories that are there" (Right MakesRoot) (making deepest deepestState ["D:\\a", "D:\\a\\b"])
            `andThen` assertEqual "a store's directory below a root that is there" (Right MakesStore) (making deeper deeperState ["D:\\a", "D:\\a\\b"]),
    runTest "the directories an install makes are the missing ones, each with the access of its place, the root only where it is not the store's directory" $
      let nix = HandoverLayout [] "C:\\nix" "C:\\nix\\store"
          nixState = "C:\\nix\\store\\.nova-nix"
          atDrive = HandoverLayout [] "D:\\store" "D:\\store"
          driveState = "D:\\store\\.nova-nix"
       in assertEqual "none" [] (madeDirectories nix nixState MakesNone)
            `andThen` assertEqual "the state directory" [(nixState, StateAccess)] (madeDirectories nix nixState MakesState)
            `andThen` assertEqual "the store's directory and the state directory" [("C:\\nix\\store", StoreAccess), (nixState, StateAccess)] (madeDirectories nix nixState MakesStore)
            `andThen` assertEqual "everything" [("C:\\nix", RootAccess), ("C:\\nix\\store", StoreAccess), (nixState, StateAccess)] (madeDirectories nix nixState MakesRoot)
            `andThen` assertEqual "a root that is the store's directory is made once" [("D:\\store", StoreAccess), (driveState, StateAccess)] (madeDirectories atDrive driveState MakesRoot),
    runTest "the directories an install makes have the owner and list a handover leaves on the ones the user made, in the same bytes" $
      withAccounts $ \user users _ ->
        let toService = handoverFor ToService user
            userMade = userMadeSecurity user users
            service = sidText novaNixServiceSid
            poolSddl = "O:S-1-5-32-544D:P(A;OICI;0x1f01ff;;;" <> service <> ")(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)"
            rootSddl = poolSddl <> "(A;;0x1200a9;;;S-1-5-32-545)"
            usersSddl = poolSddl <> "(A;OICI;0x1200a9;;;S-1-5-32-545)"
         in foldr
              (\access rest -> assertEqual ("what a handover leaves on a directory the user made as " <> T.pack (show access)) (Right (Just (madeDirectorySddl access))) (handoverSddlOf access toService (userMade access)) `andThen` rest)
              Pass
              [RootAccess, PoolAccess, StoreAccess, StateAccess]
              `andThen` assertEqual "a root's descriptor, which lets Users list it and passes that to nothing" rootSddl (madeDirectorySddl RootAccess)
              `andThen` assertEqual "a pool's descriptor, which Users cannot list" poolSddl (madeDirectorySddl PoolAccess)
              `andThen` assertEqual "a store's directory's descriptor, which has no label before the groups exist" usersSddl (madeDirectorySddl StoreAccess)
              `andThen` assertEqual "a state directory's descriptor" usersSddl (madeDirectorySddl StateAccess)
              `andThen` assertEqual "a store's directory is what a store with no group has" (storeDirectorySecurity []) (leftByHandover user users StoreAccess),
    runTest "the directories an install makes pass the service's check of a store with and without the build accounts' groups, and the user's once they are handed back, and a second install hands over nothing of them" $
      withAccounts $ \user users group ->
        let made = leftByHandover user users
            serviceSees groups access = securityDistrust (StoreAccounts novaNixServiceSid groups) access (made access)
            userSees access = securityDistrust (StoreAccounts user []) access . fromMaybe (made access) <$> handoverResult (handoverFor (FromService endedNothing) user) OutsideStorePaths (made access)
            handedAgain access = handoverResult (handoverFor ToService user) OutsideStorePaths (made access)
            checks access =
              assertEqual ("the service's check of " <> T.pack (show access)) Nothing (serviceSees [] access)
                `andThen` assertEqual ("the service's check of " <> T.pack (show access) <> " with a group") Nothing (serviceSees [group] access)
                `andThen` assertEqual ("the user's check of " <> T.pack (show access) <> " handed back") (Right Nothing) (userSees access)
                `andThen` assertEqual ("a second handover of " <> T.pack (show access)) (Right Nothing) (handedAgain access)
         in foldr (andThen . checks) Pass [RootAccess, PoolAccess, StoreAccess, StateAccess],
    runTest "a handover gives the store's root the entry that lets Users list it where none does, as the root an install makes has it" $
      withAccounts $ \user users other ->
        let toService = handoverFor ToService user
            service = sidText novaNixServiceSid
            trusted flags = [AllowEntry flags fullControl account | account <- [user, localSystemSid, administratorsSid]]
            listing = AllowEntry 0 readAndExecute users
            servicesRoot = [AllowEntry 0x3 fullControl novaNixServiceSid, AllowEntry 0x3 fullControl localSystemSid, AllowEntry 0x3 fullControl administratorsSid]
            handed = rootHandoverResult toService
            installersRoot = DirSecurity (Just administratorsSid) (Just (trusted 0x3 <> [AllowEntry 0x3 readAndExecute users]))
         in assertEqual
              "a root with no entry for Users, which a user's nova-nix made as a parent"
              (Right (Just (DirSecurity (Just administratorsSid) (Just (servicesRoot <> [listing])))))
              (handed (DirSecurity (Just administratorsSid) (Just (trusted 0x3))))
              `andThen` assertEqual
                "and it is what an install makes, in the same bytes"
                (Right (Just (madeDirectorySddl RootAccess)))
                (rootHandoverSddl toService (userMadeSecurity user users PoolAccess))
              `andThen` assertEqual "a root install-nova-nix made, whose entry for Users is passed down to what it holds, has the entry already" (handoverResult toService OutsideStorePaths installersRoot) (handed installersRoot)
              `andThen` assertEqual
                "a root the service already holds is given it, and its owner and entries stay, and its descriptor names no owner"
                (Right (Just ("D:P(A;OICI;0x1f01ff;;;" <> service <> ")(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)(A;;0x1200a9;;;S-1-5-32-545)")))
                (rootHandoverSddl toService (DirSecurity (Just administratorsSid) (Just servicesRoot)))
              `andThen` assertEqual "an entry for Users that only what the root holds inherits does not list the root" (Right (Just (DirSecurity (Just administratorsSid) (Just (servicesRoot <> [AllowEntry 0xB readAndExecute users, listing]))))) (handed (DirSecurity (Just administratorsSid) (Just (servicesRoot <> [AllowEntry 0xB readAndExecute users]))))
              `andThen` assertEqual "an entry for Users that grants less than reading and running does not" (Right (Just (DirSecurity (Just administratorsSid) (Just (servicesRoot <> [AllowEntry 0 readControl users, listing]))))) (handed (DirSecurity (Just administratorsSid) (Just (servicesRoot <> [AllowEntry 0 readControl users]))))
              `andThen` assertEqual "an entry for another account that lists the root is no entry for Users" (Right (Just (DirSecurity (Just administratorsSid) (Just (servicesRoot <> [AllowEntry 0 readAndExecute other, listing]))))) (handed (DirSecurity (Just administratorsSid) (Just (servicesRoot <> [AllowEntry 0 readAndExecute other]))))
              `andThen` assertEqual "a root that has the entry is handed over again with nothing changed" (Right Nothing) (handed (DirSecurity (Just administratorsSid) (Just (servicesRoot <> [listing]))))
              `andThen` assertEqual "a root that holds an entry no handover carries, and lacks the entry, is refused, as any node it would have to rewrite is" (Left uncarriable) (handed (DirSecurity (Just administratorsSid) (Just (servicesRoot <> [OtherEntry 0 other]))))
              `andThen` assertEqual "and one that has the entry is left as it is" (Right Nothing) (handed (DirSecurity (Just administratorsSid) (Just (servicesRoot <> [OtherEntry 0 other, listing]))))
              `andThen` assertEqual "a root with no list is refused as a node that names the user is" (handoverResult toService OutsideStorePaths (DirSecurity (Just user) Nothing)) (handed (DirSecurity (Just user) Nothing))
              `andThen` assertEqual
                "a hand back keeps the entry, and replaces the service as any node's"
                (Right (Just (DirSecurity (Just user) (Just (trusted 0x3 <> [listing])))))
                (handoverResult (handoverFor (FromService endedNothing) user) OutsideStorePaths (DirSecurity (Just novaNixServiceSid) (Just (servicesRoot <> [listing]))))
              `andThen` assertEqual "the root the handover leaves passes the service's check" (Right Nothing) (afterHandover user RootAccess (DirSecurity (Just user) (Just (trusted 0x3))))
              `andThen` assertEqual "and a root the service holds, without or with the entry" [Nothing, Nothing] [securityDistrust (StoreAccounts novaNixServiceSid []) RootAccess (DirSecurity (Just administratorsSid) (Just entries)) | entries <- [servicesRoot, servicesRoot <> [listing]]],
    runTest "a directory above the root that no group every build account holds can list is found, and the refusal names it, the root and what to do" $
      withBinarySids $ \users authenticated everyone _ _ _ ->
        let trusted = [AllowEntry 0x3 fullControl account | account <- [localSystemSid, administratorsSid]]
            secured entries = DirSecurity (Just administratorsSid) (Just entries)
            closed = secured trusted
            listedBy group = secured (trusted <> [AllowEntry 0x3 readAndExecute group])
            refusal = unlistableRefusal "C:\\a" "C:\\a\\root"
         in assertEqual "directories that Users, Authenticated Users and Everyone each let list pass" Nothing (unlistableDirectory [("C:\\", listedBy users), ("C:\\a", listedBy authenticated), ("C:\\a\\b", listedBy everyone)])
              `andThen` assertEqual "the first that none lets list is found" (Just "C:\\a") (unlistableDirectory [("C:\\", listedBy users), ("C:\\a", closed), ("C:\\a\\b", closed)])
              `andThen` assertEqual "a volume's root that is closed is found" (Just "C:\\") (unlistableDirectory [("C:\\", closed), ("C:\\a", listedBy users)])
              `andThen` assertEqual "an entry that only what the directory holds inherits does not let it list" (Just "C:\\a") (unlistableDirectory [("C:\\a", secured (trusted <> [AllowEntry 0xB readAndExecute users]))])
              `andThen` assertEqual "an entry that grants less than reading and running does not" (Just "C:\\a") (unlistableDirectory [("C:\\a", secured (trusted <> [AllowEntry 0 readControl users]))])
              `andThen` assertEqual "an entry that is no plain allow entry does not" (Just "C:\\a") (unlistableDirectory [("C:\\a", secured (trusted <> [OtherEntry 0 users]))])
              `andThen` assertEqual "a deny entry for Users, Authenticated Users or Everyone that applies to the directory stops an allow entry from letting it list" [Just "C:\\a", Just "C:\\a", Just "C:\\a"] [unlistableDirectory [("C:\\a", secured (trusted <> [OtherEntry 0 denied, AllowEntry 0x3 readAndExecute users, AllowEntry 0x3 readAndExecute everyone]))] | denied <- [users, authenticated, everyone]]
              `andThen` assertEqual "a deny entry that only what the directory holds inherits, or that names another account, does not" [Nothing, Nothing] [unlistableDirectory [("C:\\a", secured (trusted <> [denying, AllowEntry 0x3 readAndExecute users]))] | denying <- [OtherEntry 0xB users, OtherEntry 0 localSystemSid]]
              `andThen` assertEqual "a directory with no access list lets every account list it" Nothing (unlistableDirectory [("C:\\a", DirSecurity (Just administratorsSid) Nothing)])
              `andThen` assertEqual "no directory above the root is none to find" Nothing (unlistableDirectory [])
              `andThen` assertEqual "the refusal names the directory, the root, the groups and the remedy" [True, True, True, True] (map (`isInfixOf` refusal) ["C:\\a grants Everyone, Authenticated Users and Users no right to list it", "above C:\\a\\root", "by listing the one above it", "give Users read and execute on it, keeping it changeable by administrators alone"]),
    runTest "a service says where Users cannot list the root of its store, naming the root, the store and the command that mends it" $
      let gap = rootListingGap "C:\\nix\\store" UsersCannotListRoot
       in assertEqual "a root Users list has no gap" Nothing (rootListingGap "C:\\nix\\store" UsersListRoot)
            `andThen` assertEqual "a root they cannot list is named, with its store" (Just True) (T.isInfixOf "Users cannot list C:\\nix, the root of the store C:\\nix\\store" <$> gap)
            `andThen` assertEqual "and the command that gives it the entry" (Just True) (T.isInfixOf "run nova-nix daemon install again, which gives Users read and execute on it" <$> gap)
            `andThen` assertEqual "a store that is its own root names it once" (Just True) (T.isInfixOf "Users cannot list D:\\store, the root of the store D:\\store" <$> rootListingGap "D:\\store" UsersCannotListRoot),
    runTestM "the root a handover leaves lets Users list it unless the handover refused it, handing it over again changes nothing, and it keeps what a handover of any node leaves" $
      withAccountList $ \user accounts ->
        case sidFromText "S-1-5-32-545" of
          Nothing -> pure (Fail "the SID the test names is not a SID")
          Just users ->
            property $
              QC.forAllShow (securityOf (novaNixServiceSid : accounts) [localSystemSid, administratorsSid]) show $ \security ->
                let toService = handoverFor ToService user
                    startsWith kept node = case (dsDacl kept, dsDacl node) of
                      (Just before, Just after) -> before `isPrefixOf` after
                      _ -> False
                    -- The entry applies to the directory itself, which an
                    -- entry marked inherit-only (0x8) does not.
                    listsUsers (AllowEntry flags rights sid) = sid == users && rights .&. readAndExecute == readAndExecute && flags .&. 0x8 == 0
                    listsUsers _ = False
                    lists node = any listsUsers (fromMaybe [] (dsDacl node))
                 in case rootHandoverResult toService security of
                      Left _ -> QC.property True
                      Right Nothing -> QC.counterexample "a root left as it is cannot be listed by Users" (isNothing (dsDacl security) || lists security)
                      Right (Just result) ->
                        QC.conjoin
                          [ QC.counterexample "Users cannot list the root" (QC.property (lists result)),
                            QC.counterexample "handing the result over again changes it" (rootHandoverResult toService result QC.=== Right Nothing),
                            QC.counterexample "the entries a handover of any node leaves are not all there, in their order" (either (const True) (maybe True (`startsWith` result)) (handoverResult toService OutsideStorePaths security))
                          ],
    runTest "the owner of a store's directory the install did not make is the user who installs, the service, SYSTEM or Administrators, and no other account, whatever its list says" $
      withAccounts $ \user users other ->
        let owned owner = DirSecurity owner (Just (userEntries user users StoreAccess))
         in assertEqual "the user" Nothing (storeOwnerDistrust user (owned (Just user)))
              `andThen` assertEqual "the service" Nothing (storeOwnerDistrust user (owned (Just novaNixServiceSid)))
              `andThen` assertEqual "SYSTEM" Nothing (storeOwnerDistrust user (owned (Just localSystemSid)))
              `andThen` assertEqual "Administrators" Nothing (storeOwnerDistrust user (owned (Just administratorsSid)))
              `andThen` assertEqual "another account" (Just (OwnedBy (Just other))) (storeOwnerDistrust user (owned (Just other)))
              `andThen` assertEqual "an account that is not the installing user, Users" (Just (OwnedBy (Just users))) (storeOwnerDistrust user (owned (Just users)))
              `andThen` assertEqual "no owner" (Just (OwnedBy Nothing)) (storeOwnerDistrust user (owned Nothing))
              `andThen` assertEqual "a directory the install made" Nothing (storeOwnerDistrust user (leftByHandover user users StoreAccess)),
    runTest "a store's directory in a drive's root is held to the list a handover leaves, which the one an earlier install gave it meets and the one a drive's root passes down does not" $
      withAccounts $ \user users other ->
        withBinarySids $ \_ _ _ creatorOwner _ _ ->
          let orphan = other
              kept groups = securityDistrust (StoreAccounts novaNixServiceSid groups) StoreAccess
              -- What a folder an administrator makes in a drive's root has: its own entry for
              -- Administrators and the entries the root passes down, the creator's template, and
              -- Users' right to add files and folders.
              madeByHand =
                [ AllowEntry 0 fullControl administratorsSid,
                  AllowEntry 0x13 fullControl administratorsSid,
                  AllowEntry 0x13 fullControl localSystemSid,
                  AllowEntry 0x1B 0x10000000 creatorOwner,
                  AllowEntry 0x13 readAndExecute users,
                  AllowEntry 0x12 0x4 users,
                  AllowEntry 0x12 0x2 users
                ]
              administrators entries = DirSecurity (Just administratorsSid) (Just entries)
              withoutTemplate = filter (/= AllowEntry 0x1B 0x10000000 creatorOwner)
           in assertEqual "a store's directory an earlier install gave the groups' entries and the label" Nothing (kept [other] (storeDirectorySecurity [other]))
                `andThen` assertEqual "a store's directory a handover left, before any group" Nothing (kept [] (leftByHandover user users StoreAccess))
                `andThen` assertEqual "a folder an administrator made in a drive's root is refused for the template it inherits" (Just (WritableBy creatorOwner)) (kept [] (administrators madeByHand))
                `andThen` assertEqual "and for the account that may add to it, once the template is passed" (Just (WritableBy users)) (kept [] (administrators (withoutTemplate madeByHand)))
                `andThen` assertEqual "an entry for an account that does not resolve, which may change it, is refused naming it" (Just (WritableBy orphan)) (kept [] (administrators [AllowEntry 0 fullControl administratorsSid, AllowEntry 0 0x6 orphan]))
                `andThen` assertEqual "an entry for an account that does not resolve, which may only read it, is not" Nothing (kept [] (administrators [AllowEntry 0 fullControl administratorsSid, AllowEntry 0 readAndExecute orphan]))
                `andThen` assertEqual "a folder another account owns" (Just (OwnedBy (Just users))) (kept [] (DirSecurity (Just users) (Just [AllowEntry 0 fullControl administratorsSid])))
                `andThen` assertEqual "a folder with no list" (Just NoDacl) (kept [] (DirSecurity (Just administratorsSid) Nothing)),
    runTest "the root of a drive is trusted with what an install keeps in it unless an account other than SYSTEM, Administrators, TrustedInstaller, the service's own account and an administrator can delete or rename an entry of it, change its list or its owner, or own it" $
      withBinarySids $ \users _ everyone creatorOwner packages _ ->
        let -- The list of the system volume of Windows Server 2025 (build 26100), which TrustedInstaller owns.
            systemVolume =
              DirSecurity
                (Just trustedInstallerSid)
                ( Just
                    [ AllowEntry 0xB 0x10000000 creatorOwner,
                      AllowEntry 0x3 fullControl localSystemSid,
                      AllowEntry 0x3 fullControl administratorsSid,
                      AllowEntry 0x3 readAndExecute users,
                      AllowEntry 0x2 0x4 users,
                      AllowEntry 0xA 0x2 users,
                      AllowEntry 0 0x1000A1 packages
                    ]
                )
            -- The list of a volume just formatted on Windows Server 2025 (build 26100), which SYSTEM owns.
            formatted =
              DirSecurity
                (Just localSystemSid)
                ( Just
                    [ AllowEntry 0 readAndExecute everyone,
                      AllowEntry 0xB 0x10000000 creatorOwner,
                      AllowEntry 0x3 fullControl localSystemSid,
                      AllowEntry 0x3 fullControl administratorsSid,
                      AllowEntry 0x2 0x4 users,
                      AllowEntry 0xA 0x2 users,
                      AllowEntry 0x3 readAndExecute users
                    ]
                )
            granted rights = DirSecurity (Just localSystemSid) . fmap (<> [AllowEntry 0 rights users]) . dsDacl
            rule = driveRootDistrust noTrustedAccounts
         in assertEqual "the system volume's root" Nothing (rule systemVolume)
              `andThen` assertEqual "a volume just formatted" Nothing (rule formatted)
              `andThen` assertEqual "Users may delete its entries" (Just (ChangeableBy users 0x40)) (rule (granted 0x40 formatted))
              `andThen` assertEqual "Users may write its list" (Just (ChangeableBy users 0x40000)) (rule (granted 0x40000 formatted))
              `andThen` assertEqual "Users may take it" (Just (ChangeableBy users 0x80000)) (rule (granted 0x80000 formatted))
              `andThen` assertEqual "Users have every right to it" (Just (ChangeableBy users 0x10000000)) (rule (granted 0x10000000 formatted))
              `andThen` assertEqual "a root cannot be deleted, so the right to delete it counts for nothing" Nothing (rule (granted 0x10000 formatted))
              `andThen` assertEqual "a right Users have over what the root holds only is none here" Nothing (rule (DirSecurity (Just localSystemSid) (fmap (<> [AllowEntry 0xB 0x40 users]) (dsDacl formatted))))
              `andThen` assertEqual "owned by a user" (Just (OwnedBy (Just users))) (rule (DirSecurity (Just users) (dsDacl formatted)))
              `andThen` assertEqual "no list" (Just NoDacl) (rule (DirSecurity (Just localSystemSid) Nothing)),
    runTest "an install takes a store whose path begins with a drive letter, and refuses a network, an extended-length and a device path as given" $
      assertEqual "a drive path" Nothing (storeSpellingRefusal "C:\\nix\\store")
        `andThen` assertEqual "a drive path with a forward slash" Nothing (storeSpellingRefusal "d:/nix/store")
        `andThen` assertEqual "a drive's root" Nothing (storeSpellingRefusal "Z:\\")
        `andThen` assertEqual "a path in the drive's current directory" True (isJust (storeSpellingRefusal "C:nix\\store"))
        `andThen` assertEqual "a network path" True (isJust (storeSpellingRefusal "\\\\host\\share\\nix\\store"))
        `andThen` assertEqual "an extended-length path" True (isJust (storeSpellingRefusal "\\\\?\\C:\\nix\\store"))
        `andThen` assertEqual "a device path" True (isJust (storeSpellingRefusal "\\\\.\\C:\\nix\\store"))
        `andThen` assertEqual "a path with no drive" True (isJust (storeSpellingRefusal "\\nix\\store"))
        `andThen` assertEqual "a path that is not Windows'" True (isJust (storeSpellingRefusal "/nix/store"))
        `andThen` assertEqual "the refusal names the path, says what it holds and why" True (maybe False (\message -> all (`isInfixOf` message) ["\\\\?\\C:\\nix\\store", "begins with a drive letter", "may not be links"]) (storeSpellingRefusal "\\\\?\\C:\\nix\\store")),
    runTest "an install refuses a store with a part that ends in a space or a dot, naming the part" $
      let namesPart part = maybe False (\message -> all (`isInfixOf` message) [part, "ends in a space or a dot"])
       in assertEqual "a middle part that ends in a space" True (namesPart "\"a \"" (storeSpellingRefusal "C:\\a \\nix\\store"))
            `andThen` assertEqual "a middle part that ends in a dot" True (namesPart "\"a.\"" (storeSpellingRefusal "C:\\a.\\nix\\store"))
            `andThen` assertEqual "the store directory's own part" True (namesPart "\"store.\"" (storeSpellingRefusal "C:\\nix\\store."))
            `andThen` assertEqual "a part after a forward slash" True (namesPart "\"a \"" (storeSpellingRefusal "d:/a /b"))
            `andThen` assertEqual "the first of two is named" True (namesPart "\"x.\"" (storeSpellingRefusal "C:\\x.\\y "))
            `andThen` assertEqual "the path is named" True (maybe False (isInfixOf "C:\\a \\nix\\store") (storeSpellingRefusal "C:\\a \\nix\\store"))
            `andThen` assertEqual "a part that begins with a dot" Nothing (storeSpellingRefusal "C:\\.hidden\\store")
            `andThen` assertEqual "a part with a dot inside it" Nothing (storeSpellingRefusal "C:\\a..b\\c")
            `andThen` assertEqual "the parts that name this directory and the one above are not names" Nothing (storeSpellingRefusal "C:\\a\\.\\..\\b"),
    runTest "an install refuses the spelling of a store's path on a system with no Windows services as such, and on Windows as the spelling check does" $
      assertEqual "a path of another system" (Just "the daemon runs as a service on Windows only") (installSpellingRefusal PosixHost "/nix/store")
        `andThen` assertEqual "a path of a drive letter, which the system cannot install on" (Just "the daemon runs as a service on Windows only") (installSpellingRefusal PosixHost "C:\\nix\\store")
        `andThen` assertEqual "a drive path on Windows" Nothing (installSpellingRefusal WindowsHost "C:\\nix\\store")
        `andThen` assertEqual "a path of another system on Windows" (T.pack <$> storeSpellingRefusal "/nix/store") (installSpellingRefusal WindowsHost "/nix/store"),
    runTest "a store's path is spelled by the names its volume gives each directory of it that exists, and what is not there is left as given" $
      let volume = [("C:\\PROGRA~1", "Program Files"), ("C:\\nix", "nix"), ("C:\\nix\\NIX-ST~1", "nix-store"), ("C:\\Program Files\\nova", "nova")]
          spelled = runIdentity . spelledAs (\path -> Identity (lookup path volume))
          everyOne = runIdentity . spelledAs (const (Identity (Just "x")))
       in assertEqual "a short name for the store's directory" "C:\\nix\\nix-store" (spelled "C:\\nix\\NIX-ST~1")
            `andThen` assertEqual "the state directory below it, which is not there" "C:\\nix\\nix-store\\.nova-nix" (spelled "C:\\nix\\NIX-ST~1\\.nova-nix")
            `andThen` assertEqual "a short name above it, asked by the path the names before it make" "C:\\Program Files\\nova" (spelled "C:\\PROGRA~1\\nova")
            `andThen` assertEqual "a directory that is not there ends the asking, and the rest is as given" "C:\\gone\\NIX-ST~1\\more" (spelled "C:\\gone\\NIX-ST~1\\more")
            `andThen` assertEqual "the drive's root is not asked" "C:\\" (everyOne "C:\\")
            `andThen` assertEqual "a part that is . or .. is kept" "C:\\x\\..\\x\\.\\x" (everyOne "C:\\a\\..\\b\\.\\c"),
    runTestM "a path whose directories each have the name it gives them is spelled as it is, and the names that are asked are the paths of its parts" $
      property $
        QC.forAll (QC.listOf1 (stringOf nameCharacters `QC.suchThat` (not . null))) $ \parts ->
          let path = intercalate "\\" ("C:" : parts)
              (spelling, asked) = runState (spelledAs (\candidate -> Just (Windows.takeFileName candidate) <$ modify' (candidate :)) path) []
              prefixes = drop 1 (scanl (\built part -> built <> "\\" <> part) "C:" parts)
           in QC.counterexample "the path changed" (spelling QC.=== path)
                QC..&&. QC.counterexample "a prefix was not asked, or in order" (reverse asked QC.=== prefixes),
    runTest "a link on the path of a store is refused in the words upstream Nix uses, with what nova-nix counts as one and where it leads" $
      assertEqual "a path" "the path \"C:\\nix\" is a symlink; this is not allowed for the Nix store and its parent directories (nova-nix counts a junction, a volume mount point and a drive letter made by subst or net use as a symlink)" (symlinkRefusal "C:\\nix" Nothing)
        `andThen` assertEqual "a path that leads somewhere" "the path \"Z:\\\" is a symlink; this is not allowed for the Nix store and its parent directories (nova-nix counts a junction, a volume mount point and a drive letter made by subst or net use as a symlink; it leads to \"C:\\target\")" (symlinkRefusal "Z:\\" (Just "C:\\target")),
    runTest "the drive's root is refused for an account that can replace what it holds, in words that name the trust set the check uses" $
      withBinarySids $ \users _ everyone creatorOwner packages _ ->
        let layout = HandoverLayout [] "C:\\nix" "C:\\nix\\store"
            -- The lists of the system volume of Windows Server 2025 (build 26100) and of a volume just formatted on it, which an install accepts.
            systemVolume =
              DirSecurity
                (Just trustedInstallerSid)
                ( Just
                    [ AllowEntry 0xB 0x10000000 creatorOwner,
                      AllowEntry 0x3 fullControl localSystemSid,
                      AllowEntry 0x3 fullControl administratorsSid,
                      AllowEntry 0x3 readAndExecute users,
                      AllowEntry 0x2 0x4 users,
                      AllowEntry 0xA 0x2 users,
                      AllowEntry 0 0x1000A1 packages
                    ]
                )
            formatted =
              DirSecurity
                (Just localSystemSid)
                ( Just
                    [ AllowEntry 0 readAndExecute everyone,
                      AllowEntry 0xB 0x10000000 creatorOwner,
                      AllowEntry 0x3 fullControl localSystemSid,
                      AllowEntry 0x3 fullControl administratorsSid,
                      AllowEntry 0x2 0x4 users,
                      AllowEntry 0xA 0x2 users,
                      AllowEntry 0x3 readAndExecute users
                    ]
                )
            deletable = DirSecurity (Just localSystemSid) (fmap (<> [AllowEntry 0 0x40 users]) (dsDacl formatted))
            refusal = driveRootRefusal layout noTrustedAccounts
         in assertEqual "the system volume's root" Nothing (refusal systemVolume)
              `andThen` assertEqual "a volume just formatted" Nothing (refusal formatted)
              `andThen` assertEqual "Users may delete its entries" (Just ("C:\\ lets S-1-5-32-545 change it, granting FILE_DELETE_CHILD, and it holds C:\\nix, which the service is to keep: an account that can delete or rename an entry of a drive's root, or change its list or its owner, can replace what the install makes or keeps there, and only " <> rootTrustNames <> " may; make the drive's root changeable by them alone, or keep the store on a drive whose root is")) (refusal deletable)
              `andThen` assertEqual "the account that owns it is named" True (maybe False (isInfixOf ("not to " <> rootTrustNames)) (driveRootRefusal layout noTrustedAccounts (DirSecurity (Just users) (dsDacl formatted))))
              `andThen` assertEqual "a store in the drive's root has its own directory below the drive's root" True (maybe False (isInfixOf "it holds C:\\store,") (driveRootRefusal (HandoverLayout [] "C:\\store" "C:\\store") noTrustedAccounts deletable))
              `andThen` assertEqual "the trust set is the one the check uses" "SYSTEM, Administrators, TrustedInstaller, the service's own account NT SERVICE\\nova-nix or an account that is a member of Administrators" rootTrustNames,
    runTest "a store's directory below the root is refused for an account that can delete or rename an entry of it, delete it, or change its list or its owner, and not for the list a handover leaves or the right to read" $
      withAccounts $ \user users other ->
        let granted rights = fmap (<> [AllowEntry 0 rights users])
            left = leftByHandover user users StoreAccess
            made = storeDirectorySecurity []
            withEntry rights security = security {dsDacl = granted rights (dsDacl security)}
            rule = storeDirectoryDistrust noTrustedAccounts
            refusal = storeDirectoryRefusal "C:\\nix\\store" "C:\\nix\\store\\.nova-nix" noTrustedAccounts
         in assertEqual "the list a handover leaves" Nothing (rule left)
              `andThen` assertEqual "the list an install gives it" Nothing (rule made)
              `andThen` assertEqual "Users may delete its entries" (Just (ChangeableBy users 0x40)) (rule (withEntry 0x40 left))
              `andThen` assertEqual "Users may write its list" (Just (ChangeableBy users 0x40000)) (rule (withEntry 0x40000 left))
              `andThen` assertEqual "Users may take it" (Just (ChangeableBy users 0x80000)) (rule (withEntry 0x80000 left))
              `andThen` assertEqual "Users have every right to it" (Just (ChangeableBy users 0x10000000)) (rule (withEntry 0x10000000 left))
              `andThen` assertEqual "Users may delete the directory itself, which a directory that holds the state directory cannot be, but which can be renamed away with it" (Just (ChangeableBy users 0x10000)) (rule (withEntry 0x10000 left))
              `andThen` assertEqual "Administrators may delete it" Nothing (rule (left {dsDacl = fmap (<> [AllowEntry 0 0x10000 administratorsSid]) (dsDacl left)}))
              `andThen` assertEqual "the list an install gives it with a group of build accounts" Nothing (rule (storeDirectorySecurity [other]))
              `andThen` assertEqual "an account that does not resolve is refused as well" (Just (ChangeableBy other 0x40)) (rule (left {dsDacl = fmap (<> [AllowEntry 0 0x40 other]) (dsDacl left)}))
              `andThen` assertEqual "the owner is not this rule's" Nothing (rule (DirSecurity (Just users) (dsDacl left)))
              `andThen` assertEqual "the refusal names the directory, the account, the right and the state directory" (Just ("C:\\nix\\store lets S-1-5-32-545 change it, granting FILE_DELETE_CHILD, and it holds C:\\nix\\store\\.nova-nix, which the service is to keep: an account that can delete or rename an entry of the store's directory, delete the directory, or change its list or its owner, can replace what the service keeps in it, and only " <> rootTrustNames <> " may; remove that entry from its access list first")) (refusal (withEntry 0x40 left)),
    runTest "a file's other names are inside the root when each is in a directory the walk entered, by its whole file reference number" $
      let directories = Set.fromList [0x0001000000000005, 0x000100000000002A]
       in assertEqual "a name in each directory" True (linkedInside directories [0x0001000000000005, 0x000100000000002A])
            `andThen` assertEqual "a name elsewhere" False (linkedInside directories [0x0001000000000005, 0x0001000000000009])
            `andThen` assertEqual "a record reused since is another directory" False (linkedInside directories [0x0002000000000005])
            `andThen` assertEqual "another record is another directory" False (linkedInside directories [0x0001000000000006]),
    runTestM "a name is inside the root only in a directory the walk entered, reuse count and all" $
      property $
        QC.forAll (QC.arbitrary :: QC.Gen Word64) $ \entered ->
          QC.forAll (QC.arbitrary :: QC.Gen Word64) $ \other ->
            linkedInside (Set.singleton entered) [other] QC.=== (other == entered),
    runTest "an entry that is not a plain allow entry is not carried over, whichever account it names" $
      withAccounts $ \user _ other ->
        let toService = handoverFor ToService user
            compound = SpecialAllowEntry 0x4 0 fullControl user Nothing
            callback = SpecialAllowEntry 0x9 0x3 fullControl other Nothing
         in assertEqual "naming the user" (Left uncarriable) (handoverSddl toService OutsideStorePaths (DirSecurity (Just user) (Just [AllowEntry 0 fullControl user, compound])))
              `andThen` assertEqual "only the user, as a callback" (Left uncarriable) (handoverSddl toService OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [SpecialAllowEntry 0x9 0 fullControl user Nothing])))
              `andThen` assertEqual "naming another account, beside the user's plain entry" (Left uncarriable) (handoverSddl toService OutsideStorePaths (DirSecurity (Just user) (Just [AllowEntry 0 fullControl user, callback])))
              `andThen` assertEqual "a node naming neither account is left as it is" (Right Nothing) (handoverSddl toService OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [callback, AllowEntry 0 fullControl administratorsSid]))),
    runTest "the service's executable is trusted where only SYSTEM, Administrators and TrustedInstaller change it, and the service or a group its token holds can run it" $
      withBinarySids $ \users authenticated everyone creatorOwner packages serviceGroup ->
        let programFiles =
              [ AllowEntry 0 fullControl trustedInstallerSid,
                AllowEntry 0xA fullControl trustedInstallerSid,
                AllowEntry 0 modify localSystemSid,
                AllowEntry 0xB fullControl localSystemSid,
                AllowEntry 0 modify administratorsSid,
                AllowEntry 0xB fullControl administratorsSid,
                AllowEntry 0 readAndExecute users,
                AllowEntry 0xB readAndExecute users,
                AllowEntry 0xB 0x10000000 creatorOwner,
                AllowEntry 0 readAndExecute packages
              ]
            owned entries = DirSecurity (Just trustedInstallerSid) (Just entries)
         in assertEqual "Program Files" Nothing (binaryDistrust (owned programFiles))
              `andThen` assertEqual "owned by Administrators" Nothing (binaryDistrust (DirSecurity (Just administratorsSid) (Just programFiles)))
              `andThen` assertEqual "Users' entry as generic read and execute" Nothing (binaryDistrust (owned [AllowEntry 0 fullControl administratorsSid, AllowEntry 0 0xA0000000 users]))
              `andThen` assertEqual "the service's own entry" Nothing (binaryDistrust (owned [AllowEntry 0 fullControl administratorsSid, AllowEntry 0 readAndExecute novaNixServiceSid]))
              `andThen` assertEqual "Everyone's entry" Nothing (binaryDistrust (owned [AllowEntry 0 fullControl administratorsSid, AllowEntry 0 readAndExecute everyone]))
              `andThen` assertEqual "Authenticated Users' entry" Nothing (binaryDistrust (owned [AllowEntry 0 fullControl administratorsSid, AllowEntry 0 readAndExecute authenticated]))
              `andThen` assertEqual "SERVICE's entry" Nothing (binaryDistrust (owned [AllowEntry 0 fullControl administratorsSid, AllowEntry 0 readAndExecute serviceGroup]))
              `andThen` assertEqual "a deny entry grants nothing" Nothing (binaryDistrust (owned [OtherEntry 0 users, AllowEntry 0 readAndExecute users]))
              `andThen` assertEqual "owned by a user" (Just (OwnedBy (Just users))) (binaryDistrust (DirSecurity (Just users) (Just programFiles)))
              `andThen` assertEqual "owned by no one" (Just (OwnedBy Nothing)) (binaryDistrust (DirSecurity Nothing (Just programFiles)))
              `andThen` assertEqual "no DACL" (Just NoDacl) (binaryDistrust (DirSecurity (Just administratorsSid) Nothing))
              `andThen` assertEqual "Authenticated Users may modify it" (Just (ChangeableBy authenticated modifyChanges)) (binaryDistrust (owned (programFiles <> [AllowEntry 0x3 modify authenticated])))
              `andThen` assertEqual "Everyone may append" (Just (ChangeableBy everyone 0x4)) (binaryDistrust (owned (programFiles <> [AllowEntry 0 0x4 everyone])))
              `andThen` assertEqual "Users may write permissions" (Just (ChangeableBy users 0x40000)) (binaryDistrust (owned (programFiles <> [AllowEntry 0 0x40000 users])))
              `andThen` assertEqual "Users may write, as a callback entry" (Just (ChangeableBy users modifyChanges)) (binaryDistrust (owned (programFiles <> [SpecialAllowEntry 0x9 0 modify users Nothing])))
              `andThen` assertEqual "an entry of a kind that is not read" (Just UnreadableEntry) (binaryDistrust (owned (programFiles <> [UnknownEntry 0x11 0])))
              `andThen` assertEqual "an entry that only what the node holds inherits applies to no one here" Nothing (binaryDistrust (owned (programFiles <> [AllowEntry 0x8 modify authenticated])))
              `andThen` assertEqual "no one may read it" (Just NotOpenToService) (binaryDistrust (owned [AllowEntry 0 fullControl administratorsSid]))
              `andThen` assertEqual "Users may only list it" (Just NotOpenToService) (binaryDistrust (owned [AllowEntry 0 fullControl administratorsSid, AllowEntry 0 0x1 users]))
              `andThen` assertEqual "Users' read entry is inherit-only" (Just NotOpenToService) (binaryDistrust (owned [AllowEntry 0 fullControl administratorsSid, AllowEntry 0x8 readAndExecute users]))
              `andThen` assertEqual "only an account the service's token does not hold may read it" (Just NotOpenToService) (binaryDistrust (owned [AllowEntry 0 fullControl administratorsSid, AllowEntry 0 readAndExecute packages])),
    runTest "a refusal of the executable names the account and the rights that change it" $
      withBinarySids $ \users _ _ _ _ _ ->
        let message = distrustMessage "C:\\Program Files\\nova-nix" "C:\\nix\\store" (ChangeableBy users modifyChanges)
         in assertEqual
              "the rights"
              True
              (T.pack "lets S-1-5-32-545 change it, granting FILE_WRITE_DATA, FILE_APPEND_DATA, FILE_WRITE_EA, FILE_WRITE_ATTRIBUTES, DELETE" `T.isInfixOf` T.pack message),
    runTest "the system configuration's folder is held to a rule for who owns it and who may change it or add to it, an entry that only what it holds inherits included" $
      withBinarySids $ \users _ _ creatorOwner _ _ ->
        let installed = [AllowEntry 0x3 fullControl localSystemSid, AllowEntry 0x3 fullControl administratorsSid, AllowEntry 0x3 readAndExecute users]
            folder = DirSecurity (Just administratorsSid)
            rule = configFolderDistrust noTrustedAccounts
         in assertEqual "what an install leaves" Nothing (rule systemConfigFolderSecurity)
              `andThen` assertEqual "who may read the folder is no concern of the check" Nothing (rule (folder (Just [AllowEntry 0 fullControl administratorsSid])))
              `andThen` assertEqual "TrustedInstaller may own it" Nothing (rule (DirSecurity (Just trustedInstallerSid) (Just installed)))
              `andThen` assertEqual "Users may add to it" (Just (ChangeableBy users 0x6)) (rule (folder (Just (installed <> [AllowEntry 0 0x6 users]))))
              `andThen` assertEqual "Users may change what it holds, by an entry that applies to that alone" (Just (ChangeableBy users 0x6)) (rule (folder (Just (installed <> [AllowEntry 0xB 0x6 users]))))
              `andThen` assertEqual "a folder with the list ProgramData passes down is refused for the account that can add an entry, not for the creator template" (Just (ChangeableBy users 0x116)) (rule (folder (Just (programDataEntries creatorOwner users))))
              `andThen` assertEqual "a template for CREATOR OWNER that only what the folder holds inherits grants nothing by itself" Nothing (rule (folder (Just (installed <> [AllowEntry 0xB 0x10000000 creatorOwner]))))
              `andThen` assertEqual "a CREATOR OWNER entry that applies to the folder is no template" (Just (ChangeableBy creatorOwner 0x6)) (rule (folder (Just (installed <> [AllowEntry 0x0 0x6 creatorOwner]))))
              `andThen` assertEqual "a folder with the list ProgramData passes down to a folder made in it is refused, since Users may create in it" (Just (ChangeableBy users 0x116)) (rule (folder (Just (drop 1 (programDataEntries creatorOwner users)))))
              `andThen` assertEqual "owned by a user" (Just (OwnedBy (Just users))) (rule (DirSecurity (Just users) (Just installed)))
              `andThen` assertEqual "no DACL" (Just NoDacl) (rule (folder Nothing))
              `andThen` assertEqual "an entry of a kind that is not read" (Just UnreadableEntry) (rule (folder (Just (installed <> [UnknownEntry 0x11 0])))),
    runTest "an owner that is an administrator owns a node of the system configuration, an entry that lets an administrator change it is trusted, and no account that is not one is, whatever an entry for OWNER RIGHTS says" $
      withAccounts $ \admin users other ->
        let installed = [AllowEntry 0x0 fullControl localSystemSid, AllowEntry 0x0 fullControl administratorsSid, AllowEntry 0x0 readAndExecute users]
            ownerRights = fromMaybe localSystemSid (sidFromText "S-1-3-4")
            ownerReads = AllowEntry 0 readAndExecute ownerRights
            admins = administratorAccounts [admin]
            file owner = DirSecurity (Just owner) . Just
            folderEntries = [AllowEntry 0x3 fullControl localSystemSid, AllowEntry 0x3 fullControl administratorsSid, AllowEntry 0x3 readAndExecute users]
         in assertEqual "an administrator's file" Nothing (configFileDistrust admins (file admin installed))
              `andThen` assertEqual "the same account where it is found to be no administrator" (Just (OwnedBy (Just admin))) (configFileDistrust noTrustedAccounts (file admin installed))
              `andThen` assertEqual "an administrator's file with an entry that keeps its owner to reading" Nothing (configFileDistrust admins (file admin (installed <> [ownerReads])))
              `andThen` assertEqual "another account's file, whose owner an entry for OWNER RIGHTS limits to reading" (Just (OwnedBy (Just other))) (configFileDistrust admins (file other (installed <> [ownerReads])))
              `andThen` assertEqual "an administrator's folder" Nothing (configFolderDistrust admins (file admin folderEntries))
              `andThen` assertEqual "another account's folder" (Just (OwnedBy (Just other))) (configFolderDistrust admins (file other folderEntries))
              `andThen` assertEqual "a folder above an administrator owns" Nothing (ancestorDistrust admins (file admin folderEntries))
              `andThen` assertEqual "a folder above another account owns" (Just (OwnedBy (Just other))) (ancestorDistrust admins (file other folderEntries))
              `andThen` assertEqual "an entry that lets the administrator who owns it change it passes" Nothing (configFileDistrust admins (file admin (installed <> [AllowEntry 0 0x6 admin])))
              `andThen` assertEqual "an entry that lets another administrator change it passes too, as an administrator who owns it does" Nothing (configFileDistrust (administratorAccounts [admin, other]) (file admin (installed <> [AllowEntry 0 0x6 other])))
              `andThen` assertEqual "an entry that lets an account that is no administrator change it does not" (Just (ChangeableBy other 0x6)) (configFileDistrust admins (file admin (installed <> [AllowEntry 0 0x6 other]))),
    runTest "the system configuration's file is held to a rule for who may change it, and an entry for OWNER RIGHTS stands for its owner alone, where it is a plain allow entry" $
      withBinarySids $ \users _ _ creatorOwner _ _ ->
        let installed = [AllowEntry 0x0 fullControl localSystemSid, AllowEntry 0x0 fullControl administratorsSid, AllowEntry 0x0 readAndExecute users]
            ownerRights = fromMaybe localSystemSid (sidFromText "S-1-3-4")
            file owner = DirSecurity (Just owner) . Just
            rule = configFileDistrust noTrustedAccounts
         in assertEqual "an administrators' file" Nothing (rule (file administratorsSid installed))
              `andThen` assertEqual "who may read the file is no concern of the check, since it was read" Nothing (rule (file administratorsSid [AllowEntry 0 fullControl administratorsSid]))
              `andThen` assertEqual "a user's file" (Just (OwnedBy (Just users))) (rule (file users installed))
              `andThen` assertEqual "owned by no one" (Just (OwnedBy Nothing)) (rule (DirSecurity Nothing (Just installed)))
              `andThen` assertEqual "an entry for OWNER RIGHTS that changes the file is the owner's, so it passes where the owner is one that may own it" Nothing (rule (file administratorsSid (installed <> [AllowEntry 0 0x2 ownerRights])))
              `andThen` assertEqual "an entry for OWNER RIGHTS of a kind that is not a plain allow entry is no owner's" (Just (ChangeableBy ownerRights 0x2)) (rule (file administratorsSid (installed <> [SpecialAllowEntry 0x9 0 0x2 ownerRights Nothing])))
              `andThen` assertEqual "another entry lets another account change it" (Just (ChangeableBy users 0x6)) (rule (file administratorsSid (installed <> [AllowEntry 0 0x6 users])))
              `andThen` assertEqual "an entry that only what a folder holds inherits is no entry of the file's" Nothing (rule (file administratorsSid (installed <> [AllowEntry 0xB 0x6 users])))
              `andThen` assertEqual "a list that lets Users create in a folder lets them write a file there" (Just (ChangeableBy users 0x116)) (rule (file administratorsSid (programDataEntries creatorOwner users)))
              `andThen` assertEqual "no DACL" (Just NoDacl) (rule (DirSecurity (Just administratorsSid) Nothing))
              `andThen` assertEqual "an entry of a kind that is not read" (Just UnreadableEntry) (rule (file administratorsSid (installed <> [UnknownEntry 0x11 0]))),
    runTest "a folder above the system configuration is trusted unless an account other than SYSTEM, Administrators and TrustedInstaller can replace what it holds" $
      withBinarySids $ \users authenticated everyone creatorOwner _ _ ->
        let above = DirSecurity (Just localSystemSid)
         in assertEqual "ProgramData, where Users may create and nothing more" Nothing (ancestorDistrust noTrustedAccounts (above (Just (programDataEntries creatorOwner users))))
              `andThen` assertEqual "ProgramData owned by TrustedInstaller" Nothing (ancestorDistrust noTrustedAccounts (DirSecurity (Just trustedInstallerSid) (Just (programDataEntries creatorOwner users))))
              `andThen` assertEqual "Users may delete its entries" (Just (ChangeableBy users 0x40)) (ancestorDistrust noTrustedAccounts (above (Just (programDataEntries creatorOwner users <> [AllowEntry 0 0x40 users]))))
              `andThen` assertEqual "Users may delete it" (Just (ChangeableBy users 0x10000)) (ancestorDistrust noTrustedAccounts (above (Just (programDataEntries creatorOwner users <> [AllowEntry 0 0x10000 users]))))
              `andThen` assertEqual "Users may write its list" (Just (ChangeableBy users 0x40000)) (ancestorDistrust noTrustedAccounts (above (Just (programDataEntries creatorOwner users <> [AllowEntry 0 0x40000 users]))))
              `andThen` assertEqual "Users may take it" (Just (ChangeableBy users 0x80000)) (ancestorDistrust noTrustedAccounts (above (Just (programDataEntries creatorOwner users <> [AllowEntry 0 0x80000 users]))))
              `andThen` assertEqual "Authenticated Users may modify it, which includes deleting it" (Just (ChangeableBy authenticated 0x10000)) (ancestorDistrust noTrustedAccounts (above (Just [AllowEntry 0x3 modify authenticated])))
              `andThen` assertEqual "Everyone has every right to it" (Just (ChangeableBy everyone 0x10000000)) (ancestorDistrust noTrustedAccounts (above (Just [AllowEntry 0 0x10000000 everyone])))
              `andThen` assertEqual "a right that only what it holds inherits is none here" Nothing (ancestorDistrust noTrustedAccounts (above (Just [AllowEntry 0xB 0x10000000 users])))
              `andThen` assertEqual "owned by a user" (Just (OwnedBy (Just users))) (ancestorDistrust noTrustedAccounts (DirSecurity (Just users) (Just (programDataEntries creatorOwner users))))
              `andThen` assertEqual "no DACL" (Just NoDacl) (ancestorDistrust noTrustedAccounts (above Nothing))
              `andThen` assertEqual "an entry of a kind that is not read" (Just UnreadableEntry) (ancestorDistrust noTrustedAccounts (above (Just [UnknownEntry 0x11 0]))),
    runTest "a refusal of the system configuration names the node, the account that may change it, and the advice that fits the node" $
      withBinarySids $ \users _ _ _ _ _ ->
        let file = "C:\\ProgramData\\nix\\nix.conf"
            changeable = WayDistrust (ChangeableBy users 0x6)
            says = wayMessage SystemConfigFile file
            owners = "SYSTEM, Administrators, TrustedInstaller or a member of Administrators"
         in assertEqual
              "the folder install makes: it is replaced, since an account that held it open keeps its access"
              "C:\\ProgramData\\nix lets S-1-5-32-545 change it, granting FILE_WRITE_DATA, FILE_APPEND_DATA, so C:\\ProgramData\\nix\\nix.conf cannot be trusted as the system configuration the service reads; move the folder away, make it again (nova-nix daemon install makes %ProgramData%\\nix), and write nix.conf anew in it or copy the settings into a new file there; a file moved in keeps the owner and access list it had"
              (says (WayFolder MadeByInstall "C:\\ProgramData\\nix") changeable)
              `andThen` assertEqual
                "another folder, which install does not make: what must be true of its list"
                "D:\\conf lets S-1-5-32-545 change it, granting FILE_WRITE_DATA, FILE_APPEND_DATA, so C:\\ProgramData\\nix\\nix.conf cannot be trusted as the system configuration the service reads; replace the folder: make a new one that only administrators can change, write nix.conf anew in it, and point NIX_CONF_DIR at it"
                (says (WayFolder MadeElsewhere "D:\\conf") changeable)
              `andThen` assertEqual
                "another folder with an owner that may not own it: replaced as well, never given an owner, since a handle kept to it survives"
                ("D:\\conf belongs to S-1-5-32-545, not to " <> owners <> ", so C:\\ProgramData\\nix\\nix.conf cannot be trusted as the system configuration the service reads; replace the folder: make a new one that only administrators can change, write nix.conf anew in it, and point NIX_CONF_DIR at it")
                (says (WayFolder MadeElsewhere "D:\\conf") (WayDistrust (OwnedBy (Just users))))
              `andThen` assertEqual
                "a folder an include is in: replaced, and the include is pointed at the new one"
                "D:\\conf lets S-1-5-32-545 change it, granting FILE_WRITE_DATA, FILE_APPEND_DATA, so D:\\conf\\extra.conf cannot be trusted as part of the system configuration the service reads; replace the folder: make a new one that only administrators can change, write the included file anew in it, and point the include at it"
                (wayMessage IncludedConfigFile "D:\\conf\\extra.conf" (WayFolder MadeElsewhere "D:\\conf") changeable)
              `andThen` assertEqual
                "a folder above: only what it holds is at stake"
                ("C:\\ProgramData lets S-1-5-32-545 change it, granting FILE_WRITE_DATA, FILE_APPEND_DATA, so C:\\ProgramData\\nix\\nix.conf cannot be trusted as the system configuration the service reads; fix its access list so that no account but " <> owners <> " can replace what it holds")
                (says (WayAbove "C:\\ProgramData") changeable)
              `andThen` assertEqual
                "a folder above with an owner that may not own it: its owner is changed"
                ("C:\\ProgramData belongs to S-1-5-32-545, not to " <> owners <> ", so C:\\ProgramData\\nix\\nix.conf cannot be trusted as the system configuration the service reads; change its owner to " <> owners)
                (says (WayAbove "C:\\ProgramData") (WayDistrust (OwnedBy (Just users))))
              `andThen` assertEqual
                "a folder above whose owner could not be found out: its owner is changed too"
                ("C:\\ProgramData belongs to S-1-5-32-545, and whether that account is a member of Administrators could not be found out (the lookup failed), so it is not known to be " <> owners <> ", so C:\\ProgramData\\nix\\nix.conf cannot be trusted as the system configuration the service reads; change its owner to " <> owners)
                (says (WayAbove "C:\\ProgramData") (WayDistrust (OwnerUnverified users "the lookup failed")))
              `andThen` assertEqual
                "a drive the system does not report as fixed"
                "D:\\ is on a drive the system does not report as fixed, so C:\\ProgramData\\nix\\nix.conf cannot be trusted as the system configuration the service reads; keep the system configuration on a fixed drive"
                (says (WayAbove "D:\\") WayNotLocal)
              `andThen` assertEqual
                "the file: it is replaced"
                ("C:\\ProgramData\\nix\\nix.conf belongs to S-1-5-32-545, not to " <> owners <> ", so C:\\ProgramData\\nix\\nix.conf cannot be trusted as the system configuration the service reads; replace it: read it, delete it, and write the settings in a new file as an administrator")
                (says (WayFile file) (WayDistrust (OwnedBy (Just users))))
              `andThen` assertEqual
                "a file with several names"
                "C:\\ProgramData\\nix\\nix.conf has 2 names, and its access list is the file's whichever name opens it, so an account that can change another folder may reach it, so C:\\ProgramData\\nix\\nix.conf cannot be trusted as the system configuration the service reads; replace it: read it, delete it, and write the settings in a new file as an administrator"
                (says (WayFile file) (WayNames 2))
              `andThen` assertEqual
                "a link is no thing to fix the list of"
                "C:\\ProgramData\\nix is a link, which is not followed, so C:\\ProgramData\\nix\\nix.conf cannot be trusted as the system configuration the service reads; keep the system configuration in the folder or file itself, with no link on the way"
                (says (WayFolder MadeByInstall "C:\\ProgramData\\nix") WayLink)
              `andThen` assertEqual
                "a file another process holds open"
                "C:\\ProgramData\\nix\\nix.conf cannot be read, since another process holds it open, so C:\\ProgramData\\nix\\nix.conf cannot be trusted as the system configuration the service reads; close what holds it open, and start the service again"
                (says (WayFile file) WayBusy)
              `andThen` assertEqual
                "a file the account that looks may not open"
                "C:\\ProgramData\\nix\\nix.conf cannot be opened to read its owner and access list, as access to it is denied, so C:\\ProgramData\\nix\\nix.conf cannot be trusted as the system configuration the service reads; let the account the service runs as read its owner and access list"
                (says (WayFile file) WayDenied)
              `andThen` assertEqual
                "an included file"
                "D:\\conf\\extra.conf is not there, so D:\\conf\\extra.conf cannot be trusted as part of the system configuration the service reads; start the service again once the system configuration is where it is read from"
                (wayMessage IncludedConfigFile "D:\\conf\\extra.conf" (WayFile "D:\\conf\\extra.conf") WayGone),
    runTest "the nodes on the way to the system configuration file are each folder above, the folder, and the file, the drive's root among those above, and the folder install makes is told from another by its path without regard to case, and a root that is no drive has no way" $
      assertEqual "a file in ProgramData's nix" (Just [WayAbove "C:\\", WayAbove "C:\\ProgramData", WayFolder MadeElsewhere "C:\\ProgramData\\nix", WayFile "C:\\ProgramData\\nix\\nix.conf"]) (configWay Nothing "C:\\ProgramData\\nix\\nix.conf")
        `andThen` assertEqual "the folder install makes, however it is spelled" (Just [WayAbove "C:\\", WayAbove "C:\\ProgramData", WayFolder MadeByInstall "C:\\ProgramData\\nix", WayFile "C:\\ProgramData\\nix\\nix.conf"]) (configWay (Just "c:\\programdata\\NIX") "C:\\ProgramData\\nix\\nix.conf")
        `andThen` assertEqual "another folder is not the one install makes" (Just [WayAbove "C:\\", WayAbove "C:\\ProgramData", WayFolder MadeElsewhere "C:\\ProgramData\\nix", WayFile "C:\\ProgramData\\nix\\nix.conf"]) (configWay (Just "C:\\ProgramData\\other") "C:\\ProgramData\\nix\\nix.conf")
        `andThen` assertEqual "a file directly in a drive's root has the root for its folder" (Just [WayFolder MadeElsewhere "D:\\", WayFile "D:\\nix.conf"]) (configWay Nothing "D:\\nix.conf")
        `andThen` assertEqual "a drive's root is no file" Nothing (configWay Nothing "C:\\")
        `andThen` assertEqual "a path with no drive has no way" Nothing (configWay Nothing "ProgramData\\nix\\nix.conf")
        `andThen` assertEqual "a network share, which the walk does not open" Nothing (configWay Nothing "\\\\server\\share\\conf\\nix.conf")
        `andThen` assertEqual "a network share by its forward slashes" Nothing (configWay Nothing "//server/share/conf/nix.conf")
        `andThen` assertEqual "a drive under the prefix for a long path" Nothing (configWay Nothing "\\\\?\\C:\\x\\nix.conf")
        `andThen` assertEqual "a drive under the prefix for a device" Nothing (configWay Nothing "\\\\.\\C:\\x\\nix.conf")
        `andThen` assertEqual "a drive's current folder" Nothing (configWay Nothing "C:nix.conf"),
    runTestM "each node on the way is inside the one before it, and the last is the file" $
      property $
        QC.forAll ((,) <$> QC.elements ["C:\\", "D:\\"] <*> QC.listOf1 (QC.elements ["nix", "ProgramData", "a b", "conf.d"])) $ \(root, names) ->
          let file = foldl (Windows.</>) root names
              paths = maybe [] (map wayPath) (configWay Nothing file)
           in QC.conjoin
                [ QC.counterexample "the file is last" (listToMaybe (reverse paths) QC.=== Just file),
                  QC.counterexample "the root and each name make a node" (length paths QC.=== length names + 1),
                  QC.counterexample "each node is inside the one before it" (and (zipWith (\outer inner -> take (length outer) inner == outer) paths (drop 1 paths)) QC.=== True)
                ],
    runTest "a node of the way is refused for a link, a file where a folder is needed, a file with several names, and the rule that holds it, and no node is refused for being open to read" $
      withBinarySids $ \users _ _ _ _ _ ->
        let installed = DirSecurity (Just administratorsSid) (Just [AllowEntry 0x3 fullControl localSystemSid, AllowEntry 0x3 fullControl administratorsSid, AllowEntry 0x3 readAndExecute users])
            tradable = DirSecurity (Just localSystemSid) (Just [AllowEntry 0x3 fullControl localSystemSid, AllowEntry 0x2 0x116 users])
            deletable = DirSecurity (Just localSystemSid) (Just [AllowEntry 0x3 fullControl localSystemSid, AllowEntry 0x0 0x10000 users])
            folderAttributes = 0x10
            linkAttributes = 0x410
            problem node attributes names security = nodeProblem noTrustedAccounts node (NodeShown attributes names security)
            folder = WayFolder MadeByInstall "f"
         in assertEqual "a folder as an install leaves it" Nothing (problem folder folderAttributes 1 (Just installed))
              `andThen` assertEqual "a link is refused whatever its list says" (Just WayLink) (problem folder linkAttributes 1 (Just installed))
              `andThen` assertEqual "a link to a file, too" (Just WayLink) (problem (WayFile "f") 0x420 1 (Just installed))
              `andThen` assertEqual "a file where a folder is needed" (Just WayNotFolder) (problem (WayAbove "f") 0x20 1 (Just installed))
              `andThen` assertEqual "a file is no folder" Nothing (problem (WayFile "f") 0x20 1 (Just installed))
              `andThen` assertEqual "a directory in the place of the file is left to the caller to name" Nothing (problem (WayFile "f") 0x10 1 (Just tradable))
              `andThen` assertEqual "a file with two names is refused, whatever its list says" (Just (WayNames 2)) (problem (WayFile "f") 0x20 2 (Just installed))
              `andThen` assertEqual "a folder's names are no concern" Nothing (problem folder folderAttributes 3 (Just installed))
              `andThen` assertEqual "a descriptor that is not read" (Just (WayDistrust UnreadableDescriptor)) (problem folder folderAttributes 1 Nothing)
              `andThen` assertEqual "a folder above may let Users create in it" Nothing (problem (WayAbove "f") folderAttributes 1 (Just tradable))
              `andThen` assertEqual "the folder that holds the file may not" (Just (WayDistrust (ChangeableBy users 0x116))) (problem folder folderAttributes 1 (Just tradable))
              `andThen` assertEqual "a drive's root may grant the right to delete it, which a root cannot be" Nothing (problem (WayAbove "C:\\") folderAttributes 1 (Just deletable))
              `andThen` assertEqual "a folder above it may not" (Just (WayDistrust (ChangeableBy users 0x10000))) (problem (WayAbove "C:\\ProgramData") folderAttributes 1 (Just deletable))
              `andThen` assertEqual "a reparse point that names no other place is the folder itself" Nothing (problem folder (reparseAsLink NodeIsNoLink linkAttributes) 1 (Just installed))
              `andThen` assertEqual "a link keeps the bit that makes it one" (Just WayLink) (problem folder (reparseAsLink NodeIsLink linkAttributes) 1 (Just installed))
              `andThen` assertEqual "a node without the bit has none made" 0x10 (reparseAsLink NodeIsNoLink folderAttributes),
    runTest "a path of the system configuration is walked as the absolute path of a drive in one spelling, and refused by its text where it names no such place" $
      assertEqual "a path as it is" (Right "C:\\ProgramData\\nix\\nix.conf") (walkableConfigPath "C:\\ProgramData\\nix\\nix.conf")
        `andThen` assertEqual "forward slashes, empty and dot parts" (Right "c:\\ProgramData\\nix\\nix.conf") (walkableConfigPath "c:/ProgramData//nix/./nix.conf")
        `andThen` assertEqual "the extended prefix" (Right "C:\\a\\b") (walkableConfigPath "\\\\?\\C:\\a\\b")
        `andThen` assertEqual "a part that goes up is resolved before anything is opened" (Right "C:\\b\\nix.conf") (walkableConfigPath "C:\\a\\..\\b\\nix.conf")
        `andThen` assertEqual "a part that goes up past the root stays at the root" (Right "C:\\a") (walkableConfigPath "C:\\..\\a")
        `andThen` assertEqual "a share" True (isLeft (walkableConfigPath "\\\\server\\share\\conf\\nix.conf"))
        `andThen` assertEqual "a share by the extended prefix" True (isLeft (walkableConfigPath "\\\\?\\UNC\\server\\share\\nix.conf"))
        `andThen` assertEqual "a device path" True (isLeft (walkableConfigPath "\\\\.\\C:\\nix.conf"))
        `andThen` assertEqual "a path with no drive" True (isLeft (walkableConfigPath "ProgramData\\nix\\nix.conf"))
        `andThen` assertEqual "a path of the drive's current folder" True (isLeft (walkableConfigPath "C:nix.conf"))
        `andThen` assertEqual "a rooted path with no drive" True (isLeft (walkableConfigPath "\\nix\\nix.conf"))
        `andThen` assertEqual "a part that ends in a dot, which Windows would drop" True (isLeft (walkableConfigPath "C:\\a.\\nix.conf"))
        `andThen` assertEqual "a part that ends in a space" True (isLeft (walkableConfigPath "C:\\a \\nix.conf"))
        `andThen` assertEqual "a part with a colon, which names a stream" True (isLeft (walkableConfigPath "C:\\a\\nix.conf:stream"))
        `andThen` assertEqual "a part with a wildcard" True (isLeft (walkableConfigPath "C:\\a*\\nix.conf")),
    runTestM "a path that is walkable is its own walkable form" $
      property $
        QC.forAll ((,) <$> QC.elements ["C:\\", "d:/", "\\\\?\\E:\\"] <*> QC.listOf1 (QC.elements ["nix", "ProgramData", "a b", "..", ".", "", "conf.d"])) $ \(root, parts) ->
          case walkableConfigPath (root <> intercalate "\\" parts) of
            Left _ -> QC.property True
            Right walked -> QC.counterexample walked (walkableConfigPath walked QC.=== Right walked),
    runTest "an account a rule would refuse is asked about once, and what the lookup says decides whether it is trusted" $
      withAccounts $ \admin users other ->
        let asking standings sid = Identity (fromMaybe OrdinaryAccount (lookup sid standings))
            installed = [AllowEntry 0x0 fullControl localSystemSid, AllowEntry 0x0 fullControl administratorsSid, AllowEntry 0x0 readAndExecute users]
            ownedBy owner = DirSecurity (Just owner) . Just
            judged standings security =
              let trust = runIdentity (trustFound (asking standings) (`configFileDistrust` security) noTrustedAccounts)
               in (trust, configFileDistrust trust security)
            failedCall = "nn_account_is_administrator failed with Win32 error 1355"
            grantsOther = ownedBy admin (installed <> [AllowEntry 0 0x6 other])
         in assertEqual "an owner found to be an administrator is trusted" Nothing (snd (judged [(admin, AdministratorAccount)] (ownedBy admin installed)))
              `andThen` assertEqual "an owner found to be no administrator is not" (Just (OwnedBy (Just other))) (snd (judged [] (ownedBy other installed)))
              `andThen` assertEqual "an administrator an entry grants the right to change the file is trusted as a grantee, as it is as an owner" Nothing (snd (judged [(admin, AdministratorAccount), (other, AdministratorAccount)] grantsOther))
              `andThen` assertEqual "a grantee found to be no administrator is refused" (Just (ChangeableBy other 0x6)) (snd (judged [(admin, AdministratorAccount)] grantsOther))
              `andThen` assertEqual "each account is asked about once, the last asked first" [(other, OrdinaryAccount), (admin, AdministratorAccount)] (taAsked (fst (judged [(admin, AdministratorAccount)] grantsOther)))
              `andThen` assertEqual "the account that runs a daemon is trusted as owner and as grantee without being asked, where the rule is told it" (Nothing, []) (let trust = TrustedAccounts (Just other) [] in (configFileDistrust trust (ownedBy other (installed <> [AllowEntry 0 0x6 other])), taAsked trust))
              `andThen` assertEqual "an owner Windows cannot say of is refused with what failed" (Just (OwnerUnverified other failedCall)) (snd (judged [(other, UnaskedAccount failedCall)] (ownedBy other installed)))
              `andThen` assertEqual "a grantee Windows cannot say of is refused with what failed, as an owner is" (Just (GranteeUnverified other 0x6 failedCall)) (snd (judged [(admin, AdministratorAccount), (other, UnaskedAccount failedCall)] grantsOther))
              `andThen` assertEqual "and the refusal says what failed, not that the grantee is no administrator" True (("could not be found out (" <> failedCall <> ")") `isInfixOf` distrustMessage "C:\\nix" "C:\\nix\\nix.conf" (GranteeUnverified other 0x6 failedCall) && "lets" `isInfixOf` distrustMessage "C:\\nix" "C:\\nix\\nix.conf" (GranteeUnverified other 0x6 failedCall))
              `andThen` assertEqual "the service's own account is trusted as owner and as grantee, as an install checks for the service" Nothing (configFileDistrust noTrustedAccounts (ownedBy novaNixServiceSid (installed <> [AllowEntry 0 0x6 novaNixServiceSid])))
              `andThen` assertEqual "and the refusal says what failed, not that the owner is no administrator" True (("could not be found out (" <> failedCall <> ")") `isInfixOf` distrustMessage "C:\\nix" "C:\\nix\\nix.conf" (OwnerUnverified other failedCall)),
    runTest "a daemon's check starts by trusting the account it runs as, and an install's trusts none, whichever account runs it" $
      withAccounts $ \user users other ->
        let accounts = [user, users, other]
         in assertEqual "a daemon" [TrustedAccounts (Just account) [] | account <- accounts] (map (startingTrust ForDaemon) accounts)
              `andThen` assertEqual "an install" (map (const noTrustedAccounts) accounts) (map (startingTrust ForInstall) accounts),
    runTest "an install keeps a file only where it has one name and passes the file rule, and a folder only where it passes the folder rule and holds no entry another account owns, and says to replace what it does not keep" $
      withAccounts $ \installer users other ->
        let held = DirSecurity (Just administratorsSid) (Just [AllowEntry 0x0 fullControl administratorsSid, AllowEntry 0x0 readAndExecute users])
            found security names neighbours = ConfigFound security names neighbours noTrustedAccounts
            foundBy admins security names neighbours = ConfigFound security names neighbours (administratorAccounts admins)
            ownerRights = fromMaybe localSystemSid (sidFromText "S-1-3-4")
            file = ConfigFile "C:\\ProgramData\\nix\\nix.conf"
            folder = ConfigFolder "C:\\ProgramData\\nix"
            refusals node = length . configNodeRefusals node
            said node = unwords . configNodeRefusals node
         in assertEqual "a file of Administrators that only they and SYSTEM can change" 0 (refusals file (found held 1 []))
              `andThen` assertEqual "a file whose owner is the installing account, which is no administrator the lookup found" 1 (refusals file (found (DirSecurity (Just installer) (dsDacl held)) 1 []))
              `andThen` assertEqual "and where the lookup found it to be one" 0 (refusals file (foundBy [installer] (DirSecurity (Just installer) (dsDacl held)) 1 []))
              `andThen` assertEqual "a file another account owns, whatever an entry for OWNER RIGHTS says" 1 (refusals file (found (DirSecurity (Just other) (Just [AllowEntry 0x0 fullControl administratorsSid, AllowEntry 0x0 readAndExecute users, AllowEntry 0x0 readAndExecute ownerRights])) 1 []))
              `andThen` assertEqual "a file that Users may change, though Administrators own it" 1 (refusals file (found (DirSecurity (Just administratorsSid) (Just [AllowEntry 0x0 modify users])) 1 []))
              `andThen` assertEqual "a file with two names" 1 (refusals file (found held 2 []))
              `andThen` assertEqual "a file with two names that is also another's" 2 (refusals file (found (DirSecurity (Just other) (dsDacl held)) 2 []))
              `andThen` assertEqual "a file is replaced, never given an owner or a list" True ("replace it: read it, delete it, and write the settings in a new file as an administrator" `isInfixOf` said file (found (DirSecurity (Just other) (dsDacl held)) 1 []))
              `andThen` assertEqual "a folder Administrators own, which only they and SYSTEM can add to" 0 (refusals folder (found held 1 []))
              `andThen` assertEqual "a folder an administrator owns" 0 (refusals folder (foundBy [installer] (DirSecurity (Just installer) (dsDacl held)) 1 []))
              `andThen` assertEqual "a folder the installing account owns where it is found to be no administrator" 1 (refusals folder (found (DirSecurity (Just installer) (dsDacl held)) 1 []))
              `andThen` assertEqual "a folder of a list that lets Users change it" 1 (refusals folder (found (DirSecurity (Just administratorsSid) (Just [AllowEntry 0x3 modify users])) 1 []))
              `andThen` assertEqual "a folder of a list that gives Users the right to change a file made in it" 1 (refusals folder (found (DirSecurity (Just administratorsSid) (Just [AllowEntry 0xB modify users])) 1 []))
              `andThen` assertEqual "a folder another account owns" 1 (refusals folder (found (DirSecurity (Just other) (dsDacl held)) 1 []))
              `andThen` assertEqual "a folder is moved away, never given an owner or a list" True ("move the folder away" `isInfixOf` said folder (found (DirSecurity (Just other) (dsDacl held)) 1 []))
              `andThen` assertEqual "a folder that holds an entry another account owns" 1 (refusals folder (found held 1 [("C:\\ProgramData\\nix\\a.conf", Just other)]))
              `andThen` assertEqual "an entry whose owner could not be read is said so" True ("C:\\ProgramData\\nix\\a.conf, whose owner could not be read," `isInfixOf` said folder (found held 1 [("C:\\ProgramData\\nix\\a.conf", Nothing)]))
              `andThen` assertEqual "entries SYSTEM, TrustedInstaller and the service's own account own" 0 (refusals folder (found held 1 [("a", Just localSystemSid), ("b", Just trustedInstallerSid), ("c", Just novaNixServiceSid)]))
              `andThen` assertEqual "an entry the installing account owns, where the lookup found it to be no administrator" 1 (refusals folder (found held 1 [("a", Just installer)]))
              `andThen` assertEqual "an entry an administrator owns" 0 (refusals folder (foundBy [other] held 1 [("a", Just other)]))
              `andThen` assertEqual "no refusal says to fix an owner or a list of what it replaces" False ("fix its owner" `isInfixOf` (said file (found (DirSecurity (Just other) (dsDacl held)) 2 []) <> said folder (found (DirSecurity (Just other) (dsDacl held)) 1 [("a", Nothing)]))),
    runTest "an entry an install could not open is refused with what to do about it" $
      let file = ConfigFile "C:\\ProgramData\\nix\\nix.conf"
          folder = ConfigFolder "C:\\ProgramData\\nix"
       in assertEqual "a file another process holds open" "C:\\ProgramData\\nix\\nix.conf is held open by another process that does not share it, so it cannot be checked; close what holds it open, and run install again" (unopenedRefusal file HeldOpen)
            `andThen` assertEqual "a folder another process holds open" "C:\\ProgramData\\nix is held open by another process that does not share it, so it cannot be checked; close what holds it open, and run install again" (unopenedRefusal folder HeldOpen)
            `andThen` assertEqual "a file the install may not open is replaced" True ("so it cannot be checked; replace it: read it, delete it" `isInfixOf` unopenedRefusal file AccessDenied)
            `andThen` assertEqual "a folder the install may not open is moved away" True ("as access to it is denied, so it cannot be checked; move the folder away" `isInfixOf` unopenedRefusal folder AccessDenied),
    runTest "the service's own check of a store is made of the node as the handover leaves it" $
      withAccounts $ \user users other ->
        let installer = [AllowEntry 0x3 fullControl user, AllowEntry 0x3 fullControl localSystemSid, AllowEntry 0x3 fullControl administratorsSid, AllowEntry 0x3 readAndExecute users]
         in assertEqual "a root the installer made is trusted once handed over" (Right Nothing) (afterHandover user RootAccess (DirSecurity (Just user) (Just installer)))
              `andThen` assertEqual "a root another account may change is not" (Right (Just (WritableBy other))) (afterHandover user RootAccess (DirSecurity (Just user) (Just (installer <> [AllowEntry 0x3 modify other]))))
              `andThen` assertEqual "a root another account owns is not" (Right (Just (OwnedBy (Just other)))) (afterHandover user RootAccess (DirSecurity (Just other) (Just installer)))
              `andThen` assertEqual "a root already handed over is judged as it is" (Right (Just (WritableBy other))) (afterHandover user RootAccess (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl novaNixServiceSid, AllowEntry 0 modify other]))),
    runTest "a store another administrator keeps is taken from that administrator as from the user who installs, and one another account can change is not" $
      withAccounts $ \user users other ->
        let shared = [AllowEntry 0x3 fullControl localSystemSid, AllowEntry 0x3 fullControl administratorsSid, AllowEntry 0x3 readAndExecute users]
            serviceSees = securityDistrust (StoreAccounts novaNixServiceSid []) RootAccess
            kept = AllowEntry 0x3 fullControl other : shared
            keptRoot = DirSecurity (Just administratorsSid) (Just kept)
            servicesRoot = DirSecurity (Just administratorsSid) (Just (AllowEntry 0x3 fullControl novaNixServiceSid : shared))
            asked standing account = Identity (if account == other then standing else OrdinaryAccount)
            keeping standing = runIdentity . administratorsKeeping (asked standing) user
            taking = alsoFrom [other] (handoverFor ToService user)
         in assertEqual "an administrator an entry lets change it, named once" [other] (keeping AdministratorAccount [keptRoot, keptRoot])
              `andThen` assertEqual "an account that is no administrator" [] (keeping OrdinaryAccount [keptRoot])
              `andThen` assertEqual "an account Windows cannot say of" [] (keeping (UnaskedAccount "no answer") [keptRoot])
              `andThen` assertEqual "an administrator an entry lets only read it" [] (keeping AdministratorAccount [DirSecurity (Just administratorsSid) (Just (AllowEntry 0x3 readAndExecute other : shared))])
              `andThen` assertEqual "the user who installs, whom the handover replaces already, and the service" [] (runIdentity (administratorsKeeping (const (Identity AdministratorAccount)) user [DirSecurity (Just user) (Just (AllowEntry 0x3 fullControl user : AllowEntry 0x3 fullControl novaNixServiceSid : shared))]))
              `andThen` assertEqual "its entry becomes the service's" (Right (Just servicesRoot)) (handoverResult taking OutsideStorePaths keptRoot)
              `andThen` assertEqual "which the service accepts, and does not where the entry stays" (Nothing, Just (WritableBy other)) (serviceSees servicesRoot, serviceSees keptRoot)
              `andThen` assertEqual "a node that administrator owns becomes Administrators'" (Right (Just servicesRoot)) (handoverResult taking OutsideStorePaths keptRoot {dsOwner = Just other})
              `andThen` assertEqual "entries of both leave one for the service" (Right (Just servicesRoot)) (handoverResult taking OutsideStorePaths keptRoot {dsDacl = Just (AllowEntry 0x3 fullControl user : kept)}),
    runTest "handing a store to the service gives the owner and the entries the SDDL writes" $
      withAccounts $ \user _ _ ->
        let toService = handoverFor ToService user
         in assertEqual
              "the user's node"
              (Right (Just (DirSecurity (Just administratorsSid) (Just [AllowEntry 0x3 fullControl novaNixServiceSid]))))
              (handoverResult toService OutsideStorePaths (DirSecurity (Just user) (Just [AllowEntry 0x13 fullControl user])))
              `andThen` assertEqual "a node that names neither account" (Right Nothing) (handoverResult toService OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl administratorsSid]))),
    runTest "a final path loses its extended prefix, and a share is refused" $
      assertEqual "a drive" (Right "C:\\Program Files\\nova-nix\\nova-nix.exe") (plainFinalPath "\\\\?\\C:\\Program Files\\nova-nix\\nova-nix.exe")
        `andThen` assertEqual "already plain" (Right "C:\\nova-nix.exe") (plainFinalPath "C:\\nova-nix.exe")
        `andThen` assertEqual "a share" (Left "is on a network share") (plainFinalPath "\\\\?\\UNC\\server\\share\\nova-nix.exe"),
    runTest "TrustedInstaller's SID is the one Windows gives it" $
      assertEqual "sid" "S-1-5-80-956008885-3418522649-1831038044-1853292631-2271478464" (sidText trustedInstallerSid),
    runTest "handing a store to the service replaces the user's entries and owner, and keeps the rest" $
      withAccounts $ \user users other ->
        let service = sidText novaNixServiceSid
            toService = handoverFor ToService user
            directory = [AllowEntry 0x3 fullControl user, AllowEntry 0x3 fullControl localSystemSid, AllowEntry 0x3 fullControl administratorsSid, AllowEntry 0x3 readAndExecute users]
         in assertEqual
              "a directory the user owns"
              (Right (Just ("O:S-1-5-32-544D:P(A;OICI;0x1f01ff;;;" <> service <> ")(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)(A;OICI;0x1200a9;;;S-1-5-32-545)")))
              (handoverSddl toService OutsideStorePaths (DirSecurity (Just user) (Just directory)))
              `andThen` assertEqual
                "a node Administrators own keeps its owner"
                (Right (Just ("D:P(A;OICI;0x1f01ff;;;" <> service <> ")(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)(A;OICI;0x1200a9;;;S-1-5-32-545)")))
                (handoverSddl toService OutsideStorePaths (DirSecurity (Just administratorsSid) (Just directory)))
              `andThen` assertEqual
                "an entry inherited from the parent is written as the node's own, and a file's carries no flags"
                (Right (Just ("O:S-1-5-32-544D:P(A;OICI;0x1f01ff;;;" <> service <> ")(A;;0x1200a9;;;" <> sidText other <> ")")))
                (handoverSddl toService OutsideStorePaths (DirSecurity (Just user) (Just [AllowEntry 0x13 fullControl user, AllowEntry 0 readAndExecute other])))
              `andThen` assertEqual
                "an owner that is no one else's account is not changed, and the DACL is"
                (Right (Just ("D:P(A;;0x1f01ff;;;" <> service <> ")")))
                (handoverSddl toService OutsideStorePaths (DirSecurity (Just other) (Just [AllowEntry 0 fullControl user])))
              `andThen` assertEqual
                "a node that names neither is left as it is"
                (Right Nothing)
                (handoverSddl toService OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl administratorsSid])))
              `andThen` assertEqual
                "a node already handed over is left as it is"
                (Right Nothing)
                (handoverSddl toService OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl novaNixServiceSid])))
              `andThen` assertEqual
                "an entry the service has already is not repeated"
                (Right (Just ("D:P(A;;0x1f01ff;;;" <> service <> ")(A;;0x1f01ff;;;S-1-5-18)")))
                (handoverSddl toService OutsideStorePaths (DirSecurity (Just localSystemSid) (Just [AllowEntry 0 fullControl user, AllowEntry 0 fullControl novaNixServiceSid, AllowEntry 0 fullControl localSystemSid])))
              `andThen` assertEqual
                "a node with a deny entry that names the user cannot be carried over"
                (Left uncarriable)
                (handoverSddl toService OutsideStorePaths (DirSecurity (Just user) (Just [AllowEntry 0 fullControl user, OtherEntry 0 user])))
              `andThen` assertEqual
                "a node with a deny entry that names neither account is left as it is"
                (Right Nothing)
                (handoverSddl toService OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [OtherEntry 0 localSystemSid, AllowEntry 0 fullControl administratorsSid])))
              `andThen` assertEqual
                "a node the user owns with no DACL cannot be carried over"
                (Left "has no DACL, which lets every account change it")
                (handoverSddl toService OutsideStorePaths (DirSecurity (Just user) Nothing)),
    runTest "handing a store back replaces the service with the user, and the service's nodes become the user's" $
      withAccounts $ \user _ _ ->
        let fromService = handoverFor (FromService endedNothing) user
            userText = sidText user
         in assertEqual
              "a directory the service owns"
              (Right (Just ("O:" <> userText <> "D:P(A;OICI;0x1f01ff;;;" <> userText <> ")(A;OICI;0x1f01ff;;;S-1-5-18)")))
              (handoverSddl fromService OutsideStorePaths (DirSecurity (Just novaNixServiceSid) (Just [AllowEntry 0x3 fullControl novaNixServiceSid, AllowEntry 0x3 fullControl localSystemSid])))
              `andThen` assertEqual
                "a node the user has is left as it is"
                (Right Nothing)
                (handoverSddl fromService OutsideStorePaths (DirSecurity (Just user) (Just [AllowEntry 0 fullControl user])))
              `andThen` assertEqual
                "a node Administrators own keeps its owner"
                (Right (Just ("D:P(A;;0x1f01ff;;;" <> userText <> ")")))
                (handoverSddl fromService OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl novaNixServiceSid]))),
    runTest "handing a store back with the build groups dropped takes their allow entries off each node, whoever owns it, and leaves a node that names neither the service nor a group as it is" $
      withGroupSids $ \user builders fixedOutput ->
        let dropping = handoverFor (FromService endedNothing {endedGroups = [DroppedGroup "nixbld" builders, DroppedGroup "nixfod" fixedOutput]}) user
            userText = sidText user
            administrators = sidText administratorsSid
            service = DirSecurity (Just novaNixServiceSid) (Just [AllowEntry 0x3 fullControl novaNixServiceSid, AllowEntry 0x3 readAndExecute builders, AllowEntry 0x3 readAndExecute fixedOutput])
         in assertEqual
              "a registered directory the service owns: its entries become the user's, and each group's goes"
              (Right (Just ("O:" <> userText <> "D:P(A;OICI;0x1f01ff;;;" <> userText <> ")")))
              (handoverSddl dropping OutsideStorePaths service)
              `andThen` assertEqual
                "a node Administrators own that names a group alone: the entry goes, and the owner stays"
                (Right (Just ("D:P(A;;0x1f01ff;;;" <> administrators <> ")")))
                (handoverSddl dropping OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl administratorsSid, AllowEntry 0 readAndExecute builders])))
              `andThen` assertEqual
                "the same node where no group is dropped is left as it is"
                (Right Nothing)
                (handoverSddl (handoverFor (FromService endedNothing) user) OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl administratorsSid, AllowEntry 0 readAndExecute builders])))
              `andThen` assertEqual
                "a node that names neither is left as it is"
                (Right Nothing)
                (handoverSddl dropping OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl administratorsSid])))
              `andThen` assertEqual
                "a node already handed back is left as it is"
                (Right Nothing)
                (handoverSddl dropping OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl user])))
              `andThen` assertEqual
                "a deny entry that names neither group is left as it is"
                (Right Nothing)
                (handoverSddl dropping OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [OtherEntry 0 localSystemSid, AllowEntry 0 fullControl administratorsSid])))
              `andThen` assertEqual
                "a deny entry that names the service is no more carried than without the groups"
                (Left uncarriable)
                (handoverSddl dropping OutsideStorePaths (DirSecurity (Just novaNixServiceSid) (Just [AllowEntry 0 fullControl novaNixServiceSid, OtherEntry 0 novaNixServiceSid]))),
    runTest "handing a store back refuses a node whose entry that is no plain allow entry may name a group that is dropped, says the group it names and how the entry is removed for its kind, says where an inherited entry is removed, and does not refuse a node whose entry names another account" $
      withGroupSids $ \user builders fixedOutput ->
        let dropping = handoverFor (FromService endedNothing {endedGroups = [DroppedGroup "nixbld" builders, DroppedGroup "nixfod" fixedOutput]}) user
            reasonFor node = fromLeft "" (handoverSddl dropping OutsideStorePaths (DirSecurity (Just administratorsSid) (Just (AllowEntry 0 fullControl administratorsSid : node))))
            general = ["which the uninstall deletes", "remove", "run the uninstall again"]
            refused node = all (`isInfixOf` reasonFor node) general
            says node wording = wording `isInfixOf` reasonFor node
            removedByIcacls node = "icacls /remove:d does" `isInfixOf` reasonFor node
         in assertEqual "an entry that denies the first group" True (refused [OtherEntry 0 builders])
              `andThen` assertEqual "an entry that denies the second" True (refused [OtherEntry 0 fixedOutput])
              `andThen` assertEqual "a compound entry for a group" True (refused [SpecialAllowEntry 0x4 0x0 0x2 builders Nothing])
              `andThen` assertEqual "a compound entry whose second account is a group" True (refused [SpecialAllowEntry 0x4 0x0 0x2 localSystemSid (Just fixedOutput)])
              `andThen` assertEqual "an entry nova-nix cannot read, which may name either" True (refused [UnknownEntry 0x11 0])
              `andThen` assertEqual "an entry that denies another account is no cause" False (refused [OtherEntry 0 localSystemSid])
              `andThen` assertEqual "the refusal is of the node, whichever entry comes first" True (refused [AllowEntry 0 readAndExecute builders, OtherEntry 0 fixedOutput])
              `andThen` assertEqual "the first group is named, and not the second" (True, False) (says [OtherEntry 0 builders] "the group nixbld", says [OtherEntry 0 builders] "nixfod")
              `andThen` assertEqual "the second group is named, and not the first" (True, False) (says [OtherEntry 0 fixedOutput] "the group nixfod", says [OtherEntry 0 fixedOutput] "nixbld")
              `andThen` assertEqual "a compound entry names the group its second account is" (True, False) (says [SpecialAllowEntry 0x4 0x0 0x2 localSystemSid (Just fixedOutput)] "the group nixfod", says [SpecialAllowEntry 0x4 0x0 0x2 localSystemSid (Just fixedOutput)] "nixbld")
              `andThen` assertEqual "an entry nova-nix cannot read may name either, which is said" True (says [UnknownEntry 0x11 0] "may name the group nixbld or nixfod")
              `andThen` assertEqual "icacls /remove:d is said of an entry that denies, which it removes" True (removedByIcacls [OtherEntry 0 builders])
              `andThen` assertEqual "and not of a compound entry, which it leaves where it is" False (removedByIcacls [SpecialAllowEntry 0x4 0x0 0x2 builders Nothing])
              `andThen` assertEqual "and not of an entry nova-nix cannot read" False (removedByIcacls [UnknownEntry 0x11 0])
              `andThen` assertEqual "an inherited entry is to be removed from the directory above that sets it, or the node reset where none does" (True, True) (says [OtherEntry inheritedEntry builders] "from the directory above that sets it", says [OtherEntry inheritedEntry builders] "icacls on this node with /reset")
              `andThen` assertEqual "an inherited entry nova-nix cannot read is said to be inherited" (True, True) (says [UnknownEntry 0x11 inheritedEntry] "is inherited", says [UnknownEntry 0x11 inheritedEntry] "/reset")
              `andThen` assertEqual "an entry that is set here is not said to be inherited, or to be reset" (False, False) (says [OtherEntry 0 builders] "inherited", says [OtherEntry 0 builders] "/reset"),
    runTest "an entry is inherited by its own flag, whatever its type" $
      withGroupSids $ \user _ _ ->
        assertEqual "the flag of each kind of entry" [True, True, True, True, False, False, False] (map entryInherited [AllowEntry inheritedEntry fullControl user, SpecialAllowEntry 0x9 inheritedEntry fullControl user Nothing, OtherEntry inheritedEntry user, UnknownEntry 0x11 inheritedEntry, UnknownEntry 0x11 0, AllowEntry 0 fullControl user, OtherEntry 0 user]),
    runTestM "a handover leaves no entry for the account it replaces, changes nothing when repeated, and keeps the other entries" $
      withAccountList $ \user accounts ->
        property $
          QC.forAll (entriesOf accounts) $ \entries ->
            let toService = handoverEntries (handoverFor ToService user) OutsideStorePaths
                names sid entry = case entry of
                  AllowEntry _ _ named -> named == sid
                  _ -> False
                others = filter (not . names user) entries
             in QC.conjoin
                  [ QC.counterexample "the user remains" (fmap (any (names user)) (toService entries) QC.=== Just False),
                    QC.counterexample "not idempotent" (toService entries QC.=== (toService entries >>= toService)),
                    QC.counterexample "another entry was lost" (fmap (\result -> all (`elem` result) others) (toService entries) QC.=== Just True)
                  ],
    runTest "a handover keeps the first of two entries that are the same once the account is replaced, a SID's hexadecimal digits in either case" $
      withAccounts $ \user users _ -> case traverse sidFromText ["S-1-0xABCDEF012345-1", "S-1-0xabcdef012345-1"] of
        Just [upper, lower] ->
          assertEqual
            "entries"
            (Just [AllowEntry 0x3 fullControl novaNixServiceSid, AllowEntry 0x3 readAndExecute users, AllowEntry 0 readAndExecute upper])
            (handoverEntries (handoverFor ToService user) OutsideStorePaths [AllowEntry 0x3 fullControl user, AllowEntry 0x3 readAndExecute users, AllowEntry 0 readAndExecute upper, AllowEntry 0x3 fullControl novaNixServiceSid, AllowEntry 0 readAndExecute lower])
        _ -> Fail "the SIDs the test names are not SIDs",
    runTest "the handover to the service gives each node of a path in the store the entry of the builds' containers' capability, once and as a registered path has it, a node of a store the service keeps already included, and no node outside the paths; the hand back takes it off every node" $
      withAccounts $ \user users _ ->
        let toService = handoverFor ToService user
            back = handoverFor (FromService endedNothing) user
            service = novaNixServiceSid
            userMade flags = [AllowEntry flags fullControl user, AllowEntry flags readAndExecute users]
            serviceMade flags = [AllowEntry flags fullControl service, AllowEntry flags readAndExecute users]
            capability flags = AllowEntry flags readAndExecute storeCapability
            directoryEntry = "(A;OICI;0x1200a9;;;" <> sidText storeCapability <> ")"
            leafEntry = "(A;;0x1200a9;;;" <> sidText storeCapability <> ")"
            accounts = StoreAccounts service [users]
            written place = either (const "") (fromMaybe "") (handoverSddl toService place (DirSecurity (Just user) (Just (userMade 0x13))))
         in assertEqual "a directory of a path" (Just (serviceMade 0x3 <> [capability 0x3])) (handoverEntries toService (InStorePath ValidDirectory) (userMade 0x13))
              `andThen` assertEqual "a file of a path" (Just (serviceMade 0 <> [capability 0])) (handoverEntries toService (InStorePath ValidLeaf) (userMade 0x10))
              `andThen` assertEqual "a node that has it already is given it once" (Just (serviceMade 0x3 <> [capability 0x3])) (handoverEntries toService (InStorePath ValidDirectory) (userMade 0x3 <> [capability 0x3]))
              `andThen` assertEqual "a node outside the paths" (Just (serviceMade 0x3)) (handoverEntries toService OutsideStorePaths (userMade 0x3))
              `andThen` assertEqual "a node of a path the service keeps already" (Right (Just (DirSecurity (Just service) (Just (serviceMade 0x3 <> [capability 0x3]))))) (handoverResult toService (InStorePath ValidDirectory) (DirSecurity (Just service) (Just (serviceMade 0x3))))
              `andThen` assertEqual "a second install changes nothing of it" (Right Nothing) (handoverResult toService (InStorePath ValidDirectory) (DirSecurity (Just service) (Just (serviceMade 0x3 <> [capability 0x3]))))
              `andThen` assertEqual "a directory's entry is the one a registered directory has" (True, True) (directoryEntry `T.isInfixOf` written (InStorePath ValidDirectory), directoryEntry `T.isInfixOf` validPathSddl accounts ValidDirectory)
              `andThen` assertEqual "a file's entry is the one a registered file has" (True, True) (leafEntry `T.isInfixOf` written (InStorePath ValidLeaf), leafEntry `T.isInfixOf` validPathSddl accounts ValidLeaf)
              `andThen` assertEqual "the hand back takes it off a node of a path" (Just (userMade 0x3)) (handoverEntries back (InStorePath ValidDirectory) (serviceMade 0x3 <> [capability 0x3]))
              `andThen` assertEqual "and off any other node" (Just (userMade 0)) (handoverEntries back OutsideStorePaths (serviceMade 0 <> [capability 0]))
              `andThen` assertEqual "a node that names only it is changed" (Right (Just (DirSecurity (Just user) (Just [AllowEntry 0x3 fullControl user])))) (handoverResult back OutsideStorePaths (DirSecurity (Just user) (Just [AllowEntry 0x3 fullControl user, capability 0x3])))
              `andThen` assertEqual "a node with neither account nor it is left" (Right Nothing) (handoverResult back OutsideStorePaths (DirSecurity (Just user) (Just [AllowEntry 0x3 fullControl user]))),
    runTest "a node is in a path of the store where it is an entry of the store's directory named as a store path, or under one, whatever the case of its path" $
      let layout = HandoverLayout [] "C:\\nix" "C:\\nix\\store"
          path = "C:\\nix\\store\\0123456789abcdfghijklmnpqrsvwxyz-hello"
       in assertEqual "the path" True (inStorePath layout path)
            `andThen` assertEqual "a node under it" True (inStorePath layout (path <> "\\bin\\hello.exe"))
            `andThen` assertEqual "in another case" True (inStorePath layout "c:\\NIX\\Store\\0123456789abcdfghijklmnpqrsvwxyz-hello\\bin")
            `andThen` assertEqual "the state directory" False (inStorePath layout "C:\\nix\\store\\.nova-nix\\db")
            `andThen` assertEqual "a name that is no store path's" False (inStorePath layout "C:\\nix\\store\\leftover")
            `andThen` assertEqual "the store's directory" False (inStorePath layout "C:\\nix\\store")
            `andThen` assertEqual "the root" False (inStorePath layout "C:\\nix"),
    runTestM "a node of a path in the store handed to the service and back is as it was" $
      withAccountList $ \user accounts ->
        property $
          QC.forAll ((,) <$> entriesOf accounts <*> QC.elements [ValidDirectory, ValidLeaf]) $ \(entries, node) ->
            (handoverEntries (handoverFor ToService user) (InStorePath node) entries >>= handoverEntries (handoverFor (FromService endedNothing) user) (InStorePath node)) QC.=== Just entries,
    runTest "a store's directory with the owner and list an install gives it, with or without the entry of the builds' containers' capability, is one an uninstall hands back, and one with any other is not" $
      withAccounts $ \_ users group ->
        let given = storeDirectorySecurity [group]
            capabilityEntry entry = case entry of
              AllowEntry _ _ sid -> sid == storeCapability
              _ -> False
            without = given {dsDacl = filter (not . capabilityEntry) <$> dsDacl given}
            extra = given {dsDacl = (<> [AllowEntry 0 readAndExecute users]) <$> dsDacl given}
         in assertEqual "the list an install gives" True (installedStoreDirectory [group] given)
              `andThen` assertEqual "that list without the capability's entry" True (installedStoreDirectory [group] without)
              `andThen` assertEqual "the capability's entry is there to take" True (without /= given)
              `andThen` assertEqual "a list with another entry" False (installedStoreDirectory [group] extra)
              `andThen` assertEqual "the list of a store with no group" False (installedStoreDirectory [group] (storeDirectorySecurity [])),
    runTestM "a store handed to the service and back is as it was" $
      withAccountList $ \user accounts ->
        property $
          QC.forAll (entriesOf accounts) $ \entries ->
            (handoverEntries (handoverFor ToService user) OutsideStorePaths entries >>= handoverEntries (handoverFor (FromService endedNothing) user) OutsideStorePaths) QC.=== Just entries,
    runTestM "a store handed to the service and back with the build groups dropped is as it was without the entries of the groups, and handing it back again changes nothing" $
      withGroupAccountList $ \user groups accounts ->
        property $
          QC.forAll (entriesOf (accounts <> groups)) $ \entries ->
            let dropping = handoverEntries (handoverFor (FromService endedNothing {endedGroups = zipWith (DroppedGroup . ("group" <>) . show) [1 :: Int ..] groups}) user) OutsideStorePaths
                allowsGroup entry = case entry of
                  AllowEntry _ _ sid -> sid `elem` groups
                  _ -> False
                without = filter (not . allowsGroup) entries
             in QC.conjoin
                  [ QC.counterexample "not as it was without the groups' entries" ((handoverEntries (handoverFor ToService user) OutsideStorePaths entries >>= dropping) QC.=== Just without),
                    QC.counterexample "not idempotent" (dropping entries QC.=== (dropping entries >>= dropping))
                  ],
    runTestM "a hand back that drops groups refuses a node or leaves no entry that may name one of them, whatever kinds of entries the node holds and whoever owns it, and handing the result back again changes nothing" $
      withGroupAccountList $ \user groups accounts ->
        property $
          QC.checkCoverage $
            QC.forAllShow (securityOf (novaNixServiceSid : accounts <> groups) [localSystemSid, administratorsSid]) show $ \security ->
              let handover = handoverFor (FromService endedNothing {endedGroups = zipWith (DroppedGroup . ("group" <>) . show) [1 :: Int ..] groups}) user
                  mayNameGroup entry = any (`entryMayName` entry) groups
                  namingGroup node = any mayNameGroup (fromMaybe [] (dsDacl node))
                  outcome = handoverResult handover OutsideStorePaths security
               in QC.cover 15 (isLeft outcome) "node refused" $
                    QC.cover 15 (isRight outcome) "node handed back" $
                      case outcome of
                        Left _ -> QC.property True
                        Right Nothing -> QC.counterexample "a node left as it is may name a group" (not (namingGroup security))
                        Right (Just result) ->
                          QC.conjoin
                            [ QC.counterexample "an entry that may name a group is left" (not (namingGroup result)),
                              QC.counterexample "handing the result back again changes it" (handoverResult handover OutsideStorePaths result QC.=== Right Nothing)
                            ],
    runTest "a hand back gives the user alone, with no label, what is below the build directories, whoever owns it and whatever its list holds, and nothing of that directory itself, of another or of a handover to the service" $
      withBuildSids $ \user _ logon container ownerRights everyone ->
        let back = handoverFor (FromService builtInBuilds) user
            buildList =
              [ AllowEntry 0x3 fullControl novaNixServiceSid,
                AllowEntry 0x3 fullControl logon,
                AllowEntry 0x3 fullControl container,
                AllowEntry 0x3 readControl ownerRights
              ]
            state = "C:\\nix\\store\\.nova-nix"
            below = inBuildsDirectory state "builds"
            written node owner dacl = handoverSddl back (LeftByBuild node) (DirSecurity (Just owner) dacl)
            directoryForm = Right (Just ("O:" <> sidText user <> "D:P(A;OICI;0x1f01ff;;;" <> sidText user <> ")S:"))
            fileForm = Right (Just ("O:" <> sidText user <> "D:P(A;;0x1f01ff;;;" <> sidText user <> ")S:"))
         in assertEqual "a build directory, with the list an install's slot gives it" directoryForm (written ValidDirectory novaNixServiceSid (Just buildList))
              `andThen` assertEqual "a file" fileForm (written ValidLeaf novaNixServiceSid (Just buildList))
              `andThen` assertEqual "a list with a deny entry" directoryForm (written ValidDirectory novaNixServiceSid (Just (OtherEntry 0 user : buildList)))
              `andThen` assertEqual "no list" fileForm (written ValidLeaf logon Nothing)
              `andThen` assertEqual "a list Everyone may write to" fileForm (written ValidLeaf administratorsSid (Just [AllowEntry 0 fullControl everyone]))
              `andThen` assertEqual "a build directory" True (below (state <> "\\builds\\abc"))
              `andThen` assertEqual "one moved aside, in another case" True (below "c:\\NIX\\Store\\.Nova-Nix\\Builds\\abc.leftover.1\\build")
              `andThen` assertEqual "the directory of build directories itself" False (below (state <> "\\builds"))
              `andThen` assertEqual "a tree of the store moved aside" False (below (state <> "\\leftover\\abc.leftover.1"))
              `andThen` assertEqual "the directory itself is handed over as any node, and keeps its label" (Right (Just ("O:" <> sidText user <> "D:P(A;OICI;0x1f01ff;;;" <> sidText user <> ")"))) (handoverSddl back OutsideStorePaths (DirSecurity (Just novaNixServiceSid) (Just [AllowEntry 0x3 fullControl novaNixServiceSid])))
              `andThen` assertEqual "a handover to the service has no such directory" (EndedBuilds [] [] Nothing) (hoEnded (handoverFor ToService user)),
    runTest "a hand back gives the user alone a node that a build account it deletes owns, passed down where it is a directory in a store path, and leaves another account's node as it is" $
      withBuildSids $ \user account logon _ _ _ ->
        let back = handoverFor (FromService builtInBuilds {endedAccounts = [account]}) user
            owned place = handoverResult back place (DirSecurity (Just account) (Just [AllowEntry 0x3 fullControl logon]))
            alone flags = Right (Just (DirSecurity (Just user) (Just [AllowEntry flags fullControl user])))
         in assertEqual "a directory of an unregistered output" (alone 0x3) (owned (InStorePath ValidDirectory))
              `andThen` assertEqual "a file of one" (alone 0) (owned (InStorePath ValidLeaf))
              `andThen` assertEqual "a node elsewhere" (alone 0) (owned OutsideStorePaths)
              `andThen` assertEqual "another account's node" (Right Nothing) (handoverResult back OutsideStorePaths (DirSecurity (Just administratorsSid) (Just [AllowEntry 0x3 fullControl logon]))),
    runTest "a file a build left that has another name ends with the list a registered path of the user's own store has, whichever name the walk meets first, so that a path in use keeps what Users may read" $
      withBuildSids $ \user account logon _ ownerRights _ ->
        withAccounts $ \_ users _ ->
          let back = handoverFor (FromService builtInBuilds {endedAccounts = [account]}) user
              handed place security = fromMaybe security <$> handoverResult back place security
              registered =
                DirSecurity
                  (Just novaNixServiceSid)
                  (Just [AllowEntry 0 fullControl novaNixServiceSid, AllowEntry 0 fullControl localSystemSid, AllowEntry 0 fullControl administratorsSid, AllowEntry 0 readAndExecute users, AllowEntry 0 readAndExecute storeCapability, AllowEntry 0 readControl ownerRights])
              ownStores = DirSecurity (Just user) (Just [AllowEntry 0 fullControl user, AllowEntry 0 fullControl localSystemSid, AllowEntry 0 fullControl administratorsSid, AllowEntry 0 readAndExecute users, AllowEntry 0 readControl ownerRights])
              built = DirSecurity (Just account) (Just [AllowEntry 0 fullControl logon])
              inBuilds = LeftSharedFile
              inStore = InStorePath ValidLeaf
              bothOrders security = (handed inBuilds security >>= handed inStore, handed inStore security >>= handed inBuilds)
           in assertEqual "a path in use" (Right ownStores, Right ownStores) (bothOrders registered)
                `andThen` assertEqual "a build account's file" (Right ownStores, Right ownStores) (bothOrders built),
    runTestM "whatever the list of a node that a build left holds, the node handed back passes the user's check of a store, and a second hand back changes nothing" $
      withAccountList $ \user accounts ->
        property $
          QC.forAll ((,) <$> securityOf (novaNixServiceSid : accounts) accounts <*> QC.elements [ValidDirectory, ValidLeaf]) $ \(security, node) ->
            let back = handoverFor (FromService builtInBuilds) user
                passes = securityDistrust (StoreAccounts user [])
             in case fromMaybe security <$> handoverResult back (LeftByBuild node) security of
                  Right result ->
                    QC.conjoin
                      [ dsOwner result QC.=== Just user,
                        passes StateAccess result QC.=== Nothing,
                        passes StoreAccess result QC.=== Nothing,
                        handoverResult back (LeftByBuild node) result QC.=== Right Nothing
                      ]
                  Left refusal -> QC.counterexample ("refused: " <> refusal) False
  ]

-- | The checks of the sandbox helper an install makes beside the executable,
-- which read the disk but change nothing of the machine.
helperTests :: [IO Bool]
helperTests =
  [ runTest "the helper an install checks is the one a process that can start a build as another account runs, beside its own executable" $
      assertEqual "the only candidate" [helperBeside "bin"] (helperCandidates CanStartAsAccount "bin" "installed")
        `andThen` assertEqual "in the executable's directory" "bin" (takeDirectory (helperBeside "bin")),
    runTestM "an install is refused where no sandbox helper is beside the executable, and the refusal names where it looked" $
      withScratchDirectory $ \dir -> do
        verdict <- checkServiceHelper (dir </> "nova-nix")
        pure (assertEqual "the refusal names the helper" True (either (T.isInfixOf (T.pack (helperBeside dir))) (const False) verdict)),
    runTestM "a sandbox helper beside the executable gets the verdict the check of an executable gives it, in the check's own words" $
      withScratchDirectory $ \dir -> do
        writeFile (helperBeside dir) ""
        verdict <- checkServiceHelper (dir </> "nova-nix")
        direct <- checkServiceBinary (helperBeside dir)
        pure (assertEqual "the verdict" (either (Left . T.pack) (const (Right ())) direct) verdict)
  ]

-- | Run an action with a directory of its own, which is removed after.
withScratchDirectory :: (FilePath -> IO a) -> IO a
withScratchDirectory action = do
  base <- getTemporaryDirectory
  let dir = base </> "nova-nix-test-service-helper"
  bracket_ (removePathForcibly dir >> createDirectoryIfMissing True dir) (removePathForcibly dir) (action dir)

-- | The refusal where there are no Windows services: the tests of what it
-- says run on every system but Windows, where installing would change the
-- machine.
refusalTests :: [IO Bool]
refusalTests
  | Info.os == windowsOs = []
  | otherwise =
      [ runTestM "installing and removing the service are refused where there are no Windows services" $ do
          installed <- installService "/usr/bin/nova-nix" "/nix/store" defaultPoolSizes Nothing
          removed <- uninstallService Nothing
          pure $
            assertEqual "install" True (refusedForWindows installed)
              `andThen` assertEqual "uninstall" True (refusedForWindows removed),
        runTestM "the checks of an install and of an uninstall refuse as the command does, and so do the changes, so that a dry run is refused as the command is" $ do
          installed <- installService "/usr/bin/nova-nix" "/nix/store" defaultPoolSizes Nothing
          removed <- uninstallService Nothing
          planned <- planInstall "/usr/bin/nova-nix" "/nix/store" defaultPoolSizes Nothing
          unplanned <- planUninstall Nothing
          found <- noStoreHandover
          carried <- either (const (pure Nothing)) (\handover -> Just <$> carryOutInstall (InstallPlan "/usr/bin/nova-nix" "/nix/store" Nothing ServiceNotRunning handover [] (Plan Map.empty [] []) Nothing)) found
          uncarried <- carryOutUninstall (UninstallPlan Nothing ServiceNotRunning Nothing SourceAbsent (Uninstall [] [] (GroupsKept [])) [] Nothing [])
          pure $
            assertEqual "the install's checks" (refusalOf installed) (refusalOf planned)
              `andThen` assertEqual "the uninstall's checks" (refusalOf removed) (refusalOf unplanned)
              `andThen` assertEqual "the install's changes" (Just True) (refusedForWindows <$> carried)
              `andThen` assertEqual "the uninstall's changes" True (refusedForWindows uncarried)
      ]
  where
    refusalOf = either Just (const Nothing)
    refusedForWindows = either (T.isInfixOf "Windows") (const False)
    windowsOs = "mingw32"

-- | The check of the handover back of a store that is not there, which finds
-- no node to rewrite, no directory to make and no entry to give back, and is
-- the same check on every system.
noStoreHandover :: IO (Either String HandoverPlan)
noStoreHandover = checkHandover (FromService endedNothing) "C:\\nova-nix-no-such-root\\store\\.nova-nix"

-- | A test that needs the handover plan of a store that is not there.
withNoHandover :: (HandoverPlan -> TestResult) -> IO TestResult
withNoHandover test = either (assertEqual "the check of a store that is not there" "") test <$> noStoreHandover

-- | What a handover says of a node it cannot carry over.
uncarriable :: String
uncarriable = "carries an access entry of a kind nova-nix cannot carry over, as it carries plain allow entries only"

-- | The command a command line selects, or why it is refused.
command :: [String] -> Either String Command
command args = optCommand <$> parseArgs args

-- | The command a command line selects and the store it names, or why it
-- is refused.
commandAndStore :: [String] -> Either String (Command, Maybe FilePath)
commandAndStore args = (\opts -> (optCommand opts, optStore opts)) <$> parseArgs args

-- | The owner and list of a directory the user made as the access given:
-- owned by the user, whose entries are 'userEntries'.
userMadeSecurity :: Sid -> Sid -> DirAccess -> DirSecurity
userMadeSecurity user users access = DirSecurity (Just user) (Just (userEntries user users access))

-- | What a handover to the service leaves on a directory the user made as the
-- access given, which an install makes in place ('madeDirectorySddl').
leftByHandover :: Sid -> Sid -> DirAccess -> DirSecurity
leftByHandover user users access = either (const made) (fromMaybe made) (handoverResultOf access (handoverFor ToService user) made)
  where
    made = userMadeSecurity user users access

-- | The result of a handover to the service for a directory of the access
-- given: the root's, which also lets Users list it, or any other node's.
handoverResultOf :: DirAccess -> Handover -> DirSecurity -> Either String (Maybe DirSecurity)
handoverResultOf access = case access of
  RootAccess -> rootHandoverResult
  _ -> (`handoverResult` OutsideStorePaths)

-- | The SDDL a handover to the service leaves on a directory of the access
-- given, as 'handoverResultOf' says.
handoverSddlOf :: DirAccess -> Handover -> DirSecurity -> Either String (Maybe T.Text)
handoverSddlOf access = case access of
  RootAccess -> rootHandoverSddl
  _ -> (`handoverSddl` OutsideStorePaths)

-- | The entries a directory has that the user made as the access given, the
-- user in the place of the service: Windows reads them back as these.
userEntries :: Sid -> Sid -> DirAccess -> [AclEntry]
userEntries user users access = [AllowEntry 0x3 fullControl account | account <- [user, localSystemSid, administratorsSid]] <> usersEntry
  where
    usersEntry = case access of
      RootAccess -> [AllowEntry 0 readAndExecute users]
      PoolAccess -> []
      _ -> [AllowEntry 0x3 readAndExecute users]

-- | The rights nova-nix gives the accounts that keep a store, and Users.
fullControl, modify, readAndExecute, readControl :: Word32
fullControl = 0x1F01FF
modify = 0x1301BF
readAndExecute = 0x1200A9
readControl = 0x20000

-- | Why the service would refuse a directory of the access given, if the
-- handover to the service leaves it as 'handoverResultOf' says, where the
-- user is the account the store is handed over from: a node the handover
-- does not change is judged as it is.
afterHandover :: Sid -> DirAccess -> DirSecurity -> Either String (Maybe Distrust)
afterHandover user access security =
  securityDistrust (StoreAccounts novaNixServiceSid []) access . fromMaybe security
    <$> handoverResultOf access (handoverFor ToService user) security

-- | The entries of the list Windows gives ProgramData: SYSTEM and
-- Administrators full control and Users read and execute, passed down, and
-- Users the rights to create files and folders in it, as folders it holds
-- do not, and CREATOR OWNER an inherit-only entry for what is made in it.
programDataEntries :: Sid -> Sid -> [AclEntry]
programDataEntries creatorOwner users =
  [ AllowEntry 0xB 0x10000000 creatorOwner,
    AllowEntry 0x3 fullControl localSystemSid,
    AllowEntry 0x3 fullControl administratorsSid,
    AllowEntry 0x3 readAndExecute users,
    AllowEntry 0x2 0x116 users
  ]

-- | The rights of a modify entry that change a node: writing data, adding
-- a subdirectory, extended attributes and attributes, and deleting it.
modifyChanges :: Word32
modifyChanges = 0x10116

-- | A user's SID, Users', and another account's.
withAccounts :: (Sid -> Sid -> Sid -> TestResult) -> TestResult
withAccounts body = case traverse sidFromText ["S-1-5-21-111-222-333-1001", "S-1-5-32-545", "S-1-5-21-111-222-333-1002"] of
  Just [user, users, other] -> body user users other
  _ -> Fail "the SIDs the test names are not SIDs"

-- | Users', Authenticated Users', Everyone's, CREATOR OWNER's, ALL
-- APPLICATION PACKAGES' and SERVICE's SIDs, which Program Files' list names
-- and a service's token holds.
withBinarySids :: (Sid -> Sid -> Sid -> Sid -> Sid -> Sid -> TestResult) -> TestResult
withBinarySids body = case traverse sidFromText ["S-1-5-32-545", "S-1-5-11", "S-1-1-0", "S-1-3-0", "S-1-15-2-1", "S-1-5-6"] of
  Just [users, authenticated, everyone, creatorOwner, packages, serviceGroup] -> body users authenticated everyone creatorOwner packages serviceGroup
  _ -> Fail "the SIDs the test names are not SIDs"

-- | What an uninstall that deletes no group and no account ends of the
-- builds, with no folder of theirs.
endedNothing :: EndedBuilds
endedNothing = EndedBuilds [] [] Nothing

-- | 'endedNothing' with the directory of build directories.
builtInBuilds :: EndedBuilds
builtInBuilds = EndedBuilds [] [] (Just "builds")

-- | The account of the user and that of a build account, the SIDs of the
-- logon session and the container of a build, and those of OWNER RIGHTS and
-- Everyone.
withBuildSids :: (Sid -> Sid -> Sid -> Sid -> Sid -> Sid -> TestResult) -> TestResult
withBuildSids body = case traverse sidFromText ["S-1-5-21-111-222-333-1001", "S-1-5-21-111-222-333-1003", "S-1-5-5-0-4242", "S-1-15-2-1-2-3-4-5-6-7", "S-1-3-4", "S-1-1-0"] of
  Just [user, account, logon, container, ownerRights, everyone] -> body user account logon container ownerRights everyone
  _ -> Fail "the SIDs the test names are not SIDs"

-- | @INHERITED_ACE@ (winnt.h) as an entry's flags: the entry came from the
-- node's parent.
inheritedEntry :: Word8
inheritedEntry = 0x10

-- | A user's SID and the accounts a store's entries name, the user among
-- them.
withAccountList :: (Sid -> [Sid] -> IO TestResult) -> IO TestResult
withAccountList body = case traverse sidFromText ["S-1-5-21-111-222-333-1001", "S-1-5-32-545", "S-1-5-21-111-222-333-1002"] of
  Just (user : rest) -> body user (user : localSystemSid : administratorsSid : rest)
  _ -> pure (Fail "the SIDs the test names are not SIDs")

-- | The account of the user and the two build groups' SIDs, which are the
-- ordinary and the fixed-output pools' in these tests.
withGroupSids :: (Sid -> Sid -> Sid -> TestResult) -> TestResult
withGroupSids body = case traverse sidFromText ["S-1-5-21-111-222-333-1001", "S-1-5-21-111-222-333-999", "S-1-5-21-111-222-333-998"] of
  Just [user, builders, fixedOutput] -> body user builders fixedOutput
  _ -> Fail "the SIDs the test names are not SIDs"

-- | The user's account, the two build groups' SIDs, and accounts a store's
-- entries may name, the user among them.
withGroupAccountList :: (Sid -> [Sid] -> [Sid] -> IO TestResult) -> IO TestResult
withGroupAccountList body = case traverse sidFromText ["S-1-5-21-111-222-333-1001", "S-1-5-21-111-222-333-999", "S-1-5-21-111-222-333-998"] of
  Just [user, builders, fixedOutput] -> body user [builders, fixedOutput] [user, localSystemSid, administratorsSid]
  _ -> pure (Fail "the SIDs the test names are not SIDs")

-- | A DACL of allow entries over the accounts, none repeated, none
-- inherited.
entriesOf :: [Sid] -> QC.Gen [AclEntry]
entriesOf accounts = nub <$> QC.listOf (AllowEntry <$> QC.elements [0, 0x3] <*> QC.elements [fullControl, readAndExecute, readControl] <*> QC.elements accounts)

-- | A DACL of plain allow entries over the accounts, of any inheritance,
-- and of entries of the kinds a handover cannot carry (compound, deny, audit
-- and alarm entries) over the other accounts given, none repeated.
mixedEntriesOf :: [Sid] -> [Sid] -> QC.Gen [AclEntry]
mixedEntriesOf accounts others = nub <$> QC.listOf entry
  where
    entry =
      QC.frequency
        [ (6, AllowEntry <$> QC.elements [0, 0x3, 0xB, 0x10, 0x13] <*> QC.elements [fullControl, readAndExecute, readControl] <*> QC.elements accounts),
          (2, SpecialAllowEntry <$> QC.elements [0x4, 0x5] <*> QC.elements [0, 0x3] <*> QC.elements [fullControl, readAndExecute] <*> QC.elements others <*> QC.oneof [pure Nothing, Just <$> QC.elements others]),
          (2, OtherEntry <$> QC.elements [0, 0x13] <*> QC.elements others)
        ]

-- | An owner among the accounts, or none, and a DACL or none: one of
-- 'mixedEntriesOf' whose entries of other kinds name accounts a handover
-- may carry them for, one whose entries of other kinds name any account,
-- and one that holds an entry nova-nix cannot read, which may name any.
securityOf :: [Sid] -> [Sid] -> QC.Gen DirSecurity
securityOf accounts others = DirSecurity <$> QC.elements (Nothing : map Just accounts) <*> QC.frequency [(1, pure Nothing), (3, Just <$> mixedEntriesOf accounts others), (3, Just <$> mixedEntriesOf accounts accounts), (1, Just . (UnknownEntry 0x11 0 :) <$> mixedEntriesOf accounts others)]

-- | A string of the characters given.
stringOf :: [Char] -> QC.Gen String
stringOf = QC.listOf . QC.elements

-- | What an argument of a command line may hold: the blanks, quotes and
-- backslashes the quoting is about.
commandCharacters :: [Char]
commandCharacters = ['a', 'b', ' ', '\t', '"', '\\', '-']

-- | What a directory's name may hold in a generated path: no separator, no
-- colon and no dot.
nameCharacters :: [Char]
nameCharacters = ['a', 'Z', '0', ' ', '-', '_', '~']

-- | What a path may hold, quotes aside.
pathCharacters :: [Char]
pathCharacters = ['a', 'Z', ' ', '\\', ':', '.', '-', '_']

-- | The separator Windows takes beside its own, in place of its own.
slash :: Char -> Char
slash char
  | char == '\\' = '/'
  | otherwise = char
