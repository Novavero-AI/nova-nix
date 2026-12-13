-- | Tests of what installing the daemon's service computes
-- ("Nix.Daemon.ServiceInstall"): the command line the service is
-- registered with and its reading back, the account swap that hands a
-- store to the service and back ("Nix.Store.Access"), the arguments of
-- @daemon install@ and @daemon uninstall@, and the refusal on a system with
-- no Windows services.  What those do to a machine, the registration, the
-- store's access lists and the removal, is checked by CI's step that
-- installs the service.
module Test.DaemonServiceInstall
  ( testDaemonServiceInstall,
  )
where

import Data.Char (toUpper)
import Data.List (intercalate, nub)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Word (Word32, Word64)
import Nix.Cli.Args (CliOpts (..), Command (..), parseArgs)
import Nix.Daemon.BuildAccounts (defaultSlotCount)
import Nix.Daemon.Listen (TrustOverride (..))
import Nix.Daemon.ServiceInstall (commandLineRefusal, installService, installedStore, quoteArgument, sameDirectory, serviceAccount, serviceCommandLine, splitCommandLine, uninstallService)
import Nix.Store.Access (AclEntry (..), DirAccess (..), DirSecurity (..), Distrust (..), HandoverDirection (..), HandoverLayout (..), Sid, StoreAccounts (..), administratorsSid, binaryDistrust, distrustMessage, handoverEntries, handoverFor, handoverLayout, handoverResult, handoverSddl, handoverUserRefusal, linkedInside, localSystemSid, novaNixServiceSid, plainFinalPath, rootForeignEntry, securityDistrust, sidFromText, sidText, trustedInstallerSid)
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
  sequence (pureTests <> refusalTests)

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
      assertEqual "install" (Right (CmdDaemonInstall Nothing)) (command ["daemon", "install"])
        `andThen` assertEqual "uninstall" (Right CmdDaemonUninstall) (command ["daemon", "uninstall"])
        `andThen` assertEqual "install takes --store" (Right (Just "D:\\nix\\store")) (optStore <$> parseArgs ["daemon", "install", "--store", "D:\\nix\\store"])
        `andThen` assertEqual "install takes --store before the command" (Right (Just "S")) (optStore <$> parseArgs ["--store", "S", "daemon", "install"])
        `andThen` assertEqual "install needs a value for --store" (Left "--store requires a value") (command ["daemon", "install", "--store"])
        `andThen` assertEqual "install takes the number of build accounts as it is written" (Right (CmdDaemonInstall (Just "8"))) (command ["daemon", "install", "--build-accounts", "8"])
        `andThen` assertEqual "install takes a number that is out of range, which the command refuses" (Right (CmdDaemonInstall (Just "0"))) (command ["daemon", "install", "--build-accounts", "0"])
        `andThen` assertEqual "install takes the number, then the store" (Right (CmdDaemonInstall (Just "2"), Just "S")) (commandAndStore ["daemon", "install", "--build-accounts", "2", "--store", "S"])
        `andThen` assertEqual "install takes the store, then the number" (Right (CmdDaemonInstall (Just "2"), Just "S")) (commandAndStore ["daemon", "install", "--store", "S", "--build-accounts", "2"])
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
            compound = SpecialAllowEntry 0x4 0 fullControl user
            callback = SpecialAllowEntry 0x9 0x3 fullControl other
         in assertEqual "naming the user" (Left uncarriable) (handoverSddl toService (DirSecurity (Just user) (Just [AllowEntry 0 fullControl user, compound])))
              `andThen` assertEqual "only the user, as a callback" (Left uncarriable) (handoverSddl toService (DirSecurity (Just administratorsSid) (Just [SpecialAllowEntry 0x9 0 fullControl user])))
              `andThen` assertEqual "naming another account, beside the user's plain entry" (Left uncarriable) (handoverSddl toService (DirSecurity (Just user) (Just [AllowEntry 0 fullControl user, callback])))
              `andThen` assertEqual "a node naming neither account is left as it is" (Right Nothing) (handoverSddl toService (DirSecurity (Just administratorsSid) (Just [callback, AllowEntry 0 fullControl administratorsSid]))),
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
              `andThen` assertEqual "a deny entry grants nothing" Nothing (binaryDistrust (owned [OtherEntry, AllowEntry 0 readAndExecute users]))
              `andThen` assertEqual "owned by a user" (Just (OwnedBy (Just users))) (binaryDistrust (DirSecurity (Just users) (Just programFiles)))
              `andThen` assertEqual "owned by no one" (Just (OwnedBy Nothing)) (binaryDistrust (DirSecurity Nothing (Just programFiles)))
              `andThen` assertEqual "no DACL" (Just NoDacl) (binaryDistrust (DirSecurity (Just administratorsSid) Nothing))
              `andThen` assertEqual "Authenticated Users may modify it" (Just (ChangeableBy authenticated modifyChanges)) (binaryDistrust (owned (programFiles <> [AllowEntry 0x3 modify authenticated])))
              `andThen` assertEqual "Everyone may append" (Just (ChangeableBy everyone 0x4)) (binaryDistrust (owned (programFiles <> [AllowEntry 0 0x4 everyone])))
              `andThen` assertEqual "Users may write permissions" (Just (ChangeableBy users 0x40000)) (binaryDistrust (owned (programFiles <> [AllowEntry 0 0x40000 users])))
              `andThen` assertEqual "Users may write, as a callback entry" (Just (ChangeableBy users modifyChanges)) (binaryDistrust (owned (programFiles <> [SpecialAllowEntry 0x9 0 modify users])))
              `andThen` assertEqual "an entry of a kind that is not read" (Just UnreadableEntry) (binaryDistrust (owned (programFiles <> [UnknownEntry 0x11])))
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
    runTest "the service's own check of a store is made of the node as the handover leaves it" $
      withAccounts $ \user users other ->
        let installer = [AllowEntry 0x3 fullControl user, AllowEntry 0x3 fullControl localSystemSid, AllowEntry 0x3 fullControl administratorsSid, AllowEntry 0x3 readAndExecute users]
         in assertEqual "a root the installer made is trusted once handed over" (Right Nothing) (afterHandover user ParentAccess (DirSecurity (Just user) (Just installer)))
              `andThen` assertEqual "a root another account may change is not" (Right (Just (WritableBy other))) (afterHandover user ParentAccess (DirSecurity (Just user) (Just (installer <> [AllowEntry 0x3 modify other]))))
              `andThen` assertEqual "a root another account owns is not" (Right (Just (OwnedBy (Just other)))) (afterHandover user ParentAccess (DirSecurity (Just other) (Just installer)))
              `andThen` assertEqual "a root already handed over is judged as it is" (Right (Just (WritableBy other))) (afterHandover user ParentAccess (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl novaNixServiceSid, AllowEntry 0 modify other]))),
    runTest "handing a store to the service gives the owner and the entries the SDDL writes" $
      withAccounts $ \user _ _ ->
        let toService = handoverFor ToService user
         in assertEqual
              "the user's node"
              (Right (Just (DirSecurity (Just administratorsSid) (Just [AllowEntry 0x3 fullControl novaNixServiceSid]))))
              (handoverResult toService (DirSecurity (Just user) (Just [AllowEntry 0x13 fullControl user])))
              `andThen` assertEqual "a node that names neither account" (Right Nothing) (handoverResult toService (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl administratorsSid]))),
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
              (handoverSddl toService (DirSecurity (Just user) (Just directory)))
              `andThen` assertEqual
                "a node Administrators own keeps its owner"
                (Right (Just ("D:P(A;OICI;0x1f01ff;;;" <> service <> ")(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)(A;OICI;0x1200a9;;;S-1-5-32-545)")))
                (handoverSddl toService (DirSecurity (Just administratorsSid) (Just directory)))
              `andThen` assertEqual
                "an entry inherited from the parent is written as the node's own, and a file's carries no flags"
                (Right (Just ("O:S-1-5-32-544D:P(A;OICI;0x1f01ff;;;" <> service <> ")(A;;0x1200a9;;;" <> sidText other <> ")")))
                (handoverSddl toService (DirSecurity (Just user) (Just [AllowEntry 0x13 fullControl user, AllowEntry 0 readAndExecute other])))
              `andThen` assertEqual
                "an owner that is no one else's account is not changed, and the DACL is"
                (Right (Just ("D:P(A;;0x1f01ff;;;" <> service <> ")")))
                (handoverSddl toService (DirSecurity (Just other) (Just [AllowEntry 0 fullControl user])))
              `andThen` assertEqual
                "a node that names neither is left as it is"
                (Right Nothing)
                (handoverSddl toService (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl administratorsSid])))
              `andThen` assertEqual
                "a node already handed over is left as it is"
                (Right Nothing)
                (handoverSddl toService (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl novaNixServiceSid])))
              `andThen` assertEqual
                "an entry the service has already is not repeated"
                (Right (Just ("D:P(A;;0x1f01ff;;;" <> service <> ")(A;;0x1f01ff;;;S-1-5-18)")))
                (handoverSddl toService (DirSecurity (Just localSystemSid) (Just [AllowEntry 0 fullControl user, AllowEntry 0 fullControl novaNixServiceSid, AllowEntry 0 fullControl localSystemSid])))
              `andThen` assertEqual
                "a node with a deny entry that names the user cannot be carried over"
                (Left uncarriable)
                (handoverSddl toService (DirSecurity (Just user) (Just [AllowEntry 0 fullControl user, OtherEntry])))
              `andThen` assertEqual
                "a node with a deny entry that names neither account is left as it is"
                (Right Nothing)
                (handoverSddl toService (DirSecurity (Just administratorsSid) (Just [OtherEntry, AllowEntry 0 fullControl administratorsSid])))
              `andThen` assertEqual
                "a node the user owns with no DACL cannot be carried over"
                (Left "has no DACL, which lets every account change it")
                (handoverSddl toService (DirSecurity (Just user) Nothing)),
    runTest "handing a store back replaces the service with the user, and the service's nodes become the user's" $
      withAccounts $ \user _ _ ->
        let fromService = handoverFor FromService user
            userText = sidText user
         in assertEqual
              "a directory the service owns"
              (Right (Just ("O:" <> userText <> "D:P(A;OICI;0x1f01ff;;;" <> userText <> ")(A;OICI;0x1f01ff;;;S-1-5-18)")))
              (handoverSddl fromService (DirSecurity (Just novaNixServiceSid) (Just [AllowEntry 0x3 fullControl novaNixServiceSid, AllowEntry 0x3 fullControl localSystemSid])))
              `andThen` assertEqual
                "a node the user has is left as it is"
                (Right Nothing)
                (handoverSddl fromService (DirSecurity (Just user) (Just [AllowEntry 0 fullControl user])))
              `andThen` assertEqual
                "a node Administrators own keeps its owner"
                (Right (Just ("D:P(A;;0x1f01ff;;;" <> userText <> ")")))
                (handoverSddl fromService (DirSecurity (Just administratorsSid) (Just [AllowEntry 0 fullControl novaNixServiceSid]))),
    runTestM "a handover leaves no entry for the account it replaces, changes nothing when repeated, and keeps the other entries" $
      withAccountList $ \user accounts ->
        property $
          QC.forAll (entriesOf accounts) $ \entries ->
            let toService = handoverEntries (handoverFor ToService user)
                names sid entry = case entry of
                  AllowEntry _ _ named -> named == sid
                  _ -> False
                others = filter (not . names user) entries
             in QC.conjoin
                  [ QC.counterexample "the user remains" (fmap (any (names user)) (toService entries) QC.=== Just False),
                    QC.counterexample "not idempotent" (toService entries QC.=== (toService entries >>= toService)),
                    QC.counterexample "another entry was lost" (fmap (\result -> all (`elem` result) others) (toService entries) QC.=== Just True)
                  ],
    runTestM "a store handed to the service and back is as it was" $
      withAccountList $ \user accounts ->
        property $
          QC.forAll (entriesOf accounts) $ \entries ->
            (handoverEntries (handoverFor ToService user) entries >>= handoverEntries (handoverFor FromService user)) QC.=== Just entries
  ]

-- | The refusal where there are no Windows services: the tests of what it
-- says run on every system but Windows, where installing would change the
-- machine.
refusalTests :: [IO Bool]
refusalTests =
  [ runTestM "installing and removing the service are refused where there are no Windows services" $ do
      installed <- installService "/usr/bin/nova-nix" "/nix/store" defaultSlotCount
      removed <- uninstallService Nothing
      pure $
        assertEqual "install" True (refusedForWindows installed)
          `andThen` assertEqual "uninstall" True (refusedForWindows removed)
  | Info.os /= windowsOs
  ]
  where
    refusedForWindows = either (T.isInfixOf "Windows") (const False)
    windowsOs = "mingw32"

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

-- | The rights nova-nix gives the accounts that keep a store, and Users.
fullControl, modify, readAndExecute, readControl :: Word32
fullControl = 0x1F01FF
modify = 0x1301BF
readAndExecute = 0x1200A9
readControl = 0x20000

-- | Why the service would refuse a directory of the access given, if the
-- handover to the service leaves it as 'handoverResult' says, where the
-- user is the account the store is handed over from: a node the handover
-- does not change is judged as it is.
afterHandover :: Sid -> DirAccess -> DirSecurity -> Either String (Maybe Distrust)
afterHandover user access security =
  securityDistrust (StoreAccounts novaNixServiceSid Nothing) access . fromMaybe security
    <$> handoverResult (handoverFor ToService user) security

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

-- | A user's SID and the accounts a store's entries name, the user among
-- them.
withAccountList :: (Sid -> [Sid] -> IO TestResult) -> IO TestResult
withAccountList body = case traverse sidFromText ["S-1-5-21-111-222-333-1001", "S-1-5-32-545", "S-1-5-21-111-222-333-1002"] of
  Just (user : rest) -> body user (user : localSystemSid : administratorsSid : rest)
  _ -> pure (Fail "the SIDs the test names are not SIDs")

-- | A DACL of allow entries over the accounts, none repeated, none
-- inherited.
entriesOf :: [Sid] -> QC.Gen [AclEntry]
entriesOf accounts = nub <$> QC.listOf (AllowEntry <$> QC.elements [0, 0x3] <*> QC.elements [fullControl, readAndExecute, readControl] <*> QC.elements accounts)

-- | A string of the characters given.
stringOf :: [Char] -> QC.Gen String
stringOf = QC.listOf . QC.elements

-- | What an argument of a command line may hold: the blanks, quotes and
-- backslashes the quoting is about.
commandCharacters :: [Char]
commandCharacters = ['a', 'b', ' ', '\t', '"', '\\', '-']

-- | What a path may hold, quotes aside.
pathCharacters :: [Char]
pathCharacters = ['a', 'Z', ' ', '\\', ':', '.', '-', '_']

-- | The separator Windows takes beside its own, in place of its own.
slash :: Char -> Char
slash char
  | char == '\\' = '/'
  | otherwise = char
