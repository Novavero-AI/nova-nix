-- | The walk of a tree a build controls ("Nix.Store.TreeWalk"), the rule
-- for an output a build account wrote ('slotOutputDistrust'), and the
-- statuses the C layer answers of its own, which run on every platform: the
-- walk over a model of a tree, the rule over generated access lists, and
-- the statuses over the header that lists them.  The Windows drivers of the
-- walk, which open nodes by handle, are tested where they run, by the
-- service checks of "Test.WindowsSandbox".
module Test.TreeWalk
  ( testTreeWalkPure,
  )
where

import Control.Exception (displayException)
import Control.Monad.State.Strict (State, modify', runState)
import Data.Bits ((.&.), (.|.))
import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import Nix.Store.Access (AclEntry (..), DirSecurity (..), Distrust (..), SlotIdentity (..), StoreAccounts (..), ValidNode (..), administratorsSid, canonicalDistrust, localSystemSid, namesCanonicalFile, novaNixServiceSid, sidFromText, slotOutputDistrust, storeCapability)
import Nix.Store.TreeWalk (Entry (..), Facts (..), Order (..), TreeKind (..), TreeOps (..), attributeDirectory, attributeReparsePoint, heldNodeWaitSeconds, heldOpenError, heldOpenOfStatus, heldOpenStatus, isHeldOpenError, kindOfAttributes, posixSemanticsUnsupported, walkTree)
import Numeric (readHex)
import System.Directory (listDirectory)
import System.FilePath (takeExtension, (</>))
import System.IO.Error (doesNotExistErrorType, ioeGetFileName, mkIOError)
import Test.Harness (TestResult (..), andThen, assertEqual, runTest, runTestM)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- A model of a tree
-- ---------------------------------------------------------------------------

-- | A tree as the walk sees it: a file, a directory with its entries in
-- the order it lists them, or a link, which leads to a tree of its own
-- that a walk that followed links would enter.
data Model
  = ModelFile
  | ModelDirectory [(String, Model)]
  | ModelLink Model
  deriving (Eq, Show)

-- | A node of the model that is open: its path from the root, and what it
-- is.
data At = At [String] Model

-- | What the model records of a walk: the nodes acted on, in order, and
-- every link whose entries the walk asked for.
data Seen = Seen
  { seenActed :: [[String]],
    seenEntered :: [[String]]
  }

-- | The walk's operations over the model.  Asking a link for its entries
-- is recorded, and answers those of the tree it leads to, as a walk by
-- path would find them.  With @ghosts@ every directory also lists an entry
-- that is gone when it is opened before each entry and after the last, so
-- that the walk has to go on past one wherever it stands.
modelOps :: Bool -> TreeOps (State Seen) At [String]
modelOps ghosts =
  TreeOps
    { opsFacts = \(At _ node) -> pure (Facts (kindOf node) 1),
      opsEntries = \(At path node) -> case node of
        ModelFile -> pure []
        ModelDirectory entries -> pure (concatMap (\entry -> ghost ++ [listing entry]) entries ++ ghost)
        ModelLink target -> do
          modify' (\seen -> seen {seenEntered = path : seenEntered seen})
          pure (map listing (childrenOf target)),
      opsEnter = \(At path node) entry continue -> case lookup (entryName entry) (childrenOf node) of
        Just child -> continue (At (path ++ [entryName entry]) child)
        Nothing -> pure Nothing
    }
  where
    listing (name, child) = Entry name (kindOf child == TreeDirectory)
    ghost = [Entry goneName False | ghosts]
    childrenOf node = case node of
      ModelDirectory entries -> entries
      _ -> []

-- | The name of an entry the model lists that is not there when it is
-- opened.  No entry of a generated model has it.
goneName :: String
goneName = "gone"

-- | What a model node is to a walk.
kindOf :: Model -> TreeKind
kindOf node = case node of
  ModelFile -> TreeFile
  ModelDirectory _ -> TreeDirectory
  ModelLink _ -> TreeLink

-- | Walk a model in an order, acting on each node by the function given,
-- which answers a path to stop the walk with, and say what the walk
-- answered and saw.
walked :: Bool -> Order -> ([String] -> Maybe [String]) -> Model -> (Maybe [String], Seen)
walked ghosts order stopAt model = runState (walkTree (modelOps ghosts) order act (At [] model)) (Seen [] [])
  where
    act :: Facts -> At -> State Seen (Maybe [String])
    act _ (At path _) = do
      modify' (\seen -> seen {seenActed = path : seenActed seen})
      pure (stopAt path)

-- | The paths of the nodes of a model that are in the tree, in the order
-- the walk acts on them: a node before its entries or after, and nothing
-- below a link.
orderOf :: Order -> Model -> [[String]]
orderOf order = go []
  where
    go path node = case (node, order) of
      (ModelDirectory entries, NodeFirst) -> path : below path entries
      (ModelDirectory entries, EntriesFirst) -> below path entries ++ [path]
      _ -> [path]
    below path entries = concat [go (path ++ [name]) child | (name, child) <- entries]

-- | A model of at most the depth given, whose directories hold up to four
-- entries named by their position, and whose links lead to a tree with
-- files in it.
genModel :: Int -> QC.Gen Model
genModel depth
  | depth <= 0 = QC.frequency [(4, pure ModelFile), (1, ModelLink <$> linked)]
  | otherwise =
      QC.frequency
        [ (3, pure ModelFile),
          (1, ModelLink <$> linked),
          (4, directory)
        ]
  where
    names = [[letter] | letter <- "abcd"]
    directory = do
      count <- QC.choose (0, 4)
      ModelDirectory . zip names <$> QC.vectorOf count (genModel (depth - 1))
    linked = pure (ModelDirectory [("inside", ModelFile), ("deeper", ModelDirectory [("file", ModelFile)])])

instance QC.Arbitrary Model where
  arbitrary = QC.sized (genModel . min 3 . (`div` 8))

-- ---------------------------------------------------------------------------
-- The tests
-- ---------------------------------------------------------------------------

-- | The tests of the walk and of the rule for a slot's output.
testTreeWalkPure :: IO [Bool]
testTreeWalkPure = do
  putStrLn "store/tree-walk"
  sequence
    [ runTest "a node is a link before it is a directory, and a directory before it is a file, whatever other attributes it has" $
        assertEqual "file" TreeFile (kindOfAttributes 0x20)
          `andThen` assertEqual "read-only file" TreeFile (kindOfAttributes 0x21)
          `andThen` assertEqual "directory" TreeDirectory (kindOfAttributes attributeDirectory)
          `andThen` assertEqual "link to a file" TreeLink (kindOfAttributes attributeReparsePoint)
          `andThen` assertEqual "link to a directory" TreeLink (kindOfAttributes (attributeReparsePoint .|. attributeDirectory))
          `andThen` assertEqual "no attributes" TreeFile (kindOfAttributes 0),
      runTestM "a node is a link when its reparse point bit is set, a directory when only its directory bit is, and a file otherwise" $
        passes $
          QC.forAll QC.arbitrary $ \attributes ->
            kindOfAttributes attributes
              QC.=== if attributes .&. attributeReparsePoint /= 0
                then TreeLink
                else
                  if attributes .&. attributeDirectory /= 0
                    then TreeDirectory
                    else TreeFile,
      runTestM "the walk acts on every node of the tree once and never asks a link for its entries, so nothing a link leads to is touched" $
        passes $
          QC.forAll QC.arbitrary $ \model ->
            QC.conjoin
              [ let (_, seen) = walked False order (const Nothing) model
                 in (reverse (seenActed seen) QC.=== orderOf order model) QC..&&. (seenEntered seen QC.=== [])
              | order <- [EntriesFirst, NodeFirst]
              ],
      runTest "a link is a node of its own, acted on and not entered, wherever it is, a link to a directory included" $
        let model = ModelDirectory [("link", ModelLink (ModelDirectory [("secret", ModelFile)])), ("plain", ModelFile)]
            (_, seen) = walked False EntriesFirst (const Nothing) model
         in assertEqual "acted" [["link"], ["plain"], []] (reverse (seenActed seen))
              `andThen` assertEqual "entered" [] (seenEntered seen),
      runTestM "a directory is acted on after everything in it, or before it, as the order says" $
        passes $
          QC.forAll QC.arbitrary $ \model ->
            let positions order = zip (reverse (seenActed (snd (walked False order (const Nothing) model)))) [0 :: Int ..]
                early = positions EntriesFirst
                late = positions NodeFirst
                precedes before after table = fromMaybe False ((<) <$> lookup before table <*> lookup after table)
                ancestors path = [take n path | n <- [0 .. length path - 1]]
             in QC.conjoin
                  [ QC.counterexample (show path) (all (\ancestor -> precedes path ancestor early) (ancestors path))
                      QC..&&. all (\ancestor -> precedes ancestor path late) (ancestors path)
                  | (path, _) <- late
                  ],
      runTestM "an action that answers stops the walk at the first node it answers for, in the walk's order, and no node after it is acted on" $
        passes $
          QC.forAll QC.arbitrary $ \model ->
            QC.conjoin
              [ let stopAt path = if lastName path == Just "b" then Just path else Nothing
                    expected = filter (isJust . stopAt) (orderOf order model)
                    (answer, seen) = walked False order stopAt model
                    upToAnswer = takeWhileInclusive (isJust . stopAt) (orderOf order model)
                 in (answer QC.=== (case expected of [] -> Nothing; first : _ -> Just first))
                      QC..&&. (if null expected then reverse (seenActed seen) QC.=== orderOf order model else reverse (seenActed seen) QC.=== upToAnswer)
              | order <- [EntriesFirst, NodeFirst]
              ],
      runTestM "an entry that is gone by the time it is opened is passed over wherever it is listed, and the walk of the entries after it goes on and finds what the walk without it finds" $
        passes $
          QC.forAll QC.arbitrary $ \model ->
            QC.conjoin
              [ let stopAt path = if lastName path == Just "c" then Just path else Nothing
                    (answer, seen) = walked True order stopAt model
                    (expected, expectedSeen) = walked False order stopAt model
                 in (reverse (seenActed seen) QC.=== reverse (seenActed expectedSeen)) QC..&&. (answer QC.=== expected)
              | order <- [EntriesFirst, NodeFirst]
              ],
      runTest "a deletion or a rename is made again in its plain form for the three answers of a volume that has no POSIX one, and for no other" $
        assertEqual "not supported, invalid function, invalid parameter" [True, True, True] (map posixSemanticsUnsupported [50, 1, 87])
          `andThen` assertEqual "access denied, not found, path not found, sharing violation, directory not empty" [False, False, False, False, False] (map posixSemanticsUnsupported [5, 2, 3, 32, 145]),
      runTestM "a node another process holds open and did not let go is told apart from every other failure, names the node and says why, and the wait that precedes it is the one a file server allows an oplock holder" $
        passes $
          QC.forAll (QC.listOf1 (QC.elements "abc /\\._-")) $ \path ->
            let held = heldOpenError path
             in QC.conjoin
                  [ isHeldOpenError held QC.=== True,
                    ioeGetFileName held QC.=== Just path,
                    QC.counterexample (displayException held) (path `isInfixOf` displayException held && "did not let go" `isInfixOf` displayException held),
                    isHeldOpenError (userError path) QC.=== False,
                    isHeldOpenError (mkIOError doesNotExistErrorType "" Nothing (Just path)) QC.=== False,
                    heldNodeWaitSeconds QC.=== 35
                  ],
      runTestM "the status the C layer answers for a call it cancelled is the held-open failure, and no status a system call gives is" $
        passes $
          QC.forAll (QC.listOf1 (QC.elements "abc /\\._-")) $ \path ->
            QC.forAll (QC.arbitrary `QC.suchThat` (/= heldOpenStatus)) $ \status ->
              QC.conjoin
                [ fmap isHeldOpenError (heldOpenOfStatus path heldOpenStatus) QC.=== Just True,
                  (heldOpenOfStatus path heldOpenStatus >>= ioeGetFileName) QC.=== Just path,
                  heldOpenOfStatus path status QC.=== Nothing,
                  -- ERROR_OPERATION_ABORTED, which a cancelled call answers when the
                  -- watchdog did not cancel it, is the system's error.
                  heldOpenOfStatus path 995 QC.=== Nothing,
                  -- The application range (bit 29 of an error code) is not one a
                  -- system call sets.
                  (heldOpenStatus .&. 0x20000000) QC.=== 0x20000000
                ],
      -- A status stands in the place of a Win32 error code, and one that
      -- comes out of a call that another makes, as a held node's out of the
      -- deletion a staged file's removal makes, is read as the other's if
      -- they share a value.  So they are listed in one header, none shares a
      -- value, and this side's copy of one is that header's.
      runTestM "the statuses the C layer answers of its own are listed in one header, no two share a value, and the held status here is that header's" $ do
        listed <- statusesIn ("cbits" </> "nn_status.h")
        headers <- filter (\name -> takeExtension name == ".h" && name /= "nn_status.h") <$> listDirectory "cbits"
        elsewhere <- traverse (fmap (map fst) . statusesIn . ("cbits" </>)) headers
        let values = map snd listed
        pure $
          assertEqual "a status is listed" True (not (null listed))
            `andThen` assertEqual "no two share a value" (length values) (Set.size (Set.fromList values))
            `andThen` assertEqual "no other header defines one" [] (concat elsewhere)
            `andThen` assertEqual "the held status" (Just (toInteger heldOpenStatus)) (lookup "NN_NODE_HELD" listed),
      runTest "an output is the slot's to register only when its account owns every node and no other account but the build's logon, its container, the service, SYSTEM and Administrators may change one" $
        case traverse sidFromText [slotText, logonText, otherText, usersText, everyoneText, ownerRightsText, containerText, otherContainerText] of
          Just [slot, logon, other, users, everyone, ownerRights, container, otherContainer] ->
            let accounts = StoreAccounts novaNixServiceSid []
                judged owner entries = slotOutputDistrust accounts (SlotIdentity slot logon Nothing) (DirSecurity owner entries)
                judgedContained owner entries = slotOutputDistrust accounts (SlotIdentity slot logon (Just container)) (DirSecurity owner entries)
                owned = Just slot
                grant = AllowEntry 0x3
                trustedEntries = [grant fullControl logon, grant fullControl novaNixServiceSid, grant fullControl localSystemSid, grant fullControl administratorsSid]
                limited = trustedEntries ++ [grant readControl ownerRights]
             in assertEqual "the build's own" Nothing (judged owned (Just limited))
                  `andThen` assertEqual "a contained build's own, its container granted beside its logon" Nothing (judgedContained owned (Just (grant fullControl container : limited)))
                  `andThen` assertEqual "another build's container may not change it" (Just (WritableBy otherContainer)) (judgedContained owned (Just (grant fullControl otherContainer : limited)))
                  `andThen` assertEqual "a build in no container trusts no container" (Just (WritableBy container)) (judged owned (Just (grant fullControl container : limited)))
                  `andThen` assertEqual "the entries a build's token gives what it makes, the slot's account named only to read the list" Nothing (judged owned (Just (trustedEntries ++ [grant readControl ownerRights])))
                  `andThen` assertEqual "no entry for OWNER RIGHTS, so its owner may rewrite the list" (Just OwnerNotLimited) (judged owned (Just trustedEntries))
                  `andThen` assertEqual "an entry for OWNER RIGHTS that is inherit-only limits nothing on the node" (Just OwnerNotLimited) (judged owned (Just (trustedEntries ++ [AllowEntry 0xB readControl ownerRights])))
                  `andThen` assertEqual "an effective entry for OWNER RIGHTS that grants more than read control" (Just OwnerNotLimited) (judged owned (Just (trustedEntries ++ [grant (readControl .|. 0x1) ownerRights])))
                  `andThen` assertEqual "an entry that grants read control to another account is no limit" (Just OwnerNotLimited) (judged owned (Just (trustedEntries ++ [grant readControl users])))
                  `andThen` assertEqual "a deny entry is no limit either" (Just OwnerNotLimited) (judged owned (Just (OtherEntry 0 users : trustedEntries)))
                  `andThen` assertEqual "one effective entry among an inherit-only one" Nothing (judged owned (Just (trustedEntries ++ [AllowEntry 0xB readControl ownerRights, grant readControl ownerRights])))
                  `andThen` assertEqual "a limit does not excuse a right that changes the node" (Just (WritableBy ownerRights)) (judged owned (Just (limited ++ [grant 0x40000 ownerRights])))
                  `andThen` assertEqual "the slot's account may not change it" (Just (WritableBy slot)) (judged owned (Just (grant fullControl slot : trustedEntries)))
                  `andThen` assertEqual "nor may its owner rights" (Just (WritableBy ownerRights)) (judged owned (Just (trustedEntries ++ [grant 0x40000 ownerRights])))
                  `andThen` assertEqual "readable by users" Nothing (judged owned (Just (limited ++ [grant readAndExecute users, grant readAndExecute everyone])))
                  `andThen` assertEqual "another slot owns it" (Just (OwnedBy (Just other))) (judged (Just other) (Just trustedEntries))
                  `andThen` assertEqual "no owner" (Just (OwnedBy Nothing)) (judged Nothing (Just trustedEntries))
                  `andThen` assertEqual "the service owns it" (Just (OwnedBy (Just novaNixServiceSid))) (judged (Just novaNixServiceSid) (Just trustedEntries))
                  `andThen` assertEqual "no access list" (Just NoDacl) (judged owned Nothing)
                  `andThen` assertEqual "an entry that cannot be read" (Just UnreadableEntry) (judged owned (Just (trustedEntries ++ [UnknownEntry 0x11 0])))
                  `andThen` assertEqual "a deny entry grants nothing" Nothing (judged owned (Just (OtherEntry 0 users : limited)))
                  `andThen` assertEqual "another slot may write" (Just (WritableBy other)) (judged owned (Just (trustedEntries ++ [grant 0x2 other])))
                  `andThen` assertEqual "an inherit-only entry that passes writing down" (Just (WritableBy other)) (judged owned (Just (trustedEntries ++ [AllowEntry 0xB 0x2 other])))
                  `andThen` assertEqual "a compound entry" (Just (WritableBy other)) (judged owned (Just (trustedEntries ++ [SpecialAllowEntry 0x4 0x3 0x2 other Nothing])))
                  `andThen` foldr
                    andThen
                    Pass
                    [ assertEqual (T.pack name) (Just (WritableBy users)) (judged owned (Just (trustedEntries ++ [grant rights users])))
                    | (name, rights) <- changingRights
                    ]
          _ -> Fail "the tests' SIDs do not read as SIDs",
      runTest "a node made canonical is taken as it was left only while the service owns it and its protected list is exactly the valid path's, so a list that an account which held the node open from the build has changed since is refused" $
        case traverse sidFromText [slotText, otherText, usersText, ownerRightsText] of
          Just [slot, group, users, ownerRights] ->
            let builders = StoreAccounts novaNixServiceSid [group]
                alone = StoreAccounts novaNixServiceSid []
                judged accounts kind protected owner entries = canonicalDistrust accounts kind protected (DirSecurity owner entries)
                service = Just novaNixServiceSid
                trusted flags = [AllowEntry flags fullControl account | account <- [novaNixServiceSid, localSystemSid, administratorsSid]]
                listing flags = [AllowEntry flags readAndExecute users, AllowEntry flags readAndExecute group, AllowEntry flags readAndExecute storeCapability, AllowEntry flags readControl ownerRights]
                directory = trusted 0x3 ++ listing 0x3
                leaf = trusted 0 ++ listing 0
                judgedDirectory = judged builders ValidDirectory True service
                judgedLeaf = judged builders ValidLeaf True service
                passedDown entry = case entry of
                  AllowEntry _ rights sid -> AllowEntry 0x3 rights sid
                  unchanged -> unchanged
                wider entry
                  | entry == AllowEntry 0 readAndExecute users = AllowEntry 0 (readAndExecute .|. 0x2) users
                  | otherwise = entry
             in assertEqual "a directory as it is left" Nothing (judgedDirectory (Just directory))
                  `andThen` assertEqual "a file or a link as it is left" Nothing (judgedLeaf (Just leaf))
                  `andThen` assertEqual "a machine with no build group has none in the list" Nothing (judged alone ValidLeaf True service (Just (trusted 0 ++ [AllowEntry 0 readAndExecute users, AllowEntry 0 readControl ownerRights])))
                  `andThen` assertEqual "a list without the entry for the capability every container holds, where there is a build group" (Just NotValidPathList) (judgedLeaf (Just (filter (/= AllowEntry 0 readAndExecute storeCapability) leaf)))
                  `andThen` assertEqual "the list of a file is no directory's" (Just NotValidPathList) (judgedDirectory (Just leaf))
                  `andThen` assertEqual "nor a directory's a file's" (Just NotValidPathList) (judgedLeaf (Just directory))
                  `andThen` assertEqual "an entry added for an account" (Just NotValidPathList) (judgedDirectory (Just (directory ++ [AllowEntry 0x3 fullControl slot])))
                  `andThen` assertEqual "an entry put first" (Just NotValidPathList) (judgedLeaf (Just (AllowEntry 0 0x2 slot : leaf)))
                  `andThen` assertEqual "an entry taken away" (Just NotValidPathList) (judgedLeaf (Just (take (length leaf - 1) leaf)))
                  `andThen` assertEqual "an entry that grants more" (Just NotValidPathList) (judgedLeaf (Just (map wider leaf)))
                  `andThen` assertEqual "a deny entry" (Just NotValidPathList) (judgedLeaf (Just (OtherEntry 0 slot : leaf)))
                  `andThen` assertEqual "a list of a file that passes its entries down" (Just NotValidPathList) (judgedLeaf (Just (map passedDown leaf)))
                  `andThen` assertEqual "a list that is not protected, whatever it holds" (Just NotValidPathList) (judged builders ValidLeaf False service (Just leaf))
                  `andThen` assertEqual "no list" (Just NotValidPathList) (judgedLeaf Nothing)
                  `andThen` assertEqual "a slot's account that owns it, whatever it holds" (Just (OwnedBy (Just slot))) (judged builders ValidLeaf True (Just slot) (Just leaf))
                  `andThen` assertEqual "no owner" (Just (OwnedBy Nothing)) (judged builders ValidLeaf True Nothing (Just leaf))
          _ -> Fail "the tests' SIDs do not read as SIDs",
      runTest "a node is another name of a file made canonical only where it is one of those files and its owner and list are as they were left" $
        let passed = namesCanonicalFile (Set.fromList [1 :: Int, 2])
         in assertEqual "one of the files, as it was left" True (passed 2 Nothing)
              `andThen` assertEqual "one of the files, its list changed since" False (passed 2 (Just NotValidPathList))
              `andThen` assertEqual "one of the files' identities, on a file another account owns" False (passed 2 (Just (OwnedBy (Just administratorsSid))))
              `andThen` assertEqual "another file with the owner and list a file is left with" False (passed 3 Nothing)
              `andThen` assertEqual "another file with others" False (passed 3 (Just NotValidPathList))
              `andThen` assertEqual "any file where none was made canonical" False (namesCanonicalFile Set.empty (2 :: Int) Nothing),
      runTestM "an access list is trusted exactly when no account it grants a right that changes the node to is outside the build's logon, the service, SYSTEM and Administrators, and an entry for OWNER RIGHTS that applies to the node grants read control alone" $
        case traverse sidFromText [slotText, logonText, otherText, usersText, ownerRightsText] of
          Just [slot, logon, other, users, ownerRights] ->
            let accounts = StoreAccounts novaNixServiceSid []
                trusted = [logon, novaNixServiceSid, localSystemSid, administratorsSid]
                entryFor = QC.oneof [AllowEntry <$> QC.elements [0, 0x3, 0xB] <*> rights <*> account, OtherEntry 0 <$> account]
                rights = QC.oneof [QC.elements (map snd changingRights), QC.elements [0x1, 0x20, 0x80, 0x120089, 0x1200A9, readControl]]
                account = QC.elements (trusted ++ [slot, other, users, ownerRights])
                changeMask = foldr ((.|.) . snd) 0 changingRights
                changes granted = granted .&. changeMask /= 0
                grantsOutside entry = case entry of
                  AllowEntry _ granted sid -> changes granted && sid `notElem` trusted
                  _ -> False
                limitsOwner entry = case entry of
                  AllowEntry flags granted sid -> sid == ownerRights && flags .&. 0x8 == 0 && granted == readControl
                  _ -> False
                -- Which refusal an access list is given, by its kind.
                kind verdict = case verdict of
                  Nothing -> "trusted"
                  Just (WritableBy _) -> "writable"
                  Just OwnerNotLimited -> "owner not limited"
                  Just unexpected -> show unexpected
                expected entries
                  | any grantsOutside entries = "writable"
                  | any limitsOwner entries = "trusted"
                  | otherwise = "owner not limited"
             in passes $
                  QC.forAll (QC.listOf entryFor) $ \entries ->
                    kind (slotOutputDistrust accounts (SlotIdentity slot logon Nothing) (DirSecurity (Just slot) (Just entries))) QC.=== expected entries
          _ -> pure (Fail "the tests' SIDs do not read as SIDs")
    ]
  where
    slotText = "S-1-5-21-1-2-3-1001"
    logonText = "S-1-5-5-0-123456"
    containerText = "S-1-15-2-1-2-3-4-5-6-7"
    otherContainerText = "S-1-15-2-7-6-5-4-3-2-1"
    ownerRightsText = "S-1-3-4"
    otherText = "S-1-5-21-1-2-3-1002"
    usersText = "S-1-5-32-545"
    everyoneText = "S-1-1-0"
    fullControl = 0x1F01FF
    readAndExecute = 0x1200A9
    readControl = 0x20000
    -- The rights that change a node, by the name Windows gives them.
    changingRights :: [(String, Word32)]
    changingRights =
      [ ("write data", 0x2),
        ("append data", 0x4),
        ("write extended attributes", 0x10),
        ("delete child", 0x40),
        ("write attributes", 0x100),
        ("delete", 0x10000),
        ("write DAC", 0x40000),
        ("write owner", 0x80000),
        ("generic all", 0x10000000),
        ("generic write", 0x40000000)
      ]
    lastName = listToMaybe . reverse
    -- The macros of a header that are of the range an application owns, by
    -- name and value: a @#define@ of a hexadecimal literal with bit 29 set
    -- and no bit above it.
    statusesIn :: FilePath -> IO [(String, Integer)]
    statusesIn path = mapMaybe statusOf . T.lines . TE.decodeLatin1 <$> BS.readFile path
    statusOf line = case T.words line of
      ["#define", name, literal]
        | Just digits <- T.stripPrefix "0x" literal,
          [(value, "")] <- readHex (T.unpack (T.dropWhileEnd (`elem` ("UuLl" :: String)) digits)),
          value >= applicationRange && value < 2 * applicationRange ->
            Just (T.unpack name, value)
      _ -> Nothing
    applicationRange = 0x20000000 :: Integer
    takeWhileInclusive stops items = case break stops items of
      (before, matched : _) -> before ++ [matched]
      (before, []) -> before
    passes property = do
      result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} property
      pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
