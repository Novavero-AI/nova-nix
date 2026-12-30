{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Tests of the store: paths, hashes, archives, the database, garbage
-- collection and the metadata and access of what it holds.
module Test.Store
  ( testStorePaths,
    testStoreDirSpelling,
    testSerialiseIfReadableIO,
    testExecBit,
    testPathLocks,
    testCaseSensitiveVolumeIO,
    testFoldingVolumeIO,
    testStoreDB,
    testStoreDBTogether,
    openers,
    testPathInfo,
    testStoreMoved,
    testStoreImports,
    deepStagingChildFlag,
    deepStagingChild,
    scanMemoryChildFlag,
    scanMemoryChild,
    testParseStorePath,
    testStoreAccessIO,
    testStoreOpsIO,
    testHashHelpers,
    testNarKnownAnswer,
    testStoreDelete,
    testGcPure,
    testStoreSize,
    testStoreGC,
    testStoreGCUpstreamManaged,
    testStoreWritesUpstreamManaged,
    testStoreMetadata,
    testStoreOps,
    testSymlinkWalksIO,
    testUnlinkIfExistsIO,
    testLinkOrdering,
    testStoreNameSinks,
    testNarNameSafety,
    testStoreNameSinksIO,
  )
where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (AsyncException (ThreadKilled), ErrorCall (..), IOException, SomeAsyncException (..), SomeException, asyncExceptionToException, bracket, bracket_, displayException, evaluate, finally, fromException, throwIO, try)
import Control.Monad (filterM, forM, join, void, when)
import Control.Monad.IO.Class (liftIO)
import Data.Bits (complement, popCount, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit, toUpper)
import Data.Either (fromLeft, fromRight, isLeft, isRight)
import Data.Foldable (for_, traverse_)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf, isSubsequenceOf, nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as Set
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Word (Word16, Word32, Word8)
import qualified Database.SQLite.Simple as SQL
import DirDacl (Dacl (..), DaclEntry (..), entryDacl, entryOwner, linkDacl, processUserSid, withFileHeldOpen)
import Foreign.C.Error (eACCES, eNOENT, errnoToIOError)
import GHC.IO.Exception (IOErrorType (..), IOException (..))
import GHC.Stats (RTSStats (max_mem_in_use_bytes), getRTSStats)
import HttpFixture (Reply (..), httpResponse, withBinaryCache)
import Nix.Builder (BuildConfig (..), BuildResult (..), BuildStop (..), SubstitutionAccess (..), buildDerivation, buildWithDeps, defaultBuildConfig)
import Nix.Builder.BuildDir (createBuildDir)
import Nix.Daemon.BuildAccounts (Step (..), makeSystemConfig, splitPlan, undoConfigMade)
import qualified Nix.Daemon.Protocol as Proto
import Nix.Derivation (Derivation (..), DerivationOutput (..), Platform (..), currentPlatform, drvFileATerm, drvFileDerivation, drvFilePath, inputAddressed, toATerm)
import Nix.Eval (NixValue (..))
import Nix.Eval.CanonPath (canonPath, canonPathValue, canonPathValueOn)
import Nix.Eval.IO (EvalState (..), sourceCopies)
import Nix.Hash (FileIngestionMethod (..), compressHash, makeFixedOutputPath, makeTextPath, sha256Digest)
import qualified Nix.Hash as Hash
import Nix.Host (Host (..), currentHost)
import Nix.HostPath (asciiPath, hostPathBytes, hostPathFromBytes)
import Nix.Http (defaultTransferPolicy, ioRetryEffects)
import Nix.Key (parseSecretKey, renderSignature)
import Nix.Logger (BuildLogDisplay (..), EscapeFilter (..), Level (..), Logger (logBuildDisplay), filterLogLine, plainLogger)
import Nix.Push (computeClosure)
import Nix.Push.Source (localPushSource)
import qualified Nix.Realise as Realise
import Nix.ReferenceOrder (ReferenceCycle (..))
import Nix.Store (DeadPath (..), DeleteOutcome (..), GcResults (..), GcRoot (..), LeaseLost (..), LinkRooting (..), LockPlacement (..), SignatureRequirement (..), Store (..), Survey (..), SweepPlan (..), UnusedLinks (..), acquirePathLock, addFileRoot, addIndirectRoot, addOutLinkRoot, addToStore, argumentRefusal, autoRootsDir, canonicalStoreDir, canonicalizeMetadata, closeStore, collectGarbage, collectGarbageUpTo, copyPathInto, deleteSpecificPaths, deleteStorePathRaw, deleteStorePaths, deletionOrder, findGarbage, findRoots, gcLockFilePath, gcRootsDir, gcSummaryLine, indirectRootRecordName, isValid, lockPlacement, lockedPathOf, locksDirName, makeLinkRoots, makeOutLinkRoot, materializeEvalSources, materializeEvalStoreWrites, moveCanonical, narParseRefusal, openDaemonStore, openStore, orderLinks, pathExists, pathLockFilePath, prepareLockDirectory, reachableFrom, referenceCycleMessage, referencesMap, referrersFirst, registrationFor, releasePathLock, resolveDeleteTarget, rewriteBytes, rewriteStoreHashes, rootsOnly, scanReferences, signRegistration, specificStillAliveMessage, stillAliveMessage, storeEntryName, storeEntryNameText, surveyGarbage, sweepPlan, tryAcquirePathLock, tryCollectorLock, unnamedReferrerMessage, unpackNarEntry, upstreamDatabasePath, withCollectionDomain, withCollectorLock, wouldDeleteLine, writeDrv)
import Nix.Store.Access (AclEntry (..), CheckedFor (..), ConfigEntry (..), ConfigFileRead (..), ConfigFound (..), ConfigNode (..), ConfigPlace (..), DirAccess (..), DirSecurity (..), Distrust (..), HandoverLayout (..), ListingEdit (..), ListingWay (..), SlotIdentity (..), Standing (..), StoreAccounts (..), StoreLacks (..), TrustedAccounts (..), ValidNode (..), accessSddl, addContainerListing, addLinkReading, appContainerSid, buildersGrantMessage, capabilitySid, changeContainerListing, configFileDistrust, configNodeRefusals, containerListedAbove, containerListedInside, containerListing, containerListingChanges, createDirectoryWith, createSystemConfigFolder, descriptorDistrust, distrustMessage, entryInherited, handoverLayout, inspectConfigEntry, letServiceReadLink, novaNixServiceSid, ownerDistrust, parseSecurityDescriptor, protectConfigFolder, readConfigFileChecked, removeContainerListing, restoreConfigFolder, securityDistrust, serviceSid, sidFromText, slotDirSddl, stateDirectories, storeAccountsFor, storeCapability, storeDirectories, storeLacks, storeSlotsMessage, systemConfigFolderSddl, systemConfigFolderSecurity, trustedFileEntries, trustedFileSddl, validPathSddl)
import qualified Nix.Store.Access as Access (sidText)
import Nix.Store.CaseSensitive (CaseSensitivity (..), probeCaseSensitivity, processCaseHack, volumeCaseHack)
import Nix.Store.DB (PathInfo (..), PathRegistration (..), RegistrationTime (..), Ultimate (..), UnregisterResult (..), closeStoreDB, createStoreDirectories, dbFileName, foreignStoreDir, isValidPath, metaDirName, openStoreDB, openStoreDBReadOnly, queryAllValidPaths, queryDeriver, queryPathFromHashPart, queryPathInfo, queryReferences, queryReferrers, queryValidDerivers, registerPath, registerPaths, statedRegistrationTime, storeRowRange, unregisterPathRow)
import Nix.Store.EntryName (NameRules (..), checkEntryName, checkLinkTarget)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Import (addTextToStore, importNar, replacePath)
import Nix.Store.Metadata (MetadataChange (..), NodeKind (..), NodeMetadata (..), OutputOwner (..), Ownership (..), canonicalPermissions, canonicalizeOutput, executablePermissions, metadataChanges, readOnlyPermissions, storeModificationTime)
import Nix.Store.Ops (Derivers (..), EvalObjects (..), StoreOps (..), StoreQueries (..), localQueries, withLocalStore, withOpenedOnFirstUse)
import Nix.Store.Path (StoreDir (..), StorePath, StoreWriteMode (..), badStorePathText, canonicalStoreDirOn, defaultStoreDir, defaultStoreDirText, hashPartsFound, isCanonicalStoreText, newHashPartSearch, parseStorePath, parseStorePathBaseName, parseStorePathPrefix, platformStoreDir, qualifyPathText, searchHashParts, storePathBasename, storePathHashLen, storePathToFilePath, storePathToText, storeTextToFilePath, windowsStoreDir)
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Store.Refusal (StoreRefusal (..), refusalReport, refusedWhile, untracedRefusal)
import Nix.Store.Size (renderSize)
import Nix.Store.Symlink (LinkKind (..), WalkNode (..), classifyWalkNode, createSymlinkAs, linkRightHint, unlinkIfExists)
import Nix.Store.Tree (removeTree)
import Nix.Store.Upstream (UpstreamHazard (..), upstreamManagedRefusal)
import qualified Nix.Substituter as Subst
import NodeStatus (NodeStatus (..), nodeStatus)
import qualified NovaCache.Base64 as B64
import qualified NovaCache.Hash as CHash
import qualified NovaCache.NAR as NAR
import NovaCache.NAR.Stream (narMaxDepth)
import qualified NovaCache.NarInfo as NarInfo
import qualified NovaCache.Signing as Signing
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getPermissions, getTemporaryDirectory, removeDirectoryRecursive, writable)
import qualified System.Directory as Dir
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import qualified System.FileLock as FileLock
import System.FilePath (dropDrive, joinPath, pathSeparator, splitDirectories, takeDirectory, takeDrive, takeFileName, (</>))
import System.IO.Error (ioeGetErrorString, ioeGetFileName, isAlreadyExistsError, isUserError, mkIOError, permissionErrorType)
import qualified System.Info as SI
import System.Mem (performMajorGC)
import qualified System.OsPath as OP
import qualified System.Process as Proc
import System.Timeout (timeout)
import Test.Builder (deepTreeSpareDescriptors)
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, assertEvalErrorIO, bytesText, cannotCheckMessage, canonicalAs, checkNamed, chunkReader, deleteNamed, evalAndBuild, evalDerivationIOStore, evalNix, evalNixIOIn, evalNixIOStore, exitedMessage, forceRemoveIfExists, genContentAddress, genDrvName, genFixturePath, genSignatures, mkTestBuildDrv, narInfoRequest, narSpecFileVector, narSpecVector, offeredThenFetched, parseErrorTag, posixOnlyEntries, quotedAsCxx, removeIfExists, runTest, runTestM, runTogether, servedPaths, sigTestKeyText, simpleTestDrv, symlinksAvailable, testDrvPath, testEvalState, testLogger, testWithShell, textLogger, walkWatchdogMicros, whileUnreadable, whileUnsearchable, withTempStore, withTestShell)
import qualified Test.QuickCheck as QC
import Text.Read (readMaybe)
import UserResources (limitOpenDescriptors)

-- ---------------------------------------------------------------------------
-- Tests: Store paths (existing)
-- ---------------------------------------------------------------------------

testStorePaths :: IO [Bool]
testStorePaths = do
  putStrLn "store/path"
  let sp = StorePath {spHash = "s66mzxpvicwk07gjbjfw9izjfa797vsw", spName = "hello-2.12.1"}
  sequence
    [ runTest "default store dir" $
        assertEqual "defaultStoreDir" "/nix/store" (unStoreDir defaultStoreDir),
      runTest "windows store dir" $
        assertEqual "windowsStoreDir" "C:\\nix\\store" (unStoreDir windowsStoreDir),
      runTest "store path to text" $
        assertEqual
          "storePathToText"
          "/nix/store/s66mzxpvicwk07gjbjfw9izjfa797vsw-hello-2.12.1"
          (T.unpack (storePathToText defaultStoreDir sp)),
      runTest "store path ordering" $
        let sp2 = StorePath {spHash = "zzz", spName = "later"}
         in assertEqual "Ord" True (sp < sp2),
      -- The reader-side mapping: canonical store text resolves into the
      -- store dir it is given; everything else is the path as written.
      runTest "store text maps into the platform store dir" $
        assertEqual
          "mapped"
          (unStoreDir platformStoreDir <> "/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-x/sub/f")
          (storeTextToFilePath platformStoreDir "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-x/sub/f"),
      runTest "bare store dir text maps to the platform store root" $
        assertEqual "mapped-root" (unStoreDir platformStoreDir) (storeTextToFilePath platformStoreDir "/nix/store"),
      runTest "store text with a backslash subpath maps" $
        assertEqual
          "mapped-backslash"
          (unStoreDir platformStoreDir <> "\\bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-y")
          (storeTextToFilePath platformStoreDir "/nix/store\\bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-y"),
      runTest "non-store text under a store with no drive is the path as written" $
        assertEqual "unmapped" "/etc/hosts" (storeTextToFilePath defaultStoreDir "/etc/hosts"),
      runTest "a store-prefix-like name does not map" $
        assertEqual "unmapped-like" "/nix/storefoo" (storeTextToFilePath defaultStoreDir "/nix/storefoo")
          `andThen` assertEqual "on-the-store-drive" "C:/nix/storefoo" (storeTextToFilePath windowsStoreDir "/nix/storefoo"),
      -- A rooted path with no drive names the store's drive, fixed by
      -- configuration rather than by the drive that is current.
      runTest "a rooted path with no drive opens on the store's drive" $
        assertEqual "default" "C:/probe/f.txt" (storeTextToFilePath windowsStoreDir "/probe/f.txt")
          `andThen` assertEqual "redirected" "D:/probe/f.txt" (storeTextToFilePath (StoreDir "D:\\s") "/probe/f.txt")
          `andThen` assertEqual "root" "C:/" (storeTextToFilePath windowsStoreDir "/"),
      -- A backslash roots a path only where it is a separator.
      runTest "a backslash-rooted path gains the drive on Windows and is a name on POSIX" $
        assertEqual
          "backslash"
          (if SI.os == "mingw32" then "C:\\probe\\f.txt" else "\\probe\\f.txt")
          (storeTextToFilePath windowsStoreDir "\\probe\\f.txt"),
      runTest "a drive-qualified, relative or UNC path opens as written" $
        assertEqual "other-drive" "C:/probe/f.txt" (storeTextToFilePath (StoreDir "D:\\s") "C:/probe/f.txt")
          `andThen` assertEqual "relative" "probe/f.txt" (storeTextToFilePath windowsStoreDir "probe/f.txt")
          `andThen` assertEqual "unc" "//server/share/f.txt" (storeTextToFilePath windowsStoreDir "//server/share/f.txt")
          `andThen` assertEqual "unc-backslash" "\\\\server\\share\\f.txt" (storeTextToFilePath windowsStoreDir "\\\\server\\share\\f.txt"),
      -- Store text names the store directory, not the store drive's
      -- \nix\store, and the logical store's parent is a plain path there.
      runTest "store text under a redirected Windows store resolves through the store dir" $
        assertEqual "store" "D:\\s/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-x/f" (storeTextToFilePath (StoreDir "D:\\s") "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-x/f")
          `andThen` assertEqual "store-root" "D:\\s" (storeTextToFilePath (StoreDir "D:\\s") "/nix/store")
          `andThen` assertEqual "parent" "D:/nix" (storeTextToFilePath (StoreDir "D:\\s") "/nix")
          `andThen` assertEqual "value" "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-x" (qualifyPathText (StoreDir "D:\\s") "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-x"),
      runTest "on this platform's store a rooted path with no drive gains C: on Windows only" $
        assertEqual
          "platform"
          (if SI.os == "mingw32" then "C:/probe/f.txt" else "/probe/f.txt")
          (storeTextToFilePath platformStoreDir "/probe/f.txt"),
      runTestM "a drive-qualified path opens as written under every store dir" $
        property $
          QC.forAll ((,) <$> genStoreDir <*> genDriveQualified) $ \(sd, path) ->
            storeTextToFilePath sd path QC.=== T.unpack path,
      runTestM "a rooted path outside the store gains the store's drive" $
        property $
          QC.forAll ((,,) <$> genDrive <*> genDriveDirTail <*> genOutsideStore) $ \(drive, dirTail, path) ->
            storeTextToFilePath (StoreDir (T.unpack (drive <> dirTail))) path QC.=== T.unpack (drive <> path),
      runTestM "under a store with no drive every path outside the store opens as written" $
        property $
          QC.forAll ((,) <$> genPosixStoreDir <*> QC.oneof [genOutsideStore, genDriveQualified]) $ \(sd, path) ->
            storeTextToFilePath sd path QC.=== T.unpack path,
      runTestM "store text resolves through the store dir under every store dir" $
        property $
          QC.forAll ((,) <$> genStoreDir <*> genStoreTail) $ \(sd, rest) ->
            storeTextToFilePath sd (defaultStoreDirText <> rest) QC.=== (unStoreDir sd <> T.unpack rest),
      runTestM "a path outside the store opens as the text the policy checks" $
        property $
          QC.forAll ((,) <$> genStoreDir <*> QC.oneof [genOutsideStore, genDriveQualified]) $ \(sd, path) ->
            storeTextToFilePath sd path QC.=== T.unpack (qualifyPathText sd path),
      runTestM "qualifying a path twice is qualifying it once" $
        property $
          QC.forAll ((,) <$> genStoreDir <*> QC.oneof [genOutsideStore, genDriveQualified, (defaultStoreDirText <>) <$> genStoreTail]) $ \(sd, path) ->
            qualifyPathText sd (qualifyPathText sd path) QC.=== qualifyPathText sd path,
      -- The reason this takes a store dir at all: a caller given one must
      -- read from it, not from the platform default.
      runTest "store text maps into a redirected store dir" $
        assertEqual
          "redirected"
          "/tmp/scratch-store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-x"
          (storeTextToFilePath (StoreDir "/tmp/scratch-store") "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-x"),
      -- Both sides must land in the SAME store dir.  Not the same string:
      -- storePathToFilePath joins with the native separator while
      -- storeTextToFilePath passes the canonical text's tail through, so
      -- the two spellings differ on Windows and open the same file.
      runTest "a redirected read lands in the same store as the write" $
        let redirected = StoreDir "/tmp/scratch-store"
            redirectedPath = StorePath {spHash = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", spName = "x"}
            readSide = storeTextToFilePath redirected (storePathToText defaultStoreDir redirectedPath)
            writeSide = storePathToFilePath redirected redirectedPath
            underRedirected p = unStoreDir redirected `isPrefixOf` p
         in assertEqual
              "both under the redirected store"
              (True, True, False)
              (underRedirected readSide, underRedirected writeSide, unStoreDir platformStoreDir `isPrefixOf` readSide),
      runTest "isCanonicalStoreText accepts both separators and rejects lookalikes" $
        assertEqual
          "predicate"
          [True, True, True, False, False]
          ( map
              isCanonicalStoreText
              ["/nix/store", "/nix/store/x", "/nix/store\\x", "/nix/storefoo", "C:\\nix\\store\\x"]
          ),
      runTestM "compressHash XORs byte i into position i mod the length" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genCompressCase $ \(len, bytes) ->
              BS.unpack (compressHash len (BS.pack bytes)) QC.=== compressHashModel len bytes
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      -- Upstream's own fixture (makeNarInfo in libstore-tests/nar-info.cc
      -- and data/nar-info/json-1/impure.json at 2.35.4): foo, the NAR
      -- SHA-256 of "(...)", referencing bar and itself, is n5wkd9...-foo,
      -- so the type upstream hashes is source, then each reference after
      -- a colon.
      runTest "a source path's type is upstream's: source, then each reference after a colon" $
        assertEqual
          "upstream's fixture"
          (Right "n5wkd9frr45pa74if5gpz9j7mifg27fh")
          (spHash <$> Hash.makeStorePath defaultStoreDir "source:/nix/store/g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar:self" (sha256Digest "(...)") "foo"),
      runTestM "a source path appends its references in path order, each once" $
        property $
          QC.forAll ((,) <$> QC.resize 4 (QC.listOf (genFixturePath "")) <*> genSourceDigest) $ \(refs, digest) ->
            Hash.makeSourcePath "profile" digest (Set.fromList refs)
              QC.=== Hash.makeStorePath defaultStoreDir ("source" <> T.concat [":" <> storePathToText defaultStoreDir r | r <- sort (nub refs)]) digest "profile",
      runTestM "a NAR SHA-256 fixed output is a source path with no references, its type source alone" $
        property $
          QC.forAll ((,) <$> genDrvName <*> genSourceDigest) $ \(name, digest) ->
            makeFixedOutputPath name "sha256" NarIngestion digest
              QC.=== Hash.makeSourcePath name digest Set.empty
              QC..&&. Hash.makeSourcePath name digest Set.empty QC.=== Hash.makeStorePath defaultStoreDir "source" digest name,
      -- Upstream's makeFixedOutputPath of a FixedOutputInfo
      -- (store-dir-config.cc at 2.36.0), under every algorithm and
      -- method: with no references it is the path makeFixedOutputPath
      -- gives, and with some it is their source path under a NAR's
      -- SHA-256 and refused under any other hash.
      runTestM "a fixed output with no references is makeFixedOutputPath's path, and one with references their source path under a NAR SHA-256 and refused otherwise" $
        property $
          QC.forAll ((,,,,) <$> genDrvName <*> QC.resize 4 (QC.listOf1 (genFixturePath "")) <*> genSourceDigest <*> QC.elements ["md5", "sha1", "sha256", "sha512"] <*> QC.elements [FlatIngestion, NarIngestion]) $ \(name, refs, digest, algo, method) ->
            let made = Hash.makeFixedOutputPathWithReferences name algo method digest
                pathOrRefusal = either (Left . badStorePathText) Right
                withReferences
                  | algo == "sha256" && method == NarIngestion = pathOrRefusal (Hash.makeSourcePath name digest (Set.fromList refs))
                  | otherwise = Left ("fixed output derivation '" <> name <> "' is not allowed to refer to other store paths.\nYou may need to use the 'unsafeDiscardReferences' derivation attribute, see the manual for more details.")
             in made Set.empty QC.=== pathOrRefusal (makeFixedOutputPath name algo method digest)
                  QC..&&. made (Set.fromList refs) QC.=== withReferences
    ]
  where
    genSourceDigest = sha256Digest . BS.pack <$> QC.resize 16 (QC.listOf QC.arbitrary)
    -- Lengths on both sides of the input's, so the last chunk is short,
    -- whole or absent, and below one, where there is nothing to fold into.
    genCompressCase = (,) <$> QC.choose (-1, 40) <*> QC.resize 70 (QC.listOf QC.arbitrary)
    property :: (QC.Testable prop) => prop -> IO TestResult
    property prop = do
      result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
      pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
    genDrive = QC.elements ["C:", "D:", "z:"]
    -- What follows the drive in a Windows store directory, either spelling.
    genDriveDirTail = QC.elements ["\\nix\\store", "\\s", "/s/store"]
    genPosixStoreDir = StoreDir <$> QC.elements ["/nix/store", "/tmp/scratch-store", "/s"]
    genStoreDir = QC.oneof [genPosixStoreDir, (\drive dirTail -> StoreDir (T.unpack (drive <> dirTail))) <$> genDrive <*> genDriveDirTail]
    -- Segments that spell the store, and its lookalikes, when they lead.
    genSegments = QC.listOf (QC.elements ["a", "src", "f.txt", "nix", "store", "storefoo", "x y"])
    genDriveQualified = (\drive segments -> drive <> "/" <> T.intercalate "/" segments) <$> genDrive <*> genSegments
    -- Rooted paths with no drive that are not store text, @/@ and @/nix@
    -- among them.
    genOutsideStore = ((\segments -> "/" <> T.intercalate "/" segments) <$> genSegments) `QC.suchThat` (not . isCanonicalStoreText)
    -- What follows @/nix/store@ in store text.
    genStoreTail = QC.oneof [pure "", (\sep segments -> sep <> T.intercalate "/" segments) <$> QC.elements ["/", "\\"] <*> genSegments]

-- ---------------------------------------------------------------------------
-- Tests: the store directory's spelling
-- ---------------------------------------------------------------------------

-- | The spelling a store directory is keyed by ('canonicalStoreDirOn'),
-- under each host's rules on whatever host the suite runs on.
testStoreDirSpelling :: IO [Bool]
testStoreDirSpelling = do
  putStrLn "store/dir-spelling"
  sequence
    [ runTest "a Windows drive is the root, and the names after it collapse" $
        spelled
          WindowsHost
          [ ("C:\\nix\\store", "C:\\nix\\store"),
            ("C:\\nix\\store\\", "C:\\nix\\store"),
            ("c:\\nix\\store", "c:\\nix\\store"),
            ("C:\\nix\\.\\a\\..\\store", "C:\\nix\\store"),
            ("C:\\", "C:\\"),
            ("C:\\nix\\..", "C:\\")
          ],
      runTest "a Windows share is the root, and the names after it collapse" $
        spelled
          WindowsHost
          [ ("\\\\host\\share\\nix\\store", "\\\\host\\share\\nix\\store"),
            ("\\\\host\\share\\nix\\store\\", "\\\\host\\share\\nix\\store"),
            ("\\\\host\\share\\nix\\.\\a\\..\\store", "\\\\host\\share\\nix\\store"),
            ("\\\\host\\share", "\\\\host\\share\\"),
            ("\\\\host\\share\\", "\\\\host\\share\\")
          ],
      runTest "a Windows verbatim drive is the root, and the names after it collapse" $
        spelled
          WindowsHost
          [ ("\\\\?\\C:\\nix\\store", "\\\\?\\C:\\nix\\store"),
            ("\\\\?\\C:\\nix\\.\\a\\..\\store\\", "\\\\?\\C:\\nix\\store"),
            ("\\\\?\\C:\\", "\\\\?\\C:\\"),
            ("\\\\?\\c:\\nix", "\\\\?\\c:\\nix")
          ],
      runTest "a Windows verbatim share is the root, and the names after it collapse" $
        spelled
          WindowsHost
          [ ("\\\\?\\UNC\\host\\share\\nix\\store", "\\\\?\\UNC\\host\\share\\nix\\store"),
            ("\\\\?\\UNC\\host\\share\\nix\\.\\a\\..\\store\\", "\\\\?\\UNC\\host\\share\\nix\\store"),
            ("\\\\?\\UNC\\host\\share", "\\\\?\\UNC\\host\\share\\"),
            ("\\\\?\\unc\\host\\share\\nix", "\\\\?\\unc\\host\\share\\nix")
          ],
      runTest "a Windows device or volume name behind a prefix is the root" $
        spelled
          WindowsHost
          [ ("\\\\.\\C:\\nix\\..\\..\\x", "\\\\.\\C:\\x"),
            ("\\\\?\\Volume{1}\\nix\\store\\", "\\\\?\\Volume{1}\\nix\\store"),
            ("\\\\?\\C:", "\\\\?\\C:\\")
          ],
      runTest "a Windows root with names missing ends where the path does" $
        spelled
          WindowsHost
          [ ("\\\\host", "\\\\host"),
            ("\\\\host\\", "\\\\host"),
            ("\\\\", "\\\\"),
            ("\\\\?\\UNC\\host", "\\\\?\\UNC\\host")
          ],
      runTest "a .. on Windows stops at the root, whatever the root" $
        spelled
          WindowsHost
          [ ("C:\\..\\..\\nix", "C:\\nix"),
            ("\\\\host\\share\\..\\..\\nix", "\\\\host\\share\\nix"),
            ("\\\\host\\share\\nix\\..\\..", "\\\\host\\share\\"),
            ("\\\\?\\C:\\nix\\..\\..\\..\\store", "\\\\?\\C:\\store"),
            ("\\\\?\\UNC\\host\\share\\..\\nix", "\\\\?\\UNC\\host\\share\\nix")
          ],
      runTest "repeated separators and forward slashes are single backslashes on Windows, in the root too" $
        spelled
          WindowsHost
          [ ("C:\\\\nix\\\\\\store", "C:\\nix\\store"),
            ("C:/nix//store/", "C:\\nix\\store"),
            ("C:\\nix/store", "C:\\nix\\store"),
            ("C://nix", "C:\\nix"),
            ("//host/share/nix//store", "\\\\host\\share\\nix\\store"),
            ("\\\\host\\\\share\\\\nix", "\\\\host\\share\\nix"),
            ("\\\\?\\UNC\\host\\\\share\\nix", "\\\\?\\UNC\\host\\share\\nix")
          ],
      runTest "a rooted Windows path with no drive keeps its root" $
        spelled WindowsHost [("\\nix\\store", "\\nix\\store"), ("/nix//store/", "\\nix\\store"), ("\\", "\\")],
      runTest "a POSIX path has one root, however many separators lead it, and the names after it collapse" $
        spelled
          PosixHost
          [ ("/nix/store", "/nix/store"),
            ("/nix/store/", "/nix/store"),
            ("//nix//store", "/nix/store"),
            ("///", "/"),
            ("/nix/./a/../store", "/nix/store"),
            ("/../..", "/"),
            ("//host/share/nix/store", "/host/share/nix/store")
          ],
      runTest "on POSIX a backslash and a drive are names" $
        spelled
          PosixHost
          [ ("/nix\\store\\..", "/nix\\store\\.."),
            ("/C:/nix/..", "/C:"),
            ("/\\\\host\\share\\..\\x", "/\\\\host\\share\\..\\x"),
            ("//?/C:/nix", "/?/C:/nix")
          ],
      runTest "a path with no root collapses as a relative one whose leading .. drop" $
        spelled PosixHost [("a/../../b", "b")] `andThen` spelled WindowsHost [("a\\..\\..\\b", "b")],
      -- The edge: the directory is made absolute by the system, then
      -- spelled by the host's rules.
      runTestM "a store directory is keyed by the spelling of the host it is opened on, a share and a verbatim path among them on Windows" $ do
        let cases = case currentHost of
              WindowsHost ->
                [ ("\\\\host\\share\\nix\\..\\store\\", "\\\\host\\share\\store"),
                  ("\\\\?\\C:\\nix\\.\\store\\", "\\\\?\\C:\\nix\\store"),
                  ("\\\\?\\UNC\\host\\share\\nix\\store", "\\\\?\\UNC\\host\\share\\nix\\store"),
                  ("C:/nix//store/", "C:\\nix\\store")
                ]
              PosixHost -> [("/nix//store/../s/", "/nix/s"), ("//nix/./store", "/nix/store")]
        spellings <- traverse (fmap unStoreDir . canonicalStoreDir . StoreDir . fst) cases
        pure (assertEqual "spellings" (map snd cases) spellings),
      runTestM "a Windows root is kept, however its separators are spelled, and the names after it have none above it" $
        property $
          QC.forAll genWindowsRooted $ \(root, given, names) ->
            let (start, after) = splitAt (length root) (spelling WindowsHost given)
                keptNames = if null after then [] else map T.unpack (T.splitOn "\\" (T.pack after))
             in start QC.=== root
                  QC..&&. QC.counterexample ("the names after the root: " <> show keptNames) (all (`notElem` ["", ".", ".."]) keptNames)
                  QC..&&. QC.counterexample ("a forward slash after the root: " <> after) ('/' `notElem` after)
                  QC..&&. QC.counterexample ("names not among those given: " <> show keptNames) (keptNames `isSubsequenceOf` names),
      runTestM "a POSIX path is spelled as the text collapse spells it" $
        property $
          QC.forAll genPosixRooted $ \given ->
            spelling PosixHost given QC.=== T.unpack (canonPathValueOn PosixHost (T.pack given)),
      runTestM "a path on a Windows drive is spelled as the text collapse spells it, with backslashes" $
        property $
          QC.forAll genDriveRooted $ \given ->
            spelling WindowsHost given QC.=== map backslashed (T.unpack (canonPathValueOn WindowsHost (T.pack given))),
      runTestM "the spelling of an absolute path is its own spelling, on both hosts" $
        property $
          QC.forAll (QC.oneof [(,) PosixHost <$> genPosixRooted, (,) WindowsHost <$> genWindowsAbsolute, (\(_, given, _) -> (WindowsHost, given)) <$> genWindowsRooted]) $ \(host, given) ->
            spelling host (spelling host given) QC.=== spelling host given
    ]
  where
    spelling host given = unStoreDir (canonicalStoreDirOn host (StoreDir given))
    spelled host cases =
      allFailures [assertEqual (T.pack (show given)) expected (spelling host given) | (given, expected) <- cases]
    property :: (QC.Testable prop) => prop -> IO TestResult
    property prop = do
      result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
      pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
    backslashed c = if c == '/' then '\\' else c
    -- What stands between two names, or two parts of a root, where
    -- Windows reads either separator, once or repeated.
    genSeparator = QC.elements ["\\", "/", "\\\\", "//"]
    -- A root as a path spells it, and the spelling it is kept in.
    genRoot = do
      (first, second, third) <- (,,) <$> genSeparator <*> genSeparator <*> genSeparator
      QC.elements
        [ ("C:" <> first, "C:\\"),
          ("d:" <> first, "d:\\"),
          ("\\\\host" <> first <> "share" <> second, "\\\\host\\share\\"),
          ("//host" <> first <> "share" <> second, "\\\\host\\share\\"),
          ("\\\\?\\C:" <> first, "\\\\?\\C:\\"),
          ("\\\\.\\C:" <> first, "\\\\.\\C:\\"),
          ("\\\\?\\Volume{1}" <> first, "\\\\?\\Volume{1}\\"),
          ("\\\\?\\UNC" <> first <> "host" <> second <> "share" <> third, "\\\\?\\UNC\\host\\share\\"),
          (take 1 first, "\\")
        ]
    -- A root, the path it leads, and the names it holds after the root,
    -- among them the ones that climb and the ones that look like a root.
    genWindowsRooted = do
      (spelledRoot, root) <- genRoot
      names <- QC.listOf (QC.elements ["a", "nix", ".", "..", "C:", "?", "UNC"])
      separators <- QC.vectorOf (length names) genSeparator
      pure (root, spelledRoot <> concat (zipWith (<>) names separators), names)
    genPosixRooted = ("/" <>) . concat <$> QC.listOf (QC.elements ["/", "//", ".", "..", "a", "b", "\\", "C:", "x y", "?"])
    genDriveRooted = do
      drive <- QC.elements ["C:", "d:"]
      separator <- QC.elements ["\\", "/"]
      rest <- concat <$> QC.listOf (QC.elements ["\\", "/", "\\\\", ".", "..", "a", "b", "C:", "D:", "x y", "?"])
      pure (drive <> separator <> rest)
    -- Text that opens as an absolute Windows path does, and goes on with
    -- the pieces of every root and every name.
    genWindowsAbsolute = do
      opening <- QC.elements ["\\", "/", "\\\\", "//", "\\\\\\", "C:", "C:\\", "d:/"]
      rest <- concat <$> QC.listOf (QC.elements ["\\", "/", "\\\\", "//", ".", "..", "a", "C:", "d:", "?", "UNC", "host", "share"])
      pure (opening <> rest)

-- | Upstream's @compressHash@ loop (hash.cc), one byte at a time.
compressHashModel :: Int -> [Word8] -> [Word8]
compressHashModel len bytes =
  [foldl' xor 0 [b | (i, b) <- zip [0 :: Int ..] bytes, i `mod` len == j] | j <- [0 .. len - 1]]

-- ---------------------------------------------------------------------------
-- Tests: import and IO builtins (IO)
-- ---------------------------------------------------------------------------

-- | A tree holding a directory the walk cannot list.  The walk fails as a
-- 'NAR.NarWalkError', not an 'IOException', so a caller that reads an
-- unreadable tree as no tree must catch both, which
-- 'ExecBit.serialiseIfReadable' does.  Skipped where a directory without
-- read permission can still be listed (as root, or on Windows).
testSerialiseIfReadableIO :: IO [Bool]
testSerialiseIfReadableIO = do
  putStrLn "store/serialise-if-readable-io"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-serialise-if-readable"
      locked = root </> "locked"
      listable = Dir.setOwnerReadable True (Dir.setOwnerSearchable True (Dir.setOwnerWritable True Dir.emptyPermissions))
      unlistable = Dir.setOwnerSearchable True Dir.emptyPermissions
  -- A run that died while the directory was unlistable left it so, and it
  -- cannot be emptied until it is listable again.
  leftLocked <- Dir.doesDirectoryExist locked
  when leftLocked (Dir.setPermissions locked listable)
  Dir.removePathForcibly root
  createDirectoryIfMissing True locked
  BS.writeFile (locked </> "file") "f"
  readable <- ExecBit.serialiseIfReadable processCaseHack root
  let checks =
        [ runTestM "serialiseIfReadable archives a tree it can read" $
            pure (if isJust readable then Pass else Fail "a readable tree read as no tree"),
          runTestM "a directory the walk cannot list fails the walk as a NarWalkError" $ do
            walked <- try (ExecBit.serialiseFromPath processCaseHack root) :: IO (Either NAR.NarWalkError NAR.NarEntry)
            pure $ case walked of
              Left failure -> assertEqual "walk-access" NAR.WalkListDirectory (NAR.nweAccess failure)
              Right _ -> Fail "the walk archived a directory it cannot list",
          runTestM "serialiseIfReadable reads a tree it cannot list as no tree" $ do
            unread <- ExecBit.serialiseIfReadable processCaseHack root
            pure (if isNothing unread then Pass else Fail "an unlistable tree was archived")
        ]
      probeThenCheck = do
        probe <- try (Dir.listDirectory locked) :: IO (Either IOException [FilePath])
        case probe of
          Right _ -> [] <$ putStrLn "  SKIP  a directory without read permission can be listed here"
          Left _ -> sequence checks
  -- Read permission is restored however the checks end, and the tree
  -- removed after it.
  bracket_ (Dir.setPermissions locked unlistable) (Dir.setPermissions locked listable) probeThenCheck
    `finally` Dir.removePathForcibly root

-- ---------------------------------------------------------------------------
-- Tests: per-store-path locks (the substitution race)
-- ---------------------------------------------------------------------------

-- | Watchdog for the concurrent-substitution race: generous, because a
-- lock-protocol regression shows up as a hang, never as a fast wrong
-- answer.
raceWatchdogMicros :: Int
raceWatchdogMicros = 30 * 1000000

-- | How long a delete gets to (wrongly) finish while the path lock is
-- held elsewhere: long enough that an unlocked delete of one tiny tree
-- always completes inside it, while a correctly blocked delete waits
-- until the release that follows the probe.
deleteLockProbeMicros :: Int
deleteLockProbeMicros = 500 * 1000

-- | The executable bit's own representation, independent of any store.
--
-- Every assertion here is platform-agnostic on purpose: the module's whole
-- point is that a caller asks 'ExecBit' rather than the filesystem, so the
-- same questions must have the same answers on Windows and on Unix even
-- though the bit is kept in different places.
testExecBit :: IO [Bool]
testExecBit = do
  putStrLn "store/exec-bit"
  sequence
    [ -- The round-trip the representation exists for: what was marked
      -- reads back marked, and an unmarked sibling stays unmarked.
      runTestM "exec mark round-trips through isExecutable" $ do
        dir <- freshExecBitDir "roundtrip"
        let marked = dir </> "tool"
            plain = dir </> "data"
        BS.writeFile marked "#!x"
        BS.writeFile plain "hello"
        ExecBit.markExecutable marked
        isMarked <- ExecBit.isExecutable marked
        isPlain <- ExecBit.isExecutable plain
        forceRemoveIfExists dir
        pure $ case (isMarked, isPlain) of
          (True, False) -> Pass
          (False, _) -> Fail "a marked file did not read back executable"
          (_, True) -> Fail "an unmarked file read back executable",
      -- On POSIX a read by the path and the mode the walk read give the same
      -- bit unless a directory on the way is swapped for a symlink during
      -- the walk, which a test cannot time, so the choice is checked directly.
      runTest "the walk takes the executable flag from the mode on POSIX and from the stream on Windows" $
        case (SI.os == "mingw32", NAR.soExecBit (ExecBit.serialiseOptions NAR.defaultCaseHack)) of
          (False, NAR.ExecBitFromMode) -> Pass
          (True, NAR.ExecBitFromPath _) -> Pass
          (False, NAR.ExecBitFromPath _) -> Fail "expected ExecBitFromMode on POSIX, got ExecBitFromPath"
          (True, NAR.ExecBitFromMode) -> Fail "expected ExecBitFromPath on Windows, got ExecBitFromMode",
      -- On Unix the flag is the owner-execute bit of the file's own mode,
      -- as upstream's dump reads it, whatever the group's and others' bits.
      runTestM "on Unix the flag is the owner-execute bit of the file's mode" $
        if SI.os == "mingw32"
          then pure Pass
          else do
            dir <- freshExecBitDir "owner-bit"
            let file = dir </> "f"
            BS.writeFile file "x"
            flags <- forM ["644", "744", "611", "100", "755"] $ \mode -> do
              Proc.callProcess "/bin/chmod" [mode, file]
              (,) mode <$> ExecBit.isExecutable file
            Proc.callProcess "/bin/chmod" ["644", file]
            forceRemoveIfExists dir
            pure (assertEqual "flags" [("644", False), ("744", True), ("611", False), ("100", True), ("755", True)] flags),
      -- An access control entry on macOS can refuse the owner execution of
      -- a file whose mode allows it: access(2) then says no, and the flag
      -- is still the mode's.
      runTestM "on macOS a file whose access control refuses execution keeps its mode's flag" $
        if SI.os /= "darwin"
          then pure Pass
          else do
            dir <- freshExecBitDir "acl"
            let file = dir </> "f"
            BS.writeFile file "#!x"
            Proc.callProcess "/bin/chmod" ["755", file]
            Proc.callProcess "/bin/chmod" ["+a", "everyone deny execute", file]
            refused <- not . Dir.executable <$> Dir.getPermissions file
            flag <- ExecBit.isExecutable file
            Proc.callProcess "/bin/chmod" ["-N", file]
            forceRemoveIfExists dir
            pure (assertEqual "access refuses, the flag stays" (True, True) (refused, flag)),
      -- copyExecMark out of a sealed store path.  canonicalizeMetadata is
      -- what placing an output does, and on Windows copyFile propagates that
      -- attribute to the copy, where a mark cannot be written until it is
      -- cleared again.  The source must also survive read-only.
      runTestM "exec mark survives a copy out of a read-only source" $ do
        dir <- freshExecBitDir "copy"
        let src = dir </> "tool"
            dest = dir </> "tool-copy"
        BS.writeFile src "#!x"
        ExecBit.markExecutable src
        canonicalizeMetadata src
        Dir.copyFile src dest
        ExecBit.copyExecMark src dest
        copied <- ExecBit.isExecutable dest
        srcStillExec <- ExecBit.isExecutable src
        -- Unseal before cleanup: a read-only file resists removal on
        -- Windows the same way it resists a stream write.
        Dir.getPermissions src >>= Dir.setPermissions src . Dir.setOwnerWritable True
        forceRemoveIfExists dir
        pure $ case (copied, srcStillExec) of
          (True, True) -> Pass
          (False, _) -> Fail "the copy lost its exec mark"
          (_, False) -> Fail "sealing the source dropped its exec mark",
      -- The serialiser reads the mark, not the file's permissions: this is
      -- the flag a NAR carries, and on Windows getPermissions would answer
      -- from the extension instead.
      runTestM "serialiseFromPath reports the marked flag" $ do
        dir <- freshExecBitDir "serialise"
        let marked = dir </> "tool"
        BS.writeFile marked "#!x"
        BS.writeFile (dir </> "data") "hello"
        ExecBit.markExecutable marked
        entry <- ExecBit.serialiseFromPath processCaseHack dir
        forceRemoveIfExists dir
        pure $ case entry of
          NAR.NarDirectory entries ->
            assertEqual
              "flags of (data, tool)"
              [("data", False), ("tool", True)]
              [(n, e) | (n, NAR.NarRegular e _) <- entries]
          other -> Fail ("expected a directory entry, got: " <> T.pack (show other)),
      -- The sink and the verifier must read one source of truth.  A
      -- substituted tree is written through markExecutable and its hash
      -- rechecked on disk, so if narHashOfPath consulted the filesystem's
      -- own idea of executability instead, every path holding a marked
      -- file would be downloaded, rejected and deleted.
      runTestM "narHashOfPath agrees with the serialiser it verifies" $ do
        dir <- freshExecBitDir "hash"
        let marked = dir </> "tool"
        BS.writeFile marked "#!x"
        BS.writeFile (dir </> "data") "hello"
        ExecBit.markExecutable marked
        streamed <- ExecBit.narHashOfPath processCaseHack dir
        fromEntry <- NAR.narHash <$> ExecBit.serialiseFromPath processCaseHack dir
        -- A control on the same axis: an unmarked tree must hash
        -- differently, or agreement above would prove nothing.
        unmarkedDir <- freshExecBitDir "hash-plain"
        BS.writeFile (unmarkedDir </> "tool") "#!x"
        BS.writeFile (unmarkedDir </> "data") "hello"
        unmarked <- ExecBit.narHashOfPath processCaseHack unmarkedDir
        forceRemoveIfExists dir
        forceRemoveIfExists unmarkedDir
        pure $
          if streamed /= fromEntry
            then Fail "the verifier's hash disagrees with the serialiser's"
            else
              if streamed == unmarked
                then Fail "the exec mark did not reach the hash at all"
                else Pass,
      -- correct/ recurses by name, and a non-ASCII name must survive that
      -- recursion: decoding it a byte at a time names a file that is not
      -- there and the mark silently reads as absent.
      runTestM "a non-ASCII directory name keeps its child's mark" $ do
        dir <- freshExecBitDir "utf8"
        let sub = dir </> "\955-dir"
            marked = sub </> "\955-tool"
        createDirectoryIfMissing True sub
        BS.writeFile marked "#!x"
        ExecBit.markExecutable marked
        entry <- ExecBit.serialiseFromPath processCaseHack dir
        forceRemoveIfExists dir
        pure $ case entry of
          NAR.NarDirectory [(_, NAR.NarDirectory [(_, NAR.NarRegular True _)])] -> Pass
          other -> Fail ("expected one marked child, got: " <> T.pack (show other)),
      -- On Windows the mark is the stream after the file's name and a
      -- colon, and a name of one letter with that colon is spelled like a
      -- drive: a reader that rebuilds the path from its components takes
      -- it for one and looks at the root of the drive.
      runTestM "a file whose name is one letter reads back its exec mark, and its NAR carries it" $ do
        dir <- freshExecBitDir "one-letter"
        let marked = dir </> "f"
            plain = dir </> "g"
        BS.writeFile marked "#!x"
        BS.writeFile plain "hello"
        ExecBit.markExecutable marked
        flags <- traverse ExecBit.isExecutable [marked, plain]
        entry <- ExecBit.serialiseFromPath processCaseHack dir
        forceRemoveIfExists dir
        pure $
          assertEqual "flags of (f, g)" [True, False] flags
            `andThen` case entry of
              NAR.NarDirectory entries ->
                assertEqual "the NAR's flags" [("f", True), ("g", False)] [(n, e) | (n, NAR.NarRegular e _) <- entries]
              other -> Fail ("expected a directory entry, got: " <> T.pack (show other)),
      -- Upstream's dump refuses an entry 64 levels below the root, the
      -- root at 0, before reading it, and no parser accepts its archive,
      -- so neither the walk nor a reader of what is on disk takes it.
      runTestM "the walk refuses an entry 64 levels below the root in upstream's words" $ do
        dir <- freshExecBitDir "deep"
        let parent = foldl (</>) dir (replicate 63 "d")
            deepest = parent </> "f"
        createDirectoryIfMissing True parent
        BS.writeFile deepest "f"
        walked <- try (ExecBit.serialiseFromPath processCaseHack dir) :: IO (Either IOException NAR.NarEntry)
        readBack <- ExecBit.serialiseIfReadable processCaseHack dir
        forceRemoveIfExists dir
        pure $ case walked of
          Left refusal ->
            assertEqual
              "refusal, and the tree read as no tree"
              ("path '" <> T.pack deepest <> "' exceeds maximum NAR directory depth of 64", True)
              (T.pack (ioeGetErrorString refusal), isNothing readBack)
          Right _ -> Fail "the walk archived an entry 64 levels down"
    ]

-- | An empty scratch directory for one 'testExecBit' case.
freshExecBitDir :: String -> IO FilePath
freshExecBitDir name = do
  tmpBase <- getTemporaryDirectory
  let dir = tmpBase </> ("nova-nix-test-execbit-" ++ name)
  forceRemoveIfExists dir
  createDirectoryIfMissing True dir
  pure dir

-- | The DACL a lock file is given on Windows when nova-nix runs as the
-- user given: full control for that user, SYSTEM and Administrators, each
-- once, and nothing for anyone else, its entries sorted ('daclAsSet').
trustedLockDacl :: Maybe Text -> Dacl
trustedLockDacl user = Dacl True (sort [DaclEntry 0 0 0x1F01FF sid | sid <- nub [user, Just "S-1-5-18", Just "S-1-5-32-544"]])

-- | A DACL with its entries sorted, to compare as a set: their order
-- grants nothing.
daclAsSet :: Dacl -> Dacl
daclAsSet dacl = dacl {daclEntries = sort (daclEntries dacl)}

testPathLocks :: IO [Bool]
testPathLocks = do
  putStrLn "store/path-locks"
  sequence
    [ -- Two independent handles on one path lock exclude each other -
      -- the guarantee flock and LockFileEx share, and exactly the shape
      -- of two processes contending for one store path.
      runTestM "path lock excludes a second handle" $ do
        tmpBase <- getTemporaryDirectory
        let lockRoot = tmpBase </> "nova-nix-test-lock-excl"
        forceRemoveIfExists lockRoot
        createDirectoryIfMissing True lockRoot
        let dir = StoreDir lockRoot
            sp = StorePath (T.replicate 32 "a") "lockee"
        held <- acquirePathLock testLogger dir sp
        second <- tryAcquirePathLock dir sp
        releasePathLock held
        third <- tryAcquirePathLock dir sp
        mapM_ releasePathLock second
        mapM_ releasePathLock third
        forceRemoveIfExists lockRoot
        pure $ case (second, third) of
          (Nothing, Just _) -> Pass
          (Just _, _) -> Fail "a second handle acquired a held lock"
          (Nothing, Nothing) -> Fail "release did not free the lock",
      -- Where builds run as accounts that can write the store's
      -- directory a lock file there could be made by one of them first, so
      -- on Windows a path's lock is in the state directory, which only the
      -- service writes; elsewhere it is beside the path, as upstream's is.
      -- Either way the name says which path it guards.
      runTestM "a path's lock file is in the state directory on Windows and beside the path elsewhere, and its name says which path it guards" $ do
        let dir = StoreDir "store-root"
            sp = StorePath (T.replicate 32 "a") "lockee"
            lockPath = pathLockFilePath dir sp
            wantedDirectory
              | SI.os == "mingw32" = unStoreDir dir </> metaDirName </> locksDirName
              | otherwise = unStoreDir dir
        pure $
          assertEqual "the directory" wantedDirectory (takeDirectory lockPath)
            `andThen` assertEqual "the path it guards" (Just (T.pack (takeFileName (storePathToFilePath dir sp)))) (lockedPathOf (T.pack (takeFileName lockPath))),
      -- A lock file is created open to its owner alone, as upstream's
      -- openLockFile creates one 0600, so no other user can open it to
      -- hold the lock: on Windows, which has no mode to read, with a
      -- protected DACL that grants the user, SYSTEM and Administrators
      -- full control and no one else anything, where the store's directory
      -- would pass down read access for Users.
      runTestM "a path lock's file and the store's gc.lock are open to the accounts trusted with the store alone" $ do
        tmpBase <- getTemporaryDirectory
        let lockRoot = tmpBase </> "nova-nix-test-lock-mode"
            dir = StoreDir lockRoot
            sp = StorePath (T.replicate 32 "a") "lockee"
            storeRoot = StoreDir (lockRoot </> "store")
            lockFiles = [pathLockFilePath dir sp, gcLockFilePath storeRoot]
        forceRemoveIfExists lockRoot
        createDirectoryIfMissing True lockRoot
        acquirePathLock testLogger dir sp >>= releasePathLock
        openStore testLogger storeRoot >>= closeStore
        modes <- mapM (fmap (fmap nsPermissions) . nodeStatus) lockFiles
        dacls <- mapM entryDacl lockFiles
        trusted <- trustedLockDacl <$> processUserSid
        forceRemoveIfExists lockRoot
        pure $ case (modes, dacls) of
          ([Just 0o600, Just 0o600], [Nothing, Nothing]) -> Pass
          ([Nothing, Nothing], [Just pathDacl, Just gcDacl])
            | daclAsSet pathDacl == trusted && daclAsSet gcDacl == trusted -> Pass
          _ -> Fail ("lock file modes " <> T.pack (show modes) <> " and DACLs " <> T.pack (show dacls) <> ", wanted 0600 or the trusted accounts' alone"),
      -- A lock file already there that a trusted account owns is given the
      -- trusted accounts' DACL when it is locked, its owner kept; on POSIX
      -- it keeps its mode, as upstream leaves it.  The file is made in a
      -- store directory, whose DACL passes it read access for Users.
      runTestM "a lock file already there is given the trusted accounts' DACL on Windows when it is locked, its owner kept, and keeps its mode on POSIX" $ do
        tmpBase <- getTemporaryDirectory
        let lockRoot = tmpBase </> "nova-nix-test-lock-narrow"
            dir = StoreDir lockRoot
            sp = StorePath (T.replicate 32 "b") "narrowed"
            lockPath = pathLockFilePath dir sp
        forceRemoveIfExists lockRoot
        createDirectoryWith StoreAccess lockRoot
        prepareLockDirectory dir
        BS.writeFile lockPath ""
        modeBefore <- fmap nsPermissions <$> nodeStatus lockPath
        daclBefore <- entryDacl lockPath
        ownerBefore <- entryOwner lockPath
        acquirePathLock testLogger dir sp >>= releasePathLock
        modeAfter <- fmap nsPermissions <$> nodeStatus lockPath
        daclAfter <- entryDacl lockPath
        ownerAfter <- entryOwner lockPath
        trusted <- trustedLockDacl <$> processUserSid
        forceRemoveIfExists lockRoot
        pure $ case (daclBefore, daclAfter) of
          (Nothing, Nothing) -> assertEqual "mode kept" modeBefore modeAfter
          (Just before, Just after)
            | daclAsSet before /= trusted && daclAsSet after == trusted -> assertEqual "owner kept" ownerBefore ownerAfter
          _ -> Fail ("lock file DACL " <> T.pack (show daclBefore) <> " became " <> T.pack (show daclAfter) <> ", wanted the trusted accounts' alone"),
      -- The already-valid short-circuit: a path registered by the time
      -- its substitute is fetched is adopted as SubstAlreadyValid with no
      -- NAR request and no disk writes, and the lock is released.
      runTestM "fetching a substitute adopts an already-valid path untouched, asking for no NAR" $ do
        let sp = StorePath (T.replicate 32 "c") "validpath"
        case servedPaths [(sp, [])] of
          Left err -> pure (Fail (T.pack err))
          Right (key, serve) ->
            withBinaryCache (\target _ -> serve target) $ \base requests -> do
              tmpBase <- getTemporaryDirectory
              let tmpStore = tmpBase </> "nova-nix-test-lock-valid"
                  destPath = storePathToFilePath (StoreDir tmpStore) sp
              forceRemoveIfExists tmpStore
              store <- openStore testLogger (StoreDir tmpStore)
              createDirectoryIfMissing True destPath
              BS.writeFile (destPath </> "payload") "registered bytes"
              reg <- registrationFor store sp Nothing []
              registerPath (stDB store) reg
              result <- offeredThenFetched defaultTransferPolicy (ioRetryEffects testLogger) store [Subst.CacheConfig base [key] [] Subst.RequireSigs] sp
              survivor <- BS.readFile (destPath </> "payload")
              -- The short-circuit released the lock, so the path must be
              -- lockable again at once.
              reLock <- tryAcquirePathLock (StoreDir tmpStore) sp
              mapM_ releasePathLock reLock
              closeStore store
              forceRemoveIfExists tmpStore
              seen <- requests
              pure $ case (result, reLock) of
                (Subst.SubstAlreadyValid, Just _)
                  | survivor /= "registered bytes" -> Fail "tree touched during already-valid adoption"
                  | seen /= [narInfoRequest sp] -> Fail ("expected the narinfo request alone, got: " <> T.pack (show seen))
                  | otherwise -> Pass
                (Subst.SubstAlreadyValid, Nothing) -> Fail "lock still held after already-valid return"
                (other, _) -> Fail ("expected SubstAlreadyValid, got: " <> T.pack (show other)),
      -- The strict pipeline honors the same short-circuit: fed a
      -- DIFFERENT (self-consistent) NAR for an already-valid path, it
      -- must adopt the registered tree rather than overwrite it.
      runTestM "unpackAndVerify adopts an already-valid path untouched" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-lock-valid-strict"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let sp = StorePath (T.replicate 32 "d") "strictvalid"
            destPath = storePathToFilePath (StoreDir tmpStore) sp
        createDirectoryIfMissing True destPath
        BS.writeFile (destPath </> "payload") "registered bytes"
        reg <- registrationFor store sp Nothing []
        registerPath (stDB store) reg
        let differentNar = NAR.serialise (NAR.NarDirectory [("other", NAR.NarRegular False "different bytes")])
        result <- Subst.unpackAndVerify store sp (lockTestNarInfo sp differentNar) differentNar pure
        survivor <- BS.readFile (destPath </> "payload")
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          Subst.SubstAlreadyValid
            | survivor == "registered bytes" -> Pass
            | otherwise -> Fail "tree touched during already-valid adoption"
          other -> Fail ("expected SubstAlreadyValid, got: " <> T.pack (show other)),
      -- An interrupt that reaches the action a path's registration is
      -- handed to under its lock, as a daemon client's hang-up does,
      -- leaves through the lock's bracket as it came, and the lock is let
      -- go on the way.
      runTestM "an asynchronous exception the action under a path's lock throws escapes as one, and the lock is free after" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-lock-interrupted"
            sp = StorePath (T.replicate 32 "f") "interrupted"
            rawNar = NAR.serialise (NAR.NarDirectory [("data", NAR.NarRegular False "interrupted payload")])
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        outcome <- try (Subst.unpackAndVerify store sp (lockTestNarInfo sp rawNar) rawNar (const (throwIO (asyncExceptionToException (ErrorCall "hung up")))))
        reLock <- tryAcquirePathLock (StoreDir tmpStore) sp
        mapM_ releasePathLock reLock
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case (outcome :: Either SomeException (Subst.SubstResult ()), reLock) of
          (Left escaped, Just _)
            | Just (SomeAsyncException _) <- fromException escaped -> Pass
            | otherwise -> Fail ("escaped other than as an asynchronous exception: " <> T.pack (show escaped))
          (Left _, Nothing) -> Fail "the lock is still held after the action threw"
          (Right result, _) -> Fail ("the exception was folded into " <> T.pack (show result)),
      -- The race the locks exist for: two concurrent substitutions of
      -- one path, independent lock handles.  Exactly one materializes;
      -- the other waits at the lock and adopts the winner's registered
      -- path; the surviving tree is intact and registered once.
      runTestM "concurrent substitutions: one materializes, one adopts" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-lock-race"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let sp = StorePath (T.replicate 32 "e") "racepath"
            destPath = storePathToFilePath (StoreDir tmpStore) sp
            rawNar = NAR.serialise (NAR.NarDirectory [("data", NAR.NarRegular False "race payload")])
            -- Each attempt registers the path under its lock.
            attempt = Subst.unpackAndVerify store sp (lockTestNarInfo sp rawNar) rawNar (registerPath (stDB store))
        firstDone <- newEmptyMVar
        secondDone <- newEmptyMVar
        _ <- forkIO ((try attempt :: IO (Either SomeException (Subst.SubstResult ()))) >>= putMVar firstDone)
        _ <- forkIO ((try attempt :: IO (Either SomeException (Subst.SubstResult ()))) >>= putMVar secondDone)
        outcomeA <- timeout raceWatchdogMicros (takeMVar firstDone)
        outcomeB <- timeout raceWatchdogMicros (takeMVar secondDone)
        rowCount <- length <$> queryAllValidPaths (stDB store)
        onDisk <- NAR.serialiseFromPath destPath
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case (outcomeA, outcomeB) of
          (Just (Right resultA), Just (Right resultB)) ->
            let outcomes = [resultA, resultB]
                materialized = length [() | Subst.SubstArrived _ <- outcomes]
                adopted = length [() | Subst.SubstAlreadyValid <- outcomes]
             in if materialized == 1 && adopted == 1 && rowCount == 1 && NAR.serialise onDisk == rawNar
                  then Pass
                  else
                    Fail
                      ( "unexpected race outcome: "
                          <> T.pack (show outcomes)
                          <> ", registered rows: "
                          <> T.pack (show rowCount)
                      )
          other -> Fail ("a race attempt hung or threw: " <> T.pack (show other))
    ]
  where
    lockTestNarInfo sp rawNar =
      NarInfo.NarInfo
        { NarInfo.niStorePath = storePathToText defaultStoreDir sp,
          NarInfo.niUrl = "nar/lock-test.nar",
          NarInfo.niCompression = "none",
          NarInfo.niFileHash = Nothing,
          NarInfo.niFileSize = Nothing,
          NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes rawNar),
          NarInfo.niNarSize = fromIntegral (BS.length rawNar),
          NarInfo.niReferences = [],
          NarInfo.niDeriver = Nothing,
          NarInfo.niSigs = [],
          NarInfo.niCA = Nothing
        }

-- ---------------------------------------------------------------------------
-- Tests: Store.DB (Phase 2, Batch 1)
-- ---------------------------------------------------------------------------

-- | How many openings of one new store run at once, and how many new stores
-- are opened so.
openers, openingRounds :: Int
openers = 4
openingRounds = 12

-- | Helper: run a test with a temporary store DB, cleaning up after.
withTempStoreDB :: (StoreDir -> IO [Bool]) -> IO [Bool]
withTempStoreDB action = do
  tmpBase <- getTemporaryDirectory
  let tmpStore = tmpBase </> "nova-nix-test-store-db"
  removeIfExists tmpStore
  createDirectoryIfMissing True tmpStore
  results <- action (StoreDir tmpStore)
  removeIfExists tmpStore
  pure results

-- | Names a directory on a case-sensitive volume for
-- 'testCaseSensitiveVolumeIO'.  A Linux temp directory qualifies on
-- its own; on macOS a "Case-sensitive APFS" image attached with
-- hdiutil does, and the default volume does not.
caseSensitiveDirVar :: String
caseSensitiveDirVar = "NOVA_NIX_TEST_CASE_SENSITIVE_DIR"

-- | True-name materialization on a volume that does not fold: a store
-- opened there probes sensitive, and a NAR carrying @Makefile@ and
-- @makefile@ unpacks to two files under their own names through the
-- strict and the streaming substituter paths alike.  A directory named
-- by 'caseSensitiveDirVar' is held to the claim: one that is missing
-- or probes folding FAILS, since the variable is how a run asserts a
-- volume (macOS CI attaches an image for it) and a typo must not read
-- as "no volume available".  With the variable unset the temp
-- directory is tried, and skips where it folds.
testCaseSensitiveVolumeIO :: IO [Bool]
testCaseSensitiveVolumeIO = do
  putStrLn "store/case-sensitive-volume"
  named <- lookupEnv caseSensitiveDirVar
  case named of
    Just base -> do
      verdict <- namedDirVerdict base
      case verdict of
        Right () -> testCaseSensitiveVolumeBody base
        Left reason ->
          (: []) <$> runTest (T.pack caseSensitiveDirVar <> " names a case-sensitive directory") (Fail reason)
    Nothing -> do
      tmpBase <- getTemporaryDirectory
      sensitivity <- probeCaseSensitivity tmpBase
      case sensitivity of
        CaseInsensitive -> do
          putStrLn ("  SKIP  needs a case-sensitive volume (" ++ caseSensitiveDirVar ++ " names a directory on one)")
          pure []
        CaseSensitive -> testCaseSensitiveVolumeBody tmpBase
  where
    namedDirVerdict base = do
      present <- doesDirectoryExist base
      if not present
        then pure (Left (T.pack base <> " does not exist"))
        else do
          sensitivity <- probeCaseSensitivity base
          pure $ case sensitivity of
            CaseSensitive -> Right ()
            CaseInsensitive -> Left (T.pack base <> " probes " <> T.pack (show CaseInsensitive))

testCaseSensitiveVolumeBody :: FilePath -> IO [Bool]
testCaseSensitiveVolumeBody base = do
  let storeRoot = base </> "nova-nix-test-cs-store"
      storeDir = StoreDir storeRoot
      tree =
        NAR.NarDirectory
          [ ("Makefile", NAR.NarRegular False "upper"),
            ("makefile", NAR.NarRegular False "lower")
          ]
      rawNar = NAR.serialise tree
      digest = CHash.hashBytes rawNar
      narInfoOf nar sp =
        NarInfo.NarInfo
          { NarInfo.niStorePath = storePathToText defaultStoreDir sp,
            NarInfo.niUrl = "nar/case.nar",
            NarInfo.niCompression = "none",
            NarInfo.niFileHash = Nothing,
            NarInfo.niFileSize = Nothing,
            NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes nar),
            NarInfo.niNarSize = fromIntegral (BS.length nar),
            NarInfo.niReferences = [],
            NarInfo.niDeriver = Nothing,
            NarInfo.niSigs = [],
            NarInfo.niCA = Nothing
          }
      narInfoFor = narInfoOf rawNar
      -- A name carrying the case-hack suffix beside the name it would
      -- strip to: read with the suffix stripped, the two collide.
      suffixTree =
        NAR.NarDirectory
          [ ("Makefile", NAR.NarRegular False "upper"),
            ("Makefile~nix~case~hack~1", NAR.NarRegular False "literal")
          ]
      suffixNar = NAR.serialise suffixTree
      suffixNames sp = do
        names <- sort <$> Dir.listDirectory (storePathToFilePath storeDir sp)
        pure (assertEqual "on-disk names" ["Makefile", "Makefile~nix~case~hack~1"] names)
      -- Both spellings present with their own contents, and nothing
      -- carrying the case-hack suffix.
      trueNames sp = do
        let dest = storePathToFilePath storeDir sp
        names <- Dir.listDirectory dest
        upper <- BS.readFile (dest </> "Makefile")
        lower <- BS.readFile (dest </> "makefile")
        pure $
          if sort names == ["Makefile", "makefile"] && upper == "upper" && lower == "lower"
            then Pass
            else Fail ("on disk: " <> T.pack (show names))
  forceRemoveIfExists storeRoot
  store <- openStore testLogger storeDir
  results <-
    sequence
      [ runTest "the store probes its volume as case-sensitive" $
          assertEqual "stCaseSensitivity" CaseSensitive (stCaseSensitivity store),
        runTestM "strict substitution materializes true names" $ do
          let sp = StorePath (T.replicate 32 "c") "case-strict"
          result <- Subst.unpackAndVerify store sp (narInfoFor sp) rawNar pure
          case result of
            Subst.SubstArrived _ -> trueNames sp
            other -> pure (Fail ("substitution failed: " <> T.pack (show other))),
        runTestM "streaming substitution materializes true names" $ do
          let sp = StorePath (T.replicate 32 "d") "case-stream"
          source <- chunkReader [rawNar]
          result <- Subst.materializeNarFromSource store sp (narInfoFor sp) digest [] Nothing Set.empty source
          case result of
            Right _ -> trueNames sp
            Left err -> pure (Fail ("streaming substitution failed: " <> Subst.attemptFailureMessage err)),
        -- Nothing on a volume that keeps names apart is ever hacked, so
        -- a name carrying the suffix is a name like any other: both
        -- pipelines accept it, and their on-disk rechecks read it back
        -- as spelled.
        runTestM "a name carrying the case-hack suffix substitutes verbatim, strict" $ do
          let sp = StorePath (T.replicate 32 "e") "suffix-strict"
          result <- Subst.unpackAndVerify store sp (narInfoOf suffixNar sp) suffixNar pure
          case result of
            Subst.SubstArrived _ -> suffixNames sp
            other -> pure (Fail ("substitution failed: " <> T.pack (show other))),
        runTestM "a name carrying the case-hack suffix substitutes verbatim, streaming" $ do
          let sp = StorePath (T.replicate 32 "f") "suffix-stream"
          source <- chunkReader [suffixNar]
          result <- Subst.materializeNarFromSource store sp (narInfoOf suffixNar sp) (CHash.hashBytes suffixNar) [] Nothing Set.empty source
          case result of
            Right _ -> suffixNames sp
            Left err -> pure (Fail ("streaming substitution failed: " <> Subst.attemptFailureMessage err)),
        -- A store path already on this volume is read back as spelled
        -- too: an evaluation write holding the name reproduces its
        -- address and registers the NAR upstream dumps for it with
        -- use-case-hack off ('suffixPairNarHash').
        runTestM "a store path naming a file with the case-hack suffix registers under that name" $
          case makeFixedOutputPath "suffix-write" "sha256" NarIngestion (sha256Digest suffixNar) of
            Left err -> pure (Fail ("test store path rejected: " <> T.pack (show err)))
            Right sp -> do
              let dest = storePathToFilePath storeDir sp
              createDirectoryIfMissing True dest
              BS.writeFile (dest </> "Makefile") "upper"
              BS.writeFile (dest </> "Makefile~nix~case~hack~1") "literal"
              materializeEvalStoreWrites store (Map.singleton (storePathToText defaultStoreDir sp) ([], WriteRecursive))
              info <- queryPathInfo (stDB store) sp
              pure $ case info of
                Just row -> assertEqual "registered NAR hash" suffixPairNarHash (piNarHash row)
                Nothing -> Fail "not registered",
        -- Evaluation reads a store path as the store does: copying one
        -- holding the name hashes it as spelled, where a source read
        -- would follow the process and, on macOS, strip it.
        runTestM "builtins.path reads a store path under its volume's case-hack mode" $ do
          let held = StorePath (T.replicate 32 "g") "suffix-read"
              heldPath = storePathToFilePath storeDir held
          createDirectoryIfMissing True heldPath
          BS.writeFile (heldPath </> "Makefile") "upper"
          BS.writeFile (heldPath </> "Makefile~nix~case~hack~1") "literal"
          copied <-
            evalNixIOStore
              storeDir
              "."
              ("builtins.path { path = " <> storePathToText defaultStoreDir held <> "; name = \"suffix-copy\"; }")
          let expected = storePathToText defaultStoreDir <$> makeFixedOutputPath "suffix-copy" "sha256" NarIngestion (sha256Digest suffixNar)
          case (copied, expected) of
            (Right (VStr pathBytes _), Right expectedPath)
              | bytesText pathBytes /= expectedPath -> pure (Fail ("copied to " <> bytesText pathBytes <> ", expected " <> expectedPath))
              | otherwise -> maybe (pure (Fail "unparseable store path")) suffixNames (parseStorePath defaultStoreDir expectedPath)
            (Left err, _) -> pure (Fail ("eval failed: " <> err))
            other -> pure (Fail ("unexpected result: " <> T.pack (show other))),
        -- A source tree copied off this volume into one that folds the
        -- sharp-s pair: the two names are distinct here and one name
        -- there, so the copy refuses the second at the write rather
        -- than landing it on the first.
        runTestM "a copy into a volume that folds a pair refuses the later name" $ do
          probed <- tempFoldsSharpS
          case probed of
            Left reason -> Pass <$ putStrLn ("  SKIP  " ++ reason)
            Right tmpBase -> do
              let src = base </> "nova-nix-test-cs-copy-src"
                  dest = tmpBase </> "nova-nix-test-cs-copy-dest"
                  contents = Map.fromList [(T.unpack sharpSUpper, "upper"), (T.unpack sharpSLower, "lower")]
              forceRemoveIfExists src
              Subst.clearStaleDestination testLogger dest
              createDirectoryIfMissing True src
              mapM_ (\(name, bytes) -> BS.writeFile (src </> name) bytes) (Map.toList contents)
              -- The copy walks the listing's order, which the volume
              -- chooses, so the refused name is whichever comes second.
              listed <- Dir.listDirectory src
              outcome <- try (copyPathInto src dest)
              landed <- traverse (\name -> (,) name <$> BS.readFile (dest </> name)) (take 1 listed)
              forceRemoveIfExists src
              Subst.clearStaleDestination testLogger dest
              pure $ case (listed, outcome) of
                ([earlier, later], Left (e :: IOException))
                  | T.pack (ioeGetErrorString e) /= "creating file '" <> quotedAsCxx (dest </> later) <> "': File exists" ->
                      Fail ("unexpected refusal: " <> T.pack (show e))
                  | landed /= [(earlier, Map.findWithDefault "" earlier contents)] ->
                      Fail ("the earlier entry was overwritten: " <> T.pack (show landed))
                  | otherwise -> Pass
                (_, Right ()) -> Fail ("the copy succeeded; on disk: " <> T.pack (show landed))
                other -> Fail ("unexpected listing or outcome: " <> T.pack (show other)),
        -- A source holding a case-only pair, built against a store
        -- whose volume folds: evaluation names the two-file tree, and
        -- the store holds it as upstream's restore does, the later
        -- name case-hacked, registered under that address.
        runTestM "a coerced source's case-only pair is stored case-hacked on a folding store" $
          caseOnlyPairBuild base canonPathValue,
        runTestM "builtins.path stores a case-only pair case-hacked on a folding store" $
          caseOnlyPairBuild base (\srcPath -> "builtins.path { path = " <> canonPathValue srcPath <> "; }")
      ]
  closeStore store
  forceRemoveIfExists storeRoot
  pure results

-- | What upstream records for 'caseOnlyPairBuild''s source on a
-- folding volume: nix-instantiate 2.33.2 with
-- @--store 'local?root=...'@ adds it at this path, @nix-store
-- --query --hash@ and @--size@ report this NAR hash and size, and the
-- tree holds @Makefile@ and @makefile~nix~case~hack~1@.
caseOnlyPairPath :: StorePath
caseOnlyPairPath = StorePath "1rn1vqr2y9f65qg5vflbfr5gkwllmp22" "src"

caseOnlyPairNarHash :: Text
caseOnlyPairNarHash = "sha256:04z1mpa501269w2aqjr3kq5k4y85hjzbisvfc3jgmw3dnd7va9hl"

caseOnlyPairNarSize :: Int
caseOnlyPairNarSize = 480

-- | Build a derivation whose @src@ is the given expression over a
-- source directory named @src@ holding @Makefile@ and @makefile@, on a
-- case-sensitive base, against a store in the temp directory, and
-- hold the result to what upstream stores ('caseOnlyPairPath').  Skips
-- where the temp directory's volume does not fold.
caseOnlyPairBuild :: FilePath -> (Text -> Text) -> IO TestResult
caseOnlyPairBuild base srcExpr = do
  tmpBase <- getTemporaryDirectory
  sensitivity <- probeCaseSensitivity tmpBase
  case sensitivity of
    CaseSensitive -> Pass <$ putStrLn "  SKIP  the temp directory's volume does not fold case"
    CaseInsensitive -> testWithShell $ \shell -> do
      let srcRoot = base </> "nova-nix-test-cs-pair"
          srcDir = srcRoot </> "src"
          tmpStore = tmpBase </> "nova-nix-test-cs-pair-store"
          nixEscape = T.concatMap (\c -> if c == '\\' then "\\\\" else if c == '"' then "\\\"" else T.singleton c)
          source =
            T.concat
              [ "derivation { name = \"pair\"; system = builtins.currentSystem; ",
                "builder = \"" <> nixEscape shell <> "\"; ",
                "args = [\"-c\" \"cd $src && for f in *; do echo \\\"$f\\\"; done > $out\"]; ",
                "src = " <> srcExpr (T.pack srcDir) <> "; }"
              ]
      forceRemoveIfExists srcRoot
      forceRemoveIfExists tmpStore
      createDirectoryIfMissing True srcDir
      BS.writeFile (srcDir </> "Makefile") "upper\n"
      BS.writeFile (srcDir </> "makefile") "lower\n"
      built <- evalAndBuild (StoreDir tmpStore) source
      verdict <- case built of
        Left err -> pure (Fail err)
        Right (BuildFailure msg _, store) -> Fail (bytesText msg) <$ closeStore store
        Right (BuildSuccess outSP, store) -> do
          let stored = storePathToFilePath (stDir store) caseOnlyPairPath
          names <- sort <$> Dir.listDirectory stored
          contents <- traverse (BS.readFile . (stored </>)) names
          info <- queryPathInfo (stDB store) caseOnlyPairPath
          seen <- BS.readFile (storePathToFilePath (stDir store) outSP)
          closeStore store
          let hacked = ["Makefile", "makefile~nix~case~hack~1"]
          pure $ case info of
            Nothing -> Fail "the source path is not registered"
            Just row
              | names /= hacked || contents /= ["upper\n", "lower\n"] ->
                  Fail ("stored as " <> T.pack (show (zip names contents)))
              | piNarHash row /= caseOnlyPairNarHash || piNarSize row /= caseOnlyPairNarSize ->
                  Fail ("registered " <> piNarHash row <> " / " <> T.pack (show (piNarSize row)))
              | seen /= "Makefile\nmakefile~nix~case~hack~1\n" ->
                  Fail ("the builder saw " <> T.pack (show seen))
              | otherwise -> Pass
      forceRemoveIfExists srcRoot
      forceRemoveIfExists tmpStore
      pure verdict

-- | The NAR hash of a directory holding @Makefile@ (@upper@) and
-- @Makefile~nix~case~hack~1@ (@literal@): @nix-store --option
-- use-case-hack false --dump@ 2.33.2 piped to @nix-hash --flat@.  With
-- the setting at its macOS default the dump strips the suffix and
-- fails on the collision.
suffixPairNarHash :: Text
suffixPairNarHash = "sha256:1x31cqjvkihkh3wbzq00z8xplwbf7i0bpk3g9vqs403lh3f5b4gs"

-- | U+1E9E (capital sharp s) and U+00DF (small sharp s): a pair APFS
-- folds to one name and 'onDiskNameKey' keeps apart, since 'toUpper'
-- leaves U+00DF as it is.  Escaped, as the source is ASCII.
sharpSUpper, sharpSLower :: Text
sharpSUpper = "STRA\x1E9E\&E"
sharpSLower = "stra\xDF\&e"

-- | Whether the volume holding a directory folds the sharp-s pair,
-- answered by the volume itself: one spelling is created and the other
-- looked up.  The store's probe says whether a volume folds case at
-- all, not which pairs its table folds.
sharpSFolds :: FilePath -> IO Bool
sharpSFolds dir = do
  let probeDir = dir </> "nova-nix-test-sharp-s-probe"
  Subst.clearStaleDestination testLogger probeDir
  createDirectoryIfMissing True probeDir
  BS.writeFile (probeDir </> T.unpack sharpSUpper) "probe"
  folds <- Dir.doesFileExist (probeDir </> T.unpack sharpSLower)
  Subst.clearStaleDestination testLogger probeDir
  pure folds

-- | Whether the suite's temp directory folds the sharp-s pair: the
-- store's own probe first, then the volume for the pair itself.
tempFoldsSharpS :: IO (Either String FilePath)
tempFoldsSharpS = do
  tmpBase <- getTemporaryDirectory
  sensitivity <- probeCaseSensitivity tmpBase
  case sensitivity of
    CaseSensitive -> pure (Left "the temp directory's volume does not fold case")
    CaseInsensitive -> do
      folds <- sharpSFolds tmpBase
      pure $
        if folds
          then Right tmpBase
          else Left "the temp directory's volume folds case but keeps U+1E9E and U+00DF apart"

-- | A sibling pair the volume folds but 'onDiskNameKey' keeps apart.
-- The exclusive create refuses the later entry at the write, in
-- upstream's wording and naming it, through both unpack paths, and
-- the earlier entry keeps its own content: nothing lands on it, and
-- two directories do not merge.  A link needed no new exclusivity
-- (link creation never replaces a name); its refusal is pinned
-- alongside.  Skips with the reason where the temp directory's volume
-- does not fold the pair.
testFoldingVolumeIO :: IO [Bool]
testFoldingVolumeIO = do
  putStrLn "store/folding-volume"
  probed <- tempFoldsSharpS
  case probed of
    Left reason -> do
      putStrLn ("  SKIP  " ++ reason)
      pure []
    Right tmpBase -> testFoldingVolumeBody (tmpBase </> "nova-nix-test-folding")

testFoldingVolumeBody :: FilePath -> IO [Bool]
testFoldingVolumeBody root = do
  let upperName = T.unpack sharpSUpper
      lowerName = T.unpack sharpSLower
      pair earlier later =
        NAR.NarDirectory [(TE.encodeUtf8 sharpSUpper, earlier), (TE.encodeUtf8 sharpSLower, later)]
      filePair = pair (NAR.NarRegular False "upper") (NAR.NarRegular False "lower")
      linkPair = pair (NAR.NarRegular False "upper") (NAR.NarSymlink "a")
      dirPair =
        pair
          (NAR.NarDirectory [("a", NAR.NarRegular False "upper")])
          (NAR.NarDirectory [("b", NAR.NarRegular False "lower")])
      dirOverFilePair = pair (NAR.NarRegular False "upper") (NAR.NarDirectory [("b", NAR.NarRegular False "lower")])
      fileRefusal dest = "creating file '" <> quotedAsCxx (dest </> lowerName) <> "': File exists"
      dirRefusal dest = "path '" <> T.pack (dest </> lowerName) <> "' already exists"
      dirOverFileRefusal dest = "creating directory '" <> T.pack (dest </> lowerName) <> "': File exists"
      linkRefusal dest = "creating symlink from '" <> T.pack (dest </> lowerName) <> "' -> 'a': File exists"
      upperFileKept dest = (== "upper") <$> BS.readFile (dest </> upperName)
      upperDirKept dest = (== ["a"]) <$> Dir.listDirectory (dest </> upperName)
      narInfoOf raw =
        NarInfo.NarInfo
          { NarInfo.niStorePath = "/nix/store/" <> T.replicate 32 "f" <> "-folding",
            NarInfo.niUrl = "nar/folding.nar",
            NarInfo.niCompression = "none",
            NarInfo.niFileHash = Nothing,
            NarInfo.niFileSize = Nothing,
            NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes raw),
            NarInfo.niNarSize = fromIntegral (BS.length raw),
            NarInfo.niReferences = [],
            NarInfo.niDeriver = Nothing,
            NarInfo.niSigs = [],
            NarInfo.niCA = Nothing
          }
      strictly = unpackNarEntry CaseInsensitive
      streamed dest tree = do
        let raw = NAR.serialise tree
        source <- chunkReader [raw]
        outcome <- Subst.consumeNarStream CaseInsensitive dest (narInfoOf raw) (CHash.hashBytes raw) source
        pure (either (Left . Subst.attemptFailureMessage) (const (Right ())) outcome)
      refusedAtWrite label unpack tree refusal kept = runTestM label $ do
        let dest = root </> "out"
        Subst.clearStaleDestination testLogger dest
        result <- unpack dest tree
        earlierKept <- kept dest
        Subst.clearStaleDestination testLogger dest
        pure $
          if earlierKept
            then assertEqual "unpack outcome" (Left (refusal dest)) result
            else Fail ("the earlier entry was overwritten or merged into; unpack returned " <> T.pack (show result))
  forceRemoveIfExists root
  createDirectoryIfMissing True root
  results <-
    sequence
      [ refusedAtWrite "strict unpack refuses the later file of a folded pair" strictly filePair fileRefusal upperFileKept,
        refusedAtWrite "streaming unpack refuses the later file of a folded pair" streamed filePair fileRefusal upperFileKept,
        refusedAtWrite "strict unpack refuses the later directory of a folded pair" strictly dirPair dirRefusal upperDirKept,
        refusedAtWrite "streaming unpack refuses the later directory of a folded pair" streamed dirPair dirRefusal upperDirKept,
        refusedAtWrite "strict unpack refuses a directory folding onto a file" strictly dirOverFilePair dirOverFileRefusal upperFileKept,
        refusedAtWrite "streaming unpack refuses a directory folding onto a file" streamed dirOverFilePair dirOverFileRefusal upperFileKept,
        refusedAtWrite "a link folding onto an earlier file is refused at the link" strictly linkPair linkRefusal upperFileKept
      ]
  forceRemoveIfExists root
  pure results

testStoreDB :: IO [Bool]
testStoreDB = do
  putStrLn "store/db"
  withTempStoreDB $ \storeDir ->
    sequence
      [ -- open and close without error
        runTestM "db open/close" $ do
          db <- openStoreDB storeDir
          closeStoreDB db
          pure Pass,
        -- isValidPath returns False for unknown path
        runTestM "db isValidPath false for unknown" $ do
          db <- openStoreDB storeDir
          result <- isValidPath db (StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa1" "unknown")
          closeStoreDB db
          pure (assertEqual "unknown" False result),
        -- register + isValidPath returns True
        runTestM "db register + isValid" $ do
          db <- openStoreDB storeDir
          let sp = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa2" "hello"
              reg = PathRegistration sp "sha256:abc" 100 Nothing [] NotUltimate Set.empty Nothing RegisteredNow
          registerPath db reg
          result <- isValidPath db sp
          closeStoreDB db
          pure (assertEqual "registered" True result),
        -- Upstream records the time a path's info states, and keeps a
        -- valid path's time when its info is registered again.
        runTestM "db records the registration time stated, and keeps it when the path is registered again" $ do
          db <- openStoreDB storeDir
          let sp = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa4" "stated-time"
              reg = PathRegistration sp "sha256:st" 10 Nothing [] NotUltimate Set.empty Nothing (RegisteredAt 1234567890)
          registerPath db reg
          registerPath db reg {prNarHash = "sha256:again", prRegistrationTime = RegisteredAt 42}
          info <- queryPathInfo db sp
          closeStoreDB db
          pure (assertEqual "time, hash" (Just (1234567890, "sha256:again")) ((\row -> (piRegTime row, piNarHash row)) <$> info)),
        runTest "a stated registration time of 0 is the time of registration, as upstream reads it" $
          assertEqual "stated" [RegisteredNow, RegisteredAt 1, RegisteredAt 1234567890] (map statedRegistrationTime [0, 1, 1234567890]),
        -- A peer's held write transaction must be waited out, not died
        -- on: SQLite's default busy timeout is zero, so registration
        -- would crash with an uncaught ErrorBusy SQLError while a
        -- second process is mid-commit.  Upstream waits
        -- (sqlite3_busy_timeout, one hour); this pins that we do too.
        runTestM "db registration waits out a busy peer" $ do
          db <- openStoreDB storeDir
          let dbPath = unStoreDir storeDir </> metaDirName </> dbFileName
          peer <- SQL.open dbPath
          SQL.execute_ peer "BEGIN IMMEDIATE"
          released <- newEmptyMVar
          _ <- forkIO $ do
            threadDelay 300000
            SQL.execute_ peer "COMMIT"
            SQL.close peer
            putMVar released ()
          let sp = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa3" "busywait"
          registerPath db (PathRegistration sp "sha256:busy" 10 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
          takeMVar released
          result <- isValidPath db sp
          closeStoreDB db
          pure (assertEqual "registered after the peer released" True result),
        -- A new database is not in WAL mode, and the pragma that sets the
        -- mode reads before it writes, so SQLite does not wait for the lock
        -- it needs then.
        runTestM "db opening waits out a peer that writes a database that is not yet in WAL mode" $ do
          let fresh = StoreDir (unStoreDir storeDir </> "written-by-a-peer")
              told = fmap (either (\(failure :: SomeException) -> displayException failure) (const "opened"))
          createStoreDirectories fresh
          peer <- SQL.open (unStoreDir fresh </> metaDirName </> dbFileName)
          -- The opening reads the database each time it tries for the lock,
          -- and the peer's commit has to wait for such a read to end.
          SQL.execute_ peer (fromString ("PRAGMA busy_timeout=" <> show (raceWatchdogMicros `div` 1000)))
          SQL.execute_ peer "BEGIN IMMEDIATE"
          opening <- newEmptyMVar
          _ <- forkIO (try (openStoreDB fresh >>= closeStoreDB) >>= putMVar opening)
          early <- timeout deleteLockProbeMicros (takeMVar opening)
          SQL.execute_ peer "COMMIT"
          SQL.close peer
          outcome <- maybe (timeout raceWatchdogMicros (takeMVar opening)) (pure . Just) early
          pure $
            assertEqual "while the peer writes" Nothing (told early)
              `andThen` assertEqual "once it has written" (Just "opened") (told outcome),
        -- register with refs + query
        runTestM "db register with refs + query" $ do
          db <- openStoreDB storeDir
          let ref1 = StorePath "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" "dep1"
              ref2 = StorePath "cccccccccccccccccccccccccccccccc" "dep2"
              mainSp = StorePath "dddddddddddddddddddddddddddddddd" "mainpkg"
          registerPath db (PathRegistration ref1 "sha256:r1" 50 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
          registerPath db (PathRegistration ref2 "sha256:r2" 60 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
          registerPath db (PathRegistration mainSp "sha256:m1" 200 Nothing [ref1, ref2] NotUltimate Set.empty Nothing RegisteredNow)
          refs <- queryReferences db mainSp
          closeStoreDB db
          let ref1Path = T.pack (storePathToFilePath storeDir ref1)
              ref2Path = T.pack (storePathToFilePath storeDir ref2)
              hasRef1 = ref1Path `elem` refs
              hasRef2 = ref2Path `elem` refs
          pure $
            if hasRef1 && hasRef2
              then Pass
              else Fail ("expected refs to contain both deps, got: " <> T.pack (show refs)),
        -- Re-registration replaces the edge set: the refresh contract
        -- covers references too, and a union would over-report into
        -- pushed narinfos.
        runTestM "db re-register replaces refs" $ do
          db <- openStoreDB storeDir
          let refA = StorePath "gggggggggggggggggggggggggggggggg" "refresh-a"
              refB = StorePath "hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhh" "refresh-b"
              sp = StorePath "iiiiiiiiiiiiiiiiiiiiiiiiiiiiiiii" "refresh-main"
          registerPaths
            db
            [ PathRegistration refA "sha256:ra" 10 Nothing [] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration refB "sha256:rb" 11 Nothing [] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration sp "sha256:rm" 12 Nothing [refA, refB] NotUltimate Set.empty Nothing RegisteredNow
            ]
          registerPath db (PathRegistration sp "sha256:rm" 12 Nothing [refA] NotUltimate Set.empty Nothing RegisteredNow)
          refs <- queryReferences db sp
          closeStoreDB db
          let refAPath = T.pack (storePathToFilePath storeDir refA)
              refBPath = T.pack (storePathToFilePath storeDir refB)
          pure $
            if refAPath `elem` refs && refBPath `notElem` refs
              then Pass
              else Fail ("expected only refresh-a after re-register, got: " <> T.pack (show refs)),
        -- A reference to an unregistered path is a loud error: a silently
        -- dropped edge under-reports narinfos and hands a future GC
        -- permission to delete a live dependency.  The refusal is
        -- upstream's queryValidPathId message, naming the reference under
        -- /nix/store though this store is kept elsewhere, and the batch
        -- records nothing.
        runTestM "db register with an unregistered ref is refused in upstream's words" $ do
          db <- openStoreDB storeDir
          let ghost = StorePath "jjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjj" "ghost"
              sp = StorePath "kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk" "orphan-edge"
          outcome <- try (registerPath db (PathRegistration sp "sha256:oe" 13 Nothing [ghost] NotUltimate Set.empty Nothing RegisteredNow))
          recorded <- isValidPath db sp
          closeStoreDB db
          pure $ case outcome of
            Left (err :: IOException) ->
              assertEqual
                "refusal"
                ("path '/nix/store/jjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjj-ghost' is not valid", False)
                (ioeGetErrorString err, recorded)
            Right () -> Fail "expected registration to throw on an unregistered reference",
        -- Of several unregistered references the refusal names the one
        -- upstream's does: the batch in path order, then each path's
        -- references in path order.  The list order would name ghost-a,
        -- and so would the least unregistered path overall.
        runTestM "db refusal names the first unregistered ref in upstream's order" $ do
          db <- openStoreDB storeDir
          let ghostA = StorePath "22222222222222222222222222222222" "ghost-a"
              ghostB = StorePath "33333333333333333333333333333333" "ghost-b"
              ghostC = StorePath "44444444444444444444444444444444" "ghost-c"
              early = StorePath "mmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmm" "early"
              late = StorePath "zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz" "late"
          outcome <-
            try
              ( registerPaths
                  db
                  [ PathRegistration late "sha256:lt" 14 Nothing [ghostA] NotUltimate Set.empty Nothing RegisteredNow,
                    PathRegistration early "sha256:er" 15 Nothing [ghostC, ghostB] NotUltimate Set.empty Nothing RegisteredNow
                  ]
              )
          closeStoreDB db
          pure $ case outcome of
            Left (err :: IOException) ->
              assertEqual
                "refusal"
                "path '/nix/store/33333333333333333333333333333333-ghost-b' is not valid"
                (ioeGetErrorString err)
            Right () -> Fail "expected registration to throw on an unregistered reference",
        -- queryDeriver nothing
        runTestM "db queryDeriver nothing" $ do
          db <- openStoreDB storeDir
          let sp = StorePath "cccccccccccccccccccccccccccccccc" "noderiver"
          registerPath db (PathRegistration sp "sha256:nd" 80 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
          result <- queryDeriver db sp
          closeStoreDB db
          pure (assertEqual "no deriver" Nothing result),
        -- queryDeriver just
        runTestM "db queryDeriver just" $ do
          db <- openStoreDB storeDir
          let sp = StorePath "ffffffffffffffffffffffffffffffff" "hasdrv"
          registerPath db (PathRegistration sp "sha256:hd" 90 (Just "/nix/store/xxx.drv") [] NotUltimate Set.empty Nothing RegisteredNow)
          result <- queryDeriver db sp
          closeStoreDB db
          pure (assertEqual "has deriver" (Just "/nix/store/xxx.drv") result),
        -- queryPathInfo
        runTestM "db queryPathInfo" $ do
          db <- openStoreDB storeDir
          let sp = StorePath "gggggggggggggggggggggggggggggggg" "infotest"
          registerPath db (PathRegistration sp "sha256:info" 150 (Just "/drv") [] NotUltimate Set.empty Nothing RegisteredNow)
          minfo <- queryPathInfo db sp
          closeStoreDB db
          pure $ case minfo of
            Nothing -> Fail "expected PathInfo but got Nothing"
            Just info ->
              if piNarHash info == "sha256:info"
                && piNarSize info == 150
                && piDeriver info == Just "/drv"
                then Pass
                else Fail ("bad PathInfo: " <> T.pack (show info)),
        -- queryPathInfo for unknown returns Nothing
        runTestM "db queryPathInfo unknown" $ do
          db <- openStoreDB storeDir
          minfo <- queryPathInfo db (StorePath "hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhh" "nope")
          closeStoreDB db
          pure (assertEqual "no info" Nothing minfo),
        -- double register is idempotent
        runTestM "db double register idempotent" $ do
          db <- openStoreDB storeDir
          let sp = StorePath "iiiiiiiiiiiiiiiiiiiiiiiiiiiiiiii" "double"
              reg = PathRegistration sp "sha256:dup" 120 Nothing [] NotUltimate Set.empty Nothing RegisteredNow
          registerPath db reg
          registerPath db reg
          result <- isValidPath db sp
          closeStoreDB db
          pure (assertEqual "still valid" True result),
        -- multi-path reference graph
        runTestM "db multi-path reference graph" $ do
          db <- openStoreDB storeDir
          let spA = StorePath "jjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjj" "a"
              spB = StorePath "kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk" "b"
              spC = StorePath "llllllllllllllllllllllllllllllll" "c"
          registerPath db (PathRegistration spA "sha256:a" 10 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
          registerPath db (PathRegistration spB "sha256:b" 20 Nothing [spA] NotUltimate Set.empty Nothing RegisteredNow)
          registerPath db (PathRegistration spC "sha256:c" 30 Nothing [spA, spB] NotUltimate Set.empty Nothing RegisteredNow)
          refsC <- queryReferences db spC
          refsA <- queryReferences db spA
          closeStoreDB db
          let aPath = T.pack (storePathToFilePath storeDir spA)
              bPath = T.pack (storePathToFilePath storeDir spB)
          pure $
            if length refsC == 2 && aPath `elem` refsC && bPath `elem` refsC && null refsA
              then Pass
              else Fail ("bad ref graph: c refs=" <> T.pack (show refsC) <> " a refs=" <> T.pack (show refsA))
      ]

-- | Openings of one store in parallel, on as many capabilities as 'openers'.
testStoreDBTogether :: IO [Bool]
testStoreDBTogether = do
  putStrLn "store/db-together"
  withTempStoreDB $ \storeDir ->
    sequence
      [ runTestM "db openings of one new store at the same moment all succeed" $ do
          outcomes <- forM [1 .. openingRounds] $ \n -> do
            let fresh = StoreDir (unStoreDir storeDir </> "opened-together-" <> show n)
            runTogether (replicate openers (bracket (openStoreDB fresh) closeStoreDB (`isValidPath` StorePath (T.replicate 32 "a") "unknown")))
          pure (assertEqual "the answers" (replicate (openers * openingRounds) (Right False)) (concat outcomes))
      ]

-- | What a path's info records beyond its NAR, whether this store built
-- it, its signatures and its content address, in the columns upstream's
-- schema has; the queries that read the references, the derivations'
-- outputs and the hash parts back; and a database an earlier nova-nix
-- made, which opens with the new fields absent.
testPathInfo :: IO [Bool]
testPathInfo = withTestShell $ \shell -> do
  putStrLn "store/path-info"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-path-info"
      dir = StoreDir (root </> "store")
      dbPath = unStoreDir dir </> metaDirName </> dbFileName
      at hash = StorePath (T.replicate 32 hash)
      pathText = T.pack . storePathToFilePath dir
      registration sp refs = PathRegistration sp "sha256:x" 1 Nothing refs NotUltimate Set.empty Nothing RegisteredNow
      trustOf info = (piUltimate info, piSignatures info, piContentAddress info)
      signature name bytes = maybe Set.empty Set.singleton (Proto.signatureFromParts name bytes)
      generated = "test-1:FL5fExVmdQuhGIwSbzgixbJIH6Z2jqS23Aec12Okb1Ss5aQxNPSHDkttN5wdG5bv1pfzRl9/AHtS/Un7sKu0jg=="
      mixed = "mixed:FL5fExVmdQuhGIwSbzgixbJIH6Z2jqS23Aec12Okb1SkiVJn+IdI6qhHXaKmKSv5HXTjEVKrFkGup43jWSNoRA=="
      zeroAddress = Proto.contentAddressFromParts (Proto.FixedMethod NarIngestion) "sha256" (BS.replicate 32 0)
      inFreshStore action = do
        forceRemoveIfExists root
        createDirectoryIfMissing True (unStoreDir dir)
        bracket (openStoreDB dir) closeStoreDB action `finally` forceRemoveIfExists root
      -- A derivation's file at its path, with outputs at the paths given.
      writeDerivation drvPath outputs =
        BS.writeFile (storePathToFilePath dir drvPath) (toATerm (mkTestBuildDrv shell (at "0" "unused") "true") {drvOutputs = [DerivationOutput name out "" "" | (name, out) <- outputs]})
      peerHoldMicros = 300000
      -- What an action gives that starts while another connection writes,
      -- which commits a moment later.
      whilePeerWrites :: IO a -> IO (Either SQL.SQLError a)
      whilePeerWrites action = do
        peer <- SQL.open dbPath
        SQL.execute_ peer "BEGIN IMMEDIATE"
        released <- newEmptyMVar
        _ <- forkIO ((threadDelay peerHoldMicros >> SQL.execute_ peer "COMMIT") `finally` SQL.close peer `finally` putMVar released ())
        try action `finally` takeMVar released
  sequence
    [ runTestM "a derivation's registration, which reads before it writes, waits for a peer's write" $
        inFreshStore $ \db -> do
          let drvPath = at "1" "held.drv"
          writeDerivation drvPath [("out", at "2" "held")]
          outcome <- whilePeerWrites (registerPath db (registration drvPath []))
          registered <- isValidPath db drvPath
          pure (assertEqual "outcome" (Right ()) outcome `andThen` assertEqual "registered" True registered),
      runTestM "a path's removal, which reads before it writes, waits for a peer's write" $
        inFreshStore $ \db -> do
          let sp = at "1" "held"
          registerPath db (registration sp [])
          outcome <- whilePeerWrites (unregisterPathRow db (pathText sp))
          pure (assertEqual "outcome" (Right RowUnregistered) outcome),
      runTestM "registration round-trips whether this store built a path, its signatures and its content address" $ do
        counter <- newIORef (0 :: Int)
        inFreshStore $ \db -> do
          result <-
            QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
              QC.forAll ((,,) <$> QC.elements [Ultimate, NotUltimate] <*> genSignatures <*> QC.oneof [pure Nothing, Just <$> genContentAddress]) $ \trust@(ultimate, sigs, ca) ->
                QC.ioProperty $ do
                  number <- atomicModifyIORef' counter (\n -> (n + 1, n))
                  let sp = StorePath (T.justifyRight 32 '0' (T.pack (show number))) "trust"
                  registerPath db (registration sp []) {prUltimate = ultimate, prSignatures = sigs, prContentAddress = ca}
                  info <- queryPathInfo db sp
                  pure (fmap trustOf info QC.=== Just trust)
          pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      -- What upstream's nix store sign wrote, at 2.36.0, 2.34.9 and
      -- 2.24.9 alike, for a path nix store add-file made of "hello\n",
      -- with a key nix key generate-secret made and with one holding that
      -- key's seed and another key's public half, which libsodium hashes
      -- in place of the seed's own.
      runTest "a path is signed by each key over its fingerprint as upstream signs it, a key whose halves do not match included" $
        case traverse parseSecretKey [generated, mixed] of
          Left refusal -> Fail ("a key did not read: " <> T.pack (show refusal))
          Right keys ->
            assertEqual
              "signatures"
              (Just (Set.fromList ["mixed:Zs8tkXpSoUNZWabJB86shWyiDRUGLXxhd4bgaaJl7sf10VrBemBGq3cEqgCYBXP98EBtRGKcW5R06mdatm1cDw==", "test-1:Zs8tkXpSoUNZWabJB86shWyiDRUGLXxhd4bgaaJl7sck1HX4ejg4Qy7f0F05KfBN2DWdfiM2fLjoRJn51YjyBg=="]))
              ( (\sp -> Set.map renderSignature (prSignatures (signRegistration keys (PathRegistration sp "sha256:04zwf782yjwnh3q6hz5izfd6jyip8kgw6g6yj43fiqhbyhdd0dqw" 120 Nothing [] Ultimate Set.empty Nothing RegisteredNow))))
                  <$> parseStorePath defaultStoreDir "/nix/store/gy454w1cxaq731grqwylhzf4pp9r5izh-hello.txt"
              ),
      -- Upstream writes 1 or NULL, the signatures separated by spaces or
      -- NULL, and the address as it renders one or NULL.
      runTestM "the trust columns hold what upstream's schema holds" $ do
        let trusted = at "a" "trusted"
            plain = at "b" "plain"
            sigs = signature "cache.example.org-1" "\x01\x02" <> signature "other-1" "\x03"
        inFreshStore $ \db -> do
          registerPath db (registration trusted []) {prUltimate = Ultimate, prSignatures = sigs, prContentAddress = zeroAddress}
          registerPath db (registration plain [])
          rows <- bracket (SQL.open dbPath) SQL.close $ \conn ->
            SQL.query_ conn "SELECT ultimate, sigs, ca FROM ValidPaths ORDER BY path" :: IO [(Maybe Int, Maybe Text, Maybe Text)]
          pure $
            assertEqual
              "columns"
              [ (Just 1, Just "cache.example.org-1:AQI= other-1:Aw==", Just ("fixed:r:sha256:" <> T.replicate 52 "0")),
                (Nothing, Nothing, Nothing)
              ]
              rows,
      -- A derivation written again must not drop the signatures it was
      -- substituted with.
      runTestM "re-registration keeps the trust fields it leaves absent and replaces those it states" $ do
        let sp = at "c" "again"
            first = signature "first-1" "\x01"
            second = signature "second-1" "\x02"
        inFreshStore $ \db -> do
          registerPath db (registration sp []) {prUltimate = Ultimate, prSignatures = first, prContentAddress = zeroAddress}
          registerPath db (registration sp [])
          kept <- fmap trustOf <$> queryPathInfo db sp
          registerPath db (registration sp []) {prSignatures = second}
          replaced <- fmap trustOf <$> queryPathInfo db sp
          pure $
            assertEqual "kept" (Just (Ultimate, first, zeroAddress)) kept
              `andThen` assertEqual "replaced" (Just (Ultimate, second, zeroAddress)) replaced,
      runTestM "a database an earlier nova-nix made opens with its paths not ultimate, unsigned and unaddressed, and its derivations' outputs listed" $ do
        let old = at "d" "old"
            drvPath = at "f" "old.drv"
            out = at "g" "old-out"
        forceRemoveIfExists root
        createDirectoryIfMissing True (unStoreDir dir </> metaDirName)
        writeDerivation drvPath [("out", out)]
        bracket (SQL.open dbPath) SQL.close $ \conn -> do
          mapM_ (SQL.execute_ conn) earlierSchema
          mapM_ (SQL.execute conn "INSERT INTO ValidPaths (path, hash, registrationTime, deriver, narSize) VALUES (?, 'sha256:x', 1, NULL, 1)" . SQL.Only . pathText) [old, drvPath]
        (info, derivers, updated) <-
          bracket
            (openStoreDB dir)
            closeStoreDB
            ( \db -> do
                info <- queryPathInfo db old
                derivers <- queryValidDerivers db out
                registerPath db (registration old []) {prUltimate = Ultimate}
                updated <- queryPathInfo db old
                pure (info, derivers, updated)
            )
            `finally` forceRemoveIfExists root
        pure $
          assertEqual "the old path" (Just (NotUltimate, Set.empty, Nothing)) (trustOf <$> info)
            `andThen` assertEqual "the derivation's output" [pathText drvPath] derivers
            `andThen` assertEqual "registered again" (Just Ultimate) (piUltimate <$> updated),
      -- Upstream lists a path that references itself among its referrers.
      runTestM "a path's referrers are the valid paths that reference it, itself included" $ do
        let target = at "h" "target"
            user = at "i" "user"
            selfish = at "j" "selfish"
            other = at "k" "other"
        inFreshStore $ \db -> do
          registerPaths db [registration target [target], registration user [target], registration selfish [selfish, target], registration other []]
          referrers <- queryReferrers db target
          self <- queryReferrers db selfish
          none <- queryReferrers db other
          pure $
            assertEqual "the target's" (map pathText [target, user, selfish]) referrers
              `andThen` assertEqual "a self-referrer's" [pathText selfish] self
              `andThen` assertEqual "an unreferenced path's" [] none,
      runTestM "a path's valid derivers are the valid derivations listing it as an output, until one is unregistered" $ do
        let out = at "l" "shared"
            firstDrv = at "m" "first.drv"
            secondDrv = at "n" "second.drv"
            elsewhere = at "p" "elsewhere"
        inFreshStore $ \db -> do
          writeDerivation firstDrv [("out", out)]
          writeDerivation secondDrv [("dev", elsewhere), ("out", out)]
          registerPaths db [registration firstDrv [], registration secondDrv []]
          both <- queryValidDerivers db out
          dev <- queryValidDerivers db elsewhere
          unregistered <- unregisterPathRow db (pathText firstDrv)
          remaining <- queryValidDerivers db out
          pure $
            assertEqual "both" (map pathText [firstDrv, secondDrv]) both
              `andThen` assertEqual "the other output's" [pathText secondDrv] dev
              `andThen` assertEqual "unregistered" RowUnregistered unregistered
              `andThen` assertEqual "remaining" [pathText secondDrv] remaining,
      runTestM "the store's query for a path's valid derivers gives them as a set, and none for a path no valid derivation lists" $ do
        let out = at "l" "shared"
            firstDrv = at "m" "first.drv"
            secondDrv = at "n" "second.drv"
            unlisted = at "p" "unlisted"
        inFreshStore $ \db -> do
          writeDerivation firstDrv [("out", out)]
          writeDerivation secondDrv [("out", out)]
          registerPaths db [registration firstDrv [], registration secondDrv []]
          derivers <- sqValidDerivers (localQueries dir) out
          none <- sqValidDerivers (localQueries dir) unlisted
          pure $
            assertEqual "both" (Right (Derivers (Set.fromList [firstDrv, secondDrv]))) derivers
              `andThen` assertEqual "none" (Right (Derivers Set.empty)) none,
      runTestM "a derivation whose file does not parse is refused with upstream's message, and nothing is registered" $ do
        let drvPath = at "q" "broken.drv"
        inFreshStore $ \db -> do
          BS.writeFile (storePathToFilePath dir drvPath) "not a derivation"
          outcome <- try (registerPath db (registration drvPath []))
          valid <- isValidPath db drvPath
          pure $ case outcome of
            Left (err :: IOException)
              | ("error parsing derivation '" <> T.unpack (storePathToText defaultStoreDir drvPath) <> "': ") `isPrefixOf` ioeGetErrorString err,
                not valid ->
                  Pass
            other -> Fail ("expected the refusal, got: " <> T.pack (show (other, valid))),
      -- Upstream walks the batch in path order, not in the order given, to
      -- find the reference that closes the cycle.
      runTestM "a batch whose references form a cycle is refused in upstream's words, and nothing is registered" $ do
        let one = at "a" "cycle-one"
            two = at "b" "cycle-two"
            apart = at "c" "apart"
        inFreshStore $ \db -> do
          outcome <- try (registerPaths db [registration two [one], registration apart [], registration one [two]])
          valid <- traverse (isValidPath db) [one, two, apart]
          pure $ case outcome of
            Left (err :: IOException) ->
              assertEqual "the refusal" (referenceCycleMessage (storePathToText defaultStoreDir one) (storePathToText defaultStoreDir two)) (T.pack (ioeGetErrorString err))
                `andThen` assertEqual "valid" [False, False, False] valid
            Right () -> Fail "expected the cycle to be refused",
      runTestM "a batch with a cycle and a reference that is not valid is refused for the reference, as upstream checks the cycle last" $ do
        let one = at "a" "cycle-one"
            two = at "b" "cycle-two"
            ghost = at "g" "ghost"
        inFreshStore $ \db -> do
          outcome <- try (registerPaths db [registration one [two], registration two [one, ghost]])
          pure $ case outcome of
            Left (err :: IOException) ->
              assertEqual "the refusal" ("path '" <> T.unpack (storePathToText defaultStoreDir ghost) <> "' is not valid") (ioeGetErrorString err)
            Right () -> Fail "expected the reference to be refused",
      runTestM "a derivation already registered is not read again, as upstream reads only the derivations it adds" $ do
        let drvPath = at "y" "again.drv"
            out = at "z" "again-out"
        inFreshStore $ \db -> do
          writeDerivation drvPath [("out", out)]
          registerPath db (registration drvPath [])
          BS.writeFile (storePathToFilePath dir drvPath) "not a derivation"
          outcome <- try (registerPath db (registration drvPath []) {prUltimate = Ultimate})
          derivers <- queryValidDerivers db out
          pure $ case outcome of
            Right () | derivers == [pathText drvPath] -> Pass
            other -> Fail ("expected the registration to go through and keep the outputs, got: " <> T.pack (show (other :: Either IOException (), derivers))),
      runTestM "a hash part finds the valid path it begins, and only that one" $ do
        let found = at "r" "found"
            later = at "s" "later"
        inFreshStore $ \db -> do
          registerPaths db [registration found [], registration later []]
          hit <- queryPathFromHashPart db (T.replicate 32 "r")
          between <- queryPathFromHashPart db (T.replicate 31 "r" <> "s")
          short <- queryPathFromHashPart db (T.replicate 31 "r")
          pure $
            assertEqual "the path it begins" (Right (Just (pathText found))) hit
              `andThen` assertEqual "a hash no path begins with" (Right Nothing) between
              `andThen` assertEqual "a hash part of another length" (Left "invalid hash part") short,
      runTestM "a written derivation records the text address its path is made from" $ do
        forceRemoveIfExists root
        let drv = mkTestBuildDrv shell (at "x" "written-out") "true"
            drvPath = at "v" "written.drv"
        info <-
          bracket (openStore testLogger dir) closeStore (\store -> writeDrv store drv drvPath >> queryPathInfo (stDB store) drvPath)
            `finally` forceRemoveIfExists root
        let expected = Proto.contentAddressFromParts Proto.TextMethod "sha256" (sha256Digest (toATerm drv))
        pure (assertEqual "address" (Just expected) (piContentAddress <$> info)),
      -- APFS and Windows take only names with a UTF-8 form, so there the
      -- name with no UTF-8 reading cannot be made and the test passes over.
      runTestM "an out-link's record holds the link's bytes, a name no text spells included, and the root is found under that name" $ do
        forceRemoveIfExists root
        let links = root </> "links"
            top = at "w" "rooted"
        createDirectoryIfMissing True links
        linksPath <- OP.encodeFS links
        let named = hostPathBytes linksPath >>= \bytes -> (,) (bytes <> "/result-\xff") <$> hostPathFromBytes (bytes <> "/result-\xff")
        outcome <- case named of
          Nothing -> pure Nothing
          Just (linkBytes, linkPath) -> do
            link <- OP.decodeFS linkPath
            probe <- try (BS.writeFile link "") :: IO (Either IOException ())
            case probe of
              Left _ -> pure Nothing
              Right () -> do
                Dir.removeFile link
                rooted <-
                  bracket
                    (openStore testLogger dir)
                    closeStore
                    ( \store -> do
                        registerPath (stDB store) (registration top [])
                        rooted <- addOutLinkRoot store link top
                        recorded <- try (BS.readFile (autoRootsDir (stDir store) </> indirectRootRecordName linkBytes)) :: IO (Either IOException BS.ByteString)
                        roots <- findRoots store
                        pure (rooted, either (const Nothing) Just recorded, roots)
                    )
                pure (Just (link, linkBytes, rooted))
        forceRemoveIfExists root
        case outcome of
          Nothing -> Pass <$ putStrLn "  SKIP  this platform names no file with a byte that has no UTF-8 reading"
          Just (link, linkBytes, (rooted, recorded, roots)) ->
            pure $
              assertEqual "the link" (Right link) rooted
                `andThen` assertEqual "the record" (Just linkBytes) recorded
                `andThen` assertEqual "the roots" [GcRoot link (pathText top)] roots
    ]

-- | What a daemon takes into a store and deletes from it: a NAR imported
-- with its path's info, held to its signatures or its content address,
-- its hash and size and, for a derivation, its outputs; a text added as
-- a client adds a @.drv@; upstream's delete of named paths; and the
-- roots the collector keeps, upstream's own and the extra ones a caller
-- names.
testStoreImports :: IO [Bool]
testStoreImports = withTestShell $ \shell -> do
  putStrLn "store/imports-and-deletes"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-imports"
      dir = StoreDir (root </> "nix" </> "store")
      state = root </> "nix" </> "var" </> "nix"
      at hash = StorePath (T.replicate 32 hash)
      pathText = T.pack . storePathToFilePath dir
      pathFile = storePathToFilePath dir
      inStore action = do
        forceRemoveIfExists root
        bracket (openStore testLogger dir) closeStore action `finally` forceRemoveIfExists root
      -- A NAR of one file and the claim it arrives with: unsigned, with
      -- no content address, its hash and size as the bytes give them.
      narOf contents = NAR.serialise (NAR.NarRegular False contents)
      claimFor sp nar =
        PathRegistration sp (CHash.formatNixHash (CHash.hashBytes nar)) (BS.length nar) Nothing [] NotUltimate Set.empty Nothing RegisteredNow
      source nar = chunkReader [nar]
      importWith store requirement claim nar = source nar >>= importNar store requirement claim
      -- The key 'sigTestKeyText' names, and a claim signed by it.
      keys = either (const []) pure (Signing.parseSecretKey sigTestKeyText >>= Signing.toPublicKey)
      signedBy claim = case Signing.parseSecretKey sigTestKeyText >>= (`Signing.sign` fingerprintOf claim) of
        Right sig -> claim {prSignatures = either (const Set.empty) Set.singleton (Proto.parseSignature (TE.encodeUtf8 sig))}
        Left _ -> claim
      fingerprintOf claim =
        NarInfo.NarInfo
          { NarInfo.niStorePath = storePathToText defaultStoreDir (prPath claim),
            NarInfo.niUrl = "",
            NarInfo.niCompression = "",
            NarInfo.niFileHash = Nothing,
            NarInfo.niFileSize = Nothing,
            NarInfo.niNarHash = prNarHash claim,
            NarInfo.niNarSize = toInteger (prNarSize claim),
            NarInfo.niReferences = [],
            NarInfo.niDeriver = Nothing,
            NarInfo.niSigs = [],
            NarInfo.niCA = Nothing
          }
      -- A derivation with no inputs, its outputs where its name makes
      -- them, and its .drv's ATerm and path.
      derivationNamed name = do
        made <- inputAddressed name [] (mkTestBuildDrv shell (at "0" name) "true")
        pure (drvFileDerivation made, drvFileATerm made, drvFilePath made)
      textClaim sp contents refs =
        (claimFor sp (narOf contents)) {prReferences = refs, prContentAddress = Proto.contentAddressFromParts Proto.TextMethod "sha256" (sha256Digest contents)}
      -- The .drv of a derivation named so, with the outputs given and the
      -- environment the function makes of them: its path and its ATerm.
      shapeFileWith environment name outputs = do
        made <- either (Left . T.pack . show) Right (traverse ($ name) outputs)
        let aterm = toATerm (Derivation made Map.empty [] X86_64_Linux "/bin/sh" [] (environment made))
        sp <- either (Left . T.pack . show) Right (makeTextPath (name <> ".drv") (sha256Digest aterm) [])
        pure (sp, aterm)
      -- 'shapeFileWith' with each output named in the environment.
      shapeFile = shapeFileWith (\made -> Map.fromList [(doName out, TE.encodeUtf8 (storePathToText defaultStoreDir (doPath out))) | out <- made])
      -- What importing a .drv's file and adding its text answer, and
      -- whether its path is valid after, given the file 'shapeFile' made
      -- of the derivation named so.
      registrationOutcome store name (sp, aterm) = do
        imported <- importWith store SignaturesNotRequired (textClaim sp aterm []) (narOf aterm)
        added <- addTextToStore store (name <> ".drv") aterm []
        valid <- isValid store sp
        pure (imported, void added, valid)
      -- An input-addressed output of a name, and a fixed one at the path
      -- its flat SHA-256, all zeros, makes, given the derivation's name.
      addressedOutput output name = Right (DerivationOutput output (at "0" (Hash.outputPathName name output)) "" "")
      fixedShapeOutput output name =
        (\path -> DerivationOutput output path "sha256" (T.replicate 64 "0")) <$> makeFixedOutputPath (Hash.outputPathName name output) "sha256" FlatIngestion (BS.replicate 32 0)
      -- A fixed output of the name that holds its hash in the spelling
      -- given, and one that is not at the path its hash makes.
      spelledFixed spelling name = (\out -> out {doHash = spelling}) <$> fixedShapeOutput "out" name
      misplacedFixed name = (\out -> out {doPath = at "0" name}) <$> fixedShapeOutput "out" name
      -- Outputs that make no kind of derivation, each with upstream's
      -- refusal: a fixed output beside an input-addressed one, beside
      -- another fixed one, and named other than out, and no output.
      untyped =
        [ ("mixed", [addressedOutput "dev", fixedShapeOutput "out"], "can't mix derivation output types"),
          ("two-fixed", [fixedShapeOutput "out", fixedShapeOutput "z"], "only one fixed output is allowed for now"),
          ("fixed-dev", [fixedShapeOutput "dev"], "single fixed output must be named \"out\""),
          ("no-output", [], "must have at least one output")
        ]
      -- A refusal under the line upstream puts above each refusal of a
      -- derivation it checks as it registers it, from 2.33.0 on.
      whileChecking sp = StoreRefusal ["while checking derivation '" <> storePathToText defaultStoreDir sp <> "'"]
      registration sp refs = PathRegistration sp "sha256:x" 1 Nothing refs NotUltimate Set.empty Nothing RegisteredNow
      plant store sp = do
        createDirectoryIfMissing True (storePathToFilePath dir sp)
        BS.writeFile (storePathToFilePath dir sp </> "data") (TE.encodeUtf8 (spName sp))
        registerPath (stDB store) (registration sp [])
      plantReferring store sp refs = do
        createDirectoryIfMissing True (storePathToFilePath dir sp)
        registerPath (stDB store) (registration sp refs)
      onDisk sp = Dir.doesPathExist (storePathToFilePath dir sp)
      -- The store reporting to a record of its messages, and the record.
      recording store = do
        said <- newIORef []
        pure (store {stLogger = textLogger (\level message -> modifyIORef' said ((level, message) :)) (const (pure ()))}, reverse <$> readIORef said)
      -- One message, upstream's report of a temporary it cannot remove, as
      -- a reader with no colour sees it.
      ignoredOnce reported = case reported of
        [(LevelError, message)] -> "error (ignored): " `BS.isPrefixOf` filterLogLine DropEscapes (TE.encodeUtf8 message)
        _ -> False
  linked <- symlinksAvailable
  sequence
    [ -- Upstream's daemon reads an imported NAR to its root node's close
      -- and leaves what follows to the stream it came on, so the path is
      -- the archive's, under its hash and size, and the source's next
      -- chunk is still there for the stream's next reader.
      runTestM "a NAR is read to its root's close: what follows it is not the archive's, and the next chunk is left unread" $
        inStore $ \store -> do
          let sp = at "c" "followed"
              nar = narOf "contents"
          pulls <- chunkReader [nar <> "after the archive", "the next message"]
          outcome <- importNar store SignaturesNotRequired (claimFor sp nar) pulls
          next <- pulls
          contents <- traverse (const (BS.readFile (storePathToFilePath dir sp))) outcome
          valid <- isValid store sp
          pure (assertEqual "the imported file, the next chunk, valid" (Right "contents", "the next message", True) (contents, next, valid)),
      -- Upstream's parser refuses an empty target and one holding NUL with
      -- one error, which its import gives under no line of context.
      runTestM "a NAR holding a symlink whose target is empty or holds NUL is refused in upstream's words, and nothing is written" $
        inStore $ \store -> do
          let refusedTarget (hash, target) = do
                let sp = at hash "linked"
                    nar = NAR.serialise (NAR.NarDirectory [("l", NAR.NarSymlink target)])
                outcome <- importWith store SignaturesNotRequired (claimFor sp nar) nar
                written <- onDisk sp
                valid <- isValid store sp
                pure (assertEqual "outcome" (Left (untracedRefusal "bad archive: NAR contains invalid symlink target")) outcome `andThen` assertEqual "written, valid" (False, False) (written, valid))
          foldr andThen Pass <$> traverse refusedTarget [("d", ""), ("e", "a\NULb")],
      -- A staging directory in a store directory its owner may not read
      -- cannot be removed, as its removal opens that directory: the failure
      -- is reported as upstream reports a temporary it cannot remove, and
      -- the import is refused as it is where the directory can be removed.
      runTestM "a NAR refused while its staging directory cannot be removed is refused as it is otherwise, the failure to remove reported as ignored" $
        inStore $ \store -> do
          (recorded, reports) <- recording store
          let sp = at "f" "unremoved"
              nar = narOf "contents"
              claim = (claimFor sp nar) {prNarSize = BS.length nar + 1}
          removed <- importWith store SignaturesNotRequired claim nar
          unremoved <- whileUnreadable (unStoreDir dir) (try (importWith recorded SignaturesNotRequired claim nar))
          reported <- reports
          case unremoved of
            Nothing -> Pass <$ putStrLn "  SKIP  this process reads a directory its owner may not"
            Just (Right outcome)
              | isLeft outcome,
                outcome == removed,
                ignoredOnce reported ->
                  pure Pass
            Just (other :: Either IOException (Either StoreRefusal ())) -> pure (Fail (T.pack (show (removed, other, reported)))),
      -- An import that fails once its NAR is staged, as one into a store
      -- directory its owner may not read fails clearing its path, gives
      -- the staging directory up at each step the failure passes through:
      -- the failure to remove it is reported once, as upstream reports it.
      -- The NAR's tree is still in the staging directory, so the failure is
      -- the clearing's, before the tree's move, and not a removal's after.
      runTestM "a NAR import that fails while its staging directory cannot be removed fails with its own failure, the failure to remove reported once" $
        inStore $ \store -> do
          (recorded, reports) <- recording store
          let sp = at "g" "unclearable"
              nar = narOf "contents"
          failed <- whileUnreadable (unStoreDir dir) (try (importWith recorded SignaturesNotRequired (claimFor sp nar) nar))
          reported <- reports
          unmoved <- filterM (\name -> Dir.doesPathExist (unStoreDir dir </> name </> "x")) . filter ("tmp-" `isPrefixOf`) =<< Dir.listDirectory (unStoreDir dir)
          case failed of
            Nothing -> Pass <$ putStrLn "  SKIP  this process reads a directory its owner may not"
            Just (Left (_ :: IOException)) | ignoredOnce reported, not (null unmoved) -> pure Pass
            Just other -> pure (Fail (T.pack (show (other, reported, unmoved)))),
      -- Once a NAR checks out its staging directory is removed before the
      -- path is registered, and one that cannot be removed fails the
      -- import with the path not valid, as upstream's does, and the tree
      -- moved there cleared, as a write of a path that fails is cleared
      -- here; the cleanup then reports the failure as ignored once.  An immutable
      -- directory planted in the staging directory as the NAR is read keeps
      -- it there; only macOS lets an owner make one.
      runTestM "a NAR import whose staging directory cannot be removed once the NAR checks out fails, its path not registered" $
        if SI.os /= "darwin"
          then Pass <$ putStrLn "  SKIP  macOS only"
          else inStore $ \store -> do
            (recorded, reports) <- recording store
            let sp = at "h" "unremovable"
                nar = narOf "contents"
                pinned = (</> "pinned") . (unStoreDir dir </>)
                staged = filter ("tmp-" `isPrefixOf`) <$> Dir.listDirectory (unStoreDir dir)
                unpin = staged >>= traverse_ (\name -> Proc.callProcess "chflags" ["nouchg", pinned name])
            pulls <- chunkReader [nar]
            let pinning = do
                  staged >>= traverse_ (\name -> Dir.createDirectory (pinned name) >> Proc.callProcess "chflags" ["uchg", pinned name])
                  pulls
            failed <- try (importNar recorded SignaturesNotRequired (claimFor sp nar) pinning) `finally` unpin
            valid <- isValid store sp
            there <- onDisk sp
            reported <- reports
            pure $ case failed of
              Left (_ :: IOException)
                | not valid,
                  not there,
                  ignoredOnce reported ->
                    Pass
              other -> Fail (T.pack (show (other, valid, there, reported))),
      runTestM "an unsigned NAR of an input-addressed path is refused, and nothing is written" $
        inStore $ \store -> do
          let sp = at "a" "unsigned"
              nar = narOf "contents"
          outcome <- importWith store (RequireSignature keys) (claimFor sp nar) nar
          written <- onDisk sp
          valid <- isValid store sp
          pure (assertEqual "outcome" (Left (untracedRefusal ("cannot add path '" <> storePathToText defaultStoreDir sp <> "' because it lacks a signature by a trusted key"))) outcome `andThen` assertEqual "written, valid" (False, False) (written, valid)),
      runTestM "a NAR signed by a trusted key is imported and registered with its signature" $
        inStore $ \store -> do
          let sp = at "b" "signed"
              nar = narOf "contents"
              claim = signedBy (claimFor sp nar)
          outcome <- importWith store (RequireSignature keys) claim nar
          info <- queryPathInfo (stDB store) sp
          contents <- BS.readFile (storePathToFilePath dir sp)
          pure $
            assertEqual "outcome" (Right ()) outcome
              `andThen` assertEqual "contents" "contents" contents
              `andThen` assertEqual "signatures" (Just (prSignatures claim)) (piSignatures <$> info)
              `andThen` assertEqual "signed" False (Set.null (prSignatures claim)),
      runTestM "an unsigned NAR whose content address makes its path is imported, and one whose tree does not reproduce the address is refused" $
        inStore $ \store -> do
          let nar = narOf "addressed"
              digest = sha256Digest nar
              address = Proto.contentAddressFromParts (Proto.FixedMethod NarIngestion) "sha256" digest
              other = narOf "something else"
          case makeFixedOutputPath "addressed" "sha256" NarIngestion digest of
            Left err -> pure (Fail (T.pack (show err)))
            Right sp -> do
              accepted <- importWith store (RequireSignature keys) (claimFor sp nar) {prContentAddress = address} nar
              info <- queryPathInfo (stDB store) sp
              let lying = case makeFixedOutputPath "lying" "sha256" NarIngestion digest of
                    Right path -> path
                    Left _ -> sp
              refused <- importWith store (RequireSignature keys) (claimFor lying other) {prContentAddress = address} other
              lyingWritten <- onDisk lying
              pure $
                assertEqual "accepted" (Right ()) accepted
                  `andThen` assertEqual "address recorded" (Just address) (piContentAddress <$> info)
                  `andThen` assertEqual "lying written" False lyingWritten
                  `andThen` case refused of
                    Left (StoreRefusal [] reason) | ("ca hash mismatch importing path '" <> storePathToText defaultStoreDir lying <> "'") `T.isPrefixOf` reason -> Pass
                    unexpected -> Fail ("expected the address mismatch, got: " <> T.pack (show unexpected)),
      runTestM "a content address that does not make its path is warned of at the error level each time upstream tests it, and refused" $
        inStore $ \store -> do
          let sp = at "d" "misaddressed"
              nar = narOf "misaddressed"
              claim = (claimFor sp nar) {prContentAddress = Proto.contentAddressFromParts (Proto.FixedMethod NarIngestion) "sha256" (sha256Digest nar)}
              logical = storePathToText defaultStoreDir sp
              warnings = length . filter (== (LevelError, "warning: path '" <> logical <> "' claims to be content-addressed but isn't"))
          (unsigned, unsignedLines) <- withLeveled store (\logging -> importWith logging (RequireSignature keys) claim nar)
          (signed, signedLines) <- withLeveled store (\logging -> importWith logging (RequireSignature keys) (signedBy claim) nar)
          (unchecked, uncheckedLines) <- withLeveled store (\logging -> importWith logging SignaturesNotRequired claim nar)
          written <- onDisk sp
          let refusal = Left (untracedRefusal ("cannot add path '" <> logical <> "' to the Nix store because it claims to be content-addressed but isn't"))
          pure $
            assertEqual "unsigned" (Left (untracedRefusal ("cannot add path '" <> logical <> "' because it lacks a signature by a trusted key"))) unsigned
              `andThen` assertEqual "signed" refusal signed
              `andThen` assertEqual "unchecked" refusal unchecked
              `andThen` assertEqual "warnings of each" (1, 2, 1) (warnings unsignedLines, warnings signedLines, warnings uncheckedLines)
              `andThen` assertEqual "written" False written,
      runTestM "a NAR whose hash or size is not the claim's is refused in upstream's words, and its tree removed" $
        inStore $ \store -> do
          let sp = at "c" "mismatch"
              nar = narOf "contents"
              wrongHash = (claimFor sp nar) {prNarHash = CHash.formatNixHash (CHash.hashBytes "not the nar")}
              wrongSize = (claimFor sp nar) {prNarSize = BS.length nar + 1}
              sri bytes = "sha256-" <> B64.encode (case CHash.hashBytes bytes of CHash.NixHash raw -> raw)
          hashed <- importWith store SignaturesNotRequired wrongHash nar
          sized <- importWith store SignaturesNotRequired wrongSize nar
          written <- onDisk sp
          valid <- isValid store sp
          pure $
            assertEqual
              "hash"
              (Left (untracedRefusal ("hash mismatch importing path '" <> storePathToText defaultStoreDir sp <> "';\n  specified: " <> sri "not the nar" <> "\n  got:       " <> sri nar)))
              hashed
              `andThen` assertEqual "size" (Left (untracedRefusal ("size mismatch importing path '" <> storePathToText defaultStoreDir sp <> "';\n  specified: " <> T.pack (show (BS.length nar + 1)) <> "\n  got:       " <> T.pack (show (BS.length nar))))) sized
              `andThen` assertEqual "written, valid" (False, False) (written, valid),
      -- The limit is a process's, so a child lowers its own.  Windows has
      -- no such limit, and removes a tree through handles.
      runTestM "a NAR as deep as an archive may be, refused once it is unpacked, leaves no staging directory, however few descriptors the import may open" $
        if SI.os == "mingw32"
          then Pass <$ putStrLn "  SKIP  POSIX only"
          else do
            self <- getExecutablePath
            let deep = tmpBase </> "nova-nix-test-deep-staging"
                expected =
                  unlines
                    [ "limit below the archive: True",
                      "import refused: True",
                      "left in the store directory: []"
                    ]
            removeTree deep
            (code, out, err) <- Proc.readCreateProcessWithExitCode ((Proc.proc self [deepStagingChildFlag, deep]) {Proc.close_fds = True}) "" `finally` removeTree deep
            pure (assertEqual "what the child did" (ExitSuccess, expected, "") (code, out, err)),
      runTestM "a .drv with a wrong output path is refused under the line that names it, imported or added, and the one its name makes is taken" $
        inStore $ \store ->
          case derivationNamed "checked" of
            Left err -> pure (Fail (T.pack (show err)))
            Right (drv, aterm, drvPath) -> do
              let wrongOut = at "1" "checked"
                  wrongDrv = drv {drvOutputs = [out {doPath = wrongOut} | out <- drvOutputs drv], drvEnv = Map.insert "out" (TE.encodeUtf8 (storePathToText defaultStoreDir wrongOut)) (drvEnv drv)}
                  wrongAterm = toATerm wrongDrv
                  rightOut = case drvOutputs drv of
                    out : _ -> doPath out
                    [] -> wrongOut
                  incorrect = "derivation has incorrect output '" <> storePathToText defaultStoreDir wrongOut <> "', should be '" <> storePathToText defaultStoreDir rightOut <> "'"
              case makeTextPath "checked.drv" (sha256Digest wrongAterm) [] of
                Left err -> pure (Fail (T.pack (show err)))
                Right wrongPath -> do
                  imported <- importWith store SignaturesNotRequired (textClaim wrongPath wrongAterm []) (narOf wrongAterm)
                  added <- addTextToStore store "checked.drv" wrongAterm []
                  wrongValid <- isValid store wrongPath
                  taken <- addTextToStore store "checked.drv" aterm []
                  pure $
                    assertEqual "imported" (Left (whileChecking wrongPath incorrect)) imported
                      `andThen` assertEqual "added" (Left (whileChecking wrongPath incorrect)) added
                      `andThen` assertEqual "the wrong one, valid" False wrongValid
                      `andThen` assertEqual "the right one" (Right drvPath) taken,
      -- Each fixed output is at the path its hash makes and each output
      -- is named in the environment, so upstream's reader and its checks
      -- of the paths pass, and each oracle refuses these bytes in these
      -- words: 2.36.0 and 2.24 work out the kind before they check a path
      -- (checkInvariants in derivations.cc), 2.34.9 once it has checked
      -- the fixed outputs' variables.
      runTestM "a .drv whose outputs make no kind of derivation is refused, imported or added, in upstream's words under the line that names it" $
        inStore $ \store -> do
          outcomes <- forM untyped $ \(name, outputs, refusal) -> case shapeFile name outputs of
            Left err -> pure (Fail err)
            Right file@(sp, _) -> assertEqual ("imported, added, valid: " <> name) (Left (whileChecking sp refusal), Left (whileChecking sp refusal), False) <$> registrationOutcome store name file
          pure (foldr andThen Pass outcomes),
      -- 2.34.9 checks a fixed output's variable before it works out the
      -- kind, and the kind is refused first by 2.36.0 and 2.24: no output
      -- is named in the environment here.
      runTestM "a .drv whose outputs make no kind of derivation is refused for its kind before the variable of any output is looked at" $
        inStore $ \store ->
          case shapeFileWith (const Map.empty) "unnamed" [fixedShapeOutput "out", fixedShapeOutput "z"] of
            Left err -> pure (Fail err)
            Right file@(sp, _) -> do
              outcome <- registrationOutcome store "unnamed" file
              let refusal = Left (whileChecking sp "only one fixed output is allowed for now")
              pure (assertEqual "imported, added, valid" (refusal, refusal, False) outcome),
      -- 2.36.0's reader refuses a fixed output at another path than its
      -- content address makes, as it reads the file, in the words of a
      -- file that breaks the format.
      runTestM "a .drv whose fixed output is not at the path its content address makes is refused as it is read, imported or added" $
        inStore $ \store ->
          case shapeFile "misplaced" [misplacedFixed] of
            Left err -> pure (Fail err)
            Right file@(sp, _) -> do
              outcome <- registrationOutcome store "misplaced" file
              let refusal = Left (untracedRefusal ("error parsing derivation '" <> storePathToText defaultStoreDir sp <> "': derivation output 'out' has path '" <> storePathToText defaultStoreDir (at "0" "misplaced") <> "', which does not match its content address"))
              pure (assertEqual "imported, added, valid" (refusal, refusal, False) outcome),
      -- A hash is read in each spelling a hash takes, and hashed as base 16.
      runTestM "a .drv whose fixed output's hash is spelled in nix32 or base64 is taken" $
        inStore $ \store -> do
          outcomes <- forM [("nix32", T.replicate 52 "0"), ("base64", T.replicate 43 "A" <> "=")] $ \(name, spelling) ->
            case shapeFile name [spelledFixed spelling] of
              Left err -> pure (Left (untracedRefusal err), Left (untracedRefusal ""), False)
              Right (sp, aterm) -> do
                added <- addTextToStore store (name <> ".drv") aterm []
                valid <- isValid store sp
                pure (added, Right sp, valid)
          pure (assertEqual "added, expected, valid" [(expected, expected, True) | (_, expected, _) <- outcomes] outcomes),
      -- Upstream reads an input it hashes from its file, valid or not
      -- (readInvalidDerivation), and types it first (hashInput in
      -- derivation/masked.cc at 2.36.0).
      --
      -- The line names the derivation being registered, not the input:
      -- upstream's checkInvariants adds it around the whole check, the
      -- reading of an input included, and a derivation that does not
      -- parse is refused outside it (addValidPath in local-store.cc).
      runTestM "a .drv whose input's outputs make no kind of derivation is refused in upstream's words under the line that names the .drv, and one that does not parse under no line" $
        inStore $ \store -> do
          case shapeFile "input" [addressedOutput "dev", fixedShapeOutput "out"] of
            Left err -> pure (Fail err)
            Right (inputPath, inputAterm) -> do
              BS.writeFile (storePathToFilePath dir inputPath) inputAterm
              let outer = toATerm (Derivation [DerivationOutput "out" (at "0" "outer") "" ""] (Map.singleton inputPath ["out"]) [] X86_64_Linux "/bin/sh" [] Map.empty)
              added <- addTextToStore store "outer.drv" outer []
              unparsed <- addTextToStore store "unparsed.drv" "hello" []
              pure $ case (makeTextPath "outer.drv" (sha256Digest outer) [], makeTextPath "unparsed.drv" (sha256Digest "hello") []) of
                (Right outerPath, Right unparsedPath) ->
                  assertEqual "added" (Left (whileChecking outerPath "can't mix derivation output types")) added
                    `andThen` assertEqual "unparsed" (Left (untracedRefusal ("error parsing derivation '" <> storePathToText defaultStoreDir unparsedPath <> "': ATerm parse error: expected 'D' but got 'h'"))) unparsed
                other -> Fail (T.pack (show other)),
      -- Upstream hashes a fixed-output derivation from its output alone,
      -- before it reads any input.
      runTestM "a fixed-output .drv is taken whatever the outputs of its input make" $
        inStore $ \store ->
          case (shapeFile "input" [addressedOutput "dev", fixedShapeOutput "out"], fixedShapeOutput "out" "outer") of
            (Right (inputPath, inputAterm), Right out) -> do
              BS.writeFile (storePathToFilePath dir inputPath) inputAterm
              let outer = Derivation [out] (Map.singleton inputPath ["out"]) [] X86_64_Linux "/bin/sh" [] (Map.singleton "out" (TE.encodeUtf8 (storePathToText defaultStoreDir (doPath out))))
              added <- addTextToStore store "outer.drv" (toATerm outer) []
              pure (assertEqual "added" (Right ()) (void added))
            (Left err, _) -> pure (Fail err)
            (_, Left err) -> pure (Fail (T.pack (show err))),
      -- showErrorInfo in error.cc: each trace after an ellipsis and a
      -- blank line, then the message after an error: of its own.
      runTest "a refusal is reported as upstream prints an error, each line of context it carries above its message, the outermost first" $
        assertEqual
          "reports"
          [ "error: the store refuses this",
            "error:\n       \x2026 while checking derivation 'd.drv'\n\n       error: the store refuses this",
            "error:\n       \x2026 while adding path 'd'\n\n       \x2026 while checking derivation 'd.drv'\n\n       error: the store refuses this\n       in two lines"
          ]
          [ refusalReport (untracedRefusal "the store refuses this"),
            refusalReport (refusedWhile "while checking derivation 'd.drv'" (untracedRefusal "the store refuses this")),
            refusalReport (refusedWhile "while adding path 'd'" (StoreRefusal ["while checking derivation 'd.drv'"] "the store refuses this\nin two lines"))
          ],
      -- The store hashes the input as the evaluator did, so a derivation
      -- the evaluator made is taken by its outputs.
      runTestM "a .drv the evaluator made, with an input derivation, is taken once its input is" $ do
        let expression = "let input = derivation { name = \"input\"; system = \"x\"; builder = \"/bin/sh\"; }; in derivation { name = \"outer\"; system = \"x\"; builder = \"/bin/sh\"; dep = input; }"
        inputDrv <- evalDerivationIOStore dir "." ("(" <> expression <> ").dep")
        outerDrv <- evalDerivationIOStore dir "." expression
        inStore $ \store -> case (inputDrv, outerDrv) of
          (Right input, Right outer) -> do
            let refsOf drv = drvInputSrcs drv <> Map.keys (drvInputDrvs drv)
            inputAdded <- addTextToStore store "input.drv" (toATerm input) (refsOf input)
            outerAdded <- addTextToStore store "outer.drv" (toATerm outer) (refsOf outer)
            pure $ case (inputAdded, outerAdded) of
              (Right _, Right _) -> Pass
              other -> Fail ("expected both taken, got: " <> T.pack (show other))
          other -> pure (Fail ("evaluation failed: " <> T.pack (show other))),
      -- A database transaction masks its commit, so an asynchronous
      -- exception that arrives while a registration commits is raised once
      -- it has: the write throws after its path is valid.
      runTestM "an exception after a write has registered its path leaves the path's tree, and one before removes it" $
        inStore $ \store -> do
          let registeredFirst = at "t" "registered-first"
              thrownFirst = at "u" "thrown-first"
              writeThenThrow sp registering = liftIO $ do
                BS.writeFile (storePathToFilePath dir sp) "contents"
                case registering of
                  Registers -> registerPath (stDB store) (registration sp [])
                  ThrowsFirst -> pure ()
                throwIO ThreadKilled
              thrown :: IO (Either Text ()) -> IO (Either AsyncException (Either Text ()))
              thrown = try
          afterRegistering <- thrown (replacePath store registeredFirst (writeThenThrow registeredFirst Registers))
          beforeRegistering <- thrown (replacePath store thrownFirst (writeThenThrow thrownFirst ThrowsFirst))
          kept <- (,) <$> isValid store registeredFirst <*> onDisk registeredFirst
          removed <- (,) <$> isValid store thrownFirst <*> onDisk thrownFirst
          pure $
            assertEqual "raised" (Left ThreadKilled, Left ThreadKilled) (afterRegistering, beforeRegistering)
              `andThen` assertEqual "registered first: valid, on disk" (True, True) kept
              `andThen` assertEqual "thrown first: valid, on disk" (False, False) removed,
      runTestM "a referrer and its referent named together delete in either order" $
        inStore $ \store -> do
          -- Path order puts the referrer first in one pair, last in the
          -- other.
          let earlyReferrer = at "d" "early-referrer"
              lateReferent = at "f" "late-referent"
              earlyReferent = at "g" "early-referent"
              lateReferrer = at "h" "late-referrer"
          plant store lateReferent
          plantReferring store earlyReferrer [lateReferent]
          plant store earlyReferent
          plantReferring store lateReferrer [earlyReferent]
          first <- deletingNamed store (pure Set.empty) (Set.fromList [earlyReferrer, lateReferent]) Nothing
          second <- deletingNamed store (pure Set.empty) (Set.fromList [earlyReferent, lateReferrer]) Nothing
          left <- mapM (\sp -> (,) <$> isValid store sp <*> onDisk sp) [earlyReferrer, lateReferent, earlyReferent, lateReferrer]
          pure $
            assertEqual "referrer first" (Right (map pathFile [earlyReferrer, lateReferent])) (gcrDeleted <$> first)
              `andThen` assertEqual "referent first" (Right (map pathFile [lateReferrer, earlyReferent])) (gcrDeleted <$> second)
              `andThen` assertEqual "left" (replicate 4 (False, False)) left,
      runTestM "a named path a path not named references, a root keeps or an extra root keeps is left, with upstream's refusal" $
        inStore $ \store -> do
          let referent = at "i" "referent"
              referrer = at "j" "referrer"
              kept = at "k" "kept"
              refusal sp = Left (specificStillAliveMessage (storePathToText defaultStoreDir sp))
          plant store referent
          plantReferring store referrer [referent]
          plant store kept
          referenced <- deletingNamed store (pure Set.empty) (Set.singleton referent) Nothing
          extra <- deletingNamed store (pure (Set.singleton kept)) (Set.singleton kept) Nothing
          stillThere <- mapM (isValid store) [referent, referrer, kept]
          pure $
            assertEqual "referenced" (refusal referent) (gcrDeleted <$> referenced)
              `andThen` assertEqual "an extra root" (refusal kept) (gcrDeleted <$> extra)
              `andThen` assertEqual "still valid" [True, True, True] stillThere,
      -- The daemon refuses a cycle among the paths named as upstream's
      -- does, in its words, before it deletes any of them.
      runTestM "a reference cycle among the paths named is refused in upstream's words, and none of them is deleted" $
        inStore $ \store -> do
          let one = at "p" "cycle-one"
              two = at "q" "cycle-two"
          for_ [one, two] (createDirectoryIfMissing True . storePathToFilePath dir)
          registerPaths (stDB store) [registration one [], registration two [one]]
          registerPath (stDB store) (registration one [two])
          refused <- deletingNamed store (pure Set.empty) (Set.fromList [one, two]) Nothing
          left <- mapM (\sp -> (,) <$> isValid store sp <*> onDisk sp) [one, two]
          pure $
            assertEqual "refused" (Left (referenceCycleMessage (storePathToText defaultStoreDir one) (storePathToText defaultStoreDir two))) (gcrDeleted <$> refused)
              `andThen` assertEqual "left" [(True, True), (True, True)] left,
      runTestM "the collector keeps what the extra roots given reference" $
        inStore $ \store -> do
          let top = at "l" "extra-top"
              dep = at "m" "extra-dep"
              garbage = at "n" "garbage"
          plant store dep
          plantReferring store top [dep]
          plant store garbage
          collected <- collectGarbage store (Set.singleton top)
          valid <- mapM (isValid store) [top, dep, garbage]
          pure (assertEqual "deleted" (Right [pathFile garbage]) (gcrDeleted <$> collected) `andThen` assertEqual "valid" [True, True, False] valid),
      runTestM "a survey names the live and the dead store paths, and deletes nothing" $
        inStore $ \store -> do
          let top = at "a" "survey-top"
              dep = at "b" "survey-dep"
              garbage = at "c" "survey-garbage"
          plant store dep
          plantReferring store top [dep]
          plant store garbage
          surveyed <- surveying store (pure (Set.singleton top))
          valid <- mapM (isValid store) [top, dep, garbage]
          written <- mapM onDisk [top, dep, garbage]
          pure $
            assertEqual "survey" (Right (Survey (map pathText [top, dep]) [pathFile garbage])) surveyed
              `andThen` assertEqual "valid" [True, True, True] valid
              `andThen` assertEqual "on disk" [True, True, True] written,
      -- What upstream lists as live: a rooted entry of the store directory
      -- whether or not a row bears it, and the lock file of a temporarily
      -- rooted path; a path nothing is there for is left out.
      runTestM "a survey names a temporarily rooted tree with no row and its lock file, and not a rooted path that has no tree or none at all" $
        inStore $ \store -> do
          let bare = at "p" "survey-bare"
              ghost = at "q" "survey-ghost"
              hollow = at "r" "survey-hollow"
          createDirectoryIfMissing True (pathFile bare)
          BS.writeFile (pathFile bare <> ".lock") ""
          plant store hollow
          Dir.removePathForcibly (pathFile hollow)
          surveyed <- surveying store (pure (Set.fromList [bare, ghost, hollow]))
          pure (assertEqual "survey" (Right (Survey [pathText bare, pathText bare <> ".lock"] [])) surveyed),
      runTestM "a dry run finds the store paths the collection after it deletes, each with the size its row records, and leaves the store and its roots as they were, a record whose link is gone among them" $ do
        let pathAt :: Int -> StorePath
            pathAt index = at (T.pack (show index)) "generated"
            -- The rows of a generated store, each with a size of its own.
            rowsOf entries =
              let numbered = zip [0 ..] entries
                  bearing = [index | (index, (planted, _, _)) <- numbered, planted `elem` [PlantedPath, PlantedRow]]
               in [ (registration (pathAt index) [pathAt earlier | earlier <- references, earlier `elem` bearing]) {prNarSize = 1000 + index}
                  | (index, (_, references, _)) <- numbered,
                    index `elem` bearing
                  ]
            plantEntry (index, (planted, _, rooted)) = do
              let path = pathAt index
                  plantTree = createDirectoryIfMissing True (pathFile path) >> BS.writeFile (pathFile path </> "data") "data"
              case planted of
                PlantedPath -> plantTree
                PlantedRow -> pure ()
                PlantedTree -> plantTree
                PlantedLock -> BS.writeFile (pathFile path <> ".lock") ""
                PlantedDebris -> BS.writeFile (unStoreDir dir </> ("debris-" <> show index)) "debris"
              when rooted (BS.writeFile (gcRootsDir dir </> T.unpack (storePathBasename path)) "")
            listings = traverse (fmap sort . Dir.listDirectory)
            standing store = (,) <$> listings [unStoreDir dir, gcRootsDir dir, autoRootsDir dir] <*> queryAllValidPaths (stDB store)
            agrees entries = QC.ioProperty $ do
              outcome <- inStore $ \store -> do
                createDirectoryIfMissing True (gcRootsDir dir)
                spellingOf (root </> "no-link") >>= traverse_ (addIndirectRoot store)
                traverse_ plantEntry (zip [0 ..] entries)
                registerPaths (stDB store) (rowsOf entries)
                before <- standing store
                found <- findGarbage store Set.empty
                after <- standing store
                collected <- collectGarbage store Set.empty
                records <- Dir.listDirectory (autoRootsDir dir)
                let deleted = sort . mapMaybe (parseStorePath (stDir store) . T.pack) . gcrDeleted <$> collected
                    sizes = Map.fromList [(prPath row, toInteger (prNarSize row)) | row <- rowsOf entries]
                pure $
                  assertEqual "the dry run is not refused" True (isRight found)
                    `andThen` assertEqual "the paths deleted, and those found" deleted (map deadPath <$> found)
                    `andThen` assertEqual "their sizes" (map (`Map.lookup` sizes) <$> deleted) (map deadNarSize <$> found)
                    `andThen` assertEqual "the entries of the store and its roots, and the rows, after the dry run" before after
                    `andThen` assertEqual "the records after the collection" [] records
              pure $ case outcome of
                Pass -> QC.property True
                Fail reason -> QC.counterexample (T.unpack reason) False
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False, QC.maxSuccess = 50} (QC.forAll genPlantedStore agrees)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      -- Each planted tree holds as many bytes as its name has characters.
      runTestM "a collection stops after the path that takes the bytes freed above its limit, leaving the paths past it valid and on disk" $
        inStore $ \store -> do
          let one = at "d" "limit-one"
              two = at "f" "limit-two"
              three = at "g" "limit-three"
              summary results = (gcrDeleted results, gcrBytesFreed results)
              standing sp = (,) <$> isValid store sp <*> onDisk sp
          mapM_ (plant store) [one, two, three]
          limited <- collectingUpTo store (pure Set.empty) (Just 9)
          afterLimit <- mapM standing [one, two, three]
          rest <- collectGarbage store Set.empty
          afterRest <- standing three
          pure $
            assertEqual "limited" (Right (map pathFile [one, two], 18)) (summary <$> limited)
              `andThen` assertEqual "the paths removed, then the one past the limit: valid, on disk" [(False, False), (False, False), (True, True)] afterLimit
              `andThen` assertEqual "the rest" (Right ([pathFile three], 11)) (summary <$> rest)
              `andThen` assertEqual "the rest: valid, on disk" (False, False) afterRest,
      -- A referrer is removed before what it references, so a collection
      -- that stops after the referrer leaves the referent, which the
      -- referrer's row no longer references, valid and on disk.
      runTestM "a collection that stops after a referrer leaves the path it references valid and on disk" $
        inStore $ \store -> do
          let referent = at "a" "stops-referent"
              referrer = at "b" "stops-referrer"
              standing sp = (,) <$> isValid store sp <*> onDisk sp
          plant store referent
          createDirectoryIfMissing True (pathFile referrer)
          BS.writeFile (pathFile referrer </> "data") (TE.encodeUtf8 (spName referrer))
          registerPath (stDB store) (registration referrer [referent])
          limited <- collectingUpTo store (pure Set.empty) (Just 0)
          after <- mapM standing [referrer, referent]
          pure $
            assertEqual "limited" (Right [pathFile referrer]) (gcrDeleted <$> limited)
              `andThen` assertEqual "the referrer gone, the referent standing" [(False, False), (True, True)] after,
      runTestM "a limit above what the dead paths hold stops no collection" $
        inStore $ \store -> do
          let one = at "g" "free-one"
              two = at "h" "free-two"
          mapM_ (plant store) [one, two]
          collected <- collectingUpTo store (pure Set.empty) (Just 1000)
          pure (assertEqual "deleted" (Right [pathFile one, pathFile two]) (gcrDeleted <$> collected)),
      runTestM "a collection's summary line gives the bytes it freed in upstream's units" $
        inStore $ \store -> do
          let large = at "k" "summary-large"
              small = at "l" "summary-small"
              holding sp bytes = do
                createDirectoryIfMissing True (pathFile sp)
                BS.writeFile (pathFile sp </> "data") (BS.replicate bytes 0)
                registerPath (stDB store) (registration sp [])
          holding large 1024
          holding small 512
          collected <- collectGarbage store Set.empty
          pure (assertEqual "summary" (Right "2 store paths deleted, 1.5 KiB freed") (gcSummaryLine <$> collected)),
      -- Named paths stop at the limit as a collection does, the paths
      -- after the one that passed it left as they were.
      runTestM "a delete of named paths stops after the path that takes the bytes freed above its limit" $
        inStore $ \store -> do
          let one = at "i" "named-one"
              two = at "j" "named-two"
              standing sp = (,) <$> isValid store sp <*> onDisk sp
          mapM_ (plant store) [one, two]
          limited <- deletingNamed store (pure Set.empty) (Set.fromList [one, two]) (Just 0)
          after <- mapM standing [one, two]
          pure $
            assertEqual "deleted" (Right [pathFile one]) (gcrDeleted <$> limited)
              `andThen` assertEqual "the first gone, the second standing" [(False, False), (True, True)] after,
      -- Where lock files are beside the paths, a named path that is the
      -- lock file of a registered path is not this delete's to remove, as
      -- a checked delete of its name refuses it.  Where they are kept in
      -- the state directory, an entry of the store directory so named is a
      -- path like any other.
      runTestM "a delete of named paths refuses the lock file of a registered path where lock files are beside the paths, and deletes an entry so named as a path elsewhere" $
        inStore $ \store -> do
          let guarded = at "k" "locked"
              lockFile = StorePath (T.replicate 32 "k") "locked.lock"
          plant store guarded
          BS.writeFile (storePathToFilePath dir lockFile) ""
          outcome <- deletingNamed store (pure Set.empty) (Set.singleton lockFile) Nothing
          standing <- (,) <$> isValid store guarded <*> onDisk lockFile
          pure $ case lockPlacement of
            BesidePath ->
              assertEqual "refused" (Left True) (either (Left . T.isInfixOf "names the lock file of") Right outcome)
                `andThen` assertEqual "left as it was" (True, True) standing
            InStateDirectory ->
              assertEqual "deleted" (Right (GcResults [pathFile lockFile] 0)) outcome
                `andThen` assertEqual "the path standing, the entry gone" (True, False) standing,
      -- A path's lock file goes with its row: upstream's store has none for
      -- a valid path, and one left beside a path no row bears is a path to
      -- a collection, which would count it.  Neither the lock file nor the
      -- bytes it holds are among those the delete reports.
      runTestM "a delete of named paths removes the lock file of each registered path it deletes, unreported" $
        inStore $ \store -> do
          let doomed = at "l" "named-locked"
              lockPath = pathLockFilePath dir doomed
          plant store doomed
          prepareLockDirectory dir
          BS.writeFile lockPath ""
          deleted <- deletingNamed store (pure Set.empty) (Set.singleton doomed) Nothing
          lockLeft <- Dir.doesPathExist lockPath
          pure $
            assertEqual "deleted" (Right (GcResults [pathFile doomed] (fromIntegral (T.length (spName doomed))))) deleted
              `andThen` assertEqual "the lock file left" False lockLeft,
      runTestM "roots under upstream's gcroots and profiles keep their closures for a store where upstream keeps its own" $
        if not linked
          then Pass <$ putStrLn "  SKIP  symlinks unavailable"
          else inStore $ \store -> do
            let profiled = at "p" "profiled"
                profiledDep = at "q" "profiled-dep"
                rooted = at "r" "rooted"
                garbage = at "s" "unrooted"
            plant store profiledDep
            plantReferring store profiled [profiledDep]
            plant store rooted
            plant store garbage
            createDirectoryIfMissing True (state </> "profiles" </> "per-user" </> "u")
            createDirectoryIfMissing True (state </> "gcroots")
            Dir.createDirectoryLink (storePathToFilePath dir profiled) (state </> "profiles" </> "per-user" </> "u" </> "profile-1-link")
            Dir.createDirectoryLink "profile-1-link" (state </> "profiles" </> "per-user" </> "u" </> "profile")
            Dir.createDirectoryLink (storePathToFilePath dir rooted) (state </> "gcroots" </> "rooted")
            collected <- collectGarbage store Set.empty
            valid <- mapM (isValid store) [profiled, profiledDep, rooted, garbage]
            pure (assertEqual "valid" [True, True, True, False] valid `andThen` assertEqual "collected" True (either (const False) (const True) collected)),
      runTestM "referrersFirst puts each path before every one of them it references" $ do
        -- Edges from a higher number to a lower one, so the graph is
        -- acyclic, self-references included.
        let named n = T.justifyRight 3 '0' (T.pack (show n))
            genEdges = QC.listOf ((\a b -> (named (max a b), named (min a b))) <$> QC.chooseInt (0, 20) <*> QC.chooseInt (0, 20))
            ordered edges =
              let paths = Set.fromList (concat [[a, b] | (a, b) <- edges])
                  references = Map.fromListWith (<>) [(a, [b]) | (a, b) <- edges]
                  order = fromRight [] (referrersFirst references paths)
                  position path = length (takeWhile (/= path) order)
               in sort order == Set.toAscList paths && and [position a < position b | (a, b) <- edges, a /= b]
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} (QC.forAll genEdges ordered)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      -- A cycle has no such order: the reference that closes it is
      -- reported, as upstream's walk finds it, and a self-reference is
      -- none.
      runTest "referrersFirst reports the reference that closes a cycle, as upstream's walk finds it" $
        assertEqual
          "cycles"
          [Left (ReferenceCycle "a" "b"), Left (ReferenceCycle "b" "c"), Right ["s"]]
          [ referrersFirst (Map.fromList [("a", ["b"]), ("b", ["a"])]) (Set.fromList ["a", "b"]),
            referrersFirst (Map.fromList [("a", ["b"]), ("b", ["c"]), ("c", ["b"])]) (Set.fromList ["a", "b", "c"]),
            referrersFirst (Map.fromList [("s", ["s"])]) (Set.singleton "s")
          ],
      runTestM "deletionOrder removes each dead path after the dead paths that reference it, and takes every path once" $ do
        -- Edges from a higher number to a lower one, so the graph is
        -- acyclic; a path is dead unless it is a multiple of five.
        let named n = T.justifyRight 3 '0' (T.pack (show n))
            genEdges = QC.listOf ((\a b -> (named (max a b), named (min a b))) <$> QC.chooseInt (0, 20) <*> QC.chooseInt (0, 20))
            ordered edges =
              let paths = Set.fromList (concat [[a, b] | (a, b) <- edges])
                  dead = Set.filter (\path -> T.takeEnd 1 path `notElem` ["0", "5"]) paths
                  referrers = Map.fromListWith (<>) [(b, [a]) | (a, b) <- edges]
                  order = deletionOrder referrers dead (map T.unpack (Set.toAscList paths))
                  position path = length (takeWhile (/= T.unpack path) order)
               in sort order == map T.unpack (Set.toAscList paths) && and [position a < position b | (a, b) <- edges, a /= b, Set.member a dead, Set.member b dead]
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} (QC.forAll genEdges ordered)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      -- One collector serves a store: the daemon, when one serves it.  A
      -- command's own collection or delete is refused beside it, and the
      -- lock the daemon held is free again once its handle is closed.
      runTestM "a collection and a delete by a command are refused while a daemon serves the store, a second daemon is refused, and the lock is free once the daemon has closed" $ do
        forceRemoveIfExists root
        let beside = at "a" "beside-garbage"
            after = at "b" "after-garbage"
            besideEntry = storeEntryName (spHash beside <> "-" <> spName beside)
            serving direct daemon = do
              plant daemon beside
              second <- openDaemonStore testLogger dir
              traverse_ closeStore second
              collected <- collectGarbage direct Set.empty
              listed <- findGarbage direct Set.empty
              deleted <- deleteStorePaths direct [besideEntry] (\_ _ -> pure ()) (const (pure ()))
              standing <- (,) <$> isValid daemon beside <*> onDisk beside
              pure (fromLeft "a second daemon opened" second, collected, listed, deleted, standing)
        outcome <-
          bracket (openDaemonStore testLogger dir) (either (const (pure ())) closeStore) $ \case
            Left reason -> pure (Left reason)
            Right daemon -> Right <$> bracket (openStore testLogger dir) closeStore (`serving` daemon)
        -- The root is not wiped between the daemon and what follows, so
        -- the daemon's lock file is the one that has to be free.
        afterwards <- bracket (openStore testLogger dir) closeStore $ \store -> do
          plant store after
          collectGarbage store Set.empty
        restarted <- bracket (openDaemonStore testLogger dir) (traverse_ closeStore) (pure . isRight)
        forceRemoveIfExists root
        let served = "a daemon serves the store at " <> T.pack (unStoreDir dir)
        pure $ case outcome of
          Left reason -> Fail reason
          Right (second, collected, listed, deleted, standing) ->
            assertEqual "a second daemon" ("another daemon serves the store at " <> T.pack (unStoreDir dir) <> ", or a collection of it is running") second
              `andThen` assertEqual "a collection beside it" (Left (served <> "; collect through it with --store daemon")) (gcrDeleted <$> collected)
              `andThen` assertEqual "a listing beside it" (Left (served <> "; list through it with --store daemon")) listed
              `andThen` assertEqual "a delete beside it" (Left (served <> "; delete through it with --store daemon")) deleted
              `andThen` assertEqual "the path it was told to leave: valid, on disk" (True, True) standing
              `andThen` assertEqual "a collection once the daemon has closed" (Right [pathFile beside, pathFile after]) (gcrDeleted <$> afterwards)
              `andThen` assertEqual "a daemon once the command has closed" True restarted,
      -- The daemon's lock is tried before the collector lock is waited
      -- for, so a daemon that starts while a command collects is told so at
      -- once, where it would otherwise wait out the collection and be
      -- refused for the lock the collection has not yet given up.
      runTestM "a daemon that starts while a command collects is refused at once, without waiting for the collector lock" $
        inStore $ \store -> do
          started <- withCollectionDomain store (withCollectorLock store (\_ -> timeout deleteLockProbeMicros (openDaemonStore testLogger dir)))
          traverse_ (traverse_ (traverse_ closeStore)) started
          pure $ case started of
            Just (Just (Left reason)) -> assertEqual "refused, in words that name the collection" True ("a collection of it is running" `T.isSuffixOf` reason)
            Just Nothing -> Fail "the daemon waited for the collector lock"
            Just (Just (Right _)) -> Fail "the daemon started beside a collection"
            Nothing -> Fail "a daemon serves the store",
      -- A daemon's collection asks for the collector lock without waiting,
      -- so the handle that asks keeps its lease when another process has
      -- the store open, and takes the lock once it is the only one.
      runTestM "a collector lock tried while another handle has the store open is not taken, the handle keeps its lease, and the lock is taken once the other has closed" $
        inStore $ \store -> do
          other <- openStore testLogger dir
          ran <- newIORef False
          busy <- tryCollectorLock store (\_ -> writeIORef ran True)
          closeStore other
          probe <- FileLock.tryLockFile (gcLockFilePath dir) FileLock.Exclusive
          traverse_ FileLock.unlockFile probe
          free <- tryCollectorLock store (\_ -> pure ())
          neverRan <- not <$> readIORef ran
          pure $
            assertEqual "tried while another handle was open" Nothing busy
              `andThen` assertEqual "the action did not run" True neverRan
              `andThen` assertEqual "the handle's lease, alone now, still keeps the lock from an exclusive probe" True (isNothing probe)
              `andThen` assertEqual "tried once alone" (Just ()) free,
      -- A collection of the whole store that may free no byte does what
      -- upstream's does: it holds the lock, says it finds the roots, names
      -- no sweep, and where it deletes removes the links no path uses.
      runTestM "a collection that may free no byte finds the roots, says so, and removes no path" $
        inStore $ \store -> do
          let garbage = at "a" "kept-by-a-limit-of-none"
          plant store garbage
          (listing, listed) <- withLogged store (\held -> withCollectorLock held (`rootsOnly` KeepsUnusedLinks))
          (found, said) <- withLogged store (\held -> withCollectorLock held (`rootsOnly` DeletesUnusedLinks))
          valid <- isValid store garbage
          pure $
            assertEqual "listing, listed" (Right (), ["finding garbage collector roots..."]) (listing, listed)
              `andThen` assertEqual "found, valid" (Right (), True) (found, valid)
              `andThen` assertEqual "said" ["finding garbage collector roots...", "deleting unused links..."] (take 2 said)
              `andThen` assertEqual "what the links save" [True] ["note: hard linking is currently saving " `T.isPrefixOf` line | line <- drop 2 said],
      -- The handle of a collection that cannot take its lease again has no
      -- lease to give back, and says so; it still closes.  The lock file
      -- becomes a link to nowhere, which nothing can open.
      runTestM "a collection that cannot take the lease again afterwards fails as a lost lease, and the handle still closes" $
        if SI.os == "mingw32"
          then Pass <$ putStrLn "  SKIP  a lock file in use cannot be replaced"
          else inStore $ \store -> do
            let lock = gcLockFilePath dir
            outcome <- try (withCollectorLock store (\_ -> Dir.removeFile lock >> Dir.createFileLink (lock <> ".gone" </> "target") lock))
            pure $ case outcome of
              Left (LeaseLost _) -> Pass
              Right () -> Fail "the lease was taken again"
    ]

-- | The flag that makes the test binary a process that refuses the import
-- of a NAR deeper than its limit on open descriptors.
deepStagingChildFlag :: String
deepStagingChildFlag = "--deep-staging-child"

-- | In the directory given, open a store, lower this process's limit on
-- open descriptors to a few beyond those it has open
-- ('limitOpenDescriptors'), and import a NAR of a chain of directories as
-- deep as an archive may be, whose claimed hash is not its own, so the
-- import is refused once the chain is unpacked in its staging directory.
-- What came of it, and what the store directory holds then that it did
-- not before, is a line on standard output, for the parent to compare.
deepStagingChild :: FilePath -> IO ()
deepStagingChild root = do
  let dir = StoreDir (root </> "nix" </> "store")
      sp = StorePath (T.replicate 32 "d") "deep"
      nar = NAR.serialise deepArchive
      claim = PathRegistration sp (CHash.formatNixHash (CHash.hashBytes "not the nar")) (BS.length nar) Nothing [] NotUltimate Set.empty Nothing RegisteredNow
  bracket (openStore testLogger dir) closeStore $ \store -> do
    before <- Dir.listDirectory (unStoreDir dir)
    limit <- limitOpenDescriptors deepTreeSpareDescriptors
    imported <- try (chunkReader [nar] >>= importNar store SignaturesNotRequired claim)
    after <- Dir.listDirectory (unStoreDir dir)
    putStr . unlines $
      [ "limit below the archive: " <> show (maybe False (< toInteger narMaxDepth) limit),
        "import refused: " <> either (\(failure :: IOException) -> displayException failure) (show . isLeft) imported,
        "left in the store directory: " <> show (filter (`notElem` before) after)
      ]
  where
    -- A file below as many directories as an archive may nest, the root
    -- among them.
    deepArchive = foldr (const (\inner -> NAR.NarDirectory [("d", inner)])) (NAR.NarRegular False "the foot of the chain\n") (replicate (narMaxDepth - 1) ())

-- | A collection up to a limit as a command makes one: under the
-- collector lock, which it holds the way a command does.
collectingUpTo :: Store -> IO (Set.Set StorePath) -> Maybe Integer -> IO (Either Text GcResults)
collectingUpTo store extraRoots limit = withCollectorLock store (\held -> collectGarbageUpTo held extraRoots limit)

-- | A delete of named paths under the collector lock.
deletingNamed :: Store -> IO (Set.Set StorePath) -> Set.Set StorePath -> Maybe Integer -> IO (Either Text GcResults)
deletingNamed store extraRoots targets limit = withCollectorLock store (\held -> deleteSpecificPaths held extraRoots targets limit)

-- | A survey of the store under the collector lock.
surveying :: Store -> IO (Set.Set StorePath) -> IO (Either Text Survey)
surveying store extraRoots = withCollectorLock store (`surveyGarbage` extraRoots)

-- | Whether a write a test throws out of registers its path first.
data Registering = Registers | ThrowsFirst

-- | What a generated store holds of one of its paths.
data Planted
  = -- | Its row and its tree.
    PlantedPath
  | -- | Its row alone.
    PlantedRow
  | -- | Its tree alone.
    PlantedTree
  | -- | The lock file an operation that failed left beside it.
    PlantedLock
  | -- | An entry that is no store path in its place.
    PlantedDebris
  deriving (Bounded, Enum, Eq, Show)

-- | A store to collect: for each path what the store holds of it, which of
-- the paths before it its row references, by number, and whether a root
-- names it.  Few are rooted and few reference one another, so that the
-- roots do not keep them all, and the numbers have one digit.
genPlantedStore :: QC.Gen [(Planted, [Int], Bool)]
genPlantedStore = QC.chooseInt (0, 9) >>= \count -> traverse entry [0 .. count - 1]
  where
    entry index =
      (,,)
        <$> QC.frequency [(4, pure PlantedPath), (1, QC.elements [minBound .. maxBound])]
        <*> (concat <$> traverse (\earlier -> oneInFour [] [earlier]) [0 .. index - 1])
        <*> oneInFour False True
    oneInFour usual rare = QC.frequency [(3, pure usual), (1, pure rare)]

-- | The schema an earlier nova-nix made a store's database with, before it
-- held the trust columns and DerivationOutputs.
earlierSchema :: [SQL.Query]
earlierSchema =
  [ "CREATE TABLE IF NOT EXISTS ValidPaths (\
    \  id               INTEGER PRIMARY KEY AUTOINCREMENT,\
    \  path             TEXT UNIQUE NOT NULL,\
    \  hash             TEXT NOT NULL,\
    \  registrationTime INTEGER NOT NULL,\
    \  deriver          TEXT,\
    \  narSize          INTEGER NOT NULL\
    \)",
    "CREATE TABLE IF NOT EXISTS Refs (\
    \  referrer  INTEGER NOT NULL REFERENCES ValidPaths(id),\
    \  reference INTEGER NOT NULL REFERENCES ValidPaths(id),\
    \  PRIMARY KEY (referrer, reference)\
    \)"
  ]

-- | A store whose database holds paths, none of them under the directory it
-- is opened at, is refused, where every lookup would miss and it would
-- read as empty and be built into again: the directory a row was recorded
-- under is told from the one the store is opened at, the rows under a
-- directory are told by a range of their text, and both opens, for
-- writing and read-only, refuse before they write to the database.  A store
-- with a row under the directory opens.
testStoreMoved :: IO [Bool]
testStoreMoved = withTestShell $ \shell -> do
  putStrLn "store/moved"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-store-moved"
      madeAt = StoreDir (root </> "made")
      movedTo = StoreDir (root </> "moved")
      databaseOf dir = unStoreDir dir </> metaDirName </> dbFileName
      at hash = StorePath (T.replicate 32 hash)
      path = at "a" "moved"
      later = at "b" "later"
      registration = PathRegistration path "sha256:x" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow
      refusalFor opened recorded = "store '" <> unStoreDir opened <> "' was made at '" <> unStoreDir recorded <> "', and its paths and the outputs built in it name that directory; use it from there"
      refused opened recorded = Left (True, refusalFor opened recorded)
      -- What opening and closing a store at a directory comes to: the
      -- refusal's kind and text, or nothing when it opens.
      attempt open dir =
        either (\err -> Left (isUserError err, ioeGetErrorString err)) Right
          <$> (try (bracket (open dir) closeStoreDB (const (pure ()))) :: IO (Either IOException ()))
      registered = bracket (openStoreDB madeAt) closeStoreDB (`registerPath` registration)
      emptyStore = bracket (openStoreDB madeAt) closeStoreDB (const (pure ()))
      -- A row written to a database's table as an earlier nova-nix, or a
      -- store used at another directory, wrote it.
      insertRowOn conn row = SQL.execute conn "INSERT INTO ValidPaths (path, hash, registrationTime, deriver, narSize) VALUES (?, 'sha256:x', 1, NULL, 1)" (SQL.Only row)
      insertRow dir row = bracket (SQL.open (databaseOf dir)) SQL.close (`insertRowOn` row)
      -- A store made at 'madeAt', prepared as given, for the action.
      inMadeStore :: IO () -> IO TestResult -> IO TestResult
      inMadeStore prepare action = do
        forceRemoveIfExists root
        createDirectoryIfMissing True (unStoreDir madeAt)
        (prepare *> action) `finally` forceRemoveIfExists root
      -- The same store, renamed to 'movedTo' after it is prepared.
      inRenamedStore prepare = inMadeStore (prepare *> Dir.renameDirectory (unStoreDir madeAt) (unStoreDir movedTo))
      -- The refusal of an open of a store at a directory, and whether the
      -- database file is the bytes it was.
      refusedAndUnchanged expected open dir = do
        before <- BS.readFile (databaseOf dir)
        outcome <- attempt open dir
        after <- BS.readFile (databaseOf dir)
        pure (assertEqual "outcome" expected outcome `andThen` assertEqual "database bytes" before after)
      property prop = do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
      -- A store whose only row is the one given, refused for both opens in
      -- the words that quote the row.
      refusedQuoting row =
        let expected = Left (True, "store '" <> unStoreDir madeAt <> "' records its paths under another directory, as in '" <> T.unpack row <> "', and its outputs name that directory")
         in inMadeStore emptyStore $ do
              insertRow madeAt row
              reading <- attempt openStoreDBReadOnly madeAt
              writing <- refusedAndUnchanged expected openStoreDB madeAt
              pure (assertEqual "read-only" expected reading `andThen` writing)
      -- A store directory spelled for the host, so that the host's path
      -- functions split a row of it as the host's store writes one, the
      -- drive root among them.
      driveRoot = takeDrive (unStoreDir platformStoreDir)
      genHostStoreDir = QC.frequency [(1, pure (StoreDir driveRoot)), (5, (\first rest -> StoreDir (joinPath (driveRoot : "nix" : first : rest))) <$> genSegment <*> QC.resize 3 (QC.listOf genSegment))]
      genSegment = QC.elements ["store", "s", "tmp", "x y", "a.b"]
      genWithTrailingSeparator = QC.oneof [genHostStoreDir, (\(StoreDir dir) -> StoreDir (dir <> [pathSeparator])) <$> genHostStoreDir]
      rowUnder dir sp = T.pack (storePathToFilePath dir sp)
      -- Whether row text lies in a range of 'storeRowRange', ordered as
      -- SQLite's binary collation orders it.
      within (from, before) row = from <= row && maybe True (row <) before
  sequence
    [ runTestM "a row under the directory a store is opened at is not foreign, however the directory ends" $
        property $
          QC.forAll ((,) <$> genWithTrailingSeparator <*> genFixturePath "") $ \(dir, sp) ->
            foreignStoreDir dir (rowUnder dir sp) QC.=== Nothing,
      runTestM "a row under another directory is foreign, and its directory is the one reported" $
        property $
          QC.forAll ((,) <$> ((,) <$> genHostStoreDir <*> genHostStoreDir) `QC.suchThat` uncurry (/=) <*> genFixturePath "") $ \((opened, other), sp) ->
            foreignStoreDir opened (rowUnder other sp) QC.=== Just other,
      runTestM "every row under a directory lies in its range, however the directory ends" $
        property $
          QC.forAll ((,) <$> genWithTrailingSeparator <*> genFixturePath "") $ \(dir, sp) ->
            QC.counterexample (show (storeRowRange dir)) (within (storeRowRange dir) (rowUnder dir sp)),
      runTestM "a row under a directory whose name extends the store directory's lies outside its range" $
        property $
          QC.forAll ((,,) <$> genHostStoreDir `QC.suchThat` (/= StoreDir driveRoot) <*> QC.elements ["2", "0", "-b", ".a", "x"] <*> genFixturePath "") $ \(StoreDir dir, extension, sp) ->
            QC.counterexample (show (storeRowRange (StoreDir dir))) (not (within (storeRowRange (StoreDir dir)) (rowUnder (StoreDir (dir <> extension)) sp))),
      runTest "a directory's range runs from its separator-ended text to the next character, and the empty directory's is every row" $
        let spelled = unStoreDir platformStoreDir
         in assertEqual
              "ranges"
              [(T.pack spelled <> T.singleton pathSeparator, Just (T.pack spelled <> T.singleton (succ pathSeparator))), ("", Nothing)]
              [storeRowRange platformStoreDir, storeRowRange (StoreDir "")],
      runTestM "a store renamed away from where it was made is refused with both directories named, and its database is left as it was"
        $ inRenamedStore registered
        $ refusedAndUnchanged (refused movedTo madeAt) openStoreDB movedTo,
      runTestM "a store renamed away from where it was made is refused when opened read-only too"
        $ inRenamedStore registered
        $ refusedAndUnchanged (refused movedTo madeAt) openStoreDBReadOnly movedTo,
      runTestM "a renamed store renamed back opens where it was made, its path still valid" $
        inRenamedStore registered $ do
          _ <- attempt openStoreDB movedTo
          Dir.renameDirectory (unStoreDir movedTo) (unStoreDir madeAt)
          writing <- bracket (openStoreDB madeAt) closeStoreDB (`isValidPath` path)
          reading <- bracket (openStoreDBReadOnly madeAt) closeStoreDB (`isValidPath` path)
          pure (assertEqual "opened for writing" True writing `andThen` assertEqual "opened read-only" True reading),
      runTestM "an empty store renamed opens, and registers where it is" $
        inRenamedStore emptyStore $ do
          reading <- attempt openStoreDBReadOnly movedTo
          writing <- attempt openStoreDB movedTo
          valid <- bracket (openStoreDB movedTo) closeStoreDB $ \db -> registerPath db registration *> isValidPath db path
          pure (assertEqual "read-only" (Right ()) reading `andThen` assertEqual "for writing" (Right ()) writing `andThen` assertEqual "registered" True valid),
      -- A store a release that keyed rows by the directory it was opened at
      -- was moved and built into at its new directory holds rows under
      -- both, and is in use there.
      runTestM "a store holding a row under an old directory and a later row under the new one opens there, for writing and read-only" $
        inRenamedStore registered $ do
          insertRow movedTo (rowUnder movedTo later)
          writing <- attempt openStoreDB movedTo
          reading <- attempt openStoreDBReadOnly movedTo
          validWriting <- bracket (openStoreDB movedTo) closeStoreDB (`isValidPath` later)
          validReading <- bracket (openStoreDBReadOnly movedTo) closeStoreDB (`isValidPath` later)
          pure $
            assertEqual "opened for writing" (Right ()) writing
              `andThen` assertEqual "opened read-only" (Right ()) reading
              `andThen` assertEqual "the new path, for writing" True validWriting
              `andThen` assertEqual "the new path, read-only" True validReading,
      runTestM "a row under a directory whose name extends the store directory's is not under it" $ do
        let sibling = StoreDir (unStoreDir madeAt <> "2")
        inMadeStore emptyStore $ do
          insertRow madeAt (rowUnder sibling path)
          refusedAndUnchanged (refused madeAt sibling) openStoreDB madeAt,
      -- A directory that is not an absolute path here, which a store made
      -- before store directories were made absolute records, or another
      -- system's separators leave, is not one to use, and the refusal quotes
      -- the row instead.
      runTestM "a row under a directory that is no absolute path is refused without advice to use it from there" $
        refusedQuoting ("relative/store/" <> T.replicate 32 "c" <> "-relative"),
      runTestM "a row spelled for another system is refused without advice to use it from there" $
        refusedQuoting (if SI.os == "mingw32" then "/nix/store/" <> T.replicate 32 "d" <> "-other" else "C:\\nix\\store\\" <> T.replicate 32 "d" <> "-other"),
      -- The migration lists a derivation's outputs from its file at the
      -- path its row names, and a refused open writes nothing, so run away
      -- from the file the migration never runs, and the database is as it was.
      runTestM "a database an earlier nova-nix made is not written to while its store is away from its files" $ do
        let drvPath = at "f" "old.drv"
            out = at "g" "old-out"
            earlier = do
              createDirectoryIfMissing True (unStoreDir madeAt </> metaDirName)
              BS.writeFile (storePathToFilePath madeAt drvPath) (toATerm (mkTestBuildDrv shell (at "0" "unused") "true") {drvOutputs = [DerivationOutput "out" out "" ""]})
              bracket (SQL.open (databaseOf madeAt)) SQL.close $ \conn -> do
                SQL.execute_ conn "PRAGMA journal_mode=WAL"
                mapM_ (SQL.execute_ conn) earlierSchema
                insertRowOn conn (rowUnder madeAt drvPath)
        inRenamedStore earlier $ do
          unchanged <- refusedAndUnchanged (refused movedTo madeAt) openStoreDB movedTo
          outputTables <- bracket (SQL.open (databaseOf movedTo)) SQL.close $ \conn ->
            SQL.query_ conn "SELECT name FROM sqlite_master WHERE name = 'DerivationOutputs'" :: IO [SQL.Only Text]
          Dir.renameDirectory (unStoreDir movedTo) (unStoreDir madeAt)
          derivers <- bracket (openStoreDB madeAt) closeStoreDB (`queryValidDerivers` out)
          pure $
            unchanged
              `andThen` assertEqual "the outputs table" [] outputTables
              `andThen` assertEqual "derivers once back" [rowUnder madeAt drvPath] derivers
    ]

-- ---------------------------------------------------------------------------
-- Tests: Store Operations + parseStorePath (Phase 2, Batch 2)
-- ---------------------------------------------------------------------------

testParseStorePath :: IO [Bool]
testParseStorePath = do
  putStrLn "store/parseStorePath"
  let sd = defaultStoreDir
  sequence
    [ runTest "parse valid store path" $
        assertEqual
          "valid"
          (Just (StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "hello-2.12"))
          (parseStorePath sd "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-hello-2.12"),
      runTest "parse missing prefix" $
        assertEqual "no prefix" Nothing (parseStorePath sd "/tmp/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-hello"),
      runTest "parse too short hash" $
        assertEqual "short hash" Nothing (parseStorePath sd "/nix/store/aaa-hello"),
      runTest "parse missing dash after hash" $
        assertEqual "no dash" Nothing (parseStorePath sd "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaahello"),
      runTest "parse empty name" $
        assertEqual "empty name" Nothing (parseStorePath sd "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-"),
      runTest "parse windows store path" $
        assertEqual
          "windows"
          (Just (StorePath "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" "pkg"))
          (parseStorePath windowsStoreDir "C:\\nix\\store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-pkg"),
      -- The backslash separator is the form storePathToFilePath actually
      -- produces on Windows (what %out% and DB rows look like there).
      runTest "parse windows store path with backslash separator" $
        assertEqual
          "windows-backslash"
          (Just (StorePath "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" "pkg"))
          (parseStorePath windowsStoreDir "C:\\nix\\store\\bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-pkg"),
      -- Charset gates (upstream's parse-boundary checks): the hash slot
      -- accepts only nix-base32 (no e o u t), and the name only
      -- [A-Za-z0-9+._?=-] - parsed text can come from a cache, and an
      -- unchecked component would later become a filesystem path.
      runTest "parse rejects non-base32 hash" $
        assertEqual "e-hash" Nothing (parseStorePath sd ("/nix/store/" <> T.replicate 32 "e" <> "-hello")),
      runTest "parse rejects traversal text in hash slot" $
        assertEqual "traversal-hash" Nothing (parseStorePath sd ("/nix/store/" <> T.replicate 16 ".\\" <> "-x")),
      runTest "parse rejects separator in name" $
        assertEqual "sep-name" Nothing (parseStorePath sd "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-he/llo"),
      runTest "parse rejects dot-dot name" $
        assertEqual "dotdot-name" Nothing (parseStorePath sd "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-.."),
      runTest "parse rejects overlong name" $
        assertEqual "overlong-name" Nothing (parseStorePath sd ("/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-" <> T.replicate 212 "x")),
      runTest "parse accepts the full name charset" $
        assertEqual
          "name-specials"
          (Just (StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "gcc-13.2.0_pre+x?="))
          (parseStorePath sd "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-gcc-13.2.0_pre+x?="),
      -- The first dash-separated component of a name may not be . or ..
      -- (upstream checkName): the traversal names' .- / ..- prefixed forms
      -- are rejected while other dot-leading names stay valid.
      runTest "parse rejects a .- first component" $
        assertEqual "dot-dash" Nothing (parseStorePath sd "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-.-cfg"),
      runTest "parse rejects a ..- first component" $
        assertEqual "dotdot-dash" Nothing (parseStorePath sd "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-..-cfg"),
      runTest "parse accepts a dot-leading name" $
        assertEqual
          "dot-leading"
          (Just (StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" ".config-1.0"))
          (parseStorePath sd "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-.config-1.0")
    ]

-- ---------------------------------------------------------------------------
-- Tests: Push (pure narinfo construction + closure computation)
-- ---------------------------------------------------------------------------

-- | Who a directory the store creates is open to, and when one already
-- there may hold a store or lead to one ("Nix.Store.Access").  The SDDL
-- each is created with on Windows is checked on every platform, and so
-- are the directories a store's open checks, install-nova-nix's rule
-- over an owner and DACL, the security descriptor that rule reads, and
-- the refusal's words.  On Windows a new store's directories, the
-- parents made for them and a build directory are read back through the
-- API: protected, with nothing inherited, and granting what
-- install-nova-nix grants on @C:\\nix@, with Users' entry on a parent
-- applying to it alone, or the user alone, so no entry names
-- Authenticated Users or Everyone.  A
-- store nova-nix made opens again, and one whose parent another account
-- owns, or whose parent's DACL lets another account change it, is
-- refused naming that parent.
testStoreAccessIO :: IO [Bool]
testStoreAccessIO = do
  putStrLn "store/access"
  tmpBase <- getTemporaryDirectory
  let scratch label = tmpBase </> ("nova-nix-test-store-access-" <> label)
      fresh label = bracket_ (forceRemoveIfExists (scratch label)) (forceRemoveIfExists (scratch label))
      someUser = "S-1-5-21-1-2-3-1001"
      -- The SDDL a directory of the access gets for the user, or the
      -- refusal, which no expected SDDL equals.
      sddlFor user access = maybe ("refused: " <> user) (\sid -> accessSddl (singleUser sid) access) (sidFromText user)
      -- A store's accounts where the machine has no build accounts'
      -- group: the user alone.
      singleUser sid = StoreAccounts sid []
      buildersGroup = "S-1-5-21-1-2-3-1100"
      fixedOutputGroup = "S-1-5-21-1-2-3-1101"
      -- The case with someUser as the service and buildersGroup and
      -- fixedOutputGroup as the build accounts' groups.
      withBuilders check = maybe (Fail "a SID in the case is not one") check (StoreAccounts <$> sidFromText someUser <*> traverse sidFromText [buildersGroup, fixedOutputGroup])
      -- An SDDL's DACL entries, each as its fields, when its DACL is
      -- protected and holds entries.  A system access list, which only a
      -- mandatory label is in, comes after it and is no part of them.
      sddlEntries sddl = map (T.splitOn ";") . T.splitOn ")(" <$> (T.stripPrefix "D:P(" (fst (T.breakOn "S:" sddl)) >>= T.stripSuffix ")")
      sddlEntry rights sid = ["A", "OICI", rights, "", "", sid]
      trustedEntries user =
        [sddlEntry "0x1f01ff" user | user /= localSystem]
          <> [sddlEntry "0x1f01ff" localSystem, sddlEntry "0x1f01ff" "S-1-5-32-544"]
      intendedEntries user access = case access of
        StoreAccess -> trustedEntries user <> [sddlEntry "0x1200a9" "S-1-5-32-545"]
        StateAccess -> trustedEntries user <> [sddlEntry "0x1200a9" "S-1-5-32-545"]
        BuildsAccess -> trustedEntries user <> [sddlEntry "0x1200a9" "S-1-5-32-545"]
        RootAccess -> trustedEntries user <> [["A", "", "0x1200a9", "", "", "S-1-5-32-545"]]
        PoolAccess -> trustedEntries user
        OwnerAccess -> [sddlEntry "0x1f01ff" user]
      everyAccess = [StoreAccess, StateAccess, BuildsAccess, RootAccess, PoolAccess, OwnerAccess]
      -- Every access renders the accepted SID as the trustee of exactly
      -- the entries it intends, and nothing else.
      rendersIntended user sid =
        QC.conjoin [sddlEntries (accessSddl (singleUser sid) access) QC.=== Just (intendedEntries user access) | access <- everyAccess]
      decimalField = T.pack . show <$> (QC.arbitrary :: QC.Gen Word32)
      -- An authority of 2^32 or more, as ConvertSidToStringSidW writes
      -- one: its top digit is not zero.
      wideAuthority = do
        top <- QC.elements "123456789abcdefABCDEF"
        rest <- QC.vectorOf 11 (QC.elements "0123456789abcdefABCDEF")
        pure (T.pack ("0x" <> (top : rest)))
      genSid = do
        authority <- QC.frequency [(8, decimalField), (1, wideAuthority), (1, pure "5")]
        count <- QC.choose (1, 15)
        subauthorities <- QC.vectorOf count decimalField
        QC.frequency [(9, pure ("S-1-" <> authority <> foldMap ("-" <>) subauthorities)), (1, pure localSystem)]
      -- A SID with something put into it: an SDDL entry, a separator,
      -- a digit or a letter, anywhere in it.
      genAltered = do
        sid <- genSid
        position <- QC.choose (0, T.length sid)
        inserted <- QC.elements [")(A;OICI;FA;;;WD", ")", "(", ";", "-", "0", "7", "x", "S", " ", "a"]
        pure (T.take position sid <> inserted <> T.drop position sid)
      property prop = do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
      -- FILE_ALL_ACCESS, and FILE_GENERIC_READ | FILE_GENERIC_EXECUTE.
      fullControl = 0x1F01FF
      readAndExecute = 0x1200A9
      -- INHERITED_ACE, which an entry carries that it took from its parent.
      inheritedAceFlag = 0x10 :: Word8
      localSystem = "S-1-5-18"
      -- OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE, without
      -- INHERITED_ACE: passed down to what is made below, and not taken
      -- from the parent.
      passedDown = 0x3
      allow sid mask = DaclEntry 0 passedDown mask (Just sid)
      parentEntries user =
        [allow user fullControl | user /= localSystem]
          <> [allow localSystem fullControl, allow "S-1-5-32-544" fullControl]
      storeEntries user = parentEntries user <> [allow "S-1-5-32-545" readAndExecute]
      -- A parent lets Users list it and passes that to nothing it holds.
      rootEntries user = parentEntries user <> [DaclEntry 0 0 readAndExecute (Just "S-1-5-32-545")]
      -- Entries compare as a set: their order grants nothing.
      carries label expected path = do
        dacl <- entryDacl path
        pure $ case dacl of
          Nothing -> Fail (label <> ": no DACL was read")
          Just found -> assertEqual label (Dacl True (sort expected)) (Dacl (daclProtected found) (sort (daclEntries found)))
      onWindows name check
        | SI.os /= "mingw32" = True <$ putStrLn ("  SKIP  " <> T.unpack name <> ": a POSIX directory has no DACL")
        | otherwise = runTestM name $ do
            user <- processUserSid
            maybe (pure (Fail "no user SID was read")) check user
      -- A folder made in ProgramData as a user makes one there, and
      -- removed after: what a system nix.conf's folder is made in.  An
      -- elevated shell owns it as Administrators, which the check of
      -- ProgramData's own entries needs and which the folder an install
      -- makes is given, so a shell that is not elevated skips.  Nothing a
      -- test does in it is excused when the shell is elevated.
      inProgramData label body = do
        found <- lookupEnv "ProgramData"
        case found of
          Nothing -> pure (Fail "%ProgramData% is not set")
          Just programData ->
            let base = programData </> ("nova-nix-test-system-conf-" <> label)
             in bracket_ (forceRemoveIfExists base) (forceRemoveIfExists base) $ do
                  createDirectoryIfMissing True base
                  made <- inspectConfigEntry (ConfigFolder base)
                  case securityOf made >>= ownerDistrust of
                    Just reason -> Pass <$ putStrLn ("  SKIP  a folder made in ProgramData is not owned by Administrators, which only an elevated shell gives: " <> show reason)
                    Nothing -> body base
      -- The refusal a system nix.conf is read with, where there is one, or
      -- how it was not read.
      refusalOf place file = do
        outcome <- readConfigFileChecked ForDaemon place Nothing file
        pure $ case outcome of
          ConfigFileRead _ -> Right Nothing
          ConfigFileRefused why -> Right (Just why)
          other -> Left other
      securityOf entry = case entry of
        ConfigPresent found -> Just (cfSecurity found)
        _ -> Nothing
      -- Whether an entry of a list is the one for OWNER RIGHTS.
      isOwnerRights entry = case entry of
        AllowEntry _ _ sid -> Just sid == sidFromText "S-1-3-4"
        _ -> False
      -- Whether a read was refused because the file belongs to the account.
      refusedAsOwner owner = refusalHas ("belongs to " <> T.unpack owner)
      refusalHas needle outcome = case outcome of
        Right (Just refusal) -> T.pack needle `T.isInfixOf` T.pack refusal
        _ -> False
      fileRuleOf entry = case entry of
        ConfigPresent found -> Just (configFileDistrust (cfTrusted found) (cfSecurity found))
        _ -> Nothing
      namesOf entry = case entry of
        ConfigPresent found -> Just (cfNames found)
        _ -> Nothing
      -- The accounts an install found to trust against a node it looked at.
      trustOf entry = case entry of
        ConfigPresent found -> Just (cfTrusted found)
        _ -> Nothing
      -- What an install finds against a node it looked at.
      installRefusals node entry = case entry of
        ConfigPresent found -> Just (configNodeRefusals node found)
        _ -> Nothing
      -- Why a file, or the way to it, cannot be trusted.
      refusedWhy outcome = case outcome of
        ConfigFileRefused why -> Just why
        _ -> Nothing
      attempt :: IO a -> IO (Either IOException a)
      attempt = try
      -- A junction at the link's place that leads to the target, which no
      -- privilege makes, and a hard link, for a second name of a file.
      withJunction link target action = do
        Proc.callCommand ("mklink /J \"" <> link <> "\" \"" <> target <> "\"")
        action `finally` Dir.removeDirectoryLink link
      -- A list with one more entry, where one that is added in place goes.
      withEntry added list =
        let (itsOwn, inheritedFromAbove) = break (\entry -> deFlags entry .&. inheritedAceFlag /= 0) (daclEntries list)
         in list {daclEntries = itsOwn <> [added] <> inheritedFromAbove}
      hardLink link target = Proc.callCommand ("mklink /H \"" <> link <> "\" \"" <> target <> "\"")
      otherUser = "S-1-5-21-1-2-3-1002"
      administrators = "S-1-5-32-544"
      users = "S-1-5-32-545"
      authenticatedUsers = "S-1-5-11"
      creatorOwner = "S-1-3-0"
      everyone = "S-1-1-0"
      localService = "S-1-5-19"
      systemAccount = "S-1-5-18"
      -- Modify, FILE_GENERIC_READ | FILE_GENERIC_WRITE |
      -- FILE_GENERIC_EXECUTE | DELETE, which a client edition's drive
      -- root passes down to Authenticated Users.
      modify = 0x1301BF
      -- GENERIC_READ | GENERIC_EXECUTE, which C:\Users passes down to
      -- Everyone.
      genericReadExecute = 0xA0000000
      -- Each right that lets an account change a directory, by its
      -- winnt.h name.
      changingRights =
        [ ("FILE_WRITE_DATA", 0x2),
          ("FILE_APPEND_DATA", 0x4),
          ("FILE_WRITE_EA", 0x10),
          ("FILE_DELETE_CHILD", 0x40),
          ("FILE_WRITE_ATTRIBUTES", 0x100),
          ("DELETE", 0x10000),
          ("WRITE_DAC", 0x40000),
          ("WRITE_OWNER", 0x80000),
          ("GENERIC_ALL", 0x10000000),
          ("GENERIC_WRITE", 0x40000000)
        ]
      -- OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE, as the installer and
      -- nova-nix write their entries.
      passedDownFlags = 0x3
      allowing rights sid = AllowEntry passedDownFlags rights <$> sidFromText sid
      installerEntries = [allowing fullControl someUser, allowing fullControl localSystem, allowing fullControl administrators, allowing readAndExecute users]
      -- The decision for someUser over an owner and a DACL, their SIDs
      -- given as text, which is Nothing when one is not a SID.
      decision owner entries = do
        user <- sidFromText someUser
        security <- DirSecurity <$> traverse sidFromText owner <*> traverse sequenceA entries
        pure (securityDistrust (singleUser user) RootAccess security)
      decides label owner entries expected =
        runTest label (fromMaybe (Fail "a SID in the case is not one") (assertEqual label <$> expected <*> decision owner entries))
      -- The decision for a directory of the access given, with someUser
      -- as the service and buildersGroup as the build accounts' group.
      buildersDecide label access entries expected =
        runTest label $
          withBuilders $ \accounts ->
            fromMaybe
              (Fail "a SID in the case is not one")
              ( assertEqual label
                  <$> expected
                  <*> (securityDistrust accounts access . DirSecurity (Just (saService accounts)) . Just <$> sequenceA entries)
              )
      allowingWith flags rights sid = AllowEntry flags rights <$> sidFromText sid
      -- The build accounts' group's grant on a store's directory.
      createOnlyRights = 0x1000A6
      accepted = Just Nothing
      refusedAs reason = Just <$> reason
      writableBy sid = refusedAs (WritableBy <$> sidFromText sid)
      -- A SID, a DACL and a self-relative security descriptor laid out
      -- as MS-DTYP gives them.  An entry is its type, flags and size,
      -- then its access mask and SID where its type puts them.
      le16 :: Word16 -> BS.ByteString
      le16 value = BS.pack [fromIntegral value, fromIntegral (value `shiftR` 8)]
      le32 :: Word32 -> BS.ByteString
      le32 value = BS.pack [fromIntegral (value `shiftR` shift) | shift <- [0, 8, 16, 24]]
      sidBytes text = do
        rest <- T.stripPrefix "S-1-" text
        (authority, subauthorities) <- case T.splitOn "-" rest of
          first : more -> Just (first, more)
          [] -> Nothing
        value <- readMaybe (T.unpack authority) :: Maybe Integer
        subs <- traverse (readMaybe . T.unpack) subauthorities
        pure (BS.pack (1 : fromIntegral (length subs) : [fromIntegral (value `shiftR` shift) | shift <- [40, 32 .. 0]]) <> foldMap le32 subs)
      entryOf kind flags body = BS.pack [kind, flags] <> le16 (fromIntegral (4 + BS.length body)) <> body
      common kind flags mask sid trailing = entryOf kind flags (le32 mask <> sid <> trailing)
      compound flags mask sid client = entryOf 0x4 flags (le32 mask <> le16 1 <> le16 0 <> sid <> client)
      object kind flags mask objectFlags sid = entryOf kind flags (le32 mask <> le32 objectFlags <> BS.replicate (16 * popCount objectFlags) 0xAB <> sid)
      aclOf entries = BS.pack [2, 0] <> le16 (fromIntegral (8 + sum (map BS.length entries))) <> le16 (fromIntegral (length entries)) <> le16 0 <> mconcat entries
      -- The DACL is Nothing for a descriptor that says it has none, Just
      -- Nothing for a null one, and otherwise the DACL's bytes.
      descriptorOf owner dacl =
        let ownerBytes = fromMaybe BS.empty owner
            daclBytes = fromMaybe BS.empty (join dacl)
            offsetOf part at = if BS.null part then 0 else at
         in BS.pack [1, 0]
              <> le16 (0x8000 .|. maybe 0 (const 0x4) dacl)
              <> le32 (offsetOf ownerBytes 20)
              <> le32 0
              <> le32 0
              <> le32 (offsetOf daclBytes (20 + fromIntegral (BS.length ownerBytes)))
              <> ownerBytes
              <> daclBytes
      -- SIDs spelled byte by byte, apart from sidBytes.
      systemBytes = BS.pack [1, 1, 0, 0, 0, 0, 0, 5, 18, 0, 0, 0]
      administratorsBytes = BS.pack [1, 2, 0, 0, 0, 0, 0, 5, 32, 0, 0, 0, 0x20, 0x02, 0, 0]
      authenticatedBytes = BS.pack [1, 1, 0, 0, 0, 0, 0, 5, 11, 0, 0, 0]
      creatorOwnerBytes = BS.pack [1, 1, 0, 0, 0, 0, 0, 3, 0, 0, 0, 0]
      userBytes = BS.pack [1, 5, 0, 0, 0, 0, 0, 5, 21, 0, 0, 0, 1, 0, 0, 0, 2, 0, 0, 0, 3, 0, 0, 0, 0xE9, 0x03, 0, 0]
      -- Owned by Administrators, with a DACL of one entry, full control
      -- for SYSTEM passed down (OICI), spelled byte by byte.
      fixture =
        BS.pack
          ( [1, 0, 0x04, 0x80, 20, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 36, 0, 0, 0]
              <> [1, 2, 0, 0, 0, 0, 0, 5, 32, 0, 0, 0, 0x20, 0x02, 0, 0]
              <> [2, 0, 28, 0, 1, 0, 0, 0]
              <> [0, 0x03, 20, 0, 0xFF, 0x01, 0x1F, 0, 1, 1, 0, 0, 0, 0, 0, 5, 18, 0, 0, 0]
          )
      setByte index value bytes = BS.take index bytes <> BS.singleton value <> BS.drop (index + 1) bytes
      ownedByUser dacl = descriptorOf (Just userBytes) (Just (Just (aclOf dacl)))
      -- The kinds of entry each layout holds, spelled apart from the
      -- library's tables.
      commonKinds = [0x0, 0x1, 0x2, 0x3, 0x9, 0xA, 0xD, 0xE]
      objectKinds = [0x5, 0x6, 0x7, 0x8, 0xB, 0xC, 0xF, 0x10]
      allowKinds = [0x0, 0x4, 0x5, 0x9, 0xB]
      -- An entry's bytes and what it is read as, for a generated type,
      -- flags, mask, object flags and SID.
      encodedEntry (kind, flags, mask, objectFlags, sidText, clientText) = do
        sid <- sidBytes sidText
        named <- sidFromText sidText
        client <- sidBytes clientText
        clientNamed <- sidFromText clientText
        let meaning
              | kind == 0x0 = AllowEntry flags mask named
              | kind == 0x4 = SpecialAllowEntry kind flags mask named (Just clientNamed)
              | kind `elem` allowKinds = SpecialAllowEntry kind flags mask named Nothing
              | kind `elem` (commonKinds <> objectKinds) = OtherEntry flags named
              | otherwise = UnknownEntry kind flags
            bytes
              | kind == 0x4 = compound flags mask sid client
              | kind `elem` objectKinds = object kind flags mask objectFlags sid
              | otherwise = common kind flags mask sid BS.empty
        pure (bytes, meaning)
      genEntry = (,,,,,) <$> QC.choose (0, 0x14) <*> QC.arbitrary <*> QC.arbitrary <*> QC.choose (0, 3) <*> genSid <*> genSid
      genDacl = QC.oneof [pure Nothing, pure (Just Nothing), Just . Just <$> QC.resize 6 (QC.listOf genEntry)]
      -- A generated descriptor's bytes and what they are read as.
      encodedDescriptor (ownerText, daclSpec) = do
        owner <- traverse sidBytes ownerText
        ownerSid <- traverse sidFromText ownerText
        entries <- traverse (traverse (traverse encodedEntry)) daclSpec
        let dacl = fmap (fmap (aclOf . map fst)) entries
        pure (descriptorOf owner dacl, DirSecurity ownerSid (fmap (map snd) =<< entries))
      -- Open the store again, and expect it refused for the directory,
      -- for the reason given.
      refusedFor root dir reason = do
        store <- unStoreDir <$> canonicalStoreDir (StoreDir root)
        outcome <- try (openStore testLogger (StoreDir root) >>= closeStore)
        pure $ case (reason, outcome) of
          (Nothing, _) -> Fail "the reason names no SID"
          (Just why, Left err)
            | isUserError err -> assertEqual "the refusal" (distrustMessage dir store why) (ioeGetErrorString err)
            | otherwise -> Fail ("expected a refusal, got: " <> T.pack (show (err :: IOException)))
          (Just _, Right ()) -> Fail "the store was opened"
      -- icacls changes a DACL or an owner, as another account's tools
      -- would; its exit code says whether it could.
      icacls args = do
        (code, out, err) <- Proc.readProcessWithExitCode "icacls" args ""
        pure (code, out <> err)
      -- nova-nix makes the store, and icacls changes its parent.
      madeThenChanged label args = do
        let root = scratch label </> "nix" </> "store"
        openStore testLogger (StoreDir root) >>= closeStore
        parent <- takeDirectory . unStoreDir <$> canonicalStoreDir (StoreDir root)
        (code, said) <- icacls (parent : args)
        pure (root, parent, code, said)
  sequence
    [ runTest "a store directory's DACL is protected, with full control for the user, SYSTEM and Administrators and read and execute for Users, each passed down" $
        assertEqual
          "SDDL"
          "D:P(A;OICI;0x1f01ff;;;S-1-5-21-1-2-3-1001)(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)(A;OICI;0x1200a9;;;S-1-5-32-545)"
          (sddlFor someUser StoreAccess),
      runTest "a parent made for a store has a protected DACL with full control for the user, SYSTEM and Administrators, passed down, and read and execute for Users on the parent alone" $
        assertEqual
          "SDDL"
          "D:P(A;OICI;0x1f01ff;;;S-1-5-21-1-2-3-1001)(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)(A;;0x1200a9;;;S-1-5-32-545)"
          (sddlFor someUser RootAccess),
      runTest "the directory of the build accounts' pool has a protected DACL with full control for the user, SYSTEM and Administrators alone, passed down" $
        assertEqual
          "SDDL"
          "D:P(A;OICI;0x1f01ff;;;S-1-5-21-1-2-3-1001)(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)"
          (sddlFor someUser PoolAccess),
      runTest "a store directory's DACL names SYSTEM once when nova-nix runs as SYSTEM" $
        assertEqual
          "SDDL"
          "D:P(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)(A;OICI;0x1200a9;;;S-1-5-32-545)"
          (sddlFor localSystem StoreAccess),
      runTest "a build directory's DACL is protected, with full control for the user alone, passed down" $
        assertEqual "SDDL" "D:P(A;OICI;0x1f01ff;;;S-1-5-21-1-2-3-1001)" (sddlFor someUser OwnerAccess),
      runTest "a slot's build directory's DACL is protected, with full control for the service, the build's logon session and its container where it has one, and read control for OWNER RIGHTS, passed down, with the Low label passed down, and names no owner" $
        let slot container = SlotIdentity <$> sidFromText "S-1-5-21-1-2-3-1100" <*> sidFromText "S-1-5-5-0-1201" <*> traverse sidFromText container
         in assertEqual
              "SDDL"
              (Just "D:P(A;OICI;0x1f01ff;;;S-1-5-21-1-2-3-1001)(A;OICI;0x1f01ff;;;S-1-5-5-0-1201)(A;OICI;0x20000;;;S-1-3-4)S:(ML;OICI;NW;;;LW)")
              (slotDirSddl <$> sidFromText someUser <*> slot Nothing)
              `andThen` assertEqual
                "as SYSTEM"
                (Just "D:P(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-5-0-1201)(A;OICI;0x20000;;;S-1-3-4)S:(ML;OICI;NW;;;LW)")
                (slotDirSddl <$> sidFromText localSystem <*> slot Nothing)
              `andThen` assertEqual
                "in a container"
                (Just "D:P(A;OICI;0x1f01ff;;;S-1-5-21-1-2-3-1001)(A;OICI;0x1f01ff;;;S-1-5-5-0-1201)(A;OICI;0x1f01ff;;;S-1-15-2-1-2-3-4-5-6-7)(A;OICI;0x20000;;;S-1-3-4)S:(ML;OICI;NW;;;LW)")
                (slotDirSddl <$> sidFromText someUser <*> slot (Just "S-1-15-2-1-2-3-4-5-6-7")),
      runTest "a lock file's DACL is protected, with full control for the user, SYSTEM and Administrators alone, passing nothing down, and names SYSTEM once when nova-nix runs as SYSTEM" $
        assertEqual "SDDL" (Just "D:P(A;;0x1f01ff;;;S-1-5-21-1-2-3-1001)(A;;0x1f01ff;;;S-1-5-18)(A;;0x1f01ff;;;S-1-5-32-544)") (trustedFileSddl <$> sidFromText someUser)
          `andThen` assertEqual "as SYSTEM" (Just "D:P(A;;0x1f01ff;;;S-1-5-18)(A;;0x1f01ff;;;S-1-5-32-544)") (trustedFileSddl <$> sidFromText localSystem),
      -- What an existing lock file's DACL is compared with: the SDDL's
      -- entries as Windows reads them back, each passing nothing down.
      runTest "a lock file's DACL reads back as one allow entry for each trusted account, passing nothing down" $
        assertEqual
          "entries"
          (Just [AllowEntry 0 0x1F01FF sid | Just sid <- map sidFromText [someUser, localSystem, "S-1-5-32-544"]])
          (trustedFileEntries <$> sidFromText someUser),
      runTest "the system configuration folder's descriptor is owned by Administrators, with a protected DACL of full control for SYSTEM and Administrators and read and execute for Users, each passed down, and read and execute for OWNER RIGHTS, passed to what the folder holds alone" $
        assertEqual "SDDL" "O:S-1-5-32-544D:P(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)(A;OICI;0x1200a9;;;S-1-5-32-545)(A;OICIIO;0x1200a9;;;S-1-3-4)" systemConfigFolderSddl,
      -- What an existing folder's owner and DACL are compared with: the
      -- SDDL's, as Windows reads them back.
      runTest "the system configuration folder's owner and entries as Windows reads them back are the SDDL's" $
        let entries flags = [AllowEntry flags fullControl sid | Just sid <- map sidFromText [localSystem, administrators]] <> [AllowEntry flags readAndExecute sid | Just sid <- [sidFromText users]]
            ownerRightsEntry = [AllowEntry 0xB readAndExecute sid | Just sid <- [sidFromText "S-1-3-4"]]
         in assertEqual "the folder" (DirSecurity (sidFromText administrators) (Just (entries passedDown <> ownerRightsEntry))) systemConfigFolderSecurity,
      runTest "with the build accounts' groups, a store directory's entries apply to it alone, each group and the capability of the builds' containers may create entries in it and nothing else, and the capability may list it" $
        withBuilders $ \accounts ->
          assertEqual
            "SDDL"
            "D:P(A;;0x1f01ff;;;S-1-5-21-1-2-3-1001)(A;;0x1f01ff;;;S-1-5-18)(A;;0x1f01ff;;;S-1-5-32-544)(A;;0x1200a9;;;S-1-5-32-545)(A;;0x1000a6;;;S-1-5-21-1-2-3-1100)(A;;0x1000a6;;;S-1-5-21-1-2-3-1101)(A;;0x1000a6;;;S-1-15-3-1024-3078285395-60709427-1723996929-106848047-3045348684-3465852029-1662368167-1827777910)(A;;0x100081;;;S-1-15-3-1024-3078285395-60709427-1723996929-106848047-3045348684-3465852029-1662368167-1827777910)S:(ML;;NW;;;LW)"
            (accessSddl accounts StoreAccess),
      runTest "the Low label is on a store's directory alone, and only where there is a build accounts' group, and on no other directory" $
        withBuilders $ \accounts ->
          let labelled = T.isInfixOf "S:(ML;;NW;;;LW)"
           in assertEqual "with the group" [True, False, False, False, False, False] [labelled (accessSddl accounts access) | access <- everyAccess]
                `andThen` assertEqual
                  "without it"
                  [False, False, False, False, False, False]
                  [labelled (accessSddl accounts {saBuilders = []} access) | access <- everyAccess],
      -- A user's own store on a machine that has the group, because the
      -- service is installed, is as a single-user store's always is: no
      -- label and no grant for the group.  A service's virtual account's
      -- store keeps the group.
      runTestM "the build accounts' group is part of a store only where the account that keeps it is a service's, so a user's store on a machine with the group is as a single-user store's" $
        let userSid = do
              subauthorities <- QC.vectorOf 4 (QC.arbitrary :: QC.Gen Word32)
              pure (T.intercalate "-" ("S-1-5-21" : map (T.pack . show) subauthorities))
            nameChars = ['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "-_"
         in property $
              QC.forAll ((,) <$> userSid <*> QC.listOf1 (QC.elements nameChars)) $ \(userText, serviceName) ->
                case (sidFromText userText, traverse sidFromText [buildersGroup, fixedOutputGroup]) of
                  (Just user, Just groups) ->
                    let userStore = storeAccountsFor user groups
                        alone = StoreAccounts user []
                        serviceStore = storeAccountsFor (serviceSid (T.pack serviceName)) groups
                     in QC.conjoin
                          [ QC.counterexample "a user's store has no group" (userStore QC.=== alone),
                            QC.counterexample "a user's directories" ([accessSddl userStore access | access <- everyAccess] QC.=== [accessSddl alone access | access <- everyAccess]),
                            QC.counterexample "a user's registered nodes" ([validPathSddl userStore node | node <- [ValidDirectory, ValidLeaf]] QC.=== [validPathSddl alone node | node <- [ValidDirectory, ValidLeaf]]),
                            QC.counterexample "a user's store directory has no label" (QC.property (not (T.isInfixOf "S:" (accessSddl userStore StoreAccess)))),
                            QC.counterexample "a service's store keeps the group" (saBuilders serviceStore QC.=== groups),
                            QC.counterexample "a service's store directory has the label" (QC.property (T.isInfixOf "S:(ML;;NW;;;LW)" (accessSddl serviceStore StoreAccess)))
                          ]
                  _ -> QC.counterexample ("refused " <> T.unpack userText) False,
      runTest
        "a store's state directory passes the store's grants down, with a build accounts' group or none"
        $ withBuilders
        $ \accounts ->
          assertEqual "SDDL" (sddlFor someUser StoreAccess) (accessSddl accounts StateAccess)
            `andThen` assertEqual "SDDL" (sddlFor someUser StoreAccess) (sddlFor someUser StateAccess),
      runTest "the directory that holds the build directories is a state directory that, where there are build accounts' groups, the capability of the builds' containers may also list, itself alone" $
        withBuilders $ \accounts ->
          assertEqual "with the groups" (accessSddl accounts StateAccess <> "(A;;0x100081;;;" <> Access.sidText storeCapability <> ")") (accessSddl accounts BuildsAccess)
            `andThen` assertEqual "without them" (accessSddl accounts StateAccess) (accessSddl accounts {saBuilders = []} BuildsAccess)
            `andThen` assertEqual "the right is to list and read the attributes of the directory, and to wait on it" (0x1 .|. 0x80 .|. 0x100000) containerListing,
      runTest "the directories that hold the right to list are the volume's root and each directory above the store's root, and inside it the root where it is not the store's directory, and the state directory" $
        let listed store = (\layout -> (containerListedAbove layout, containerListedInside layout (hlStore layout <> "\\.nova-nix"))) <$> handoverLayout store
         in assertEqual "the default store" (Just (["C:\\"], ["C:\\nix", "C:\\nix\\store\\.nova-nix"])) (listed "C:\\nix\\store")
              `andThen` assertEqual "a store in a drive's root, which is its own root" (Just (["D:\\"], ["D:\\store\\.nova-nix"])) (listed "D:\\store")
              `andThen` assertEqual "a store deeper than that" (Just (["E:\\", "E:\\a", "E:\\a\\b"], ["E:\\a\\b\\nix", "E:\\a\\b\\nix\\store\\.nova-nix"])) (listed "E:\\a\\b\\nix\\store"),
      -- A descriptor with no owner, as the system writes one a list is
      -- put back with, whose list is protected or not.
      runTestM "the right to list is given to the builds' containers as one entry after the entries a list holds of its own and before the ones it inherited, once, and taken off again, which leaves the list as it was" $
        let listedDescriptor protected entries =
              let bytes = descriptorOf Nothing (Just (Just (aclOf entries)))
               in if protected then setByte 3 (fromMaybe 0 (BS.indexMaybe bytes 3) .|. 0x10) bytes else bytes
            listing = AllowEntry 0 0x100081 storeCapability
            protectedIn bytes = maybe False (\control -> control .&. 0x10 /= 0) (BS.indexMaybe bytes 3)
         in property $
              QC.forAll ((,) <$> QC.resize 6 (QC.listOf genEntry) <*> QC.arbitrary) $ \(specs, protected) -> case traverse encodedEntry specs of
                Nothing -> QC.counterexample "an entry is not encodable" False
                Just encoded ->
                  let before = listedDescriptor protected (map fst encoded)
                      (explicit, inherited) = break (entryInherited . snd) encoded
                   in case addContainerListing before of
                        Right (ListingWritten after) ->
                          QC.conjoin
                            [ QC.counterexample "the entries" (parseSecurityDescriptor after QC.=== Just (DirSecurity Nothing (Just (map snd explicit <> [listing] <> map snd inherited)))),
                              QC.counterexample "the protection" (protectedIn after QC.=== protected),
                              QC.counterexample "giving it again" (addContainerListing after QC.=== Right ListingKept),
                              QC.counterexample "taking it off" (removeContainerListing after QC.=== Right (ListingWritten before)),
                              QC.counterexample "taking off what is not there" (removeContainerListing before QC.=== Right ListingKept)
                            ]
                        other -> QC.counterexample (show other) False,
      runTest "an entry that lets the builds' containers list the directory is the right already given, and one that does not is not" $
        fromMaybe (Fail "not a SID") $ do
          capability <- sidBytes (Access.sidText storeCapability)
          other <- sidBytes users
          let entry flags mask sid = common 0x0 flags mask sid BS.empty
              written entries = descriptorOf Nothing (Just (Just (aclOf entries)))
              given entries = addContainerListing (written entries)
              listing = entry 0x0 0x100081 capability
              kept entries = Right ListingKept == given entries
          pure $
            assertEqual "the capability's own, applying to the directory" True (kept [entry 0x0 0x100081 capability])
              `andThen` assertEqual "more than that, passed down too" True (kept [entry 0x3 0x1200A9 capability])
              `andThen` assertEqual "less: no right to wait on it" False (kept [entry 0x0 0x81 capability])
              `andThen` assertEqual "another account's" False (kept [entry 0x0 0x1200A9 other])
              `andThen` assertEqual "an entry that only what the directory holds takes does not count, and the entry is added after it" (Right (ListingWritten (written [entry 0xB 0x1200A9 capability, listing]))) (given [entry 0xB 0x1200A9 capability])
              `andThen` assertEqual "an inherited entry comes after it, as Windows orders a list" (Right (ListingWritten (written [entry 0x0 0x1200A9 other, listing, entry 0x10 0x1200A9 other, entry 0x1A 0x1200A9 capability]))) (given [entry 0x0 0x1200A9 other, entry 0x10 0x1200A9 other, entry 0x1A 0x1200A9 capability]),
      runTest "taking the right to list off removes the entry that gives exactly that and no other of the capability's, and no entry of another account" $
        fromMaybe (Fail "not a SID") $ do
          capability <- sidBytes (Access.sidText storeCapability)
          other <- sidBytes users
          let entry flags mask sid = common 0x0 flags mask sid BS.empty
              written entries = descriptorOf Nothing (Just (Just (aclOf entries)))
              listing = entry 0x0 0x100081 capability
              others = [entry 0x0 0x1200A9 other, entry 0x3 0x1200A9 capability, entry 0x0 0x1000A6 capability]
          pure $
            assertEqual "with the others around it" (Right (ListingWritten (written others))) (removeContainerListing (written (take 2 others <> [listing] <> drop 2 others)))
              `andThen` assertEqual "twice over" (Right (ListingWritten (written others))) (removeContainerListing (written (listing : others <> [listing])))
              `andThen` assertEqual "none" (Right ListingKept) (removeContainerListing (written others)),
      runTest "the right to list is not given in a list that is none, which an entry would turn from a list that lets every account in into one that lets only the accounts it names, and not in bytes that are no descriptor" $
        let refused = either (const True) (const False)
         in assertEqual "no list" True (refused (addContainerListing (descriptorOf Nothing Nothing)))
              `andThen` assertEqual "a null list" True (refused (addContainerListing (descriptorOf Nothing (Just Nothing))))
              `andThen` assertEqual "and not taken off one" True (refused (removeContainerListing (descriptorOf Nothing Nothing)))
              `andThen` assertEqual "no bytes" True (refused (addContainerListing BS.empty))
              `andThen` assertEqual "a header alone" True (refused (addContainerListing (BS.take 12 fixture))),
      runTestM "whatever bytes it is given, the right to list is given or refused and never fails" $
        property $
          QC.forAll (BS.pack <$> QC.resize 120 (QC.listOf QC.arbitrary)) $ \bytes ->
            QC.conjoin
              [ QC.property (either (const True) (const True) (addContainerListing bytes)),
                QC.property (either (const True) (const True) (removeContainerListing bytes))
              ],
      runTest "the right to read a link is given to the service as one entry, to read its attributes and to wait on it and nothing else, after the entries the list holds of its own and before the ones it inherited, once" $
        fromMaybe (Fail "not a SID") $ do
          service <- sidBytes (Access.sidText novaNixServiceSid)
          other <- sidBytes users
          let entry flags mask sid = common 0x0 flags mask sid BS.empty
              written entries = descriptorOf Nothing (Just (Just (aclOf entries)))
              (itsOwn, reading, inherited) = (entry 0x0 0x1200A9 other, entry 0x0 0x100080 service, entry 0x10 0x1F01FF other)
          pure $
            assertEqual "given" (Right (ListingWritten (written [itsOwn, reading, inherited]))) (addLinkReading (written [itsOwn, inherited]))
              `andThen` assertEqual "given already" (Right ListingKept) (addLinkReading (written [itsOwn, reading, inherited]))
              `andThen` assertEqual "a null list, which gives it to every account" (Right ListingKept) (addLinkReading (descriptorOf Nothing (Just Nothing))),
      runTest "a registered path is the service's, with a protected DACL for the service, SYSTEM and Administrators, read and execute for Users, the build accounts' group and the capability of the builds' containers, and read-control for its owner, passed down from a directory alone, and an empty system access list that takes any label away" $
        withBuilders $ \accounts ->
          assertEqual
            "single user"
            "O:S-1-5-21-1-2-3-1001D:P(A;OICI;0x1f01ff;;;S-1-5-21-1-2-3-1001)(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)(A;OICI;0x1200a9;;;S-1-5-32-545)(A;OICI;0x20000;;;S-1-3-4)S:"
            (validPathSddl accounts {saBuilders = []} ValidDirectory)
            `andThen` assertEqual
              "build accounts"
              "O:S-1-5-21-1-2-3-1001D:P(A;OICI;0x1f01ff;;;S-1-5-21-1-2-3-1001)(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)(A;OICI;0x1200a9;;;S-1-5-32-545)(A;OICI;0x1200a9;;;S-1-5-21-1-2-3-1100)(A;OICI;0x1200a9;;;S-1-5-21-1-2-3-1101)(A;OICI;0x1200a9;;;S-1-15-3-1024-3078285395-60709427-1723996929-106848047-3045348684-3465852029-1662368167-1827777910)(A;OICI;0x20000;;;S-1-3-4)S:"
              (validPathSddl accounts ValidDirectory)
            `andThen` assertEqual
              "a file or a link, with no inheritance flags"
              "O:S-1-5-21-1-2-3-1001D:P(A;;0x1f01ff;;;S-1-5-21-1-2-3-1001)(A;;0x1f01ff;;;S-1-5-18)(A;;0x1f01ff;;;S-1-5-32-544)(A;;0x1200a9;;;S-1-5-32-545)(A;;0x1200a9;;;S-1-5-21-1-2-3-1100)(A;;0x1200a9;;;S-1-5-21-1-2-3-1101)(A;;0x1200a9;;;S-1-15-3-1024-3078285395-60709427-1723996929-106848047-3045348684-3465852029-1662368167-1827777910)(A;;0x20000;;;S-1-3-4)S:"
              (validPathSddl accounts ValidLeaf)
            `andThen` maybe
              (Fail "SYSTEM is not a SID")
              ( assertEqual
                  "SYSTEM as the service"
                  "O:S-1-5-18D:P(A;OICI;0x1f01ff;;;S-1-5-18)(A;OICI;0x1f01ff;;;S-1-5-32-544)(A;OICI;0x1200a9;;;S-1-5-32-545)(A;OICI;0x20000;;;S-1-3-4)S:"
                  . (`validPathSddl` ValidDirectory)
                  . singleUser
              )
              (sidFromText localSystem),
      runTest "a SID of the form S-1-I-S... is accepted, its authority in decimal or wide hexadecimal" $
        assertEqual
          "refused"
          []
          ( filter
              (isNothing . sidFromText)
              [ "S-1-5-18",
                "S-1-5-32-544",
                "S-1-5-21-1-2-3-1001",
                "S-1-0-0",
                "S-1-5-4294967295",
                "S-1-4294967295-1",
                "S-1-0x123456789abc-1",
                "S-1-0x123456789ABC-1",
                "S-1-5" <> T.replicate 15 "-1"
              ]
          ),
      -- The first is how a trustee would smuggle an Everyone entry into
      -- the DACL.
      runTest "anything else is refused as a SID, an SDDL entry put after one among them" $
        assertEqual
          "accepted"
          []
          ( filter
              (isJust . sidFromText)
              [ "S-1-5-21-1-2-3-1001)(A;OICI;FA;;;WD",
                "x)(A;OICI;FA;;;WD",
                "",
                "S-1-5",
                "S-1-5-",
                "S-1-5--18",
                "S-1-5-018",
                "S-1-05-18",
                "S-1-5-+18",
                "s-1-5-18",
                "S-2-5-18",
                " S-1-5-18",
                "S-1-5-18 ",
                "S-1-4294967296-1",
                "S-1-5-4294967296",
                "S-1-0x000000000005-18",
                "S-1-0x12345678abc-1",
                "S-1-0x12345678abcg-1",
                "S-1-5" <> T.replicate 16 "-1"
              ]
          ),
      runTestM "every SID of the form S-1-I-S... is accepted and is the trustee of exactly the entries each access intends" $
        property $
          QC.forAll genSid $ \user ->
            maybe (QC.counterexample ("refused " <> T.unpack user) False) (rendersIntended user) (sidFromText user),
      runTestM "whatever is accepted as a SID, altered or arbitrary, is the trustee of exactly the entries each access intends" $
        property $
          QC.forAll (QC.oneof [genAltered, T.pack <$> QC.arbitrary]) $ \text ->
            maybe (QC.property True) (rendersIntended text) (sidFromText text),
      -- Two parents are missing, as C:\nix is at a drive root without
      -- the installer, and one is made below the other.
      onWindows "a new store's directories and the parents made for them carry a protected DACL with no entry for Authenticated Users or Everyone" $ \user ->
        fresh "new" $
          bracket (openStore testLogger (StoreDir (scratch "new" </> "nix" </> "store"))) closeStore $ \store -> do
            let root = unStoreDir (stDir store)
            outer <- carries "the outer parent" (rootEntries user) (scratch "new")
            inner <- carries "the inner parent" (rootEntries user) (scratch "new" </> "nix")
            storeDir <- carries "the store directory" (storeEntries user) root
            stateDir <- carries "the state directory" (storeEntries user) (root </> metaDirName)
            pure (outer `andThen` inner `andThen` storeDir `andThen` stateDir),
      onWindows "a build directory carries a protected DACL granting the user alone" $ \user ->
        fresh "build" $ do
          createDirectoryIfMissing True (scratch "build")
          let dir = scratch "build" </> "dir"
          createBuildDir dir
          carries "the build directory" [allow user fullControl] dir,
      -- The open creates the store directory over the file and stops
      -- there, the error naming the store directory.
      onWindows "a file where the store directory would be fails the open with an already-exists error naming it" $ \_ ->
        fresh "file" $ do
          createDirectoryIfMissing True (scratch "file")
          let root = scratch "file" </> "store"
          BS.writeFile root "not a store"
          outcome <- try (openStore testLogger (StoreDir root) >>= closeStore)
          expected <- unStoreDir <$> canonicalStoreDir (StoreDir root)
          pure $ case outcome of
            Left err
              | isAlreadyExistsError err -> assertEqual "the path the error names" (Just expected) (ioeGetFileName err)
              | otherwise -> Fail ("expected an already-exists error, got: " <> T.pack (show (err :: IOException)))
            Right () -> Fail "opened a store over a file",
      -- The directory is made as the test's temporary directories are,
      -- so it takes what its parent passes down; opening a store there
      -- leaves that as it is.
      onWindows "a store directory that already exists keeps its access control list" $ \_ ->
        fresh "existing" $ do
          let root = scratch "existing" </> "store"
          createDirectoryIfMissing True root
          before <- entryDacl root
          openStore testLogger (StoreDir root) >>= closeStore
          after <- entryDacl root
          pure $
            assertEqual "protected before the open" (Just False) (daclProtected <$> before)
              `andThen` assertEqual "the DACL after the open" before after,
      -- The right to list a directory goes into the list the directory
      -- has, in place: the entries it had, in their order and with their
      -- flags, are what is left when it is taken off again.
      onWindows "the right to list is given to a directory in place, as one entry after the entries it holds itself and before those it inherits, once, and taken off again, which leaves its list as it was, one that inherits its list and one that is protected" $ \_ ->
        fresh "listing" $ do
          let inherited = scratch "listing" </> "inherited"
              closed = scratch "listing" </> "closed"
              listing = DaclEntry 0 0 0x100081 (Just (Access.sidText storeCapability))
              through dir = do
                before <- entryDacl dir
                found <- containerListingChanges GivingListing [dir]
                given <- changeContainerListing GivingListing [dir]
                after <- entryDacl dir
                foundAgain <- containerListingChanges GivingListing [dir]
                givenAgain <- changeContainerListing GivingListing [dir]
                kept <- entryDacl dir
                heldFound <- containerListingChanges TakingListingOff [dir]
                taken <- changeContainerListing TakingListingOff [dir]
                restored <- entryDacl dir
                pure $
                  assertEqual (T.pack dir <> ": the directory is found to lack it") (Right [dir]) found
                    `andThen` assertEqual (T.pack dir <> ": giving it") (Right ()) given
                    `andThen` assertEqual (T.pack dir <> ": the list after, with the entry after the entries it holds itself and before those it inherits") (fmap (withEntry listing) before) after
                    `andThen` assertEqual (T.pack dir <> ": the directory is found to have it") (Right []) foundAgain
                    `andThen` assertEqual (T.pack dir <> ": giving it again") (Right ()) givenAgain
                    `andThen` assertEqual (T.pack dir <> ": giving it again changes nothing") after kept
                    `andThen` assertEqual (T.pack dir <> ": it is found to be there to take off") (Right [dir]) heldFound
                    `andThen` assertEqual (T.pack dir <> ": taking it off") (Right ()) taken
                    `andThen` assertEqual (T.pack dir <> ": the list as it was") before restored
          createDirectoryIfMissing True inherited
          createDirectoryWith RootAccess closed
          first <- through inherited
          second <- through closed
          pure (first `andThen` second),
      onWindows "the right to list is refused for a node that is no directory and for a link, not given where an install made the directory and it is gone, and counts for nothing where a directory is not there" $ \_ ->
        fresh "listing-refused" $ do
          let file = scratch "listing-refused" </> "file"
              target = scratch "listing-refused" </> "target"
              link = scratch "listing-refused" </> "link"
              missing = scratch "listing-refused" </> "missing"
              refusedNaming path = either (path `isInfixOf`) (const False)
          createDirectoryIfMissing True target
          BS.writeFile file "not a directory"
          targetBefore <- entryDacl target
          onFile <- changeContainerListing GivingListing [file]
          onLink <- withJunction link target (changeContainerListing GivingListing [link])
          foundMissing <- containerListingChanges GivingListing [missing]
          givingMissing <- changeContainerListing GivingListing [missing]
          takingMissing <- changeContainerListing TakingListingOff [missing]
          foundTaking <- containerListingChanges TakingListingOff [missing]
          targetAfter <- entryDacl target
          pure $
            assertEqual "a file" True (refusedNaming file onFile)
              `andThen` assertEqual "a link" True (refusedNaming link onLink)
              `andThen` assertEqual "the directory a link leads to is as it was" targetBefore targetAfter
              `andThen` assertEqual "a directory that is not there is not among those to change" (Right []) foundMissing
              `andThen` assertEqual "and where an install made it, its being gone is a failure naming it" True (refusedNaming missing givingMissing)
              `andThen` assertEqual "taking it off a directory that is not there is no change" (Right ()) takingMissing
              `andThen` assertEqual "and none is found to take it off" (Right []) foundTaking,
      onWindows "the service is let read a link by one entry on the list of the link itself, once, which changes no list of the folder it is in or of what it leads to, and a folder and a file are given none" $ \_ ->
        fresh "link-reading" $ do
          let target = scratch "link-reading" </> "target"
              link = scratch "link-reading" </> "link"
              file = scratch "link-reading" </> "file"
              reading = DaclEntry 0 0 0x100080 (Just (Access.sidText novaNixServiceSid))
              others = mapM entryDacl [scratch "link-reading", target, file]
          createDirectoryIfMissing True target
          BS.writeFile file "not a link"
          othersBefore <- others
          (before, given, after, givenAgain, kept) <-
            withJunction link target $
              (,,,,) <$> linkDacl link <*> letServiceReadLink link <*> linkDacl link <*> letServiceReadLink link <*> linkDacl link
          refused <- mapM letServiceReadLink [target, file, link]
          othersAfter <- others
          pure $
            assertEqual "given, and again" (Right (), Right ()) (given, givenAgain)
              `andThen` assertEqual "the link's list" (fmap (withEntry reading) before) after
              `andThen` assertEqual "which giving it again leaves" after kept
              `andThen` assertEqual "a folder, a file and a link that is gone" [True, True, True] (map isLeft refused)
              `andThen` assertEqual "the other lists" othersBefore othersAfter,
      -- The volume's own administrative share, which an elevated shell
      -- reaches, so one that is not elevated skips.
      onWindows "a link on a share of a file server is given no entry, and the answer says where it is" $ \_ ->
        fresh "link-shared" $ do
          let target = scratch "link-shared" </> "target"
              link = scratch "link-shared" </> "link"
              shared path = "\\\\localhost\\" <> [if c == ':' then '$' else c | c <- path]
          createDirectoryIfMissing True target
          reached <- Dir.doesDirectoryExist (shared target)
          if not reached
            then Pass <$ putStrLn ("  SKIP  " <> shared target <> " cannot be reached, which takes an elevated shell")
            else do
              (before, outcome, after) <- withJunction link target ((,,) <$> linkDacl link <*> letServiceReadLink (shared link) <*> linkDacl link)
              pure $
                assertEqual "the answer" (Left True) (either (Left . isInfixOf "is on a share of a file server") Right outcome)
                  `andThen` assertEqual "the link's list" before after,
      runTest "the directories down to a store are those below its volume root, outermost first, the store's made with StoreAccess and its parents with RootAccess" $
        assertEqual "the default store" [("C:\\nix", RootAccess), ("C:\\nix\\store", StoreAccess)] (storeDirectories "C:\\nix\\store")
          `andThen` assertEqual
            "a store further down"
            [("D:\\a", RootAccess), ("D:\\a\\_temp", RootAccess), ("D:\\a\\_temp\\store", StoreAccess)]
            (storeDirectories "D:\\a\\_temp\\store")
          `andThen` assertEqual "a store at a drive root" [] (storeDirectories "E:\\")
          `andThen` assertEqual "a trailing separator" [("C:\\nix", RootAccess), ("C:\\nix\\store", StoreAccess)] (storeDirectories "C:\\nix\\store\\"),
      runTest "the directories a store's open checks are those down to the store, then its state directory, made with StateAccess" $
        assertEqual
          "the default store"
          [("C:\\nix", RootAccess), ("C:\\nix\\store", StoreAccess), ("C:\\nix\\store\\.nova-nix", StateAccess)]
          (stateDirectories "C:\\nix\\store\\.nova-nix")
          `andThen` assertEqual "a store at a drive root" [("E:\\.nova-nix", StateAccess)] (stateDirectories "E:\\.nova-nix"),
      decides "install-nova-nix's DACL, on a directory the user owns, is trusted with a store" (Just someUser) (Just installerEntries) accepted,
      decides "a directory Administrators own, as one an elevated shell makes is, is trusted" (Just administrators) (Just installerEntries) accepted,
      decides "a directory SYSTEM owns is trusted" (Just localSystem) (Just installerEntries) accepted,
      decides "a directory another account owns is refused, naming its owner" (Just otherUser) (Just installerEntries) (refusedAs (OwnedBy . Just <$> sidFromText otherUser)),
      decides "a directory with no owner is refused" Nothing (Just installerEntries) (refusedAs (Just (OwnedBy Nothing))),
      decides "a directory with no DACL, or a null one, is refused" (Just someUser) Nothing (refusedAs (Just NoDacl)),
      decides "an empty DACL, which grants no account anything, is trusted" (Just someUser) (Just []) accepted,
      decides
        "the DACL a client edition's drive root passes down is refused for its modify for Authenticated Users"
        (Just someUser)
        (Just [allowing fullControl administrators, allowing fullControl localSystem, allowing readAndExecute users, allowing modify authenticatedUsers])
        (writableBy authenticatedUsers),
      decides
        "the DACL a server edition's drive root passes down is refused for its first grant to Users, to add a subdirectory"
        (Just administrators)
        (Just [allowing fullControl localSystem, allowing fullControl administrators, allowing readAndExecute users, allowing 0x4 users, allowing 0x2 users, allowing 0x10000000 creatorOwner])
        (writableBy users),
      decides
        "read and execute for Users and Everyone, and the generic read and execute C:\\Users passes down, change nothing and are trusted"
        (Just someUser)
        (Just (installerEntries <> [allowing readAndExecute everyone, allowing genericReadExecute everyone]))
        accepted,
      decides "a deny, audit or alarm entry, whatever it names, is trusted" (Just someUser) (Just ((OtherEntry 0x0 <$> sidFromText someUser) : installerEntries)) accepted,
      decides "an entry of a type nova-nix cannot read is refused" (Just someUser) (Just (installerEntries <> [Just (UnknownEntry 0x11 0)])) (refusedAs (Just UnreadableEntry)),
      decides
        "of two entries another account could change the directory through, the first is named"
        (Just someUser)
        (Just [allowing 0x40 authenticatedUsers, allowing fullControl users])
        (writableBy authenticatedUsers),
      buildersDecide
        "the build accounts' group may create entries in the store's directory, by an entry passed to nothing it holds"
        StoreAccess
        (installerEntries <> [allowingWith 0x0 createOnlyRights buildersGroup])
        accepted,
      buildersDecide
        "the build accounts' create-only grant is refused passed down"
        StoreAccess
        (installerEntries <> [allowingWith passedDownFlags createOnlyRights buildersGroup])
        (writableBy buildersGroup),
      buildersDecide
        "the build accounts' create-only grant is refused on a directory other than the store's"
        StateAccess
        (installerEntries <> [allowingWith 0x0 createOnlyRights buildersGroup])
        (writableBy buildersGroup),
      buildersDecide
        "the build accounts' group is refused a right past creating entries"
        StoreAccess
        (installerEntries <> [allowingWith 0x0 (createOnlyRights .|. 0x10000) buildersGroup])
        (writableBy buildersGroup),
      buildersDecide
        "another account's create-only grant on the store's directory is refused"
        StoreAccess
        (installerEntries <> [allowingWith 0x0 createOnlyRights authenticatedUsers])
        (writableBy authenticatedUsers),
      runTest "each right that changes a directory, granted alone to another account, is refused, and every other right together is trusted" $
        foldr
          (\(name, rights) rest -> assertEqual name (writableBy authenticatedUsers) (decision (Just someUser) (Just [allowing rights authenticatedUsers])) `andThen` rest)
          Pass
          changingRights
          `andThen` assertEqual
            "every other right"
            accepted
            (decision (Just someUser) (Just [allowing (complement (foldr ((.|.) . snd) 0 changingRights)) authenticatedUsers])),
      runTest "one SID is trusted whatever the case of its wide authority's hexadecimal digits" $
        fromMaybe (Fail "not a SID") $ do
          user <- sidFromText "S-1-0x123456789abc-1"
          spelled <- sidFromText "S-1-0x123456789ABC-1"
          pure (assertEqual "the decision" Nothing (securityDistrust (singleUser user) RootAccess (DirSecurity (Just spelled) (Just [AllowEntry passedDownFlags fullControl spelled])))),
      -- What nova-nix creates a directory with, read back from the SDDL
      -- it writes.
      runTestM "a directory nova-nix creates, owned by the user, is trusted with a store, for every user and access, with a build accounts' group or none" $
        let readBack user sddl = do
              entries <- sddlEntries sddl
              DirSecurity (Just user) . Just <$> traverse allowEntryOf entries
            allowEntryOf fields = case fields of
              ["A", flags, rights, "", "", trustee] -> AllowEntry <$> flagsOf flags <*> readMaybe (T.unpack rights) <*> sidFromText trustee
              _ -> Nothing
            flagsOf flags = case flags of
              "OICI" -> Just passedDownFlags
              "" -> Just 0x0
              _ -> Nothing
         in property $
              QC.forAll ((,) <$> genSid <*> genSid) $ \(text, groupText) -> case (sidFromText text, sidFromText groupText) of
                (Just user, Just builders) ->
                  QC.conjoin
                    [ QC.counterexample (show (access, accounts)) (fmap (securityDistrust accounts access) (readBack user (accessSddl accounts access)) QC.=== Just Nothing)
                    | accounts <- [singleUser user, StoreAccounts user [builders]],
                      access <- everyAccess
                    ]
                _ -> QC.counterexample ("refused " <> T.unpack text <> " or " <> T.unpack groupText) False,
      runTest "a security descriptor is read as MS-DTYP lays it out" $
        fromMaybe (Fail "not a SID") $ do
          owner <- sidFromText administrators
          system <- sidFromText localSystem
          pure $
            assertEqual "the fixture" (Just (DirSecurity (Just owner) (Just [AllowEntry passedDownFlags fullControl system]))) (parseSecurityDescriptor fixture)
              `andThen` assertEqual "the fixture as built" fixture (descriptorOf (Just administratorsBytes) (Just (Just (aclOf [common 0x0 0x03 fullControl systemBytes BS.empty])))),
      runTest "a mandatory label in a descriptor's system access list is no part of what is read, so a directory with the Low label is trusted as one without" $
        fromMaybe (Fail "not a SID") $ do
          user <- sidFromText someUser
          let dacl = aclOf [common 0x0 0x03 fullControl systemBytes BS.empty]
              -- The label entry's type, SYSTEM_MANDATORY_LABEL_ACE_TYPE, its
              -- mask, no write up, and the Low integrity level's SID.
              label = entryOf 0x11 0 (le32 0x1 <> BS.pack [1, 1, 0, 0, 0, 0, 0, 16, 0x00, 0x10, 0, 0])
              sacl = aclOf [label]
              daclAt = 20 + BS.length userBytes
              withLabel =
                BS.pack [1, 0]
                  <> le16 (0x8000 .|. 0x4 .|. 0x10)
                  <> le32 20
                  <> le32 0
                  <> le32 (fromIntegral (daclAt + BS.length dacl))
                  <> le32 (fromIntegral daclAt)
                  <> userBytes
                  <> dacl
                  <> sacl
              without = descriptorOf (Just userBytes) (Just (Just dacl))
          pure $
            assertEqual "read as it is without" (parseSecurityDescriptor without) (parseSecurityDescriptor withLabel)
              `andThen` assertEqual "the descriptor reads" True (isJust (parseSecurityDescriptor withLabel))
              `andThen` assertEqual "trusted" Nothing (descriptorDistrust (singleUser user) StoreAccess withLabel),
      runTest "an inherit-only entry granting another account a change is refused" $
        fromMaybe (Fail "not a SID") $ do
          user <- sidFromText someUser
          grantee <- sidFromText creatorOwner
          -- OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE | INHERIT_ONLY_ACE
          pure (assertEqual "the decision" (Just (WritableBy grantee)) (descriptorDistrust (singleUser user) RootAccess (ownedByUser [common 0x0 0x0B 0x10000000 creatorOwnerBytes BS.empty]))),
      runTest "a null DACL, a descriptor that says it has no DACL, and one with no owner are refused" $
        fromMaybe (Fail "not a SID") $ do
          user <- sidFromText someUser
          pure $
            assertEqual "a null DACL" (Just NoDacl) (descriptorDistrust (singleUser user) RootAccess (descriptorOf (Just userBytes) (Just Nothing)))
              `andThen` assertEqual "no DACL" (Just NoDacl) (descriptorDistrust (singleUser user) RootAccess (descriptorOf (Just userBytes) Nothing))
              `andThen` assertEqual "no owner" (Just (OwnedBy Nothing)) (descriptorDistrust (singleUser user) RootAccess (descriptorOf Nothing (Just (Just (aclOf []))))),
      runTest "an allow entry of every kind is read with its kind, past a callback's data and an object entry's GUIDs, and a compound entry with both its accounts" $
        fromMaybe (Fail "not a SID") $ do
          user <- sidFromText someUser
          grantee <- sidFromText authenticatedUsers
          system <- sidFromText "S-1-5-18"
          pure $
            assertEqual
              "the entries"
              ( Just
                  ( DirSecurity
                      (Just user)
                      ( Just
                          [ AllowEntry 0x0 0x2 grantee,
                            SpecialAllowEntry 0x9 0x0 0x2 grantee Nothing,
                            SpecialAllowEntry 0x4 0x0 0x2 grantee (Just system),
                            SpecialAllowEntry 0x5 0x0 0x2 grantee Nothing,
                            SpecialAllowEntry 0xB 0x0 0x2 grantee Nothing
                          ]
                      )
                  )
              )
              ( parseSecurityDescriptor
                  ( ownedByUser
                      [ common 0x0 0x0 0x2 authenticatedBytes BS.empty,
                        common 0x9 0x0 0x2 authenticatedBytes "callback data",
                        compound 0x0 0x2 authenticatedBytes systemBytes,
                        object 0x5 0x0 0x2 3 authenticatedBytes,
                        object 0xB 0x0 0x2 1 authenticatedBytes
                      ]
                  )
              ),
      runTest "a deny, audit or alarm entry of every kind grants nothing, and an entry of a later type, such as a mandatory label, is unreadable" $
        fromMaybe (Fail "not a SID") $ do
          user <- sidFromText someUser
          grantee <- sidFromText authenticatedUsers
          let granting kind
                | kind `elem` objectKinds = object kind 0x0 0xFFFFFFFF 2 authenticatedBytes
                | otherwise = common kind 0x0 0xFFFFFFFF authenticatedBytes BS.empty
              restricting = [0x1, 0x2, 0x3, 0xA, 0xD, 0xE, 0x6, 0x7, 0x8, 0xC, 0xF, 0x10]
          pure $
            assertEqual "the entries" (Just (DirSecurity (Just user) (Just (map (const (OtherEntry 0x0 grantee)) restricting)))) (parseSecurityDescriptor (ownedByUser (map granting restricting)))
              `andThen` assertEqual "a mandatory label" (Just UnreadableEntry) (descriptorDistrust (singleUser user) RootAccess (ownedByUser [common 0x11 0x0 0x1 authenticatedBytes BS.empty])),
      runTest "bytes that are not a security descriptor are refused as unreadable" $
        fromMaybe (Fail "not a SID") $ do
          user <- sidFromText someUser
          let malformed =
                [ ("empty", BS.empty),
                  ("a header cut short", BS.take 19 fixture),
                  ("another revision", setByte 0 2 fixture),
                  ("not self-relative", setByte 3 0x00 fixture),
                  ("an owner past the end", setByte 4 200 fixture),
                  ("an ACL past the end", setByte 38 60 fixture),
                  ("an entry past its ACL", setByte 46 40 fixture),
                  ("an entry smaller than its header", setByte 46 2 fixture),
                  ("more entries than the ACL holds", setByte 40 2 fixture),
                  ("a SID of another revision", setByte 20 2 fixture),
                  ("a SID of sixteen subauthorities", descriptorOf (Just (BS.pack [1, 16, 0, 0, 0, 0, 0, 5] <> foldMap le32 (replicate 16 1))) Nothing)
                ]
          pure (foldr (\(name, bytes) rest -> assertEqual name (Just UnreadableDescriptor) (descriptorDistrust (singleUser user) RootAccess bytes) `andThen` rest) Pass malformed),
      runTestM "a descriptor is read back as it was laid out, and no part of it cut short is read" $
        property $
          QC.forAll ((,) <$> QC.oneof [pure Nothing, Just <$> genSid] <*> genDacl) $ \spec -> case encodedDescriptor spec of
            Nothing -> QC.counterexample "a generated SID does not encode" False
            Just (bytes, expected) ->
              parseSecurityDescriptor bytes QC.=== Just expected
                QC..&&. QC.conjoin [QC.counterexample ("cut to " <> show size) (parseSecurityDescriptor (BS.take size bytes) QC.=== Nothing) | size <- [0 .. BS.length bytes - 1]],
      runTest "a refusal names the directory, what is wrong with it and the store, and says to move the directory aside" $
        fromMaybe (Fail "not a SID") $ do
          owner <- sidFromText otherUser
          grantee <- sidFromText authenticatedUsers
          let refusal = distrustMessage "C:\\nix" "C:\\nix\\store"
              advice = ", so the store in C:\\nix\\store cannot be trusted; move C:\\nix aside and let nova-nix or install-nova-nix create it"
          pure $
            assertEqual "another owner" ("C:\\nix belongs to S-1-5-21-1-2-3-1002, not to you, SYSTEM or Administrators" <> advice) (refusal (OwnedBy (Just owner)))
              `andThen` assertEqual "no owner" ("C:\\nix belongs to no one, not to you, SYSTEM or Administrators" <> advice) (refusal (OwnedBy Nothing))
              `andThen` assertEqual "no DACL" ("C:\\nix has no DACL, which lets every account change it" <> advice) (refusal NoDacl)
              `andThen` assertEqual "an unreadable entry" ("C:\\nix carries an access entry of a kind nova-nix cannot read" <> advice) (refusal UnreadableEntry)
              `andThen` assertEqual "a grant" ("C:\\nix lets S-1-5-11 change it" <> advice) (refusal (WritableBy grantee))
              `andThen` assertEqual "an unreadable descriptor" ("C:\\nix has a security descriptor nova-nix cannot read" <> advice) (refusal UnreadableDescriptor),
      runTest "a refusal of a store the service keeps says how to use it and how to take it back, and never to move the directory aside" $
        let refusal = distrustMessage "C:\\nix" "C:\\nix\\store"
            kept = "C:\\nix is kept by the nova-nix service, so the store in C:\\nix\\store is not opened directly; use it through the service, with --store daemon, or take it back as an administrator with: nova-nix daemon uninstall --store \"C:\\nix\\store\""
         in assertEqual "a grant" kept (refusal (WritableBy novaNixServiceSid))
              `andThen` assertEqual "the owner" kept (refusal (OwnedBy (Just novaNixServiceSid)))
              `andThen` assertEqual "a mounted volume's root" kept (refusal (VolumeDistrust "\\\\?\\Volume{0}\\" (WritableBy novaNixServiceSid))),
      -- A store kept by one user has no build accounts, so the group's
      -- create entry on its directory is one more account that can change
      -- it: the refusal names the entry and the command that removes it,
      -- and does not say to move the directory aside.
      runTest "a single-user store's directory that grants the build accounts' group the right to create entries is refused for the entry, with the command that removes it" $
        fromMaybe (Fail "not a SID") $ do
          user <- sidFromText someUser
          group <- sidFromText buildersGroup
          let security = DirSecurity (Just user) (Just [AllowEntry 0 fullControl user, AllowEntry 0 0x6 group])
              message = buildersGrantMessage "nixfod" "C:\\nix\\store" "C:\\nix\\store" group
              groupText = T.unpack buildersGroup
          pure $
            assertEqual "the group's entry is what a single-user store is refused for" (Just (WritableBy group)) (securityDistrust (singleUser user) StoreAccess security)
              `andThen` assertEqual "where the store has build accounts it is trusted" Nothing (securityDistrust (StoreAccounts user [group]) StoreAccess security)
              `andThen` assertEqual "the message names the entry and the command that removes it, and keeps the directory" True (all (`isInfixOf` message) ["nixfod", groupText, "icacls \"C:\\nix\\store\" /remove:g *" <> groupText] && not ("aside" `isInfixOf` message)),
      runTest "a store's directory lacks the build accounts' group's create grant, and the containers', where no entry that applies to the directory gives it the right to add files and subdirectories, and the Low label where it has none" $
        fromMaybe (Fail "not a SID") $
          do
            group <- sidFromText buildersGroup
            other <- sidFromText someUser
            let lacking entries = storeLacks group (DirSecurity (Just other) entries)
                containers = AllowEntry 0 0x1200A6 storeCapability
                grant flags rights = Just [AllowEntry 0 0x1F01FF other, AllowEntry flags rights group, containers]
                handed = grant 0 0x1200A6
            pure $
              assertEqual "a store handed to the service lacks nothing" [] (lacking handed True)
                `andThen` assertEqual "no label" [LacksLowLabel] (lacking handed False)
                `andThen` assertEqual "no entry for the group" [LacksCreateGrant] (lacking (Just [AllowEntry 0 0x1F01FF other, containers]) True)
                `andThen` assertEqual "no entry for the containers, as an install of an earlier release leaves it" [LacksContainerGrant] (lacking (Just [AllowEntry 0 0x1F01FF other, AllowEntry 0 0x1200A6 group]) True)
                `andThen` assertEqual "no DACL" [LacksCreateGrant, LacksContainerGrant, LacksLowLabel] (lacking Nothing False)
                `andThen` assertEqual "an entry that applies only to what the directory holds" [LacksCreateGrant] (lacking (grant 0x8 0x1200A6) True)
                `andThen` assertEqual "an entry without the right to add a subdirectory" [LacksCreateGrant] (lacking (grant 0 0x2) True)
                `andThen` assertEqual "an entry for another account" [LacksCreateGrant] (lacking (Just [AllowEntry 0 0x1200A6 other, containers]) True),
      runTest "the SIDs Windows derives for a capability's name and an AppContainer's name are its own: registryRead's and lpacCom's as Windows gives them, and an AppContainer's as Windows gave one in a measurement" $
        assertEqual "registryRead" (sidFromText "S-1-15-3-1024-1065365936-1281604716-3511738428-1654721687-432734479-3232135806-4053264122-3456934681") (Just (capabilitySid "registryRead"))
          `andThen` assertEqual "lpacCom" (sidFromText "S-1-15-3-1024-2405443489-874036122-4286035555-1823921565-1746547431-2453885448-3625952902-991631256") (Just (capabilitySid "lpacCom"))
          `andThen` assertEqual "a capability's name in any case" (capabilitySid "registryRead") (capabilitySid "REGISTRYREAD")
          `andThen` assertEqual "an AppContainer" (sidFromText "S-1-15-2-1116071899-836887948-1837292738-980598596-36666752-2741392614-3270908462") (Just (appContainerSid "lpx-00b2bfb4000022b8")),
      runTest
        "the refusal of a build in a store that lacks what a service is handed names the store and each thing it lacks"
        $ let message = storeSlotsMessage "C:\\nix\\store" [LacksCreateGrant, LacksLowLabel]
              only = storeSlotsMessage "C:\\nix\\store" [LacksLowLabel]
           in assertEqual "both" True (all (`T.isInfixOf` message) ["C:\\nix\\store", "was not handed to a service", "no right to create files and directories", "Low mandatory label"])
                `andThen` assertEqual "the label alone" True ("Low mandatory label" `T.isInfixOf` only && not ("no right to create" `T.isInfixOf` only))
                `andThen` assertEqual "no build as the process's own account is offered" False ("build-users-group" `T.isInfixOf` message),
      -- The first open checks every directory above the store's parents
      -- in the temporary directory, which nova-nix did not make; the
      -- second checks those it made.
      onWindows "a store nova-nix made, and the parents it made for it, are trusted when it is opened again" $ \_ ->
        fresh "reopened" $ do
          let root = scratch "reopened" </> "nix" </> "store"
          openStore testLogger (StoreDir root) >>= closeStore
          outcome <- try (openStore testLogger (StoreDir root) >>= closeStore)
          pure (either (\err -> Fail ("the second open failed: " <> T.pack (show (err :: IOException)))) (const Pass) outcome),
      -- A path is made canonical as registration makes it, on a machine
      -- with no build accounts' group: each node the user's, as the
      -- service's, with a valid path's protected DACL, the exec stream
      -- and so the NAR hash kept.
      onWindows "a path made canonical gives each node the service as owner and a valid path's protected DACL, and keeps its NAR hash" $ \user ->
        fresh "valid-path" $ do
          let root = scratch "valid-path" </> "path"
              tool = root </> "sub" </> "tool.exe"
              -- A directory's entries are passed down; a file's carry no
              -- inheritance flags.
              validEntries flags = map (\(sid, mask) -> DaclEntry 0 flags mask (Just sid)) ([(user, fullControl) | user /= localSystem] <> [(localSystem, fullControl), ("S-1-5-32-544", fullControl), ("S-1-5-32-545", readAndExecute), ("S-1-3-4", readControl)])
              -- READ_CONTROL alone, which OWNER RIGHTS is given.
              readControl = 0x20000
          createDirectoryIfMissing True (takeDirectory tool)
          BS.writeFile tool "a program"
          ExecBit.markExecutable tool
          BS.writeFile (root </> "data") "data"
          before <- ExecBit.narHashOfPath processCaseHack root
          canonicalizeMetadata root
          after <- ExecBit.narHashOfPath processCaseHack root
          rootDacl <- carries "the path" (validEntries passedDown) root
          dirDacl <- carries "a directory in it" (validEntries passedDown) (takeDirectory tool)
          fileDacl <- carries "a file in it" (validEntries 0x0) tool
          owners <- traverse entryOwner [root, takeDirectory tool, tool, root </> "data"]
          executable <- ExecBit.isExecutable tool
          pure $
            assertEqual "the NAR hash" before after
              `andThen` rootDacl
              `andThen` dirDacl
              `andThen` fileDacl
              `andThen` assertEqual "the owners" (replicate 4 (Just user)) owners
              `andThen` assertEqual "the exec stream" True executable,
      -- An evaluation's write can come before the store is opened: its
      -- directories are made as the open makes them, and the state
      -- directory, which only the open makes, is not.
      onWindows "a store an evaluation writes to first is made closed to other users, its parents too" $ \user ->
        fresh "eval-first" $ do
          let root = scratch "eval-first" </> "nix" </> "store"
          written <- evalNixIOStore (StoreDir root) tmpBase "builtins.toFile \"written\" \"by an evaluation\""
          outer <- carries "the outer parent" (rootEntries user) (scratch "eval-first")
          inner <- carries "the inner parent" (rootEntries user) (scratch "eval-first" </> "nix")
          storeDir <- carries "the store directory" (storeEntries user) root
          stateMade <- doesDirectoryExist (root </> metaDirName)
          pure $
            either (\err -> Fail ("the evaluation failed: " <> err)) (const Pass) written
              `andThen` outer
              `andThen` inner
              `andThen` storeDir
              `andThen` assertEqual "the state directory made" False stateMade,
      onWindows "an evaluation's write into a store whose parent lets Authenticated Users change it is refused in the open's words" $ \_ ->
        fresh "eval-refused" $ do
          (root, parent, code, said) <- madeThenChanged "eval-refused" ["/grant", "*" <> T.unpack authenticatedUsers <> ":(OI)(CI)(M)"]
          store <- unStoreDir <$> canonicalStoreDir (StoreDir root)
          written <- evalNixIOStore (StoreDir root) tmpBase "builtins.toFile \"written\" \"by an evaluation\""
          pure $ case (code, written, sidFromText authenticatedUsers) of
            (ExitFailure _, _, _) -> Fail ("icacls could not grant the right: " <> T.pack said)
            (ExitSuccess, Left err, Just grantee)
              | T.pack (distrustMessage parent store (WritableBy grantee)) `T.isInfixOf` err -> Pass
            (ExitSuccess, outcome, _) -> Fail ("expected the write refused, got: " <> T.pack (show outcome)),
      -- LOCAL SERVICE stands for another user: giving a directory away
      -- takes the restore privilege an elevated shell holds.
      onWindows "a store whose parent another account owns is refused, naming the parent and its owner" $ \_ ->
        fresh "owned" $ do
          (root, parent, code, said) <- madeThenChanged "owned" ["/setowner", "*" <> T.unpack localService]
          case code of
            ExitFailure _ -> Pass <$ putStrLn ("  SKIP  giving a directory another owner needs an elevated shell: " <> said)
            ExitSuccess -> refusedFor root parent (OwnedBy . Just <$> sidFromText localService),
      onWindows "a store whose parent lets Authenticated Users change it is refused, by the read-only queries too, naming the parent and them" $ \_ ->
        fresh "granted" $ do
          (root, parent, code, said) <- madeThenChanged "granted" ["/grant", "*" <> T.unpack authenticatedUsers <> ":(OI)(CI)(M)"]
          case code of
            ExitFailure _ -> pure (Fail ("icacls could not grant the right: " <> T.pack said))
            ExitSuccess -> do
              opened <- refusedFor root parent (WritableBy <$> sidFromText authenticatedUsers)
              store <- unStoreDir <$> canonicalStoreDir (StoreDir root)
              queried <- try (sqValidPaths (localQueries (StoreDir root)) Set.empty)
              pure $
                opened `andThen` case (queried, sidFromText authenticatedUsers) of
                  (Left err, Just grantee)
                    | isUserError err -> assertEqual "the read-only refusal" (distrustMessage parent store (WritableBy grantee)) (ioeGetErrorString err)
                  (outcome, _) -> Fail ("expected the read-only queries refused, got: " <> T.pack (show (outcome :: Either IOException (Set.Set StorePath)))),
      -- Upstream's database beside the store makes the store's tree
      -- answer a read-only query in place of nova-nix's database.
      onWindows "a store upstream's database also manages, whose parent lets Authenticated Users change it, is refused before its tree answers a query" $ \_ ->
        fresh "upstream" $ do
          (root, parent, code, said) <- madeThenChanged "upstream" ["/grant", "*" <> T.unpack authenticatedUsers <> ":(OI)(CI)(M)"]
          let upstreamDatabase = parent </> "var" </> "nix" </> "db" </> "db.sqlite"
          createDirectoryIfMissing True (takeDirectory upstreamDatabase)
          BS.writeFile upstreamDatabase BS.empty
          store <- unStoreDir <$> canonicalStoreDir (StoreDir root)
          queried <- try (sqValidPaths (localQueries (StoreDir root)) Set.empty)
          pure $ case (code, queried, sidFromText authenticatedUsers) of
            (ExitFailure _, _, _) -> Fail ("icacls could not grant the right: " <> T.pack said)
            (ExitSuccess, Left err, Just grantee)
              | isUserError err -> assertEqual "the refusal" (distrustMessage parent store (WritableBy grantee)) (ioeGetErrorString err)
            (ExitSuccess, outcome, _) -> Fail ("expected the query refused, got: " <> T.pack (show (outcome :: Either IOException (Set.Set StorePath)))),
      onWindows "a store whose parent passes down full control for CREATOR OWNER, an inherit-only entry, is refused" $ \_ ->
        fresh "inherit-only" $ do
          (root, parent, code, said) <- madeThenChanged "inherit-only" ["/grant", "*" <> T.unpack creatorOwner <> ":(OI)(CI)(IO)(F)"]
          case code of
            ExitFailure _ -> pure (Fail ("icacls could not grant the right: " <> T.pack said))
            ExitSuccess -> refusedFor root parent (WritableBy <$> sidFromText creatorOwner),
      onWindows "a store whose parent grants Users read and execute and denies Guests a write is trusted" $ \_ ->
        fresh "read-only" $ do
          (root, parent, granted, said) <- madeThenChanged "read-only" ["/grant", "*" <> T.unpack users <> ":(OI)(CI)(RX)"]
          (denied, deniedSaid) <- icacls [parent, "/deny", "*S-1-5-32-546:(W)"]
          case (granted, denied) of
            (ExitSuccess, ExitSuccess) -> do
              outcome <- try (openStore testLogger (StoreDir root) >>= closeStore)
              pure (either (\err -> Fail ("the open failed: " <> T.pack (show (err :: IOException)))) (const Pass) outcome)
            _ -> pure (Fail ("icacls could not change the DACL: " <> T.pack (said <> deniedSaid))),
      onWindows "a system nix.conf is trusted in the folder an install makes, and refused naming the folder and Users once the folder lets Users change it" $ \_ ->
        inProgramData "folder-refused" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
          createSystemConfigFolder folder
          BS.writeFile file "trusted-users = root\n"
          before <- refusalOf SystemConfigFile file
          (code, said) <- icacls [folder, "/grant", "*" <> T.unpack users <> ":(OI)(CI)(M)"]
          after <- refusalOf SystemConfigFile file
          pure $ case (code, after) of
            (ExitFailure _, _) -> Fail ("icacls could not grant the right: " <> T.pack said)
            (ExitSuccess, Right (Just refusal))
              | T.pack ("\\nix lets " <> T.unpack users <> " change it") `T.isInfixOf` T.pack refusal -> assertEqual "trusted before the grant" (Right Nothing) before
              | otherwise -> Fail ("the refusal does not name the folder and Users: " <> T.pack refusal)
            (ExitSuccess, other) -> Fail ("expected the file refused, got: " <> T.pack (show other)),
      onWindows "a system nix.conf is refused where its own list lets Users change it, though its folder is the install's, and so is a file it includes" $ \_ ->
        inProgramData "file-refused" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
              naming place = \case
                Right (Just refusal) -> T.pack (file <> " lets " <> T.unpack users <> " change it") `T.isInfixOf` T.pack refusal && T.pack place `T.isInfixOf` T.pack refusal
                _ -> False
          createSystemConfigFolder folder
          BS.writeFile file "trusted-users = *\n"
          before <- refusalOf SystemConfigFile file
          includedBefore <- refusalOf IncludedConfigFile file
          (code, said) <- icacls [file, "/grant", "*" <> T.unpack users <> ":(M)"]
          system <- refusalOf SystemConfigFile file
          included <- refusalOf IncludedConfigFile file
          pure $ case code of
            ExitFailure _ -> Fail ("icacls could not grant the right: " <> T.pack said)
            ExitSuccess ->
              assertEqual "trusted before the grant" (Right Nothing) before
                `andThen` assertEqual "an included file, too" (Right Nothing) includedBefore
                `andThen` assertEqual "the system file is refused, naming the file and Users" True (naming "as the system configuration the service reads" system)
                `andThen` assertEqual "the included file is refused as part of it" True (naming "as part of the system configuration the service reads" included),
      onWindows "a system nix.conf whose folder above lets Users delete what it holds is refused, naming the folder above" $ \_ ->
        inProgramData "above-refused" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
          createSystemConfigFolder folder
          BS.writeFile file "trusted-users = root\n"
          before <- refusalOf SystemConfigFile file
          (code, said) <- icacls [base, "/grant", "*" <> T.unpack users <> ":(M)"]
          after <- refusalOf SystemConfigFile file
          pure $ case (code, after) of
            (ExitFailure _, _) -> Fail ("icacls could not grant the right: " <> T.pack said)
            (ExitSuccess, Right (Just refusal))
              | T.pack (base <> " lets " <> T.unpack users <> " change it") `T.isInfixOf` T.pack refusal -> assertEqual "trusted before the grant" (Right Nothing) before
              | otherwise -> Fail ("the refusal does not name the folder above and Users: " <> T.pack refusal)
            (ExitSuccess, other) -> Fail ("expected the file refused, got: " <> T.pack (show other)),
      onWindows "a system nix.conf is read whole through the handle that was checked, whatever the letter case of its path, and what is not there, is a directory or is a link is not read as a file" $ \_ ->
        inProgramData "reads" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
              contents = "trusted-users = root\nsandbox = true\n"
              linked = folder </> "linked"
              target = folder </> "target"
              directory = folder </> "directory"
          createSystemConfigFolder folder
          BS.writeFile file contents
          createDirectoryIfMissing True target
          createDirectoryIfMissing True directory
          absent <- readConfigFileChecked ForDaemon SystemConfigFile Nothing (folder </> "missing.conf")
          absentFolder <- readConfigFileChecked ForDaemon SystemConfigFile Nothing (base </> "missing" </> "nix.conf")
          inFolder <- readConfigFileChecked ForDaemon SystemConfigFile Nothing directory
          whole <- readConfigFileChecked ForDaemon SystemConfigFile Nothing file
          otherCase <- readConfigFileChecked ForDaemon SystemConfigFile Nothing (map toUpper file)
          viaLink <- withJunction linked target (readConfigFileChecked ForDaemon SystemConfigFile Nothing linked)
          pure $
            assertEqual "nothing there, in folders no account can replace" ConfigFileGone absent
              `andThen` assertEqual "no folder either" ConfigFileGone absentFolder
              `andThen` assertEqual "a directory holds no settings, and has nothing to refuse" ConfigFileNotAFile inFolder
              `andThen` assertEqual "the bytes the handle held, trusted" (ConfigFileRead contents) whole
              `andThen` assertEqual "the same file by a path of other letter case" (ConfigFileRead contents) otherCase
              `andThen` case viaLink of
                ConfigFileRefused refusal
                  | T.pack "is a link, which is not followed" `T.isInfixOf` T.pack refusal -> Pass
                other -> Fail ("expected a link refused, got: " <> T.pack (show other)),
      onWindows "a file that is not there, or is a directory, is refused where a folder on the way is one an account can replace, and is not before" $ \_ ->
        inProgramData "replaceable" $ \base -> do
          let folder = base </> "nix"
              missing = folder </> "nix.conf"
              directory = folder </> "directory"
          createSystemConfigFolder folder
          createDirectoryIfMissing True directory
          absentBefore <- readConfigFileChecked ForDaemon SystemConfigFile Nothing missing
          directoryBefore <- readConfigFileChecked ForDaemon SystemConfigFile Nothing directory
          (code, said) <- icacls [base, "/grant", "*" <> T.unpack users <> ":(M)"]
          absent <- readConfigFileChecked ForDaemon SystemConfigFile Nothing missing
          absentIncluded <- readConfigFileChecked ForDaemon IncludedConfigFile Nothing missing
          inFolder <- readConfigFileChecked ForDaemon SystemConfigFile Nothing directory
          let naming place = \case
                Just refusal -> T.pack (base <> " lets " <> T.unpack users <> " change it") `T.isInfixOf` T.pack refusal && T.pack place `T.isInfixOf` T.pack refusal
                Nothing -> False
          pure $ case code of
            ExitFailure _ -> Fail ("icacls could not grant the right: " <> T.pack said)
            ExitSuccess ->
              assertEqual "a missing system file, in folders no account can replace" ConfigFileGone absentBefore
                `andThen` assertEqual "a directory in the file's place, in the same folders" ConfigFileNotAFile directoryBefore
                `andThen` assertEqual "a missing system file, once Users can change the folder above" True (naming "as the system configuration the service reads" (refusedWhy absent))
                `andThen` assertEqual "a missing include, too" True (naming "as part of the system configuration the service reads" (refusedWhy absentIncluded))
                `andThen` assertEqual "a directory in the file's place, in the same folders" True (naming "as the system configuration the service reads" (refusedWhy inFolder)),
      onWindows "a system nix.conf reached through a junction in the middle of its path is refused naming the junction, without a byte of what it leads to being read" $ \_ ->
        inProgramData "mid-link" $ \base -> do
          let real = base </> "real"
              link = base </> "link"
              file = real </> "nix" </> "nix.conf"
              unparsable = "NOT-A-SETTING-SENTINEL-4f6c !!!\n"
          createDirectoryIfMissing True real
          createSystemConfigFolder (real </> "nix")
          BS.writeFile file unparsable
          direct <- readConfigFileChecked ForDaemon SystemConfigFile Nothing file
          through <- withJunction link real (readConfigFileChecked ForDaemon SystemConfigFile Nothing (link </> "nix" </> "nix.conf"))
          included <- withJunction link real (readConfigFileChecked ForDaemon IncludedConfigFile Nothing (link </> "nix" </> "nix.conf"))
          pure $
            assertEqual "by its own path, the bytes are read, trusted or not as parsable" (ConfigFileRead unparsable) direct
              `andThen` case through of
                ConfigFileRefused refusal
                  | T.pack (link <> " is a link, which is not followed, so " <> link </> "nix" </> "nix.conf" <> " cannot be trusted") `T.isInfixOf` T.pack refusal
                      && not (T.pack "SENTINEL" `T.isInfixOf` T.pack refusal) ->
                      Pass
                other -> Fail ("expected the junction refused by name, with nothing read, got: " <> T.pack (show other))
              `andThen` case included of
                ConfigFileRefused refusal
                  | T.pack (link <> " is a link, which is not followed") `T.isInfixOf` T.pack refusal && T.pack "as part of the system configuration" `T.isInfixOf` T.pack refusal -> Pass
                other -> Fail ("expected the junction refused for an included file too, got: " <> T.pack (show other)),
      onWindows "a system nix.conf in a folder that is a junction, and a junction as the file itself, are refused as links, and a network path or a path with no drive is refused by its text" $ \_ ->
        inProgramData "last-links" $ \base -> do
          let real = base </> "real"
              folderLink = base </> "folder-link"
              fileLink = real </> "nix.conf"
              target = base </> "target"
          createSystemConfigFolder real
          createDirectoryIfMissing True target
          viaFolder <- withJunction folderLink real (readConfigFileChecked ForDaemon SystemConfigFile Nothing (folderLink </> "nix.conf"))
          viaFile <- withJunction fileLink target (readConfigFileChecked ForDaemon SystemConfigFile Nothing fileLink)
          network <- readConfigFileChecked ForDaemon SystemConfigFile Nothing "\\\\server\\share\\conf\\nix.conf"
          relative <- readConfigFileChecked ForDaemon SystemConfigFile Nothing "nix.conf"
          let linkRefused node = \case
                ConfigFileRefused refusal -> T.pack (node <> " is a link, which is not followed") `T.isInfixOf` T.pack refusal
                _ -> False
              textRefused needle = \case
                ConfigFileRefused refusal -> T.pack needle `T.isInfixOf` T.pack refusal
                _ -> False
          pure $
            assertEqual "a junction where the folder goes" True (linkRefused folderLink viaFolder)
              `andThen` assertEqual "a junction where the file goes" True (linkRefused fileLink viaFile)
              `andThen` assertEqual "a network path, before anything is opened" True (textRefused "is a network or device path" network)
              `andThen` assertEqual "a path with no drive, before anything is opened" True (textRefused "is not an absolute path on a drive" relative),
      onWindows "a file an include names in a folder an account can replace is refused as part of the system configuration, and is trusted before, and in a folder an administrator made below the folder the install makes" $ \_ ->
        inProgramData "include-refused" $ \base -> do
          let folder = base </> "included"
              included = folder </> "extra.conf"
              below = base </> "nix" </> "below"
              deeper = below </> "extra.conf"
          createSystemConfigFolder folder
          BS.writeFile included "sandbox = true\n"
          createSystemConfigFolder (base </> "nix")
          createSystemConfigFolder below
          BS.writeFile deeper "sandbox = true\n"
          before <- readConfigFileChecked ForDaemon IncludedConfigFile Nothing included
          nested <- readConfigFileChecked ForDaemon IncludedConfigFile Nothing deeper
          (code, said) <- icacls [base, "/grant", "*" <> T.unpack users <> ":(M)"]
          outcome <- readConfigFileChecked ForDaemon IncludedConfigFile Nothing included
          pure $ case (code, outcome) of
            (ExitFailure _, _) -> Fail ("icacls could not grant the right: " <> T.pack said)
            (ExitSuccess, ConfigFileRefused refusal)
              | T.pack (base <> " lets " <> T.unpack users <> " change it") `T.isInfixOf` T.pack refusal && T.pack "as part of the system configuration the service reads" `T.isInfixOf` T.pack refusal ->
                  assertEqual "trusted before the grant" (ConfigFileRead "sandbox = true\n") before
                    `andThen` assertEqual "a file in a folder an administrator made below the install's, before the grant" (ConfigFileRead "sandbox = true\n") nested
            (ExitSuccess, other) -> Fail ("expected the included file refused for its folder, got: " <> T.pack (show other)),
      onWindows "a system nix.conf that an account other than an administrator owns is refused whatever its list says, and an administrator's own is trusted, the runner's account being one" $ \user ->
        inProgramData "owners" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
          createSystemConfigFolder folder
          BS.writeFile file "trusted-users = root\n"
          inherited <- inspectConfigEntry (ConfigFile file)
          (ownedCode, ownedSaid) <- icacls [file, "/setowner", "*" <> T.unpack user]
          byRunner <- refusalOf SystemConfigFile file
          byRunnerForInstall <- readConfigFileChecked ForInstall SystemConfigFile Nothing file
          runnerOwned <- inspectConfigEntry (ConfigFile file)
          (otherCode, otherSaid) <- icacls [file, "/setowner", "*" <> T.unpack localService]
          byService <- refusalOf SystemConfigFile file
          included <- refusalOf IncludedConfigFile file
          serviceOwned <- inspectConfigEntry (ConfigFile file)
          pure $ case (ownedCode, otherCode) of
            (ExitFailure _, _) -> Fail ("icacls could not give the file the account's own owner: " <> T.pack ownedSaid)
            (_, ExitFailure _) -> Fail ("icacls could not give the file another owner: " <> T.pack otherSaid)
            _ ->
              assertEqual "the file inherits the entry for OWNER RIGHTS" True (any isOwnerRights (maybe [] (fromMaybe [] . dsDacl) (securityOf inherited)))
                `andThen` assertEqual "the runner's account is an administrator, so its file is trusted" (Right Nothing) byRunner
                `andThen` assertEqual "an install's read of it passes too" (ConfigFileRead "trusted-users = root\n") byRunnerForInstall
                `andThen` assertEqual "an install does not trust the account that runs it as such" (Just Nothing) (taSelf <$> trustOf runnerOwned)
                `andThen` assertEqual "and asks Windows of the owner, which says it is an administrator" (Just AdministratorAccount) (trustOf runnerOwned >>= \trust -> sidFromText user >>= (`lookup` taAsked trust))
                `andThen` assertEqual "LOCAL SERVICE's is refused, though the entry for OWNER RIGHTS limits what an owner may do" True (refusedAsOwner localService byService)
                `andThen` assertEqual "and so is an included file" True (refusedAsOwner localService included)
                `andThen` assertEqual "an install refuses it too, and says to replace it" True (any (T.isInfixOf (T.pack "replace it: read it, delete it") . T.pack) (fromMaybe [] (installRefusals (ConfigFile file) serviceOwned))),
      onWindows "a system nix.conf that an administrator's process holds open without sharing it is refused by the service, naming the file, and not waited for" $ \_ ->
        inProgramData "held-open" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
          createSystemConfigFolder folder
          BS.writeFile file "trusted-users = root\n"
          before <- readConfigFileChecked ForDaemon SystemConfigFile Nothing file
          held <- withFileHeldOpen file (readConfigFileChecked ForDaemon SystemConfigFile Nothing file)
          after <- readConfigFileChecked ForDaemon SystemConfigFile Nothing file
          pure $
            assertEqual "trusted before" (ConfigFileRead "trusted-users = root\n") before
              `andThen` assertEqual "the file held open is refused, naming it" (ConfigFileRefused (file <> " cannot be read, since another process holds it open, so " <> file <> " cannot be trusted as the system configuration the service reads; close what holds it open, and start the service again")) held
              `andThen` assertEqual "and trusted once it is released" (ConfigFileRead "trusted-users = root\n") after,
      onWindows "a system nix.conf with two names is refused by the service, naming the file, and so is the same file as an include" $ \_ ->
        inProgramData "service-names" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
          createSystemConfigFolder folder
          BS.writeFile file "trusted-users = root\n"
          hardLink (base </> "other-name") file
          system <- refusalOf SystemConfigFile file
          included <- refusalOf IncludedConfigFile file
          pure $
            assertEqual "the system file" True (refusalHas (file <> " has 2 names") system)
              `andThen` assertEqual "says to replace it" True (refusalHas "replace it: read it, delete it" system)
              `andThen` assertEqual "an included file" True (refusalHas (file <> " has 2 names") included),
      onWindows "a failure after the system configuration folder is made keeps it, empty and protected, and says so, and one after a folder was given its list puts back the list it had" $ \_ ->
        inProgramData "undone" $ \base -> do
          let folder = base </> "nix"
              given = base </> "given"
              cause = "the store was handed over" :: Text
              undoing plan = do
                made <- makeSystemConfig plan
                case made of
                  Left refusal -> pure (Left refusal)
                  Right changes -> Right <$> undoConfigMade changes cause
          madeThenUndone <- undoing (splitPlan Map.empty [MakeConfigFolder folder])
          keptEntry <- inspectConfigEntry (ConfigFolder folder)
          keptNames <- Dir.listDirectory folder
          createSystemConfigFolder given
          (code, said) <- icacls [given, "/remove:g", "*S-1-3-4"]
          lacking <- inspectConfigEntry (ConfigFolder given)
          protectedThenUndone <- undoing (splitPlan Map.empty [ProtectConfigFolder given])
          restored <- inspectConfigEntry (ConfigFolder given)
          pure $ case code of
            ExitFailure _ -> Fail ("icacls could not remove the entry: " <> T.pack said)
            ExitSuccess ->
              assertEqual "the folder is made, and the failure says it is kept" (Right (cause <> "; the changes made to the system configuration folder were undone except that the folder " <> T.pack folder <> ", which this install made, was kept, empty and protected, so that no other account can make it")) madeThenUndone
                `andThen` assertEqual "and it is there, with the owner and list an install gives it" (Just systemConfigFolderSecurity) (securityOf keptEntry)
                `andThen` assertEqual "and holds nothing" [] keptNames
                `andThen` assertEqual "the list is given, and the failure says so" (Right (cause <> "; the changes made to the system configuration folder were undone")) protectedThenUndone
                `andThen` assertEqual "and the list it had is back" (securityOf lacking) (securityOf restored),
      onWindows "a folder SYSTEM owned has its owner put back by the undo, which the process may assign by the restore privilege it enables for that call" $ \_ ->
        inProgramData "system-owned" $ \base -> do
          let folder = base </> "nix"
          createSystemConfigFolder folder
          (code, said) <- icacls [folder, "/setowner", "*" <> T.unpack systemAccount]
          before <- inspectConfigEntry (ConfigFolder folder)
          saved <- protectConfigFolder folder
          given <- inspectConfigEntry (ConfigFolder folder)
          restoreConfigFolder folder saved
          restored <- inspectConfigEntry (ConfigFolder folder)
          pure $ case code of
            ExitFailure _ -> Fail ("icacls could not give the folder SYSTEM for its owner: " <> T.pack said)
            ExitSuccess ->
              assertEqual "it was SYSTEM's" (Just (sidFromText systemAccount)) (dsOwner <$> securityOf before)
                `andThen` assertEqual "an install gives it Administrators for its owner" (Just systemConfigFolderSecurity) (securityOf given)
                `andThen` assertEqual "the undo gives SYSTEM back, exactly" (securityOf before) (securityOf restored),
      onWindows "a folder an install makes reads back as the system configuration's descriptor, and a nix.conf written in it is trusted where an administrator owns it, the runner's own account among them" $ \user ->
        inProgramData "made" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
          createSystemConfigFolder folder
          BS.writeFile file "trusted-users = root\n"
          folderEntry <- inspectConfigEntry (ConfigFolder folder)
          fileEntry <- inspectConfigEntry (ConfigFile file)
          checked <- refusalOf SystemConfigFile file
          (code, said) <- icacls [file, "/setowner", "*" <> T.unpack user]
          ownedEntry <- inspectConfigEntry (ConfigFile file)
          ownedChecked <- refusalOf SystemConfigFile file
          pure $ case code of
            ExitFailure _ -> Fail ("icacls could not give the file the account's own owner: " <> T.pack said)
            ExitSuccess ->
              assertEqual "the folder" (Just systemConfigFolderSecurity) (securityOf folderEntry)
                `andThen` assertEqual "the file has one name" (Just 1) (namesOf fileEntry)
                `andThen` assertEqual "and is trusted" (Right Nothing) checked
                `andThen` assertEqual "the file the account owns passes the file rule, the account being an administrator" (Just Nothing) (fileRuleOf ownedEntry)
                `andThen` assertEqual "and is trusted" (Right Nothing) ownedChecked
                `andThen` assertEqual "an install keeps it" (Just []) (installRefusals (ConfigFile file) ownedEntry),
      onWindows "a folder that passes the folder rule and lacks the system configuration's descriptor is given it, keeping what it holds" $ \_ ->
        inProgramData "protected" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
              contents = "trusted-users = root\n"
          createSystemConfigFolder folder
          BS.writeFile file contents
          (code, said) <- icacls [folder, "/remove:g", "*S-1-3-4"]
          lacking <- inspectConfigEntry (ConfigFolder folder)
          saved <- protectConfigFolder folder
          given <- inspectConfigEntry (ConfigFolder folder)
          kept <- BS.readFile file
          restoreConfigFolder folder saved
          restored <- inspectConfigEntry (ConfigFolder folder)
          pure $ case code of
            ExitFailure _ -> Fail ("icacls could not remove the entry: " <> T.pack said)
            ExitSuccess ->
              assertEqual "it lacked the descriptor" True (securityOf lacking /= Just systemConfigFolderSecurity)
                `andThen` assertEqual "and has it" (Just systemConfigFolderSecurity) (securityOf given)
                `andThen` assertEqual "the contents" contents kept
                `andThen` assertEqual "the owner and list it had are put back" (securityOf lacking) (securityOf restored),
      onWindows "a folder whose owner and list changed since the install gave it the system configuration's is left as it is by the undo" $ \_ ->
        inProgramData "restore-refused" $ \base -> do
          let folder = base </> "nix"
          createSystemConfigFolder folder
          saved <- protectConfigFolder folder
          (code, said) <- icacls [folder, "/grant", "*" <> T.unpack users <> ":(OI)(CI)(M)"]
          changed <- inspectConfigEntry (ConfigFolder folder)
          refused <- attempt (restoreConfigFolder folder saved)
          after <- inspectConfigEntry (ConfigFolder folder)
          pure $ case (code, refused) of
            (ExitFailure _, _) -> Fail ("icacls could not grant the right: " <> T.pack said)
            (ExitSuccess, Left err)
              | isUserError err && T.pack "no longer has the owner and access list the install gave it" `T.isInfixOf` T.pack (ioeGetErrorString err) -> assertEqual "it is as the other account left it" (securityOf changed) (securityOf after)
              | otherwise -> Fail ("the refusal does not say the folder changed: " <> T.pack (show err))
            (ExitSuccess, Right ()) -> Fail "the folder another account changed was given the old list",
      onWindows "a folder made by hand, in which ProgramData lets Users create, is refused naming Users and not the creator template, keeps its list, and a nix.conf in it is never given one" $ \_ ->
        inProgramData "hand-made" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
          createDirectoryIfMissing True folder
          BS.writeFile file "trusted-users = root\n"
          before <- inspectConfigEntry (ConfigFolder folder)
          refused <- attempt (protectConfigFolder folder)
          after <- inspectConfigEntry (ConfigFolder folder)
          pure $ case refused of
            Left err
              | isUserError err && T.pack "move the folder away" `T.isInfixOf` T.pack (ioeGetErrorString err) && T.pack (folder <> " lets " <> T.unpack users <> " change it") `T.isInfixOf` T.pack (ioeGetErrorString err) && not (creatorOwner `T.isInfixOf` T.pack (ioeGetErrorString err)) -> assertEqual "its list is as it was" (securityOf before) (securityOf after)
              | otherwise -> Fail ("the refusal does not name the folder and say to move it away: " <> T.pack (show err))
            Right _ -> Fail "the folder was given a list",
      onWindows "a nix.conf in a folder an account can add to is not looked at, so its own refusal is the folder's" $ \_ ->
        inProgramData "unlooked" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
          createDirectoryIfMissing True folder
          BS.writeFile file "trusted-users = *\n"
          fileSeen <- inspectConfigEntry (ConfigFile file)
          folderSeen <- inspectConfigEntry (ConfigFolder folder)
          pure $
            assertEqual "the file is not looked at" ConfigAbsent fileSeen
              `andThen` assertEqual "the folder is seen and refused" True (case folderSeen of ConfigPresent seen -> not (null (configNodeRefusals (ConfigFolder folder) seen)); _ -> False),
      onWindows "a folder with an entry for Users that is passed to what it holds alone is refused, since a file made in it is theirs to change" $ \_ ->
        inProgramData "inherit-only" $ \base -> do
          let folder = base </> "nix"
          createSystemConfigFolder folder
          (code, said) <- icacls [folder, "/grant", "*" <> T.unpack users <> ":(OI)(CI)(IO)(M)"]
          found <- inspectConfigEntry (ConfigFolder folder)
          refused <- attempt (protectConfigFolder folder)
          pure $ case (code, found) of
            (ExitFailure _, _) -> Fail ("icacls could not grant the right: " <> T.pack said)
            (ExitSuccess, ConfigPresent seen) ->
              assertEqual "an install refuses it" True (any (T.isInfixOf (T.pack (" lets " <> T.unpack users <> " change it")) . T.pack) (configNodeRefusals (ConfigFolder folder) seen))
                `andThen` assertEqual "and does not give it a list" True (either isUserError (const False) refused)
            (ExitSuccess, other) -> Fail ("expected the folder found, got: " <> T.pack (show other)),
      onWindows "a nix.conf that Users may change is refused and says to replace it, and keeps its list" $ \_ ->
        inProgramData "loosened" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
          createSystemConfigFolder folder
          BS.writeFile file "trusted-users = *\n"
          (code, said) <- icacls [file, "/grant", "*" <> T.unpack users <> ":(M)"]
          found <- inspectConfigEntry (ConfigFile file)
          pure $ case (code, found) of
            (ExitFailure _, _) -> Fail ("icacls could not grant the right: " <> T.pack said)
            (ExitSuccess, ConfigPresent seen) -> case configNodeRefusals (ConfigFile file) seen of
              [refusal]
                | T.pack (file <> " lets " <> T.unpack users <> " change it") `T.isInfixOf` T.pack refusal && T.pack "replace it" `T.isInfixOf` T.pack refusal -> Pass
                | otherwise -> Fail ("the refusal does not name the file and Users and say to replace it: " <> T.pack refusal)
              other -> Fail ("expected one refusal, got: " <> T.pack (show other))
            (ExitSuccess, other) -> Fail ("expected the file found, got: " <> T.pack (show other)),
      onWindows "a nix.conf with more than one name is refused" $ \_ ->
        inProgramData "names" $ \base -> do
          let folder = base </> "nix"
              file = folder </> "nix.conf"
          createSystemConfigFolder folder
          BS.writeFile file "trusted-users = root\n"
          hardLink (base </> "other-name") file
          found <- inspectConfigEntry (ConfigFile file)
          pure $ case found of
            ConfigPresent seen ->
              assertEqual "two names are seen" (Just 2) (namesOf found)
                `andThen` assertEqual "and refused" True (any (T.isInfixOf (T.pack (file <> " has 2 names")) . T.pack) (configNodeRefusals (ConfigFile file) seen))
            other -> Fail ("expected the file found, got: " <> T.pack (show other)),
      onWindows "a folder another account owns is refused, and so is one that holds an entry another account owns" $ \_ ->
        inProgramData "foreign" $ \base -> do
          let owned = base </> "owned"
              holder = base </> "holder"
              entry = holder </> "included.conf"
          createSystemConfigFolder owned
          createSystemConfigFolder holder
          BS.writeFile entry "sandbox = true\n"
          (ownedCode, ownedSaid) <- icacls [owned, "/setowner", "*" <> T.unpack localService]
          (entryCode, entrySaid) <- icacls [entry, "/setowner", "*" <> T.unpack localService]
          ownedBefore <- inspectConfigEntry (ConfigFolder owned)
          ownedRefused <- attempt (protectConfigFolder owned)
          ownedAfter <- inspectConfigEntry (ConfigFolder owned)
          holderRefused <- attempt (protectConfigFolder holder)
          pure $ case (ownedCode, entryCode) of
            (ExitFailure _, _) -> Fail ("icacls could not give the folder another owner: " <> T.pack ownedSaid)
            (_, ExitFailure _) -> Fail ("icacls could not give the file another owner: " <> T.pack entrySaid)
            _ ->
              ( case ownedRefused of
                  Left err
                    | isUserError err && T.pack (owned <> " belongs to " <> T.unpack localService) `T.isInfixOf` T.pack (ioeGetErrorString err) -> assertEqual "its owner is as it was" (securityOf ownedBefore) (securityOf ownedAfter)
                    | otherwise -> Fail ("the refusal does not name the folder and its owner: " <> T.pack (show err))
                  Right _ -> Fail "the folder another account owns was given a list"
              )
                `andThen` case holderRefused of
                  Left err
                    | isUserError err && T.pack (entry <> " belongs to " <> T.unpack localService) `T.isInfixOf` T.pack (ioeGetErrorString err) -> Pass
                    | otherwise -> Fail ("the refusal does not name the entry and its owner: " <> T.pack (show err))
                  Right _ -> Fail "the folder that holds an entry another account owns was given a list",
      onWindows "a junction where the folder or the file goes is seen as blocked, and is neither given a list nor opened through" $ \_ ->
        inProgramData "junctions" $ \base -> do
          let target = base </> "target"
              folderLink = base </> "folder-link"
              made = base </> "made"
              fileLink = made </> "nix.conf"
          createDirectoryIfMissing True target
          createSystemConfigFolder made
          (folderSeen, folderRefused) <- withJunction folderLink target $ do
            seen <- inspectConfigEntry (ConfigFolder folderLink)
            refused <- attempt (protectConfigFolder folderLink)
            pure (seen, refused)
          fileSeen <- withJunction fileLink target (inspectConfigEntry (ConfigFile fileLink))
          targetEntry <- inspectConfigEntry (ConfigFolder target)
          pure $
            assertEqual "a junction where the folder goes" ConfigBlocked folderSeen
              `andThen` assertEqual "is refused" True (either (const True) (const False) folderRefused)
              `andThen` assertEqual "a junction where the file goes" ConfigBlocked fileSeen
              `andThen` assertEqual "what they lead to is not given the install's list" True (securityOf targetEntry /= Just systemConfigFolderSecurity),
      onWindows "what is at a system configuration node is told as absent, a node of its kind, or another kind, and a folder is made once" $ \_ ->
        inProgramData "kinds" $ \base -> do
          let aFile = base </> "plain-file"
              made = base </> "made"
          BS.writeFile aFile ""
          absent <- inspectConfigEntry (ConfigFolder (base </> "missing"))
          absentBelow <- inspectConfigEntry (ConfigFile (base </> "missing" </> "nix.conf"))
          fileAsFolder <- inspectConfigEntry (ConfigFolder aFile)
          createSystemConfigFolder made
          Dir.createDirectory (made </> "nix.conf")
          folderAsFile <- inspectConfigEntry (ConfigFile (made </> "nix.conf"))
          again <- attempt (createSystemConfigFolder made)
          pure $
            assertEqual "nothing there" ConfigAbsent absent
              `andThen` assertEqual "nothing below a folder that is not there" ConfigAbsent absentBelow
              `andThen` assertEqual "a file where a folder goes" ConfigBlocked fileAsFolder
              `andThen` assertEqual "a folder where a file goes" ConfigBlocked folderAsFile
              `andThen` assertEqual "a folder made twice is refused as taken" True (either isAlreadyExistsError (const False) again)
    ]

-- ---------------------------------------------------------------------------
-- Tests: store operations
-- ---------------------------------------------------------------------------

-- | Evaluate an expression against a store directory, its relative paths
-- under a base directory, and answer what the session recorded for a
-- store to add, as the build command reads it from the session.
evalObjectsOf :: StoreDir -> FilePath -> Text -> IO (Either Text EvalObjects)
evalObjectsOf storeDir baseDir source = do
  st <- testEvalState storeDir baseDir
  evaluatedTo <- evalNixIOIn st baseDir source
  recorded <- EvalObjects . sourceCopies <$> readIORef (esSourcePathCache st) <*> readIORef (esStoreWriteCache st) <*> readIORef (esDrvClosure st)
  pure (recorded <$ evaluatedTo)

-- | The store paths a database registered, in the order their rows
-- landed.
registrationOrder :: StoreDir -> IO [Text]
registrationOrder dir =
  bracket (SQL.open (unStoreDir dir </> metaDirName </> dbFileName)) SQL.close $ \conn ->
    map SQL.fromOnly <$> SQL.query_ conn "SELECT path FROM ValidPaths ORDER BY id"

testStoreOpsIO :: IO [Bool]
testStoreOpsIO = withTestShell $ \shell -> do
  putStrLn "store/operations-record"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-store-ops"
      fresh = forceRemoveIfExists root >> createDirectoryIfMissing True root
      metaDir dir = unStoreDir dir </> metaDirName
      noObjects = EvalObjects Map.empty Map.empty Map.empty
      -- Whether a handle holds the store's collector lock: an exclusive
      -- hold of it is refused while one does, the handle's own included.
      leaseHeld dir = do
        probe <- FileLock.tryLockFile (gcLockFilePath dir) FileLock.Exclusive
        maybe (pure True) (\lock -> False <$ FileLock.unlockFile lock) probe
  storeDir <- canonicalStoreDir (StoreDir (root </> "store"))
  let config = defaultBuildConfig storeDir
      inStore = T.pack . storePathToFilePath storeDir
  results <-
    sequence
      [ runTestM "a resource opened on first use is opened once, answered the same after, and closed once when the action ends" $ do
          counts <- newIORef (0 :: Int, 0 :: Int)
          let open = atomicModifyIORef' counts (\(opened, closed) -> ((opened + 1, closed), opened + 1))
              close _ = modifyIORef' counts (\(opened, closed) -> (opened, closed + 1))
          unused <- withOpenedOnFirstUse open close (const (readIORef counts))
          afterUnused <- readIORef counts
          used <- withOpenedOnFirstUse open close (\use -> (,,) <$> use <*> use <*> readIORef counts)
          afterUsed <- readIORef counts
          pure $
            assertEqual "unused" ((0, 0), (0, 0)) (unused, afterUnused)
              `andThen` assertEqual "used" ((1, 1, (1, 0)), (1, 1)) (used, afterUsed),
        runTestM "a resource opened on first use is closed once when the action fails, and a use after that is refused" $ do
          closes <- newIORef (0 :: Int)
          escaped <- newIORef Nothing
          failed <-
            try
              ( withOpenedOnFirstUse (pure ()) (\() -> modifyIORef' closes (+ 1)) $ \use -> do
                  use
                  writeIORef escaped (Just use)
                  throwIO (userError "the action failed") :: IO ()
              )
          closed <- readIORef closes
          later <- readIORef escaped >>= traverse try
          pure $ case (failed, closed, later) of
            (Left (thrown :: IOException), 1, Just (Left refused))
              | ioeGetErrorString thrown == "the action failed", ioe_type refused == IllegalOperation -> Pass
            (thrown, count, refusal) -> Fail ("expected the failure, one close and a refusal, got: " <> T.pack (show (thrown, count, refusal))),
        runTestM "the local store opens at its first operation, holds its lease while open, and closes when the action ends" $ do
          fresh
          untouched <- withLocalStore testLogger config (const (Dir.doesDirectoryExist (metaDir storeDir)))
          -- An add of nothing asks nothing of the store.
          emptyAdd <- withLocalStore testLogger config $ \ops -> (,) <$> soAddEvalObjects ops noObjects <*> Dir.doesDirectoryExist (metaDir storeDir)
          during <- withLocalStore testLogger config $ \ops -> do
            asked <- sqValidPaths (soQueries ops) (Set.singleton (StorePath (T.replicate 32 "q") "queried"))
            (,) asked <$> leaseHeld storeDir
          after <- leaseHeld storeDir
          pure $
            assertEqual "unopened" False untouched
              `andThen` assertEqual "empty add" (Right (), False) emptyAdd
              `andThen` assertEqual "open" (Set.empty, True) during
              `andThen` assertEqual "closed" False after,
        -- A tree evaluation wrote references the source it names, and the
        -- derivation both: each is registered after what it references.
        runTestM "an add registers an evaluation's sources, then its trees, then its derivations, each with its references" $ do
          fresh
          createDirectoryIfMissing True (root </> "src")
          TIO.writeFile (root </> "src" </> "hello.txt") "hello"
          recorded <-
            evalObjectsOf
              storeDir
              root
              "(let src = ./src; note = builtins.toFile \"note\" \"see ${src}\"; in derivation { name = \"ops\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; inherit src note; }).drvPath"
          let named = mapMaybe (parseStorePath defaultStoreDir)
          case (Map.keys . eoSources <$> recorded, named . Map.keys . eoStoreWrites <$> recorded, named . Map.keys . eoDerivations <$> recorded, recorded) of
            (Right [src], Right [note], Right [drv], Right objects) -> do
              added <- withLocalStore testLogger config (`soAddEvalObjects` objects)
              (valid, references) <-
                bracket (openStore testLogger storeDir) closeStore $ \store ->
                  (,) <$> filterM (isValid store) [src, note, drv] <*> traverse (fmap Set.fromList . queryReferences (stDB store)) [src, note, drv]
              landed <- registrationOrder storeDir
              pure $
                assertEqual "added" (Right ()) added
                  `andThen` assertEqual "valid" [src, note, drv] valid
                  `andThen` assertEqual "references" [Set.empty, Set.singleton (inStore src), Set.fromList [inStore src, inStore note]] references
                  `andThen` assertEqual "order" (map inStore [src, note, drv]) landed
            (sources, trees, derivations, _) -> pure (Fail ("expected one source, one tree and one derivation, got: " <> T.pack (show (sources, trees, derivations)))),
        -- A derivation that reads sorts before the one that does not, so a
        -- write that went in the order of the keys would land the first.
        runTestM "an add with a derivation that does not read is refused as an unreadable .drv is, and writes nothing" $ do
          fresh
          let readable = StorePath (T.replicate 32 "a") "readable.drv"
              broken = StorePath (T.replicate 32 "b") "broken.drv"
              recipes = noObjects {eoDerivations = Map.fromList [(storePathToText defaultStoreDir readable, toATerm simpleTestDrv), (storePathToText defaultStoreDir broken, "not a derivation")]}
          added <- withLocalStore testLogger config (`soAddEvalObjects` recipes)
          written <- traverse (Dir.doesPathExist . storePathToFilePath storeDir) [readable, broken]
          pure $
            assertEqual "added" (Left (untracedRefusal ("error parsing derivation '" <> storePathToText defaultStoreDir broken <> "': ATerm parse error: expected 'D' but got 'n'"))) added
              `andThen` assertEqual "written" [False, False] written,
        -- Worker::ensurePath (build/entry-points.cc at 2.36.0): a valid
        -- path is done, and one no substituter has fails with the goal's
        -- message.
        runTestM "an ensure in the local store answers a valid path, and refuses one no cache holds in upstream's words" $ do
          fresh
          let missing = StorePath (T.replicate 32 "n") "no-cache-holds"
          ensured <-
            withLocalStore testLogger config $ \ops -> do
              added <- soAddSourceTree ops "ensured" Set.empty (NAR.NarRegular False "ensured\n")
              traverse (\path -> (,) <$> soEnsurePath ops path <*> soEnsurePath ops missing) added
          pure $
            assertEqual
              "ensured"
              (Right (Right (), Left (BuildStop ("path '" <> storePathToText defaultStoreDir missing <> "' is required, but there is no substituter that can build it") 1)))
              ensured,
        -- An ensure there takes a path whose tree is there as valid, as
        -- the store's queries take it, and would have to register any
        -- other.
        runTestM "an add, a build, a plan of one, a check or an ensure of a path the tree lacks in a store upstream's database manages is refused before the store is opened" $ do
          fresh
          let planted = StoreDir (root </> "nix" </> "store")
              upstreamDb = root </> "nix" </> "var" </> "nix" </> "db" </> "db.sqlite"
              held = StorePath (T.replicate 32 "h") "held"
          createDirectoryIfMissing True (takeDirectory upstreamDb)
          BS.writeFile upstreamDb ""
          createDirectoryIfMissing True (unStoreDir planted)
          plantedDir <- canonicalStoreDir planted
          BS.writeFile (storePathToFilePath plantedDir held) "held\n"
          refusal <- upstreamManagedRefusal ReplacesUpstreamPaths plantedDir
          ((nothingAdded, added, built, planned, checked), (heldEnsured, missingEnsured)) <-
            withLocalStore testLogger (defaultBuildConfig plantedDir) $ \ops ->
              (,)
                <$> ( (,,,,)
                        <$> soAddEvalObjects ops noObjects
                        <*> soAddEvalObjects ops (EvalObjects Map.empty (Map.singleton (storePathToText defaultStoreDir (StorePath (T.replicate 32 "t") "tree")) ([], WriteRecursive)) Map.empty)
                        <*> soBuild ops []
                        <*> soPlanMissing ops []
                        <*> soCheck ops (StorePath (T.replicate 32 "c") "checked.drv") ("out" :| [])
                    )
                <*> ((,) <$> soEnsurePath ops held <*> soEnsurePath ops (StorePath (T.replicate 32 "m") "missing"))
          opened <- Dir.doesDirectoryExist (metaDir plantedDir)
          pure $ case refusal of
            Just reason ->
              assertEqual "nothing to add" (Right ()) nothingAdded
                `andThen` assertEqual "add" (Left (untracedRefusal reason)) added
                `andThen` assertEqual "build" (Left (BuildStop reason 1)) built
                `andThen` assertEqual "plan" (Left (BuildStop reason 1)) planned
                `andThen` assertEqual "check" (Left (BuildStop reason 1)) checked
                `andThen` assertEqual "ensure of a path whose tree is there" (Right ()) heldEnsured
                `andThen` assertEqual "ensure of a path the tree lacks" (Left (BuildStop reason 1)) missingEnsured
                `andThen` assertEqual "opened" False opened
            Nothing -> Fail "the planted store was not refused",
        -- Upstream's worker logs the failure that left a request unrealised
        -- before it fails the call naming both.
        runTestM "a call that leaves a request unrealised logs the failure that left it, then fails naming both" $ do
          fresh
          let failingOut = StorePath (T.replicate 32 "j") "leaving-failing"
              failingDrv = StorePath (T.replicate 32 "k") "leaving-failing.drv"
              idleOut = StorePath (T.replicate 32 "l") "leaving-idle"
              idleDrv = StorePath (T.replicate 32 "m") "leaving-idle.drv"
              recipes =
                noObjects
                  { eoDerivations =
                      Map.fromList
                        [ (storePathToText defaultStoreDir sp, toATerm drv)
                        | (sp, drv) <- [(failingDrv, mkTestBuildDrv shell failingOut "exit 3"), (idleDrv, mkTestBuildDrv shell idleOut "true")]
                        ]
                  }
              spelled = storePathToText defaultStoreDir
          errors <- newIORef []
          let logger = textLogger (\level message -> when (level == LevelError) (modifyIORef' errors (message :))) (const (pure ()))
          stopped <- withLocalStore logger config $ \ops ->
            soAddEvalObjects ops recipes *> soBuild ops [(failingDrv, Set.singleton "out"), (idleDrv, Set.singleton "out")]
          logged <- reverse <$> readIORef errors
          pure $
            assertEqual "logged" ["error: " <> T.replace "\n" "\n       " (exitedMessage failingDrv 3 [failingOut])] logged
              `andThen` assertEqual "stopped" (Left (RealisationStopped (TE.encodeUtf8 ("build of '" <> spelled failingDrv <> "', '" <> spelled idleDrv <> "' failed")) 100)) stopped,
        runTestM "a build or a check through the store's operations stops as buildWithDeps stops, and builds and checks what it does" $ do
          fresh
          let failingOut = StorePath (T.replicate 32 "f") "ops-failing"
              failingDrv = StorePath (T.replicate 32 "g") "ops-failing.drv"
              buildingOut = StorePath (T.replicate 32 "h") "ops-building"
              buildingDrv = StorePath (T.replicate 32 "i") "ops-building.drv"
              failing = mkTestBuildDrv shell failingOut "exit 3"
              building = mkTestBuildDrv shell buildingOut "mkdir -p $out && echo built > $out/value"
              recipes = noObjects {eoDerivations = Map.fromList [(storePathToText defaultStoreDir sp, toATerm drv) | (sp, drv) <- [(failingDrv, failing), (buildingDrv, building)]]}
          (directBuild, directCheck) <-
            bracket (openStore testLogger storeDir) closeStore $ \store ->
              (,) <$> buildWithDeps config store failing failingDrv <*> buildWithDeps config {bcMode = Realise.BuildCheck} store failing failingDrv
          (added, stopped, unchecked, built, checked) <- withLocalStore testLogger config $ \ops ->
            (,,,,)
              <$> soAddEvalObjects ops recipes
              <*> soBuild ops [(failingDrv, Set.singleton "out")]
              <*> soCheck ops failingDrv ("out" :| [])
              <*> soBuild ops [(buildingDrv, Set.singleton "out")]
              <*> soCheck ops buildingDrv ("out" :| [])
          value <- try (T.strip <$> TIO.readFile (storePathToFilePath storeDir buildingOut </> "value"))
          pure $ case (directBuild, directCheck) of
            (BuildFailure buildMsg buildCode, BuildFailure checkMsg checkCode) ->
              assertEqual "added" (Right ()) added
                `andThen` assertEqual "stopped" (Left (RealisationStopped buildMsg buildCode)) stopped
                `andThen` assertEqual "unchecked" (Left (RealisationStopped checkMsg checkCode)) unchecked
                `andThen` assertEqual "built" (Right ()) built
                `andThen` assertEqual "checked" (Right ()) checked
                `andThen` assertEqual "value" (Right "built" :: Either IOException Text) value
            other -> Fail ("expected buildWithDeps to fail to build and to check, got: " <> T.pack (show other)),
        -- nix-build asks a check of the output it selected, and upstream's
        -- goal for an output needs that one valid and no other
        -- (DerivationGoal::checkPathValidity at 2.36.0).  The derivation
        -- of out alone makes out valid without dev.
        runTestM "a check through the store's operations needs the outputs it names valid, and no other" $ do
          fresh
          let outSP = StorePath (T.replicate 32 "n") "ops-pair"
              devSP = StorePath (T.replicate 32 "p") "ops-pair-dev"
              pairDrv = StorePath (T.replicate 32 "q") "ops-pair.drv"
              loneDrv = StorePath (T.replicate 32 "r") "ops-pair-out.drv"
              lone = mkTestBuildDrv shell outSP "echo built > $out"
              pair = lone {drvArgs = ["-c", "echo built > $out && echo dev > $dev"], drvOutputs = drvOutputs lone ++ [DerivationOutput "dev" devSP "" ""]}
              recipes = noObjects {eoDerivations = Map.fromList [(storePathToText defaultStoreDir sp, toATerm drv) | (sp, drv) <- [(pairDrv, pair), (loneDrv, lone)]]}
          (added, built, checkedOut, checkedDev) <- withLocalStore testLogger config $ \ops ->
            (,,,)
              <$> soAddEvalObjects ops recipes
              <*> soBuild ops [(loneDrv, Set.singleton "out")]
              <*> soCheck ops pairDrv ("out" :| [])
              <*> soCheck ops pairDrv ("dev" :| [])
          devValid <- bracket (openStore testLogger storeDir) closeStore (`isValid` devSP)
          pure $
            assertEqual "added" (Right ()) added
              `andThen` assertEqual "built" (Right ()) built
              `andThen` assertEqual "out checked" (Right ()) checkedOut
              `andThen` assertEqual "dev refused" (Left (RealisationStopped (TE.encodeUtf8 (cannotCheckMessage pairDrv)) 1)) checkedDev
              `andThen` assertEqual "dev valid" False devValid,
        -- The names asked are held to the derivation before anything is
        -- looked at, and upstream has a goal for each output asked, so
        -- the first of the names in their order is the one refused
        -- (DerivationGoal::checkPathValidity at 2.36.0).
        runTestM "a check through the store's operations of outputs the derivation does not have is refused as upstream refuses the first of them" $ do
          fresh
          let outSP = StorePath (T.replicate 32 "s") "ops-lacked"
              drvPath = StorePath (T.replicate 32 "v") "ops-lacked.drv"
              recipes = noObjects {eoDerivations = Map.singleton (storePathToText defaultStoreDir drvPath) (toATerm (mkTestBuildDrv shell outSP "echo built > $out"))}
          (added, built, checked) <- withLocalStore testLogger config $ \ops ->
            (,,)
              <$> soAddEvalObjects ops recipes
              <*> soBuild ops [(drvPath, Set.singleton "out")]
              <*> soCheck ops drvPath ("out" :| ["zz", "bogus"])
          pure $
            assertEqual "added" (Right ()) added
              `andThen` assertEqual "built" (Right ()) built
              `andThen` assertEqual
                "checked"
                (Left (RealisationStopped (TE.encodeUtf8 ("derivation '" <> storePathToText defaultStoreDir drvPath <> "' does not have wanted outputs 'bogus'")) 1))
                checked,
        -- The lines are the builder's own bytes, which the result holds as
        -- written.
        runTestM "a build that fails reports a line of its builder's log that is not UTF-8 as the byte the builder wrote" $ do
          fresh
          let quiet = (plainLogger (\_ _ -> pure ()) (const (pure ()))) {logBuildDisplay = OmitsBuildLog}
              out = StorePath (T.replicate 32 "j") "ops-bytes"
              drvPath = StorePath (T.replicate 32 "k") "ops-bytes.drv"
          result <-
            bracket (openStore testLogger storeDir) closeStore $ \store ->
              buildWithDeps config store {stLogger = quiet} (mkTestBuildDrv shell out "printf 'caf\\351\\n'; exit 3") drvPath
          pure $ case result of
            BuildFailure report 100 -> assertEqual "the line" True ("Last 1 log lines:\n> caf\xE9\n" `BS.isInfixOf` report)
            other -> Fail ("expected the build to fail with the status 100, got: " <> T.pack (show other))
      ]
  forceRemoveIfExists root
  pure results

-- | Pure hash decode/digest helpers shared by eval (fixed-output paths) and
-- the builder (builtin:fetchurl verification).
testHashHelpers :: IO [Bool]
testHashHelpers = do
  putStrLn "hash/decode-helpers"
  sequence
    [ -- The incremental digest is the streaming twin of the one-shot:
      -- chunked input must produce identical bytes for every algorithm.
      runTest "incremental digest matches one-shot across algorithms" $
        let chunks = ["nova", "-", "nix", " streams", BS.replicate 1000 55]
            agrees algo = case (Hash.hashInitWithAlgo algo, Hash.rawHashWithAlgo algo (BS.concat chunks)) of
              (Just ctx0, Just expected) ->
                Hash.hashFinalizeBytes (foldl' Hash.hashUpdateChunk ctx0 chunks) == expected
              _ -> False
         in if all agrees ["sha256", "sha512", "sha1", "md5"]
              then Pass
              else Fail "incremental and one-shot digests disagree",
      runTest "incremental digest rejects an unknown algorithm" $
        case Hash.hashInitWithAlgo "blake3" of
          Nothing -> Pass
          Just _ -> Fail "unknown algorithm accepted",
      runTest "hexToBytes empty" $ assertEqual "empty" (Just BS.empty) (Hash.hexToBytes ""),
      runTest "hexToBytes deadbeef" $
        assertEqual "deadbeef" (Just (BS.pack [0xde, 0xad, 0xbe, 0xef])) (Hash.hexToBytes "deadbeef"),
      runTest "hexToBytes uppercase" $
        assertEqual "DEADBEEF" (Just (BS.pack [0xde, 0xad, 0xbe, 0xef])) (Hash.hexToBytes "DEADBEEF"),
      runTest "hexToBytes odd length rejected" $ assertEqual "odd" Nothing (Hash.hexToBytes "abc"),
      runTest "hexToBytes non-hex rejected" $ assertEqual "nonhex" Nothing (Hash.hexToBytes "zz"),
      runTest "rawHashWithAlgo sha256 empty == known vector" $
        assertEqual
          "sha256-empty"
          (Hash.hexToBytes "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
          (Hash.rawHashWithAlgo "sha256" BS.empty),
      runTest "rawHashWithAlgo unknown algo rejected" $
        assertEqual "unknown" Nothing (Hash.rawHashWithAlgo "sha3-256" (BS.pack [1, 2, 3]))
    ]

-- ---------------------------------------------------------------------------
-- Tests: NAR and hash known-answer vectors
-- ---------------------------------------------------------------------------

-- | The in-memory tree 'narSpecVector' encodes.
narSpecTree :: NAR.NarEntry
narSpecTree =
  NAR.NarDirectory
    [ ("bin", NAR.NarDirectory [("tool", NAR.NarRegular True "#!x")]),
      ("data.txt", NAR.NarRegular False "hello\n"),
      ("link", NAR.NarSymlink "data.txt")
    ]

-- ---------------------------------------------------------------------------
-- builtins.fetchGit against a real repository
-- ---------------------------------------------------------------------------

testNarKnownAnswer :: IO [Bool]
testNarKnownAnswer = do
  putStrLn "nar/known-answer"
  sequence
    [ runTest "serialise matches the hand-written spec vector" $
        if NAR.serialise narSpecTree == narSpecVector
          then Pass
          else Fail "NAR encoder no longer matches the spec byte layout",
      runTest "deserialise reads the spec vector back" $
        case NAR.deserialise narSpecVector of
          Right entry
            | NAR.serialise entry == narSpecVector -> Pass
            | otherwise -> Fail "spec vector round-trips to different bytes"
          Left err -> Fail (narParseRefusal "spec vector rejected: " err),
      -- Upstream refuses an empty symlink target and one holding NUL with
      -- one error, which no place that reads an archive adds words to.
      runTest "a refused symlink target is reported in upstream's words, whatever the target and the place" $
        let refusal entry = either (narParseRefusal "the place: ") (const "accepted") (NAR.deserialise (NAR.serialise entry))
         in assertEqual
              "reported refusals"
              (replicate 2 "bad archive: NAR contains invalid symlink target")
              (refusal <$> [NAR.NarSymlink "", NAR.NarSymlink "a\NULb"]),
      runTestM "a malformed archive is reported in the parser's description after the place's words, whatever they say" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll (QC.listOf QC.arbitraryASCIIChar) $ \place ->
              QC.forAll (QC.listOf QC.arbitraryASCIIChar) $ \description ->
                narParseRefusal (T.pack place) (NAR.NarMalformed description) QC.=== T.pack place <> T.pack description
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      -- The empty-input SHA-256 in nix-base32: pins digest, alphabet, and
      -- bit order against the value real Nix computes.
      runTest "sha256 empty formats to the known nix-base32 vector" $
        assertEqual
          "nix32-empty"
          "sha256:0mdqa9w1p6cmli6976v4wi0sw9r4p5prkj7lzfd1877wk11c9c73"
          (CHash.formatNixHash (CHash.hashBytes BS.empty)),
      -- addToStore must record exactly the hash of the spec bytes for the
      -- same tree, or interop with every real cache silently breaks.
      runTestM "addToStore records the externally-computed NAR hash" $ do
        tmpBase <- getTemporaryDirectory
        let srcDir = tmpBase </> "nova-nix-test-nar-vector-src"
            tmpStore = tmpBase </> "nova-nix-test-nar-vector-store"
        forceRemoveIfExists srcDir
        forceRemoveIfExists tmpStore
        createDirectoryIfMissing True srcDir
        createDirectoryIfMissing True tmpStore
        BS.writeFile (srcDir </> "data.txt") "hello\n"
        store <- openStore testLogger (StoreDir tmpStore)
        let sp = StorePath (T.replicate 32 "e") "nar-vector"
        addToStore store srcDir sp Nothing []
        recorded <- queryPathInfo (stDB store) sp
        closeStore store
        forceRemoveIfExists tmpStore
        let expected = CHash.formatNixHash (CHash.hashBytes narSpecFileVector)
        pure $ case recorded of
          Just info -> assertEqual "recorded NarHash" expected (piNarHash info)
          Nothing -> Fail "path not registered"
    ]

-- | store delete: row-and-tree removal with referrer refusal.  The raw
-- basename channel exists for rows the current name rules reject; the
-- legacy-row case plants one over SQL exactly as a pre-name-rules store
-- carries it.
testStoreDelete :: IO [Bool]
testStoreDelete = do
  putStrLn "store/delete"
  withTempStore $ \store -> do
    let sd = stDir store
        basenameOf sp = spHash sp <> "-" <> spName sp
        logicalOf sp = defaultStoreDirText <> "/" <> basenameOf sp
        dep = StorePath (T.replicate 32 "a") "del-dep"
        user = StorePath (T.replicate 32 "b") "del-user"
        quickCheckPasses property = do
          result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} property
          pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
        -- Store directories in either host's spelling, the root among
        -- them, and no other with a trailing separator, as an opened
        -- store's has none.
        genEntryDir = QC.elements ["/nix/store", "/tmp/scratch-store", "/", "C:\\nix\\store", "D:\\s", "C:/s/store"]
        -- Short names, so a generated name is accepted about as often as
        -- one holds a separator, a colon, a NUL or a leading dot.
        genEntryText =
          T.pack <$> QC.resize 12 (QC.listOf (QC.frequency [(6, QC.elements "az09-+_?=~ .\233"), (1, QC.elements "./\\:\NUL")]))
    sequence
      [ -- A path is deleted with the paths that reference it only where
        -- they are named with it, so one another path references is
        -- refused alone, as upstream refuses it, with its sentence, under
        -- the store directory every store path is computed under, and the
        -- path that stands in the way.
        runTestM "a path another path references is refused as still alive, naming that path, and stays" $ do
          registerPaths
            (stDB store)
            [ PathRegistration dep "sha256:d" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration user "sha256:u" 1 Nothing [dep] NotUltimate Set.empty Nothing RegisteredNow
            ]
          outcome <- deleteNamed store (basenameOf dep)
          stillValid <- isValid store dep
          pure $
            assertEqual "the refusal" (Left (unnamedReferrerMessage (logicalOf dep) (logicalOf dep) (logicalOf user))) outcome
              `andThen` assertEqual "valid" True stillValid,
        runTestM "a reference chain deletes leaf-first" $ do
          userGone <- deleteNamed store (basenameOf user)
          depGone <- deleteNamed store (basenameOf dep)
          depValid <- isValid store dep
          userValid <- isValid store user
          pure $ case (userGone, depGone) of
            (Right _, Right _)
              | not depValid && not userValid -> Pass
              | otherwise -> Fail "rows survived deletion"
            other -> Fail ("chain deletion failed: " <> T.pack (show other)),
        -- One call deletes the names as upstream deletes the paths it is
        -- named, under one live set: as a set, in path order whatever order
        -- they are given in, each with the named paths that reference it,
        -- the referrers first, and a path that a path not named references
        -- ends the call with the refusal of a path left alive, the paths
        -- after it in path order untouched, the one named first among them.
        -- A store path with neither row nor tree is deleted, freeing
        -- nothing, as upstream deletes a path that is not there, and a name
        -- given twice once.
        -- Each deletion is reported before the next begins, with the bytes
        -- its tree held.  The lines said are upstream's for a delete of
        -- named paths: the roots, the delete, and each path deleted, under
        -- the store directory every store path is computed under.  The
        -- delete ends by giving what it counted, as upstream's ends with
        -- its summary of it, the refusal included, once the collector lock
        -- is released, as upstream's collector lets go of its lock before
        -- its summary is printed.
        runTestM "a batch delete deletes the names as a set in path order, each with the named paths that reference it, reports and says each deletion, stops at the refusal of a path left alive, and ends with what it counted" $ do
          let missing = T.replicate 32 "k" <> "-del-batch-missing"
              batchDep = StorePath (T.replicate 32 "l") "del-batch-dep"
              batchUser = StorePath (T.replicate 32 "m") "del-batch-user"
              refused = StorePath (T.replicate 32 "n") "del-batch-refused"
              unnamed = StorePath (T.replicate 32 "o") "del-batch-unnamed"
              batchAfter = StorePath (T.replicate 32 "p") "del-batch-after"
              batchPaths = [batchDep, batchUser, refused, unnamed, batchAfter]
              plant sp = do
                createDirectoryIfMissing True (storePathToFilePath sd sp)
                TIO.writeFile (storePathToFilePath sd sp </> "data.txt") "batch"
          mapM_ plant batchPaths
          registerPaths
            (stDB store)
            [ PathRegistration batchDep "sha256:bd" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration batchUser "sha256:bu" 1 Nothing [batchDep] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration refused "sha256:br" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration unnamed "sha256:bn" 1 Nothing [refused] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration batchAfter "sha256:ba" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow
            ]
          reports <- newIORef []
          ended <- newIORef []
          let ending results = do
                -- A shared hold of the collector's lock is refused while
                -- the delete holds it exclusively.
                probe <- FileLock.tryLockFile (gcLockFilePath sd) FileLock.Shared
                traverse_ FileLock.unlockFile probe
                modifyIORef' ended ((results, isJust probe) :)
              report name removed = do
                stillValid <- mapM (isValid store) [batchDep, batchUser]
                modifyIORef' reports ((storeEntryNameText name, removed, stillValid) :)
          (result, said) <-
            withLogged store (\logging -> deleteStorePaths logging (map storeEntryName [basenameOf batchAfter, basenameOf batchDep, basenameOf refused, missing, basenameOf batchUser, basenameOf batchDep]) report ending)
          reported <- reverse <$> readIORef reports
          endedWith <- readIORef ended
          standing <- traverse (isValid store) batchPaths
          afterKept <- Dir.doesPathExist (storePathToFilePath sd batchAfter </> "data.txt")
          pure $
            assertEqual "the refusal" (Left (unnamedReferrerMessage (logicalOf refused) (logicalOf refused) (logicalOf unnamed))) result
              `andThen` assertEqual
                "what was reported, and the rows standing as each was"
                [ (missing, DeleteOutcome False False 0, [True, True]),
                  (basenameOf batchUser, DeleteOutcome True True 5, [True, False]),
                  (basenameOf batchDep, DeleteOutcome True True 5, [False, False])
                ]
                reported
              `andThen` assertEqual
                "upstream's lines"
                ( [ "finding garbage collector roots...",
                    "deleting specified paths..."
                  ]
                    <> ["deleting '" <> defaultStoreDirText <> "/" <> name <> "'" | name <- [missing, basenameOf batchUser, basenameOf batchDep]]
                )
                said
              `andThen` assertEqual "what it counted" [(GcResults (map ((unStoreDir sd </>) . T.unpack) [missing, basenameOf batchUser, basenameOf batchDep]) 10, True)] endedWith
              `andThen` assertEqual "valid" [False, False, True, True, True] standing
              `andThen` assertEqual "the path named first, after the refusal in path order, untouched" True afterKept,
        -- A name given twice is one path to delete, as upstream's set of
        -- paths holds it once: it is deleted, reported and counted once.
        runTestM "a name given twice is deleted, reported and counted once" $ do
          let twice = StorePath (T.replicate 32 "j") "del-twice"
          registerPath (stDB store) (PathRegistration twice "sha256:t" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
          createDirectoryIfMissing True (storePathToFilePath sd twice)
          TIO.writeFile (storePathToFilePath sd twice </> "data.txt") "twice"
          reports <- newIORef []
          ended <- newIORef []
          outcome <-
            deleteStorePaths store (map storeEntryName [basenameOf twice, basenameOf twice]) (\name removed -> modifyIORef' reports ((storeEntryNameText name, removed) :)) (modifyIORef' ended . (:))
          reported <- readIORef reports
          endedWith <- readIORef ended
          pure $
            assertEqual "deleted" (Right ()) outcome
              `andThen` assertEqual "reported once" [(basenameOf twice, DeleteOutcome True True 5)] reported
              `andThen` assertEqual "counted once" [GcResults [storePathToFilePath sd twice] 5] endedWith,
        -- Upstream prints its summary from a guard around its collector's
        -- call, so a delete an exception ends still gives what it counted,
        -- the entry the exception came after counted with its bytes, before
        -- the exception goes on, and the entries after it are untouched.
        -- The exception is the report's, which this can make on every
        -- system.  The entry's lock file, which was there before the
        -- delete, goes with its row.
        runTestM "a delete an exception ends gives what it counted before the exception goes on, and leaves the lock file of no path it unregistered" $ do
          let thrown = StorePath (T.replicate 32 "q") "del-thrown-first"
              untouched = StorePath (T.replicate 32 "r") "del-thrown-after"
          for_ [thrown, untouched] $ \sp -> do
            registerPath (stDB store) (PathRegistration sp "sha256:q" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
            createDirectoryIfMissing True (storePathToFilePath sd sp)
            TIO.writeFile (storePathToFilePath sd sp </> "data.txt") "thrown"
          prepareLockDirectory sd
          TIO.writeFile (pathLockFilePath sd thrown) ""
          ended <- newIORef []
          outcome <-
            try
              (deleteStorePaths store (map storeEntryName [basenameOf thrown, basenameOf untouched]) (\_ _ -> throwIO (userError "the report fails")) (modifyIORef' ended . (:)))
          endedWith <- readIORef ended
          standing <- traverse (isValid store) [thrown, untouched]
          locksLeft <- traverse (Dir.doesPathExist . pathLockFilePath sd) [thrown, untouched]
          void (deleteNamed store (basenameOf untouched))
          pure $
            assertEqual "the exception" (Left "user error (the report fails)") (either (\(failure :: IOException) -> Left (show failure)) Right outcome)
              `andThen` assertEqual "what it counted" [GcResults [storePathToFilePath sd thrown] 6] endedWith
              `andThen` assertEqual "valid" [False, True] standing
              `andThen` assertEqual "the lock files left" [False, False] locksLeft,
        -- On Windows a file another process holds open without sharing its
        -- deletion refuses the removal's open of it at once, for sharing,
        -- and the tree it is in cannot be moved aside while the file is
        -- open, so the delete ends with the removal's failure, as
        -- upstream's ends with its deletion's.  The path's row is gone and
        -- its line said by then, so it counts, with none of its bytes, as
        -- upstream counts a path from its line on, before the failure goes
        -- on.
        runTestM "a delete ended by a file another process holds open without sharing counts that path with none of its bytes before the failure goes on" $
          if SI.os /= "mingw32"
            then Pass <$ putStrLn "  SKIP  an open that shares nothing is Windows's"
            else do
              let freed = StorePath (T.replicate 32 "s") "del-held-before"
                  held = StorePath (T.replicate 32 "v") "del-held-open"
                  heldFile = storePathToFilePath sd held </> "data.txt"
              for_ [freed, held] $ \sp -> do
                registerPath (stDB store) (PathRegistration sp "sha256:h" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
                createDirectoryIfMissing True (storePathToFilePath sd sp)
                TIO.writeFile (storePathToFilePath sd sp </> "data.txt") "held"
              ended <- newIORef []
              outcome <-
                try . withFileHeldOpen heldFile $
                  deleteStorePaths store (map storeEntryName [basenameOf freed, basenameOf held]) (\_ _ -> pure ()) (modifyIORef' ended . (:))
              endedWith <- readIORef ended
              standing <- traverse (isValid store) [freed, held]
              void (deleteNamed store (basenameOf held))
              pure $
                assertEqual "the file the removal failed on" (Left (Just heldFile)) (either (Left . ioeGetFileName) (const (Right ())) (outcome :: Either IOException (Either Text ())))
                  `andThen` assertEqual "what it counted" [GcResults (map (storePathToFilePath sd) [freed, held]) 4] endedWith
                  `andThen` assertEqual "valid" [False, False] standing,
        runTestM "a registered row without a tree deletes (repair case)" $ do
          let ghost = StorePath (T.replicate 32 "c") "del-ghost"
          registerPath (stDB store) (PathRegistration ghost "sha256:g" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
          outcome <- deleteNamed store (basenameOf ghost)
          pure $ case outcome of
            Right removed
              | doRowRemoved removed && not (doTreeRemoved removed) -> Pass
              | otherwise -> Fail ("wrong outcome: " <> T.pack (show removed))
            Left err -> Fail err,
        runTestM "an unregistered tree deletes (repair case)" $ do
          let strayBase = T.replicate 32 "d" <> "-del-stray"
              treePath = unStoreDir sd </> T.unpack strayBase
          createDirectoryIfMissing True treePath
          TIO.writeFile (treePath </> "junk.txt") "stray"
          outcome <- deleteNamed store strayBase
          gone <- not <$> Dir.doesPathExist treePath
          pure $ case outcome of
            Right removed
              | not (doRowRemoved removed), doTreeRemoved removed, gone -> Pass
              | otherwise -> Fail ("wrong outcome: " <> T.pack (show removed))
            Left err -> Fail err,
        runTestM "a read-only registered tree deletes fully" $ do
          let solid = StorePath (T.replicate 32 "e") "del-solid"
              treePath = storePathToFilePath sd solid
          registerPath (stDB store) (PathRegistration solid "sha256:s" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
          createDirectoryIfMissing True treePath
          TIO.writeFile (treePath </> "data.txt") "content"
          canonicalizeMetadata treePath
          outcome <- deleteNamed store (basenameOf solid)
          gone <- not <$> Dir.doesPathExist treePath
          stillValid <- isValid store solid
          pure $ case outcome of
            Right removed
              | doRowRemoved removed, doTreeRemoved removed, gone, not stillValid -> Pass
              | otherwise -> Fail ("wrong outcome: " <> T.pack (show removed))
            Left err -> Fail err,
        runTestM "a self-referencing path deletes" $ do
          let selfp = StorePath (T.replicate 32 "f") "del-self"
          registerPath (stDB store) (PathRegistration selfp "sha256:f" 1 Nothing [selfp] NotUltimate Set.empty Nothing RegisteredNow)
          outcome <- deleteNamed store (basenameOf selfp)
          pure (assertEqual "self delete" (Right (DeleteOutcome True False 0)) outcome),
        -- A path not named that references a path through a named one is
        -- named with the named path it references.
        runTestM "a path a path not named references through a named path is refused naming both, and nothing is deleted" $ do
          let base = StorePath (T.replicate 32 "3") "del-through-base"
              middle = StorePath (T.replicate 32 "4") "del-through-middle"
              outside = StorePath (T.replicate 32 "5") "del-through-outside"
          registerPaths
            (stDB store)
            [ PathRegistration base "sha256:tb" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration middle "sha256:tm" 1 Nothing [base] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration outside "sha256:to" 1 Nothing [middle] NotUltimate Set.empty Nothing RegisteredNow
            ]
          outcome <-
            deleteStorePaths store (map storeEntryName [basenameOf middle, basenameOf base]) (\_ _ -> pure ()) (const (pure ()))
          standing <- traverse (isValid store) [base, middle, outside]
          pure $
            assertEqual "the refusal" (Left (unnamedReferrerMessage (logicalOf base) (logicalOf middle) (logicalOf outside))) outcome
              `andThen` assertEqual "valid" [True, True, True] standing,
        -- Paths a path would be deleted with that reference one another in
        -- a cycle have no order to be deleted in, which only a path
        -- registered again with a reference to a path that references it,
        -- or an old store's rows, can make: upstream refuses them in its
        -- words, naming the reference that closes the cycle, before it
        -- deletes any of them, after the paths before them in path order
        -- are deleted.
        runTestM "a reference cycle among the paths named is refused in upstream's words, after the paths before it and before any path of it" $ do
          let before = StorePath (T.replicate 32 "6") "del-cycle-before"
              one = StorePath (T.replicate 32 "7") "del-cycle-one"
              two = StorePath (T.replicate 32 "8") "del-cycle-two"
          registerPaths
            (stDB store)
            [ PathRegistration before "sha256:cb" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration one "sha256:c1" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration two "sha256:c2" 1 Nothing [one] NotUltimate Set.empty Nothing RegisteredNow
            ]
          registerPath (stDB store) (PathRegistration one "sha256:c1" 1 Nothing [two] NotUltimate Set.empty Nothing RegisteredNow)
          ended <- newIORef []
          outcome <-
            deleteStorePaths store (map storeEntryName [basenameOf two, basenameOf one, basenameOf before]) (\_ _ -> pure ()) (modifyIORef' ended . (:))
          endedWith <- readIORef ended
          standing <- traverse (isValid store) [before, one, two]
          pure $
            assertEqual "the refusal" (Left (referenceCycleMessage (logicalOf one) (logicalOf two))) outcome
              `andThen` assertEqual "what it counted" [GcResults [storePathToFilePath sd before] 0] endedWith
              `andThen` assertEqual "valid" [False, True, True] standing,
        -- Upstream refuses an argument that names no store path before it
        -- collects anything, so a name that is no store path's with nothing
        -- in the store refuses the delete before it starts, wherever it
        -- falls in path order: nothing is deleted, no line is said and
        -- nothing is counted, as upstream prints no summary then.
        runTestM "a name that is no store path's with nothing in the store refuses the delete before it starts, before or after the other names in path order" $ do
          let early = StorePath (T.replicate 32 "0") "del-junk-early"
              late = StorePath (T.replicate 32 "z") "del-junk-late"
          for_ [early, late] $ \sp ->
            registerPath (stDB store) (PathRegistration sp "sha256:j" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
          attempts <-
            traverse
              ( \sp -> do
                  ended <- newIORef []
                  (outcome, said) <-
                    withLogged store (\logging -> deleteStorePaths logging (map storeEntryName [basenameOf sp, "result"]) (\_ _ -> pure ()) (modifyIORef' ended . (:)))
                  (,,) outcome said <$> readIORef ended
              )
              [early, late]
          standing <- traverse (isValid store) [early, late]
          let refused = (Left "result: not in this store (no registration row, no tree on disk)", [], [])
          pure $
            assertEqual "refused before it starts" [refused, refused] attempts
              `andThen` assertEqual "valid" [True, True] standing,
        -- Upstream refuses the first argument that names no store path, so
        -- a delete refuses the first argument in the order given that
        -- names no store entry, whether its text refuses it or the store,
        -- which holds nothing of a name that is no store path's, before
        -- the delete starts.
        runTestM "the first argument in the order given that names no store entry is refused, its text or the store refusing it, before the delete starts" $ do
          let looked = storeEntryName "result"
              unnamed = storeEntryName "a/b"
          attempts <-
            traverse
              ( \arguments -> do
                  ended <- newIORef []
                  (outcome, said) <- withLogged store (\logging -> deleteStorePaths logging arguments (\_ _ -> pure ()) (modifyIORef' ended . (:)))
                  (,,) outcome said <$> readIORef ended
              )
              [[looked, unnamed], [unnamed, looked]]
          pure $
            assertEqual
              "refused"
              [ (Left "result: not in this store (no registration row, no tree on disk)", [], []),
                (Left (fromLeft "" unnamed), [], [])
              ]
              attempts
              `andThen` assertEqual "refused by its text alone, without looking at the store" (Just (fromLeft "" unnamed)) (argumentRefusal [unnamed, looked]),
        -- Upstream deletes a path that is not there as it deletes any
        -- other, with its line, and counts it, freeing nothing.
        runTestM "a store path with neither row nor tree is deleted, freeing nothing" $ do
          let nothing = T.replicate 32 "9" <> "-del-nothing"
          (outcome, said) <- withLogged store (`deleteNamed` nothing)
          pure $
            assertEqual "deleted" (Right (DeleteOutcome False False 0)) outcome
              `andThen` assertEqual "its line" True (("deleting '" <> defaultStoreDirText <> "/" <> nothing <> "'") `elem` said),
        -- A name that is no store path's is deleted only as the debris it
        -- names, which upstream does not take at all, so with nothing of it
        -- in the store, as for a link's name such as @result@, it is
        -- refused.
        runTestM "a name that is no store path's, with neither row nor tree, is refused" $ do
          outcome <- deleteNamed store "result"
          pure (assertEqual "refused" (Left "result: not in this store (no registration row, no tree on disk)") outcome),
        runTestM "a legacy row the validator rejects deletes by raw text" $ do
          let legacyBase = T.replicate 32 "g" <> "-old~marker"
              treePath = unStoreDir sd </> T.unpack legacyBase
              legacyPathText = T.pack treePath
          conn <- SQL.open (unStoreDir sd </> metaDirName </> dbFileName)
          SQL.execute
            conn
            "INSERT INTO ValidPaths (path, hash, registrationTime, deriver, narSize) VALUES (?, ?, 0, NULL, 0)"
            (legacyPathText, "sha256:legacy" :: T.Text)
          SQL.close conn
          createDirectoryIfMissing True treePath
          TIO.writeFile (treePath </> "seed.txt") "epoch"
          let resolved = resolveDeleteTarget sd legacyPathText
          outcome <- either (pure . Left) (deleteStorePathRaw store) resolved
          remaining <- queryAllValidPaths (stDB store)
          gone <- not <$> Dir.doesPathExist treePath
          pure $ case outcome of
            Right removed
              | doRowRemoved removed, doTreeRemoved removed, gone, legacyPathText `notElem` remaining -> Pass
              | otherwise -> Fail ("wrong outcome: " <> T.pack (show removed))
            Left err -> Fail err,
        runTest "resolveDeleteTarget accepts bare, store-dir, platform, and canonical spellings" $
          let nameBase = T.replicate 32 "h" <> "-name"
              spellings =
                [ nameBase,
                  T.pack (unStoreDir sd </> T.unpack nameBase),
                  T.pack (unStoreDir platformStoreDir) <> "\\" <> nameBase,
                  defaultStoreDirText <> "/" <> nameBase
                ]
           in assertEqual "all resolve" (replicate 4 (Right nameBase)) (map (fmap storeEntryNameText . resolveDeleteTarget sd) spellings),
        runTest "resolveDeleteTarget refuses traversal shapes" $
          let refused =
                [ ".nova-nix",
                  "..",
                  ".",
                  "",
                  T.pack (unStoreDir sd) <> "/",
                  "/somewhere/else/" <> T.replicate 32 "h" <> "-name",
                  T.replicate 32 "h" <> "-na:me",
                  T.replicate 32 "h" <> "-na\NULme"
                ]
           in case [t | t <- refused, either (const False) (const True) (resolveDeleteTarget sd t)] of
                [] -> Pass
                accepted -> Fail ("accepted: " <> T.pack (show accepted)),
        -- A name that is not one entry of the store directory is refused
        -- before a delete takes its path lock or looks for a tree.  Joined
        -- to the directory, an absolute path or one climbing out names a
        -- file outside the store, the empty name names the store directory
        -- itself, "." everything in it, ".." the directory above it, and
        -- the metadata directory's name the store's database and roots.  A
        -- delete that got that far would leave its lock file beside what
        -- it named: in the store, beside it, or beside the file outside.
        -- The store sits two levels into a directory of its own, so none
        -- of these forms reaches outside that directory if it is not
        -- refused.
        runTestM "a delete of a name that is not one store entry is refused and creates nothing" $ do
          sandbox <- (</> "nova-nix-test-delete-escape") <$> getTemporaryDirectory
          let root = sandbox </> "root"
              outsideDir = root </> "outside"
              planted = outsideDir </> "planted"
              forms =
                [ T.pack planted,
                  T.pack (".." </> takeFileName outsideDir </> takeFileName planted),
                  "a/b",
                  "a\\b",
                  ".",
                  "..",
                  "",
                  T.pack metaDirName,
                  "C:x",
                  T.replicate 32 "q" <> "-del\NULname"
                ]
              deleteOne escapeStore form =
                deleteStorePaths escapeStore [storeEntryName form] (\_ _ -> pure ()) (const (pure ()))
              -- A delete's refusal, or what it did instead, so every form
              -- runs and the listings below see all that reached the disk.
              refusalOf delete = do
                result <- try delete
                pure $ case result of
                  Left (e :: IOException) -> Left ("raised " <> T.pack (show e))
                  Right (Left refusal) -> Right refusal
                  Right (Right _) -> Left "deleted"
              -- A directory's entries, or Nothing once a delete removed it.
              listing dir = do
                found <- try (Dir.listDirectory dir)
                pure (either (\(_ :: IOException) -> Nothing) (Just . sort) found)
          forceRemoveIfExists sandbox
          createDirectoryIfMissing True (root </> "store")
          createDirectoryIfMissing True outsideDir
          TIO.writeFile planted "outside the store"
          flip finally (forceRemoveIfExists sandbox) $
            bracket (openStore testLogger (StoreDir (root </> "store"))) closeStore $ \escapeStore -> do
              let storeRoot = unStoreDir (stDir escapeStore)
              rootBefore <- listing root
              storeBefore <- listing storeRoot
              single <- mapM (refusalOf . deleteNamed escapeStore) forms
              batch <- mapM (refusalOf . deleteOne escapeStore) forms
              rootAfter <- listing root
              storeAfter <- listing storeRoot
              outsideAfter <- listing outsideDir
              pure $
                if all isRight single
                  && batch == single
                  && rootAfter == rootBefore
                  && storeAfter == storeBefore
                  && outsideAfter == Just [takeFileName planted]
                  then Pass
                  else Fail ("delete reached the filesystem: " <> T.pack (show (zip forms single, batch, rootAfter, storeBefore, storeAfter, outsideAfter))),
        runTestM "a name storeEntryName accepts joins a store directory as one entry in it" $
          quickCheckPasses . QC.checkCoverage $
            QC.forAll ((,) <$> genEntryDir <*> genEntryText) $ \(dir, text) ->
              let accepted = storeEntryName text
               in QC.cover 20 (isRight accepted) "accepted" . QC.cover 20 (isLeft accepted) "refused" $ case accepted of
                    Left _ -> QC.property True
                    Right name ->
                      let joined = dir </> T.unpack (storeEntryNameText name)
                       in (takeFileName joined, takeDirectory joined) QC.=== (T.unpack text, dir),
        runTestM "resolveDeleteTarget gives a bare name storeEntryName's answer" $
          quickCheckPasses $
            QC.forAll (genEntryText `QC.suchThat` (not . T.any (`elem` ['/', '\\']))) $ \text ->
              resolveDeleteTarget sd text QC.=== storeEntryName text,
        -- A lock file goes with its path's row and is no delete's to
        -- remove by name, but names like flake.lock are legal store-path
        -- names, so only the registration rows can tell a lock file from
        -- a store object: where lock files are beside the paths, the lock
        -- file of a registered path refuses, while where they are kept in
        -- the state directory an entry of the store directory so named is
        -- a path; a registered object of the same shape deletes, a tree
        -- with no row named like the lock file of a path with no row
        -- deletes as the path it is, and lock-shaped junk whose stripped
        -- prefix is not a store basename deletes as junk.
        runTestM "delete refuses the lock file of a registered path by name where lock files are beside the paths, and deletes an entry so named elsewhere" $ do
          let guarded = StorePath (T.replicate 32 "j") "del-guard"
              lockBase = basenameOf guarded <> ".lock"
              lockPath = storePathToFilePath sd guarded <> ".lock"
          registerPath (stDB store) (PathRegistration guarded "sha256:j" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
          TIO.writeFile lockPath ""
          outcome <- deleteNamed store lockBase
          survived <- Dir.doesPathExist lockPath
          void (deleteNamed store (basenameOf guarded))
          pure $ case (lockPlacement, outcome) of
            (BesidePath, Left err)
              | ("names the lock file of " <> basenameOf guarded <> ", which is registered") `T.isInfixOf` err ->
                  if survived then Pass else Fail "lock file removed despite refusal"
              | otherwise -> Fail ("wrong refusal: " <> err)
            (BesidePath, Right _) -> Fail "the lock file of a registered path was deleted"
            (InStateDirectory, Right removed)
              | doTreeRemoved removed, not survived -> Pass
              | otherwise -> Fail ("wrong outcome: " <> T.pack (show removed))
            (InStateDirectory, Left err) -> Fail ("an entry of the store directory refused as a lock file: " <> err),
        -- An interrupted build of an output named like a lock file leaves
        -- a tree no row bears, beside no registered path, which upstream's
        -- delete removes as the path it is.
        runTestM "delete removes a tree with no row named like the lock file of a path with no row, as the path it is" $ do
          let cargoBase = T.replicate 32 "x" <> "-del-Cargo.lock"
              treePath = unStoreDir sd </> T.unpack cargoBase
          createDirectoryIfMissing True treePath
          TIO.writeFile (treePath </> "Cargo.lock") "pinned crates"
          outcome <- deleteNamed store cargoBase
          gone <- not <$> Dir.doesPathExist treePath
          pure $ case outcome of
            Right removed
              | not (doRowRemoved removed), doTreeRemoved removed, gone -> Pass
              | otherwise -> Fail ("wrong outcome: " <> T.pack (show removed))
            Left err -> Fail ("refused as a lock file: " <> err),
        -- A path's lock file goes with its row, as upstream's store has
        -- none for a valid path and a collection would count one left
        -- beside a path no row bears, and so does the lock file the delete
        -- made by taking the path's lock, which upstream's delete takes
        -- none of.
        runTestM "delete removes the lock file of the registered path it deletes, whether it was there or the delete made it" $ do
          let locked = StorePath (T.replicate 32 "p") "del-with-lock"
              unlocked = StorePath (T.replicate 32 "r") "del-without-lock"
          for_ [locked, unlocked] $ \sp -> do
            registerPath (stDB store) (PathRegistration sp "sha256:p" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
            createDirectoryIfMissing True (storePathToFilePath sd sp)
            TIO.writeFile (storePathToFilePath sd sp </> "data.txt") "held"
          prepareLockDirectory sd
          TIO.writeFile (pathLockFilePath sd locked) ""
          outcomes <- traverse (deleteNamed store . basenameOf) [locked, unlocked]
          locksLeft <- traverse (Dir.doesPathExist . pathLockFilePath sd) [locked, unlocked]
          pure $
            assertEqual "deleted, row and tree" [Right (True, True), Right (True, True)] (map (fmap (\removed -> (doRowRemoved removed, doTreeRemoved removed))) outcomes)
              `andThen` assertEqual "the lock files left" [False, False] locksLeft,
        -- A failed or interrupted build leaves the lock file of the output
        -- it did not make, as upstream's does, and upstream's delete of the
        -- tree with no row it left keeps that lock file, which its next
        -- collection counts as a path; a delete of a tree with no row and
        -- no lock file leaves none.
        runTestM "delete of a tree with no row keeps the lock file a failed build left beside it, and leaves none it made" $ do
          let failed = StorePath (T.replicate 32 "s") "del-failed-build"
              bare = StorePath (T.replicate 32 "w") "del-bare-tree"
          for_ [failed, bare] $ \sp -> do
            createDirectoryIfMissing True (storePathToFilePath sd sp)
            TIO.writeFile (storePathToFilePath sd sp </> "partial.txt") "half built"
          prepareLockDirectory sd
          TIO.writeFile (pathLockFilePath sd failed) ""
          outcomes <- traverse (deleteNamed store . basenameOf) [failed, bare]
          locksLeft <- traverse (Dir.doesPathExist . pathLockFilePath sd) [failed, bare]
          forceRemoveIfExists (pathLockFilePath sd failed)
          pure $
            assertEqual "deleted, tree alone" [Right (False, True), Right (False, True)] (map (fmap (\removed -> (doRowRemoved removed, doTreeRemoved removed))) outcomes)
              `andThen` assertEqual "the lock files left" [True, False] locksLeft,
        runTestM "delete removes a registered store object named like a lock file" $ do
          let object = StorePath (T.replicate 32 "k") "flake.lock"
              objectPath = storePathToFilePath sd object
          registerPath (stDB store) (PathRegistration object "sha256:m" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
          TIO.writeFile objectPath "pinned inputs"
          outcome <- deleteNamed store (basenameOf object)
          gone <- not <$> Dir.doesPathExist objectPath
          pure $ case outcome of
            Right removed
              | doRowRemoved removed, doTreeRemoved removed, gone -> Pass
              | otherwise -> Fail ("wrong outcome: " <> T.pack (show removed))
            Left err -> Fail ("registered .lock-named object refused: " <> err),
        runTestM "delete removes lock-shaped junk with no store-shaped prefix" $ do
          let junkName = "not-a-store-path.lock"
              junkPath = unStoreDir sd </> T.unpack junkName
          TIO.writeFile junkPath "debris"
          outcome <- deleteNamed store junkName
          gone <- not <$> Dir.doesPathExist junkPath
          pure $ case outcome of
            Right removed
              | doTreeRemoved removed, gone -> Pass
              | otherwise -> Fail ("wrong outcome: " <> T.pack (show removed))
            Left err -> Fail ("lock-shaped junk refused: " <> err),
        -- Deletion and substitution contend on one per-path lock: a
        -- delete must wait while another handle holds the path's lock -
        -- otherwise it can tear a tree out between a substituter's
        -- on-disk recheck and its registration commit - and proceed
        -- once the holder releases.
        runTestM "delete waits for a held path lock and proceeds on release" $ do
          let guarded = StorePath (T.replicate 32 "i") "del-locked"
              treePath = storePathToFilePath sd guarded
          registerPath (stDB store) (PathRegistration guarded "sha256:l" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
          createDirectoryIfMissing True treePath
          TIO.writeFile (treePath </> "data.txt") "guarded"
          holder <- acquirePathLock testLogger sd guarded
          done <- newEmptyMVar
          _ <- forkIO (deleteNamed store (basenameOf guarded) >>= putMVar done)
          early <- timeout deleteLockProbeMicros (takeMVar done)
          releasePathLock holder
          outcome <- timeout raceWatchdogMicros (takeMVar done)
          gone <- not <$> Dir.doesPathExist treePath
          pure $ case (early, outcome) of
            (Just finished, _) ->
              Fail ("delete ignored the held lock: " <> T.pack (show finished))
            (Nothing, Just (Right removed))
              | doRowRemoved removed, doTreeRemoved removed, gone -> Pass
              | otherwise -> Fail ("wrong outcome after release: " <> T.pack (show removed))
            (Nothing, other) ->
              Fail ("delete never completed after release: " <> T.pack (show other)),
        -- The eval-side materializer joins the same protocol: its
        -- check-then-act must wait while another handle holds the
        -- path's lock - unlocked, the loser's removePathForcibly could
        -- delete the tree the winner had just registered - and proceed
        -- once the holder releases.
        runTestM "materializeEvalSources waits for a held path lock" $ do
          srcDir <- (</> "nova-nix-test-mat-lock-src") <$> getTemporaryDirectory
          forceRemoveIfExists srcDir
          createDirectoryIfMissing True srcDir
          TIO.writeFile (srcDir </> "f.txt") "locked source"
          -- The address the source's content derives, as evaluation
          -- would name it: a restore refuses any other.
          entry <- NAR.serialiseFromPath srcDir
          case makeFixedOutputPath "mat-locked" "sha256" NarIngestion (sha256Digest (NAR.serialise entry)) of
            Left err -> pure (Fail ("test store path rejected: " <> T.pack (show err)))
            Right guarded -> do
              holder <- acquirePathLock testLogger sd guarded
              done <- newEmptyMVar
              _ <- forkIO (materializeEvalSources store (Map.singleton guarded (T.pack srcDir)) >>= putMVar done)
              early <- timeout deleteLockProbeMicros (takeMVar done)
              releasePathLock holder
              outcome <- timeout raceWatchdogMicros (takeMVar done)
              registered <- isValid store guarded
              forceRemoveIfExists srcDir
              pure $ case (early, outcome) of
                (Just _, _) -> Fail "materialize ignored the held lock"
                (Nothing, Just ())
                  | registered -> Pass
                  | otherwise -> Fail "proceeded after release but never registered"
                (Nothing, Nothing) -> Fail "materialize never completed after release"
      ]

-- | The collector's pure core: the reachability walk over the references
-- map, and the sweep plan over the valid set, the live set, and the store
-- directory's entries.  No store is opened.
testGcPure :: IO [Bool]
testGcPure = do
  putStrLn "store/gc-pure"
  let sd = StoreDir "/s"
      at name = T.pack (unStoreDir sd </> name)
      atFile name = unStoreDir sd </> name
      refs = referencesMap [(at "a", at "b"), (at "b", at "c"), (at "d", at "c"), (at "e", at "e")]
      hashOf c = T.unpack (T.replicate 32 c)
      liveName = hashOf "a" <> "-gc-live"
      deadOnDisk = hashOf "b" <> "-gc-dead"
      deadNoTree = hashOf "c" <> "-gc-ghost"
      stale = hashOf "d" <> "-gc-stale"
      cargo = hashOf "f" <> "-Cargo.lock"
      -- A store directory's entries with an entry named like the lock file
      -- of each path: the live one's, the dead registered one's, the
      -- one a failed build left beside a stale tree, and a tree with no
      -- row named like one, whose path no row bears.
      lockNamedEntries = [liveName, liveName <> ".lock", deadOnDisk, deadOnDisk <> ".lock", metaDirName, stale, stale <> ".lock", cargo, "junk-file"]
      nix32Alphabet = "0123456789abcdfghijklmnpqrsvwxyz" :: String
  sequence
    [ runTest "reachableFrom closes over references transitively" $
        assertEqual "closure" (Set.fromList [at "a", at "b", at "c"]) (reachableFrom refs [at "a"]),
      runTest "reachableFrom leaves paths the roots do not reach out" $
        assertEqual "d alone" (Set.fromList [at "c", at "d"]) (reachableFrom refs [at "d"]),
      runTest "reachableFrom terminates on a cycle and a self-reference" $
        assertEqual
          "cycle, self"
          (Set.fromList [at "x", at "y"], Set.singleton (at "e"))
          (reachableFrom (referencesMap [(at "x", at "y"), (at "y", at "x")]) [at "x"], reachableFrom refs [at "e"]),
      runTest "reachableFrom keeps a root the map does not know as a dead end" $
        assertEqual "unknown root" (Set.singleton (at "z")) (reachableFrom refs [at "z"]),
      runTest "reachableFrom of no roots is empty" $
        assertEqual "no roots" Set.empty (reachableFrom refs []),
      -- Dead rows go whether or not a tree exists; every directory entry
      -- that is not live goes too (a dead tree, a stale build, the lock
      -- file a failed build left beside it, a tree with no row named like
      -- a lock file, junk), while the live path, its lock file, the dead
      -- registered path's lock file, which goes with its row, and the
      -- metadata directory stay.
      runTest "sweepPlan unregisters dead rows and removes every entry that is not live but the lock file of a registered path, where lock files are beside the paths" $
        let valid = Set.fromList [at liveName, at deadOnDisk, at deadNoTree]
            live = Set.fromList [at liveName]
         in assertEqual
              "plan"
              SweepPlan
                { spDeadRows = sort [at deadOnDisk, at deadNoTree],
                  spTrees = sort (map atFile [deadOnDisk, stale, stale <> ".lock", cargo, "junk-file"])
                }
              (sweepPlan BesidePath sd valid live lockNamedEntries),
      -- Where lock files are kept in the state directory no entry of the
      -- store directory is one, so the entry named like the dead
      -- registered path's lock file goes too, as a path.
      runTest "sweepPlan removes an entry named like the lock file of a registered path as a path, where lock files are kept in the state directory" $
        let valid = Set.fromList [at liveName, at deadOnDisk, at deadNoTree]
            live = Set.fromList [at liveName]
         in assertEqual
              "plan"
              SweepPlan
                { spDeadRows = sort [at deadOnDisk, at deadNoTree],
                  spTrees = sort (map atFile [deadOnDisk, deadOnDisk <> ".lock", stale, stale <> ".lock", cargo, "junk-file"])
                }
              (sweepPlan InStateDirectory sd valid live lockNamedEntries),
      runTest "sweepPlan removes a dead registered object named like a live path's lock file" $
        let lockNamed = liveName <> ".lock"
            valid = Set.fromList [at liveName, at lockNamed]
            live = Set.fromList [at liveName]
         in assertEqual
              "plan"
              SweepPlan {spDeadRows = [at lockNamed], spTrees = [atFile lockNamed]}
              (sweepPlan BesidePath sd valid live [liveName, lockNamed]),
      -- A name that is no text reaches the plan as it is.
      runTest "sweepPlan names an entry whose name is no text as it is" $
        let unspellable = "junk-\xDC80-name"
         in assertEqual "plan" SweepPlan {spDeadRows = [], spTrees = [atFile unspellable]} (sweepPlan BesidePath sd Set.empty Set.empty [unspellable]),
      -- Nothing registers the rebuild a check keeps under keep-failed, so
      -- a collection removes it even beside a live path, as upstream's
      -- removes it unless the path is a temporary root at the time.
      runTest "sweepPlan removes the rebuild a check kept beside a live path" $
        let live = Set.fromList [at liveName]
         in assertEqual
              "plan"
              SweepPlan {spDeadRows = [], spTrees = [atFile (liveName <> ".check")]}
              (sweepPlan BesidePath sd live live [liveName, liveName <> ".check"]),
      runTest "parseStorePathPrefix names the path for itself, a trailing separator and anything beneath, and nothing outside" $
        let sp = StorePath (T.replicate 32 "a") "gc-live"
            dirText = T.pack (unStoreDir sd)
            named = map (parseStorePathPrefix sd) [at liveName, at liveName <> "/", at liveName <> "/bin/tool", at liveName <> "\\bin"]
            unnamed = map (parseStorePathPrefix sd) [dirText, dirText <> "/", "/elsewhere/" <> T.pack liveName, dirText <> "/not-a-store-path"]
         in assertEqual "prefixes" (replicate 4 (Just sp), replicate 4 Nothing) (named, unnamed),
      runTest "gcSummaryLine is upstream's summary line, with the bytes freed in its units" $
        assertEqual "summary" "2 store paths deleted, 1024.0 KiB freed" (gcSummaryLine (GcResults [atFile "a", atFile "b"] 1048576))
          `andThen` assertEqual "nothing freed" "0 store paths deleted, 0.0 KiB freed" (gcSummaryLine (GcResults [] 0)),
      runTest "wouldDeleteLine is upstream's number of paths with the total of the sizes recorded, and says how many have none" $
        let dead = DeadPath (StorePath (T.replicate 32 "a") "gc-dead")
         in assertEqual "all recorded" "2 store paths would be deleted, with a total NAR size of 1.5 KiB" (wouldDeleteLine [dead (Just 1024), dead (Just 512)])
              `andThen` assertEqual "one not recorded" "2 store paths would be deleted, with a total NAR size of 1.0 KiB (no size recorded for 1)" (wouldDeleteLine [dead (Just 1024), dead Nothing])
              `andThen` assertEqual "nothing dead" "0 store paths would be deleted, with a total NAR size of 0.0 KiB" (wouldDeleteLine []),
      runTest "indirectRootRecordName is a nix-base32 digest keyed by the link path" $
        let name = indirectRootRecordName "/home/u/result"
         in if length name == 52 && all (`elem` nix32Alphabet) name && name /= indirectRootRecordName "/home/u/result-2"
              then Pass
              else Fail ("unexpected record name: " <> T.pack name),
      runTest "upstreamDatabasePath is upstream's database for a nix/store directory, and nothing for another" $
        assertEqual
          "databases"
          (map (fmap splitDirectories) [Just "/nix/var/nix/db/db.sqlite", Just "/home/u/nix/var/nix/db/db.sqlite", Nothing, Nothing])
          (map (fmap splitDirectories . upstreamDatabasePath) ["/nix/store", "/home/u/nix/store/", "/nix/nova-store", "/home/u/store"])
    ]

-- | The bytes of a path's spelling, as an out-link's record is named by
-- and holds them ('indirectRootRecordName'), or the failure of a path
-- that has none.
spellingOf :: FilePath -> IO (Either Text BS.ByteString)
spellingOf path = maybe (Left ("'" <> T.pack path <> "' has no spelling as bytes")) Right . hostPathBytes <$> OP.encodeFS path

-- | Run a store operation with the store's messages recorded rather than
-- written, and return them in order with its result.
withLogged :: Store -> (Store -> IO a) -> IO (a, [Text])
withLogged store act = fmap (map snd) <$> withLeveled store act

-- | 'withLogged', each message with its level.
withLeveled :: Store -> (Store -> IO a) -> IO (a, [(Level, Text)])
withLeveled store act = do
  recorded <- newIORef []
  let recording = textLogger (\level message -> modifyIORef' recorded ((level, message) :)) (const (pure ()))
  result <- act store {stLogger = recording}
  (,) result . reverse <$> readIORef recorded

-- | The descriptors this process holds open, where the system lists them
-- under @/dev/fd@, or 'Nothing' where it does not (Windows).
openDescriptors :: IO (Maybe [FilePath])
openDescriptors = do
  listed <- Dir.doesDirectoryExist "/dev/fd"
  if listed then Just . sort <$> Dir.listDirectory "/dev/fd" else pure Nothing

-- | Sizes as upstream writes them ('renderSize').
testStoreSize :: IO [Bool]
testStoreSize = do
  putStrLn "store/size"
  sequence
    [ runTest "renderSize writes the sizes of upstream's own tests as they expect" $
        assertEqual
          "sizes"
          ["0.0 KiB", "0.1 KiB", "0.9 KiB", "1.0 KiB", "1.0 KiB", "-1.0 KiB", "1024.0 KiB", "1.1 MiB", "2.0 GiB", "2.1 TiB"]
          (map renderSize [0, 100, 972, 973, 1024, -1024, 1024 * 1024, 1100 * 1024, 2 * 1024 ^ (3 :: Int), 2100 * 1024 ^ (3 :: Int)]),
      -- The unit is the first in which the size is 1024 whole units or
      -- fewer, so a size up to just under 1025 of a unit stays in it.
      runTest "renderSize takes the next unit once the size is more than 1024 whole units" $
        assertEqual
          "sizes"
          ["1.0 KiB", "1024.0 KiB", "1025.0 KiB", "1.0 MiB", "1024.0 MiB", "1.0 GiB", "1024.0 GiB", "1.0 TiB", "1024.0 PiB", "4.0 EiB"]
          (map renderSize [1025, 1048577, 1049599, 1049600, 1024 ^ (3 :: Int), 1025 * 1024 ^ (2 :: Int), 1024 ^ (4 :: Int), 1025 * 1024 ^ (3 :: Int), 1024 ^ (6 :: Int), 4 * 1024 ^ (6 :: Int)]),
      -- 256 and 768 bytes are 0.25 and 0.75 KiB exactly, ties that go to
      -- the even digit; 51 and 52 bytes fall either side of 0.05 KiB.
      runTest "renderSize rounds a tie to the even digit, and keeps the sign of a negative size that rounds to nothing" $
        assertEqual
          "sizes"
          ["0.0 KiB", "0.1 KiB", "0.2 KiB", "0.8 KiB", "1.2 KiB", "1.8 KiB", "-0.0 KiB", "-0.0 KiB"]
          (map renderSize [51, 52, 256, 768, 1280, 1792, -40, -1]),
      -- One byte under 1.75 EiB is 1.75 EiB once it is a double, a tie
      -- that goes up to the even digit; the double nearest 1.05 EiB is
      -- just above it, so it goes up, where rounding the shortest decimal
      -- that names the double, 1.05, would send it down.
      runTest "renderSize rounds the exact value of the bytes as a double, as upstream does" $
        assertEqual
          "sizes"
          ["1.8 EiB", "1.1 EiB", "8.0 EiB"]
          (map renderSize [7 * 2 ^ (58 :: Int) - 1, 4728779608739021 * 256, 2 ^ (63 :: Int) - 1]),
      runTestM "renderSize writes a size to within a twentieth of its unit, in the first unit that holds it in 1024 whole units or fewer" $
        property $
          QC.forAll genSize $ \bytes ->
            let rendered = renderSize bytes
             in QC.counterexample (show bytes <> " is " <> T.unpack rendered) $ case readSize rendered of
                  Nothing -> False
                  Just (shown, unit) ->
                    abs (shown * toRational unit - toRational bytes) <= toRational unit / 20
                      && bytes `div` unit <= 1024
                      && (unit == 1024 || bytes `div` (unit `div` 1024) > 1024),
      runTestM "renderSize of a negative size is its magnitude's with a minus sign" $
        property $
          QC.forAll (QC.suchThat genSize (> 0)) $ \bytes ->
            renderSize (negate bytes) QC.=== "-" <> renderSize bytes
    ]
  where
    -- Sizes a double holds exactly: small ones, ones beside a unit's
    -- boundaries, and any.
    genSize =
      QC.oneof
        [ QC.choose (0, 4096),
          (\power offset -> max 0 (1024 ^ power * 1025 + offset)) <$> QC.choose (1 :: Int, 4) <*> QC.choose (-2048, 2048),
          QC.choose (0, 2 ^ (53 :: Int) - 1)
        ]
    -- The number and the unit a rendered size names.
    readSize rendered = case T.words rendered of
      [number, name]
        | [whole, tenth] <- T.splitOn "." number,
          Just unit <- lookup name sizeUnitNames ->
            (\w t -> (fromInteger w + fromInteger t / 10, unit)) <$> readMaybe (T.unpack whole) <*> readMaybe (T.unpack tenth)
      _ -> Nothing
    sizeUnitNames = zip ["KiB", "MiB", "GiB", "TiB", "PiB", "EiB", "ZiB", "YiB"] (iterate (* 1024) (1024 :: Integer))
    property :: (QC.Testable prop) => prop -> IO TestResult
    property prop = do
      result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
      pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | Garbage collection end to end against a temp store: a rooted closure
-- survives and the orphan goes, the rooted path and what it reaches
-- cannot be deleted, one directory keys one store however it is
-- spelled while a foreign spelling is refused, a removed root lets the
-- closure go, a dead cycle sweeps, a dead path's lock file goes with it,
-- a second open handle holds the collector off, a failed lease renewal
-- leaves a closable handle, an open whose database fails keeps nothing
-- open, and an out-link root behaves as nix-build's result link does.
testStoreGC :: IO [Bool]
testStoreGC = do
  putStrLn "store/gc"
  canLink <- symlinksAvailable
  tmpBase <- getTemporaryDirectory
  let linkDir = tmpBase </> "nova-nix-test-gc-links"
      outLink = linkDir </> "result"
  Dir.removePathForcibly linkDir
  createDirectoryIfMissing True linkDir
  withTempStore $ \store -> do
    let sd = stDir store
        basenameOf sp = spHash sp <> "-" <> spName sp
        pathText sp = T.pack (storePathToFilePath sd sp)
        pathFile = storePathToFilePath sd
        lockOf = pathLockFilePath sd
        -- The lock file of a path, among the store directory's entries,
        -- where lock files are kept beside the paths: there a failed
        -- build's is a path to a collection, as it is to upstream's, and
        -- where they are kept in the state directory it is none.
        listedLock sp = [lockOf sp | takeDirectory (lockOf sp) == unStoreDir sd]
        plant sp bytes = do
          let tree = storePathToFilePath sd sp
          createDirectoryIfMissing True tree
          BS.writeFile (tree </> "data") bytes
        dep = StorePath (T.replicate 32 "a") "gc-dep"
        top = StorePath (T.replicate 32 "b") "gc-top"
        orphan = StorePath (T.replicate 32 "c") "gc-orphan"
        rootFile = gcRootsDir sd </> T.unpack (basenameOf top)
        registerTrio = do
          mapM_ (uncurry plant) [(dep, "dep"), (top, "top!"), (orphan, "orphan bytes")]
          registerPaths
            (stDB store)
            [ PathRegistration dep "sha256:d" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration top "sha256:t" 1 Nothing [dep] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration orphan "sha256:o" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow
            ]
        -- A refused collection is a failure of the test, not a result.
        collect = collectGarbage store Set.empty >>= either (throwIO . userError . T.unpack) pure
    permanent <-
      sequence
        [ -- A regular file named like the path, under gcroots: upstream's
          -- own permanent-root form, the one that needs no symlink.
          runTestM "a permanent root keeps its closure and the orphan is swept" $ do
            registerTrio
            createDirectoryIfMissing True (gcRootsDir sd)
            BS.writeFile rootFile ""
            results <- collect
            validity <- mapM (isValid store) [dep, top, orphan]
            orphanGone <- not <$> Dir.doesPathExist (storePathToFilePath sd orphan)
            topKept <- Dir.doesPathExist (storePathToFilePath sd top </> "data")
            pure $
              if results == GcResults [pathFile orphan] 12 && validity == [True, True, False] && orphanGone && topKept
                then Pass
                else Fail ("wrong sweep: " <> T.pack (show (results, validity, orphanGone, topKept))),
          -- Upstream's sentence names the path under the store directory
          -- every store path is computed under, wherever the store keeps
          -- its files, and the hint names this tool's command.
          runTestM "delete refuses the rooted path with upstream's sentence and this tool's hint" $ do
            outcome <- deleteNamed store (basenameOf top)
            stillValid <- isValid store top
            pure $
              assertEqual "the refusal" (Left (stillAliveMessage (defaultStoreDirText <> "/" <> basenameOf top))) outcome
                `andThen` assertEqual "valid" True stillValid,
          runTestM "delete refuses a path the root reaches through references" $ do
            outcome <- deleteNamed store (basenameOf dep)
            pure $ case outcome of
              Left err | "since it is still alive" `T.isInfixOf` err -> Pass
              other -> Fail ("expected the liveness refusal, got: " <> T.pack (show other)),
          runTestM "findRoots reports the permanent root under its own path" $ do
            roots <- findRoots store
            pure (assertEqual "roots" [GcRoot rootFile (pathText top)] roots),
          -- One directory keys one set of rows however it is spelled: the
          -- handle canonicalises the spelling at open, so a second handle
          -- opened through '.', '..' and a trailing separator (and, when
          -- the temp store shares the working directory's drive, through
          -- a relative path) is the same store with the same root.
          runTestM "openStore testLogger keys the store by one spelling of its directory" $ do
            cwd <- Dir.getCurrentDirectory
            let dotted = unStoreDir sd </> "." </> "zig" </> ".." <> [pathSeparator]
                relative =
                  [ joinPath (replicate (length (splitDirectories cwd) - 1) "..") </> dropDrive (unStoreDir sd)
                  | takeDrive cwd == takeDrive (unStoreDir sd)
                  ]
                spellings = dotted : relative
                inspect spelling = do
                  other <- openStore testLogger (StoreDir spelling)
                  roots <- findRoots other
                  closeStore other
                  pure (stDir other, roots)
            outcomes <- mapM inspect spellings
            pure (assertEqual "spellings" (map (const (sd, [GcRoot rootFile (pathText top)])) spellings) outcomes),
          -- A row keyed under another spelling of the directory would
          -- compare as dead; the collector and the checked delete refuse
          -- instead of sweeping, and nothing changes.
          runTestM "a collection and a checked delete refuse a database keyed under another spelling" $ do
            let foreignRow = "/elsewhere/" <> T.replicate 32 "z" <> "-gc-foreign"
            conn <- SQL.open (unStoreDir sd </> metaDirName </> dbFileName)
            SQL.execute
              conn
              "INSERT INTO ValidPaths (path, hash, registrationTime, deriver, narSize) VALUES (?, ?, 0, NULL, 0)"
              (foreignRow, "sha256:z" :: T.Text)
            collected <- collectGarbage store Set.empty
            deleted <- deleteNamed store (basenameOf dep)
            SQL.execute conn "DELETE FROM ValidPaths WHERE path = ?" (SQL.Only foreignRow)
            SQL.close conn
            validity <- mapM (isValid store) [dep, top, orphan]
            topKept <- Dir.doesPathExist (storePathToFilePath sd top </> "data")
            pure $ case (collected, deleted) of
              (Left gcErr, Left delErr)
                | "another spelling" `T.isInfixOf` gcErr,
                  "another spelling" `T.isInfixOf` delErr,
                  validity == [True, True, False],
                  topKept ->
                    Pass
              other -> Fail ("expected both refusals, got: " <> T.pack (show (other, validity, topKept))),
          -- Upstream reports an entry it cannot read and carries on; a
          -- directory with no permissions is the reproducible case, and
          -- one that lists anyway (root, or Windows, where permissions
          -- do not forbid a listing) proves nothing and is skipped.
          runTestM "an unreadable entry under gcroots is reported and skipped" $ do
            let locked = gcRootsDir sd </> "locked"
                unlock = do
                  Dir.setPermissions locked (Dir.setOwnerReadable True (Dir.setOwnerSearchable True (Dir.setOwnerWritable True Dir.emptyPermissions)))
                  Dir.removePathForcibly locked
            createDirectoryIfMissing True locked
            Dir.setPermissions locked Dir.emptyPermissions
            readable <- try (Dir.listDirectory locked) :: IO (Either SomeException [FilePath])
            -- Restored on every exit: a walk that throws here would
            -- otherwise leave the directory unreadable for every later
            -- root walk in the group.
            (roots, logged) <- withLogged store findRoots `finally` unlock
            case readable of
              Right _ -> Pass <$ putStrLn "  SKIP  an empty-permission directory is readable here"
              Left _ ->
                pure
                  ( assertEqual
                      "roots and lines"
                      ([GcRoot rootFile (pathText top)], ["cannot read potential root \"" <> T.pack locked <> "\""])
                      (roots, logged)
                  ),
          -- A power cut can leave a record without the bytes it is named
          -- for.
          runTestM "a record that does not hold the bytes it is named for is reported and stays, and is made whole when its link is recorded again" $ do
            bytes <- fromRight "" <$> spellingOf (linkDir </> "torn")
            let record = autoRootsDir sd </> indirectRootRecordName bytes
            createDirectoryIfMissing True (autoRootsDir sd)
            BS.writeFile record ""
            (_, logged) <- withLogged store (`collectGarbage` Set.empty)
            stayed <- Dir.doesFileExist record
            addIndirectRoot store bytes
            whole <- BS.readFile record
            _ <- collect
            left <- Dir.doesFileExist record
            pure $
              assertEqual "the lines that name the record" ["cannot read potential root \"" <> T.pack record <> "\""] (filter (T.pack record `T.isInfixOf`) logged)
                `andThen` assertEqual "the record stayed" True stayed
                `andThen` assertEqual "recorded again" bytes whole
                `andThen` assertEqual "whole, it is stale as its link is not there" False left,
          -- On Windows a drive that is not there may be another sign-in's.
          runTestM "a record goes where nothing is at its link and where a file is in the link's way, and stays where the link's drive is not there" $ do
            BS.writeFile (linkDir </> "in-the-way") ""
            drives <- if SI.os == "mingw32" then filterM (fmap not . doesDirectoryExist) [[letter, ':', '\\'] | letter <- ['Z', 'Y' .. 'E']] else pure []
            let recordOf folder = do
                  bytes <- fromRight "" <$> spellingOf (folder </> "result")
                  addIndirectRoot store bytes
                  pure (autoRootsDir sd </> indirectRootRecordName bytes)
            stale <- mapM (recordOf . (linkDir </>)) ["absent", "in-the-way"]
            elsewhere <- mapM recordOf (take 1 drives)
            made <- filterM Dir.doesFileExist (stale <> elsewhere)
            (_, logged) <- withLogged store (`collectGarbage` Set.empty)
            left <- filterM Dir.doesFileExist (stale <> elsewhere)
            mapM_ Dir.removeFile elsewhere
            pure $
              assertEqual "recorded" (stale <> elsewhere) made
                `andThen` assertEqual "left" elsewhere left
                `andThen` assertEqual "reported" ["cannot read potential root \"" <> T.pack record <> "\"" | record <- elsewhere] (filter ("cannot read" `T.isPrefixOf`) logged),
          runTestM "a file named after a path keeps the path until the file is removed" $ do
            let kept = linkDir </> "kept" </> T.unpack (basenameOf orphan)
            plant orphan "orphan bytes"
            registerPath (stDB store) (PathRegistration orphan "sha256:o" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
            made <- addFileRoot store (takeDirectory kept) orphan
            recordedAs <- spellingOf kept
            roots <- findRoots store
            first <- collect
            Dir.removeFile kept
            second <- collect
            recordGone <- either (const (pure False)) (fmap not . Dir.doesFileExist . (autoRootsDir sd </>) . indirectRootRecordName) recordedAs
            inside <- addFileRoot store (unStoreDir sd) orphan
            pure $
              assertEqual "made" (Right ()) made
                `andThen` assertEqual "roots" (sort [GcRoot rootFile (pathText top), GcRoot kept (pathText orphan)]) roots
                `andThen` assertEqual "deleted while the file is there" [] (gcrDeleted first)
                `andThen` assertEqual "deleted once it is not" [pathFile orphan] (gcrDeleted second)
                `andThen` assertEqual "the record went with it" True recordGone
                `andThen` assertEqual "refused in the store" True (either ("in the Nix store is forbidden" `T.isInfixOf`) (const False) inside),
          runTestM "a file in a folder the collector may not enter keeps the path it is named after, until it is gone" $ do
            let closed = linkDir </> "kept-closed"
                kept = closed </> T.unpack (basenameOf orphan)
            plant orphan "orphan bytes"
            registerPath (stDB store) (PathRegistration orphan "sha256:o" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
            made <- addFileRoot store closed orphan
            whileClosed <- whileUnsearchable closed ((,) <$> withLogged store findRoots <*> collect)
            Dir.removePathForcibly closed
            onceGone <- collect
            pure $
              assertEqual "made" (Right ()) made
                `andThen` maybe Pass (assertEqual "while it is closed: the roots, the lines and what is deleted" ((sort [GcRoot rootFile (pathText top), GcRoot kept (pathText orphan)], []), []) . fmap gcrDeleted) whileClosed
                `andThen` assertEqual "deleted once the file is gone" [pathFile orphan] (gcrDeleted onceGone),
          -- Upstream has no such root, so a link under gcroots that an
          -- operator made does not become one.
          runTestM "a link under gcroots to a file named after a path is no root" $
            if not canLink
              then Pass <$ putStrLn "  SKIP  a link needs symlink privilege"
              else do
                let target = linkDir </> T.unpack (basenameOf dep)
                    operators = gcRootsDir sd </> "operators"
                BS.writeFile target ""
                Dir.createFileLink target operators
                roots <- findRoots store
                traverse_ Dir.removePathForcibly [operators, target]
                pure (assertEqual "roots" [GcRoot rootFile (pathText top)] roots),
          runTestM "removing the root lets the closure go in one sweep" $ do
            Dir.removeFile rootFile
            results <- collect
            remaining <- queryAllValidPaths (stDB store)
            depGone <- not <$> Dir.doesPathExist (storePathToFilePath sd dep)
            pure $
              if gcrDeleted results == [pathFile top, pathFile dep] && null remaining && depGone
                then Pass
                else Fail ("closure survived: " <> T.pack (show (results, remaining, depGone))),
          -- A dead cycle, which only a path registered again can close, has
          -- no order of one-row deletes; the batch delete gets through it.
          runTestM "a dead reference cycle is swept" $ do
            let out = StorePath (T.replicate 32 "d") "gc-cycle-out"
                dev = StorePath (T.replicate 32 "e") "gc-cycle-dev"
            mapM_ (uncurry plant) [(out, "o"), (dev, "d")]
            registerPaths
              (stDB store)
              [ PathRegistration out "sha256:x" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow,
                PathRegistration dev "sha256:y" 1 Nothing [out] NotUltimate Set.empty Nothing RegisteredNow
              ]
            registerPath (stDB store) (PathRegistration out "sha256:x" 1 Nothing [dev] NotUltimate Set.empty Nothing RegisteredNow)
            results <- collect
            remaining <- queryAllValidPaths (stDB store)
            pure (assertEqual "swept, each after the one that references it" ([pathFile dev, pathFile out], []) (gcrDeleted results, remaining)),
          -- The cycle's rows are unregistered together, since no order
          -- unregisters one of them alone, so a sweep that stops inside it
          -- leaves the other's tree with no row, for the next collection.
          runTestM "a collection that stops inside a dead cycle leaves the rest of the cycle with no row, its tree for the next collection" $ do
            let out = StorePath (T.replicate 32 "d") "gc-limit-cycle-out"
                dev = StorePath (T.replicate 32 "f") "gc-limit-cycle-dev"
            mapM_ (uncurry plant) [(out, "o"), (dev, "d")]
            registerPaths
              (stDB store)
              [ PathRegistration out "sha256:x" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow,
                PathRegistration dev "sha256:y" 1 Nothing [out] NotUltimate Set.empty Nothing RegisteredNow
              ]
            registerPath (stDB store) (PathRegistration out "sha256:x" 1 Nothing [dev] NotUltimate Set.empty Nothing RegisteredNow)
            limited <- collectingUpTo store (pure Set.empty) (Just 0)
            standing <- (,) <$> queryAllValidPaths (stDB store) <*> traverse (Dir.doesPathExist . pathFile) [dev, out]
            rest <- collect
            pure $
              assertEqual "stopped after the first of the cycle" (Right [pathFile dev]) (gcrDeleted <$> limited)
                `andThen` assertEqual "no row stands, and only the other's tree" ([], [False, True]) standing
                `andThen` assertEqual "the next collection removes that tree" [pathFile out] (gcrDeleted rest),
          -- A sweep meets a failure where it removes a tree, and goes no
          -- further: what it had removed stays removed, the path it was in
          -- has lost its row and keeps its tree, which the next collection
          -- removes, and the paths after it are as they were.  A removal
          -- makes any directory of the store's user's its own to empty, so
          -- a file its owner may not remove stands in for a node the
          -- service may not, which no test can make otherwise; macOS lets
          -- an owner set one.
          runTestM "a sweep that cannot remove a dead tree stops there, leaving the rows and trees of the dead paths after it" $
            if SI.os /= "darwin"
              then pure Pass
              else do
                let before = StorePath (T.replicate 32 "g") "gc-io-before"
                    blocked = StorePath (T.replicate 32 "h") "gc-io-blocked"
                    after = StorePath (T.replicate 32 "i") "gc-io-after"
                    stuck = pathFile blocked </> "stuck" </> "file"
                    standing sp = (,) <$> isValid store sp <*> Dir.doesPathExist (pathFile sp)
                mapM_ (uncurry plant) [(before, "b"), (blocked, "x"), (after, "a")]
                createDirectoryIfMissing True (takeDirectory stuck)
                BS.writeFile stuck "f"
                registerPaths (stDB store) [PathRegistration sp "sha256:x" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow | sp <- [before, blocked, after]]
                -- The file may be removed again however the checks end, and
                -- what they left is collected, so no later test sees it.
                ( do
                    Proc.callProcess "chflags" ["uchg", stuck]
                    outcome <- try (collectGarbage store Set.empty) :: IO (Either IOException (Either Text GcResults))
                    afterwards <- traverse standing [before, blocked, after]
                    pure $
                      assertEqual "the sweep failed on the disk" True (either (const True) (const False) outcome)
                        `andThen` assertEqual "the path before: gone with its tree; the path it stopped in: row gone, tree there; the path after: as it was" [(False, False), (False, True), (True, True)] afterwards
                  )
                  `finally` (Proc.readProcessWithExitCode "chflags" ["nouchg", stuck] "" *> void collect),
          -- A collection gives a directory its owner may not read its
          -- owner's access to empty it, as upstream's does, so a dead path
          -- holding one goes with its bytes counted.  Root may read it
          -- anyway, which changes nothing here.
          runTestM "a dead path holding a directory its owner may not read is collected, its bytes counted" $ do
            let shut = StorePath (T.replicate 32 "j") "gc-shut"
                closed = pathFile shut </> "closed"
                listable = Dir.setOwnerReadable True (Dir.setOwnerSearchable True (Dir.setOwnerWritable True Dir.emptyPermissions))
            plant shut "data"
            createDirectoryIfMissing True closed
            BS.writeFile (closed </> "file") "inside"
            registerPaths (stDB store) [PathRegistration shut "sha256:x" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow]
            -- The directory is open again however the checks end, and what
            -- they left is collected, so no later test sees it.
            ( do
                Dir.setPermissions closed Dir.emptyPermissions
                results <- collect
                gone <- not <$> Dir.doesPathExist (pathFile shut)
                pure (assertEqual "what was deleted, the bytes freed, and the tree gone" ([pathFile shut], 10, True) (gcrDeleted results, gcrBytesFreed results, gone))
              )
              `finally` (Dir.doesPathExist closed >>= \there -> when there (Dir.setPermissions closed listable) *> void collect),
          -- Every entry that is not live goes, and with a tree no row bears,
          -- the lock file the failed build that left it left beside it,
          -- which upstream's collection also finds, and names and counts
          -- as a path.  A registered path's lock file, which upstream's
          -- store does not have, stays while the path is live and then
          -- goes with its row, unnamed and uncounted.
          runTestM "a collection counts the lock file a failed build left beside a tree with no row, and removes a registered path's with its row, uncounted, once the path is not live" $ do
            registerTrio
            BS.writeFile rootFile ""
            let stale = StorePath (T.replicate 32 "f") "gc-stale"
            plant stale "stale"
            prepareLockDirectory sd
            BS.writeFile (lockOf stale) ""
            BS.writeFile (lockOf top) ""
            first <- collect
            staleGone <- not <$> Dir.doesPathExist (storePathToFilePath sd stale)
            staleLockGone <- not <$> Dir.doesPathExist (lockOf stale)
            topLockKept <- Dir.doesPathExist (lockOf top)
            Dir.removeFile rootFile
            second <- collect
            topLockGone <- not <$> Dir.doesPathExist (lockOf top)
            remaining <- queryAllValidPaths (stDB store)
            pure $
              if gcrDeleted first == sort ([pathFile orphan, pathFile stale] <> listedLock stale)
                && staleGone
                && staleLockGone
                && topLockKept
                && gcrDeleted second == [pathFile top, pathFile dep]
                && topLockGone
                && null remaining
                then Pass
                else Fail ("wrong sweep: " <> T.pack (show (first, staleGone, staleLockGone, topLockKept, second, topLockGone, remaining))),
          -- Wherever lock files are kept, a collection removes one once its
          -- path is no longer registered, so a collection that stops at its
          -- limit leaves the lock files of the dead paths it did not reach
          -- with their paths.
          runTestM "a collection that stops at its limit keeps the lock file of every dead path it did not reach" $ do
            registerTrio
            prepareLockDirectory sd
            traverse_ (\sp -> BS.writeFile (lockOf sp) "") [dep, top, orphan]
            limited <- collectingUpTo store (pure Set.empty) (Just 0)
            standing <- traverse (\sp -> (,) <$> isValid store sp <*> Dir.doesPathExist (lockOf sp)) [dep, top, orphan]
            void collect
            afterwards <- traverse (Dir.doesPathExist . lockOf) [dep, top, orphan]
            pure $
              assertEqual "the sweep removed one path" (Right 1) (length . gcrDeleted <$> limited)
                `andThen` assertEqual "a lock file stays exactly while its path is registered" (map fst standing) (map snd standing)
                `andThen` assertEqual "two paths are registered" 2 (length (filter fst standing))
                `andThen` assertEqual "a collection that goes on removes the lock files that are left" [False, False, False] afterwards,
          -- A build that fails before it makes its output leaves the output's
          -- lock file and nothing else, as upstream's does, and upstream's
          -- collection takes that file for a store path: it names it,
          -- counts it, and lists it among the dead.  Where lock files are
          -- kept in the state directory it is no entry of the store
          -- directory, and a collection removes it unnamed.
          runTestM "a collection names and counts the lock file a failed build left beside the output it did not make, and the report of the dead paths names it" $ do
            let failed = StorePath (T.replicate 32 "n") "gc-failed-output"
                listed = listedLock failed
            prepareLockDirectory sd
            BS.writeFile (lockOf failed) ""
            surveyed <- surveying store (pure Set.empty)
            (collected, logged) <- withLogged store (`collectGarbage` Set.empty)
            lockGone <- not <$> Dir.doesPathExist (lockOf failed)
            let deleting = ["deleting '" <> defaultStoreDirText <> "/" <> T.pack (takeFileName lock) <> "'" | lock <- listed]
            pure $
              assertEqual "the dead paths reported" (Right listed) (surveyDead <$> surveyed)
                `andThen` assertEqual "the paths deleted and the bytes freed" (Right (GcResults listed 0)) collected
                `andThen` assertEqual "the paths announced" deleting (filter ("deleting '" `T.isPrefixOf`) logged)
                `andThen` assertEqual "the lock file is gone" True lockGone,
          -- A tree with no row that an interrupted build left under a name
          -- like a lock file's, as a Cargo.lock output's is, is a store
          -- path's, which a collection announces, counts and measures, and
          -- which counts toward its limit, as upstream's does.
          runTestM "a collection removes a tree with no row named like a lock file as a path, announced, counted and measured, and stops at its limit after it" $ do
            let cargo = unStoreDir sd </> T.unpack (T.replicate 32 "k") <> "-gc-Cargo.lock"
                after = StorePath (T.replicate 32 "m") "gc-after-cargo"
            createDirectoryIfMissing True cargo
            BS.writeFile (cargo </> "Cargo.lock") (BS.replicate 10 0)
            plant after "after"
            (limited, logged) <- withLogged store (\logging -> collectingUpTo logging (pure Set.empty) (Just 0))
            cargoGone <- not <$> Dir.doesPathExist cargo
            afterKept <- Dir.doesPathExist (pathFile after)
            rest <- collect
            pure $
              assertEqual "the sweep" (Right (GcResults [cargo] 10)) limited
                `andThen` assertEqual "announced" True (("deleting '" <> defaultStoreDirText <> "/" <> T.pack (takeFileName cargo) <> "'") `elem` logged)
                `andThen` assertEqual "removed, and the entry past the limit left" (True, True) (cargoGone, afterKept)
                `andThen` assertEqual "the next collection" [pathFile after] (gcrDeleted rest),
          -- An add holds its path's lock, whose file stays ("Nix.Store.Lock")
          -- where upstream's add deletes it, so a collection of what adds
          -- made finds a lock file beside each path and must name and count
          -- the paths alone, as upstream's names and counts them.
          runTestM "a collection of paths that adds made names and counts each path once, and the report of the dead paths names the paths alone" $ do
            sources <- (</> "nova-nix-test-gc-added") <$> getTemporaryDirectory
            forceRemoveIfExists sources
            added <- forM [("gc-added-large", 1024), ("gc-added-small", 512)] $ \(name, bytes) -> do
              let source = sources </> name
              createDirectoryIfMissing True source
              BS.writeFile (source </> "data") (BS.replicate bytes 0)
              entry <- NAR.serialiseFromPath source
              either (throwIO . userError . show) (\sp -> pure (sp, T.pack source)) (makeFixedOutputPath (T.pack name) "sha256" NarIngestion (sha256Digest (NAR.serialise entry)))
            materializeEvalSources store (Map.fromList added)
            let paths = map fst added
            locksBefore <- traverse (Dir.doesPathExist . lockOf) paths
            surveyed <- surveying store (pure Set.empty)
            (collected, logged) <- withLogged store (`collectGarbage` Set.empty)
            locksAfter <- traverse (Dir.doesPathExist . lockOf) paths
            forceRemoveIfExists sources
            let deleting = ["deleting '" <> defaultStoreDirText <> "/" <> storePathBasename sp <> "'" | sp <- sort paths]
            pure $
              assertEqual "each add left its path's lock file" [True, True] locksBefore
                `andThen` assertEqual "the dead paths reported" (Right (sort (map pathFile paths))) (surveyDead <$> surveyed)
                `andThen` assertEqual "the paths deleted and the bytes freed" (Right (GcResults (sort (map pathFile paths)) 1536)) collected
                `andThen` assertEqual "the paths announced" deleting (filter ("deleting '" `T.isPrefixOf`) logged)
                `andThen` assertEqual "the lock files are gone" [False, False] locksAfter,
          -- Every open handle holds the collector lock shared; the
          -- collector needs it exclusive, so it waits for the other
          -- handle to close and runs the moment it does.
          runTestM "collectGarbage waits for another open handle to close" $ do
            other <- openStore testLogger sd
            done <- newEmptyMVar
            _ <- forkIO (collect >>= putMVar done)
            early <- timeout deleteLockProbeMicros (takeMVar done)
            closeStore other
            outcome <- timeout raceWatchdogMicros (takeMVar done)
            pure $ case (early, outcome) of
              (Just _, _) -> Fail "collector ignored the other handle's lease"
              (Nothing, Just _) -> Pass
              (Nothing, Nothing) -> Fail "collector never ran after the other handle closed",
          -- A renewal that fails must not leave the handle without a
          -- lease slot, or closeStore waits forever.  The lock file is
          -- replaced by a directory while the exclusive lock is held, so
          -- the shared re-acquire cannot open it; Windows forbids
          -- replacing a held file, so the case is POSIX-only.
          runTestM "withCollectorLock leaves a closable handle when the lease cannot be renewed" $
            if SI.os == "mingw32"
              then Pass <$ putStrLn "  SKIP  a held lock file cannot be replaced on Windows"
              else do
                let renewalStore = tmpBase </> "nova-nix-test-gc-renewal"
                Dir.removePathForcibly renewalStore
                other <- openStore testLogger (StoreDir renewalStore)
                let lockPath = gcLockFilePath (stDir other)
                swapped <- try (withCollectorLock other (\_ -> Dir.removeFile lockPath >> Dir.createDirectory lockPath))
                closed <- timeout raceWatchdogMicros (closeStore other)
                Dir.removePathForcibly renewalStore
                pure $ case (swapped :: Either SomeException (), closed) of
                  (Left _, Just ()) -> Pass
                  (Right (), _) -> Fail "renewal succeeded against a directory"
                  (Left _, Nothing) -> Fail "closeStore hung after a failed renewal",
          -- An open that fails after taking the lease must give it back,
          -- or every later collection waits on it for as long as the
          -- process runs.  A file that is no database fails at the
          -- first statement, once SQLite holds it open.
          runTestM "a store whose database fails to open keeps neither its lease nor the database open" $ do
            let failingStore = tmpBase </> "nova-nix-test-open-release"
                metaPath = failingStore </> metaDirName
            Dir.removePathForcibly failingStore
            createDirectoryIfMissing True metaPath
            BS.writeFile (metaPath </> dbFileName) "not a database"
            before <- openDescriptors
            opened <- try (openStore testLogger (StoreDir failingStore))
            after <- openDescriptors
            probe <- FileLock.tryLockFile (gcLockFilePath (StoreDir failingStore)) FileLock.Exclusive
            mapM_ FileLock.unlockFile probe
            outcome <- case opened of
              Left (_ :: SQL.SQLError) ->
                pure (assertEqual "lease released" True (isJust probe) `andThen` assertEqual "descriptors" before after)
              Right opener -> Fail "the database opened" <$ closeStore opener
            Dir.removePathForcibly failingStore
            pure outcome
        ]
    linked <-
      if not canLink
        then do
          putStrLn "  SKIP  out-link roots need symlink privilege"
          pure []
        else
          sequence
            [ runTestM "an out-link root keeps the closure until the link is removed" $ do
                registerTrio
                rooted <- addOutLinkRoot store outLink top
                case rooted of
                  Left err -> pure (Fail err)
                  Right link ->
                    spellingOf link >>= \case
                      Left err -> pure (Fail err)
                      Right spelled -> do
                        let record = autoRootsDir sd </> indirectRootRecordName spelled
                        recordThere <- Dir.doesFileExist record
                        roots <- findRoots store
                        first <- collect
                        Dir.removePathForcibly link
                        second <- collect
                        recordGone <- not <$> Dir.doesFileExist record
                        remaining <- queryAllValidPaths (stDB store)
                        pure $
                          if roots == [GcRoot link (pathText top)]
                            && recordThere
                            && gcrDeleted first == [pathFile orphan]
                            && gcrDeleted second == [pathFile top, pathFile dep]
                            && recordGone
                            && null remaining
                            then Pass
                            else Fail ("out-link root misbehaved: " <> T.pack (show (roots, recordThere, first, second, recordGone, remaining))),
              -- Upstream writes a record, a link and a target as paths,
              -- between double quotes, and a store path it deletes as a
              -- string, between single ones.
              runTestM "a collection logs a stale record in double quotes and each path it deletes in single ones" $ do
                registerTrio
                rooted <- addOutLinkRoot store outLink top
                case rooted of
                  Left err -> pure (Fail err)
                  Right link ->
                    spellingOf link >>= \case
                      Left err -> pure (Fail err)
                      Right spelled -> do
                        let record = autoRootsDir sd </> indirectRootRecordName spelled
                            expected =
                              [ "removing stale link from \"" <> T.pack record <> "\" to \"" <> T.pack link <> "\"",
                                "deleting '" <> defaultStoreDirText <> "/" <> storePathBasename orphan <> "'"
                              ]
                        Dir.removePathForcibly link
                        (collected, logged) <- withLogged store (`collectGarbage` Set.empty)
                        pure $
                          if isRight collected && all (`elem` logged) expected
                            then Pass
                            else Fail ("wrong lines: " <> T.pack (show (collected, logged))),
              -- What only the record's link kept is dead to both.
              runTestM "a dry run leaves a stale record and does not name it, and the collection after it removes the record" $ do
                registerTrio
                rooted <- addOutLinkRoot store outLink top
                case rooted of
                  Left err -> pure (Fail err)
                  Right link ->
                    spellingOf link >>= \case
                      Left err -> pure (Fail err)
                      Right spelled -> do
                        let record = autoRootsDir sd </> indirectRootRecordName spelled
                            naming = filter (T.pack record `T.isInfixOf`)
                        Dir.removePathForcibly link
                        (found, said) <- withLogged store (`findGarbage` Set.empty)
                        stayed <- Dir.doesFileExist record
                        (collected, logged) <- withLogged store (`collectGarbage` Set.empty)
                        left <- Dir.doesFileExist record
                        pure $
                          assertEqual "found" (Right [dep, top, orphan]) (map deadPath <$> found)
                            `andThen` assertEqual "the dry run's lines that name the record" [] (naming said)
                            `andThen` assertEqual "the record after the dry run" True stayed
                            `andThen` assertEqual "collected" (Right (map pathFile [dep, top, orphan])) (sort . gcrDeleted <$> collected)
                            `andThen` assertEqual "the collection's lines that name the record" ["removing stale link from \"" <> T.pack record <> "\" to \"" <> T.pack link <> "\""] (naming logged)
                            `andThen` assertEqual "the record after the collection" False left,
              -- Upstream unlinks a stale record and passes over a failure
              -- to: the record names no root, and the next collection
              -- tries again.  Root may remove an entry of a directory its
              -- owner may not write, and Windows an entry of a read-only
              -- directory, so there the record goes, and the lines are the
              -- same.
              runTestM "a stale record the collector cannot remove is passed over: the collection logs its removal alone and goes on" $ do
                registerTrio
                rooted <- addOutLinkRoot store outLink top
                case rooted of
                  Left err -> pure (Fail err)
                  Right link ->
                    spellingOf link >>= \case
                      Left err -> pure (Fail err)
                      Right spelled -> do
                        let autoDir = autoRootsDir sd
                            record = autoDir </> indirectRootRecordName spelled
                        Dir.removePathForcibly link
                        permissions <- getPermissions autoDir
                        (collected, logged) <-
                          bracket_
                            (Dir.setPermissions autoDir (Dir.setOwnerWritable False permissions))
                            (Dir.setPermissions autoDir permissions *> Dir.removePathForcibly record)
                            (withLogged store (`collectGarbage` Set.empty))
                        pure $
                          assertEqual "collected" True (isRight collected)
                            `andThen` assertEqual
                              "the lines that name the record"
                              ["removing stale link from \"" <> T.pack record <> "\" to \"" <> T.pack link <> "\""]
                              (filter (T.pack record `T.isInfixOf`) logged),
              runTestM "a root in a folder the collector may not enter is reported and its record stays, and the path it keeps is collected" $ do
                registerTrio
                rooted <- addOutLinkRoot store (linkDir </> "closed" </> "result") top
                case rooted of
                  Left err -> pure (Fail err)
                  Right link -> do
                    record <- (autoRootsDir sd </>) . indirectRootRecordName . fromRight "" <$> spellingOf link
                    closed <- whileUnsearchable (takeDirectory link) ((,) <$> withLogged store (`collectGarbage` Set.empty) <*> Dir.doesFileExist record)
                    Dir.removePathForcibly link
                    _ <- collect
                    left <- Dir.doesFileExist record
                    case closed of
                      Nothing -> Pass <$ putStrLn "  SKIP  this process passes through a directory its owner may not"
                      Just ((collected, logged), stayed) ->
                        pure $
                          assertEqual "collected" (Right (sort (map pathFile [dep, top, orphan]))) (sort . gcrDeleted <$> collected)
                            `andThen` assertEqual "the lines that name the record" ["cannot read potential root \"" <> T.pack record <> "\""] (filter (T.pack record `T.isInfixOf`) logged)
                            `andThen` assertEqual "the record stayed" True stayed
                            `andThen` assertEqual "once the link is gone the record goes" False left,
              -- Windows drops such a dot from a path that is not given to
              -- it as a literal one.
              runTestM "a link whose folder and own name end in a dot keeps its path" $ do
                registerTrio
                rooted <- addOutLinkRoot store (linkDir </> "dotted." </> "result.") top
                case rooted of
                  Left err -> pure (Fail err)
                  Right link -> do
                    kept <- collect
                    Dir.removePathForcibly (takeDirectory link)
                    after <- collect
                    pure $
                      assertEqual "deleted beside the link" [pathFile orphan] (gcrDeleted kept)
                        `andThen` assertEqual "deleted once the link is gone" (sort (map pathFile [dep, top])) (sort (gcrDeleted after)),
              runTestM "a link whose name ends in a dot is replaced as itself, and the file beside it stays" $ do
                registerTrio
                let folder = linkDir </> "beside"
                    link = folder </> "result."
                createDirectoryIfMissing True folder
                BS.writeFile (folder </> "result") "beside"
                rooted <- addOutLinkRoot store link top
                again <- addOutLinkRoot store link dep
                beside <- BS.readFile (folder </> "result")
                target <- Dir.getSymbolicLinkTarget link
                Dir.removePathForcibly folder
                _ <- collect
                pure $
                  assertEqual "made twice" [Right link, Right link] [rooted, again]
                    `andThen` assertEqual "the file beside it" "beside" beside
                    `andThen` assertEqual "where it leads" (T.unpack (pathText dep)) target,
              -- A link that leads to itself is a way the system cannot
              -- follow, and a share that cannot be reached, which is
              -- Windows', says nothing about what it holds.
              runTestM "a look at a root that fails ends the collection before it deletes anything, and names the record, whose removal lets the next go on" $ do
                let loop = linkDir </> "loop"
                Dir.createDirectoryLink loop loop
                outcomes <- forM ((loop </> "result") : ["\\\\localhost\\nova-nix-test-no-share\\result" | SI.os == "mingw32"]) $ \link -> do
                  registerTrio
                  bytes <- fromRight "" <$> spellingOf link
                  addIndirectRoot store bytes
                  let record = autoRootsDir sd </> indirectRootRecordName bytes
                  failed <- try (collectGarbage store Set.empty)
                  validity <- mapM (isValid store) [dep, top, orphan]
                  Dir.removeFile record
                  results <- collect
                  let said = either (T.pack . ioeGetErrorString) (T.pack . show) failed
                      named =
                        ("cannot tell whether the garbage collector root \"" <> T.pack link <> "\" is still there: ") `T.isPrefixOf` said
                          && ("; if it is not needed, remove \"" <> T.pack record <> "\", which names it") `T.isSuffixOf` said
                  pure $
                    assertEqual ("named in: " <> said) True named
                      `andThen` assertEqual ("still valid: " <> T.pack link) [True, True, True] validity
                      `andThen` assertEqual ("deleted without the record: " <> T.pack link) (sort (map pathFile [dep, top, orphan])) (sort (gcrDeleted results))
                Dir.removePathForcibly loop
                pure (foldr andThen Pass outcomes),
              runTestM "a root naming a path the store does not hold is logged in double quotes" $ do
                let ghost = StorePath (T.replicate 32 "g") "gc-ghost"
                    ghostLink = gcRootsDir sd </> "ghost"
                createDirectoryIfMissing True (gcRootsDir sd)
                Dir.createFileLink (storePathToFilePath sd ghost) ghostLink
                target <- Dir.getSymbolicLinkTarget ghostLink
                (roots, logged) <- withLogged store findRoots
                Dir.removePathForcibly ghostLink
                pure
                  ( assertEqual
                      "roots and lines"
                      ([], ["skipping invalid root from \"" <> T.pack ghostLink <> "\" to \"" <> T.pack target <> "\""])
                      (roots, logged)
                  ),
              -- upstream's findRoots takes toStorePath of the target, so a
              -- link into a store path's subtree, or to the path with a
              -- trailing separator, roots the path.
              runTestM "a symlink root into a store path's subtree or with a trailing separator roots the path" $ do
                plant top "top"
                registerPath (stDB store) (PathRegistration top "sha256:t" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
                let subLink = gcRootsDir sd </> "sub"
                    slashLink = gcRootsDir sd </> "slash"
                Dir.createFileLink (storePathToFilePath sd top </> "data") subLink
                Dir.createDirectoryLink (storePathToFilePath sd top <> [pathSeparator]) slashLink
                roots <- findRoots store
                mapM_ Dir.removePathForcibly [subLink, slashLink]
                pure (assertEqual "roots" [GcRoot slashLink (pathText top), GcRoot subLink (pathText top)] roots),
              -- upstream dedups through a set keyed by (link, path); an
              -- operator's symlink to the out-link and the out-link's own
              -- record name the same root.
              runTestM "findRoots lists one link once when two records name it" $ do
                rooted <- addOutLinkRoot store outLink top
                case rooted of
                  Left err -> pure (Fail err)
                  Right link -> do
                    let mine = gcRootsDir sd </> "mine"
                    Dir.createFileLink link mine
                    roots <- findRoots store
                    mapM_ Dir.removePathForcibly [mine, link]
                    pure (assertEqual "roots" [GcRoot link (pathText top)] roots),
              -- upstream's addPermRoot canonPaths the link and makeSymlink
              -- creates its parents; a '..' that lands inside the store is
              -- refused as inside.
              runTestM "addOutLinkRoot collapses .. and creates missing parents, and .. cannot spell a link into the store" $ do
                let expectedLink = T.unpack (canonPath (T.pack (linkDir </> "deep" </> "result")))
                    dotted = linkDir </> "deep" </> "down" </> ".." </> "result"
                    insideViaDotDot = takeDirectory (unStoreDir sd) </> takeFileName linkDir </> ".." </> takeFileName (unStoreDir sd) </> "result"
                collapsed <- addOutLinkRoot store dotted top
                target <- Dir.getSymbolicLinkTarget expectedLink
                spellingOf expectedLink >>= \case
                  Left err -> pure (Fail err)
                  Right spelled -> do
                    recorded <- BS.readFile (autoRootsDir sd </> indirectRootRecordName spelled)
                    inside <- addOutLinkRoot store insideViaDotDot top
                    pure $ case (collapsed, inside) of
                      (Right link, Left insideErr)
                        | link == expectedLink,
                          target == storePathToFilePath sd top,
                          recorded == spelled,
                          "in the Nix store is forbidden" `T.isInfixOf` insideErr ->
                            Pass
                      other -> Fail ("wrong outcomes: " <> T.pack (show (other, target, recorded))),
              -- upstream's addPermRoot: an existing store link is replaced,
              -- anything else at the name is refused, and a link inside
              -- the store is refused.
              runTestM "addOutLinkRoot replaces a store link and refuses a file or a link inside the store" $ do
                let replaceLink = linkDir </> "replace"
                    plainFile = linkDir </> "plain"
                Dir.createFileLink (storePathToFilePath sd orphan) replaceLink
                replaced <- addOutLinkRoot store replaceLink top
                target <- Dir.getSymbolicLinkTarget replaceLink
                BS.writeFile plainFile "not a link"
                clobber <- addOutLinkRoot store plainFile top
                inside <- addOutLinkRoot store (unStoreDir sd </> "result") top
                plainShown <- canonPath . T.pack <$> Dir.makeAbsolute plainFile
                insideShown <- canonPath . T.pack <$> Dir.makeAbsolute (unStoreDir sd </> "result")
                pure $ case (replaced, clobber, inside) of
                  (Right _, Left clobberErr, Left insideErr)
                    | target == storePathToFilePath sd top,
                      clobberErr == "cannot create symlink \"" <> plainShown <> "\"; already exists",
                      insideErr
                        == "creating a garbage collector root (\""
                          <> insideShown
                          <> "\") in the Nix store is forbidden (are you running nova-nix build inside the store?)" ->
                        Pass
                  other -> Fail ("wrong outcomes: " <> T.pack (show (other, target))),
              runTest "a link that cannot be made names Developer Mode where the right to make links is missing, and not where a folder is refused" $
                let right = mkIOError permissionErrorType "CreateSymbolicLink" Nothing Nothing
                    folder = errnoToIOError "CreateSymbolicLink" eACCES Nothing Nothing
                    absent = errnoToIOError "CreateSymbolicLink" eNOENT Nothing Nothing
                 in assertEqual "hints" [" (this needs Developer Mode or an elevated shell)", "", ""] (map linkRightHint [right, folder, absent]),
              runTestM "a link in a folder that is not there fails with no word of Developer Mode" $ do
                link <- OP.encodeFS (linkDir </> "absent" </> "link")
                target <- OP.encodeFS "target"
                made <- createSymlinkAs FileLink link target
                pure $ case made of
                  Left said | "cannot create symlink " `T.isPrefixOf` said, not ("Developer Mode" `T.isInfixOf` said) -> Pass
                  other -> Fail ("wrong outcome: " <> T.pack (show other)),
              runTestM "an out-link made over any rooting holds the path after the refusals that need no store and before the link is looked at, readies and then records the link once it exists, and answers a hold or a record that fails" $ do
                held <- newIORef []
                recorded <- newIORef []
                readied <- newIORef []
                let ready links = do
                      leads <- mapM Dir.getSymbolicLinkTarget links
                      before <- readIORef recorded
                      modifyIORef' readied ((links, leads, before) :)
                    rooting = LinkRooting {lrHold = \path -> Right () <$ modifyIORef' held (path :), lrReady = ready, lrRecord = \bytes -> Right () <$ modifyIORef' recorded (bytes :)}
                    madeLink = linkDir </> "made"
                    plainFile = linkDir </> "held-then-refused"
                    refusedHold = linkDir </> "hold-refused"
                    failedRecord = linkDir </> "record-failed"
                inside <- makeOutLinkRoot sd rooting (unStoreDir sd </> "result") top
                heldAfterInside <- readIORef held
                made <- makeOutLinkRoot sd rooting madeLink top
                readiedMade <- readIORef readied
                target <- Dir.getSymbolicLinkTarget madeLink
                BS.writeFile plainFile "not a link"
                clobber <- makeOutLinkRoot sd rooting plainFile top
                heldAfterClobber <- readIORef held
                recordedBytes <- readIORef recorded
                holdRefused <- makeOutLinkRoot sd rooting {lrHold = \_ -> pure (Left "hold refused")} refusedHold top
                refusedLinkExists <- Dir.doesPathExist refusedHold
                recordRefused <- makeOutLinkRoot sd rooting {lrRecord = \_ -> pure (Left "record refused")} failedRecord top
                failedLinkExists <- Dir.doesPathExist failedRecord
                madeBytes <- spellingOf madeLink
                pure $
                  assertEqual "nothing held for a link inside the store" [] heldAfterInside
                    `andThen` assertEqual "made" (Right madeLink) made
                    `andThen` assertEqual "points at the path in the directory given" (storePathToFilePath sd top) target
                    `andThen` assertEqual "readied once it was there and before it was recorded" [([madeLink], [target], [])] readiedMade
                    `andThen` assertEqual "held for the link made and for the one it then refused" [top, top] heldAfterClobber
                    `andThen` assertEqual "the file in the way is refused" True (isLeft clobber)
                    `andThen` assertEqual "the inside refusal is the local one" True (either ("in the Nix store is forbidden" `T.isInfixOf`) (const False) inside)
                    `andThen` assertEqual "only the link made is recorded" (either (const []) pure madeBytes) recordedBytes
                    `andThen` assertEqual "a hold that fails is the answer, and no link is made" (Left "hold refused", False) (holdRefused, refusedLinkExists)
                    `andThen` assertEqual "a record that fails is the answer, the link having been made" (Left "record refused", True) (recordRefused, failedLinkExists),
              runTestM "links that are there are rooted over any rooting without a hold: all are readied, then each is recorded by its absolute spelling, until one that is not" $ do
                recorded <- newIORef []
                readied <- newIORef []
                let links = map (linkDir </>) ["one", "two", "three"]
                    dotted = map (\name -> linkDir </> "deep" </> ".." </> name) ["one", "two", "three"]
                    ready given = readIORef recorded >>= \before -> modifyIORef' readied ((given, before) :)
                    rooting = LinkRooting {lrHold = \_ -> pure (Left "held"), lrReady = ready, lrRecord = \bytes -> Right () <$ modifyIORef' recorded (bytes :)}
                    refusing = rooting {lrRecord = \bytes -> Left "record refused" <$ modifyIORef' recorded (bytes :)}
                rooted <- makeLinkRoots rooting dotted
                recordedBytes <- reverse <$> readIORef recorded
                readiedLinks <- readIORef readied
                writeIORef recorded []
                refused <- makeLinkRoots refusing links
                recordedUntilRefused <- readIORef recorded
                spelled <- mapM spellingOf links
                pure $
                  assertEqual "rooted" (Right ()) rooted
                    `andThen` assertEqual "recorded" spelled (map Right recordedBytes)
                    `andThen` assertEqual "readied before the first record" [(dotted, [])] readiedLinks
                    `andThen` assertEqual "a record that fails is the answer" (Left "record refused") refused
                    `andThen` assertEqual "and none is recorded after it" (take 1 spelled) (map Right recordedUntilRefused)
            ]
    Dir.removePathForcibly linkDir
    pure (permanent ++ linked)

-- | A store whose directory upstream Nix's database also manages, laid
-- out as upstream lays out a store under a root: the collector and the
-- checked delete refuse it and leave an unregistered tree alone, a
-- sibling store under the same directory is collected, a link to the
-- store is refused as the store is, the collector refuses while the
-- database's directory cannot be searched, and with the database gone
-- the same tree is swept.
testStoreGCUpstreamManaged :: IO [Bool]
testStoreGCUpstreamManaged = do
  putStrLn "store/gc-upstream-managed"
  canLink <- symlinksAvailable
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-upstream-root"
      sd = StoreDir (root </> "nix" </> "store")
      upstreamDb = root </> "nix" </> "var" </> "nix" </> "db" </> "db.sqlite"
      upstreamPath = StorePath (T.replicate 32 "u") "upstream-hello"
      tree = storePathToFilePath sd upstreamPath
      plant dir = do
        let planted = storePathToFilePath dir upstreamPath
        createDirectoryIfMissing True planted
        BS.writeFile (planted </> "data") "upstream's"
  Dir.removePathForcibly root
  createDirectoryIfMissing True (takeDirectory upstreamDb)
  BS.writeFile upstreamDb ""
  plant sd
  store <- openStore testLogger sd
  -- The handle's spelling of the directory, which the refusal names and
  -- the sweep reports in.
  let opened = stDir store
  results <-
    sequence
      [ runTestM "a collection, its dry run and a checked delete refuse a store upstream's database manages" $ do
          collected <- collectGarbage store Set.empty
          found <- findGarbage store Set.empty
          deleted <- deleteNamed store (spHash upstreamPath <> "-" <> spName upstreamPath)
          treeKept <- Dir.doesPathExist (tree </> "data")
          let names err =
                all
                  (`T.isInfixOf` err)
                  [ "upstream Nix's database",
                    "also manages the store",
                    "db.sqlite",
                    T.pack (unStoreDir opened),
                    "have no row in this store's database, so no root keeps one and nova-nix would delete those paths as unregistered"
                  ]
          pure $ case (collected, deleted) of
            (Left gcErr, Left delErr) | names gcErr, names delErr, treeKept -> assertEqual "the dry run, refused as the collection is" (Left gcErr) found
            other -> Fail ("expected both refusals, got: " <> T.pack (show (other, treeKept))),
        -- Upstream keeps a store only in a directory named nix/store, so
        -- a store beside it is nova-nix's alone.
        runTestM "a sibling store under the same directory is collected" $ do
          let sibling = StoreDir (root </> "nix" </> "nova-store")
          createDirectoryIfMissing True (unStoreDir sibling)
          plant sibling
          other <- openStore testLogger sibling
          collected <- collectGarbage other Set.empty
          closeStore other
          treeGone <- not <$> Dir.doesPathExist (storePathToFilePath sibling upstreamPath)
          pure $ case collected of
            Right _ | treeGone -> Pass
            unexpected -> Fail ("expected the sibling collected, got: " <> T.pack (show (unexpected, treeGone))),
        -- The link's own name is no upstream store directory; the
        -- directory it resolves to is.
        runTestM "a store opened through a link to upstream's store is refused" $
          if not canLink
            then Pass <$ putStrLn "  SKIP  symlinks are unavailable here"
            else do
              let linkRoot = tmpBase </> "nova-nix-test-upstream-link"
                  linkedStore = StoreDir (linkRoot </> "nix" </> "store")
                  link = linkRoot </> "s"
                  linkedDb = linkRoot </> "nix" </> "var" </> "nix" </> "db" </> "db.sqlite"
              Dir.removePathForcibly linkRoot
              createDirectoryIfMissing True (takeDirectory linkedDb)
              BS.writeFile linkedDb ""
              createDirectoryIfMissing True (unStoreDir linkedStore)
              plant linkedStore
              Dir.createDirectoryLink (unStoreDir linkedStore) link
              viaLink <- openStore testLogger (StoreDir link)
              collected <- collectGarbage viaLink Set.empty
              closeStore viaLink
              treeKept <- Dir.doesPathExist (storePathToFilePath linkedStore upstreamPath </> "data")
              Dir.removePathForcibly linkRoot
              pure $ case collected of
                Left err | "also manages the store" `T.isInfixOf` err, treeKept -> Pass
                other -> Fail ("expected the refusal, got: " <> T.pack (show (other, treeKept))),
        -- A directory with no permissions is the reproducible case; one
        -- that can be searched anyway (root, or Windows, where
        -- permissions do not forbid it) proves nothing and is skipped.
        runTestM "a collection refuses while upstream's database cannot be examined" $ do
          let dbDir = takeDirectory upstreamDb
              unlock = Dir.setPermissions dbDir (Dir.setOwnerReadable True (Dir.setOwnerSearchable True (Dir.setOwnerWritable True Dir.emptyPermissions)))
          Dir.setPermissions dbDir Dir.emptyPermissions
          examinable <- try (Dir.getPermissions upstreamDb) :: IO (Either IOException Dir.Permissions)
          collected <- collectGarbage store Set.empty `finally` unlock
          treeKept <- Dir.doesPathExist (tree </> "data")
          case examinable of
            Right _ -> Pass <$ putStrLn "  SKIP  an empty-permission directory can be searched here"
            Left _ -> pure $ case collected of
              Left err | "cannot tell whether upstream Nix's database" `T.isInfixOf` err, treeKept -> Pass
              other -> Fail ("expected the refusal, got: " <> T.pack (show (other, treeKept))),
        runTestM "without upstream's database the same tree is swept" $ do
          Dir.removeFile upstreamDb
          collected <- collectGarbage store Set.empty
          treeGone <- not <$> Dir.doesPathExist tree
          pure $ case collected of
            Right results | gcrDeleted results == [storePathToFilePath opened upstreamPath], treeGone -> Pass
            other -> Fail ("expected the tree swept, got: " <> T.pack (show (other, treeGone)))
      ]
  closeStore store
  Dir.removePathForcibly root
  pure results

-- | Builds, substitutions, the restore of evaluation's sources and an
-- evaluation's own store writes in a store whose directory upstream
-- Nix's database also manages, laid out as upstream lays out a store
-- under a root: each refuses before it writes, the tree upstream left
-- at the path it would write stays, the substitution asks no cache, and
-- an evaluation that writes nothing still evaluates.  A sibling store
-- under the same directory is written as before, from the same cache,
-- over the same leftover trees and by the same expressions, which is
-- what makes the cache's silence and the unchanged trees mean something.
testStoreWritesUpstreamManaged :: IO [Bool]
testStoreWritesUpstreamManaged = do
  putStrLn "store/writes-upstream-managed"
  case signedNarInfo of
    Left err -> (: []) <$> runTest "upstream-managed writes setup" (Fail (T.pack err))
    Right (publicKey, narInfo) -> do
      tmpBase <- getTemporaryDirectory
      let root = tmpBase </> "nova-nix-test-upstream-writes"
          upstreamDb = root </> "nix" </> "var" </> "nix" </> "db" </> "db.sqlite"
          cache base = Subst.CacheConfig base [publicKey] [] Subst.RequireSigs
          route path _
            | path == narInfoTarget = Send (httpResponse "200 OK" (TE.encodeUtf8 (NarInfo.renderNarInfo narInfo)))
            | path == narTarget = Send (httpResponse "200 OK" nar)
            | otherwise = Send (httpResponse "500 Internal Server Error" "unexpected request")
          -- A leftover tree at each path a store's operations write, as
          -- upstream would have registered it, in place of whatever an
          -- earlier case left there (a substitute or a build output,
          -- sealed read-only).
          planted sd = do
            mapM_
              ( \sp -> do
                  Dir.removePathForcibly (storePathToFilePath sd sp)
                  createDirectoryIfMissing True (storePathToFilePath sd sp)
                  BS.writeFile (storePathToFilePath sd sp </> "data") upstreamBytes
              )
              [substPath, builtPath]
            pure sd
          withPlantedStore dir action = do
            sd <- planted (StoreDir (root </> "nix" </> dir))
            bracket (openStore testLogger sd) closeStore $ \store ->
              action store (defaultBuildConfig (stDir store))
          kept store sp = (== Right upstreamBytes) <$> (try (BS.readFile (storePathToFilePath (stDir store) sp </> "data")) :: IO (Either IOException BS.ByteString))
          -- The refusal names upstream's database and this store's
          -- directory as the handle spells it, and what a write would do.
          refuses store msg = all (`T.isInfixOf` msg) ["upstream Nix's database", "db.sqlite", "' also manages the store '" <> T.pack (unStoreDir (stDir store)) <> "'", "nova-nix would replace those paths as unregistered"]
          -- Each expression's relative path names the source directory
          -- under the root.
          evalIn store = evalNixIOStore (stDir store) root
          -- A store upstream's database manages, in a directory of its
          -- own under the root, with what the action plants at the path of
          -- 'heldEntry': that path, where it is on disk, the store's
          -- answer to an add of the entry, and whether the add made this
          -- store's database there.
          addedOver :: FilePath -> (FilePath -> IO ()) -> IO (StorePath, FilePath, Either StoreRefusal StorePath, Bool)
          addedOver dir plant = do
            let storeDir = StoreDir (root </> dir </> "nix" </> "store")
                dbDir = root </> dir </> "nix" </> "var" </> "nix" </> "db"
            heldPath <- either (fail . show) pure (Hash.makeSourcePath "tree" (sha256Digest (NAR.serialise heldEntry)) Set.empty)
            createDirectoryIfMissing True dbDir
            BS.writeFile (dbDir </> "db.sqlite") ""
            createDirectoryIfMissing True (unStoreDir storeDir)
            plant (storePathToFilePath storeDir heldPath)
            added <- withLocalStore testLogger (defaultBuildConfig storeDir) $ \ops -> soAddSourceTree ops "tree" Set.empty heldEntry
            madeDatabase <- Dir.doesPathExist (unStoreDir storeDir </> metaDirName)
            pure (heldPath, storePathToFilePath storeDir heldPath, added, madeDatabase)
          landsIn store value = case value of
            Right (VStr bytes _) | Right text <- TE.decodeUtf8' bytes -> Dir.doesPathExist (storeTextToFilePath (stDir store) text)
            _ -> pure False
      forceRemoveIfExists root
      createDirectoryIfMissing True (takeDirectory upstreamDb)
      BS.writeFile upstreamDb ""
      createDirectoryIfMissing True (root </> "source")
      BS.writeFile (root </> "source" </> "hello.txt") "hello"
      results <-
        sequence
          [ -- The realisation is given the cache: refused only where it
            -- builds, it would ask the cache about the output first.
            runTestM "a build, a check and a realisation refuse a store upstream's database manages before they ask a cache, and leave its tree" $
              withBinaryCache route $ \base requests ->
                withPlantedStore "store" $ \store config -> do
                  built <- buildDerivation config store buildDrv testDrvPath
                  checked <- checkNamed config store buildDrv testDrvPath ("out" :| [])
                  realised <- buildWithDeps config {bcCaches = [cache base]} store buildDrv testDrvPath
                  seen <- requests
                  treeKept <- kept store builtPath
                  pure $ case (built, checked, realised) of
                    (BuildFailure b 1, Left (Realise.BuildThrew c), BuildFailure r 1) | all (refuses store) [bytesText b, TE.decodeUtf8Lenient c, bytesText r], null seen, treeKept -> Pass
                    other -> Fail ("expected three refusals and no request, got: " <> T.pack (show (other, seen, treeKept))),
            -- Upstream's read-only store refuses to build, and a goal that
            -- cannot be built for throws, so the call ends with the refusal
            -- and no goal logs the failure of the input.
            runTestM "a read-only realisation that must build an input ends with the store's refusal, and logs no failure of the input" $
              withPlantedStore "store" $ \store config -> do
                let dir = stDir store
                    held = [(testDrvPath, buildDrv {drvEnv = Map.insert "allowSubstitutes" "" (drvEnv buildDrv)}), (dependentDrvPath, dependentDrv)]
                    release = mapM_ (Dir.removeFile . storePathToFilePath dir . fst) held
                errors <- newIORef []
                let logger = textLogger (\level message -> when (level == LevelError) (atomicModifyIORef' errors (\earlier -> (message : earlier, ())))) (const (pure ()))
                realised <-
                  ( do
                      mapM_ (\(path, drv) -> BS.writeFile (storePathToFilePath dir path) (toATerm drv)) held
                      withLocalStore logger config {bcSubstitution = RefuseSubstitution} $ \ops -> soBuild ops [(dependentDrvPath, Set.singleton "out")]
                  )
                    `finally` release
                logged <- readIORef errors
                pure $ case realised of
                  Left (RealisationStopped message 1) | refuses store (TE.decodeUtf8Lenient message), null logged -> Pass
                  other -> Fail ("expected the refusal alone, got: " <> T.pack (show (other, logged))),
            -- A reference query touches no store, so the narinfo is read;
            -- the fetch is refused before its request.
            runTestM "fetching a substitute refuses a store upstream's database manages before it asks for the NAR, and leaves its tree" $
              withBinaryCache route $ \base requests ->
                withPlantedStore "store" $ \store _ -> do
                  streamed <- offeredThenFetched defaultTransferPolicy (ioRetryEffects testLogger) store [cache base] substPath
                  unpacked <- Subst.unpackAndVerify store substPath narInfo nar pure
                  seen <- requests
                  treeKept <- kept store substPath
                  pure $ case (streamed, unpacked) of
                    (Subst.SubstError s, Subst.SubstError u) | refuses store s, refuses store u, seen == [narInfoTarget], treeKept -> Pass
                    other -> Fail ("expected two refusals and the narinfo request alone, got: " <> T.pack (show (other, seen, treeKept))),
            runTestM "restoring evaluation's sources refuses a store upstream's database manages" $
              withPlantedStore "store" $ \store _ -> do
                restored <- try (materializeEvalSources store Map.empty)
                pure $ case restored of
                  Left (err :: IOException) | refuses store (T.pack (ioeGetErrorString err)) -> Pass
                  other -> Fail ("expected the refusal, got: " <> T.pack (show other)),
            runTestM "an evaluation's store writes refuse a store upstream's database manages and write nothing, and one that writes nothing evaluates" $
              withPlantedStore "store" $ \store _ -> do
                before <- Dir.listDirectory (unStoreDir (stDir store))
                written <- mapM (evalIn store) evalWrites
                computed <- evalIn store writesNothing
                after <- Dir.listDirectory (unStoreDir (stDir store))
                pure $ case (written, computed) of
                  ([Left toFile, Left copied], Right (VStr _ _))
                    | refuses store toFile, refuses store copied, sort before == sort after -> Pass
                  other -> Fail ("expected two refusals and the derivation path, got: " <> T.pack (show (other, before, after))),
            -- Upstream keeps a store only in a directory named nix/store,
            -- so a store beside it is nova-nix's alone.
            runTestM "a sibling store under the same directory substitutes and builds over its leftovers" $
              withBinaryCache route $ \base requests ->
                withPlantedStore "nova-store" $ \store config -> do
                  restored <- try (materializeEvalSources store Map.empty) :: IO (Either IOException ())
                  substituted <- offeredThenFetched defaultTransferPolicy (ioRetryEffects testLogger) store [cache base] substPath
                  fetched <- case substituted of
                    Subst.SubstArrived _ -> Right <$> BS.readFile (storePathToFilePath (stDir store) substPath </> "data")
                    other -> pure (Left other)
                  built <- buildDerivation config store buildDrv testDrvPath
                  builtFile <- Dir.doesFileExist (storePathToFilePath (stDir store) builtPath)
                  seen <- requests
                  pure $ case (restored, fetched, built) of
                    (Right (), Right bytes, BuildSuccess _)
                      | bytes == cacheBytes, builtFile, seen == [narInfoTarget, narTarget] -> Pass
                    other -> Fail ("expected the sibling written, got: " <> T.pack (show (other, builtFile, seen))),
            -- An add is refused before the store is opened, so this store's
            -- database is never made where upstream's manages the paths.
            runTestM "adding a source tree refuses a store upstream's database manages before it opens the store" $ do
              let fresh = root </> "fresh"
                  freshDir = StoreDir (fresh </> "nix" </> "store")
              createDirectoryIfMissing True (fresh </> "nix" </> "var" </> "nix" </> "db")
              BS.writeFile (fresh </> "nix" </> "var" </> "nix" </> "db" </> "db.sqlite") ""
              added <- withLocalStore testLogger (defaultBuildConfig freshDir) $ \ops -> soAddSourceTree ops "tree" Set.empty (NAR.NarRegular False "x")
              madeDatabase <- Dir.doesPathExist (unStoreDir freshDir </> metaDirName)
              pure $ case added of
                Left (StoreRefusal [] reason) | "upstream Nix's database" `T.isInfixOf` reason, not madeDatabase -> Pass
                other -> Fail ("expected the refusal and no database, got: " <> T.pack (show (other, madeDatabase))),
            -- Rooting an out-link opens the store, so it is refused, as an
            -- add is, before the store is opened and anything is linked.
            -- A link that is there is upstream's to have rooted, so nothing
            -- is done for it.
            runTestM "rooting an out-link refuses a store upstream's database manages before it opens the store, and rooting one that is there leaves it alone" $ do
              let linked = root </> "linked"
                  linkedDir = StoreDir (linked </> "nix" </> "store")
                  link = linked </> "result"
              createDirectoryIfMissing True (linked </> "nix" </> "var" </> "nix" </> "db")
              BS.writeFile (linked </> "nix" </> "var" </> "nix" </> "db" </> "db.sqlite") ""
              (rooted, again) <- withLocalStore testLogger (defaultBuildConfig linkedDir) $ \ops -> (,) <$> soAddOutLinkRoot ops link substPath <*> soRootLinks ops [link]
              madeDatabase <- Dir.doesPathExist (unStoreDir linkedDir </> metaDirName)
              madeLink <- elem "result" <$> Dir.listDirectory linked
              pure $ case (rooted, again) of
                (Left reason, Right ()) | all (`T.isInfixOf` reason) ["upstream Nix's database", "so a root nova-nix records would keep none of those paths"], not madeDatabase, not madeLink -> Pass
                other -> Fail ("expected the refusal, no database and no link, got: " <> T.pack (show (other, madeDatabase, madeLink))),
            -- Such a store holds a tree when the tree at its path
            -- serialises to the NAR added, as a path upstream registered
            -- does, so the add answers its path, as an add passes over a
            -- valid path, and still opens nothing.
            runTestM "adding a source tree a store upstream's database manages holds already answers its path, opening nothing" $ do
              (heldPath, _, added, madeDatabase) <- addedOver "held" $ \dest -> do
                createDirectoryIfMissing True dest
                BS.writeFile (dest </> "a") "a\n"
                BS.writeFile (dest </> "b") "b\n"
              pure (assertEqual "answer and database" (Right heldPath, False) (added, madeDatabase)),
            -- A tree there that does not, planted or left partial, is
            -- refused rather than read as the copy, and left as it is.
            runTestM "adding a source tree refuses a planted or partial tree at its path in a store upstream's database manages, touching nothing" $ do
              (_, plantedDest, plantedAnswer, plantedDatabase) <- addedOver "planted" (`BS.writeFile` "garbage\n")
              (_, partialDest, partialAnswer, partialDatabase) <- addedOver "partial" $ \dest -> do
                createDirectoryIfMissing True dest
                BS.writeFile (dest </> "a") "a\n"
              plantedAfter <- BS.readFile plantedDest
              partialAfter <- Dir.listDirectory partialDest
              pure $ case (plantedAnswer, partialAnswer) of
                (Left (StoreRefusal [] plantedReason), Left (StoreRefusal [] partialReason))
                  | all ("upstream Nix's database" `T.isInfixOf`) [plantedReason, partialReason],
                    not plantedDatabase,
                    not partialDatabase,
                    plantedAfter == "garbage\n",
                    partialAfter == ["a"] ->
                      Pass
                other -> Fail ("expected both refused, left as they were, opening nothing, got: " <> T.pack (show (other, plantedDatabase, partialDatabase, plantedAfter, partialAfter))),
            runTestM "a sibling store under the same directory takes an evaluation's store writes" $
              withPlantedStore "nova-store" $ \store _ -> do
                written <- mapM (evalIn store) evalWrites
                landed <- mapM (landsIn store) written
                pure $ if and landed then Pass else Fail ("expected both writes in the sibling, got: " <> T.pack (show written))
          ]
      forceRemoveIfExists root
      pure results
  where
    upstreamBytes = "upstream's" :: BS.ByteString
    cacheBytes = "the cache's" :: BS.ByteString
    -- The tree a store upstream's database manages is asked to add.
    heldEntry = NAR.NarDirectory [("a", NAR.NarRegular False "a\n"), ("b", NAR.NarRegular False "b\n")]
    -- The two kinds of eval-time write: text the expression holds, and a
    -- tree copied from disk.
    evalWrites = ["builtins.toFile \"greeting\" \"hello\"", "builtins.path { path = ./source; name = \"source\"; }"]
    -- A derivation's store path, with a source coerced to its own store
    -- path on the way, which evaluation computes without writing either.
    writesNothing = "(derivation { name = \"greeting\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; src = ./source; }).drvPath"
    substHash = T.replicate 32 "w"
    substPath = StorePath substHash "upstream-hello"
    builtPath = StorePath (T.replicate 32 "x") "upstream-greeting"
    narInfoTarget = "/" <> TE.encodeUtf8 substHash <> ".narinfo"
    narTarget = "/nar/upstream-hello.nar"
    nar = NAR.serialise (NAR.NarDirectory [("data", NAR.NarRegular False cacheBytes)])
    signedNarInfo = do
      secretKey <- Signing.parseSecretKey sigTestKeyText
      publicKey <- Signing.toPublicKey secretKey
      let unsigned =
            NarInfo.NarInfo
              { NarInfo.niStorePath = "/nix/store/" <> substHash <> "-upstream-hello",
                NarInfo.niUrl = "nar/upstream-hello.nar",
                NarInfo.niCompression = "none",
                NarInfo.niFileHash = Nothing,
                NarInfo.niFileSize = Nothing,
                NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes nar),
                NarInfo.niNarSize = fromIntegral (BS.length nar),
                NarInfo.niReferences = [],
                NarInfo.niDeriver = Nothing,
                NarInfo.niSigs = [],
                NarInfo.niCA = Nothing
              }
      sig <- Signing.sign secretKey unsigned
      pure (Signing.renderPublicKey publicKey, unsigned {NarInfo.niSigs = [sig]})
    (builder, builderArgs)
      | SI.os == "mingw32" = ("cmd.exe", ["/c", "echo built>%out%"])
      | otherwise = ("/bin/sh", ["-c", "echo built > $out"])
    -- A derivation that needs 'buildDrv' built.
    dependentDrvPath = StorePath (T.replicate 32 "y") "upstream-dependent.drv"
    dependentDrv =
      buildDrv
        { drvOutputs = [DerivationOutput "out" (StorePath (T.replicate 32 "z") "upstream-dependent") "" ""],
          drvInputDrvs = Map.singleton testDrvPath ["out"],
          drvEnv = Map.insert "allowSubstitutes" "" (drvEnv buildDrv)
        }
    buildDrv =
      Derivation
        { drvOutputs = [DerivationOutput "out" builtPath "" ""],
          drvInputDrvs = Map.empty,
          drvInputSrcs = [],
          drvPlatform = currentPlatform,
          drvBuilder = builder,
          drvArgs = builderArgs,
          drvEnv = Map.singleton "name" "upstream-greeting"
        }

-- | The canonical form a registered path's metadata takes
-- ("Nix.Store.Metadata"): what one node needs, decided without the
-- filesystem, and the walk that makes the changes on disk.
testStoreMetadata :: IO [Bool]
testStoreMetadata = do
  putStrLn "store/metadata"
  sequence
    [ runTest "a file other users may read and write becomes 0444, and one its owner may execute 0555" $
        assertEqual "file" [SetPermissions readOnlyPermissions] (metadataChanges (node RegularNode 0o644))
          `andThen` assertEqual "executable" [SetPermissions executablePermissions] (metadataChanges (node RegularNode 0o744))
          `andThen` assertEqual "directory" [SetPermissions executablePermissions] (metadataChanges (node DirectoryNode 0o700)),
      runTest "the setuid, setgid and sticky bits are dropped" $
        assertEqual "setuid" [SetPermissions executablePermissions] (metadataChanges (node RegularNode 0o4755))
          `andThen` assertEqual "sticky" [SetPermissions executablePermissions] (metadataChanges (node DirectoryNode 0o1777)),
      runTest "a canonical node needs nothing, and a symlink's mode is never changed" $
        assertEqual "file" [] (metadataChanges (node RegularNode 0o444))
          `andThen` assertEqual "executable" [] (metadataChanges (node RegularNode 0o555))
          `andThen` assertEqual "symlink" [] (metadataChanges (node SymlinkNode 0o777)),
      runTest "a node with another time is given the store's, a symlink included" $
        assertEqual "file" [SetModificationTime] (metadataChanges (node RegularNode 0o444) {nmModificationTime = 0})
          `andThen` assertEqual "symlink" [SetModificationTime] (metadataChanges (node SymlinkNode 0o777) {nmModificationTime = 1700000000}),
      runTest "a node another user owns is taken over, after its mode and time" $
        assertEqual
          "owned by other"
          [SetPermissions readOnlyPermissions, SetModificationTime, TakeOwnership]
          (metadataChanges (node RegularNode 0o644) {nmModificationTime = 0, nmOwnership = OwnedByOther}),
      -- The law: canonicalizing a canonical node changes nothing, so the
      -- walk is idempotent and a second registration of a path leaves it
      -- as the first did.
      runTestM "once a node's changes are made it needs no more" $
        property $
          QC.forAll genNode $ \before ->
            metadataChanges (foldl' (flip applyChange) before (metadataChanges before)) QC.=== [],
      -- A NAR records a file as executable by its owner's execute bit, so
      -- keeping that bit keeps the path's NAR hash.
      runTestM "a canonical mode is 0444 or 0555 and keeps the owner's execute bit" $
        property $
          QC.forAll (QC.choose (0, 0o7777)) $ \perms ->
            let canonical = canonicalPermissions perms
             in QC.counterexample (show canonical) (canonical `elem` [readOnlyPermissions, executablePermissions])
                  QC..&&. (ownerExecutes canonical QC.=== ownerExecutes perms),
      runTestM "canonicalizeMetadata gives each file and directory upstream's mode and the store's time" $ do
        tmpBase <- getTemporaryDirectory
        let tree = tmpBase </> "nova-nix-test-canonical-tree"
        Dir.removePathForcibly tree
        createDirectoryIfMissing True (tree </> "sub")
        BS.writeFile (tree </> "data") "data"
        BS.writeFile (tree </> "run") "#!/bin/sh\n"
        ExecBit.markExecutable (tree </> "run")
        BS.writeFile (tree </> "sub" </> "inner") "inner"
        canonicalizeMetadata tree
        results <-
          traverse
            (uncurry canonicalAs)
            [ (executablePermissions, tree),
              (readOnlyPermissions, tree </> "data"),
              (executablePermissions, tree </> "run"),
              (executablePermissions, tree </> "sub"),
              (readOnlyPermissions, tree </> "sub" </> "inner")
            ]
        Dir.removePathForcibly tree
        pure (foldr andThen Pass results),
      -- A locked node takes no mode or time and cannot be removed.  The closed
      -- directory is opened before it is made canonical, which takes its lock
      -- off first.
      runTestM "a build's output with locked nodes on macOS is made canonical, and its nodes keep no flag" $
        if SI.os /= "darwin"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let tree = tmpBase </> "nova-nix-test-canonical-locked"
                closed = tree </> "closed"
                nodes =
                  [ (executablePermissions, tree),
                    (readOnlyPermissions, tree </> "data"),
                    (readOnlyPermissions, tree </> "hidden"),
                    (executablePermissions, closed),
                    (readOnlyPermissions, closed </> "inner")
                  ]
                link = tree </> "link"
                unlock = Proc.readProcessWithExitCode "/usr/bin/chflags" ["-R", "nouchg", tree] "" *> Dir.removePathForcibly tree
            _ <- unlock
            createDirectoryIfMissing True closed
            BS.writeFile (tree </> "data") "data"
            BS.writeFile (tree </> "hidden") "hidden"
            BS.writeFile (closed </> "inner") "inner"
            Dir.createFileLink "data" link
            Dir.setPermissions closed Dir.emptyPermissions
            Proc.callProcess "/usr/bin/chflags" ["hidden", tree </> "hidden"]
            -- The lock comes off whatever happens, so the tree can go.
            ( do
                Proc.callProcess "/usr/bin/chflags" ["-h", "uchg", tree </> "data", link, closed, tree]
                foreignNode <- canonicalizeOutput OwnedByInvoker tree
                canonical <- traverse (uncurry canonicalAs) nodes
                linkTime <- fmap nsModificationTime <$> nodeStatus link
                flags <- Proc.readProcess "/usr/bin/stat" ("-f" : "%Sf" : link : map snd nodes) ""
                pure $
                  assertEqual "a node of another user's" Nothing foreignNode
                    `andThen` foldr andThen Pass canonical
                    `andThen` assertEqual "the link's own time" (Just storeModificationTime) linkTime
                    `andThen` assertEqual "flags" (map (const "-") (link : map snd nodes)) (lines flags)
              )
              `finally` unlock,
      runTestM "a canonical tree moved within its volume is canonical there" $ do
        tmpBase <- getTemporaryDirectory
        let parent = tmpBase </> "nova-nix-test-move-parent"
        createDirectoryIfMissing True parent
        canonicalAfterMove (parent </> "moved") <* Dir.removePathForcibly parent,
      -- A rename cannot leave its volume, so this move is a copy.
      runTestM "a canonical tree moved to another volume is canonical there" $ do
        crosses <- isOnAnotherVolume sharedMemory
        if crosses
          then canonicalAfterMove (sharedMemory </> "nova-nix-test-moved")
          else Pass <$ putStrLn "  SKIP  this system has no second volume at a known place"
    ]
  where
    -- A volume of its own on Linux.
    sharedMemory = "/dev/shm"
    -- Whether a file cannot be renamed from the temporary directory to the
    -- directory given, which is there.
    isOnAnotherVolume directory = do
      tmpBase <- getTemporaryDirectory
      there <- doesDirectoryExist directory
      let probe = "nova-nix-test-volume-probe"
      BS.writeFile (tmpBase </> probe) ""
      renamed <- try (Dir.renameFile (tmpBase </> probe) (directory </> probe)) :: IO (Either IOException ())
      traverse_ (Dir.removePathForcibly . (</> probe)) [tmpBase, directory]
      pure (there && isLeft renamed)
    -- A canonical tree made in the temporary directory and moved to the path
    -- given: whether each node is canonical there, and nothing is left.
    canonicalAfterMove destination = do
      tmpBase <- getTemporaryDirectory
      let tree = tmpBase </> "nova-nix-test-move-canonical"
      traverse_ Dir.removePathForcibly [tree, destination]
      createDirectoryIfMissing True tree
      BS.writeFile (tree </> "data") "data"
      BS.writeFile (tree </> "run") "#!/bin/sh\n"
      ExecBit.markExecutable (tree </> "run")
      canonicalizeMetadata tree
      moveCanonical tree destination
      left <- Dir.doesPathExist tree
      nodes <-
        traverse
          (uncurry canonicalAs)
          [ (executablePermissions, destination),
            (readOnlyPermissions, destination </> "data"),
            (executablePermissions, destination </> "run")
          ]
      Dir.removePathForcibly destination
      pure (assertEqual "left where it was" False left `andThen` foldr andThen Pass nodes)
    node kind perms = NodeMetadata kind perms storeModificationTime OwnedByProcess
    genNode =
      NodeMetadata
        <$> QC.elements [RegularNode, DirectoryNode, SymlinkNode]
        <*> QC.choose (0, 0o7777)
        <*> QC.oneof [pure storeModificationTime, QC.arbitrary]
        <*> QC.elements [OwnedByProcess, OwnedByOther]
    -- What each change does to the node it is made to.
    applyChange change meta = case change of
      SetPermissions perms -> meta {nmPermissions = perms}
      SetModificationTime -> meta {nmModificationTime = storeModificationTime}
      TakeOwnership -> meta {nmOwnership = OwnedByProcess}
    ownerExecutes perms = perms .&. 0o100 /= 0
    property :: (QC.Testable prop) => prop -> IO TestResult
    property prop = do
      result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
      pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | The hash parts the scan's tests look for: two that share all but one
-- character, and one whose characters are all the same.
scannedHashParts :: [BS.ByteString]
scannedHashParts = ["0123456789abcdfghijklmnpqrsvwxyz", "123456789abcdfghijklmnpqrsvwxyz0", BS.replicate storePathHashLen 97]

-- | Pieces that make hash parts overlap, repeat, follow each other at once
-- and miss by one character, inside the alphabet and out of it.
hashPartPieces :: [BS.ByteString]
hashPartPieces = scannedHashParts <> ["0", "a", "z", "e", "/", "\0", "\xff", BS.replicate (storePathHashLen - 1) 97, "0123456789abcdef", BS.concat (replicate 3 "0123456789abcdfghijklmnpqrsvwxyz")]

-- | What a search finds in the chunks given.
searchedChunks :: [BS.ByteString] -> Set.Set BS.ByteString
searchedChunks = hashPartsFound . foldl' (searchHashParts (Map.fromList [(part, part) | part <- scannedHashParts])) newHashPartSearch

-- | The size of the chunks a NAR's files are read in.
narChunkBytes :: Int
narChunkBytes = 131072

-- | The flag that makes the test binary a process that searches a file for
-- references and says whether it held the file.
scanMemoryChildFlag :: String
scanMemoryChildFlag = "--scan-memory-child"

-- | The path the file given to 'scanMemoryChild' references.
scanMemoryDependency :: StorePath
scanMemoryDependency = StorePath (T.replicate storePathHashLen "a") "dep"

-- | Hash and search a file as a build's output is ('scanReferences'), and
-- compare the most memory the runtime has held with the file's size: a read
-- that held the file would have taken as much.  What came of it is a line
-- each on standard output, for the parent to compare.
scanMemoryChild :: FilePath -> IO ()
scanMemoryChild file = do
  size <- Dir.getFileSize file
  (_, narSize, refs) <- scanReferences processCaseHack [scanMemoryDependency] file
  putStrLn ("read to its end: " <> show (toInteger narSize > size))
  putStrLn ("references found: " <> show (refs == [scanMemoryDependency]))
  -- The runtime says what its peak is as of its last collection.
  performMajorGC
  peak <- max_mem_in_use_bytes <$> getRTSStats
  putStrLn ("memory held: " <> if toInteger peak < size then "less than the file's size" else show peak <> " bytes")

-- | A tree that holds hash parts, whole and in pieces, in its entries' names,
-- in its files, over the end of a chunk among them, and in its links, whose
-- targets end in one of those given; no links where none is given.
genNamingTree :: [BS.ByteString] -> QC.Gen NAR.NarEntry
genNamingTree targets = QC.oneof [file, directory (2 :: Int)]
  where
    node depth = QC.oneof ([file] <> [link | not (null targets)] <> [directory (depth - 1) | depth > 0])
    directory depth = do
      count <- QC.choose (0, 4)
      NAR.NarDirectory . Map.toAscList . Map.fromList <$> QC.vectorOf count ((,) <$> QC.elements names <*> node depth)
    -- Two names a volume may fold, and one that a longer run would make a
    -- hash part.
    names = namedByHashPart <> ["lib", "Lib", BS.replicate (storePathHashLen - 1) 97]
    link = NAR.NarSymlink . ("../" <>) <$> QC.elements targets
    file = NAR.NarRegular <$> QC.arbitrary <*> (BS.append <$> QC.oneof [pure BS.empty, padding] <*> pieces)
    padding = (`BS.replicate` 0) . (narChunkBytes -) <$> QC.choose (0, storePathHashLen)
    pieces = do
      count <- QC.choose (0, 4)
      BS.concat <$> QC.vectorOf count (QC.elements hashPartPieces)

-- | A name for each hash part the tests look for, and one for two at once.
namedByHashPart :: [BS.ByteString]
namedByHashPart = [part <> "-dep" | part <- "0123456789abcdfghijklmnpqrsvwxyz0" : scannedHashParts]

-- | All that can name a store path in a tree, each read by itself: its
-- entries' names, its links' targets and its files' bytes.
namingUnits :: FilePath -> IO [BS.ByteString]
namingUnits path =
  classifyWalkNode path >>= \case
    WalkSymlink -> pure . TE.encodeUtf8 . T.pack <$> Dir.getSymbolicLinkTarget path
    WalkDirectory -> do
      entries <- Dir.listDirectory path
      below <- traverse (namingUnits . (path </>)) entries
      pure (map (TE.encodeUtf8 . T.pack) entries <> concat below)
    WalkRegular -> pure <$> BS.readFile path
    WalkAbsent -> pure []

testStoreOps :: IO [Bool]
testStoreOps = do
  putStrLn "store/ops"
  withTempStore $ \store -> do
    let sd = stDir store
    sequence
      [ -- computeClosure emits references before referrers (deps-first):
        -- phase-2 narinfo publication then never announces a path whose
        -- references are not yet visible.  The dep is shared by both
        -- roots and must precede both.
        runTestM "computeClosure orders references first" $ do
          let dep = StorePath "llllllllllllllllllllllllllllllll" "cl-dep"
              p1 = StorePath "mmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmm" "cl-p1"
              p2 = StorePath "nnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnn" "cl-p2"
          registerPaths
            (stDB store)
            [ PathRegistration dep "sha256:cd" 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration p1 "sha256:c1" 2 Nothing [dep] NotUltimate Set.empty Nothing RegisteredNow,
              PathRegistration p2 "sha256:c2" 3 Nothing [dep] NotUltimate Set.empty Nothing RegisteredNow
            ]
          result <- computeClosure (localPushSource store) [p1, p2]
          pure (assertEqual "closure order" (Right [dep, p1, p2]) result),
        -- materializeEvalSources adoption is verified: a partial tree left
        -- at the destination by an interrupted restore must be cleared
        -- and restored again, never registered as-is.
        runTestM "materializeEvalSources restores over a mismatched tree" $ do
          tmpBase <- getTemporaryDirectory
          let srcDir = tmpBase </> "nova-nix-test-adopt-src"
          removeIfExists srcDir
          createDirectoryIfMissing True srcDir
          TIO.writeFile (srcDir </> "data.txt") "real content"
          entry <- NAR.serialiseFromPath srcDir
          case makeFixedOutputPath "nova-nix-test-adopt-src" "sha256" NarIngestion (sha256Digest (NAR.serialise entry)) of
            Left err -> pure (Fail ("test store path rejected: " <> T.pack (show err)))
            Right sp -> do
              let dest = storePathToFilePath (stDir store) sp
              -- Fake an interrupted earlier copy: wrong partial content.
              removeIfExists dest
              createDirectoryIfMissing True dest
              TIO.writeFile (dest </> "data.txt") "partial garbage"
              materializeEvalSources store (Map.fromList [(sp, T.pack srcDir)])
              adopted <- TIO.readFile (dest </> "data.txt")
              registered <- isValid store sp
              removeIfExists srcDir
              pure $
                if adopted == "real content" && registered
                  then Pass
                  else Fail ("expected re-copied content, got: " <> adopted),
        -- A tree that reproduces its address is adopted as it is on disk,
        -- which may be as a restore or an evaluation left it, before its
        -- metadata was made canonical.
        runTestM "materializeEvalSources makes an adopted tree's metadata canonical" $ do
          tmpBase <- getTemporaryDirectory
          let srcDir = tmpBase </> "nova-nix-test-adopt-canonical"
          Dir.removePathForcibly srcDir
          createDirectoryIfMissing True srcDir
          TIO.writeFile (srcDir </> "data.txt") "adopted content"
          entry <- NAR.serialiseFromPath srcDir
          case makeFixedOutputPath "nova-nix-test-adopt-canonical" "sha256" NarIngestion (sha256Digest (NAR.serialise entry)) of
            Left err -> pure (Fail ("test store path rejected: " <> T.pack (show err)))
            Right sp -> do
              let dest = storePathToFilePath (stDir store) sp
              forceRemoveIfExists dest
              createDirectoryIfMissing True dest
              TIO.writeFile (dest </> "data.txt") "adopted content"
              materializeEvalSources store (Map.fromList [(sp, T.pack srcDir)])
              registered <- isValid store sp
              results <- traverse (uncurry canonicalAs) [(executablePermissions, dest), (readOnlyPermissions, dest </> "data.txt")]
              Dir.removePathForcibly srcDir
              pure (assertEqual "registered" True registered `andThen` foldr andThen Pass results),
        -- Evaluation hashes a source well before the build driver
        -- restores it.  A source edited in between no longer reproduces
        -- the address evaluation gave it, so it is refused and nothing
        -- is left at the path, rather than its new bytes being sealed
        -- and registered under the old address.
        runTestM "materializeEvalSources refuses a source changed since evaluation" $ do
          tmpBase <- getTemporaryDirectory
          let srcDir = tmpBase </> "nova-nix-test-changed-src"
          removeIfExists srcDir
          createDirectoryIfMissing True srcDir
          TIO.writeFile (srcDir </> "data.txt") "evaluated content"
          entry <- NAR.serialiseFromPath srcDir
          case makeFixedOutputPath "nova-nix-test-changed-src" "sha256" NarIngestion (sha256Digest (NAR.serialise entry)) of
            Left err -> pure (Fail ("test store path rejected: " <> T.pack (show err)))
            Right sp -> do
              let dest = storePathToFilePath (stDir store) sp
              forceRemoveIfExists dest
              TIO.writeFile (srcDir </> "data.txt") "edited after evaluation"
              outcome <- try (materializeEvalSources store (Map.fromList [(sp, T.pack srcDir)]))
              registered <- isValid store sp
              leftBehind <- Dir.doesPathExist dest
              removeIfExists srcDir
              pure $ case outcome of
                Right () -> Fail "registered a source that changed after evaluation"
                Left (e :: IOException)
                  | not ("changed after evaluation hashed it" `T.isInfixOf` T.pack (ioeGetErrorString e)) ->
                      Fail ("unexpected refusal: " <> T.pack (show e))
                  | registered || leftBehind ->
                      Fail ("refused, but registered " <> T.pack (show registered) <> ", tree left " <> T.pack (show leftBehind))
                  | otherwise -> Pass,
        -- The registrar's half of the eval-write pair: content that does
        -- not re-derive its store path under the recorded scheme must be
        -- refused loudly, never registered valid under a hash its bytes
        -- do not have and then sealed read-only.
        runTestM "materializeEvalStoreWrites refuses content that does not reproduce its path" $ do
          let goodBytes = TE.encodeUtf8 "the full flat content"
          case makeFixedOutputPath "flat-verify" "sha256" FlatIngestion (sha256Digest goodBytes) of
            Left err -> pure (Fail ("test store path rejected: " <> T.pack (show err)))
            Right sp -> do
              let spText = storePathToText defaultStoreDir sp
                  dest = storePathToFilePath (stDir store) sp
              removeIfExists dest
              BS.writeFile dest (TE.encodeUtf8 "the full")
              outcome <- try (materializeEvalStoreWrites store (Map.fromList [(spText, ([], WriteFlat))]))
              stillInvalid <- not <$> isValid store sp
              removeIfExists dest
              pure $ case (outcome :: Either SomeException ()) of
                Left _ | stillInvalid -> Pass
                Left _ -> Fail "refused but registered anyway"
                Right () -> Fail "registered a truncated write as valid",
        runTestM "materializeEvalStoreWrites registers content that reproduces its path" $ do
          let goodBytes = TE.encodeUtf8 "registered text content"
              refs = []
          case makeTextPath "text-verify" (sha256Digest goodBytes) refs of
            Left err -> pure (Fail ("test store path rejected: " <> T.pack (show err)))
            Right sp -> do
              let spText = storePathToText defaultStoreDir sp
                  dest = storePathToFilePath (stDir store) sp
              removeIfExists dest
              BS.writeFile dest goodBytes
              materializeEvalStoreWrites store (Map.fromList [(spText, (refs, WriteText))])
              registered <- isValid store sp
              pure (assertEqual "registered" True registered),
        -- A tree that DOES reproduce its store path is adopted with its
        -- bytes as they are.  The source is deleted before the call:
        -- adoption never reads it, so a wrongful re-copy attempt throws and
        -- fails the test.
        runTestM "materializeEvalSources adopts a matching tree without copying it again" $ do
          tmpBase <- getTemporaryDirectory
          let srcDir = tmpBase </> "nova-nix-test-adopt-ok"
          removeIfExists srcDir
          createDirectoryIfMissing True srcDir
          TIO.writeFile (srcDir </> "data.txt") "same bytes"
          entry <- NAR.serialiseFromPath srcDir
          case makeFixedOutputPath "nova-nix-test-adopt-ok" "sha256" NarIngestion (sha256Digest (NAR.serialise entry)) of
            Left err -> pure (Fail ("test store path rejected: " <> T.pack (show err)))
            Right sp -> do
              let dest = storePathToFilePath (stDir store) sp
              removeIfExists dest
              createDirectoryIfMissing True dest
              TIO.writeFile (dest </> "data.txt") "same bytes"
              removeIfExists srcDir
              materializeEvalSources store (Map.fromList [(sp, T.pack srcDir)])
              registered <- isValid store sp
              pure (if registered then Pass else Fail "matching tree was not adopted and registered"),
        -- scanReferences finds the canonical /nix/store text eval injects
        -- into builder envs, independent of the platform store dir (the
        -- bare hash is the needle, matching upstream Nix).
        runTestM "scanReferences finds canonical ref" $ do
          tmpBase <- getTemporaryDirectory
          let scanDir = tmpBase </> "nova-nix-test-scan"
          removeIfExists scanDir
          createDirectoryIfMissing True scanDir
          let candidate = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "dep1"
              refString = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-dep1"
          BS.writeFile (scanDir </> "output.txt") (TE.encodeUtf8 (T.pack ("hello " <> refString <> " world")))
          (_, _, refs) <- scanReferences processCaseHack [candidate] scanDir
          removeIfExists scanDir
          pure $
            if candidate `elem` refs
              then Pass
              else Fail ("expected to find ref, got: " <> T.pack (show refs)),
        -- scanReferences finds a Windows-form embedding too
        runTestM "scanReferences finds windows-form ref" $ do
          tmpBase <- getTemporaryDirectory
          let scanDir = tmpBase </> "nova-nix-test-scan-win"
          removeIfExists scanDir
          createDirectoryIfMissing True scanDir
          let candidate = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "dep1"
              refString = "C:\\nix\\store\\aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-dep1"
          BS.writeFile (scanDir </> "output.txt") (TE.encodeUtf8 (T.pack ("exec " <> refString)))
          (_, _, refs) <- scanReferences processCaseHack [candidate] scanDir
          removeIfExists scanDir
          pure $
            if candidate `elem` refs
              then Pass
              else Fail ("expected to find ref, got: " <> T.pack (show refs)),
        -- scanReferences misses non-matching
        runTestM "scanReferences misses non-match" $ do
          tmpBase <- getTemporaryDirectory
          let scanDir = tmpBase </> "nova-nix-test-scan2"
          removeIfExists scanDir
          createDirectoryIfMissing True scanDir
          let candidate = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "dep1"
          BS.writeFile (scanDir </> "output.txt") "no store paths here"
          (_, _, refs) <- scanReferences processCaseHack [candidate] scanDir
          removeIfExists scanDir
          pure (assertEqual "no refs" [] refs),
        -- scanReferences ignores partial match
        runTestM "scanReferences ignores partial" $ do
          tmpBase <- getTemporaryDirectory
          let scanDir = tmpBase </> "nova-nix-test-scan3"
          removeIfExists scanDir
          createDirectoryIfMissing True scanDir
          let candidate = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "dep1"
              -- Only 20 chars of hash - should not match the 32-char needle
              partialRef = "/nix/store/aaaaaaaaaaaaaaaaaaaa"
          BS.writeFile (scanDir </> "output.txt") (TE.encodeUtf8 (T.pack partialRef))
          (_, _, refs) <- scanReferences processCaseHack [candidate] scanDir
          removeIfExists scanDir
          pure (assertEqual "no partial refs" [] refs),
        runTestM "a search finds the hash parts a search for each finds, however the bytes are cut" $ do
          let wanted bytes = Set.fromList (filter (`BS.isInfixOf` bytes) scannedHashParts)
              cutInto sizes bytes = case sizes of
                size : more | not (BS.null bytes) -> BS.take size bytes : cutInto more (BS.drop size bytes)
                _ -> [bytes]
          result <-
            QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
              QC.forAll (BS.concat <$> QC.resize 8 (QC.listOf (QC.elements hashPartPieces))) $ \bytes ->
                QC.forAll (QC.vectorOf (BS.length bytes) (QC.choose (1, storePathHashLen))) $ \sizes ->
                  Set.fromList (map searchedChunks (cutInto sizes bytes : [[BS.take cut bytes, BS.drop cut bytes] | cut <- [0 .. BS.length bytes]]))
                    QC.=== Set.singleton (wanted bytes)
          pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
        -- Every pair of cuts, so each hash part lies in one chunk, two and
        -- three.  The first two overlap in all but one character.
        runTest "hash parts at the start, at the end and over one another are found wherever two cuts fall" $
          let bytes = "0123456789abcdfghijklmnpqrsvwxyz0/" <> BS.replicate storePathHashLen 97
              chunksAt from to = [BS.take from bytes, BS.take (to - from) (BS.drop from bytes), BS.drop to bytes]
              missed = [(from, to) | from <- [0 .. BS.length bytes], to <- [from .. BS.length bytes], searchedChunks (chunksAt from to) /= Set.fromList scannedHashParts]
           in assertEqual "cuts that miss a hash part" [] missed,
        runTestM "one read of a tree gives its NAR's hash and size, and the references that each name, target and file holds" $ do
          tmpBase <- getTemporaryDirectory
          canLink <- symlinksAvailable
          let base = tmpBase </> "nova-nix-test-one-read"
              tree = base </> "tree"
              candidates = [StorePath (TE.decodeUtf8 part) "dep" | part <- scannedHashParts]
          forceRemoveIfExists base
          createDirectoryIfMissing True base
          sensitivity <- probeCaseSensitivity base
          let caseHack = volumeCaseHack sensitivity
              readOnce entry = QC.ioProperty $ do
                Dir.removePathForcibly tree
                unpacked <- unpackNarEntry sensitivity tree entry
                (narHash, narSize, refs) <- scanReferences caseHack candidates tree
                whole <- NAR.serialise <$> ExecBit.serialiseFromPath caseHack tree
                units <- namingUnits tree
                pure $
                  (unpacked, narHash, narSize, refs)
                    QC.=== (Right (), CHash.hashBytes whole, BS.length whole, [candidate | candidate <- candidates, any (TE.encodeUtf8 (spHash candidate) `BS.isInfixOf`) units])
          result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False, QC.maxSuccess = 50} (QC.forAll (genNamingTree (if canLink then namedByHashPart else [])) readOnce)
          forceRemoveIfExists base
          pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
        -- The runtime keeps one peak for the life of a process, so a child that
        -- does nothing else reads the file.
        runTestM "a file is hashed and searched in less memory than it has bytes" $ do
          tmpBase <- getTemporaryDirectory
          self <- getExecutablePath
          let file = tmpBase </> "nova-nix-test-unheld-file"
              -- 64 MiB, several times what a process that holds none of it takes.
              zeros = replicate 512 (BS.replicate narChunkBytes 0)
          Dir.removePathForcibly file
          BL.writeFile file (BL.fromChunks (zeros <> [TE.encodeUtf8 (spHash scanMemoryDependency)]))
          (code, out, err) <- Proc.readCreateProcessWithExitCode (Proc.proc self [scanMemoryChildFlag, file]) "" `finally` Dir.removePathForcibly file
          pure (assertEqual "what the child did" (ExitSuccess, unlines ["read to its end: True", "references found: True", "memory held: less than the file's size"], "") (code, out, err)),
        runTestM "rewriteBytes agrees with a substring replacement model" $ do
          result <-
            QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
              QC.forAll (QC.listOf (QC.elements [97, 98, 99])) $ \bytes ->
                let input = BS.pack bytes
                    model = T.replace "bc" "aa" (T.replace "ab" "cc" (TE.decodeUtf8 input))
                 in TE.decodeUtf8 (rewriteBytes [("ab", "cc"), ("bc", "aa")] input) QC.=== model
          pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
        runTest "rewriteBytes leaves bytes alone when nothing matches" $
          assertEqual "no match" "clean bytes" (rewriteBytes [("zz", "yy")] "clean bytes"),
        runTest "rewriteBytes ignores an empty needle" $
          assertEqual "empty needle" "bytes" (rewriteBytes [("", "x")] "bytes"),
        runTestM "rewriteStoreHashes reaches contents, entry names and read-only files" $ do
          tmpBase <- getTemporaryDirectory
          let dir = tmpBase </> "nova-nix-test-rewrite-tree"
          forceRemoveIfExists dir
          createDirectoryIfMissing True (dir </> "sub")
          BS.writeFile (dir </> "sub" </> "file") "path /nix/store/aaaa-dep/bin"
          BS.writeFile (dir </> "clean") "nothing here"
          BS.writeFile (dir </> "aaaa-named") "x"
          readOnly <- Dir.getPermissions (dir </> "sub" </> "file")
          Dir.setPermissions (dir </> "sub" </> "file") (Dir.setOwnerWritable False readOnly)
          rewriteStoreHashes [("aaaa", "bbbb")] dir
          contents <- BS.readFile (dir </> "sub" </> "file")
          stillReadOnly <- not . Dir.writable <$> Dir.getPermissions (dir </> "sub" </> "file")
          renamed <- Dir.doesFileExist (dir </> "bbbb-named")
          oldName <- Dir.doesFileExist (dir </> "aaaa-named")
          forceRemoveIfExists dir
          pure (assertEqual "rewrite" ("path /nix/store/bbbb-dep/bin", True, True, False) (contents, stillReadOnly, renamed, oldName)),
        runTestM "rewriteStoreHashes reaches a directory named for a hash" $ do
          tmpBase <- getTemporaryDirectory
          let dir = tmpBase </> "nova-nix-test-rewrite-named-dir"
          forceRemoveIfExists dir
          createDirectoryIfMissing True (dir </> "aaaa-sub")
          BS.writeFile (dir </> "aaaa-sub" </> "file") "see aaaa"
          rewriteStoreHashes [("aaaa", "bbbb")] dir
          contents <- BS.readFile (dir </> "bbbb-sub" </> "file")
          forceRemoveIfExists dir
          pure (assertEqual "nested contents" "see bbbb" contents),
        runTestM "rewriteStoreHashes refuses to overwrite an entry" $ do
          tmpBase <- getTemporaryDirectory
          let dir = tmpBase </> "nova-nix-test-rewrite-collision"
          forceRemoveIfExists dir
          createDirectoryIfMissing True dir
          BS.writeFile (dir </> "aaaa-x") "scratch"
          BS.writeFile (dir </> "bbbb-x") "final"
          outcome <- try (rewriteStoreHashes [("aaaa", "bbbb")] dir)
          survivor <- BS.readFile (dir </> "bbbb-x")
          forceRemoveIfExists dir
          pure $ case (outcome :: Either IOException (), survivor) of
            (Left _, "final") -> Pass
            other -> Fail (T.pack (show other)),
        runTestM "scanReferences finds a hash held only in an entry name" $ do
          tmpBase <- getTemporaryDirectory
          let dir = tmpBase </> "nova-nix-test-scan-entry-name"
              candidate = StorePath "cccccccccccccccccccccccccccccccc" "dep"
          forceRemoveIfExists dir
          createDirectoryIfMissing True (dir </> "share")
          BS.writeFile (dir </> "share" </> "cccccccccccccccccccccccccccccccc-dep") ""
          (_, _, refs) <- scanReferences processCaseHack [candidate] dir
          forceRemoveIfExists dir
          pure (assertEqual "entry name" [candidate] refs),
        -- A relative target: Windows normalises the separators of a rooted one.
        runTestM "rewriteStoreHashes rewrites a symlink target, in a read-only directory too" $ do
          canLink <- symlinksAvailable
          if not canLink
            then pure Pass
            else do
              tmpBase <- getTemporaryDirectory
              let dir = tmpBase </> "nova-nix-test-rewrite-link"
              forceRemoveIfExists dir
              createDirectoryIfMissing True (dir </> "sub")
              Dir.createFileLink "aaaa-dep" (dir </> "sub" </> "link")
              frozen <- Dir.getPermissions (dir </> "sub")
              Dir.setPermissions (dir </> "sub") (Dir.setOwnerWritable False frozen)
              outcome <- try (rewriteStoreHashes [("aaaa", "bbbb")] dir)
              target <- Dir.getSymbolicLinkTarget (dir </> "sub" </> "link")
              Dir.setPermissions (dir </> "sub") (Dir.setOwnerWritable True frozen)
              forceRemoveIfExists dir
              pure $ case outcome :: Either IOException () of
                Left err -> Fail (T.pack (show err))
                Right () -> assertEqual "link target" "bbbb-dep" target,
        -- addToStore moves dir + registers in DB
        runTestM "addToStore moves + registers" $ do
          tmpBase <- getTemporaryDirectory
          let srcDir = tmpBase </> "nova-nix-test-add-src"
          removeIfExists srcDir
          createDirectoryIfMissing True srcDir
          writeFile (srcDir </> "hello.txt") "hello world"
          let sp = StorePath "zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz" "addtest"
          addToStore store srcDir sp Nothing []
          valid <- isValid store sp
          exists <- pathExists store sp
          pure $
            if valid && exists
              then Pass
              else Fail ("valid=" <> T.pack (show valid) <> " exists=" <> T.pack (show exists)),
        -- addToStore sets read-only
        runTestM "addToStore sets read-only" $ do
          tmpBase <- getTemporaryDirectory
          let srcDir = tmpBase </> "nova-nix-test-add-ro"
          removeIfExists srcDir
          createDirectoryIfMissing True srcDir
          writeFile (srcDir </> "data.txt") "data"
          let sp = StorePath "yyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyy" "rotest"
          addToStore store srcDir sp Nothing []
          let destFile = storePathToFilePath sd sp </> "data.txt"
          perms <- getPermissions destFile
          pure $
            if not (writable perms)
              then Pass
              else Fail "expected read-only but file is writable",
        -- canonicalizeMetadata works on a plain directory
        runTestM "canonicalizeMetadata makes a directory and its file read-only" $ do
          tmpBase <- getTemporaryDirectory
          let roDir = tmpBase </> "nova-nix-test-readonly"
          removeIfExists roDir
          createDirectoryIfMissing True roDir
          writeFile (roDir </> "f.txt") "content"
          canonicalizeMetadata roDir
          dirPerms <- getPermissions roDir
          filePerms <- getPermissions (roDir </> "f.txt")
          -- Cleanup: restore writable so removeIfExists works
          Dir.setPermissions roDir (Dir.setOwnerWritable True dirPerms)
          Dir.setPermissions (roDir </> "f.txt") (Dir.setOwnerWritable True filePerms)
          removeIfExists roDir
          pure $
            if not (writable dirPerms) && not (writable filePerms)
              then Pass
              else
                Fail
                  ( "dir writable="
                      <> T.pack (show (writable dirPerms))
                      <> " file writable="
                      <> T.pack (show (writable filePerms))
                  ),
        runTestM "a registered path's files take upstream's modes and the store's time" $ do
          tmpBase <- getTemporaryDirectory
          let srcDir = tmpBase </> "nova-nix-test-add-canonical"
              sp = StorePath (T.replicate 32 "v") "canonical"
              dest = storePathToFilePath sd sp
          Dir.removePathForcibly srcDir
          createDirectoryIfMissing True srcDir
          BS.writeFile (srcDir </> "data") "data"
          BS.writeFile (srcDir </> "run") "#!/bin/sh\n"
          ExecBit.markExecutable (srcDir </> "run")
          addToStore store srcDir sp Nothing []
          results <-
            traverse
              (uncurry canonicalAs)
              [(executablePermissions, dest), (readOnlyPermissions, dest </> "data"), (executablePermissions, dest </> "run")]
          pure (foldr andThen Pass results),
        -- A .drv is a store object like any other, and the build driver
        -- writes the root's after the closure that already holds it.
        runTestM "a written .drv is read-only with the store's time, and writing it again keeps it" $ do
          let sp = StorePath (T.replicate 32 "u") "canonical.drv"
          writeDrv store simpleTestDrv sp
          writeDrv store simpleTestDrv sp
          contents <- BS.readFile (storePathToFilePath sd sp)
          sealed <- canonicalAs readOnlyPermissions (storePathToFilePath sd sp)
          pure (assertEqual "contents" (toATerm simpleTestDrv) contents `andThen` sealed),
        -- pathExists true after addToStore
        runTestM "pathExists after addToStore" $ do
          tmpBase <- getTemporaryDirectory
          let srcDir = tmpBase </> "nova-nix-test-exists"
          removeIfExists srcDir
          createDirectoryIfMissing True srcDir
          writeFile (srcDir </> "x.txt") "x"
          let sp = StorePath "wwwwwwwwwwwwwwwwwwwwwwwwwwwwwwww" "existstest"
          addToStore store srcDir sp Nothing []
          exists <- pathExists store sp
          pure (assertEqual "exists" True exists)
      ]

-- | A link or a file removed as an unlink removes it ('unlinkIfExists'):
-- nothing where nothing is, a file, a link to a file and a link to a
-- directory, and on Windows a junction, each as itself, what a link leads
-- to kept; and a directory that is no link, empty or holding a file,
-- refused and kept as it was.  The links need the privilege to make one,
-- which a junction on Windows does not.
testUnlinkIfExistsIO :: IO [Bool]
testUnlinkIfExistsIO = do
  putStrLn "store/unlink-if-exists"
  tmpBase <- getTemporaryDirectory
  canLink <- symlinksAvailable
  let root = tmpBase </> "nova-nix-test-unlink"
      target = root </> "target"
      at name = root </> name
      unlinking :: FilePath -> IO (Either IOException ())
      unlinking name = OP.encodeFS (at name) >>= try . unlinkIfExists
      kind name = classifyWalkNode (at name)
      removed name outcome = do
        left <- kind name
        pure (assertEqual "the unlink" (Right ()) outcome `andThen` assertEqual "what is at the name" WalkAbsent left)
      refused name outcome before = do
        left <- kind name
        pure $ case outcome of
          Left _ -> assertEqual "what is at the name" before left
          Right () -> Fail "the directory was removed"
      targetKept = do
        listed <- Dir.listDirectory target
        contents <- BS.readFile (target </> "kept")
        pure (assertEqual "what the link led to" (["kept"], "kept") (listed, contents))
      linkTests =
        [ runTestM "a link to a file is removed as the link, and the file stays" $ do
            Dir.createFileLink (target </> "kept") (at "file-link")
            outcome <- unlinking "file-link"
            gone <- removed "file-link" outcome
            kept <- targetKept
            pure (gone `andThen` kept),
          runTestM "a link to a directory is removed as the link, and the directory and what it holds stay" $ do
            Dir.createDirectoryLink target (at "directory-link")
            outcome <- unlinking "directory-link"
            gone <- removed "directory-link" outcome
            kept <- targetKept
            pure (gone `andThen` kept)
        ]
      junctionTests
        | SI.os /= "mingw32" = []
        | otherwise =
            [ runTestM "a junction is removed as the link, and the directory it leads to stays" $ do
                Proc.callCommand ("mklink /J \"" <> at "junction" <> "\" \"" <> target <> "\"")
                outcome <- unlinking "junction"
                gone <- removed "junction" outcome
                kept <- targetKept
                pure (gone `andThen` kept)
            ]
  bracket_
    (removeTree root *> createDirectoryIfMissing True target *> BS.writeFile (target </> "kept") "kept")
    (removeTree root)
    $ do
      plain <-
        sequence
          [ runTestM "nothing at the name is nothing to remove" $ do
              outcome <- unlinking "absent"
              removed "absent" outcome,
            runTestM "a file is removed" $ do
              BS.writeFile (at "file") "file"
              outcome <- unlinking "file"
              removed "file" outcome,
            runTestM "an empty directory is refused and stays" $ do
              createDirectoryIfMissing True (at "empty")
              outcome <- unlinking "empty"
              refused "empty" outcome WalkDirectory,
            runTestM "a directory holding a file is refused and stays as it was" $ do
              createDirectoryIfMissing True (at "full")
              BS.writeFile (at "full" </> "inside") "inside"
              outcome <- unlinking "full"
              verdict <- refused "full" outcome WalkDirectory
              inside <- BS.readFile (at "full" </> "inside")
              pure (verdict `andThen` assertEqual "its file" "inside" inside)
          ]
      linked <-
        if canLink
          then sequence linkTests
          else [] <$ putStrLn "  SKIP  links need Developer Mode or elevation on Windows"
      junctions <- sequence junctionTests
      pure (plain ++ linked ++ junctions)

-- | Store walks treat a symlink as a leaf.  Each fixture plants a link
-- the walk must not follow - out of the tree or back into it (a cycle) -
-- and asserts the walk neither reads nor mutates through the link, and
-- still terminates.
testSymlinkWalksIO :: IO [Bool]
testSymlinkWalksIO = do
  putStrLn "store/symlink-walks"
  canLink <- symlinksAvailable
  if not canLink
    then do
      putStrLn "  SKIP  cannot create symlinks here (Windows needs Developer Mode or elevation)"
      pure []
    else
      sequence
        [ -- A link out of the tree must not have the read-only bit or the
          -- store's time pushed through to its target.  The link's own
          -- time is the store's, which only lstat reads.
          runTestM "canonicalizeMetadata does not change link targets outside the tree" $ do
            tmpBase <- getTemporaryDirectory
            let base = tmpBase </> "nova-nix-test-ro-links"
                outside = base </> "outside"
                tree = base </> "tree"
                targets = [outside, outside </> "victim.txt"]
            Dir.removePathForcibly base
            createDirectoryIfMissing True outside
            createDirectoryIfMissing True tree
            BS.writeFile (outside </> "victim.txt") "victim"
            BS.writeFile (tree </> "inside.txt") "inside"
            Dir.createFileLink (outside </> "victim.txt") (tree </> "file-link")
            Dir.createDirectoryLink outside (tree </> "dir-link")
            targetsBefore <- traverse nodeStatus targets
            canonicalizeMetadata tree
            targetsAfter <- traverse nodeStatus targets
            linkTimes <- traverse (fmap (fmap nsModificationTime) . nodeStatus) [tree </> "file-link", tree </> "dir-link"]
            victimWritable <- writable <$> getPermissions (outside </> "victim.txt")
            insideWritable <- writable <$> getPermissions (tree </> "inside.txt")
            Dir.removePathForcibly base
            pure $
              assertEqual "targets' modes and times" targetsBefore targetsAfter
                `andThen` assertEqual "links' own times" (map (storeModificationTime <$) linkTimes) linkTimes
                `andThen` if victimWritable && not insideWritable
                  then Pass
                  else
                    Fail
                      ( "victim writable="
                          <> T.pack (show victimWritable)
                          <> " inside writable="
                          <> T.pack (show insideWritable)
                      ),
          -- A link cycle must not recurse the walk forever.
          runTestM "canonicalizeMetadata terminates on a link cycle" $ do
            tmpBase <- getTemporaryDirectory
            let tree = tmpBase </> "nova-nix-test-ro-cycle"
            Dir.removePathForcibly tree
            createDirectoryIfMissing True (tree </> "sub")
            BS.writeFile (tree </> "sub" </> "f.txt") "f"
            Dir.createDirectoryLink tree (tree </> "sub" </> "loop")
            outcome <- timeout walkWatchdogMicros (canonicalizeMetadata tree)
            marked <- writable <$> getPermissions (tree </> "sub" </> "f.txt")
            Dir.removePathForcibly tree
            pure $ case outcome of
              Nothing -> Fail "walk did not terminate on a link cycle"
              Just ()
                | marked -> Fail "regular file next to the cycle link was not marked read-only"
                | otherwise -> Pass,
          -- The reference scan reads a link's TARGET STRING (the NAR
          -- carries it) and never the bytes behind the link.
          runTestM "scanReferences scans link targets, not linked bytes" $ do
            tmpBase <- getTemporaryDirectory
            let base = tmpBase </> "nova-nix-test-scan-links"
                outside = base </> "outside"
                scanDir = base </> "tree"
                inTargetHash = T.replicate 32 "a"
                outsideHash = T.replicate 32 "b"
                inTarget = StorePath inTargetHash "dep1"
                outsideOnly = StorePath outsideHash "dep2"
            Dir.removePathForcibly base
            createDirectoryIfMissing True outside
            createDirectoryIfMissing True scanDir
            -- outsideOnly's hash exists only in file bytes OUTSIDE the
            -- tree, reachable through a link; inTarget's exists only in
            -- a link's target string.
            BS.writeFile
              (outside </> "secret.txt")
              (TE.encodeUtf8 ("/nix/store/" <> outsideHash <> "-dep2"))
            Dir.createFileLink (outside </> "secret.txt") (scanDir </> "spy-link")
            Dir.createFileLink
              ("/nix/store/" <> T.unpack inTargetHash <> "-dep1/bin/tool")
              (scanDir </> "dep-link")
            Dir.createDirectoryLink scanDir (scanDir </> "loop")
            found <- timeout walkWatchdogMicros (scanReferences processCaseHack [inTarget, outsideOnly] scanDir)
            Dir.removePathForcibly base
            pure $ case found of
              Nothing -> Fail "scan did not terminate on a link cycle"
              Just (_, _, refs) -> assertEqual "scanned refs" [inTarget] refs,
          -- copyPathInto replicates every link kind, so the NAR bytes -
          -- and the hash a cache signs - are identical whether an output
          -- was renamed or copied across volumes.
          runTestM "copyPathInto replicates links and preserves NAR bytes" $ do
            tmpBase <- getTemporaryDirectory
            let base = tmpBase </> "nova-nix-test-copy-links"
                src = base </> "src"
                dest = base </> "dest"
            Dir.removePathForcibly base
            createDirectoryIfMissing True (src </> "subdir")
            BS.writeFile (src </> "file.txt") "payload"
            BS.writeFile (src </> "subdir" </> "inner.txt") "inner"
            Dir.createFileLink "file.txt" (src </> "rel-link")
            Dir.createDirectoryLink "subdir" (src </> "dir-link")
            Dir.createFileLink "missing.txt" (src </> "dangling")
            copyPathInto src dest
            relIsLink <- Dir.pathIsSymbolicLink (dest </> "rel-link")
            relTarget <- Dir.getSymbolicLinkTarget (dest </> "rel-link")
            dirIsLink <- Dir.pathIsSymbolicLink (dest </> "dir-link")
            danglingIsLink <- Dir.pathIsSymbolicLink (dest </> "dangling")
            srcNarHash <- CHash.formatNixHash . CHash.hashBytes . NAR.serialise <$> NAR.serialiseFromPath src
            destNarHash <- CHash.formatNixHash . CHash.hashBytes . NAR.serialise <$> NAR.serialiseFromPath dest
            Dir.removePathForcibly base
            pure $
              if relIsLink && dirIsLink && danglingIsLink && relTarget == "file.txt"
                then assertEqual "copied NAR hash" srcNarHash destNarHash
                else
                  Fail
                    ( "rel-link/dir-link/dangling as links: "
                        <> T.pack (show (relIsLink, dirIsLink, danglingIsLink))
                        <> ", rel target: "
                        <> T.pack (show relTarget)
                    )
        ]

-- | Pure ordering for the store's symlink second pass: each link
-- follows the pending links its target resolves at or through, and
-- cycle members fall out at the end in input order.
testLinkOrdering :: IO [Bool]
testLinkOrdering = do
  putStrLn "store/link-ordering"
  let root = "out"
      -- The fixtures are ASCII: one path unit per character, both ways,
      -- on every platform.
      fromOsPath = map OP.toChar . OP.unpack
      orderedLinks pending = map (fromOsPath . fst) (orderLinks [(asciiPath link, asciiPath target) | (link, target) <- pending])
  sequence
    [ runTest "chain orders targets first" $
        let pending = [(root </> "l1", "l2"), (root </> "l2", "l3"), (root </> "l3", "real")]
         in assertEqual
              "chain"
              [root </> "l3", root </> "l2", root </> "l1"]
              (orderedLinks pending),
      runTest "already-ordered chain is stable" $
        let pending = [(root </> "l3", "real"), (root </> "l2", "l3"), (root </> "l1", "l2")]
         in assertEqual
              "stable"
              [root </> "l3", root </> "l2", root </> "l1"]
              (orderedLinks pending),
      runTest "link through a linked directory follows it" $
        let pending = [(root </> "a", "dirlink/x"), (root </> "dirlink", "realdir")]
         in assertEqual
              "through-dir"
              [root </> "dirlink", root </> "a"]
              (orderedLinks pending),
      runTest "parent-relative target orders after its link" $
        let pending = [(root </> "sub" </> "l", "../other"), (root </> "other", "real")]
         in assertEqual
              "dotdot"
              [root </> "other", root </> "sub" </> "l"]
              (orderedLinks pending),
      runTest "cycle members keep input order at the end" $
        let pending = [(root </> "a", "b"), (root </> "b", "a"), (root </> "c", "real")]
         in assertEqual
              "cycle"
              [root </> "c", root </> "a", root </> "b"]
              (orderedLinks pending),
      runTest "self-target link survives to the fallback" $
        assertEqual
          "self"
          [root </> "x"]
          (orderedLinks [(root </> "x", "x")]),
      runTestM "long chain orders in linear time" $ do
        -- 20000 links each targeting the next: the ready-set rounds
        -- this replaced were quadratic here.
        let chain =
              [ (root </> ("l" <> show i), "l" <> show (i + 1))
              | i <- [1 :: Int .. 20000]
              ]
                ++ [(root </> "l20001", "real")]
            complete = length (orderedLinks chain) == length chain
        outcome <- timeout walkWatchdogMicros (evaluate complete)
        pure $ case outcome of
          Just True -> Pass
          Just False -> Fail "ordering dropped links"
          Nothing -> Fail "ordering did not return promptly"
    ]

-- ---------------------------------------------------------------------------
-- Tests: store-path name validation at write sinks
-- ---------------------------------------------------------------------------

-- | Name validation at write sinks: the store-path name rules hold
-- at path CONSTRUCTION, not only at parse.  Derivation names, output names, and
-- fetchurl basenames reject exactly what the parse boundary rejects,
-- before any write path is built from them - so a name with an interior
-- @..@, which the parse boundary accepts, is valid at a sink too.
testStoreNameSinks :: IO [Bool]
testStoreNameSinks = do
  putStrLn "store/name-sinks"
  let drvWith nameLit =
        "(derivation { name = " <> nameLit <> "; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }).drvPath"
      drvOutPath nameLit =
        "(derivation { name = " <> nameLit <> "; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }).outPath"
      drvWithOutputs outsLit =
        "(derivation { name = \"p\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; outputs = " <> outsLit <> "; }).drvPath"
      failsWith label source needle = case evalNix source of
        Left err
          | parseErrorTag `T.isPrefixOf` err -> Fail (label <> ": did not parse: " <> err)
          | needle `T.isInfixOf` err -> Pass
          | otherwise -> Fail (label <> ": wrong error: " <> err)
        Right val -> Fail (label <> ": expected an eval error, got " <> T.pack (show val))
      succeedsWithSuffix label source suffix = case evalNix source of
        Left err -> Fail (label <> ": unexpected error: " <> err)
        Right (VStr s _) ->
          if TE.encodeUtf8 suffix `BS.isSuffixOf` s
            then Pass
            else Fail (label <> ": expected suffix " <> suffix <> ", got " <> bytesText s)
        Right other -> Fail (label <> ": expected VStr, got " <> T.pack (show other))
      -- Upstream's BadStorePath text in full for a name refused where its
      -- path is built from a derivation's hashes, the hash part held only
      -- to the nix-base32 shape.
      refusedConstructing label source name reason = case evalNix source of
        Left err
          | Just rest <- T.stripPrefix "path '" err,
            (hashPart, afterHash) <- T.splitAt storePathHashLen rest,
            Just _ <- parseStorePathBaseName (hashPart <> "-x"),
            afterHash == "-" <> name <> "' is not a valid store path: name '" <> name <> "' " <> reason ->
              Pass
          | otherwise -> Fail (label <> ": wrong error: " <> err)
        Right val -> Fail (label <> ": expected an eval error, got " <> T.pack (show val))
      drvNamedWithOutputs nameText outsLit =
        "(derivation { name = \"" <> nameText <> "\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; outputs = " <> outsLit <> "; }).drvPath"
      longest = T.replicate 211 "a"
      nearlyLongest = T.replicate 208 "a"
  sequence
    [ runTest "derivation name with a space is rejected" $
        failsWith "name-space" (drvWith "\"a b\"") "invalid derivation name",
      runTest "derivation name with a slash is rejected" $
        failsWith "name-slash" (drvWith "\"a/b\"") "invalid derivation name",
      runTest "derivation name with a backslash is rejected" $
        failsWith "name-backslash" (drvWith "\"a\\\\b\"") "invalid derivation name",
      runTest "derivation name with a drive colon is rejected" $
        failsWith "name-colon" (drvWith "\"C:x\"") "invalid derivation name",
      runTest "empty derivation name is rejected" $
        failsWith "name-empty" (drvWith "\"\"") "name must not be empty",
      runTest "212-character derivation name is rejected" $
        failsWith "name-long" (drvWith ("\"" <> T.replicate 212 "a" <> "\"")) "must be no longer than 211 characters",
      runTest "derivation name '..' is rejected" $
        failsWith "name-dotdot" (drvWith "\"..\"") "name '..' is not valid",
      runTest "derivation name '.-x' is rejected" $
        failsWith "name-dotdash" (drvWith "\".-x\"") "dash-separated component",
      runTest "dotfile derivation name stays valid" $
        succeedsWithSuffix "name-dotfile" (drvWith "\".foo-1.0\"") "-.foo-1.0.drv",
      runTest "interior '..' in a derivation name stays valid" $
        succeedsWithSuffix "name-interior-dots" (drvOutPath "\"x..y\"") "-x..y",
      runTest "derivation output name with a traversal is rejected" $
        failsWith "out-traversal" (drvWithOutputs "[ \"out\" \"../x\" ]") "invalid derivation output name",
      runTest "derivation output name with a colon is rejected" $
        failsWith "out-colon" (drvWithOutputs "[ \"a:b\" ]") "invalid derivation output name",
      -- Upstream's derivationStrict refuses these in its outputs loop: the
      -- result set already has a drvPath attribute, and a repeat would
      -- collide there too.
      runTest "derivation output named drvPath is rejected" $
        failsWith "out-drvpath" (drvWithOutputs "[ \"drvPath\" ]") "invalid derivation output name 'drvPath'",
      runTest "repeated derivation output name is rejected" $
        failsWith "out-duplicate" (drvWithOutputs "[ \"out\" \"out\" ]") "duplicate derivation output 'out'",
      -- The wrapper never calls derivationStrict with an empty list (its
      -- builtins.head fails on the empty list of outputs first), so the
      -- primop is called directly.
      runTest "empty derivation output list is rejected" $
        failsWith
          "out-empty"
          "derivationStrict { name = \"p\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; outputs = [ ]; }"
          "derivation cannot have an empty set of outputs",
      -- Both fields clean on their own, only the COMPOSED drvName-output
      -- crosses the length cap: the construction-side check catches what
      -- the field-level checks cannot.
      runTest "composed name-output past the length cap is rejected" $
        refusedConstructing
          "composed-long"
          (drvNamedWithOutputs nearlyLongest "[ \"dev\" ]")
          (nearlyLongest <> "-dev")
          "must be no longer than 211 characters",
      -- Upstream builds the output paths over its sorted output set, so
      -- of two names past the cap the first by name is the one refused.
      runTest "of two outputs past the length cap the first by name is refused" $
        refusedConstructing
          "composed-order"
          (drvNamedWithOutputs nearlyLongest "[ \"out\" \"zzz\" \"dev\" ]")
          (nearlyLongest <> "-dev")
          "must be no longer than 211 characters",
      runTest "a name whose .drv name is past the length cap is refused" $
        refusedConstructing
          "drv-long"
          (drvNamedWithOutputs longest "[ \"out\" ]")
          (longest <> ".drv")
          "must be no longer than 211 characters",
      -- fetchurl derives the store name from the URL alone, so a bad
      -- basename fails BEFORE the download: under PureEval a reachable
      -- download would surface as "builtins.fetchurl: not available" instead.
      runTest "fetchurl rejects a backslash basename before fetching" $
        failsWith "fetchurl-backslash" "builtins.fetchurl \"http://e/a\\\\b\"" "invalid store path name",
      runTest "fetchurl rejects a dot-segment basename before fetching" $
        failsWith "fetchurl-dotdot" "builtins.fetchurl \"http://e/..\"" "invalid store path name"
    ]

-- | Which entry names and link targets each host's rules admit
-- ("Nix.Store.EntryName").  The decision is pure, so every host's answer
-- is checked on any host: the grammar's refusals hold everywhere, POSIX
-- holds every other name as bytes, macOS needs UTF-8 without a
-- noncharacter, and Windows refuses what Win32 reserves or rewrites.
testNarNameSafety :: IO [Bool]
testNarNameSafety = do
  putStrLn "store/entry-name-rules"
  let admitted rules names = [(name, admits rules name) | name <- names]
      admits rules name = either (const False) (const True) (checkEntryName rules name)
      allAdmit rules names = assertEqual (T.pack (show rules) <> " verdicts") [(name, True) | name <- names] (admitted rules names)
      allRefuse rules names = assertEqual (T.pack (show rules) <> " verdicts") [(name, False) | name <- names] (admitted rules names)
      everyHost = [PosixNames, DarwinNames, WindowsNames]
      grammarRefused = ["", ".", "..", "a/b", "/", "a\NULb"]
      posixOnlyNames = [name | (name, _) <- posixOnlyEntries]
      notUtf8 = ["caf\xE9", "\xFF", "\xC0\xAF", "\xED\xA0\x80", "\xF4\x90\x80\x80"]
      noncharacters = ["n\xEF\xB7\x90", "n\xEF\xB7\xAF", "n\xEF\xBF\xBE", "n\xEF\xBF\xBF", "n\xF0\x9F\xBF\xBE", "n\xF4\x8F\xBF\xBF"]
  sequence
    [ runTest "the grammar's refusals hold on every host" $
        foldr (keepFirstFail . (`allRefuse` grammarRefused)) Pass everyHost,
      runTest "POSIX holds every other name as its bytes" $
        allAdmit PosixNames (posixOnlyNames <> notUtf8 <> noncharacters <> ["caf\xC3\xA9", "a\x7F"]),
      runTest "macOS holds a name upstream restores there" $
        allAdmit DarwinNames (posixOnlyNames <> ["caf\xC3\xA9", "n\xEE\x80\x80", "n\xEF\xBF\xBD", "n\xEF\xBB\xBF"]),
      runTest "macOS refuses a name that is not UTF-8 or holds a noncharacter" $
        allRefuse DarwinNames (notUtf8 <> noncharacters),
      runTest "Windows refuses device names, trailing dots and spaces, and reserved characters" $
        allRefuse
          WindowsNames
          ( filter (not . BS.isPrefixOf "link-") posixOnlyNames
              <> ["nul.txt", "Nul .txt", "COM0.log", "com3", "lpt9", "COM\xC2\xB2", "COM\xC2\xB3", "C:evil", "a*b", "a?b", "a<b", "a>b", "a|b", "ctl\x1F"]
          ),
      runTest "Windows refuses a name with no UTF-16 form" $
        allRefuse WindowsNames notUtf8,
      runTest "Windows holds ordinary and near-miss names" $
        allAdmit
          WindowsNames
          ["a", ".hidden", "a.b", "a b", " a", "com10", "COM", "NULx", "xNUL.txt", "caf\xC3\xA9", "LPT\xE2\x81\xB9", "a~b", "a\x7F", "n\xEF\xBF\xBE"],
      runTest "a refusal names the entry and the reason" $
        assertEqual
          "refusals"
          [ Left "NAR directory entry name 'aux.c' is a Windows device name",
            Left "NAR directory entry name 'x.' ends in a dot or a space, which Windows strips",
            Left "NAR directory entry name 'a:b' holds a character Windows does not allow in a name",
            Left "NAR directory entry name \"caf\\233\" is not valid UTF-8, which a macOS filesystem cannot hold",
            Left "unsafe NAR directory entry name: \"a/b\""
          ]
          [ checkEntryName WindowsNames "aux.c",
            checkEntryName WindowsNames "x.",
            checkEntryName WindowsNames "a:b",
            checkEntryName DarwinNames "caf\xE9",
            checkEntryName PosixNames "a/b"
          ],
      runTest "a link target is bytes on POSIX and macOS and UTF-16 on Windows" $
        assertEqual
          "target verdicts"
          [Right (), Right (), Left "NAR symlink target \"caf\\233\" is not valid UTF-8, so it has no UTF-16 form for Windows", Right ()]
          [ checkLinkTarget PosixNames "caf\xE9",
            checkLinkTarget DarwinNames "caf\xE9",
            checkLinkTarget WindowsNames "caf\xE9",
            checkLinkTarget WindowsNames "../a b/c:d"
          ],
      -- The Windows rules check a name's bytes, where
      -- 'legacyTextNameSafety' reads it as text; on every name both can
      -- judge (UTF-8 without a character the text check lets through and
      -- Windows refuses at the create) they must agree.
      runTestM "the Windows rules refuse what the text check they replace refused" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False, QC.maxSuccess = 5000} $
            QC.forAll genDeviceLikeName $ \name ->
              either (const False) (const True) (checkEntryName WindowsNames (TE.encodeUtf8 name))
                QC.=== legacyTextNameSafety name
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
    ]
  where
    keepFirstFail Pass acc = acc
    keepFirstFail failure _ = failure

-- | The text-form name check, verbatim, as the oracle the Windows rules'
-- byte-form port is tested against.
legacyTextNameSafety :: Text -> Bool
legacyTextNameSafety name =
  not (T.null name)
    && name /= ".."
    && name /= "."
    && not (T.any escapesTree name)
    && not (trailingRewritten name)
    && not (reservedDeviceStem name)
  where
    escapesTree c = c == '/' || c == '\\' || c == ':' || c == '\0'
    trailingRewritten n = case T.unsnoc n of
      Just (_, end) -> end == '.' || end == ' '
      Nothing -> False
    reservedDeviceStem n =
      let stem = T.toUpper (T.dropWhileEnd (== ' ') (T.takeWhile (/= '.') n))
       in stem == "CON"
            || stem == "PRN"
            || stem == "AUX"
            || stem == "NUL"
            || numberedDeviceStem stem
    numberedDeviceStem stem = case T.unpack stem of
      [a, b, c, digit] -> ([a, b, c] == "COM" || [a, b, c] == "LPT") && deviceDigit digit
      _ -> False
    deviceDigit c = isDigit c || c == '\185' || c == '\178' || c == '\179'

-- | Names shaped like a Windows device: a stem in mixed case or a near
-- miss, then a digit (plain, superscript, or a superscript nine that is
-- not a device digit), spaces, and nothing, an extension, or more
-- pieces, among them separators, dots and letters whose uppercase is
-- longer than themselves.  About one name in twenty is refused by the
-- device rule alone.
genDeviceLikeName :: QC.Gen Text
genDeviceLikeName = do
  stem <- QC.elements ["con", "CON", "Prn", "aux", "AUX", "nul", "NuL", "com", "COM", "lpt", "LpT", "x", "\305", "\329"]
  digit <- QC.elements ["", "0", "1", "9", "10", "\185", "\178", "\179", "\8313", "\233"]
  spaces <- QC.elements ["", " ", "  "]
  rest <- QC.frequency [(3, pure ""), (3, ("." <>) <$> pieces), (2, pieces)]
  pure (stem <> digit <> spaces <> rest)
  where
    pieces =
      T.concat
        <$> QC.resize 4 (QC.listOf (QC.elements [".", "..", " ", "x", "txt", "\233", "\223", "\64256", ":", "\\", "/", "\NUL", "con", "1"]))

-- | IO-evaluator write sinks reject an invalid name BEFORE any write:
-- every case here errors out against a scratch dir with no store traffic,
-- in upstream's BadStorePath words, naming the path the write would have
-- had.  The hash parts are computed apart from nova-nix, from the NAR and
-- store-path formats, and the first two are what nix-instantiate 2.24.9
-- prints.  The fixtures are written as bytes, so their NARs, and so the
-- hash parts, are the same on every host.
testStoreNameSinksIO :: IO [Bool]
testStoreNameSinksIO = do
  putStrLn "store/name-sinks-io"
  tmpBase <- getTemporaryDirectory
  let testDir = tmpBase </> "nova-nix-test-name-sinks"
      refusedAs label source expected = runTestM label (assertEvalErrorIO testDir label source expected)
  bracket_
    ( do
        createDirectoryIfMissing True (testDir </> "tree")
        BS.writeFile (testDir </> "tree" </> "f.txt") "payload\n"
        BS.writeFile (testDir </> "sp ace") "payload\n"
    )
    ( do
        exists <- doesDirectoryExist testDir
        when exists (removeDirectoryRecursive testDir)
    )
    $ sequence
      [ refusedAs
          "toFile rejects a name with a space"
          "builtins.toFile \"a b\" \"x\""
          "path 'dm85kbl5cy82j2dzvy1874s14y3salv3-a b' is not a valid store path: name 'a b' contains illegal character ' '",
        refusedAs
          "toFile rejects an empty name"
          "builtins.toFile \"\" \"x\""
          "path '9r1mh2rc3s3i33vpdw86kqqyvy9i1y4w-' is not a valid store path: name must not be empty",
        refusedAs
          "toFile rejects a stream-colon name"
          "builtins.toFile \"a:b\" \"x\""
          "path '2gs912wpmbp0agwviqp9ymw7ljxlsla0-a:b' is not a valid store path: name 'a:b' contains illegal character ':'",
        refusedAs
          "toFile rejects a dot-segment name"
          "builtins.toFile \"..\" \"x\""
          "path 'hv29bhyiqgqrrvfwnrc9gg9g9cw83k4b-..' is not a valid store path: name '..' is not valid",
        -- A copy's name is refused once the tree is hashed, so its hash
        -- part is that of the tree's NAR.
        refusedAs
          "path rejects a traversal name override"
          "builtins.path { path = ./tree; name = \"../../evil\"; }"
          "path '7gzygjfd61wpybnrahsdpkpa1qhcgx55-../../evil' is not a valid store path: name '../../evil' contains illegal character '/'",
        refusedAs
          "path with a filter rejects a drive-prefixed name"
          "builtins.path { path = ./tree; name = \"C:evil\"; filter = (_: _: true); }"
          "path 'la26d723gkznrdzhaxknqp0mi025ibi7-C:evil' is not a valid store path: name 'C:evil' contains illegal character ':'",
        -- A pinned copy's name is refused under the pin, before the pin
        -- is checked against the tree (which it does not match).
        refusedAs
          "a pinned path's name is refused under the pinned hash"
          ("builtins.path { path = ./tree; name = \"a b\"; sha256 = \"" <> T.replicate 64 "0" <> "\"; }")
          "path 'mrlc43by4xlm6cr8163bcqrr712bh2k2-a b' is not a valid store path: name 'a b' contains illegal character ' '",
        -- Every argument is forced before the pinned path is built.
        refusedAs
          "a pinned path forces its filter before refusing its name"
          ("builtins.path { path = ./tree; name = \"a b\"; sha256 = \"" <> T.replicate 64 "0" <> "\"; filter = throw \"filter forced\"; }")
          "filter forced",
        refusedAs
          "source coercion rejects a basename outside the name rules"
          "\"${./. + \"/sp ace\"}\""
          "path 'pj9xmn69xsrk8nlx6xsljb0bmsydj4dr-sp ace' is not a valid store path: name 'sp ace' contains illegal character ' '"
      ]
