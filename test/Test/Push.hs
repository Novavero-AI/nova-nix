{-# LANGUAGE TupleSections #-}

-- | Tests of pushing to a binary cache.
module Test.Push
  ( testPushPure,
    testPushClosureIO,
    testPushSource,
    testPushMultipart,
    testPushServer,
    testPushDirectory,
    cacheListing,
  )
where

import CacheFixture (CacheSetup (..), Fault (..), Logged (..), Multipart (..), RequestKind (..), Signer (..), cacheSetup, fixtureSignature, requestLog, storedObject, withModelCache)
import Control.Exception (IOException, bracket, bracket_, try)
import Control.Monad (filterM, forM, forM_, guard, (>=>))
import Control.Monad.Except (runExceptT)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isDigit)
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Int (Int32)
import Data.List (intercalate, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import qualified Database.SQLite.Simple as SQL
import HttpFixture (withDirectoryServer)
import Nix.Builder (BuildConfig (..), BuildResult (..), buildWithDeps, defaultBuildConfig)
import Nix.CacheDirectory (CacheInfo (..), CacheOpenFailure (..), MassQuery (..), cacheFilePath, cacheInfoFileName, cacheInfoText, directoryUrl, fileUrlDirectory, parsePriority, readCacheInfo)
import qualified Nix.Cli.Args as Cli
import qualified Nix.Daemon.Protocol as Proto
import Nix.Derivation (Derivation (..), DerivationOutput (..), currentPlatform)
import qualified Nix.Hash as Hash
import Nix.Http (RetryEffects (..), TransferPolicy (..), defaultTransferPolicy)
import Nix.Key (ed25519SeedBytes, parseSecretKey, signDetached)
import Nix.Logger (Level (..), Logger)
import Nix.Push (PushArtifact (..), PushCompression (..), PushConfig (..), PushSummary (..), checkRecordedNarHash, computeClosure, defaultPartSize, isDerivationPath, loadKeyFile, logLeftOut, mkNarInfo, mkPartSize, mkPushArtifact, narFileName, narHashMatches, outputPathsOnly, parsePushCompression, partSizeBytes, planMissing, preparePath, pushPaths, signatureLines, splitParts, storePathBasename, stripHashPrefix)
import Nix.Push.Directory (DirectoryPush (..), PushTarget (..), narInfoFingerprint, pushTarget, pushToDirectory)
import Nix.Push.Source (PushSource (..), PushedPath (..), localPushSource)
import qualified Nix.Realise as Realise
import Nix.Store (SignatureRequirement (..), Store (..), addToStore, closeStore, openStore, writeDrv)
import Nix.Store.DB (PathInfo (..), PathRegistration (..), RegistrationTime (..), Ultimate (..), dbFileName, metaDirName, queryPathInfo, queryReferences, registerPaths)
import Nix.Store.Import (importNar)
import Nix.Store.Path (StoreDir (..), defaultStoreDir, parseStorePath, storePathToFilePath, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Store.Refusal (StoreRefusal (..))
import qualified Nix.Substituter as Subst
import NodeStatus (NodeStatus (..), nodeStatus)
import qualified NovaCache.Hash as CHash
import qualified NovaCache.NAR as NAR
import qualified NovaCache.NarInfo as NarInfo
import qualified NovaCache.Signing as Signing
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory)
import qualified System.Directory as Dir
import System.FilePath (equalFilePath, (</>))
import qualified System.Info as SI
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, assertRight, chunkReader, forceRemoveIfExists, offeredThenFetched, runTest, runTestM, testLogger, textLogger, throwawayKey, throwawaySecretKey, withTempStore, withTestShell)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Tests: Push (pure narinfo construction + closure computation)
-- ---------------------------------------------------------------------------

testPushPure :: IO [Bool]
testPushPure = do
  putStrLn "push/narinfo"
  let hashA = T.replicate 32 "a"
      hashB = T.replicate 32 "b"
      spA = StorePath hashA "hello-1.0"
      spB = StorePath hashB "dep-2.0"
      narHash = "sha256:0123abcdef"
      narBytes = BS.replicate 1234 0x6e
      artifactNone = mkPushArtifact PushNone narHash narBytes
      artifactZstd = mkPushArtifact PushZstd narHash narBytes
      -- References deliberately unsorted; deriver present.
      referring = (pathInfoFor narHash) {ppReferences = [spB, spA], ppDeriver = Just spB}
      ni = fst (mkNarInfo artifactNone spA referring)
      niZstd = fst (mkNarInfo artifactZstd spA referring)
      carrying sigs address = mkNarInfo artifactNone spA (pathInfoFor narHash) {ppSignatures = sigs, ppContentAddress = address}
      unspellable = mapMaybe (`Proto.signatureFromParts` "\x01") ["\xfe", "\xff"]
  sequence
    [ runTest "narinfo StorePath is canonical /nix/store" $
        assertEqual "StorePath" ("/nix/store/" <> hashA <> "-hello-1.0") (NarInfo.niStorePath ni),
      runTest "narinfo URL is nar/<digest>.nar" $
        assertEqual "URL" "nar/0123abcdef.nar" (NarInfo.niUrl ni),
      runTest "compression none mirrors NAR fields into file fields" $
        assertEqual
          "file fields"
          ("none", Just (NarInfo.niNarHash ni), Just (NarInfo.niNarSize ni))
          (NarInfo.niCompression ni, NarInfo.niFileHash ni, NarInfo.niFileSize ni),
      runTest "narinfo sizes carry through" $
        assertEqual "NarSize" 1234 (NarInfo.niNarSize ni),
      -- The zstd artifact: file fields describe the compressed object,
      -- named by its own file hash, while the NAR fields stay the
      -- archive's - and the substituter's strict decoder round-trips
      -- the bytes under the declared NarSize bound.
      runTest "zstd artifact declares the compressed object" $
        assertEqual
          "zstd fields"
          ("zstd", Just (paFileHash artifactZstd), Just (fromIntegral (paFileSize artifactZstd)), 1234)
          (NarInfo.niCompression niZstd, NarInfo.niFileHash niZstd, NarInfo.niFileSize niZstd, NarInfo.niNarSize niZstd),
      -- Ground truth, not field copying: the file fields must equal
      -- independent computation over the artifact's actual bytes, and
      -- must NOT collapse into the NAR fields (the copy-paste hazard
      -- for a compressible input like this one).
      runTest "zstd file fields are computed from the compressed bytes" $
        let independentHash = CHash.formatNixHash (CHash.hashBytes (paBytes artifactZstd))
         in if paFileHash artifactZstd == independentHash
              && paFileSize artifactZstd == BS.length (paBytes artifactZstd)
              && paFileHash artifactZstd /= narHash
              && paFileSize artifactZstd /= BS.length narBytes
              then Pass
              else Fail "zstd file fields do not match the compressed bytes",
      runTest "none artifact IS the NAR" $
        if paBytes artifactNone == narBytes
          && paFileHash artifactNone == narHash
          && paFileSize artifactNone == BS.length narBytes
          then Pass
          else Fail "none artifact diverges from its NAR",
      runTest "zstd object is named by its independently computed file hash" $
        assertEqual
          "zstd URL"
          ("nar/" <> stripHashPrefix (CHash.formatNixHash (CHash.hashBytes (paBytes artifactZstd))) <> ".nar.zst")
          (NarInfo.niUrl niZstd),
      -- mkNarInfo cannot be handed NAR fields that disagree with the
      -- artifact: they come from the artifact itself.
      runTest "narinfo NAR fields come from the artifact" $
        assertEqual
          "NAR fields"
          (narHash, toInteger (BS.length narBytes))
          (NarInfo.niNarHash niZstd, NarInfo.niNarSize niZstd),
      runTestM "zstd artifact round-trips through the substituter decoder" $ do
        out <- Subst.decompressNar 1234 "zstd" (paBytes artifactZstd)
        pure (assertEqual "push-substitute roundtrip" (Right narBytes) out),
      -- The CLI vocabulary is the wire vocabulary, parsed in one place.
      runTest "parsePushCompression accepts the register and rejects by name" $
        case (parsePushCompression "none", parsePushCompression "zstd", parsePushCompression "brotli") of
          (Right PushNone, Right PushZstd, Left err)
            | "none, zstd" `T.isInfixOf` err -> Pass
          other -> Fail ("unexpected parse outcomes: " <> T.pack (show other)),
      runTest "references are sorted basenames" $
        assertEqual
          "References"
          [hashA <> "-hello-1.0", hashB <> "-dep-2.0"]
          (NarInfo.niReferences ni),
      runTest "deriver renders as a basename" $
        assertEqual "Deriver" (Just (hashB <> "-dep-2.0")) (NarInfo.niDeriver ni),
      runTest "a path that carries no signature and no content address has no Sig line and no CA line" $
        assertEqual "Sig, CA" ([], Nothing) (NarInfo.niSigs ni, NarInfo.niCA ni),
      -- Upstream 2.34.9 and 2.36.0 keep a path's signatures as a set of
      -- key names and bytes: the key a comes before a-1, whose line comes
      -- first as text, and two signatures of one key name go by their
      -- bytes, not by their base64.  2.24.9 kept the spellings.
      runTest "the signatures a path carries are its narinfo's Sig lines, by key name and then by signature bytes, as upstream 2.36.0 writes them" $
        assertRight "signatures" (signaturesOf (cpSignatures copiedFile)) $ \sigs ->
          assertEqual "Sig, left out" (cpSignatures copiedFile, []) (narInfoSignatures (carrying sigs Nothing))
            `andThen` assertEqual "as text they sort otherwise" False (cpSignatures copiedFile == sort (cpSignatures copiedFile)),
      -- nova-cache's narinfo is text, so it cannot hold the name, which
      -- upstream writes as its bytes.
      runTest "a signature whose key name is not UTF-8 has no Sig line, and is answered with the lines, and with the narinfo, as left out" $
        let carried = Set.fromList (unspellable ++ mapMaybe (`Proto.signatureFromParts` "\x01") ["k"])
         in assertEqual "signatures" 3 (Set.size carried)
              `andThen` assertEqual "left out, lines" (unspellable, ["k:AQ=="]) (signatureLines carried)
              `andThen` assertEqual "Sig, left out" (["k:AQ=="], unspellable) (narInfoSignatures (carrying carried Nothing)),
      runTestM "a push warns of the signatures a narinfo leaves out, by the path and their number, and says nothing when there is none" $ do
        (logger, said) <- recordingLogger
        logged <- runExceptT (mapM_ (logLeftOut logger spA) [[], take 1 unspellable, unspellable])
        messages <- said
        pure $
          assertEqual "logged" (Right ()) logged
            `andThen` assertEqual
              "messages"
              [ (LevelWarn, "warning: the narinfo of " <> hashA <> "-hello-1.0 leaves out a signature whose key name is not UTF-8"),
                (LevelWarn, "warning: the narinfo of " <> hashA <> "-hello-1.0 leaves out 2 signatures whose key names are not UTF-8")
              ]
              messages,
      -- The addresses upstream 2.36.0 records for builtins.toFile "note"
      -- "text\n", and for the paths of 'copiedFile' and 'copiedTree'.
      runTest "a path's content address is its narinfo's CA line, as upstream spells a text's, a flat file's and a NAR's" $
        assertEqual
          "CA"
          [ Just "text:sha256:0cz729xf10lrw014jj2hlbxalgdpahxbg61gdg51jnryx8dqxrmr",
            Just "fixed:sha256:00xyyr3fi8l6hb839bv3f7yb86yjv7xi1cgh1xnhipym4asvb4aq",
            Just "fixed:r:sha256:0yg95l2li9nc4m80vcahdgvmclzfxgj5bk8rczcd0717pnn14mzd"
          ]
          (map (NarInfo.niCA . fst . carrying Set.empty) [Proto.contentAddressFromParts Proto.TextMethod "sha256" (Hash.sha256Digest "text\n"), cpAddress copiedFile, cpAddress copiedTree]),
      -- The first main run of the cache job pushed a store's first valid
      -- path alphabetically, a .drv, and the cache refused its narinfo:
      -- a store registers recipes as valid paths, a cache serves outputs.
      runTest "outputPathsOnly drops derivations and keeps everything else" $
        assertEqual
          "outputs"
          ["hello", "hello.drv.tar", "src"]
          (map spName (outputPathsOnly [StorePath (T.replicate 32 "a") "hello", StorePath (T.replicate 32 "b") "hello.drv", StorePath (T.replicate 32 "c") "hello.drv.tar", StorePath (T.replicate 32 "d") "src"])),
      runTest "isDerivationPath is the .drv suffix on the name, not the hash" $
        assertEqual "drv" [True, False, False] (map isDerivationPath [StorePath (T.replicate 32 "a") "x.drv", StorePath (T.replicate 32 "b") "x", StorePath (T.replicate 32 "c") "drv"]),
      runTest "planMissing keeps only uncached paths" $
        assertEqual
          "missing"
          [hashB]
          (map spHash (planMissing (Set.singleton hashA) [spA, spB])),
      runTest "stripHashPrefix drops the algo tag" $
        assertEqual "tagged" "deadbeef" (stripHashPrefix "sha256:deadbeef"),
      runTest "stripHashPrefix tolerates a bare digest" $
        assertEqual "bare" "deadbeef" (stripHashPrefix "deadbeef"),
      runTest "storePathBasename joins hash and name" $
        assertEqual "basename" (hashA <> "-hello-1.0") (storePathBasename spA),
      runTest "narFileName appends .nar" $
        assertEqual "file" "0123abcdef.nar" (narFileName narHash),
      -- checkRecordedNarHash: the pre-upload integrity gate
      runTest "push gate accepts a registered matching path, and answers its record" $
        assertEqual
          "gate ok"
          (Right referring)
          (checkRecordedNarHash (Just referring) narHash spA),
      runTest "push gate refuses an unregistered path" $
        case checkRecordedNarHash Nothing narHash spA of
          Left err
            | "not registered" `T.isInfixOf` err -> Pass
            | otherwise -> Fail ("wrong error: " <> err)
          Right _ -> Fail "unregistered path must not be publishable",
      runTest "push gate refuses a changed-on-disk path" $
        case checkRecordedNarHash (Just (pathInfoFor "sha256:other")) narHash spA of
          Left err
            | "DB recorded" `T.isInfixOf` err -> Pass
            | otherwise -> Fail ("wrong error: " <> err)
          Right _ -> Fail "hash mismatch must not be publishable",
      -- narHashMatches decodes both spellings before comparing.
      -- parseNixHash reads only the sha256:nix-base32 spelling, so a
      -- base16-recorded digest (both literals spell the empty-string
      -- sha256) falls back to text equality and refuses - the safe
      -- direction.  When the parser learns more spellings (foreign
      -- caches), this pin flips and the gate widens with it.
      runTest "push gate pins the accepted hash spellings" $
        if narHashMatches
          "sha256:e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
          "sha256:0mdqa9w1p6cmli6976v4wi0sw9r4p5prkj7lzfd1877wk11c9c73"
          then Fail "base16 spelling unexpectedly matched - widen this pin"
          else Pass,
      runTest "push gate still refuses different digests" $
        if narHashMatches
          "sha256:0mdqa9w1p6cmli6976v4wi0sw9r4p5prkj7lzfd1877wk11c9c73"
          (Hash.formatNixHash (Hash.hashBytes "different"))
          then Fail "distinct digests must not match"
          else Pass
    ]
  where
    pathInfoFor recordedHash = PushedPath {ppNarHash = recordedHash, ppReferences = [], ppDeriver = Nothing, ppSignatures = Set.empty, ppContentAddress = Nothing}

-- | Closure computation against a real (temp) store database.
testPushClosureIO :: IO [Bool]
testPushClosureIO = do
  putStrLn "push/closure"
  withTempStore $ \store -> do
    let spTop = StorePath (T.replicate 32 "1") "top"
        spMid = StorePath (T.replicate 32 "2") "mid"
        spLeaf = StorePath (T.replicate 32 "3") "leaf"
        regFor sp refs =
          PathRegistration
            { prPath = sp,
              prNarHash = "sha256:" <> T.replicate 52 "0",
              prNarSize = 1,
              prDeriver = Nothing,
              prReferences = refs,
              prUltimate = NotUltimate,
              prSignatures = Set.empty,
              prContentAddress = Nothing,
              prRegistrationTime = RegisteredNow
            }
    registerPaths (stDB store) [regFor spTop [spMid], regFor spMid [spLeaf], regFor spLeaf []]
    fromTop <- computeClosure (localPushSource store) [spTop]
    fromBoth <- computeClosure (localPushSource store) [spTop, spLeaf]
    sequence
      [ runTest "closure walks transitive references" $
          assertRight "fromTop" fromTop $ \closure ->
            assertEqual
              "hashes"
              (Set.fromList (map spHash [spTop, spMid, spLeaf]))
              (Set.fromList (map spHash closure)),
        runTest "closure deduplicates across roots" $
          assertRight "fromBoth" fromBoth $ \closure ->
            assertEqual "count" (3 :: Int) (length closure),
        -- loadKeyFile: keys copied through Windows editors arrive with
        -- a BOM and CRLF; skipping the normalization turns every push
        -- into an auth rejection with no visible cause.
        runTestM "loadKeyFile strips BOM and CRLF" $ do
          tmpBase <- getTemporaryDirectory
          let keyFile = tmpBase </> "nova-nix-test-api-key"
          BS.writeFile keyFile (BS.pack [0xEF, 0xBB, 0xBF] <> "the-secret-key\r\n")
          loaded <- loadKeyFile keyFile
          Dir.removeFile keyFile
          pure (assertEqual "normalized key" (Right "the-secret-key") loaded),
        runTestM "loadKeyFile rejects an effectively-empty key file" $ do
          tmpBase <- getTemporaryDirectory
          let keyFile = tmpBase </> "nova-nix-test-api-key-empty"
          BS.writeFile keyFile (BS.pack [0xEF, 0xBB, 0xBF] <> "  \r\n")
          loaded <- loadKeyFile keyFile
          Dir.removeFile keyFile
          pure $ case loaded of
            Left err | "empty" `T.isInfixOf` err -> Pass
            other -> Fail ("expected empty-key rejection, got: " <> T.pack (show other)),
        runTestM "loadKeyFile reports a missing file" $ do
          tmpBase <- getTemporaryDirectory
          loaded <- loadKeyFile (tmpBase </> "nova-nix-test-no-such-key-file")
          pure $ case loaded of
            Left err | "cannot read key file" `T.isInfixOf` err -> Pass
            other -> Fail ("expected read error, got: " <> T.pack (show other))
      ]

-- | What a push reads from the 'PushSource' it is given, over real trees in
-- a directory and no store: the files are read from the source's store
-- directory, and every record is its answer.
testPushSource :: IO [Bool]
testPushSource = do
  putStrLn "push/source"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-push-source"
  bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $ do
    forM_ [leaf, top] $ \sp -> do
      let tree = storePathToFilePath (storeDirIn root) sp
      createDirectoryIfMissing True tree
      BS.writeFile (tree </> "data") (contentsOf sp)
    case throwawaySecretKey (BS.replicate ed25519SeedBytes 9) of
      Left err -> sequence [runTest "push/source key" (Fail (T.pack err))]
      Right (secretKey, _) -> sourceCases root secretKey
  where
    leaf = StorePath (T.replicate 32 "p") "leaf"
    top = StorePath (T.replicate 32 "q") "top"
    topDrv = StorePath (T.replicate 32 "r") "top.drv"
    contentsOf sp = TE.encodeUtf8 (spName sp) <> "\n"
    narHashOf sp = CHash.formatNixHash (CHash.hashBytes (NAR.serialise (NAR.NarDirectory [("data", NAR.NarRegular False (contentsOf sp))])))
    -- The files are under a store directory that holds no database.
    storeDirIn root = StoreDir (root </> "store")
    record sp references deriver = PushedPath {ppNarHash = narHashOf sp, ppReferences = references, ppDeriver = deriver, ppSignatures = Set.empty, ppContentAddress = Nothing}
    sourceWith root records =
      PushSource
        { psStoreDir = storeDirIn root,
          psCaseHack = NAR.CaseHackDisabled,
          psLogger = testLogger,
          psReferences = \sp -> pure (Right (maybe [] ppReferences (Map.lookup sp records))),
          psPathInfo = \sp -> pure (Right (Map.lookup sp records)),
          psAllValid = pure (Right (Map.keys records))
        }
    narInfoOf cache sp = NarInfo.parseNarInfo . TE.decodeUtf8 <$> BS.readFile (cache </> T.unpack (spHash sp) <> ".narinfo")
    pushWith root secretKey label = pushToDirectory (DirectoryPush (root </> label) [secretKey] PushNone)
    sourceCases root secretKey =
      let records = Map.fromList [(leaf, record leaf [] Nothing), (top, record top [leaf] (Just topDrv))]
          source = sourceWith root records
          wrongHash = "sha256:" <> T.replicate 52 "0"
       in sequence
            [ runTestM "a push reads each path's references, NAR hash and deriver from the source it is given" $ do
                pushed <- pushWith root secretKey "records" source [top]
                infos <- traverse (narInfoOf (root </> "records")) [leaf, top]
                let summary narInfo = (NarInfo.niReferences narInfo, NarInfo.niDeriver narInfo, NarInfo.niNarHash narInfo)
                pure $
                  assertEqual "push" (Right (PushSummary 2 0)) pushed
                    `andThen` assertEqual
                      "narinfos"
                      [ Right ([], Nothing, narHashOf leaf),
                        Right ([storePathBasename leaf], Just (storePathBasename topDrv), narHashOf top)
                      ]
                      (map (fmap summary) infos),
              runTestM "a push asks the source only for references as it walks the closure, and for a path's record as it prepares the path to send" $ do
                asked <- newIORef []
                let ask kind sp = modifyIORef' asked (++ [(kind :: Text, sp)])
                    counting =
                      source
                        { psReferences = \sp -> ask "references" sp >> psReferences source sp,
                          psPathInfo = \sp -> ask "record" sp >> psPathInfo source sp
                        }
                pushed <- pushWith root secretKey "counted" counting [top]
                calls <- readIORef asked
                pure (assertEqual "push" (Right (PushSummary 2 0)) pushed `andThen` assertEqual "asked" [("references", top), ("references", leaf), ("record", leaf), ("record", top)] calls),
              runTestM "a path the source does not hold is refused as not registered" $ do
                refused <- pushWith root secretKey "unregistered" (sourceWith root (Map.delete top records)) [top]
                pure (assertEqual "refused" (Left ("store integrity: " <> storePathBasename top <> " is on disk but not registered as valid; refusing to publish it with unknown references")) refused),
              runTestM "a NAR whose hash is not the one the source records is refused" $ do
                refused <- pushWith root secretKey "changed" (sourceWith root (Map.insert leaf ((record leaf [] Nothing) {ppNarHash = wrongHash}) records)) [top]
                pure (assertEqual "refused" (Left ("store integrity: " <> storePathBasename leaf <> " hashes to " <> narHashOf leaf <> " but the DB recorded " <> wrongHash)) refused),
              runTestM "a source that cannot give a path's references fails the push with its words" $ do
                refused <- pushWith root secretKey "no-references" source {psReferences = const (pure (Left "the daemon cannot be asked"))} [top]
                pure (assertEqual "refused" (Left "the daemon cannot be asked") refused),
              runTestM "a source that cannot give a path's record fails the push with its words" $ do
                refused <- pushWith root secretKey "no-record" source {psPathInfo = const (pure (Left "the daemon cannot be asked"))} [top]
                pure (assertEqual "refused" (Left "the daemon cannot be asked") refused),
              -- A refusal raised as a user error, as the store's database
              -- raises one of a row it cannot read, is its words alone,
              -- without GHC's wrapping of a user error.
              runTestM "a source that raises a refusal in its own words fails the push with those words" $ do
                refused <- pushWith root secretKey "raised" source {psReferences = const (ioError (userError "the row cannot be read"))} [top]
                pure (assertEqual "refused" (Left "the row cannot be read") refused)
            ]

-- | push sends a NAR over its part size through nova-cache's multipart
-- upload.  Each case pushes one registered path to a fresh
-- 'withModelCache': nova-cache's write endpoints behind a proxy that
-- refuses a body over the part size, as Cloudflare refuses one over
-- 100 MB in front of the public cache.  The cache records each request,
-- and a case reads back the requests and the NAR the cache stores.
testPushMultipart :: IO [Bool]
testPushMultipart = do
  putStrLn "push/multipart"
  tmpBase <- getTemporaryDirectory
  let source = tmpBase </> "nova-nix-test-push-multipart-src"
      topSource = tmpBase </> "nova-nix-test-push-multipart-top"
      goneSource = tmpBase </> "nova-nix-test-push-multipart-gone"
      sp = StorePath (T.replicate 32 "m") "large-output"
      -- A small path that references the large one, for a closure of two.
      spTop = StorePath (T.replicate 32 "n") "small-top"
      -- A registered path whose tree is gone, which a push cannot read.
      spGone = StorePath (T.replicate 32 "p") "gone"
  forceRemoveIfExists source
  forceRemoveIfExists topSource
  forceRemoveIfExists goneSource
  createDirectoryIfMissing True source
  createDirectoryIfMissing True topSource
  createDirectoryIfMissing True goneSource
  BS.writeFile (goneSource </> "payload") "gone"
  BS.writeFile (source </> "payload") payload
  BS.writeFile (topSource </> "payload") "small"
  results <- withTempStore $ \store -> do
    addToStore store source sp Nothing []
    addToStore store topSource spTop Nothing [sp]
    addToStore store goneSource spGone Nothing []
    forceRemoveIfExists (storePathToFilePath (stDir store) spGone)
    prepared <- runExceptT (preparePath PushNone (localPushSource store) sp)
    case (prepared, mkPartSize testPartBytes) of
      (Right (artifact, info), Just partSize) -> multipartCases store sp spTop spGone partSize (paBytes artifact) (TE.encodeUtf8 (NarInfo.niUrl (fst (mkNarInfo artifact sp info))))
      (Left err, _) -> sequence [runTest "push/multipart setup" (Fail err)]
      (Right _, Nothing) -> sequence [runTest "push/multipart setup" (Fail "the test part size is not one")]
  forceRemoveIfExists source
  forceRemoveIfExists topSource
  forceRemoveIfExists goneSource
  pure results
  where
    -- Large enough for a NAR of at least three parts, so a part has parts
    -- before and after it.
    payloadBytes = 3000
    payload = BS.pack (take payloadBytes (cycle [0 .. 250]))
    testPartBytes = 1024
    -- A path of that size signed under a key name that is not UTF-8, a
    -- signature its narinfo leaves out.
    spSigned = StorePath (T.replicate 32 "k") "large-unspellably-signed"
    multipartCases store sp spTop spGone partSize nar narObject =
      sequence
        [ runTest "the test NAR is at least three parts" $
            assertEqual "parts" True (count >= 3),
          -- The command that pushes words the failure; the push says only
          -- what went wrong.
          runTestM "a push that cannot read a path reports why, without the command's prefix" $ do
            (result, _) <- withModelCache behindProxy (\base -> pushPaths (config base partSize) (localPushSource store) [spGone])
            pure $ case result of
              Left err | not ("push failed" `T.isInfixOf` err), not (T.null err) -> Pass
              other -> Fail ("expected the failure without the command's prefix, got " <> T.pack (show other)),
          runTestM "a NAR over the part size goes up in parts under the proxy's limit, each request with the write key, and is completed" $ do
            outcome <- pushTo behindProxy partSize
            pure $
              delivered testPartBytes outcome
                `andThen` assertEqual "requests" ([HashList] ++ inParts ++ published) (kinds outcome),
          runTestM "a NAR of one part's size goes in one PUT, and one byte more goes in two parts" $
            case (mkPartSize (BS.length nar), mkPartSize (BS.length nar - 1)) of
              (Just whole, Just split) -> do
                oneRequest <- pushTo (cacheSetup (BS.length nar) key) whole
                twoParts <- pushTo (cacheSetup (BS.length nar - 1) key) split
                pure $
                  delivered (BS.length nar) oneRequest
                    `andThen` assertEqual "one request" ([HashList, NarPut] ++ published) (kinds oneRequest)
                    `andThen` delivered (BS.length nar - 1) twoParts
                    `andThen` assertEqual "two parts" ([HashList, Begin, Part 1, Part 2, Complete] ++ published) (kinds twoParts)
              _ -> pure (Fail "the NAR's size is no part size"),
          runTestM "a part whose response is lost is sent again" $ do
            outcome <- pushTo (once (Part 2) DropResponse) partSize
            pure $
              delivered testPartBytes outcome
                `andThen` assertEqual "requests" ([HashList, Begin, Part 1] ++ map Part (2 : [2 .. count]) ++ [Complete] ++ published) (kinds outcome),
          runTestM "a part answered 409 begins a new upload" $ do
            outcome <- pushTo (once (Part 2) LoseParts) partSize
            pure $
              delivered testPartBytes outcome
                `andThen` assertEqual "requests" ([HashList, Begin, Part 1, Part 2] ++ inParts ++ published) (kinds outcome),
          runTestM "a part answered 404 begins a new upload" $ do
            outcome <- pushTo (once (Part 3) ForgetUpload) partSize
            pure $
              delivered testPartBytes outcome
                `andThen` assertEqual "requests" ([HashList, Begin, Part 1, Part 2, Part 3] ++ inParts ++ published) (kinds outcome),
          runTestM "a completion whose response is lost leaves the narinfo to confirm the NAR" $ do
            outcome <- pushTo (once Complete DropResponse) partSize
            pure $
              delivered testPartBytes outcome
                `andThen` assertEqual "requests" ([HashList] ++ inParts ++ published) (kinds outcome),
          runTestM "a narinfo refused after a completion that failed uploads the NAR again" $ do
            outcome <- pushTo (once Complete (Refuse "502 Bad Gateway")) partSize
            pure $
              delivered testPartBytes outcome
                `andThen` assertEqual "requests" ([HashList] ++ inParts ++ [NarInfoPut] ++ inParts ++ published) (kinds outcome),
          -- The second upload prepares the path again, as the first did.
          runTestM "a NAR uploaded again warns once, by the path, of a signature its narinfo leaves out" $ do
            (logger, said) <- recordingLogger
            imported <- importTree store spSigned (NAR.NarRegular False payload) unspellablyNamed Nothing
            outcome@(result, _) <- withModelCache (once Complete (Refuse "502 Bad Gateway")) (\base -> pushPaths (config base partSize) ((localPushSource store) {psLogger = logger}) [spSigned])
            warnings <- filter ((== LevelWarn) . fst) <$> said
            pure $
              assertEqual "imported" (Right ()) imported
                `andThen` assertEqual "push" (Right (PushSummary 1 0)) result
                `andThen` assertEqual "uploads begun" 2 (countOf Begin outcome)
                `andThen` assertEqual "warnings" [(LevelWarn, leftOutWarning spSigned)] warnings,
          runTestM "a cache that keeps losing parts fails the push after three uploads, naming the request and the server's message" $ do
            outcome@(result, _) <- pushTo (always (Part 2) LoseParts) partSize
            pure $
              assertEqual "uploads begun" 3 (countOf Begin outcome)
                `andThen` failsWith ["/2 returned HTTP 409: ", "holds 0 parts, so the next is part 1", "(3 uploads begun)"] result,
          runTestM "a part whose response is always lost fails the push after the retry policy's attempts" $ do
            outcome@(result, _) <- pushTo (always (Part 1) DropResponse) partSize
            pure $
              assertEqual "sends of part 1" (fromIntegral (tpAttempts retry)) (countOf (Part 1) outcome)
                `andThen` failsWith ["PUT http://", "/1 failed: "] result,
          runTestM "a narinfo refused after every completion fails the push after three uploads, naming both answers" $ do
            outcome@(result, _) <- pushTo (always Complete (Refuse "502 Bad Gateway")) partSize
            pure $
              assertEqual "uploads begun" 3 (countOf Begin outcome)
                `andThen` assertEqual "narinfos sent" 3 (countOf NarInfoPut outcome)
                `andThen` failsWith [".narinfo returned HTTP 400: NAR nar/", "is not stored", "the NAR's last completion: POST nar/", "returned HTTP 502: ", "(3 uploads begun)"] result,
          runTestM "a cache without multipart upload takes a NAR over the part size in one PUT" $ do
            outcome <- pushTo ((cacheSetup maxBound key) {csMultipart = WithoutMultipart}) partSize
            pure $
              delivered maxBound outcome
                `andThen` assertEqual "requests" ([HashList, Begin, NarPut] ++ published) (kinds outcome),
          -- The narinfo that decides an unconfirmed NAR goes with the
          -- other narinfos, after every NAR: checked as soon as the
          -- completion went unanswered, it would announce the large path
          -- before the small one's NAR, and announce a path whose
          -- references are not all in place in a longer closure.
          runTestM "the narinfo that confirms a NAR goes after every NAR of the closure, in the closure's order" $ do
            (result, state) <- withModelCache (once Complete DropResponse) (\base -> pushPaths (config base partSize) (localPushSource store) [spTop])
            pure $
              assertEqual "push" (Right (PushSummary 2 0)) result
                `andThen` assertEqual "stored NAR" (Just nar) (storedObject narObject state)
                `andThen` assertEqual "requests" ([HashList] ++ inParts ++ [NarPut, NarInfoPut, NarInfoPut, NarInfoGet]) (map lgKind (requestLog state)),
          runTestM "a part answered with a status a retry could outlive is sent again" $ do
            outcome <- pushTo (once (Part 2) (Refuse "503 Service Unavailable")) partSize
            pure $
              delivered testPartBytes outcome
                `andThen` assertEqual "requests" ([HashList, Begin, Part 1] ++ map Part (2 : [2 .. count]) ++ [Complete] ++ published) (kinds outcome),
          runTestM "a part refused with a status no retry changes fails the push at once" $ do
            outcome@(result, _) <- pushTo (always (Part 1) (Refuse "413 Payload Too Large")) partSize
            pure $
              assertEqual "sends of part 1" 1 (countOf (Part 1) outcome)
                `andThen` failsWith ["/1 returned HTTP 413: refused by the fixture"] result,
          runTestM "each request of a push in one PUT is sent again after a lost response and after a gateway's error" $
            case mkPartSize (BS.length nar) of
              Nothing -> pure (Fail "the NAR's size is no part size")
              Just whole -> do
                let requests = [HashList, NarPut] ++ published
                    failing kind fault = (once kind fault) {csBodyLimit = BS.length nar}
                    resent kind = concatMap (\sent -> if sent == kind then [sent, sent] else [sent]) requests
                outcomes <- forM ((,) <$> requests <*> [DropResponse, Refuse "502 Bad Gateway"]) $ \(kind, fault) -> (,) kind <$> pushTo (failing kind fault) whole
                pure . allFailures $
                  [ delivered (BS.length nar) outcome `andThen` assertEqual ("requests, with a failed " <> T.pack (show kind)) (resent kind) (kinds outcome)
                  | (kind, outcome) <- outcomes
                  ],
          runTestM "a narinfo that a gateway always fails is sent as often as the retry policy says, and one refused for good is sent once" $ do
            gateway@(gatewayResult, _) <- pushTo (always NarInfoPut (Refuse "502 Bad Gateway")) partSize
            refused@(refusedResult, _) <- pushTo (always NarInfoPut (Refuse "403 Forbidden")) partSize
            pure $
              assertEqual "narinfos sent" (fromIntegral (tpAttempts retry), 1) (countOf NarInfoPut gateway, countOf NarInfoPut refused)
                `andThen` failsWith [".narinfo returned HTTP 502: refused by the fixture"] gatewayResult
                `andThen` failsWith [".narinfo returned HTTP 403: refused by the fixture"] refusedResult,
          runTestM "an answer the upload does not define fails the push at once" $ do
            noId@(noIdResult, _) <- pushTo (once Begin (Refuse "201 Created")) partSize
            noError@(noErrorResult, _) <- pushTo (always (Part 1) (Refuse "204 No Content")) partSize
            pure $
              assertEqual "beginnings" 1 (countOf Begin noId)
                `andThen` failsWith ["/uploads answered with no upload id: refused by the fixture"] noIdResult
                `andThen` assertEqual "sends of part 1" 1 (countOf (Part 1) noError)
                `andThen` failsWith ["/1 returned HTTP 204"] noErrorResult,
          runTest "the default part size is 64 MiB, under the 100 MB a Cloudflare proxy allows" $
            assertEqual "default" (64 * 1024 * 1024, True) (partSizeBytes defaultPartSize, partSizeBytes defaultPartSize < cloudflareBodyLimit),
          runTest "a part size is at least one byte" $
            assertEqual "sizes" [Nothing, Nothing, Just 1] (map (fmap partSizeBytes . mkPartSize) [-1, 0, 1]),
          runTestM "splitting a NAR into parts keeps every byte in order, each part full but the last" $ do
            result <-
              QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
                QC.forAll ((,) <$> QC.choose (1, 40) <*> QC.resize 200 (QC.listOf QC.arbitrary)) $ \(size, bytes) ->
                  let input = BS.pack bytes
                      parts = maybe [] (`splitParts` input) (mkPartSize size)
                      (full, rest) = length bytes `divMod` size
                   in (BS.concat parts, map BS.length parts) QC.=== (input, replicate full size ++ [rest | rest > 0])
            pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
        ]
      where
        key = TE.encodeUtf8 apiKey
        count = (BS.length nar + testPartBytes - 1) `div` testPartBytes
        inParts = [Begin] ++ map Part [1 .. count] ++ [Complete]
        published = [NarInfoPut, NarInfoGet]
        config base size =
          PushConfig
            { pcCacheUrl = base,
              pcApiKey = Just apiKey,
              pcCompression = PushNone,
              pcPartSize = size,
              pcTransferPolicy = retry
            }
        pushTo setup size = withModelCache setup (\base -> pushPaths (config base size) (localPushSource store) [sp])
        behindProxy = cacheSetup testPartBytes key
        once kind fault = behindProxy {csFault = \seenKind seen -> fault <$ guard (seenKind == kind && seen == 0)}
        always kind fault = behindProxy {csFault = \seenKind _ -> fault <$ guard (seenKind == kind)}
        kinds = map lgKind . requestLog . snd
        countOf kind = length . filter (== kind) . kinds
        -- The push published the path, the cache holds the NAR it was
        -- given, and no request carried a body past the proxy.
        delivered limit (result, state) =
          assertEqual "push" (Right (PushSummary 1 0)) result
            `andThen` assertEqual "stored NAR" (Just nar) (storedObject narObject state)
            `andThen` assertEqual "bodies over the limit" [] (filter ((> limit) . lgBodyBytes) (requestLog state))
        failsWith fragments result = case result of
          Left err | all (`T.isInfixOf` err) fragments -> Pass
          other -> Fail ("expected a failure naming " <> T.pack (show fragments) <> ", got " <> T.pack (show other))
    apiKey = "test-write-key"
    retry = defaultTransferPolicy {tpDelayMs = 1, tpRateLimitedDelayMs = 1}
    -- Cloudflare's 100 MB, read as the smaller 10^8 bytes.
    cloudflareBodyLimit = 100 * 1000 * 1000

-- | What a nova-cache server is sent of the signatures and the content
-- address a path carries, and the round trip that checks the server
-- signed it.  Each case pushes one path of a store to a fresh
-- 'withModelCache', which keeps the @Sig@ lines of a narinfo it is sent
-- and writes its own after them, as nova-cache does.
testPushServer :: IO [Bool]
testPushServer = do
  putStrLn "push/server"
  withTempStore $ \store -> do
    imported <-
      sequence
        [ importCopied store copiedFile,
          importTree store plain (NAR.NarRegular False "plain") Set.empty Nothing,
          importSpelled store cacheSigned (NAR.NarRegular False "signed by the cache") [fixtureSignature] Nothing,
          importTree store unspellablySigned (NAR.NarRegular False "signed under a name that is not text") unspellablyNamed Nothing
        ]
    let pushFrom source setup sp = withModelCache setup (\base -> pushPaths (config base) source [sp])
        pushTo = pushFrom (localPushSource store)
        stored sp = fmap (NarInfo.parseNarInfo . TE.decodeUtf8Lenient) . storedObject (TE.encodeUtf8 (spHash sp) <> ".narinfo")
        kept sp state = fmap (\narInfo -> (NarInfo.niSigs narInfo, NarInfo.niCA narInfo)) <$> stored sp state
        unsignedBy sp = Left ("round-trip check failed: " <> spHash sp <> ".narinfo came back unsigned by the cache")
    sequence
      [ runTest "the paths are in the store with what they carry" $
          assertEqual "imported" (replicate 4 (Right ())) imported,
        runTestM "a narinfo sent to a server carries the path's signatures, in upstream's order, and its content address, and the server keeps them and writes its own signature after them" $ do
          (result, state) <- pushTo signing (cpPath copiedFile)
          pure $
            assertEqual "push" (Right (PushSummary 1 0)) result
              `andThen` assertEqual
                "Sig, CA"
                (Just (Right (cpSignatures copiedFile ++ [fixtureSignature], Just "fixed:sha256:00xyyr3fi8l6hb839bv3f7yb86yjv7xi1cgh1xnhipym4asvb4aq")))
                (kept (cpPath copiedFile) state),
        runTestM "a refusal a source raises in its own words fails a push to a server with those words" $ do
          (result, _) <- pushFrom ((localPushSource store) {psPathInfo = const (ioError (userError "the row cannot be read"))}) signing plain
          pure (assertEqual "refused" (Left "the row cannot be read") result),
        -- The path's own signatures come back from a server that signs
        -- nothing, and they are not the server's.
        runTestM "a server that signs nothing fails the round trip, whether the path carries signatures or none" $ do
          (carrying, carryingState) <- pushTo (signing {csSigner = WithoutSigner}) (cpPath copiedFile)
          (bare, _) <- pushTo (signing {csSigner = WithoutSigner}) plain
          pure $
            assertEqual "a path with signatures" (unsignedBy (cpPath copiedFile)) carrying
              `andThen` assertEqual "its signatures, kept" (Just (Right (cpSignatures copiedFile))) (fmap (fmap fst) (kept (cpPath copiedFile) carryingState))
              `andThen` assertEqual "a path with none" (unsignedBy plain) bare,
        -- nova-cache writes its signature after the lines it is sent
        -- without looking for it among them, and the round trip leans on
        -- that: from a server that kept each signature once, the lines
        -- sent would come back and this push would fail.
        runTestM "a path that carries the server's own signature passes the round trip, the server having written it again" $ do
          (result, state) <- pushTo signing cacheSigned
          pure $
            assertEqual "push" (Right (PushSummary 1 0)) result
              `andThen` assertEqual "Sig, CA" (Just (Right ([fixtureSignature, fixtureSignature], Nothing))) (kept cacheSigned state),
        runTestM "a signature whose key name is not UTF-8 is left out of the narinfo a server is sent, and the push warns of it once, by the path" $ do
          (logger, said) <- recordingLogger
          (result, state) <- pushFrom ((localPushSource store) {psLogger = logger}) signing unspellablySigned
          warnings <- filter ((== LevelWarn) . fst) <$> said
          pure $
            assertEqual "push" (Right (PushSummary 1 0)) result
              `andThen` assertEqual "Sig, CA" (Just (Right (["k:AQ==", fixtureSignature], Nothing))) (kept unspellablySigned state)
              `andThen` assertEqual "warnings" [(LevelWarn, leftOutWarning unspellablySigned)] warnings
      ]
  where
    plain = StorePath (T.replicate 32 "s") "plain"
    cacheSigned = StorePath (T.replicate 32 "v") "cache-signed"
    apiKey = "test-write-key"
    signing = cacheSetup maxBound (TE.encodeUtf8 apiKey)
    config base =
      PushConfig
        { pcCacheUrl = base,
          pcApiKey = Just apiKey,
          pcCompression = PushNone,
          pcPartSize = defaultPartSize,
          pcTransferPolicy = defaultTransferPolicy
        }

-- | push to a directory: the binary cache it writes, read back file by
-- file and substituted from by nova-nix's own substituter, as a static web
-- server serves it and through its @file:\/\/@ URL; what a second push
-- skips; the refusal of a cache for another store directory; the
-- narinfos upstream's copy writes, under keys it reads as a push reads
-- them; how @--cache@ and the key files select where a push writes; and
-- how a substitution opens and reads a @file:\/\/@ cache.  The key is
-- generated for the run, and each case that pushes pushes top, which
-- references leaf, from a store of its own.
testPushDirectory :: IO [Bool]
testPushDirectory = withTestShell $ \shell -> do
  putStrLn "push/directory"
  tmpBase <- getTemporaryDirectory
  seed <- BS.pack <$> QC.generate (QC.vectorOf ed25519SeedBytes QC.arbitrary)
  let root = tmpBase </> "nova-nix-test-push-directory"
  bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $ do
    createDirectoryIfMissing True root
    case throwawaySecretKey seed of
      Left err -> sequence [runTest "push/directory key" (Fail (T.pack err))]
      Right (secretKey, publicKey) -> concat <$> sequence [directoryCases shell root secretKey publicKey, substitutionCases root secretKey publicKey, targetCases root, cacheInfoCases]
  where
    leaf = StorePath (T.replicate 32 "p") "leaf"
    top = StorePath (T.replicate 32 "q") "top"
    contentsOf sp = TE.encodeUtf8 (spName sp) <> "\n"
    narOf sp = NAR.serialise (NAR.NarDirectory [("data", NAR.NarRegular False (contentsOf sp))])
    narInfoFile cache sp = cache </> T.unpack (spHash sp) <> ".narinfo"
    -- The directories the newest upstream release's file:// store makes in
    -- a cache it opens, sorted, which a substitution makes too.
    openedCacheDirectories = ["build-trace-v2", "log", "nar"]
    -- Those a push makes, sorted: the realisations directory under the
    -- name older upstream releases read as well.
    pushedCacheDirectories = sort ("realisations" : openedCacheDirectories)
    readMaybeFile path = either (const Nothing) Just <$> (try (BS.readFile path) :: IO (Either IOException BS.ByteString))
    -- A store holding top and leaf under the root, and the cache
    -- directory beside it.
    withSourceStore root label action = do
      let base = root </> label
      createDirectoryIfMissing True base
      bracket (openStore testLogger (StoreDir (base </> "store"))) closeStore $ \store -> do
        forM_ [(leaf, []), (top, [leaf])] $ \(sp, references) -> do
          let source = base </> T.unpack (spName sp)
          createDirectoryIfMissing True source
          BS.writeFile (source </> "data") (contentsOf sp)
          addToStore store source sp Nothing references
        action store (base </> "cache")
    -- A cache directory as a substitution reads it: served over loopback
    -- HTTP, or through its file:// URL.
    overHttp = withDirectoryServer
    directly cache use = use (directoryUrl cache)
    -- Build a derivation whose one output is the path given, with a
    -- builder that fails, in a fresh store whose one cache is the
    -- directory, served as given, and whose one trusted key is the key
    -- given: the result, and what the action reads of the store.
    substituting shell serving root label cache publicKey output inspect = serving cache $ \base -> do
      let dest = StoreDir (root </> label </> "dest")
          drvSP = StorePath (T.replicate 32 "r") (spName output <> ".drv")
          drv =
            Derivation
              { drvOutputs = [DerivationOutput "out" output "" ""],
                drvInputDrvs = Map.empty,
                drvInputSrcs = [],
                drvPlatform = currentPlatform,
                drvBuilder = TE.encodeUtf8 shell,
                drvArgs = ["-c", "exit 1"],
                drvEnv = Map.singleton "name" (TE.encodeUtf8 (spName output))
              }
          config = (defaultBuildConfig dest) {bcCaches = [Subst.CacheConfig base [Signing.renderPublicKey publicKey] [] Subst.RequireSigs]}
      bracket (openStore testLogger dest) closeStore $ \store -> do
        writeDrv store drv drvSP
        result <- buildWithDeps config store drv drvSP
        (result,) <$> inspect store
    -- 'substituting' top: the result, what leaf and top hold, and top's
    -- references there.
    substituteFrom shell serving root label cache publicKey = do
      (result, (held, references)) <- substituting shell serving root label cache publicKey top $ \store -> do
        held <- mapM (\sp -> readMaybeFile (storePathToFilePath (stDir store) sp </> "data")) [leaf, top]
        references <- map (parseStorePath (stDir store)) <$> queryReferences (stDB store) top
        pure (held, references)
      pure (result, held, references)
    -- Push a path upstream copied, from a store that holds it as
    -- upstream's did, to a directory signed by the key upstream's cache
    -- signed with, read from the bytes of its file as a push reads them:
    -- the narinfo written, held to the one upstream wrote.
    writesUpstreamNarInfo root label copied = case parseSecretKey (TE.encodeUtf8 (cpCacheKey copied)) of
      Left refusal -> pure (Fail (T.pack (show refusal)))
      Right cacheKey -> withSourceStore root label $ \store cache -> do
        imported <- importCopied store copied
        pushed <- pushToDirectory (DirectoryPush cache [cacheKey] PushNone) (localPushSource store) [cpPath copied]
        written <- readMaybeFile (narInfoFile cache (cpPath copied))
        pure $
          assertEqual "imported" (Right ()) imported
            `andThen` assertEqual "push" (Right (PushSummary 1 0)) pushed
            `andThen` assertEqual "narinfo" (Just (cpNarInfo copied)) written
    directoryCases shell root secretKey publicKey = do
      let pushTo cache compression = pushToDirectory (DirectoryPush cache [secretKey] compression) . localPushSource
          nar = narOf top
          narHash = CHash.formatNixHash (CHash.hashBytes nar)
          narUrl = "nar/" <> stripHashPrefix narHash <> ".nar"
          size = T.pack (show (BS.length nar))
      (pushed, directories, narInfoBytes, cacheInfo, storedNar, substituted, direct, again, before, after, modes) <-
        withSourceStore root "main" $ \store cache -> do
          pushed <- pushTo cache PushNone store [top]
          directories <- filterM (Dir.doesDirectoryExist . (cache </>)) pushedCacheDirectories
          narInfoBytes <- readMaybeFile (narInfoFile cache top)
          cacheInfo <- readMaybeFile (cache </> cacheInfoFileName)
          storedNar <- readMaybeFile (cache </> T.unpack narUrl)
          substituted <- substituteFrom shell overHttp root "main" cache publicKey
          listed <- cacheListing cache
          substitutedDirectly <- substituteFrom shell directly root "main-direct" cache publicKey
          listedAfter <- cacheListing cache
          let direct = (substitutedDirectly, listed == listedAfter)
          before <- cacheListing cache
          again <- pushTo cache PushNone store [top]
          after <- cacheListing cache
          let plain = root </> "main" </> "plain"
          BS.writeFile plain "plain"
          modes <- mapM (fmap (fmap nsPermissions) . nodeStatus) [plain, narInfoFile cache top, cache </> T.unpack narUrl, cache </> cacheInfoFileName]
          pure (pushed, directories, narInfoBytes, cacheInfo, storedNar, substituted, direct, again, before, after, modes)
      sequence
        [ runTest "a push to a directory writes the closure, and nova-nix substitutes it from the directory served over HTTP, building nothing" $
            assertEqual "push" (Right (PushSummary 2 0)) pushed
              `andThen` assertEqual "substitution" (BuildSuccess top, [Just (contentsOf leaf), Just (contentsOf top)], [Just leaf]) substituted,
          runTest "nova-nix substitutes the closure from the directory's file:// URL directly, file:///C:/... on Windows, building nothing, and writes nothing to the cache" $
            assertEqual "substitution" ((BuildSuccess top, [Just (contentsOf leaf), Just (contentsOf top)], [Just leaf]), True) direct,
          -- Upstream's file:// store creates these in every cache it opens,
          -- and a reader that cannot create a missing one drops the cache.
          runTest "a push makes the nar, log and realisations directories upstream's file:// store makes, the last as realisations and as build-trace-v2, so a reader of any pinned version that cannot write opens the cache" $
            assertEqual "directories" pushedCacheDirectories directories,
          runTest "the narinfo holds upstream's fields in upstream's order, names its NAR by the file's hash, and carries one signature the public key verifies" $
            case TE.decodeUtf8' <$> narInfoBytes of
              Just (Right text) ->
                let (fields, sigs) = break ("Sig: " `T.isPrefixOf`) (T.lines text)
                 in assertEqual
                      "fields"
                      [ "StorePath: /nix/store/" <> storePathBasename top,
                        "URL: " <> narUrl,
                        "Compression: none",
                        "FileHash: " <> narHash,
                        "FileSize: " <> size,
                        "NarHash: " <> narHash,
                        "NarSize: " <> size,
                        "References: " <> storePathBasename leaf
                      ]
                      fields
                      `andThen` assertEqual "signatures" 1 (length sigs)
                      `andThen` assertRight "parse" (NarInfo.parseNarInfo text) (\narInfo -> assertEqual "verified" True (all (Signing.verify publicKey narInfo) (NarInfo.niSigs narInfo)))
              other -> Fail ("no UTF-8 narinfo: " <> T.pack (show other)),
          runTest "the NAR is the path's archive, uncompressed, under nar/" $
            assertEqual "NAR" (Just nar) storedNar,
          runTest "nix-cache-info names the store directory alone, /nix/store, as upstream writes it" $
            assertEqual "nix-cache-info" (Just "StoreDir: /nix/store\n") cacheInfo,
          runTest "a second push skips every path the directory holds and changes no file" $
            assertEqual "push" (Right (PushSummary 0 2)) again
              `andThen` assertEqual "files" before after,
          runTest "the cache's files have the permissions a plain write leaves, so another user can read them" $
            case modes of
              Just plainMode : written
                | all (== Just plainMode) written -> Pass
              -- Windows has no mode.
              _ | SI.os == "mingw32" -> Pass
              other -> Fail ("modes, the plain file's first: " <> T.pack (show other)),
          runTestM "a NAR whose file is in the directory is not written again" $
            withSourceStore root "kept-nar" $ \store cache -> do
              initial <- pushTo cache PushNone store [top]
              Dir.removeFile (narInfoFile cache top)
              BS.writeFile (cache </> T.unpack narUrl) "kept"
              repeated <- pushTo cache PushNone store [top]
              kept <- readMaybeFile (cache </> T.unpack narUrl)
              rewritten <- Dir.doesFileExist (narInfoFile cache top)
              pure $
                assertEqual "pushes" [Right (PushSummary 2 0), Right (PushSummary 1 1)] [initial, repeated]
                  `andThen` assertEqual "NAR" (Just "kept") kept
                  `andThen` assertEqual "narinfo" True rewritten,
          -- The row is refused as upstream's store refuses it, in the words
          -- of the content address alone.
          runTestM "a push reads only the references of a path the cache holds, so a damaged row of it does not fail the push, and one that must be sent fails on it in upstream's words" $
            withSourceStore root "damaged-row" $ \store cache -> do
              initial <- pushTo cache PushNone store [top]
              conn <- SQL.open (unStoreDir (stDir store) </> metaDirName </> dbFileName)
              SQL.execute conn "UPDATE ValidPaths SET ca = ? WHERE path = ?" ("not a content address" :: Text, T.pack (storePathToFilePath (stDir store) leaf))
              SQL.close conn
              repeated <- pushTo cache PushNone store [top]
              sent <- pushTo (root </> "damaged-row" </> "other-cache") PushNone store [top]
              pure $
                assertEqual "pushes" [Right (PushSummary 2 0), Right (PushSummary 0 2)] [initial, repeated]
                  `andThen` assertEqual "sending the damaged path fails on its row" (Left "not a content address because it is not in the form '<prefix>:<rest>': not a content address") sent,
          -- Leaf comes first in the closure, so had its narinfo followed
          -- its NAR, the narinfo would be there when top's NAR failed.
          runTestM "a NAR that cannot be written fails the push before any narinfo is written, and leaves no partial file" $
            withSourceStore root "unwritable-nar" $ \store cache -> do
              createDirectoryIfMissing True (cache </> T.unpack narUrl)
              refused <- pushTo cache PushNone store [top]
              listing <- cacheListing cache
              let leafNar = narOf leaf
                  leafFile = "nar" </> T.unpack (stripHashPrefix (CHash.formatNixHash (CHash.hashBytes leafNar))) <> ".nar"
              pure $
                assertEqual "push failed" True (isLeft refused)
                  `andThen` assertEqual "files" [(leafFile, leafNar), (cacheInfoFileName, cacheInfoText)] listing,
          runTestM "with zstd the NAR is written compressed under its file's hash, and substitutes, over HTTP and from the directory, by its Compression field" $
            withSourceStore root "zstd" $ \store cache -> do
              zstdPushed <- pushTo cache PushZstd store [top]
              narInfo <- maybe (Left "no narinfo") (either (Left . show) Right . TE.decodeUtf8' >=> NarInfo.parseNarInfo) <$> readMaybeFile (narInfoFile cache top)
              stored <- either (const (pure Nothing)) (\found -> readMaybeFile (cache </> T.unpack (NarInfo.niUrl found))) narInfo
              decompressed <- maybe (pure (Left "no NAR")) (Subst.decompressNar (toInteger (BS.length nar)) "zstd") stored
              zstdSubstituted <- substituteFrom shell overHttp root "zstd" cache publicKey
              zstdDirect <- substituteFrom shell directly root "zstd-direct" cache publicKey
              pure $
                assertEqual "push" (Right (PushSummary 2 0)) zstdPushed
                  `andThen` assertRight
                    "narinfo"
                    narInfo
                    ( \found ->
                        assertEqual "compression" "zstd" (NarInfo.niCompression found)
                          `andThen` assertEqual "URL" ((\bytes -> "nar/" <> stripHashPrefix (CHash.formatNixHash (CHash.hashBytes bytes)) <> ".nar.zst") <$> stored) (Just (NarInfo.niUrl found))
                          `andThen` assertEqual "FileHash" (CHash.formatNixHash . CHash.hashBytes <$> stored) (NarInfo.niFileHash found)
                    )
                  `andThen` assertEqual "decompressed" (Right nar) decompressed
                  `andThen` assertEqual "substitution" (BuildSuccess top, [Just (contentsOf leaf), Just (contentsOf top)], [Just leaf]) zstdSubstituted
                  `andThen` assertEqual "direct substitution" (BuildSuccess top, [Just (contentsOf leaf), Just (contentsOf top)], [Just leaf]) zstdDirect,
          runTestM "a nix-cache-info for another store directory is refused in upstream's words, and the push leaves no file but it, only the empty directories the newest upstream's store also makes before it refuses" $
            withSourceStore root "foreign" $ \store cache -> do
              createDirectoryIfMissing True cache
              BS.writeFile (cache </> cacheInfoFileName) "StoreDir: /gnu/store\n"
              refused <- pushTo cache PushNone store [top]
              entries <- sort <$> Dir.listDirectory cache
              listing <- cacheListing cache
              pure $
                assertEqual "push" (Left ("binary cache '" <> directoryUrl cache <> "' is for Nix stores with prefix '/gnu/store', not '/nix/store'")) refused
                  `andThen` assertEqual "entries" (sort (cacheInfoFileName : openedCacheDirectories)) entries
                  `andThen` assertEqual "files" [(cacheInfoFileName, "StoreDir: /gnu/store\n")] listing,
          runTestM "the narinfo of a path that carries signatures and a content address is, byte for byte, the one upstream 2.36.0's copy writes with the same key: the path's signatures and the key's, by key name and then by signature bytes, and then the content address" $
            writesUpstreamNarInfo root "copied-file" copiedFile,
          runTestM "a key that signed the path already adds no Sig line, as upstream's set of signatures holds each once, and a NAR's content address is the CA line upstream writes" $
            writesUpstreamNarInfo root "copied-tree" copiedTree,
          -- The store that substitutes trusts a key that signed nothing
          -- here, so only the address can admit the path.
          runTestM "a content-addressed path is substituted from the directory by a store that trusts none of its signatures, by the content address its narinfo keeps, and is registered there with that address" $
            withSourceStore root "copied-substituted" $ \store cache ->
              case snd <$> throwawayKey (BS.replicate ed25519SeedBytes 7) of
                Left err -> pure (Fail (T.pack err))
                Right otherKey -> do
                  let sp = cpPath copiedFile
                  imported <- importCopied store copiedFile
                  copiedPushed <- pushTo cache PushNone store [sp]
                  copiedSubstituted <- substituting shell directly root "copied-substituted" cache otherKey sp $ \dest ->
                    (,) <$> readMaybeFile (storePathToFilePath (stDir dest) sp) <*> (fmap piContentAddress <$> queryPathInfo (stDB dest) sp)
                  pure $
                    assertEqual "imported" (Right ()) imported
                      `andThen` assertEqual "push" (Right (PushSummary 1 0)) copiedPushed
                      `andThen` assertEqual "substitution" (BuildSuccess sp, (Just "hello\n", Just (cpAddress copiedFile))) copiedSubstituted,
          runTestM "a signature whose key name is not UTF-8 is left out of the narinfo a directory gets, beside the key's and the others, and the push warns of it once, by the path" $
            withSourceStore root "unspellable" $ \store cache -> do
              (logger, said) <- recordingLogger
              imported <- importTree store unspellablySigned (NAR.NarRegular False "signed under a name that is not text") unspellablyNamed Nothing
              unspellablePushed <- pushToDirectory (DirectoryPush cache [secretKey] PushNone) ((localPushSource store) {psLogger = logger}) [unspellablySigned]
              written <- readMaybeFile (narInfoFile cache unspellablySigned)
              warnings <- filter ((== LevelWarn) . fst) <$> said
              let signers = maybe [] (mapMaybe (fmap (BS8.takeWhile (/= ':')) . BS.stripPrefix "Sig: ") . BS8.lines) written
              pure $
                assertEqual "imported" (Right ()) imported
                  `andThen` assertEqual "push" (Right (PushSummary 1 0)) unspellablePushed
                  `andThen` assertEqual "the keys of the Sig lines" ["k", TE.encodeUtf8 (Signing.pkName publicKey)] signers
                  `andThen` assertEqual "warnings" [(LevelWarn, leftOutWarning unspellablySigned)] warnings,
          -- Upstream takes the key and writes its name's bytes in the Sig
          -- line, which a narinfo here, being text, cannot hold.
          runTestM "a key whose name is not UTF-8 signs, and its signature is left out of the narinfo a directory gets, with the warning, where upstream writes the name's bytes" $
            withSourceStore root "unspellable-key" $ \store cache ->
              case parseSecretKey "\xff\&name:nwxSIKDVzm+hB4TxpRUvpCFhBZxuk5DumrYYveDQ0+xQNiMmNgT2cJO/FRosTgwy9B+0m0AA6uyri2aTfQNt6w==" of
                Left refusal -> pure (Fail (T.pack (show refusal)))
                Right unspellableKey -> do
                  (logger, said) <- recordingLogger
                  keyPushed <- pushToDirectory (DirectoryPush cache [unspellableKey] PushNone) ((localPushSource store) {psLogger = logger}) [leaf]
                  written <- readMaybeFile (narInfoFile cache leaf)
                  warnings <- filter ((== LevelWarn) . fst) <$> said
                  pure $
                    assertEqual "push" (Right (PushSummary 1 0)) keyPushed
                      `andThen` assertEqual "the Sig lines of the narinfo" (Just []) (filter (BS.isPrefixOf "Sig: ") . BS8.lines <$> written)
                      `andThen` assertEqual "warnings" [(LevelWarn, leftOutWarning leaf)] warnings,
          runTestM "the key's signature of a narinfo is the same whatever signatures the narinfo holds, and the public key verifies it" $ do
            let unsigned =
                  NarInfo.NarInfo
                    { NarInfo.niStorePath = "/nix/store/" <> storePathBasename top,
                      NarInfo.niUrl = narUrl,
                      NarInfo.niCompression = "none",
                      NarInfo.niFileHash = Just narHash,
                      NarInfo.niFileSize = Just (toInteger (BS.length nar)),
                      NarInfo.niNarHash = narHash,
                      NarInfo.niNarSize = toInteger (BS.length nar),
                      NarInfo.niReferences = [storePathBasename leaf],
                      NarInfo.niDeriver = Nothing,
                      NarInfo.niSigs = [],
                      NarInfo.niCA = Nothing
                    }
            result <-
              QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
                QC.forAll (QC.shuffle =<< QC.sublistOf (cpSignatures copiedFile)) $ \existing ->
                  let alone = signDetached secretKey (narInfoFingerprint unsigned)
                   in alone QC.=== signDetached secretKey (narInfoFingerprint unsigned {NarInfo.niSigs = existing})
                        QC..&&. Signing.verify publicKey unsigned (TE.decodeUtf8Lenient (Proto.renderSignature alone))
            pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
          -- Upstream's signer takes a key's second half as its public key,
          -- so a key whose second half is not its seed's signs for no key,
          -- and a key file's bytes before the colon are the key's name.
          runTestM "a key whose second half is not its seed's public key signs as upstream's signer does, and the narinfo is, byte for byte, the one upstream 2.36.0's copy writes with it" $
            writesUpstreamNarInfo root "copied-mismatched" copiedMismatched,
          runTestM "a key file with a byte-order mark before the key and CRLF after it signs under a name that holds the mark, and the narinfo is, byte for byte, the one upstream 2.36.0's copy writes with it" $
            writesUpstreamNarInfo root "copied-marked" copiedMarked
        ]
    -- What one run's queries for the paths find among the caches under the
    -- fallback: each offer's cache and the priority it was asked at, or
    -- the query's failure, with the warnings the run gave its logger.
    queried = queriedBy Subst.queryReferencesWith
    -- 'queried' as a mass query asks.
    massQueried = queriedBy Subst.queryMassQueryWith
    queriedBy query fallback caches paths = do
      messages <- newIORef []
      let logger = textLogger (\_ message -> modifyIORef' messages (++ [message])) (const (pure ()))
      offers <- Subst.runQueries Subst.OpeningsPerRun (traverse (query logger defaultTransferPolicy quietEffects fallback caches) paths)
      (,) (map offeredBy offers) . mapMaybe (T.stripPrefix "warning: ") <$> readIORef messages
    offeredBy offer = case offer of
      Realise.Offered substitute _ -> Right (Just (Subst.ccUrl (Subst.substituteCache substitute), Subst.substitutePriority substitute))
      Realise.NotOffered -> Right Nothing
      Realise.QueryFailed failure -> Left failure
    quietEffects = RetryEffects {reSleepMs = const (pure ()), reDraw = pure . fst, reNow = getCurrentTime, reWarn = const (pure ())}
    -- A cache by its file:// URL, trusting the key.
    fileCache key cache = Subst.CacheConfig (directoryUrl cache) [Signing.renderPublicKey key] [] Subst.RequireSigs
    -- Fetch top as a build does, from the first of the caches to offer it,
    -- into a fresh store.
    fetchedInto root label caches =
      bracket (openStore testLogger (StoreDir (root </> label </> "dest"))) closeStore $ \store -> do
        offeredThenFetched defaultTransferPolicy quietEffects store caches top
    substitutionCases root secretKey publicKey = do
      let pushTo cache = pushToDirectory (DirectoryPush cache [secretKey] PushNone) . localPushSource
          missing = StorePath (T.replicate 32 "m") "missing"
          offeredAt cache priority = Right (Just (directoryUrl cache, priority))
          otherKey = snd <$> throwawayKey (BS.replicate ed25519SeedBytes 7)
          withField name value narInfo = BS8.unlines [if (name <> ": ") `BS.isPrefixOf` line then name <> ": " <> value else line | line <- BS8.lines narInfo]
          unsigned = BS8.unlines . filter (not . BS.isPrefixOf "Sig: ") . BS8.lines
          rewrite path change = BS.readFile path >>= BS.writeFile path . change
          statePriority cache priority = BS.writeFile (cache </> cacheInfoFileName) (cacheInfoText <> "Priority: " <> priority <> "\n")
          narUrl = "nar/" <> stripHashPrefix (CHash.formatNixHash (CHash.hashBytes (narOf top))) <> ".nar"
          refusedWith ending result = case result of
            Subst.SubstError err | ending `T.isSuffixOf` err -> Pass
            other -> Fail ("expected a failure ending " <> ending <> ", got " <> T.pack (show other))
      sequence
        [ runTestM "a file:// cache offers what it holds at the priority it states, 0 when it states none, and a path it lacks is a miss, with no warning" $
            withSourceStore root "subst-miss" $ \store cache -> do
              _ <- pushTo cache store [top]
              found <- queried Realise.NoFallback [fileCache publicKey cache] [top, missing]
              pure (assertEqual "offers" ([offeredAt cache 0, Right Nothing], []) found),
          runTestM "a file:// cache URL with a fragment is the cache in the directory it names without it" $
            withSourceStore root "subst-fragment" $ \store cache -> do
              _ <- pushTo cache store [top]
              let fragmented = directoryUrl cache <> "#top?priority=1"
              found <- queried Realise.NoFallback [Subst.CacheConfig fragmented [Signing.renderPublicKey publicKey] [] Subst.RequireSigs] [top]
              pure (assertEqual "offers" ([Right (Just (fragmented, 0))], []) found),
          runTestM "a narinfo no trusted key signed is passed over, and so is one with no signature, as signatures are required, with upstream's warning" $
            withSourceStore root "subst-signatures" $ \store cache -> do
              _ <- pushTo cache store [top]
              signedOther <- either (const (pure ([], []))) (\key -> queried Realise.NoFallback [fileCache key cache] [top]) otherKey
              rewrite (narInfoFile cache top) unsigned
              withoutSignature <- queried Realise.NoFallback [fileCache publicKey cache] [top]
              let ignored = "ignoring substitute for '" <> storePathToText defaultStoreDir top <> "' from '" <> directoryUrl cache <> "', as it's not signed by any of the keys in 'trusted-public-keys'"
              pure $
                assertRight "other key" otherKey (const Pass)
                  `andThen` assertEqual "signed by another key" ([Right Nothing], [ignored]) signedOther
                  `andThen` assertEqual "unsigned" ([Right Nothing], [ignored]) withoutSignature,
          runTestM "a file:// cache whose nix-cache-info names another store directory is passed over for the run, after upstream's warning, given once" $
            withSourceStore root "subst-foreign" $ \store cache -> do
              _ <- pushTo cache store [top]
              BS.writeFile (cache </> cacheInfoFileName) "StoreDir: /gnu/store\n"
              found <- queried Realise.NoFallback [fileCache publicKey cache] [top, leaf]
              pure (assertEqual "offers" ([Right Nothing, Right Nothing], ["binary cache '" <> directoryUrl cache <> "' is for Nix stores with prefix '/gnu/store', not '/nix/store'"]) found),
          runTestM "a cache over a file:// URL or HTTP is asked at the Priority its nix-cache-info states, and caches of one priority in the order given" $
            withSourceStore root "subst-priority" $ \store firstCache -> do
              let secondCache = root </> "subst-priority" </> "second"
              _ <- pushTo firstCache store [top]
              _ <- pushTo secondCache store [top]
              withDirectoryServer firstCache $ \base -> do
                let served = Subst.CacheConfig base [Signing.renderPublicKey publicKey] [] Subst.RequireSigs
                    both = [fileCache publicKey firstCache, fileCache publicKey secondCache]
                statePriority firstCache "30"
                statePriority secondCache "10"
                lower <- queried Realise.NoFallback both [top]
                statePriority firstCache "10"
                tied <- queried Realise.NoFallback both [top]
                statePriority firstCache "40"
                BS.writeFile (secondCache </> cacheInfoFileName) cacheInfoText
                unstated <- queried Realise.NoFallback [served, fileCache publicKey secondCache] [top]
                statePriority secondCache "60"
                later <- queried Realise.NoFallback [fileCache publicKey secondCache, served] [top]
                pure $
                  assertEqual "the lower priority first" ([offeredAt secondCache 10], []) lower
                    `andThen` assertEqual "one priority in the order given" ([offeredAt firstCache 10], []) tied
                    `andThen` assertEqual "none stated, before the 40 an HTTP cache states" ([offeredAt secondCache 0], []) unstated
                    `andThen` assertEqual "60, after the 40 an HTTP cache states" ([Right (Just (base, 40))], []) later,
          runTestM "a mass query asks a file:// cache only once its nix-cache-info states WantMassQuery 1, where a build's query asks it either way" $
            withSourceStore root "subst-mass-query" $ \store cache -> do
              _ <- pushTo cache store [top]
              let asked = [fileCache publicKey cache]
              unwantedMass <- massQueried Realise.NoFallback asked [top]
              unwantedBuild <- queried Realise.NoFallback asked [top]
              BS.writeFile (cache </> cacheInfoFileName) (cacheInfoText <> "WantMassQuery: 1\n")
              wantedMass <- massQueried Realise.NoFallback asked [top]
              pure $
                assertEqual "stating nothing, a mass query" ([Right Nothing], []) unwantedMass
                  `andThen` assertEqual "stating nothing, a build's query" ([offeredAt cache 0], []) unwantedBuild
                  `andThen` assertEqual "stating WantMassQuery 1, a mass query" ([offeredAt cache 0], []) wantedMass,
          runTestM "a Priority that is not a 32-bit integer fails the query whatever the fallback" $
            withSourceStore root "subst-bad-priority" $ \store cache -> do
              _ <- pushTo cache store [top]
              statePriority cache "high"
              refused <- traverse (\fallback -> queried fallback [fileCache publicKey cache] [top]) [Realise.NoFallback, Realise.BuildFromSource]
              let failure = Left ("binary cache '" <> directoryUrl cache <> "' gives the Priority 'high' in its nix-cache-info, which is not a 32-bit integer")
              pure (assertEqual "queries" [([failure], []), ([failure], [])] refused),
          runTestM "a file:// URL that names no directory, and a cache that cannot be opened, are passed over after a warning" $ do
            let base = root </> "subst-unopenable"
                plain = base </> "plain"
                underFile = plain </> "cache"
            createDirectoryIfMissing True base
            BS.writeFile plain "plain"
            (offers, warnings) <- queried Realise.NoFallback [Subst.CacheConfig (directoryUrl base <> "?priority=1") [Signing.renderPublicKey publicKey] [] Subst.RequireSigs, fileCache publicKey underFile] [top]
            pure $ case warnings of
              [urlWarning, openWarning]
                | "a file:// URL with a query" `T.isPrefixOf` urlWarning,
                  ("cannot open binary cache '" <> directoryUrl underFile <> "': ") `T.isPrefixOf` openWarning ->
                    assertEqual "offers" [Right Nothing] offers
              other -> Fail ("warnings: " <> T.pack (show other)),
          runTestM "opening a directory that holds no cache makes the directories and the nix-cache-info the newest upstream's store makes, and no realisations directory under its older name" $ do
            let cache = root </> "subst-empty" </> "cache"
            createDirectoryIfMissing True cache
            found <- queried Realise.NoFallback [fileCache publicKey cache] [top]
            entries <- sort <$> Dir.listDirectory cache
            cacheInfo <- readMaybeFile (cache </> cacheInfoFileName)
            pure $
              assertEqual "offers" ([Right Nothing], []) found
                `andThen` assertEqual "entries" (sort (cacheInfoFileName : openedCacheDirectories)) entries
                `andThen` assertEqual "nix-cache-info" (Just cacheInfoText) cacheInfo,
          runTestM "a cache without the realisations directory's older name, as the newest upstream writes one, opens where the substitution cannot write" $
            withSourceStore root "subst-read-only" $ \store cache -> do
              _ <- pushTo cache store [top]
              Dir.removeDirectory (cache </> "realisations")
              let writable allowed = Dir.getPermissions cache >>= Dir.setPermissions cache . Dir.setOwnerWritable allowed
              found <- bracket_ (writable False) (writable True) (queried Realise.NoFallback [fileCache publicKey cache] [top])
              pure (assertEqual "offers" ([offeredAt cache 0], []) found),
          runTestM "a NAR a narinfo names outside the cache is refused in upstream's words, and one that is gone is a miss" $
            withSourceStore root "subst-nar-files" $ \store cache -> do
              _ <- pushTo cache store [top]
              original <- BS.readFile (narInfoFile cache top)
              let caches = [fileCache publicKey cache]
              BS.writeFile (narInfoFile cache top) (withField "URL" "../escape.nar" original)
              escaping <- fetchedInto root "subst-nar-escaping" caches
              BS.writeFile (narInfoFile cache top) (withField "URL" "/escape.nar" original)
              absolute <- fetchedInto root "subst-nar-absolute" caches
              BS.writeFile (narInfoFile cache top) original
              Dir.removeFile (cache </> T.unpack narUrl)
              stillOffered <- queried Realise.NoFallback caches [top]
              gone <- fetchedInto root "subst-nar-gone" caches
              pure $
                refusedWith "local binary cache path '../escape.nar' must not contain '..' or '.' segments" escaping
                  `andThen` refusedWith "local binary cache path '/escape.nar' must not be absolute" absolute
                  `andThen` assertEqual "offered" ([offeredAt cache 0], []) stillOffered
                  `andThen` assertEqual "gone" Subst.SubstNotFound gone
        ]
    cacheInfoCases = do
      let windows = SI.os == "mingw32"
          foreignStore prefix = Left (CacheUnopenable ("binary cache 'file:///c' is for Nix stores with prefix '" <> prefix <> "', not '/nix/store'"))
          badPriority value = Left (CachePriorityInvalid ("binary cache 'file:///c' gives the Priority '" <> value <> "' in its nix-cache-info, which is not a 32-bit integer"))
          holds label prop = runTestM label $ do
            result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
            pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
          segment = QC.listOf1 (QC.elements (['a' .. 'z'] <> ['0' .. '9'] <> "-_.")) `QC.suchThat` (`notElem` [".", ".."])
          directory
            | windows = ("C:\\" <>) . intercalate "\\" <$> QC.listOf1 segment
            | otherwise = ("/" <>) . intercalate "/" <$> QC.listOf1 segment
          beforeNumber = QC.listOf (QC.elements " \t\n\v\f\r")
          afterNumber = QC.listOf (QC.elements ['\32' .. '\126']) `QC.suchThat` (maybe True (not . isDigit) . listToMaybe)
      sequence
        [ runTest "nix-cache-info is read as upstream reads it: each StoreDir trimmed and held to /nix/store, the last Priority the cache's, the first field refused the refusal, and fields named with spaces let be" $
            assertEqual
              "read"
              [ Right (CacheInfo Nothing NoMassQuery),
                Right (CacheInfo (Just 40) WantsMassQuery),
                Right (CacheInfo (Just 40) NoMassQuery),
                Right (CacheInfo (Just (-3)) NoMassQuery),
                Right (CacheInfo Nothing NoMassQuery),
                foreignStore "/gnu/store",
                foreignStore "/nix/store/",
                badPriority "high",
                foreignStore "/gnu/store",
                badPriority "2147483648"
              ]
              ( map
                  (readCacheInfo "file:///c")
                  [ cacheInfoText,
                    "WantMassQuery: 1\nStoreDir: \t/nix/store \r\nPriority: 40\n",
                    "Priority: 10\nPriority:40",
                    "Priority: -3 lowest\n",
                    " StoreDir: /gnu/store\nStoreDir : /gnu/store\n",
                    "StoreDir: /nix/store\nStoreDir: /gnu/store\n",
                    "StoreDir: /nix/store/\n",
                    "Priority: high\nStoreDir: /gnu/store\n",
                    "StoreDir: /gnu/store\nPriority: high\n",
                    "Priority: 2147483648\n"
                  ]
              ),
          runTest "the last WantMassQuery decides whether a mass query asks a cache, and only a value of 1 says it does" $
            assertEqual
              "read"
              (map Right [WantsMassQuery, NoMassQuery, WantsMassQuery, NoMassQuery, WantsMassQuery, NoMassQuery, NoMassQuery, NoMassQuery, NoMassQuery])
              ( map
                  (fmap ciMassQuery . readCacheInfo "file:///c")
                  [ "WantMassQuery: 1\n",
                    "WantMassQuery: 0\n",
                    "WantMassQuery: 0\nWantMassQuery: 1\n",
                    "WantMassQuery: 1\nWantMassQuery: 0\n",
                    "WantMassQuery:\t1 \r\n",
                    "WantMassQuery: true\n",
                    "WantMassQuery: 01\n",
                    "WantMassQuery : 1\n",
                    "StoreDir: /nix/store\nPriority: 40\n"
                  ]
              ),
          holds "a Priority reads as C reads an int: white space, a sign and digits, what follows them ignored" $
            QC.forAll ((,,) <$> beforeNumber <*> QC.arbitrary <*> afterNumber) $ \(before, number, after) ->
              parsePriority (BS8.pack (before <> show (number :: Int32) <> after)) QC.=== Just (fromIntegral number),
          runTest "a Priority without digits, or past a 32-bit int, does not read, and one with a plus sign or after a vertical tab does" $
            assertEqual
              "read"
              [Nothing, Nothing, Nothing, Nothing, Just 7, Just 12, Just 0, Just 2147483647, Just (-2147483648)]
              (map parsePriority ["", "-", "x1", "2147483648", "+7", "\v12", "0x10", "2147483647", "-2147483648"]),
          holds "the file:// URL directoryUrl spells names the directory again" $
            QC.forAll directory $ \dir ->
              case fileUrlDirectory "" (T.unpack (directoryUrl dir)) of
                Just (Right named) -> QC.counterexample named (equalFilePath named dir)
                other -> QC.counterexample (show other) False,
          holds "a fragment after a file:// URL changes nothing of what it names, whatever the fragment holds" $
            QC.forAll ((,) <$> directory <*> QC.arbitrary) $ \(dir, fragment) ->
              let url = T.unpack (directoryUrl dir)
               in fileUrlDirectory "" (url <> ('#' : fragment)) QC.=== fileUrlDirectory "" url,
          runTest "directoryUrl puts a slash before a Windows drive and spells each separator a slash, and a URL of another scheme is no file:// one" $
            assertEqual "URL" (if windows then "file:///C:/srv/cache" else "file:///srv/cache") (directoryUrl (if windows then "C:\\srv\\cache" else "/srv/cache"))
              `andThen` assertEqual "https" Nothing (fileUrlDirectory "" "https://cache.example.org"),
          runTest "a file a narinfo names is held below the cache, in upstream's words" $
            assertEqual
              "paths"
              [ Right ("cache" </> "nar/x.nar"),
                Left "local binary cache path must not be empty",
                Left "local binary cache path '/x.nar' must not be absolute",
                Left "local binary cache path 'nar/../x.nar' must not contain '..' or '.' segments",
                Left "local binary cache path './x.nar' must not contain '..' or '.' segments",
                if windows then Left "local binary cache path 'C:\\x.nar' must not be absolute" else Right ("cache" </> "C:\\x.nar"),
                if windows then Left "local binary cache path 'nar\\..\\x.nar' must not contain '..' or '.' segments" else Right ("cache" </> "nar\\..\\x.nar")
              ]
              (map (cacheFilePath "cache") ["nar/x.nar", "", "/x.nar", "nar/../x.nar", "./x.nar", "C:\\x.nar", "nar\\..\\x.nar"])
        ]
    targetCases root = do
      let windows = SI.os == "mingw32"
          (absoluteUrl, absoluteDir)
            | windows = ("file:///C:/srv/cache", "C:/srv/cache")
            | otherwise = ("file:///srv/cache", "/srv/cache")
          refusedWith fragment result = case result of
            Left err | fragment `T.isInfixOf` err -> Pass
            other -> Fail ("expected a refusal naming " <> fragment <> ", got " <> T.pack (show other))
      sequence
        [ runTest "an http:// or https:// --cache is a nova-cache server, a file:// one a directory" $
            assertEqual "server" (Right (ServerTarget "https://cache.example.org" (Just "api-key"))) (pushTarget "https://cache.example.org//" (Just "api-key") Nothing)
              `andThen` assertEqual "plain http" (Right (ServerTarget "http://127.0.0.1:8080" Nothing)) (pushTarget "http://127.0.0.1:8080" Nothing Nothing)
              `andThen` assertEqual "directory" (Right (DirectoryTarget absoluteDir "secret")) (pushTarget absoluteUrl Nothing (Just "secret")),
          runTest "a Windows drive after file:/// names the drive's path on Windows, and a directory named for it elsewhere, and a drive's root is refused on Windows" $
            assertEqual
              "drive"
              (Right (DirectoryTarget (if windows then "C:/cache" else "/C:/cache") "secret"))
              (pushTarget "file:///C:/cache" Nothing (Just "secret"))
              `andThen` ( if windows
                            then refusedWith "filesystem root" (pushTarget "file:///C:/" Nothing (Just "secret"))
                            else assertEqual "drive root" (Right (DirectoryTarget "/C:/" "secret")) (pushTarget "file:///C:/" Nothing (Just "secret"))
                        ),
          runTest "a file:// cache needs --secret-key-file and refuses --key-file, and a server refuses --secret-key-file" $
            refusedWith "needs --secret-key-file" (pushTarget absoluteUrl Nothing Nothing)
              `andThen` refusedWith "--key-file is a nova-cache server's API key" (pushTarget absoluteUrl (Just "api-key") (Just "secret"))
              `andThen` refusedWith "a nova-cache server signs what it receives" (pushTarget "https://cache.example.org" Nothing (Just "secret")),
          runTest "a --cache that is no http://, https:// or file:// URL is refused" $
            refusedWith "--cache takes" (pushTarget (root </> "cache") Nothing (Just "secret"))
              `andThen` refusedWith "--cache takes" (pushTarget "s3://bucket" Nothing Nothing),
          runTest "a file:// URL naming a host, a relative path or the root, or with a query or an escape, is refused" $
            foldr
              (andThen . refusedWith "file://")
              Pass
              [ pushTarget url Nothing (Just "secret")
              | url <- ["file://", "file:///", "file:////", "file://host/srv/cache", "file://srv/cache", "file://C:/cache", absoluteUrl <> "?secret-key=k", absoluteUrl <> "%20x"]
              ],
          runTest "a file:// URL with a fragment names the directory without it, whatever the fragment holds" $
            foldr
              (\url -> andThen (assertEqual (T.pack url) (Right (DirectoryTarget absoluteDir "secret")) (pushTarget url Nothing (Just "secret"))))
              Pass
              [absoluteUrl <> "#top", absoluteUrl <> "#top?k=1", absoluteUrl <> "#a%20b"],
          runTest "push takes --secret-key-file's value" $
            case Cli.optCommand <$> Cli.parseArgs ["push", "--cache", absoluteUrl, "--secret-key-file", "secret", "hash-name"] of
              Right (Cli.CmdPush args) -> assertEqual "secret key file" (Just "secret") (Cli.paSecretKeyFile args)
              other -> Fail ("unexpected parse: " <> T.pack (show other))
        ]

-- | A path as upstream 2.36.0 made, signed and copied it, for a push to
-- write the narinfo upstream wrote.  2.34.9 writes the same narinfo, and
-- 2.24.9 the same but for the order of the @Sig@ lines, which it sorts as
-- text.
data Copied = Copied
  { -- | The path upstream made of the tree.
    cpPath :: !StorePath,
    -- | The tree the path holds.
    cpTree :: !NAR.NarEntry,
    -- | The content address upstream recorded for the path.
    cpAddress :: !(Maybe Proto.ContentAddress),
    -- | The signatures @nix store sign@ added to the path, in the order
    -- upstream writes them.
    cpSignatures :: ![Text],
    -- | What the file holds of the secret key, made for this, of the cache
    -- the path was copied to with
    -- @nix copy --to file:\/\/DIR?compression=none&secret-key=FILE@.
    cpCacheKey :: !Text,
    -- | The narinfo the copy wrote.
    cpNarInfo :: !BS.ByteString
  }

-- | What @nix store add-file@ made of a file @hello.txt@ holding
-- @hello\\n@, signed by keys named @z-1@, @a@ and @a-1@ and by two named
-- @dup@, and copied to a cache whose key is @cache-1@.
copiedFile :: Copied
copiedFile =
  Copied
    { cpPath = StorePath "gy454w1cxaq731grqwylhzf4pp9r5izh" "hello.txt",
      cpTree = NAR.NarRegular False contents,
      cpAddress = Proto.contentAddressFromParts (Proto.FixedMethod Hash.FlatIngestion) "sha256" (Hash.sha256Digest contents),
      cpSignatures =
        [ "a:WJxYkwNVfpNRl+jbcasVyWQsg901ZgAQP85CAt0F+3m9mhlYqn5e/x4oVv1R/noz+qTz9aAXCYZVag3GR3MLAg==",
          "a-1:O7+GLRwYKTYMLpKIrRtwOt38LfZI/ph6mZnp60z65QmpFePt6mBrKLmS1asVeKsSicttpr4BZAF6/+llz2AoDA==",
          "dup:y+zknCunht2udx2NH+mCYV9Qh4ObkL/tOsharcGyqds5tfldqesHrt6uGKTqdFpWWAler5QDPOYlvEBn1HGRAw==",
          "dup:3f1mzilClrqBAWIO2iP/bORRwzrYIZadw86nb0E2y+tbGSBb4gTsmi9zJtThGWExO8AnZxLrMnuguvFvfjfjCg==",
          "z-1:t/I2jhTjLnsn6VkOjm6u+gMCtcf0tBTPStAz4IR1HdQr8qyXP0GfWv/NJgGjgSIqSYkyazY2ZSWdTRWqu7jfCA=="
        ],
      cpCacheKey = "cache-1:PWlmYGN0VnbKdgoJWJOwauRqnNIkHK9gm/JEZ3cfe3Go/YGknADyI0u/B1T65NQcfIDrf9ibRpnUEypI8w0QNw==",
      cpNarInfo =
        BS8.unlines
          [ "StorePath: /nix/store/gy454w1cxaq731grqwylhzf4pp9r5izh-hello.txt",
            "URL: nar/04zwf782yjwnh3q6hz5izfd6jyip8kgw6g6yj43fiqhbyhdd0dqw.nar",
            "Compression: none",
            "FileHash: sha256:04zwf782yjwnh3q6hz5izfd6jyip8kgw6g6yj43fiqhbyhdd0dqw",
            "FileSize: 120",
            "NarHash: sha256:04zwf782yjwnh3q6hz5izfd6jyip8kgw6g6yj43fiqhbyhdd0dqw",
            "NarSize: 120",
            "References: ",
            "Sig: a:WJxYkwNVfpNRl+jbcasVyWQsg901ZgAQP85CAt0F+3m9mhlYqn5e/x4oVv1R/noz+qTz9aAXCYZVag3GR3MLAg==",
            "Sig: a-1:O7+GLRwYKTYMLpKIrRtwOt38LfZI/ph6mZnp60z65QmpFePt6mBrKLmS1asVeKsSicttpr4BZAF6/+llz2AoDA==",
            "Sig: cache-1:g7snAWo+N8Ifs/n17R+N9zaUUv03Dj6SO7Q32ufxMtYqCADJRlchgV9gIsueC9Q8+sMG4y8JqQXqzi9/PqkjAg==",
            "Sig: dup:y+zknCunht2udx2NH+mCYV9Qh4ObkL/tOsharcGyqds5tfldqesHrt6uGKTqdFpWWAler5QDPOYlvEBn1HGRAw==",
            "Sig: dup:3f1mzilClrqBAWIO2iP/bORRwzrYIZadw86nb0E2y+tbGSBb4gTsmi9zJtThGWExO8AnZxLrMnuguvFvfjfjCg==",
            "Sig: z-1:t/I2jhTjLnsn6VkOjm6u+gMCtcf0tBTPStAz4IR1HdQr8qyXP0GfWv/NJgGjgSIqSYkyazY2ZSWdTRWqu7jfCA==",
            "CA: fixed:sha256:00xyyr3fi8l6hb839bv3f7yb86yjv7xi1cgh1xnhipym4asvb4aq"
          ]
    }
  where
    contents = "hello\n"

-- | What @nix-store --add@ made of a directory @tree@ holding a file
-- @data@ of @data\\n@, signed by the key named @a@, and copied to a cache
-- whose key is that key.
copiedTree :: Copied
copiedTree =
  Copied
    { cpPath = StorePath "f8ihlh7103zhhd51g6pi754h1c9cl8bl" "tree",
      cpTree = tree,
      cpAddress = Proto.contentAddressFromParts (Proto.FixedMethod Hash.NarIngestion) "sha256" (Hash.sha256Digest (NAR.serialise tree)),
      cpSignatures = ["a:Rp3MGGAPAxPag+XAXFzec69G0mrVq3lWTqmdDaCS6Xe1wljWjGVr97HaviynW5DGY9L74RNDu6E62AMh0zZdDQ=="],
      cpCacheKey = "a:LdD8OmeKfc9kt/m93WsJPaJI3s208iiPoKny6UfolugS/AIcy/ubaggN4Q/sIXRSTPrjAstIk+wf4VB667mLDw==",
      cpNarInfo =
        BS8.unlines
          [ "StorePath: /nix/store/f8ihlh7103zhhd51g6pi754h1c9cl8bl-tree",
            "URL: nar/0yg95l2li9nc4m80vcahdgvmclzfxgj5bk8rczcd0717pnn14mzd.nar",
            "Compression: none",
            "FileHash: sha256:0yg95l2li9nc4m80vcahdgvmclzfxgj5bk8rczcd0717pnn14mzd",
            "FileSize: 288",
            "NarHash: sha256:0yg95l2li9nc4m80vcahdgvmclzfxgj5bk8rczcd0717pnn14mzd",
            "NarSize: 288",
            "References: ",
            "Sig: a:Rp3MGGAPAxPag+XAXFzec69G0mrVq3lWTqmdDaCS6Xe1wljWjGVr97HaviynW5DGY9L74RNDu6E62AMh0zZdDQ==",
            "CA: fixed:r:sha256:0yg95l2li9nc4m80vcahdgvmclzfxgj5bk8rczcd0717pnn14mzd"
          ]
    }
  where
    tree = NAR.NarDirectory [("data", NAR.NarRegular False "data\n")]

-- | 'copiedFile' with no signature, copied to a cache whose key is the seed
-- of one key that @nix key generate-secret@ made, named @cache-2@, and the
-- public key of another.  2.34.9 and 2.24.14 write the same narinfo.
copiedMismatched :: Copied
copiedMismatched =
  copiedFile
    { cpSignatures = [],
      cpCacheKey = "cache-2:iUOq1HGNZhNK5HlPZyfiEl6y3FCfDJ5USmPXr57s7D7tWaHd+zXrHhRfC+tEhZe79yaWdH6s+S/oqA91Ydm0lw==",
      cpNarInfo =
        BS8.unlines
          [ "StorePath: /nix/store/gy454w1cxaq731grqwylhzf4pp9r5izh-hello.txt",
            "URL: nar/04zwf782yjwnh3q6hz5izfd6jyip8kgw6g6yj43fiqhbyhdd0dqw.nar",
            "Compression: none",
            "FileHash: sha256:04zwf782yjwnh3q6hz5izfd6jyip8kgw6g6yj43fiqhbyhdd0dqw",
            "FileSize: 120",
            "NarHash: sha256:04zwf782yjwnh3q6hz5izfd6jyip8kgw6g6yj43fiqhbyhdd0dqw",
            "NarSize: 120",
            "References: ",
            "Sig: cache-2:iKAY0fl/tuI8oxMPtWjooURRtuFMe+QcPNp6zudjl+DDThJ+YvEC+wGC6dIzyFT8nl5Q0XbhMzjC8GVcAfOKDQ==",
            "CA: fixed:sha256:00xyyr3fi8l6hb839bv3f7yb86yjv7xi1cgh1xnhipym4asvb4aq"
          ]
    }

-- | 'copiedFile' with no signature, copied to a cache whose key is one
-- @nix key generate-secret@ made, named @cache-3@, in a file with a UTF-8
-- byte-order mark before it and CRLF after it.  2.34.9 and 2.24.14 write
-- the same narinfo.
copiedMarked :: Copied
copiedMarked =
  copiedFile
    { cpSignatures = [],
      cpCacheKey = "\xFEFF\&cache-3:nwxSIKDVzm+hB4TxpRUvpCFhBZxuk5DumrYYveDQ0+xQNiMmNgT2cJO/FRosTgwy9B+0m0AA6uyri2aTfQNt6w==\r\n",
      cpNarInfo =
        BS8.unlines
          [ "StorePath: /nix/store/gy454w1cxaq731grqwylhzf4pp9r5izh-hello.txt",
            "URL: nar/04zwf782yjwnh3q6hz5izfd6jyip8kgw6g6yj43fiqhbyhdd0dqw.nar",
            "Compression: none",
            "FileHash: sha256:04zwf782yjwnh3q6hz5izfd6jyip8kgw6g6yj43fiqhbyhdd0dqw",
            "FileSize: 120",
            "NarHash: sha256:04zwf782yjwnh3q6hz5izfd6jyip8kgw6g6yj43fiqhbyhdd0dqw",
            "NarSize: 120",
            "References: ",
            "Sig: \xEF\xBB\xBF\&cache-3:gYdTtLleuWSpOejovoHyw94UOUOWARbpHAYF9SH14ZMfgmUnrZlXP7izdGtsSvKvu/EA7DC3/pCzztDcNQioAw==",
            "CA: fixed:sha256:00xyyr3fi8l6hb839bv3f7yb86yjv7xi1cgh1xnhipym4asvb4aq"
          ]
    }

-- | The signatures the spellings name.
signaturesOf :: [Text] -> Either Text (Set.Set Proto.Signature)
signaturesOf = fmap Set.fromList . traverse (Proto.parseSignature . TE.encodeUtf8)

-- | Import a tree into the store as the path given, with the signatures
-- and the content address given, as a path reaches a store with what
-- another store or a cache recorded of it, or the message of the store's
-- refusal.
importTree :: Store -> StorePath -> NAR.NarEntry -> Set.Set Proto.Signature -> Maybe Proto.ContentAddress -> IO (Either Text ())
importTree store sp tree signatures address = do
  source <- chunkReader [nar]
  first srMessage <$> importNar store SignaturesNotRequired (PathRegistration sp (CHash.formatNixHash (CHash.hashBytes nar)) (BS.length nar) Nothing [] NotUltimate signatures address RegisteredNow) source
  where
    nar = NAR.serialise tree

-- | 'importTree' with the signatures spelled.
importSpelled :: Store -> StorePath -> NAR.NarEntry -> [Text] -> Maybe Proto.ContentAddress -> IO (Either Text ())
importSpelled store sp tree spelled address = either (pure . Left) (\signatures -> importTree store sp tree signatures address) (signaturesOf spelled)

-- | Import a path upstream copied, with the signatures and the content
-- address it had there.
importCopied :: Store -> Copied -> IO (Either Text ())
importCopied store copied = importSpelled store (cpPath copied) (cpTree copied) (cpSignatures copied) (cpAddress copied)

-- | A path for a tree signed by a key named @k@ and by one whose name is
-- a byte that is not UTF-8, which a narinfo here cannot hold.
unspellablySigned :: StorePath
unspellablySigned = StorePath (T.replicate 32 "w") "unspellably-signed"

-- | The signatures of 'unspellablySigned'.
unspellablyNamed :: Set.Set Proto.Signature
unspellablyNamed = Set.fromList (mapMaybe (`Proto.signatureFromParts` "\x01") ["k", "\xff"])

-- | What a push warns of a path one of whose signatures its narinfo
-- leaves out.
leftOutWarning :: StorePath -> Text
leftOutWarning sp = "warning: the narinfo of " <> storePathBasename sp <> " leaves out a signature whose key name is not UTF-8"

-- | The @Sig@ lines of a narinfo 'mkNarInfo' made, and the signatures it
-- left out.
narInfoSignatures :: (NarInfo.NarInfo, [Proto.Signature]) -> ([Text], [Proto.Signature])
narInfoSignatures (narInfo, leftOut) = (NarInfo.niSigs narInfo, leftOut)

-- | A logger that records each message with its level, and the messages
-- recorded so far, in order.
recordingLogger :: IO (Logger, IO [(Level, Text)])
recordingLogger = do
  said <- newIORef []
  pure (textLogger (\level message -> modifyIORef' said (++ [(level, message)])) (const (pure ())), readIORef said)

-- | Every file in a cache directory and in its @nar@ directory, by its
-- path below the cache, with its bytes, in order.
cacheListing :: FilePath -> IO [(FilePath, BS.ByteString)]
cacheListing cache = do
  names <- sort <$> Dir.listDirectory cache
  concat <$> mapM entry names
  where
    entry name = do
      let path = cache </> name
      isDirectory <- doesDirectoryExist path
      if isDirectory
        then (\inner -> [(name </> file, bytes) | (file, bytes) <- inner]) <$> cacheListing path
        else (\bytes -> [(name, bytes)]) <$> BS.readFile path
