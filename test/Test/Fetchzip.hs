-- | Tests of @builtin:fetchzip@: the root rules it applies to an unpacked
-- archive, and its builds against a loopback server, each held to the NAR
-- an archive's tree is expected to have.
module Test.Fetchzip
  ( testFetchzipRoot,
    testFetchzipBuild,
  )
where

import qualified Codec.Compression.GZip as GZip
import Control.Exception (bracket, bracket_)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import HttpFixture (Reply (..), httpResponse, withHttpServer)
import Nix.Builder (BuildConfig (..), BuildResult (..), defaultBuildConfig)
import Nix.Builder.BuildDir (buildDirFor)
import Nix.Builder.Fetchzip (Root (..), rootFor, rootedTree)
import Nix.Builder.Unpack (UnpackLimits (..), defaultUnpackLimits)
import Nix.Derivation (Derivation (..), DerivationOutput (..), currentPlatform)
import Nix.Fetch.Tree (Tree (..))
import Nix.Hash (FileIngestionMethod (..), bytesToHexText, makeFixedOutputPath, sha256Digest)
import Nix.Http (FetchRetryPolicy (..), defaultFetchRetryPolicy)
import Nix.Store (Store (..), closeStore, openStore)
import Nix.Store.CaseSensitive (probeCaseSensitivity, volumeCaseHack)
import Nix.Store.DB (PathInfo (..), queryPathInfo)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Path (StoreDir (..), StorePath, storePathToFilePath)
import qualified NovaCache.Hash as CHash
import qualified NovaCache.NAR as NAR
import qualified System.Directory as Dir
import System.FilePath ((</>))
import Test.Archive (archiveOf, directory, executable, file, hardLink, narEntryOf)
import Test.Harness (TestResult (..), andThen, assertEqual, buildRecording, bytesText, exitedMessage, forceRemoveIfExists, hashMismatchMessage, runTest, runTestM, testDrvPath, testLogger)
import qualified Test.QuickCheck as QC
import Test.Zip (Ending (..), Member (..), OffsetField (..), deflated, directoryMember, gitArchive, stored, withCentralMode, withMode, zipEnding, zipOf)

-- ---------------------------------------------------------------------------
-- Trees
-- ---------------------------------------------------------------------------

-- | A directory of the entries given.
dir :: [(ByteString, Tree ByteString)] -> Tree ByteString
dir = TreeDirectory . Map.fromList

-- | What Git's archive holds under its one directory: the file, the
-- executable and the link to the file, as @unzip@ extracts them.
gitTree :: Tree ByteString
gitTree = dir [("a.txt", TreeFile False "alpha alpha alpha alpha"), ("link", TreeSymlink "a.txt"), ("run", TreeFile True "#!/bin/sh\n")]

-- | What the package archives below hold under their one directory.
packageTree :: Tree ByteString
packageTree = dir [("a.txt", TreeFile False "alpha alpha alpha"), ("bin", dir [("run", TreeFile True "#!/bin/sh\n")])]

-- | A tree of files and directories whose names are lowercase letters.
genTree :: Int -> QC.Gen (Tree ByteString)
genTree depth =
  QC.oneof (leaf : [TreeDirectory <$> genEntries (depth - 1) | depth > 0])
  where
    leaf = TreeFile <$> QC.arbitrary <*> (BC.pack <$> QC.listOf (QC.elements ['a' .. 'z']))

genEntries :: Int -> QC.Gen (Map.Map ByteString (Tree ByteString))
genEntries depth = do
  count <- QC.choose (0, directoryWidth)
  Map.fromList <$> QC.vectorOf count ((,) <$> genName <*> genTree depth)

-- | The most entries a generated directory holds.  Each level of nesting
-- multiplies a tree's size by its directories' width, so a width that grew
-- with QuickCheck's size would make a tree of a few levels hundreds of
-- thousands of nodes.
directoryWidth :: Int
directoryWidth = 8

genName :: QC.Gen ByteString
genName = BC.pack <$> QC.listOf1 (QC.elements ['a' .. 'z'])

-- ---------------------------------------------------------------------------
-- Tests: the root
-- ---------------------------------------------------------------------------

-- | The rules that make an unpacked archive's top the output.
testFetchzipRoot :: IO [Bool]
testFetchzipRoot = do
  putStrLn "builder/fetchzip-root"
  sequence
    [ runTest "stripRoot strips only when the environment says exactly 1" $
        assertEqual
          "roots"
          [StripRoot, KeepRoot, KeepRoot, KeepRoot]
          (map (rootFor . maybe Map.empty (Map.singleton "stripRoot")) [Just "1", Just "", Just "true", Nothing]),
      runTest "a top of one directory is stripped to that directory" $
        assertEqual "tree" (Right packageTree) (rootedTree StripRoot (dir [("pkg", packageTree)])),
      runTest "a top of one file becomes a directory holding it" $
        assertEqual "tree" (Right (dir [("only.txt", TreeFile True "x")])) (rootedTree StripRoot (dir [("only.txt", TreeFile True "x")])),
      runTest "a top of one symlink is refused, since nixpkgs' script makes of it what its target on the host decides" $
        assertEqual
          "refusal"
          (Left "error: zip file's only entry is a symbolic link, which fetchzip does not take as the output.\nhint: Pass stripRoot=false; to fetchzip to keep the link in a directory.")
          (rootedTree StripRoot (dir [("link", TreeSymlink "elsewhere")])),
      runTest "a top of nothing, or of several entries, is refused in nixpkgs' words" $
        let refusal = Left "error: zip file must contain a single file or directory.\nhint: Pass stripRoot=false; to fetchzip to assume flat list of files."
         in assertEqual "empty" refusal (rootedTree StripRoot (dir []))
              `andThen` assertEqual "two" refusal (rootedTree StripRoot (dir [("a", TreeFile False "a"), ("b", TreeFile False "b")])),
      runTestM "keeping the root leaves any tree as it is" $
        propertyResult $
          QC.forAll (TreeDirectory <$> genEntries 3) $
            \top -> rootedTree KeepRoot top == Right top,
      runTestM "stripping the root of a directory of one directory gives that directory" $
        propertyResult $
          QC.forAll ((,) <$> genName <*> genEntries 3) $ \(name, entries) ->
            rootedTree StripRoot (dir [(name, TreeDirectory entries)]) == Right (TreeDirectory entries)
    ]
  where
    propertyResult prop = do
      result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
      pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- ---------------------------------------------------------------------------
-- Tests: builds
-- ---------------------------------------------------------------------------

-- | What a build of a @builtin:fetchzip@ derivation left behind.
data Built = Built
  { builtResult :: !BuildResult,
    -- | The lines the build logged, a builtin's error among them.
    builtLog :: ![ByteString],
    -- | The output's store path.
    builtPath :: !StorePath,
    -- | The paths the server was asked for, in order.
    builtRequests :: ![ByteString],
    -- | The NAR hash the store registered for the output, if it did.
    builtRegistered :: !(Maybe Text),
    -- | Whether anything is at the output path.
    builtPresent :: !Bool,
    -- | The digest of the NAR the output path holds, if anything is there.
    builtOnDisk :: !(Maybe ByteString),
    -- | Whether the build's directory, which held the unpacked archive, is gone.
    builtScratchGone :: !Bool,
    -- | The server's address, which the URLs the build tried begin with.
    builtBase :: !Text
  }

-- | The archives the server serves, by path.
served :: Map.Map ByteString ByteString
served =
  Map.fromList
    [ ( "/pkg.zip",
        zipOf
          [ directoryMember "pkg",
            deflated "pkg/a.txt" "alpha alpha alpha",
            directoryMember "pkg/bin",
            withMode 0o100755 (stored "pkg/bin/run" "#!/bin/sh\n")
          ]
      ),
      ( "/pkg.tar.gz",
        BL.toStrict . GZip.compress . archiveOf $
          [directory "pkg", file "pkg/a.txt" "alpha alpha alpha", directory "pkg/bin", executable "pkg/bin/run" "#!/bin/sh\n"]
      ),
      -- Git's archive: every mode in the central directory only.
      ("/git.zip", gitArchive),
      ("/lone-link.zip", zipOf [withCentralMode 0o120777 (stored "l" "target")]),
      ("/big.zip", zipOf [stored "big.bin" (BS.replicate 100 0x62)]),
      -- Six bytes written three times by two hard links.
      ("/linked.tar.gz", BL.toStrict . GZip.compress . archiveOf $ [file "f" "abcdef", hardLink "l1" "f", hardLink "l2" "f"]),
      -- A local header the central directory places far past the archive's end.
      ("/far-offset.zip", zipOf [stored "a" "1", (stored "b" "2") {memberOffset = OffsetWideAt (2 ^ (50 :: Int))}]),
      -- An end record behind a comment longer than libarchive searches.
      ("/commented.zip", zipEnding (Commented 20000) [withMode 0o100644 (stored "a.txt" "alpha")]),
      -- An executable from a BeOS archive, whose modes unzip reads.
      ("/beos.zip", zipOf [(withCentralMode 0o100755 (stored "run" "#!/bin/sh\n")) {memberSystem = 16}]),
      -- A hard link to a name no entry made.
      ("/dangling-link.tar.gz", BL.toStrict . GZip.compress . archiveOf $ [hardLink "l" "x"]),
      -- Two directory entries for the first local header.
      ("/shared-header.zip", zipOf [stored "a" "1", (stored "b" "2") {memberOffset = OffsetWideAt 0}]),
      ("/flat.zip", zipOf [deflated "a.txt" "a", deflated "b.txt" "b"]),
      ("/single.zip", zipOf [deflated "only.txt" "just this"]),
      ("/empty.zip", zipOf []),
      ("/not-an-archive", "hello")
    ]

-- | Build a @builtin:fetchzip@ derivation that fetches the paths given
-- from a loopback server, its output fixed by the NAR of the tree given
-- in the way given, with the attributes given.  The server answers a path
-- of 'served' with it, but for a path in the second list, which it answers
-- with a server error the first time it is asked.
buildFetchzip :: String -> [ByteString] -> [ByteString] -> [(Text, ByteString)] -> (FileIngestionMethod, Text) -> Tree ByteString -> IO (Either Text Built)
buildFetchzip = buildFetchzipWith defaultUnpackLimits

-- | 'buildFetchzip' under the extraction budget given.
buildFetchzipWith :: UnpackLimits -> String -> [ByteString] -> [ByteString] -> [(Text, ByteString)] -> (FileIngestionMethod, Text) -> Tree ByteString -> IO (Either Text Built)
buildFetchzipWith limits label paths = buildFetchzipFrom (\base -> map (TE.encodeUtf8 base <>) paths) limits label

-- | 'buildFetchzipWith' for URLs made from the server's address, which are
-- the server's paths or any other.
buildFetchzipFrom :: (Text -> [ByteString]) -> UnpackLimits -> String -> [ByteString] -> [(Text, ByteString)] -> (FileIngestionMethod, Text) -> Tree ByteString -> IO (Either Text Built)
buildFetchzipFrom urlsOf limits label flaky attrs (ingestion, algo) declared =
  withHttpServer route $ \base requests _ -> do
    tmpBase <- Dir.getTemporaryDirectory
    let root = tmpBase </> ("nova-nix-test-fetchzip-" ++ label)
        storeDir = StoreDir (root </> "store")
        config = (defaultBuildConfig storeDir) {bcFetchRetry = defaultFetchRetryPolicy {frpDelayMs = 1, frpRateLimitedDelayMs = 1}, bcUnpackLimits = limits}
        digest = sha256Digest (NAR.serialise (narEntryOf declared))
        env = Map.fromList (("urls", BS.intercalate " " (urlsOf base)) : attrs)
    case makeFixedOutputPath "source" "sha256" ingestion digest of
      Left err -> pure (Left (T.pack (show err)))
      Right sp ->
        bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
          bracket (openStore testLogger storeDir) closeStore $ \store -> do
            let drv =
                  Derivation
                    { drvOutputs = [DerivationOutput "out" sp algo (bytesToHexText digest)],
                      drvInputDrvs = Map.empty,
                      drvInputSrcs = [],
                      drvPlatform = currentPlatform,
                      drvBuilder = "builtin:fetchzip",
                      drvArgs = [],
                      drvEnv = env
                    }
                dest = storePathToFilePath storeDir sp
            (result, logged) <- buildRecording config store drv
            seen <- requests
            info <- queryPathInfo (stDB store) sp
            present <- Dir.doesPathExist dest
            onDisk <-
              if present
                then do
                  sensitivity <- probeCaseSensitivity (unStoreDir storeDir)
                  CHash.NixHash found <- ExecBit.narHashOfPath (volumeCaseHack sensitivity) dest
                  pure (Just found)
                else pure Nothing
            scratchGone <- not <$> Dir.doesPathExist (buildDirFor storeDir sp)
            pure (Right (Built result logged sp seen (piNarHash <$> info) present onDisk scratchGone base))
  where
    route path earlier
      | path `elem` flaky && earlier == 0 = Send (httpResponse "500 Internal Server Error" "try again")
      | otherwise = maybe (Send (httpResponse "404 Not Found" "missing")) (Send . httpResponse "200 OK") (Map.lookup path served)

-- | The builds of @builtin:fetchzip@.
testFetchzipBuild :: IO [Bool]
testFetchzipBuild = do
  putStrLn "builder/fetchzip"
  sequence
    [ runTestM "a zip's one directory is the output under the hash of its tree, executables kept" $
        built "zip" ["/pkg.zip"] [] strip recursive packageTree $ \b ->
          succeeded packageTree b `andThen` assertEqual "requests" ["/pkg.zip"] (builtRequests b),
      runTestM "a gzipped tarball unpacks to the same tree as the zip, so to the same store path" $
        built "tar" ["/pkg.tar.gz"] [] strip recursive packageTree (succeeded packageTree),
      runTestM "without stripRoot the archive's top is kept, its directory in it" $
        built "keep" ["/pkg.zip"] [] [] recursive (dir [("pkg", packageTree)]) (succeeded (dir [("pkg", packageTree)])),
      runTestM "stripRoot false keeps a flat list of files"
        $ built "flat" ["/flat.zip"] [] [("stripRoot", "")] recursive (dir [("a.txt", TreeFile False "a"), ("b.txt", TreeFile False "b")])
        $ succeeded (dir [("a.txt", TreeFile False "a"), ("b.txt", TreeFile False "b")]),
      runTestM "a single file is made the one file of a directory"
        $ built "single" ["/single.zip"] [] strip recursive (dir [("only.txt", TreeFile False "just this")])
        $ succeeded (dir [("only.txt", TreeFile False "just this")]),
      runTestM "an archive of several top-level entries is refused under stripRoot, in nixpkgs' words and naming the URL, and leaves nothing"
        $ built "two-tops" ["/flat.zip"] [] strip recursive (dir [])
        $ threwAs (\base -> "unpacking " <> base <> "/flat.zip: error: zip file must contain a single file or directory.\nhint: Pass stripRoot=false; to fetchzip to assume flat list of files."),
      runTestM "a zip with no entry is refused, whether or not the root is stripped, as unzip refuses it" $ do
        stripped <- built "empty-strip" ["/empty.zip"] [] strip recursive (dir []) (threwWith "zipfile is empty")
        kept <- built "empty-keep" ["/empty.zip"] [] [] recursive (dir []) (threwWith "zipfile is empty")
        pure (stripped `andThen` kept),
      runTestM "an archive of one symbolic link is refused under stripRoot, and kept in a directory without it" $ do
        let linked = dir [("l", TreeSymlink "target")]
        stripped <- built "lone-link-strip" ["/lone-link.zip"] [] strip recursive (dir []) (threwWith "zip file's only entry is a symbolic link")
        kept <- built "lone-link-keep" ["/lone-link.zip"] [] [] recursive linked (succeeded linked)
        pure (stripped `andThen` kept),
      runTestM "a zip whose modes only its central directory holds, as Git's archive writes it, keeps its executable and its link" $
        built "git-archive" ["/git.zip"] [] strip recursive gitTree (succeeded gitTree),
      runTestM "an archive that writes past the extraction budget is refused at the file, and leaves nothing" $ do
        outcome <- buildFetchzipWith defaultUnpackLimits {ulMaxBytes = 10} "budget-bytes" ["/big.zip"] [] [] recursive (dir [("big.bin", TreeFile False (BS.replicate 100 0x62))])
        pure (either (Fail . ("setup: " <>)) (threwWith "extraction exceeds the size budget at: big.bin") outcome),
      runTestM "an archive whose hard links copy more bytes than the budget allows is refused at the link, and leaves nothing" $ do
        outcome <- buildFetchzipWith defaultUnpackLimits {ulMaxBytes = 10} "budget-links" ["/linked.tar.gz"] [] [] recursive (dir [])
        pure (either (Fail . ("setup: " <>)) (threwWith "extraction exceeds the size budget at: l1") outcome),
      runTestM "an archive that lists more entries than the budget is refused, and leaves nothing" $ do
        outcome <- buildFetchzipWith defaultUnpackLimits {ulMaxEntries = 1} "budget-entries" ["/flat.zip"] [] [] recursive (dir [])
        pure (either (Fail . ("setup: " <>)) (threwWith "extraction exceeds the entry budget at: b.txt") outcome),
      runTestM "a zip whose central directory names an offset past the archive's end fails that URL, and the next is tried" $
        built "far-offset" ["/far-offset.zip", "/pkg.zip"] [] strip recursive packageTree $ \b ->
          succeeded packageTree b `andThen` assertEqual "requests" ["/far-offset.zip", "/pkg.zip"] (builtRequests b),
      runTestM "a zip whose end record is behind a long comment is read, as unzip reads it" $
        built "commented" ["/commented.zip"] [] [] recursive (dir [("a.txt", TreeFile False "alpha")]) (succeeded (dir [("a.txt", TreeFile False "alpha")])),
      runTestM "a zip from a system unzip reads a mode of keeps its executable" $
        built "beos" ["/beos.zip"] [] [] recursive (dir [("run", TreeFile True "#!/bin/sh\n")]) (succeeded (dir [("run", TreeFile True "#!/bin/sh\n")])),
      runTestM "a tree with another hash is refused, naming both, and leaves nothing" $
        built "wrong-hash" ["/pkg.zip"] [] strip recursive anotherTree $ \b ->
          refusedAs (mismatchedMessage anotherTree) b,
      runTestM "a tree with another hash moves to the next URL" $
        built "mirror" ["/single.zip", "/pkg.zip"] [] strip recursive packageTree $ \b ->
          succeeded packageTree b `andThen` assertEqual "requests" ["/single.zip", "/pkg.zip"] (builtRequests b),
      runTestM "a tree the hash refuses, after an archive that cannot be unpacked, is the build's failure, both URLs named" $
        built "refused-last" ["/not-an-archive", "/pkg.zip"] [] strip recursive anotherTree $ \b ->
          refusedWith ("builtin:fetchzip: unpacking " <> builtBase b <> "/not-an-archive") b
            `andThen` refusedWith (mismatchedMessage anotherTree) b,
      runTestM "an archive that cannot be unpacked, after a tree the hash refuses, is a builtin's error in the build log, both URLs named" $
        built "refused-first" ["/pkg.zip", "/not-an-archive"] [] strip recursive anotherTree $ \b ->
          threwAs (const (mismatchedMessage anotherTree)) b
            `andThen` threwAs (\base -> "builtin:fetchzip: unpacking " <> base <> "/not-an-archive") b,
      runTestM "a body that is no archive is refused as an unrecognized format, naming the URL"
        $ built "not-an-archive" ["/not-an-archive"] [] strip recursive (dir [])
        $ threwAs (\base -> "builtin:fetchzip: unpacking " <> base <> "/not-an-archive: failed to open archive: Unrecognized archive format"),
      runTestM "each URL whose archive cannot be unpacked is named on a line of its own"
        $ built "unpack-urls" ["/not-an-archive", "/empty.zip"] [] strip recursive (dir [])
        $ threwAs
          ( \base ->
              T.intercalate
                "\n"
                [ "builtin:fetchzip: unpacking " <> base <> "/not-an-archive: failed to open archive: Unrecognized archive format",
                  "builtin:fetchzip: unpacking " <> base <> "/empty.zip: zipfile is empty"
                ]
          ),
      runTestM "the line of context a failure carries comes after the URL and before its message"
        $ built "dangling-link" ["/dangling-link.tar.gz"] [] [] recursive (dir [])
        $ threwAs (\base -> "unpacking " <> base <> "/dangling-link.tar.gz:\n\x2026 while creating a hard link from '/l' to '/x'\ntarget does not exist"),
      runTestM "a zip whose directory lists one local header twice is refused as unzip refuses it, and leaves nothing"
        $ built "shared-header" ["/shared-header.zip"] [] [] recursive (dir [])
        $ threwAs (\base -> "unpacking " <> base <> "/shared-header.zip: invalid zip file with overlapped components (possible zip bomb)"),
      runTestM "a server error is retried, then the archive unpacks" $
        built "retry" ["/pkg.zip"] ["/pkg.zip"] strip recursive packageTree $ \b ->
          succeeded packageTree b `andThen` assertEqual "requests" ["/pkg.zip", "/pkg.zip"] (builtRequests b),
      runTestM "a flat hash is refused before any request, since the output is a tree" $
        built "flat-hash" ["/pkg.zip"] [] strip (FlatIngestion, "sha256") packageTree $ \b ->
          threwWith "hash must be recursive" b `andThen` assertEqual "requests" [] (builtRequests b),
      -- The archive's tree is the one the derivation declares, so a build
      -- that read the file would succeed.
      runTestM "a file URL reads no archive, whatever tree the file holds" $
        withLocalArchive $ \archivePath -> do
          outcome <- buildFetchzipFrom (const ["file://" <> BC.pack archivePath]) defaultUnpackLimits "file-url" [] strip recursive packageTree
          pure (either (Fail . ("setup: " <>)) (threwWith "download error fetching file://") outcome)
    ]
  where
    strip = [("stripRoot", "1")]
    recursive = (NarIngestion, "r:sha256")
    -- A tree the server's package is not.
    anotherTree = dir [("other", TreeFile False "tree")]
    -- The refusal of the package, when the derivation fixes the hash of
    -- the tree given.
    mismatchedMessage declared = hashMismatchMessage testDrvPath "sha256" (narDigest declared) (narDigest packageTree)
    narDigest = sha256Digest . NAR.serialise . narEntryOf
    withLocalArchive use = do
      tmpBase <- Dir.getTemporaryDirectory
      let archivePath = tmpBase </> "nova-nix-test-fetchzip-local.tar.gz"
      bracket_ (BS.writeFile archivePath (Map.findWithDefault "" "/pkg.tar.gz" served)) (forceRemoveIfExists archivePath) (use archivePath)
    built label paths flaky attrs hashing declared check = do
      outcome <- buildFetchzip label paths flaky attrs hashing declared
      pure (either (Fail . ("setup: " <>)) check outcome)
    -- The build made the output the tree is the NAR of, left no build
    -- directory behind, and registered that NAR's hash.
    succeeded expected b = case builtResult b of
      BuildSuccess path
        | path == builtPath b ->
            assertEqual
              "registered, on disk, scratch gone"
              (Just (CHash.formatNixHash (CHash.hashBytes narBytes)), Just (sha256Digest narBytes), True)
              (builtRegistered b, builtOnDisk b, builtScratchGone b)
      other -> Fail ("expected a build of the output, got: " <> T.pack (show other))
      where
        narBytes = NAR.serialise (narEntryOf expected)
    -- The build failed as a builder that exited 1 does, reported as upstream
    -- reports one, its error, which holds the phrase, in the build log; and
    -- registered nothing, and left neither the output nor its build
    -- directory.
    threwWith phrase = threwAs (const phrase)
    -- The same, the phrase given the server's address, which the URLs the
    -- build tried begin with.
    threwAs phraseFor b = case builtResult b of
      BuildFailure msg 1
        | bytesText msg == exitedMessage testDrvPath 1 [builtPath b],
          underError (phraseFor (builtBase b)) `T.isInfixOf` loggedText b ->
            nothingLeft b
      other -> Fail ("expected a builtin's error naming " <> phraseFor (builtBase b) <> " in the log, got: " <> T.pack (show (other, builtLog b)))
    -- The build failed with a message holding the phrase, for a tree its
    -- hash refuses, which is found once the builtin has ended: nothing in
    -- the build log, and nothing left.
    refusedWith phrase b = case builtResult b of
      BuildFailure msg 1
        | phrase `T.isInfixOf` bytesText msg && null (builtLog b) -> nothingLeft b
      other -> Fail ("expected a refusal naming " <> phrase <> ", got: " <> T.pack (show (other, builtLog b)))
    -- The same, for a message the build fails with as it is.
    refusedAs message b = case builtResult b of
      BuildFailure msg 1
        | bytesText msg == message && null (builtLog b) -> nothingLeft b
      ended -> Fail ("expected a refusal as " <> message <> ", got: " <> T.pack (show (ended, builtLog b)))
    nothingLeft b = assertEqual "registered, present, scratch gone" (Nothing, False, True) (builtRegistered b, builtPresent b, builtScratchGone b)
    loggedText = T.intercalate "\n" . map TE.decodeUtf8Lenient . builtLog
    -- A message as the build log holds it: the lines after the first are
    -- indented as wide as the @error:@ that leads the first.
    underError = T.replace "\n" ("\n" <> T.replicate errorLeadWidth " ")
    errorLeadWidth = T.length "error: "
