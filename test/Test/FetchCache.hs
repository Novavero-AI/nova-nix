-- | Tests of the download cache ("Nix.Fetch.Cache"): when an entry stands
-- for its download, what a download does with what it holds, the entry's
-- file, what a key names, and where the cache is kept
-- ("Nix.Fetch.CacheHome"); and of the record of a pinned fetch that
-- evaluation keeps ('writeFetchCache').
module Test.FetchCache
  ( testFetchCacheExpiry,
    testFetchCacheEntries,
    testFetchCacheStorage,
    testFetchCacheHome,
    testFetchKept,
    testFetchRecordIO,
  )
where

import Control.Exception (bracket, bracket_)
import Control.Monad (join)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Foldable (traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing, maybeToList)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import Nix.Environment (readOnce)
import Nix.Eval.IO (runEvalIO)
import Nix.Eval.Types (MonadEval (lookupFetchCache, writeFetchCache))
import Nix.Fetch.Cache (Decision (..), DownloadCache (..), Downloaded (..), Entry (..), KeptFile (..), Key (..), decide, decodeEntry, decodeKept, defaultTarballTtl, downloadCacheName, encodeEntry, encodeKept, entryExpired, keyFileName, lookupEntry, recordEntry, withKeyUrl)
import Nix.Fetch.CacheHome (CacheHome (..), cacheDirectory, fetchCacheDirectory, lazyDownloadCache)
import Nix.Fetch.Kept (fetchKept)
import Nix.Hash (bytesToHexText, sha256Digest)
import Nix.Http (Delivery (..), ETag, Provenance (..), etagBytes, etagFromBytes)
import Nix.Store.Path (StoreDir (..))
import qualified System.Directory as Dir
import qualified System.Environment.Blank as Blank
import System.FilePath (normalise, splitDirectories, takeDirectory, (</>))
import System.IO (IOMode (WriteMode), withBinaryFile)
import qualified System.Info as SI
import qualified System.OsPath as OP
import Test.Harness (TestResult (..), assertEqual, forceRemoveIfExists, quickCheckPasses, runTest, runTestM, testEvalState, textLogger, withEnvVar)
import qualified Test.QuickCheck as QC

-- | An entry of any times, validator, digest and URL the format holds.
genEntry :: QC.Gen Entry
genEntry = Entry <$> QC.arbitrary <*> (etagFromBytes . BS.pack <$> QC.listOf QC.arbitrary) <*> (Downloaded . BS.pack <$> QC.vectorOf 32 QC.arbitrary <*> QC.arbitrary <*> QC.liftArbitrary (T.pack <$> QC.listOf (QC.elements "h:/?=\n%\233")))

-- | A time an entry could be stored at, from the epoch to a long way past
-- now, so sums and differences with a TTL stay in range for the cases
-- that are about the order and not about the limits.
genTime :: QC.Gen Int64
genTime = QC.choose (0, 4000000000)

genTtl :: QC.Gen Word32
genTtl = QC.frequency [(1, pure 0), (1, pure maxBound), (6, QC.choose (1, 100000))]

genKey :: QC.Gen Key
genKey = QC.oneof [FileKey <$> genText <*> genText, TarballKey <$> genText, KeptKey <$> genText]

-- | Text of the characters the parts of a key are told apart by: its
-- length prefix's digits, the colon after it, and a line break.
genText :: QC.Gen T.Text
genText = T.pack <$> QC.listOf (QC.elements "ab:/1 \n")

-- ---------------------------------------------------------------------------
-- When an entry stands for its download
-- ---------------------------------------------------------------------------

-- | The laws of 'entryExpired': a @tarball-ttl@ of 0 expires every entry,
-- and an entry is fresh for exactly the TTL and then no longer (and never
-- fresh again); and what 'decide' does with an entry held, and with none.
testFetchCacheExpiry :: IO [Bool]
testFetchCacheExpiry = do
  putStrLn "fetch/cache-expiry"
  let storedAt time = Entry time Nothing (Downloaded (BS.replicate 32 0) 0 Nothing)
  sequence
    [ runTest "an entry is fresh for exactly the ttl, the second it turns that old included" $
        assertEqual
          "expired at the second of storing, at the ttl and a second past it"
          [False, False, True]
          [entryExpired 10 100 (storedAt 100), entryExpired 10 110 (storedAt 100), entryExpired 10 111 (storedAt 100)],
      runTest "a ttl of 0 expires an entry in the second it is stored" $
        assertEqual "expired" True (entryExpired 0 100 (storedAt 100)),
      runTest "an entry stored after the time it is read at is fresh" $
        assertEqual "fresh" False (entryExpired 10 100 (storedAt 105)),
      runTest "a time and a ttl at the limits do not wrap" $
        assertEqual
          "unwrapped"
          [False, True]
          [entryExpired maxBound maxBound (storedAt maxBound), entryExpired maxBound maxBound (storedAt minBound)],
      runTestM "a ttl of 0 expires every entry" . quickCheckPasses $
        QC.forAll ((,) <$> genEntry <*> QC.arbitrary) $
          \(entry, now) -> entryExpired 0 now entry,
      runTestM "an entry is fresh at the age of its ttl and expired a second later" . quickCheckPasses $
        QC.forAll ((,,) <$> genTime <*> QC.choose (1, 100000) <*> genEntry) $ \(time, ttl, entry) ->
          let stored = entry {entryTime = time}
           in not (entryExpired ttl (time + fromIntegral ttl) stored) && entryExpired ttl (time + fromIntegral ttl + 1) stored,
      runTestM "an entry expired at a time is expired at every later one" . quickCheckPasses $
        QC.forAll ((,,,) <$> genEntry <*> genTtl <*> genTime <*> QC.choose (0, 4000000000)) $ \(entry, ttl, now, later) ->
          not (entryExpired ttl now entry) || entryExpired ttl (now + later) entry,
      runTestM "an entry expired under a longer ttl is expired under a shorter one" . quickCheckPasses $
        QC.forAll ((,,,) <$> genEntry <*> genTtl <*> genTtl <*> genTime) $ \(entry, first, second, now) ->
          let (shorter, longer) = (min first second, max first second)
           in not (entryExpired longer now entry) || entryExpired shorter now entry,
      runTest "with nothing held a download is made" $
        assertEqual "download" Download (decide 3600 100 Nothing),
      runTest "a fresh entry is used with no request" $
        assertEqual "held" (UseHeld (storedAt 100)) (decide 3600 200 (Just (storedAt 100))),
      runTest "an expired entry is revalidated" $
        assertEqual "revalidate" (Revalidate (storedAt 100)) (decide 3600 4000 (Just (storedAt 100))),
      runTest "with a ttl of 0 an entry held is revalidated at once" $
        assertEqual "revalidate" (Revalidate (storedAt 100)) (decide 0 100 (Just (storedAt 100)))
    ]

-- ---------------------------------------------------------------------------
-- The entry's file and the key's name
-- ---------------------------------------------------------------------------

-- | An entry is read back as it was written, a file that is an entry with
-- one thing wrong with it is none, a validator is a header value, and keys
-- that differ in any part are named differently.
testFetchCacheEntries :: IO [Bool]
testFetchCacheEntries = do
  putStrLn "fetch/cache-entries"
  let entry = Entry 1700000000 (etagFromBytes "\"abc\"") (Downloaded (BS.replicate 32 7) 1600000000 Nothing)
      key = FileKey "https://example.org/a" "a"
      hexOf = TE.encodeUtf8 . bytesToHexText
      -- A file as 'encodeEntry' writes one, whose validator line is given.
      withValidatorLine line = BS8.unlines ["nova-nix-download-cache 2", "1700000000", hexOf (BS.replicate 32 7), line, "1600000000", ""]
  sequence
    [ runTestM "an entry is decoded as it was encoded" . quickCheckPasses $
        QC.forAll genEntry $
          \held -> decodeEntry (encodeEntry held) == Just held,
      runTestM "a file that is an entry with one thing wrong with it is none" . quickCheckPasses $
        QC.forAll (genEntry >>= genNearMiss) (isNothing . decodeEntry),
      runTestM "a file that is cut short is none" . quickCheckPasses $
        QC.forAll genEntry $ \held ->
          let whole = encodeEntry held
           in all (\cut -> isNothing (decodeEntry (BS.take cut whole))) [0 .. BS.length whole - 1],
      runTest "a file whose validator is a header value is an entry" $
        assertEqual "validator" (Just entry) (decodeEntry (withValidatorLine (hexOf "\"abc\""))),
      runTest "a file whose validator holds a line break is none" $
        assertEqual "validator" [Nothing, Nothing] [decodeEntry (withValidatorLine (hexOf "a\nb")), decodeEntry (withValidatorLine (hexOf "a\rb"))],
      runTestM "a validator is bytes with no line break, and is its bytes" . quickCheckPasses $
        QC.forAll (BS.pack <$> QC.listOf QC.arbitrary) $ \bytes ->
          let broken = BS.null bytes || BS.any (`elem` [10, 13]) bytes
           in case etagFromBytes bytes of
                Nothing -> broken
                Just validator -> etagBytes validator == bytes && not broken,
      runTest "a file holding text after the entry is none" $
        assertEqual "trailing" Nothing (decodeEntry (encodeEntry entry <> "more\n")),
      runTest "a file of another format is none" $
        assertEqual "magic" Nothing (decodeEntry (BS.drop 1 (encodeEntry entry))),
      runTest "a digest of another length is none" $
        assertEqual "digest" Nothing (decodeEntry (encodeEntry entry {entryDownloaded = Downloaded (BS.replicate 31 7) 0 Nothing})),
      runTest "an entry of the format that says nothing of when the download was last modified is none" $
        assertEqual "earlier" Nothing (decodeEntry (BS8.unlines ["nova-nix-download-cache 1", "1700000000", hexOf (BS.replicate 32 7), hexOf "\"abc\""])),
      runTestM "keys that differ in a part are named differently" . quickCheckPasses $
        QC.forAll ((,) <$> genKey <*> genKey) $
          \(left, right) -> (left == right) == (keyFileName left == keyFileName right),
      runTest "a key's file name is a fixed-length name of lowercase hex digits" $
        assertEqual "name" (64, True) (length (keyFileName key), all (`elem` ("0123456789abcdef" :: String)) (keyFileName key)),
      runTest "a key's parts do not run into each other" $
        assertEqual "distinct" True (keyFileName (FileKey "ab" "c") /= keyFileName (FileKey "a" "bc")),
      runTest "a file and a tarball of one URL have entries of their own" $
        assertEqual "distinct" True (keyFileName (FileKey "https://example.org/a" "source") /= keyFileName (TarballKey "https://example.org/a")),
      runTest "a key under another URL names the same download by that URL" $
        assertEqual "urls" (FileKey "https://example.org/b" "a", TarballKey "https://example.org/b") (withKeyUrl "https://example.org/b" key, withKeyUrl "https://example.org/b" (TarballKey "https://example.org/a"))
    ]

-- | The file of an entry with one thing wrong with it: cut short, text
-- added after it, a byte of one of its lines made one that line cannot
-- hold, or a line break made another byte.
genNearMiss :: Entry -> QC.Gen BS.ByteString
genNearMiss held = QC.oneof [cutShort, extended, brokenLine, lineBreakLost]
  where
    whole = encodeEntry held
    fileLines = BS8.lines whole
    cutShort = (`BS.take` whole) <$> QC.choose (0, BS.length whole - 1)
    extended = (whole <>) . BS.pack <$> QC.listOf1 QC.arbitrary
    -- The times and the base-16 lines hold no letter past f; the first line
    -- holds any byte but the one it has there.
    brokenLine = do
      (index, line) <- QC.elements (filter (not . BS.null . snd) (zip [0 :: Int ..] fileLines))
      at <- QC.choose (0, BS.length line - 1)
      replacement <- QC.elements [char | char <- if index == 0 then ['a' .. 'z'] else ['g' .. 'z'], char /= BS8.index line at]
      pure (BS8.unlines [if number == index then BS8.take at line <> BS8.singleton replacement <> BS8.drop (at + 1) line else other | (number, other) <- zip [0 ..] fileLines])
    lineBreakLost = do
      at <- QC.elements (BS8.elemIndices '\n' whole)
      pure (BS.take at whole <> " " <> BS.drop (at + 1) whole)

-- ---------------------------------------------------------------------------
-- The entry's storage
-- ---------------------------------------------------------------------------

-- | Entries are stored and found by key, a file that cannot be read is
-- none, and a cache that cannot be written says so.
testFetchCacheStorage :: IO [Bool]
testFetchCacheStorage = do
  putStrLn "fetch/cache-storage"
  tmpBase <- Dir.getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-fetch-cache-storage"
      cache = DownloadCache (root </> "cache") defaultTarballTtl
      key = TarballKey "https://example.org/a.tar.gz"
      directoryKey = FileKey "https://example.org/dir" "dir"
      entry = Entry 1700000000 Nothing (Downloaded (BS.replicate 32 1) 1600000000 Nothing)
      other = Entry 1700000100 (etagFromBytes "W/\"x\"") (Downloaded (BS.replicate 32 2) 0 (Just "https://example.org/a-1.tar.gz"))
  bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
    sequence
      [ runTestM "an entry that was never stored is none" $
          assertEqual "absent" Nothing <$> lookupEntry cache key,
        runTestM "a stored entry is found by its key, and another key's is not" $ do
          stored <- recordEntry cache key entry
          found <- lookupEntry cache key
          elsewhere <- lookupEntry cache (withKeyUrl "https://example.org/b.tar.gz" key)
          pure (assertEqual "stored" (Right (), Just entry, Nothing) (either (Left . show) Right stored, found, elsewhere)),
        runTestM "an entry stored again replaces the one before" $ do
          stored <- recordEntry cache key other
          found <- lookupEntry cache key
          pure (assertEqual "replaced" (Right (), Just other) (either (Left . show) Right stored, found)),
        runTestM "an entry is stored where the cache is named, under a directory of its own" $ do
          there <- Dir.doesFileExist (root </> "cache" </> downloadCacheName </> keyFileName key)
          pure (assertEqual "file" True there),
        runTestM "a file that is not an entry is none" $ do
          BS.writeFile (root </> "cache" </> downloadCacheName </> keyFileName key) "garbage"
          assertEqual "garbage" Nothing <$> lookupEntry cache key,
        runTestM "a directory where the entry's file is is none" $ do
          Dir.createDirectoryIfMissing True (root </> "cache" </> downloadCacheName </> keyFileName directoryKey)
          assertEqual "directory" Nothing <$> lookupEntry cache directoryKey,
        runTestM "an entry that cannot be written to its place says so, and leaves nothing beside it" $ do
          stored <- recordEntry cache directoryKey entry
          beside <- Dir.listDirectory (root </> "cache" </> downloadCacheName)
          pure $ case stored of
            Left _ -> assertEqual "left beside" [keyFileName directoryKey] (filter (/= keyFileName key) beside)
            Right () -> Fail "expected a failure to write over a directory",
        runTestM "a cache that cannot be made says so, and the file in its way is as it was" $ do
          BS.writeFile (root </> "occupied") "a file where the cache's directory would be"
          stored <- recordEntry (DownloadCache (root </> "occupied") defaultTarballTtl) key entry
          still <- BS.readFile (root </> "occupied")
          pure $ case stored of
            Left _ -> assertEqual "file kept" "a file where the cache's directory would be" still
            Right () -> Fail "expected a failure to write below a file"
      ]

-- ---------------------------------------------------------------------------
-- Files the cache holds
-- ---------------------------------------------------------------------------

-- | A file kept with its bytes: when a request is made, what it asks, and
-- what stands for a download that fails.
testFetchKept :: IO [Bool]
testFetchKept = do
  putStrLn "fetch/kept"
  tmpBase <- Dir.getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-fetch-kept"
      url = "https://example.org/registry.json"
      moved = "https://example.org/moved.json"
      cacheIn name = DownloadCache (root </> name) 100
      holding bytes = KeptFile (Entry 1700000000 (etagFromBytes "\"a\"") (Downloaded (sha256Digest bytes) 0 Nothing)) bytes
      delivered through etag bytes _ = Right (Delivered (Provenance through (etagFromBytes etag) Nothing) bytes)
      unchanged etag = maybe (Left "asked about no copy") (\(_, file) -> Right (NotModified file (Provenance (url :| []) (etagFromBytes etag) Nothing)))
      failing _ = Left "unable to download"
      -- Fetch at a time, given what the server answers: the bytes, what the
      -- server was asked, by the validator each request had, and what was
      -- said.
      fetchAt cache now answer asked = do
        requests <- newIORef []
        said <- newIORef []
        let download held = answer (held :: Maybe (ETag, KeptFile)) <$ modifyIORef' requests ((etagBytes . fst <$> held) :)
        outcome <- fetchKept (textLogger (\_ line -> modifyIORef' said (line :)) (const (pure ()))) cache now download asked
        (,,) outcome <$> readIORef requests <*> readIORef said
  bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
    sequence
      [ runTestM "a kept file is decoded as it was encoded, whatever its bytes" . quickCheckPasses $
          QC.forAll (BS.pack <$> QC.listOf QC.arbitrary) $
            \bytes -> decodeKept (encodeKept (holding bytes)) == Just (holding bytes),
        runTestM "a kept file cut short, or with other bytes after its entry, is none" . quickCheckPasses $
          QC.forAll ((,) . BS.pack <$> QC.listOf1 QC.arbitrary <*> QC.choose (1, 40)) $
            \(bytes, cut) -> all (isNothing . decodeKept) [BS.dropEnd cut (encodeKept (holding bytes)), encodeKept (holding bytes) <> "x"],
        runTestM "a file is downloaded once in its ttl, and asked about after it" $ do
          let cache = Just (cacheIn "ttl")
          outcomes <-
            sequence
              [ fetchAt cache 1000 (delivered (url :| []) "\"a\"" "one") url,
                fetchAt cache 1100 failing url,
                fetchAt cache 1101 (unchanged "\"b\"") url,
                fetchAt cache 1201 failing url,
                fetchAt cache 1202 (delivered (url :| []) "\"c\"" "two") url,
                fetchAt cache 1302 failing url
              ]
          pure $
            assertEqual
              "outcomes"
              [(Right "one", [Nothing], []), (Right "one", [], []), (Right "one", [Just "\"a\""], []), (Right "one", [], []), (Right "two", [Just "\"b\""], []), (Right "two", [], [])]
              outcomes,
        runTestM "an expired file stands for a download that fails, with a warning, and none held does not" $ do
          let cache = Just (cacheIn "failing")
          none <- fetchAt cache 1000 failing url
          _ <- fetchAt cache 1000 (delivered (url :| []) "\"a\"" "one") url
          expired <- fetchAt cache 5000 failing url
          again <- fetchAt cache 5001 failing url
          let held = (Right "one", [Just "\"a\""], ["warning: unable to download; using cached version"])
          pure (assertEqual "outcomes" [(Left "unable to download", [Nothing], []), held, held] [none, expired, again]),
        runTestM "a file is kept under each URL it was redirected through" $ do
          let cache = Just (cacheIn "moved")
          _ <- fetchAt cache 1000 (delivered (url :| [moved]) "" "one") url
          found <- traverse (fetchAt cache 1001 failing) [url, moved]
          pure (assertEqual "found" [(Right "one", [], []), (Right "one", [], [])] found),
        runTestM "with no cache a file is downloaded each time" $ do
          outcomes <- traverse (\now -> fetchAt Nothing now (delivered (url :| []) "" "one") url) [1000, 1001]
          pure (assertEqual "outcomes" [(Right "one", [Nothing], []), (Right "one", [Nothing], [])] outcomes),
        runTestM "a file that cannot be kept is warned of, and is what was downloaded" $ do
          Dir.createDirectoryIfMissing True root
          BS.writeFile (root </> "in the way") ""
          (outcome, _, said) <- fetchAt (Just (cacheIn "in the way")) 1000 (delivered (url :| []) "" "one") url
          pure (assertEqual "outcome" (Right "one", [True]) (outcome, map ("warning: cannot update the download cache: " `T.isPrefixOf`) said))
      ]

-- ---------------------------------------------------------------------------
-- Where the cache is kept
-- ---------------------------------------------------------------------------

-- | Run an action with variables unset, restoring what they held.
withoutEnvVars :: [String] -> IO a -> IO a
withoutEnvVars names action =
  bracket (traverse Blank.getEnv names) restore (const (traverse_ Blank.unsetEnv names >> action))
  where
    restore saved = traverse_ (\(name, value) -> maybe (Blank.unsetEnv name) (\held -> Blank.setEnv name held True) value) (zip names saved)

-- | The directory each source of it names, as upstream names its cache
-- directory, and that the home they may start from is asked for once, and
-- only when nothing else names the directory; and that the ones this process
-- uses are the run's own.
testFetchCacheHome :: IO [Bool]
testFetchCacheHome = do
  putStrLn "fetch/cache-home"
  let encode text = either (fail . show) pure (OP.encodeUtf text)
      quiet = textLogger (\_ _ -> pure ()) (const (pure ()))
  named <- encode "/c/nix-cache"
  xdg <- encode "/x"
  user <- encode "/h"
  appData <- encode "/l"
  nix <- encode "nix"
  dotCache <- encode ".cache"
  cache <- encode "cache"
  let -- A home that counts how often it is asked for.
      countedHome = do
        asked <- newIORef (0 :: Int)
        pure (asked, modifyIORef' asked (+ 1) >> pure (Right user))
      -- The directory the cache lazily opened for a home is in, asked for
      -- twice, and how often the home was asked for.
      openedTwice = do
        (asked, home) <- countedHome
        open <- lazyDownloadCache quiet defaultTarballTtl home
        first <- open
        second <- open
        count <- readIORef asked
        pure (fmap dcDirectory first, fmap dcDirectory second, count)
  sequence $
    [ runTest "NIX_CACHE_HOME names the directory itself" $
        assertEqual "named" named (cacheDirectory (NixCacheHome named)),
      runTest "XDG_CACHE_HOME holds a directory named nix" $
        assertEqual "xdg" (xdg OP.</> nix) (cacheDirectory (XdgCacheHome xdg)),
      runTest "the home holds .cache, and that nix" $
        assertEqual "home" (user OP.</> dotCache OP.</> nix) (cacheDirectory (HomeCacheHome user)),
      runTest "Local AppData holds nix, and that cache" $
        assertEqual "appdata" (appData OP.</> nix OP.</> cache) (cacheDirectory (LocalAppDataCacheHome appData)),
      -- The ones a group uses that names none.  @normalise@ gives a drive's
      -- letter one case.
      runTestM "the suite's own caches are in the run's directory" $ do
        run <- Dir.getTemporaryDirectory
        (asked, home) <- countedHome
        kept <- join (lazyDownloadCache quiet defaultTarballTtl home)
        noted <- fetchCacheDirectory
        count <- readIORef asked
        let names = splitDirectories . normalise
            directories = map names (noted : map dcDirectory (maybeToList kept))
        pure (assertEqual "in the run's directory" ([True, True], 0) (map (names run `isPrefixOf`) directories, count)),
      -- What a read made once is: run when first asked for and never
      -- again, and not at all when nobody asks.
      runTestM "a read made once runs once however often it is asked for, and not unless it is" $ do
        ran <- newIORef (0 :: Int)
        asked <- readOnce (modifyIORef' ran (+ 1) >> readIORef ran)
        before <- readIORef ran
        first <- asked
        second <- asked
        after <- readIORef ran
        pure (assertEqual "once" (0, 1, 1, 1) (before, first, second, after)),
      runTestM "a named cache directory asks for no home" $ do
        (asked, home) <- countedHome
        open <- lazyDownloadCache quiet defaultTarballTtl home
        found <- withEnvVar "NIX_CACHE_HOME" "/c/nix-cache" open
        count <- readIORef asked
        pure (assertEqual "named" (Just "/c/nix-cache", 0) (dcDirectory <$> found, count))
    ]
      -- A Windows host keeps its cache in Local AppData and never asks for
      -- the home.
      <> [ runTestM "no variable naming the directory, the home is asked for once and the cache is under it" $ do
             (first, second, count) <- withoutEnvVars ["NIX_CACHE_HOME", "XDG_CACHE_HOME"] openedTwice
             pure (assertEqual "home" (Just "/h/.cache/nix", Just "/h/.cache/nix", 1) (first, second, count))
         | SI.os /= "mingw32"
         ]

-- ---------------------------------------------------------------------------
-- The record of a pinned fetch
-- ---------------------------------------------------------------------------

-- | A record is written while another process is part way through writing the
-- same one.  A process may use any name beside the record for that, and here
-- it holds the one a writer without a name of its own would take: GHC refuses
-- a file one of its handles writes to a second one, as Windows refuses one
-- that another process writes.
testFetchRecordIO :: IO [Bool]
testFetchRecordIO = do
  putStrLn "fetch/record"
  tmpBase <- Dir.getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-fetch-record"
      key = "a pinned fetch"
      record = root </> "nova-nix" </> "fetch" </> T.unpack (bytesToHexText (sha256Digest (TE.encodeUtf8 key)))
  bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
    sequence
      [ runTestM "a fetch is recorded while another process writes a file beside its record" . withEnvVar "XDG_CACHE_HOME" root $ do
          Dir.createDirectoryIfMissing True (takeDirectory record)
          st <- testEvalState (StoreDir (root </> "store")) root
          found <- withBinaryFile (record <> ".tmp") WriteMode . const $ runEvalIO st (writeFetchCache key "recorded" *> lookupFetchCache key)
          pure (assertEqual "the record" (Right (Just "recorded")) found)
      ]
