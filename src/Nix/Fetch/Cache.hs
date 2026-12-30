{-# LANGUAGE ScopedTypeVariables #-}

-- | What a download left in the cache, and whether it can still stand for
-- the download.
--
-- A fetch that downloads what a URL serves (@builtins.fetchurl@,
-- @builtins.fetchTarball@, a lookup path URL, a flake's tarball input, the
-- page of a forge that names a ref's commit) keeps what it downloaded, as
-- upstream Nix does, by URL, and for @tarball-ttl@ seconds (3600 unless
-- set) answers from that with no request.  Once the time is up it asks the
-- server again, sending the @ETag@ it stored as a validator, and a server
-- that answers 304 Not Modified keeps the stored result current for another
-- @tarball-ttl@ seconds.  The archive a forge makes of a commit is kept as
-- well, by its public URL alone, and is never asked for again.  For any
-- other download every URL it was redirected through is recorded, so a
-- later fetch of any of them finds it.  A result whose store path is no
-- longer valid is no result.
--
-- An entry is what a download made of the body: the time it was stored,
-- the validator, the SHA-256 of the file or of the tree's NAR, which with
-- the name gives the store path the body was added at, and what the store
-- object does not say: when an archive's tree was last modified, and the URL
-- the server says the body stays at.
-- The body itself is the store object, so the cache holds only what is
-- needed to find it, to describe it and to ask whether it is still current.
-- The one body the cache holds itself is that of a file no store has: the
-- global flake registry ("Nix.Fetch.Kept"), which upstream adds to its store.
--
-- This cache differs from upstream's in these ways:
--
-- * Its structure.  Upstream keeps a SQLite database; this is one file
--   per key in a directory of its own, written whole to a new file and
--   renamed into place, read by one read that takes anything unreadable
--   for a miss.  A reader never meets a torn entry, concurrent runs need
--   no lock (the last writer's entry stands, and all of them name valid
--   results; where the host refuses to rename over a file another process
--   has open, as Windows does for a file opened without delete sharing,
--   that writer's entry is warned of and lost instead), and the directory
--   can be deleted at any time.  It lives in the directory upstream keeps
--   its caches in, under a name no upstream release uses, so the two never
--   read each other's data.
-- * What a tarball's entry stands for.  Upstream's holds the hash of a
--   tree in a Git object cache kept beside the database, and a tarball
--   is reused while that cache has the tree.  Here the tree is the store
--   object, so an entry is no result once its store path is collected,
--   and the tarball is downloaded again, within @tarball-ttl@ too.
-- * What names a tarball's store path.  The entry is found by URL alone,
--   as upstream's is, and holds no name, so the store path it stands for
--   is the one the name of the fetch asking gives: a fetch under another
--   name than the one the tree was stored under finds nothing there and
--   downloads.
-- * A cache that cannot be used.  When the cache directory cannot be found
--   or an entry cannot be written, the download is warned of and made
--   anyway, where upstream's fetch fails.
-- * A download that fails its hash.  Upstream records it before the hash
--   is compared; here the hash is compared first and nothing is stored or
--   recorded, so the fetch is made again each time the hash is wrong.
--
-- Whether an entry is fresh is a pure function of the entry, the
-- @tarball-ttl@ and the time given ('entryExpired', 'decide'); the clock
-- is read by the caller.
module Nix.Fetch.Cache
  ( -- * The cache
    DownloadCache (..),
    defaultTarballTtl,
    downloadCacheName,

    -- * Keys
    Key (..),
    withKeyUrl,
    keyFileName,

    -- * Entries
    Entry (..),
    Downloaded (..),
    entryExpired,
    notModifiedETag,
    Decision (..),
    decide,
    encodeEntry,
    decodeEntry,

    -- * Files the cache holds
    KeptFile (..),
    encodeKept,
    decodeKept,

    -- * Storage
    lookupEntry,
    recordEntry,
    lookupKept,
    recordKept,
  )
where

import Control.Exception (IOException, try)
import Control.Monad (guard)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Int (Int64)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import Nix.CacheDirectory (writeCacheFile)
import Nix.Hash (bytesToHexText, hexToBytes, sha256Digest)
import Nix.Http (ETag, etagBytes, etagFromBytes)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

-- ---------------------------------------------------------------------------
-- The cache
-- ---------------------------------------------------------------------------

-- | Where a session keeps its downloads and how long they stand for a
-- download.
data DownloadCache = DownloadCache
  { -- | The directory upstream keeps its caches in, which the entries'
    -- own directory ('downloadCacheName') is in.
    dcDirectory :: !FilePath,
    -- | Upstream's @tarball-ttl@: the seconds an entry is fresh for.
    dcTtl :: !Word32
  }
  deriving (Eq, Show)

-- | Upstream's default @tarball-ttl@: an hour.
defaultTarballTtl :: Word32
defaultTarballTtl = 3600

-- | The directory of the entries, in the directory the cache is in.  No
-- upstream release names anything so.
downloadCacheName :: FilePath
downloadCacheName = "nova-nix-fetcher-v1"

-- ---------------------------------------------------------------------------
-- Keys
-- ---------------------------------------------------------------------------

-- | What names an entry: a downloaded file, the tree an archive unpacks to,
-- or a file the cache holds.  No two share an entry, since one URL can be
-- fetched in each way.  Of the first two an entry says the store holds what its
-- digest and the name of the fetch give, and the store is asked, so an entry
-- made for one store is no result in another that does not hold it.
data Key
  = -- | A downloaded file: its URL and the name it is added to the store
    -- under, which one URL's body has several of.
    FileKey !Text !Text
  | -- | An unpacked archive: its URL alone.
    TarballKey !Text
  | -- | A file the cache holds itself: its URL alone.
    KeptKey !Text
  deriving (Eq, Show)

-- | The key of the same download as another URL names it: a URL the
-- download was redirected through.
withKeyUrl :: Text -> Key -> Key
withKeyUrl url key = case key of
  FileKey _ name -> FileKey url name
  TarballKey _ -> TarballKey url
  KeptKey _ -> KeptKey url

-- | The name of a key's file: the SHA-256 of its parts, each led by its
-- length so no two keys spell alike, in lowercase base-16.
keyFileName :: Key -> FilePath
keyFileName key = T.unpack (bytesToHexText (sha256Digest (BS.concat (map part parts))))
  where
    parts = case key of
      FileKey url name -> ["file", url, name]
      TarballKey url -> ["tarball", url]
      KeptKey url -> ["kept", url]
    part text = let bytes = TE.encodeUtf8 text in BS8.pack (show (BS.length bytes)) <> ":" <> bytes

-- ---------------------------------------------------------------------------
-- Entries
-- ---------------------------------------------------------------------------

-- | What a download left.
data Entry = Entry
  { -- | When it was stored, in seconds since the epoch.
    entryTime :: !Int64,
    -- | What the server called the body, to ask it whether that is still
    -- the body.
    entryETag :: !(Maybe ETag),
    entryDownloaded :: !Downloaded
  }
  deriving (Eq, Show)

-- | What was downloaded.
data Downloaded = Downloaded
  { -- | The SHA-256 of the file, or of the NAR of the tree: with the name
    -- and the store directory, the store path the body was added at.
    downloadedDigest :: !BS.ByteString,
    -- | When it was last modified, in seconds since the epoch: 0 where its
    -- archive says nothing later, and for a file, of which nothing says so.
    downloadedModified :: !Int64,
    -- | The URL the server says it stays at, whatever the one it was
    -- downloaded from goes on to serve, if the server names one.
    downloadedImmutable :: !(Maybe Text)
  }
  deriving (Eq, Show)

-- | Whether an entry has stopped standing for its download at a time:
-- upstream's rule, that it has when the @tarball-ttl@ is 0 or its age
-- passes the @tarball-ttl@.  An entry is fresh for exactly @tarball-ttl@
-- seconds, the second it turns that old included.
entryExpired :: Word32 -> Int64 -> Entry -> Bool
entryExpired ttl now entry = ttl == 0 || toInteger (entryTime entry) + toInteger ttl < toInteger now

-- | What a download does with what the cache held for it.
data Decision
  = -- | Nothing was held: download.
    Download
  | -- | A fresh entry was held: use it, with no request.
    UseHeld !Entry
  | -- | An expired entry was held: ask the server whether it is still
    -- current, with its validator when it has one, and use it when so.
    Revalidate !Entry
  deriving (Eq, Show)

-- | What to do for the entry held, if any, under a @tarball-ttl@, at a
-- time.
decide :: Word32 -> Int64 -> Maybe Entry -> Decision
decide ttl now held = case held of
  Nothing -> Download
  Just entry
    | entryExpired ttl now entry -> Revalidate entry
    | otherwise -> UseHeld entry

-- | The validator an entry holds once a server has answered 304 to its
-- request, given the @ETag@ that response carried, if any.  A file's entry
-- takes the response's, so a server that omits it leaves none; a tarball's
-- keeps the one it had.
notModifiedETag :: Key -> Entry -> Maybe ETag -> Maybe ETag
notModifiedETag key entry answered = case key of
  FileKey _ _ -> answered
  TarballKey _ -> entryETag entry
  KeptKey _ -> answered

-- | The first line of an entry's file, which names the format.  An entry of
-- another format is none, so one that says less than an entry has to is
-- downloaded again.
entryMagic :: BS.ByteString
entryMagic = "nova-nix-download-cache 2"

-- | An entry as its file holds it: the format, the time it was stored in
-- decimal, the digest and the validator in base-16 (a validator is the
-- server's bytes), the time of the last modification in decimal, and the URL
-- it stays at in base-16 after an equals sign, a line each.  A line for a
-- validator or a URL that is missing is empty.
encodeEntry :: Entry -> BS.ByteString
encodeEntry entry =
  BS8.unlines
    [ entryMagic,
      BS8.pack (show (entryTime entry)),
      hex (downloadedDigest downloaded),
      maybe BS.empty (hex . etagBytes) (entryETag entry),
      BS8.pack (show (downloadedModified downloaded)),
      maybe BS.empty (("=" <>) . hex . TE.encodeUtf8) (downloadedImmutable downloaded)
    ]
  where
    downloaded = entryDownloaded entry
    hex = TE.encodeUtf8 . bytesToHexText

-- | The entry a file holds, or nothing for anything that 'encodeEntry'
-- did not write: the wrong format, a missing line, a time or a digest that
-- does not read, a validator that no server could have sent (one with a
-- line break, which a request could not carry), or text after the last
-- line.
decodeEntry :: BS.ByteString -> Maybe Entry
decodeEntry bytes = case BS8.split '\n' bytes of
  [magic, time, digest, validator, modified, immutable, trailing]
    | magic == entryMagic,
      BS.null trailing,
      Just stored <- seconds time,
      Just newest <- seconds modified,
      Just sum256 <- unhex digest,
      BS.length sum256 == digestBytes,
      Just held <- unhex validator,
      Just etag <- if BS.null held then Just Nothing else Just <$> etagFromBytes held,
      Just stays <- if BS.null immutable then Just Nothing else Just <$> url immutable ->
        Just (Entry stored etag (Downloaded sum256 newest stays))
  _ -> Nothing
  where
    unhex = hexToBytes . TE.decodeUtf8Lenient
    url line = BS8.stripPrefix "=" line >>= unhex >>= either (const Nothing) Just . TE.decodeUtf8'
    seconds line = case BS8.readInteger line of
      Just (count, unread) | BS.null unread -> toInt64 count
      _ -> Nothing
    toInt64 n
      | n < toInteger (minBound :: Int64) || n > toInteger (maxBound :: Int64) = Nothing
      | otherwise = Just (fromInteger n)

-- | The length of a SHA-256 digest.
digestBytes :: Int
digestBytes = 32

-- | The lines 'encodeEntry' writes.
entryLines :: Int
entryLines = 6

-- ---------------------------------------------------------------------------
-- Files the cache holds
-- ---------------------------------------------------------------------------

-- | A downloaded file with its bytes, whose SHA-256 its entry has.
data KeptFile = KeptFile
  { keptEntry :: !Entry,
    keptBytes :: !BS.ByteString
  }
  deriving (Eq, Show)

-- | A file as the cache holds it: its entry, then its bytes, so that one
-- rename puts both in place.
encodeKept :: KeptFile -> BS.ByteString
encodeKept file = encodeEntry (keptEntry file) <> keptBytes file

-- | The file the bytes hold, or nothing where they hold no entry, or other
-- bytes after it than the entry says.
decodeKept :: BS.ByteString -> Maybe KeptFile
decodeKept held = do
  end <- listToMaybe (drop (entryLines - 1) (BS8.elemIndices '\n' held))
  let (header, bytes) = BS.splitAt (end + 1) held
  entry <- decodeEntry header
  KeptFile entry bytes <$ guard (sha256Digest bytes == downloadedDigest (entryDownloaded entry))

-- ---------------------------------------------------------------------------
-- Storage
-- ---------------------------------------------------------------------------

-- | The entry a key names, if the cache has one that reads.  An entry
-- that is absent, that cannot be read, or that is not what 'encodeEntry'
-- writes is none: the cache is only a way to skip a download.
lookupEntry :: DownloadCache -> Key -> IO (Maybe Entry)
lookupEntry = lookupAs decodeEntry

-- | The file a key names, if the cache holds it whole, as 'lookupEntry' finds
-- an entry.
lookupKept :: DownloadCache -> Key -> IO (Maybe KeptFile)
lookupKept = lookupAs decodeKept

-- | What a key's file reads as, where it is there and reads.
lookupAs :: (BS.ByteString -> Maybe a) -> DownloadCache -> Key -> IO (Maybe a)
lookupAs decode cache key = do
  contents <- try (BS.readFile (entryPath cache key))
  pure $ case contents of
    Left (_ :: IOException) -> Nothing
    Right bytes -> decode bytes

-- | Store the entry a key names, replacing any, whole or not at all.  A
-- failure is the caller's to tell of, since a download that could not be
-- kept is still a download.
recordEntry :: DownloadCache -> Key -> Entry -> IO (Either IOException ())
recordEntry cache key = recordBytes cache key . encodeEntry

-- | Store the file a key names, as 'recordEntry' stores an entry.
recordKept :: DownloadCache -> Key -> KeptFile -> IO (Either IOException ())
recordKept cache key = recordBytes cache key . encodeKept

-- | Write a key's file, in the entries' directory, made where there is none.
recordBytes :: DownloadCache -> Key -> BS.ByteString -> IO (Either IOException ())
recordBytes cache key bytes =
  try (createDirectoryIfMissing True (entriesDirectory cache) >> writeCacheFile (entryPath cache key) bytes)

-- | The directory the entries are in.
entriesDirectory :: DownloadCache -> FilePath
entriesDirectory cache = dcDirectory cache </> downloadCacheName

-- | The file a key's entry is in.
entryPath :: DownloadCache -> Key -> FilePath
entryPath cache key = entriesDirectory cache </> keyFileName key
