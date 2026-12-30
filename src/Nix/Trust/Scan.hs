{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Reading what a fetched output's bytes hold, for "Nix.Trust".
--
-- A fetched output is one file or a tree of them.  Each file is read for
-- prebuilt code by its header ('codeRead'): an executable image, an object
-- file, or an ar archive, whose members are not read.  A file that is a tar
-- archive is opened too, and each file in it is read the same way; an
-- archive or a compressed file inside it is not opened, nor reported as not
-- read.  A file that is compressed with gzip, bzip2, xz or zstd is
-- decompressed first, as often as it is compressed.  The bytes say which a
-- file is, never its name: a source archive and a prebuilt package share
-- their suffixes.  A symbolic link is not followed: a target inside the
-- tree is read where it is, and one outside it is not part of the output.
--
-- Archives and compressed files are read as @fetchTarball@ reads them
-- ("Nix.Fetch.Tar", "Nix.Compression.Stream").  What is not read is
-- reported, with why, and never counts as free of prebuilt code: a file that
-- cannot be opened or decompressed to its end, one in another archive format
-- the scan knows, an archive that the reader stops in, as it does at a
-- sparse file, and bytes other than zeros after the end of an archive or of
-- a compressed file.  The scan sees what @fetchTarball@ sees, so a member whose
-- headers are not written plainly is reported too: another tar program may
-- read it differently.  What an archive or a compressed file holds beside its
-- files, such as headers and padding, is neither looked at nor reported
-- otherwise, and a file in a format the scan does not know is read as it is.
--
-- A file is read a chunk at a time and never held whole, whatever it is and
-- decompresses to.
module Nix.Trust.Scan
  ( scanFetched,
  )
where

import Control.Exception (IOException, try)
import Control.Monad (unless)
import Control.Monad.State.Strict (StateT, gets, modify', runStateT)
import Control.Monad.Trans (lift)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (find, sort)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import Nix.Builder.Unpack (UnpackLimits (..), defaultUnpackLimits)
import Nix.Compression.Stream (Compression (..), compressionOf, decodingFailure, withWholeDecompressed)
import Nix.ErrorText (ioFailureMessage)
import Nix.Fetch.Archive (compressionLimit, fileChunkBytes, leadBytes, peek)
import Nix.Fetch.Tar (FileStep (..), TarEntry (..), TarFailure (..), TarStep (..), meantAsTar, tarReader)
import Nix.Fetch.Url (bytesToTextLossy)
import Nix.Trust (CodePlace (..), CodeReading, ContentFacts (..), FoundCode (..), UnreadFile (..), codeRead, readChunk, startReading)
import System.Directory (doesDirectoryExist, listDirectory, pathIsSymbolicLink)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), withBinaryFile)

-- ---------------------------------------------------------------------------
-- Formats
-- ---------------------------------------------------------------------------

-- | Archive and compression formats the scan recognises and does not
-- open, each as the report names a file of it and by the bytes such a
-- file starts with.
unopenedFormats :: [(Text, ByteString)]
unopenedFormats =
  [ ("a zip archive", "PK\x03\x04"),
    ("a zip archive", "PK\x05\x06"),
    ("a zip archive", "PK\x07\x08"),
    ("a 7z archive", BS.pack [0x37, 0x7A, 0xBC, 0xAF, 0x27, 0x1C]),
    ("a rar archive", BS.pack [0x52, 0x61, 0x72, 0x21, 0x1A, 0x07]),
    ("a cabinet archive", "MSCF"),
    ("a xar archive", "xar!\0"),
    ("a cpio archive", "070701"),
    ("a cpio archive", "070702"),
    ("a cpio archive", "070707"),
    ("an rpm package", BS.pack [0xED, 0xAB, 0xEE, 0xDB]),
    ("an lzip stream", "LZIP"),
    ("an lz4 stream", BS.pack [0x04, 0x22, 0x4D, 0x18]),
    ("an lzop stream", BS.pack [0x89, 0x4C, 0x5A, 0x4F, 0x00, 0x0D, 0x0A, 0x1A, 0x0A]),
    ("a compress stream", BS.pack [0x1F, 0x9D]),
    ("an OLE compound file, such as an MSI installer", BS.pack [0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1])
  ]

-- | How much each compression of a file may decompress to: the budget
-- @builtin:unpack@ extracts within.
decompressedBudget :: Word64
decompressedBudget = fromIntegral (ulMaxBytes defaultUnpackLimits)

-- | The separator of a path inside a store path, as a NAR and a tar
-- archive write it on every platform.
treeSeparator :: Text
treeSeparator = "/"

-- ---------------------------------------------------------------------------
-- Scanning
-- ---------------------------------------------------------------------------

-- | What a scan finds in one file.
data Finding = Found !FoundCode | Unread !UnreadFile

-- | What the fetched output at this path holds.
scanFetched :: FilePath -> IO ContentFacts
scanFetched root = do
  findings <- scanEntry root []
  pure (ContentFacts [code | Found code <- findings] [unread | Unread unread <- findings])

-- | The findings at a path of the output, given by its components in the
-- tree, none for the output itself.  A directory's entries are read in
-- order of name, so a scan reports its findings in the same order on
-- every run.
scanEntry :: FilePath -> [FilePath] -> IO [Finding]
scanEntry root components = do
  probed <- try ((,) <$> pathIsSymbolicLink here <*> doesDirectoryExist here)
  case probed of
    Left (failure :: IOException) -> pure [unread failure]
    Right (True, _) -> pure []
    Right (False, True) -> do
      listed <- try (listDirectory here)
      case listed of
        Left (failure :: IOException) -> pure [unread failure]
        Right names -> concat <$> traverse (\name -> scanEntry root (components ++ [name])) (sort names)
    Right (False, False) -> either (\(failure :: IOException) -> [unread failure]) id <$> try (scanFile here inTree)
  where
    here = foldl' (</>) root components
    inTree = case components of
      [] -> Nothing
      _ -> Just (T.intercalate treeSeparator (map T.pack components))
    unread failure = Unread (UnreadFile inTree (ioFailureMessage failure))

-- | The findings in one file, named by its path in a fetched tree, or
-- 'Nothing' for a fetched file.
scanFile :: FilePath -> Maybe Text -> IO [Finding]
scanFile path inTree = withBinaryFile path ReadMode (\handle -> decompressed compressionLimit (BS.hGetSome handle fileChunkBytes))
  where
    -- The compressions the bytes announce are removed one inside another, as
    -- many as fetchTarball removes.
    decompressed :: Int -> IO ByteString -> IO [Finding]
    decompressed remaining source =
      decodingFailure (peek leadBytes source) >>= \case
        Left reason -> pure [unread reason]
        Right (lead, replayed) -> case compressionOf lead of
          Uncompressed -> scanContents inTree lead replayed
          compression
            | remaining > 0 -> withWholeDecompressed decompressedBudget compression replayed (decompressed (remaining - 1))
            | otherwise -> pure [unread ("a file compressed more than " <> T.pack (show compressionLimit) <> " times over, which the scan does not open")]
    unread = Unread . UnreadFile inTree

-- | How far a file's contents are read: not to the end yet, to the end, or
-- to where they could not be decompressed.
data Progress = Reading | Ended | Stopped !Text

-- | A file's contents as they are read: how far, and what they are as one
-- file.
data Contents = Contents
  { contentsProgress :: !Progress,
    contentsCode :: !CodeReading
  }

-- | The next chunk of a file's contents, the empty chunk at the end, or
-- 'Nothing' where they could not be decompressed.  Either is given again
-- without another read.
nextChunk :: IO ByteString -> StateT Contents IO (Maybe ByteString)
nextChunk source =
  gets contentsProgress >>= \case
    Ended -> pure (Just BS.empty)
    Stopped _ -> pure Nothing
    Reading ->
      lift (decodingFailure source) >>= \case
        Left reason -> Nothing <$ modify' (\contents -> contents {contentsProgress = Stopped reason})
        Right chunk
          | BS.null chunk -> Just chunk <$ modify' (\contents -> contents {contentsProgress = Ended})
          | otherwise -> Just chunk <$ modify' (\contents -> contents {contentsCode = readChunk (contentsCode contents) chunk})

-- | The findings in a file's contents, given the bytes they start with and a
-- source of all of them: what they are as one file, what the members of a tar
-- archive are, and last why they were not read to the end.  An executable
-- whose bytes also start a tar archive is both.
scanContents :: Maybe Text -> ByteString -> IO ByteString -> IO [Finding]
scanContents inTree lead source = do
  (inside, contents) <- runStateT (findings <* toEnd) (Contents Reading startReading)
  pure $ case contentsProgress contents of
    Stopped reason -> inside ++ [unread reason]
    _ -> [Found (FoundCode kind (maybe FetchedFile TreeFile inTree) digest) | Just (kind, digest) <- [codeRead (contentsCode contents)]] ++ inside
  where
    pull = nextChunk source
    findings
      | meantAsTar lead = tarFindings inTree pull
      | Just (format, _) <- find ((`BS.isPrefixOf` lead) . snd) unopenedFormats = pure [unread (format <> ", which the scan does not open")]
      | otherwise = pure []
    toEnd = pull >>= maybe (pure ()) (\chunk -> unless (BS.null chunk) toEnd)
    unread = Unread . UnreadFile inTree

-- | The findings among a tar archive's members, in archive order, and last
-- why the archive is not read to its end, if the reader stops in it.  The
-- pull gives the archive's next chunk, the empty chunk at its end, or
-- 'Nothing' where it cannot be read on, which is the caller's to report.
-- What a member is is forced before the next is read.
tarFindings :: (Monad m) => Maybe Text -> m (Maybe ByteString) -> m [Finding]
tarFindings inTree pull = members [] tarReader
  where
    -- Findings are held newest first.
    members !found step = case step of
      TarAwait continue -> chunkOr found (members found . continue)
      TarFile entry _ contents -> file found (bytesToTextLossy (tarPath entry)) startReading contents
      TarOther _ _ next -> members found next
      TarDisputed name next -> members (unread ("the headers of its member " <> bytesToTextLossy name <> " are not written plainly, so other tar programs may read it differently") `onto` found) next
      TarDone rest -> afterEnd found rest
      TarFail failure -> stopped found failure
    file !found name !reading step = case step of
      FileAwait continue -> chunkOr found (file found name reading . continue)
      FileChunk chunk rest -> file found name (readChunk reading chunk) rest
      FileEnd next -> members (maybe found (\(kind, digest) -> Found (FoundCode kind (placed name) digest) `onto` found) (codeRead reading)) next
      FileFail failure -> stopped found failure
    afterEnd !found rest
      | BS.any (/= 0) rest = done (unread "other bytes follow the end of the tar archive" `onto` found)
      | otherwise = chunkOr found (\chunk -> if BS.null chunk then done found else afterEnd found chunk)
    chunkOr found continue = pull >>= maybe (done found) continue
    stopped found failure = done (unread ("tar archive stops reading" <> stopReason failure) `onto` found)
    done = pure . reverse
    onto finding found = finding `seq` (finding : found)
    unread = Unread . UnreadFile inTree
    placed member = maybe (ArchiveMember member) (`TreeArchiveMember` member) inTree

-- | Where a tar archive stops reading, if that is in a member with a name,
-- and why.
stopReason :: TarFailure -> Text
stopReason failure = case failure of
  TarUnrecognized -> ": its first header is damaged"
  TarHeaderFailure name reason -> maybe "" ((" at " <>) . bytesToTextLossy) name <> ": " <> reason
  TarDataFailure reason -> ": " <> reason
