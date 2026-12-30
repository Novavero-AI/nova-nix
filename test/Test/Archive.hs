{-# LANGUAGE LambdaCase #-}

-- | Tests of fetched archives: the tar reader, the tar sink's rules, a
-- tree's NAR, and @builtins.fetchTarball@ unpacking in process, each as
-- upstream reads and places an archive's entries.
module Test.Archive
  ( testTarReader,
    testTarSink,
    testTarTimes,
    testArchiveProperties,
    testFetchTarballIO,
    archiveOf,
    directory,
    executable,
    file,
    hardLink,
    narEntryOf,

    -- * Hand-written archives
    Magic (..),
    headerBlock,
    withChecksum,
    member,
    longLink,
    paxBytes,
    endMark,
  )
where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Archive.Tar.Entry as TarEntry
import qualified Codec.Compression.GZip as GZip
import Control.Exception (evaluate)
import Control.Monad (void)
import Control.Monad.State.Strict (State, evalState, gets, modify, state)
import Data.Bifunctor (bimap, second)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Unsafe as BSU
import Data.Char (toLower)
import Data.Either (fromRight)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign.Ptr (minusPtr)
import Nix.Compression.Stream (Compression (Bzip2, Uncompressed), compressionOf)
import Nix.Eval (unrestrictedPolicy)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.IO (newEvalStateWith)
import Nix.Fetch.Archive (Allowance (..), ArchiveEntry (..), ArchiveNode (..), ArchiveSink, DatedTree (..), FetchFailure (..), Finish, Opening (..), Unpacking (..), drainFile, emptySink, finishDated, finishSink, limitedSink, readArchive, sinkEntry, sinkRemainingBytes, unpackArchive, unpackDirectory)
import Nix.Fetch.Tar (TarFailure (..), TarStep (..), tarReader)
import Nix.Fetch.Tree (Blob (..), NarPiece (..), Tree (..), blobFile, dereferenceSingleton, narPieces)
import Nix.Hash (FileIngestionMethod (..), makeFixedOutputPath, sha256Digest)
import Nix.Logger (EscapeFilter (..), Level (..), filterLogLine)
import Nix.Store.CaseSensitive (probeCaseSensitivity, volumeCaseHack)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Path (StoreDir (..), storePathToFilePath)
import qualified NovaCache.Hash as Hash
import qualified NovaCache.NAR as NAR
import qualified NovaCache.Zstd as Zstd
import Numeric (showOct)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, evalNixIOIn, evalNixIOStore, fetchedStorePath, fileUrlOf, forceRemoveIfExists, quickCheckPasses, runTest, runTestM, testSessionStore, textLogger, whileUnreadable, withEnvVar)
import qualified Test.QuickCheck as QC
import Test.Zip (deflated, directoryMember, gitArchive, stored, withMode, zipOf)

-- ---------------------------------------------------------------------------
-- Driving the reader over bytes in memory
-- ---------------------------------------------------------------------------

-- | Unpack an archive's bytes, fed in the chunks given, with each file's
-- contents as its blob.
unpackChunks :: [ByteString] -> ([Text], Either FetchFailure (Tree ByteString))
unpackChunks = unpackChunksTo finishSink

-- | 'unpackChunks' for what the finish makes of the entries.
unpackChunksTo :: Finish ByteString result -> [ByteString] -> ([Text], Either FetchFailure result)
unpackChunksTo finish chunks = evalState (readArchive (Unpacking OpenedStream finish Unbounded (const 0)) pull store) (chunks, [])
  where
    pull :: State ([ByteString], [ByteString]) (Either Text ByteString)
    pull = state $ \(remaining, held) -> case remaining of
      chunk : rest -> (Right chunk, (rest, held))
      [] -> (Right BS.empty, ([], held))
    store _ _ _ _ contents = do
      modify (\(remaining, _) -> (remaining, []))
      after <- drainFile pull (\bytes -> Right <$> modify (second (bytes :))) contents
      held <- gets snd
      pure ((,) (BS.concat (reverse held)) <$> after)

-- | Unpack an archive's bytes in one chunk.
unpackBytes :: BL.ByteString -> ([Text], Either FetchFailure (Tree ByteString))
unpackBytes = unpackChunks . BL.toChunks

-- | The tree an archive unpacks to, or why it does not.
treeOf :: BL.ByteString -> Either FetchFailure (Tree ByteString)
treeOf = snd . unpackBytes

-- | An archive the tar package writes, long names and link targets as GNU
-- entries.
archiveOf :: [Tar.GenEntry BL.ByteString FilePath FilePath] -> BL.ByteString
archiveOf = Tar.write . concatMap Tar.encodeLongNames

file :: FilePath -> BL.ByteString -> Tar.GenEntry BL.ByteString FilePath FilePath
file = TarEntry.fileEntry

executable :: FilePath -> BL.ByteString -> Tar.GenEntry BL.ByteString FilePath FilePath
executable path contents = (TarEntry.fileEntry path contents) {TarEntry.entryPermissions = TarEntry.executableFilePermissions}

directory :: FilePath -> Tar.GenEntry BL.ByteString FilePath FilePath
directory = TarEntry.directoryEntry

symlink :: FilePath -> FilePath -> Tar.GenEntry BL.ByteString FilePath FilePath
symlink path target = TarEntry.simpleEntry path (Tar.SymbolicLink target)

hardLink :: FilePath -> FilePath -> Tar.GenEntry BL.ByteString FilePath FilePath
hardLink path target = TarEntry.simpleEntry path (Tar.HardLink target)

-- | An entry of another type, with its body, as a pax or global header is.
special :: Char -> FilePath -> BL.ByteString -> Tar.GenEntry BL.ByteString FilePath FilePath
special flag path body = TarEntry.simpleEntry path (Tar.OtherEntryType flag body (BL.length body))

-- | A pax body of records, each with its length counted as pax counts it:
-- the digits of the length are part of the record.
paxBody :: [(ByteString, ByteString)] -> BL.ByteString
paxBody = BL.fromStrict . BS.concat . map record
  where
    record (key, value) =
      let rest = " " <> key <> "=" <> value <> "\n"
       in BC.pack (show (recordLength (BS.length rest))) <> rest
    recordLength restLength =
      let guess = restLength + digits restLength
       in if digits guess == digits restLength then guess else guess + 1
    digits = length . show

-- | A directory of entries.
dir :: [(ByteString, Tree blob)] -> Tree blob
dir = TreeDirectory . Map.fromList

-- ---------------------------------------------------------------------------
-- Archives written by hand
-- ---------------------------------------------------------------------------

-- | The magic a hand-written header carries: POSIX's, GNU's, POSIX's with
-- a version that is not its own, or none.
data Magic = MagicUstar | MagicGnu | MagicOddVersion | MagicNone

-- | The bytes of a block that a header's size does not fill, to the width.
padTo :: Int -> ByteString -> ByteString
padTo width bytes = BS.take width bytes <> BS.replicate (width - BS.length bytes) 0

-- | A number as the octal field of the width holds one.
octal :: Int -> Int -> ByteString
octal width number = BC.pack (replicate (width - 1 - length digits) '0' <> digits) <> BS.singleton 0
  where
    digits = showOct number ""

-- | A header block with its checksum filled in: its type flag, name, size
-- and link target.
headerBlock :: Magic -> Char -> ByteString -> Int -> ByteString -> ByteString
headerBlock magic flag name size link = withChecksum (padTo 512 unsummed)
  where
    unsummed =
      BS.concat
        [ padTo 100 name,
          "0000644\0",
          "0000000\0",
          "0000000\0",
          octal 12 size,
          octal 12 0,
          BC.replicate 8 ' ',
          BC.singleton flag,
          padTo 100 link,
          stamp
        ]
    stamp = case magic of
      MagicUstar -> "ustar\0" <> "00"
      MagicGnu -> "ustar " <> " \0"
      MagicOddVersion -> "ustar\0" <> "01"
      MagicNone -> BS.replicate 8 0

-- | A header block whose checksum field, spaces until now, holds the sum
-- of the block's bytes.
withChecksum :: ByteString -> ByteString
withChecksum block = BS.take 148 block <> checksum <> BS.drop 156 block
  where
    checksum = BC.pack (replicate (6 - length digits) '0' <> digits) <> "\0 "
    digits = showOct (BS.foldl' (\total byte -> total + fromIntegral byte) (0 :: Int) block) ""

-- | A header block with another mode field, of 8 bytes.
withModeField :: ByteString -> ByteString -> ByteString
withModeField mode block = withChecksum (BS.take 100 block <> mode <> BS.take 40 (BS.drop 108 block) <> BC.replicate 8 ' ' <> BS.drop 156 block)

-- | A body padded to whole blocks.
blocks :: ByteString -> ByteString
blocks body = body <> BS.replicate (negate (BS.length body) `mod` 512) 0

-- | A member: its header, with the size of the body, and the body.
member :: Magic -> Char -> ByteString -> ByteString -> ByteString -> ByteString
member magic flag name link body = headerBlock magic flag name (BS.length body) link <> blocks body

-- | A GNU long link header holding a target.
longLink :: ByteString -> ByteString
longLink target = member MagicGnu 'K' "././@LongLink" "" (target <> "\0")

-- | The two blocks that end an archive.
endMark :: ByteString
endMark = BS.replicate 1024 0

-- | A pax body, as strict bytes.
paxBytes :: [(ByteString, ByteString)] -> ByteString
paxBytes = BL.toStrict . paxBody

-- | An archive's bytes unpacked in one chunk.
unpackRaw :: ByteString -> ([Text], Either FetchFailure (Tree ByteString))
unpackRaw bytes = unpackChunks [bytes]

-- | What an archive's bytes refuse with, or the tree.
treeOfRaw :: ByteString -> Either Text (Tree ByteString)
treeOfRaw = either (Left . fetchMessage) Right . snd . unpackRaw

-- | What the reader is doing once chunks are fed: waiting for the next, stopped,
-- or going on with an entry.
data Standing = Waiting | Stopped TarFailure | Moving
  deriving (Eq, Show)

standingAfter :: [ByteString] -> Standing
standingAfter = go tarReader
  where
    go step chunks = case step of
      TarAwait continue -> case chunks of
        [] -> Waiting
        chunk : rest -> go (continue chunk) rest
      TarFail failure -> Stopped failure
      _ -> Moving

-- | Every name and link target a tree holds.
namesIn :: Tree blob -> [ByteString]
namesIn tree = case tree of
  TreeDirectory entries -> concatMap (\(name, sub) -> name : namesIn sub) (Map.toList entries)
  TreeSymlink target -> [target]
  TreeFile _ _ -> []

-- | Whether a name's bytes are a slice of a chunk's memory.
withinChunk :: ByteString -> ByteString -> IO Bool
withinChunk chunk name =
  BSU.unsafeUseAsCStringLen chunk $ \(chunkStart, chunkLength) ->
    BSU.unsafeUseAsCStringLen name $ \(nameStart, _) ->
      let offset = nameStart `minusPtr` chunkStart
       in pure (offset >= 0 && offset < chunkLength)

-- ---------------------------------------------------------------------------
-- The reader
-- ---------------------------------------------------------------------------

-- | The tar formats libarchive reads, and its refusals.
testTarReader :: IO [Bool]
testTarReader = do
  putStrLn "fetch/tar-reader"
  sequence
    [ runTest "a ustar archive's files, directories and links unpack" $
        assertEqual
          "tree"
          (Right (dir [("a", TreeFile False "one"), ("bin", dir [("run", TreeFile True "#!")]), ("empty", dir []), ("link", TreeSymlink "a")]))
          (treeOf (archiveOf [file "top/a" "one", directory "top/bin", executable "top/bin/run" "#!", symlink "top/link" "a", directory "top/empty"])),
      runTest "a long name is a GNU long name, and a long path a ustar prefix" $
        let long = replicate 120 'n'
            deep = replicate 60 'd' <> "/" <> replicate 60 'e' <> "/f"
         in assertEqual
              "tree"
              (Right (dir [(BC.pack long, TreeFile False "long"), (BC.pack (replicate 60 'd'), dir [(BC.pack (replicate 60 'e'), dir [("f", TreeFile False "deep")])]), ("t", TreeSymlink (BC.pack (replicate 150 't')))]))
              (treeOf (archiveOf [file long "long", file deep "deep", symlink "t" (replicate 150 't')])),
      runTest "a pax header names the path of the entry after it" $
        assertEqual
          "tree"
          (Right (dir [("named by pax", TreeFile False "pax"), ("other", TreeFile False "o")]))
          (treeOf (archiveOf [special 'x' "PaxHeader" (paxBody [("path", "named by pax"), ("mtime", "1234567.5")]), file "ignored" "pax", file "other" "o"])),
      runTest "a pax header's size is the entry's size" $
        assertEqual
          "tree"
          (Right (dir [("f", TreeFile False "abc"), ("g", TreeFile False "y")]))
          (treeOfRaw (member MagicUstar 'x' "PaxHeader" "" (paxBytes [("size", "3")]) <> headerBlock MagicUstar '0' "f" 0 "" <> blocks "abc" <> member MagicUstar '0' "g" "" "y" <> endMark)),
      runTest "a pax global header is passed over, as GitHub's archives carry one" $
        assertEqual
          "tree"
          (Right (dir [("f", TreeFile False "x")]))
          (treeOf (archiveOf [special 'g' "pax_global_header" (paxBody [("comment", "2aae6c35c94fcfb415dbe95f408b9ce91ee846ed")]), directory "repo", file "repo/f" "x"])),
      runTest "a pax global header that sets what an entry would be is refused" $
        let refusedKey key = assertEqual (T.pack (BC.unpack key)) (Left ("cannot get archive member name: Unsupported pax global extended header attribute '" <> T.pack (BC.unpack key) <> "'")) (treeOfRaw (member MagicUstar 'g' "pax_global_header" "" (paxBytes [("comment", "c"), (key, "v")]) <> member MagicUstar '0' "f" "" "x" <> endMark))
         in allFailures (map refusedKey ["path", "linkpath", "size", "mtime", "atime", "ctime", "uid", "gid", "uname", "gname", "hdrcharset", "GNU.sparse", "GNU.sparse.major", "LIBARCHIVE.creationtime", "LIBARCHIVE.xattr.user.k", "SCHILY.xattr.user.k", "SCHILY.realsize", "SUN.holesdata"]),
      runTest "a pax global header of other attributes is accepted" $
        let acceptedKey key = assertEqual (T.pack (BC.unpack key)) (Right (dir [("f", TreeFile False "x")])) (treeOfRaw (member MagicUstar 'g' "pax_global_header" "" (paxBytes [(key, "v")]) <> member MagicUstar '0' "f" "" "x" <> endMark))
         in allFailures (map acceptedKey ["comment", "SCHILY.xattr", "LIBARCHIVE.other", "vendor.key"]),
      runTest "an empty pax global header is refused" $
        assertEqual "refused" (Left "cannot get archive member name: Invalid empty pax global extended header") (treeOfRaw (member MagicUstar 'g' "pax_global_header" "" "" <> member MagicUstar '0' "f" "" "x" <> endMark)),
      runTest "a malformed record in a pax global header warns, naming the entry after it" $
        assertEqual
          "unpacked"
          (["getting archive member 'f': Ignoring malformed pax attributes: malformed attribute size field"], Right (dir [("f", TreeFile False "x")]))
          (unpackRaw (member MagicUstar 'g' "pax_global_header" "" "x9 comment=c\n" <> member MagicUstar '0' "f" "" "x" <> endMark)),
      runTest "a pax body is read as it arrives, so a refused global attribute stops the reader before the rest of the body" $
        let body = paxBytes [("path", "x"), ("comment", BC.replicate 1990 'c')]
            refusal = TarHeaderFailure Nothing "Unsupported pax global extended header attribute 'path'"
         in assertEqual "standing" (Stopped refusal) (standingAfter [headerBlock MagicUstar 'g' "pax_global_header" (BS.length body) "", BS.take 700 body]),
      runTest "a malformed pax record warns, naming the member, and is ignored" $
        assertEqual
          "unpacked"
          (["getting archive member 'f': Ignoring malformed pax attributes: malformed attribute size field"], Right (dir [("f", TreeFile False "x"), ("g", TreeFile False "y")]))
          (unpackBytes (archiveOf [special 'x' "PaxHeader" "x9 path=no\n", file "f" "x", file "g" "y"])),
      runTest "a malformed pax record drops the names before it" $
        assertEqual
          "unpacked"
          (["getting archive member 'f': Ignoring malformed pax attributes: malformed attribute size field"], Right (dir [("f", TreeFile False "x")]))
          (unpackRaw (member MagicUstar 'x' "PaxHeader" "" (paxBytes [("path", "named")] <> "x9 comment=c\n") <> member MagicUstar '0' "f" "" "x" <> endMark)),
      runTest "a pax value is applied before its record's newline is checked" $
        assertEqual
          "unpacked"
          (["getting archive member 'f': Malformed pax attributes"], Right (dir [("f", TreeFile False "abc"), ("g", TreeFile False "y")]))
          (unpackRaw (member MagicUstar 'x' "PaxHeader" "" "9 size=3X" <> headerBlock MagicUstar '0' "f" 0 "" <> blocks "abc" <> member MagicUstar '0' "g" "" "y" <> endMark)),
      runTest "a pax path past a mebibyte is not applied" $
        let (warnings, tree) = unpackRaw (member MagicUstar 'x' "PaxHeader" "" (paxBytes [("path", BC.replicate 1048577 'p')]) <> member MagicUstar '0' "f" "" "x" <> endMark)
         in assertEqual "unpacked" (1, Right (dir [("f", TreeFile False "x")])) (length warnings, tree),
      runTest "a hard link entry names its target" $
        assertEqual
          "tree"
          (Right (dir [("a", TreeFile False "same"), ("b", TreeFile False "same")]))
          (treeOf (archiveOf [file "a" "same", hardLink "b" "a"])),
      runTest "a ustar hard link keeps no body, whatever size its header holds" $
        assertEqual
          "tree"
          (Right (dir [("a", TreeFile False "same"), ("l", TreeFile False "same")]))
          (treeOfRaw (member MagicUstar '0' "a" "" "same" <> headerBlock MagicUstar '1' "l" 512 "a")),
      runTest "a hard link whose header the bidder does not take keeps its body" $
        assertEqual
          "tree"
          (Right (dir [("a", TreeFile False "same"), ("b", TreeFile False "b"), ("l", TreeFile False "same")]))
          (treeOfRaw (member MagicUstar '0' "a" "" "same" <> headerBlock MagicOddVersion '1' "l" 512 "a" <> BS.replicate 512 0x7a <> member MagicUstar '0' "b" "" "b" <> endMark)),
      runTest "a link a GNU long link header gives is a hard link on a regular entry" $
        assertEqual
          "tree"
          (Right (dir [("a", TreeFile False "same"), ("b", TreeFile False "same")]))
          (treeOfRaw (member MagicGnu '0' "a" "" "same" <> longLink "a" <> member MagicGnu '0' "b" "" "" <> endMark)),
      runTest "a pax linkpath is a hard link on a directory entry" $
        assertEqual
          "tree"
          (Right (dir [("a", TreeFile False "same"), ("d", TreeFile False "same")]))
          (treeOfRaw (member MagicUstar '0' "a" "" "same" <> member MagicUstar 'x' "PaxHeader" "" (paxBytes [("linkpath", "a")]) <> member MagicUstar '5' "d/" "" "" <> endMark)),
      runTest "a GNU long link header gives a symlink its target" $
        assertEqual
          "tree"
          (Right (dir [("s", TreeSymlink (BC.replicate 150 't'))]))
          (treeOfRaw (longLink (BC.replicate 150 't') <> member MagicGnu '2' "s" "" "" <> endMark)),
      runTest "a long link header past a mebibyte gives no link, with a warning" $
        assertEqual
          "unpacked"
          (["getting archive member 'f': Special header too large: 1048577 > 1MiB"], Right (dir [("f", TreeFile False "x")]))
          (unpackRaw (member MagicGnu 'K' "././@LongLink" "" (BC.replicate 1048577 'k') <> member MagicGnu '0' "f" "" "x" <> endMark)),
      runTest "a regular entry whose name ends in a slash is a directory" $
        assertEqual
          "tree"
          (Right (dir [("d", dir [("f", TreeFile False "x")]), ("g", TreeFile False "y")]))
          (treeOf (archiveOf [(file "d/" "") {TarEntry.entryTarPath = "d/"}, file "d/f" "x", file "g" "y"])),
      runTest "an entry that continues a file of an earlier volume is what its mode says" $
        let continued mode name body = withModeField mode (headerBlock MagicGnu 'M' name (BS.length body) "") <> blocks body
            unpacked mode name = treeOfRaw (continued mode name "rest" <> member MagicGnu '0' "g" "" "y" <> endMark)
            besides entry = Right (dir (entry : [("g", TreeFile False "y")]))
         in allFailures
              [ assertEqual "no type" (Left "file 'f' in tarball has unsupported file type 0") (unpacked "0000644\0" "f"),
                assertEqual "a regular file" (besides ("f", TreeFile False "rest")) (unpacked "0100644\0" "f"),
                assertEqual "an executable" (besides ("f", TreeFile True "rest")) (unpacked "0100755\0" "f"),
                assertEqual "a directory" (besides ("d", dir [])) (unpacked "0040755\0" "d"),
                assertEqual "a symlink, which has no target" (Left "file 's' in tarball has unsupported file type 40960") (unpacked "0120777\0" "s")
              ],
      runTest "an empty input is an empty archive" $
        assertEqual "unpacked" ([], Right (dir [])) (unpackBytes BL.empty),
      runTest "bytes that are not an archive are refused as libarchive refuses them" $
        assertEqual "refused" (Left "Failed to open archive (Unrecognized archive format)") (treeOfRaw "this is not a tar archive"),
      runTest "a page of markup is refused as no archive, not as a damaged one" $
        assertEqual "refused" (Left "Failed to open archive (Unrecognized archive format)") (treeOfRaw (BC.replicate 600 '<')),
      runTest "a damaged header after the first is refused" $
        let archive = archiveOf [file "a" "x", file "b" "y"]
            damaged = BL.take 1024 archive <> BL.map (const 0x41) (BL.take 512 (BL.drop 1024 archive)) <> BL.drop 1536 archive
         in assertEqual "refused" (Left "cannot get archive member name: Damaged tar archive (bad header checksum)") (failureOf (treeOf damaged)),
      runTest "an archive that ends inside a file is refused" $
        assertEqual
          "refused"
          (Left "cannot read file from tarball: Truncated tar archive detected while reading data")
          (failureOf (treeOf (BL.take 600 (archiveOf [file "a" (BL.replicate 1000 0x61)])))),
      runTest "an archive that ends in a file's padding is refused with the bytes it lacked" $
        assertEqual
          "refused"
          (Left "cannot read file from tarball: Truncated input file (needed 412 bytes, only 0 available)")
          (failureOf (treeOf (BL.take 612 (archiveOf [file "a" (BL.replicate 100 0x61)])))),
      runTest "an archive that ends in a skipped body is refused with the bytes it lacked" $
        assertEqual
          "refused"
          (Left "cannot get archive member name: Truncated input file (needed 512 bytes, only 50 available)")
          (treeOfRaw (headerBlock MagicGnu 'D' "d/" 100 "" <> BS.replicate 50 0x78)),
      runTest "an archive that ends in a long name's padding is refused with the bytes it lacked" $
        assertEqual
          "refused"
          (Left "failed to extract archive (Truncated input file (needed 512 bytes, only 10 available))")
          (treeOfRaw (headerBlock MagicGnu 'L' "././@LongLink" 10 "" <> "long-name\0")),
      runTest "every chunking of an archive reads the same" $
        let archive = BL.toStrict (archiveOf [file "a" (BL.replicate 700 0x61), symlink "l" "a", directory "d", file "d/b" "b"])
            whole = snd (unpackChunks [archive])
            byteWise = snd (unpackChunks (map BS.singleton (BS.unpack archive)))
         in assertEqual "unpacked" whole byteWise,
      runTest "every chunking of an archive of pax and GNU headers reads the same" $
        let archive =
              BS.concat
                [ member MagicUstar 'g' "pax_global_header" "" (paxBytes [("comment", "c")]),
                  member MagicUstar 'x' "PaxHeader" "" (paxBytes [("path", "named by pax"), ("comment", BC.replicate 600 'c'), ("size", "4")]),
                  headerBlock MagicUstar '0' "ignored" 0 "" <> blocks "data",
                  longLink "named by pax",
                  member MagicGnu '0' "hard" "" "",
                  endMark
                ]
            whole = snd (unpackChunks [archive])
            byteWise = snd (unpackChunks (map BS.singleton (BS.unpack archive)))
         in assertEqual "unpacked" (Right (dir [("hard", TreeFile False "data"), ("named by pax", TreeFile False "data")])) whole `andThen` assertEqual "chunked" whole byteWise,
      runTestM "entry names and link targets are copies, so none keeps its chunk alive" $
        let archive = BL.toStrict (archiveOf [directory "top", file "top/a" "x", file ("top/" <> replicate 120 'n') "y", symlink "top/s" (replicate 150 't'), hardLink "top/h" "top/a"])
         in case snd (unpackChunks [archive]) of
              Left failure -> pure (Fail (fetchMessage failure))
              Right tree -> do
                inside <- mapM (withinChunk archive) (namesIn tree)
                pure (assertEqual "names read" 5 (length inside) `andThen` assertEqual "names inside the chunk" (replicate 5 False) inside)
    ]
  where
    failureOf = either (Left . fetchMessage) (const (Right ()))

-- ---------------------------------------------------------------------------
-- The sink
-- ---------------------------------------------------------------------------

-- | Place entries in order, as the sink places them.
placed :: [ArchiveEntry Text] -> ([Text], Either FetchFailure (Tree Text))
placed = placedIn emptySink

-- | The bytes a file of text holds, as the sink is told to count them.
weighed :: Text -> Int64
weighed = fromIntegral . T.length

-- | Place entries in order into a sink that holds none yet.
placedIn :: ArchiveSink Text -> [ArchiveEntry Text] -> ([Text], Either FetchFailure (Tree Text))
placedIn = go []
  where
    go warnings sink entries = case entries of
      [] -> (warnings, finishSink sink)
      entry : rest -> case sinkEntry sink entry of
        (Left failure, given) -> (warnings ++ given, Left failure)
        (Right updated, given) -> go (warnings ++ given) updated rest

at :: ByteString -> ArchiveNode Text -> ArchiveEntry Text
at path node = ArchiveEntry path node 0

-- | The rules of upstream's tar sink.
testTarSink :: IO [Bool]
testTarSink = do
  putStrLn "fetch/tar-sink"
  sequence
    [ runTest "the last entry at a path wins" $
        assertEqual "tree" (Right (dir [("a", TreeFile False "second"), ("b", TreeFile False "b")])) (treeIn [at "a" (ArchiveFile False "first"), at "a" (ArchiveFile False "second"), at "b" (ArchiveFile False "b")]),
      runTest "an entry past the sink's limit is refused, naming the entry" $
        assertEqual "refused" (Left (FetchFailure [] "extraction exceeds the entry budget at: c")) (snd (placedIn (limitedSink (const 0) maxBound 2) [at "a" (ArchiveFile False "x"), at "b" ArchiveDirectory, at "c" (ArchiveFile False "z")])),
      runTest "a file past the bytes the sink has left is refused naming it" $
        assertEqual "refused" (Left (FetchFailure [] "extraction exceeds the size budget at: b")) (snd (placedIn (limitedSink weighed 8 100) [at "a" (ArchiveFile False "12345"), at "b" (ArchiveFile False "6789")])),
      runTest "a hard link to a file takes the file's bytes again, one by one, and a hard link to a symlink takes none" $
        let linked = [at "f" (ArchiveFile False "123456"), at "l1" (ArchiveHardLink "f"), at "l2" (ArchiveHardLink "f")]
            refusedAt name = Left (FetchFailure ["while creating a hard link from '/" <> name <> "' to '/f'"] ("extraction exceeds the size budget at: " <> name))
         in assertEqual "first link" (refusedAt "l1") (snd (placedIn (limitedSink weighed 10 100) linked))
              `andThen` assertEqual "second link" (refusedAt "l2") (snd (placedIn (limitedSink weighed 12 100) linked))
              `andThen` assertEqual "within the bytes" (Right (dir [("f", TreeFile False "123456"), ("l1", TreeFile False "123456"), ("l2", TreeFile False "123456")])) (snd (placedIn (limitedSink weighed 18 100) linked))
              `andThen` assertEqual "a symlink" (Right (dir [("h", TreeSymlink "t"), ("s", TreeSymlink "t")])) (snd (placedIn (limitedSink weighed 0 100) [at "s" (ArchiveSymlink "t"), at "h" (ArchiveHardLink "s")])),
      runTest "the bytes the sink has left are those it allowed less the files placed and the links made" $
        let placing = foldl' (\sink entry -> fromRight sink (fst (sinkEntry sink entry))) (limitedSink weighed 20 100 :: ArchiveSink Text)
         in assertEqual "left" [20, 15, 14, 9] (map sinkRemainingBytes [placing [], placing [at "a" (ArchiveFile False "12345")], placing [at "a" (ArchiveFile False "12345"), at "b" (ArchiveFile False "6")], placing [at "a" (ArchiveFile False "12345"), at "b" (ArchiveFile False "6"), at "l" (ArchiveHardLink "a")]]),
      runTest "entries up to the sink's limit are placed" $
        assertEqual "tree" (Right (dir [("a", TreeFile False "x"), ("b", dir [])])) (snd (placedIn (limitedSink (const 0) maxBound 2) [at "a" (ArchiveFile False "x"), at "b" ArchiveDirectory])),
      runTest "a directory onto a directory changes nothing" $
        assertEqual "tree" (Right (dir [("d", dir [("f", TreeFile False "x")]), ("e", dir [])])) (treeIn [at "d" ArchiveDirectory, at "d/f" (ArchiveFile False "x"), at "d" ArchiveDirectory, at "e" ArchiveDirectory]),
      runTest "a non-empty directory is not replaced" $
        assertEqual "refused" (Left (FetchFailure [] "cannot create '/d', conflicting non-empty directory")) (treeIn [at "d/f" (ArchiveFile False "x"), at "d" (ArchiveFile False "y")]),
      runTest "an empty directory is replaced" $
        assertEqual "tree" (Right (dir [("d", TreeFile False "y"), ("e", dir [])])) (treeIn [at "d" ArchiveDirectory, at "d" (ArchiveFile False "y"), at "e" ArchiveDirectory]),
      runTest "an entry under a file is refused" $
        assertEqual "refused" (Left (FetchFailure [] "parent of '/a/b' is not a directory")) (treeIn [at "a" (ArchiveFile False "x"), at "a/b" (ArchiveFile False "y")]),
      runTest "a path is read as CanonPath reads it" $
        assertEqual "tree" (Right (dir [("b", TreeFile False "x"), ("c", TreeFile False "y")])) (treeIn [at "./a/../b" (ArchiveFile False "x"), at "/c//" (ArchiveFile False "y")]),
      runTest "a hard link made before its target is replaced keeps what the target was, with a warning" $
        assertEqual
          "placed"
          ( [ "'/t' is replaced, though a hard link makes it the same file as '/l'. Older versions of Nix resolved hard links differently, so this archive unpacks to a different store path than it used to."
            ],
            Right (dir [("l", TreeFile False "old"), ("t", TreeFile False "new")])
          )
          (placed [at "t" (ArchiveFile False "old"), at "l" (ArchiveHardLink "t"), at "t" (ArchiveFile False "new")]),
      runTest "a hard link made after its target is replaced names what replaced it" $
        assertEqual
          "placed"
          ([], Right (dir [("l", TreeFile False "new"), ("t", TreeFile False "new")]))
          (placed [at "t" (ArchiveFile False "old"), at "t" (ArchiveFile False "new"), at "l" (ArchiveHardLink "t")]),
      runTest "replacing one of three linked paths names the other two" $
        assertEqual
          "warnings"
          ["'/b' is replaced, though a hard link makes it the same file as '/a', '/c'. Older versions of Nix resolved hard links differently, so this archive unpacks to a different store path than it used to."]
          (fst (placed [at "a" (ArchiveFile False "x"), at "b" (ArchiveHardLink "a"), at "c" (ArchiveHardLink "a"), at "b" (ArchiveFile False "y")])),
      runTest "a hard link to nothing is refused, naming the link" $
        assertEqual "refused" (Left (FetchFailure ["while creating a hard link from '/l' to '/x'"] "target does not exist")) (treeIn [at "l" (ArchiveHardLink "x")]),
      runTest "a hard link to a directory is refused" $
        assertEqual "refused" (Left (FetchFailure ["while creating a hard link from '/l' to '/d'"] "target is a directory")) (treeIn [at "d" ArchiveDirectory, at "l" (ArchiveHardLink "d")]),
      runTest "a device is refused by its file type" $
        assertEqual "refused" (Left (FetchFailure [] "file 'top/dev' in tarball has unsupported file type 8192")) (treeIn [at "top/dev" (ArchiveSpecial 8192)]),
      runTest "one top-level directory is the tree" $
        assertEqual "tree" (Right (dir [("f", TreeFile False "x")])) (treeIn [at "pkg/f" (ArchiveFile False "x")]),
      runTest "two top-level directories are kept" $
        assertEqual "tree" (Right (dir [("a", dir [("f", TreeFile False "x")]), ("b", dir [("g", TreeFile False "y")])])) (treeIn [at "a/f" (ArchiveFile False "x"), at "b/g" (ArchiveFile False "y")]),
      runTest "one top-level file is kept under the root" $
        assertEqual "tree" (Right (dir [("f", TreeFile False "x")])) (treeIn [at "f" (ArchiveFile False "x")]),
      runTest "a root replaced by a file is refused" $
        assertEqual "refused" (Left (FetchFailure [] "the archive's root is not a directory")) (treeIn [at "." (ArchiveFile False "x")]),
      runTest "a name upstream's tree builder refuses is refused, at any depth" $
        let refusedName name = assertEqual (T.pack (BC.unpack name)) (Left (treeBuilderRefusal name)) (treeIn [at ("top/" <> name <> "/f") (ArchiveFile False "x")])
         in allFailures (map refusedName [".git", ".GIT", ".Git", "git~1", "GIT~1", ".git ", ".git.", ".git . .", ".git:stream", ".git\\x"])
              `andThen` assertEqual "deep" (Left (treeBuilderRefusal ".git")) (treeIn [at "top/a/b/c/.git" (ArchiveFile False "x"), at "top/a/b/other" (ArchiveFile False "y")]),
      runTest "a name that only resembles one is kept" $
        let keptName name = assertEqual (T.pack (BC.unpack name)) (Right (dir [(name, TreeFile False "x")])) (treeIn [at name (ArchiveFile False "x")])
         in allFailures (map keptName [".gitignore", ".github", ".gitmodules", "git~", "git~0", "git~2", "x.git", ".gi", "git", "git~1x", ".git x", "..git"]),
      runTest "the first refusal is the one a depth-first write in name order meets, a name after what it holds" $
        assertEqual "first" (Left (treeBuilderRefusal ".git")) (treeIn [at "GIT~1/.git" (ArchiveFile False "x"), at "a/.GIT" (ArchiveFile False "y")])
          `andThen` assertEqual "sorted" (Left (treeBuilderRefusal ".GIT")) (treeIn [at "a/.git" (ArchiveFile False "x"), at ".GIT" (ArchiveFile False "y")]),
      runTest "an archive holding such a name is refused" $
        assertEqual "refused" (Left (fetchMessage (treeBuilderRefusal ".git"))) (either (Left . fetchMessage) Right (treeOf (archiveOf [directory "pkg", directory "pkg/.git", file "pkg/.git/config" "x"])))
    ]
  where
    treeIn = snd . placed

-- | Upstream's refusal of a name its tree builder will not hold.
treeBuilderRefusal :: ByteString -> FetchFailure
treeBuilderRefusal name =
  FetchFailure [] ("adding '" <> shown <> "' to a tree builder: failed to insert entry: invalid name for a tree entry - " <> shown <> " (libgit2 error code = 14)")
  where
    shown = T.pack (BC.unpack name)

-- ---------------------------------------------------------------------------
-- Properties
-- ---------------------------------------------------------------------------

-- | A tree's NAR, from its pieces with each blob its own bytes.
narOfPieces :: Tree ByteString -> ByteString
narOfPieces tree = BS.concat (map piece (narPieces (fromIntegral . BS.length) tree))
  where
    piece p = case p of
      NarBytes bytes -> bytes
      NarContents _ contents -> contents

-- | A tree as nova-cache's NAR holds one.
narEntryOf :: Tree ByteString -> NAR.NarEntry
narEntryOf tree = case tree of
  TreeFile isExecutable contents -> NAR.NarRegular isExecutable contents
  TreeSymlink target -> NAR.NarSymlink target
  TreeDirectory entries -> NAR.NarDirectory (Map.toList (Map.map narEntryOf entries))

-- | A tree whose directories each hold something, its names from the
-- characters a ustar name holds, some long enough to need a prefix or a
-- GNU long name.
genTree :: Int -> QC.Gen (Tree ByteString)
genTree depth = dir <$> (QC.choose (1, directoryWidth) >>= (`QC.vectorOf` ((,) <$> genName <*> genNode)))
  where
    genNode =
      QC.frequency
        [ (4, TreeFile <$> QC.arbitrary <*> (BS.pack <$> QC.resize 1200 (QC.listOf QC.arbitrary))),
          (1, TreeSymlink . BC.pack <$> QC.listOf1 (QC.elements nameChars)),
          (if depth > 0 then 2 else 0, genTree (depth - 1))
        ]
    genName = QC.oneof [short, long]
    short = BC.pack <$> QC.resize 12 (QC.listOf1 (QC.elements nameChars)) `QC.suchThat` (\name -> name `notElem` [".", ".."] && not (".git" `isPrefixOf` map toLower name))
    long = BC.pack <$> (QC.choose (90, 130) >>= (`QC.vectorOf` QC.elements nameChars))
    nameChars = ['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ "._-"

-- | The most entries a generated directory holds.  Each level of nesting
-- multiplies a tree's size by its directories' width, so a width that grew
-- with QuickCheck's size would make a tree of a few levels millions of
-- bytes.
directoryWidth :: Int
directoryWidth = 8

-- | A tree's entries in the order a writer lists them, a directory before
-- what it holds.  Paths join with a slash on every platform: the tar
-- package writes a GNU long name as it is given, so a native separator
-- would reach the archive on Windows.
entriesOf :: Tree ByteString -> [Tar.GenEntry BL.ByteString FilePath FilePath]
entriesOf = go ""
  where
    go prefix node = case node of
      TreeDirectory entries -> concatMap (\(name, sub) -> visit (joined prefix (BC.unpack name)) sub) (Map.toList entries)
      _ -> []
    visit path node = case node of
      TreeFile isExecutable contents -> [(if isExecutable then executable else file) path (BL.fromStrict contents)]
      TreeSymlink target -> [symlink path (BC.unpack target)]
      TreeDirectory _ -> directory path : go path node
    joined prefix name = if null prefix then name else prefix <> "/" <> name

-- | Entries this many make one run of structural NAR bytes.
largeRunEntries :: Int
largeRunEntries = 100000

-- | The longest a large run may take to join: far past a linear join and
-- far under a quadratic one.
largeRunMicroseconds :: Int
largeRunMicroseconds = 10 * 1000000

-- | The reader and the sink unpack an archive written from a tree to that
-- tree, however it is chunked; a tree's NAR pieces are its NAR, and a
-- directory of very many entries joins its structural bytes in one run.
testArchiveProperties :: IO [Bool]
testArchiveProperties = do
  putStrLn "fetch/archive-properties"
  unpacks <-
    quickCheckPasses $
      QC.forAll (genTree 2) $ \tree ->
        QC.forAll (QC.listOf1 (QC.choose (1, 2000))) $ \sizes ->
          let archive = BL.toStrict (archiveOf (entriesOf tree))
           in snd (unpackChunks (chunked sizes archive)) == Right (dereferenceSingleton tree)
  pieces <- quickCheckPasses (QC.forAll (genTree 2) (\tree -> narOfPieces tree == NAR.serialise (narEntryOf tree)))
  let largeRun = dir [(BC.pack (show index), TreeSymlink "t") | index <- [1 .. largeRunEntries]]
  joined <- timeout largeRunMicroseconds (evaluate (case narPieces (fromIntegral . BS.length) largeRun of [NarBytes bytes] -> BS.length bytes; other -> negate (length other)))
  sequence
    [ runTest "an archive written from a tree unpacks to that tree" unpacks,
      runTest "a tree's NAR pieces are its NAR" pieces,
      runTest "a directory of very many entries is one piece, joined in time" $
        assertEqual "joined" (Just (BS.length (NAR.serialise (narEntryOf largeRun)))) joined
    ]
  where
    chunked sizes = go (cycle sizes)
      where
        go sizesLeft remaining
          | BS.null remaining = []
          | otherwise = case sizesLeft of
              size : more -> BS.take size remaining : go more (BS.drop size remaining)
              [] -> [remaining]

-- ---------------------------------------------------------------------------
-- Times
-- ---------------------------------------------------------------------------

-- | A header block with another modification time field, of 12 bytes.
withTimeField :: ByteString -> ByteString -> ByteString
withTimeField time block = withChecksum (BS.take 136 block <> time <> BC.replicate 8 ' ' <> BS.drop 156 block)

-- | A ustar member with a time in its header.
memberAt :: Int -> Char -> ByteString -> ByteString -> ByteString -> ByteString
memberAt time flag name link body = withTimeField (octal 12 time) (headerBlock MagicUstar flag name (BS.length body) link) <> blocks body

-- | The warnings an archive gives, and when its tree was last modified, or
-- why it does not unpack.
modifiedOf :: ByteString -> ([Text], Either Text Int64)
modifiedOf bytes = bimap fetchMessage datedModified <$> unpackChunksTo finishDated [bytes]

-- | An archive is dated by its newest entry, whatever becomes of that entry
-- in the tree, and an entry by its pax record or else its header.
testTarTimes :: IO [Bool]
testTarTimes = do
  putStrLn "fetch/tar-times"
  let pax value = member MagicUstar 'x' "PaxHeader" "" (paxBytes [("mtime", value)])
      dated = memberAt 100 '0' "f" "" "x" <> endMark
      ofPax value = modifiedOf (pax value <> dated)
      malformed time = (["getting archive member 'f': Ignoring malformed pax mtime"], Right time)
      ofField field = modifiedOf (withTimeField field (headerBlock MagicUstar '0' "f" 0 "") <> endMark)
  newest <-
    quickCheckPasses $
      QC.forAll (QC.listOf ((,) <$> QC.elements ["a", "b", "c/d", ""] <*> QC.oneof [QC.arbitrary, QC.choose (0, 2000000000)])) $ \entries ->
        let place sink (path, time) = sink >>= \current -> fst (sinkEntry current (ArchiveEntry path ArchiveDirectory time))
         in (datedModified <$> (foldl' place (Right emptySink) entries >>= finishDated)) == Right (maximum (0 : map snd entries))
  sequence
    [ runTest "a tree is dated by the newest entry placed, and by the epoch when none is later" newest,
      runTest "every kind of entry counts, and so does the directory taken as the root" $
        assertEqual
          "times"
          (replicate 4 ([], Right 900))
          [ modifiedOf (BS.concat [memberAt a '5' "top/" "" "", memberAt b '0' "top/f" "" "x", memberAt c '1' "top/hard" "top/f" "", memberAt d '2' "top/soft" "f" "", endMark])
          | (a, b, c, d) <- [(900, 1, 2, 3), (1, 900, 2, 3), (1, 2, 900, 3), (1, 2, 3, 900)]
          ],
      runTest "an entry that a later one replaces counts" $
        assertEqual "time" ([], Right 900) (modifiedOf (memberAt 900 '0' "f" "" "x" <> memberAt 5 '0' "f" "" "y" <> endMark)),
      runTest "a time in a header is octal, or base 256, before the epoch too" $
        assertEqual
          "times"
          [([], Right 0o17777777777), ([], Right 0x200000000), ([], Right 0)]
          [ofField "17777777777\0", ofField (BS.pack [0x80, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 0]), ofField (BS.replicate 12 0xff)],
      runTest "a pax time stands in place of the header's, the earlier one too" $
        assertEqual "times" [([], Right 1234567), ([], Right 7), ([], Right 0)] (map ofPax ["1234567", "7", "-5"]),
      runTest "a pax time is of the entry after it alone" $
        assertEqual "time" ([], Right 100) (modifiedOf (pax "7" <> memberAt 0 '0' "e" "" "" <> dated)),
      runTest "a pax time loses its fraction, however long" $
        assertEqual "times" (replicate 3 ([], Right 1234567)) (map ofPax ["1234567.999999999", "1234567.", "1234567.12345678901"]),
      runTest "a pax time with no digits is the epoch" $
        assertEqual "times" (replicate 3 ([], Right 0)) (map ofPax ["", "-", ".5"]),
      runTest "a malformed pax time warns, naming the member, and leaves the header's" $
        assertEqual "times" (replicate 6 (malformed 100)) (map ofPax ["soon", "5x", "5.x", "5.123456789x", "+5", "9223372036854775808"]),
      runTest "the longest seconds of 64 bits are a pax time" $
        assertEqual "time" ([], Right maxBound) (ofPax "9223372036854775807"),
      runTest "a pax time of more than 128 bytes is refused, and one of 128 is read" $
        assertEqual
          "times"
          [([], Right 5), ([], Left "cannot get archive member name: Ignoring malformed pax mtime")]
          [ofPax (BC.replicate 127 '0' <> "5"), ofPax (BC.replicate 128 '0' <> "5")]
    ]

-- ---------------------------------------------------------------------------
-- fetchTarball
-- ---------------------------------------------------------------------------

-- | @builtins.fetchTarball@ unpacks in process, as upstream does: the
-- tree is the archive's own, its path the one its NAR gives, and a pair
-- of names a volume folds keeps both names.  An unpacked archive's files
-- are numbered blobs under the scratch directory.
testFetchTarballIO :: IO [Bool]
testFetchTarballIO = do
  putStrLn "fetch/fetch-tarball-io"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-fetch-tarball"
      storeDir = StoreDir (root </> "store")
      pathText = canonPathValue . T.pack
      fetchOf path = "builtins.fetchTarball \"" <> fileUrlOf path <> "\""
      write name = BL.writeFile (root </> name)
      unpackedWithin allowance name = do
        let scratch = root </> "allowance-scratch"
        forceRemoveIfExists scratch
        createDirectoryIfMissing True scratch
        (_, outcome) <- unpackDirectory allowance scratch (root </> name)
        pure (either (Left . fetchMessage) (const (Right ())) outcome)
      expectedPath tree = either (const Nothing) Just (makeFixedOutputPath "source" "sha256" NarIngestion (sha256Digest (NAR.serialise (narEntryOf tree))))
      fetchedAs tree name = do
        fetched <- evalNixIOStore storeDir root (fetchOf (root </> name))
        pure $ case fetched of
          Right val -> assertEqual "path" (expectedPath tree) (fetchedStorePath val)
          Left err -> Fail err
      refusedAs message expr = do
        fetched <- evalNixIOStore storeDir root expr
        pure (assertEqual "refused" (Left message) (void fetched))
      twoTops = dir [("a", dir [("f", TreeFile False "f\n")]), ("b", dir [("g", TreeFile False "g\n")])]
      zipped = dir [("a.txt", TreeFile False "alpha alpha alpha"), ("run", TreeFile True "#!/bin/sh\n")]
      folded = dir [("Makefile", TreeFile False "upper\n"), ("makefile", TreeFile False "lower\n"), ("run", TreeFile True "#!/bin/sh\n")]
      -- The files Git's archive writes, which keep their modes when the
      -- download is a file for a zip and lose them when it is a stream.
      gitFiles = dir [("a.txt", TreeFile False "alpha alpha alpha alpha"), ("link", TreeSymlink "a.txt"), ("run", TreeFile True "#!/bin/sh\n")]
      gitStream = dir [("a.txt", TreeFile False "alpha alpha alpha alpha"), ("link", TreeFile False "a.txt"), ("run", TreeFile False "#!/bin/sh\n")]
  forceRemoveIfExists root
  createDirectoryIfMissing True (root </> "plain-directory")
  write "pkg.zip" (BL.fromStrict (zipOf [directoryMember "pkg", deflated "pkg/a.txt" "alpha alpha alpha", withMode 0o100755 (stored "pkg/run" "#!/bin/sh\n")]))
  write "git.zip" (BL.fromStrict gitArchive)
  write "Shout.ZIP" (BL.fromStrict gitArchive)
  write "git" (BL.fromStrict gitArchive)
  write "two.tar.gz" (GZip.compress (archiveOf [directory "a", file "a/f" "f\n", directory "b", file "b/g" "g\n"]))
  write "dotgit.tar" (archiveOf [directory "pkg", directory "pkg/.git", file "pkg/.git/config" "x\n"])
  write "emptylink.tar" (archiveOf [directory "pkg", file "pkg/f" "x\n", symlink "pkg/l" ""])
  write "three.tar.gz" (GZip.compress (archiveOf [file "small" "abc", file "big" "0123456789", file "last" "z"]))
  write "linked.tar.gz" (GZip.compress (archiveOf [file "f" "abcdef", hardLink "l1" "f", hardLink "l2" "f"]))
  write "folded.tar" (archiveOf [directory "pkg", file "pkg/Makefile" "upper\n", file "pkg/makefile" "lower\n", executable "pkg/run" "#!/bin/sh\n"])
  write "folded.tar.zst" (BL.fromStrict (Zstd.compress Zstd.defaultCompressionLevel (BL.toStrict (archiveOf [directory "pkg", file "pkg/Makefile" "upper\n", file "pkg/makefile" "lower\n", executable "pkg/run" "#!/bin/sh\n"]))))
  results <-
    sequence
      [ runTestM "a tarball with two top-level directories keeps both" (fetchedAs twoTops "two.tar.gz"),
        runTestM "a zip unpacks as a tarball does, its one top-level directory the root" (fetchedAs zipped "pkg.zip"),
        runTestM "a zip at a .zip URL is read through its central directory, so its modes are kept" $
          andThen <$> fetchedAs gitFiles "git.zip" <*> fetchedAs gitFiles "Shout.ZIP",
        runTestM "a zip at a URL that does not end in .zip is read as a stream, which has no modes to read" $
          fetchedAs gitStream "git",
        -- A scratch directory in a temporary directory its owner may not
        -- read cannot be removed, as its removal opens that directory: the
        -- failure is reported as upstream reports a temporary it cannot
        -- remove, and the fetch answers the archive's path.
        runTestM "a tarball whose scratch directory cannot be removed is fetched all the same, the failure to remove reported as ignored" $ do
          said <- newIORef []
          let temporary = root </> "unreadable-temporary"
              recording = textLogger (\level message -> modifyIORef' said ((level, message) :)) (const (pure ()))
          createDirectoryIfMissing True temporary
          st <- newEvalStateWith recording unrestrictedPolicy [] (testSessionStore storeDir) storeDir root
          fetched <- withEnvVar "TMPDIR" temporary (whileUnreadable temporary (evalNixIOIn st root (fetchOf (root </> "two.tar.gz"))))
          errors <- filter ((== LevelError) . fst) <$> readIORef said
          case fetched of
            Nothing -> Pass <$ putStrLn "  SKIP  this process reads a directory its owner may not"
            Just (Right val)
              | Just path <- fetchedStorePath val,
                Just path == expectedPath twoTops,
                [(LevelError, message)] <- errors,
                "error (ignored): " `BS.isPrefixOf` filterLogLine DropEscapes (TE.encodeUtf8 message) ->
                  pure Pass
            Just other -> pure (Fail (T.pack (show (fetchedStorePath <$> other, errors)))),
        runTestM "a tarball whose files write past the byte allowance, or whose entries pass the entry allowance, is refused at the entry" $ do
          bytes <- unpackedWithin (Allowed 5 100) "three.tar.gz"
          entries <- unpackedWithin (Allowed 1000 2) "three.tar.gz"
          within <- unpackedWithin (Allowed 14 3) "three.tar.gz"
          pure
            ( assertEqual "bytes" (Left "extraction exceeds the size budget at: big") bytes
                `andThen` assertEqual "entries" (Left "extraction exceeds the entry budget at: last") entries
                `andThen` assertEqual "within" (Right ()) within
            ),
        runTestM "a tarball's hard links to a six-byte file are refused when the bytes they copy pass the byte allowance" $ do
          atFirst <- unpackedWithin (Allowed 10 10) "linked.tar.gz"
          atSecond <- unpackedWithin (Allowed 12 10) "linked.tar.gz"
          within <- unpackedWithin (Allowed 18 10) "linked.tar.gz"
          pure
            ( assertEqual "first link" (Left "extraction exceeds the size budget at: l1") atFirst
                `andThen` assertEqual "second link" (Left "extraction exceeds the size budget at: l2") atSecond
                `andThen` assertEqual "within" (Right ()) within
            ),
        runTestM "an uncompressed tar whose first name begins as a zip's entry does is read as tar, as libarchive's tar bid outranks its zip bid" $ do
          let scratch = root </> "bid-scratch"
          forceRemoveIfExists scratch
          createDirectoryIfMissing True scratch
          source <- chunkSource (BL.toChunks (archiveOf [file "PK\x03\x04name" "x"]))
          (_, unpacked) <- unpackArchive scratch source
          contents <- traverse (readBlobs scratch . datedTree) unpacked
          pure (assertEqual "tree" (Right (dir [("PK\x03\x04name", TreeFile False "x")])) (either (Left . fetchMessage) Right contents)),
        runTestM "a compressed tar whose first name begins as a zip's entry does is read as tar, as the bids are made once the compression is removed" $ do
          let scratch = root </> "compressed-bid-scratch"
          forceRemoveIfExists scratch
          createDirectoryIfMissing True scratch
          source <- chunkSource (BL.toChunks (GZip.compress (archiveOf [file "PK\x03\x04name" "x"])))
          (_, unpacked) <- unpackArchive scratch source
          contents <- traverse (readBlobs scratch . datedTree) unpacked
          pure (assertEqual "tree" (Right (dir [("PK\x03\x04name", TreeFile False "x")])) (either (Left . fetchMessage) Right contents)),
        runTestM "a compressed tar whose first name begins as a bzip2 stream does is read as tar, as libarchive's bzip2 bid also asks for a block or end-of-stream magic" $ do
          let scratch = root </> "bzip2-bid-scratch"
          forceRemoveIfExists scratch
          createDirectoryIfMissing True scratch
          source <- chunkSource (BL.toChunks (GZip.compress (archiveOf [file "BZh9name" "x"])))
          (_, unpacked) <- unpackArchive scratch source
          contents <- traverse (readBlobs scratch . datedTree) unpacked
          pure (assertEqual "tree" (Right (dir [("BZh9name", TreeFile False "x")])) (either (Left . fetchMessage) Right contents)),
        runTest "a bzip2 stream is told by a block size digit and then a block or end-of-stream magic, in the 14 bytes of the smallest stream" $
          let stream :: ByteString -> ByteString -> ByteString
              stream size magic = "BZh" <> size <> magic <> BS.replicate 4 0
              blockMagic = BS.pack [0x31, 0x41, 0x59, 0x26, 0x53, 0x59]
              endMagic = BS.pack [0x17, 0x72, 0x45, 0x38, 0x50, 0x90]
           in assertEqual
                "compressions"
                [Bzip2, Bzip2, Uncompressed, Uncompressed, Uncompressed, Uncompressed]
                ( map
                    compressionOf
                    [ stream "9" blockMagic,
                      stream "1" endMagic,
                      stream "0" blockMagic,
                      stream "9" "name\0\0",
                      BS.take 13 (stream "9" blockMagic),
                      "BZh9name"
                    ]
                ),
        runTestM "a zstd tarball unpacks to the same tree as a plain one" $
          andThen <$> fetchedAs folded "folded.tar" <*> fetchedAs folded "folded.tar.zst",
        runTestM "a pair of names the store's volume folds keeps both names" $ do
          fetched <- evalNixIOStore storeDir root (fetchOf (root </> "folded.tar"))
          case fetched >>= maybe (Left "not a store path") Right . fetchedStorePath of
            Left err -> pure (Fail err)
            Right sp -> do
              let dest = storePathToFilePath storeDir sp
              sensitivity <- probeCaseSensitivity (unStoreDir storeDir)
              Hash.NixHash onDisk <- ExecBit.narHashOfPath (volumeCaseHack sensitivity) dest
              pure (assertEqual "NAR on disk" (sha256Digest (NAR.serialise (narEntryOf folded))) onDisk),
        runTestM "a tarball that is not there is refused in upstream's words" $
          refusedAs ("tarball \"" <> pathText (root </> "absent.tar.gz") <> "\" does not exist.") (fetchOf (root </> "absent.tar.gz")),
        runTestM "a directory is refused as no tarball" $
          refusedAs ("tarball \"" <> pathText (root </> "plain-directory") <> "\" is a directory, not a file.") (fetchOf (root </> "plain-directory")),
        runTestM "a tarball holding a name upstream's tree builder refuses is refused in its words" $
          refusedAs (fetchMessage (treeBuilderRefusal ".git")) (fetchOf (root </> "dotgit.tar")),
        -- Upstream's restore of the tree refuses a link with an empty target
        -- as its parser refuses one in any archive.
        runTestM "a tarball holding a symlink with an empty target is refused in upstream's words" $
          refusedAs "bad archive: NAR contains invalid symlink target" (fetchOf (root </> "emptylink.tar")),
        runTestM "an unpacked archive's files are numbered blobs under the scratch directory" $ do
          let scratch = root </> "scratch"
          createDirectoryIfMissing True scratch
          source <- chunkSource (BL.toChunks (GZip.compress (archiveOf [directory "pkg", file "pkg/a" "first", file "pkg/b" "second", symlink "pkg/l" "a"])))
          (warnings, unpacked) <- unpackArchive scratch source
          case unpacked of
            Left failure -> pure (Fail (fetchMessage failure))
            Right (DatedTree tree _) -> do
              contents <- readBlobs scratch tree
              pure (assertEqual "unpacked" ([], [0, 1], dir [("a", TreeFile False "first"), ("b", TreeFile False "second"), ("l", TreeSymlink "a")]) (warnings, blobNumbers tree, contents))
      ]
  forceRemoveIfExists root
  pure results

-- | A pull source that gives the chunks in order, then the end.
chunkSource :: [ByteString] -> IO (IO ByteString)
chunkSource chunks = do
  remaining <- newIORef chunks
  pure $ atomicModifyIORef' remaining $ \case
    chunk : rest -> (rest, chunk)
    [] -> ([], BS.empty)

-- | A tree with each blob read back from the scratch directory.
readBlobs :: FilePath -> Tree Blob -> IO (Tree ByteString)
readBlobs scratch tree = case tree of
  TreeFile isExecutable blob -> TreeFile isExecutable <$> BS.readFile (blobFile scratch blob)
  TreeSymlink target -> pure (TreeSymlink target)
  TreeDirectory entries -> TreeDirectory <$> traverse (readBlobs scratch) entries

-- | The numbers of a tree's blobs, in the order of its names.
blobNumbers :: Tree Blob -> [Int]
blobNumbers tree = case tree of
  TreeFile _ blob -> [blobNumber blob]
  TreeSymlink _ -> []
  TreeDirectory entries -> concatMap blobNumbers (Map.elems entries)
