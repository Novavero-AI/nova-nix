{-# LANGUAGE ScopedTypeVariables #-}

-- | __builtin:unpack__ - in-process archive extraction for the Windows
-- bootstrap.
--
-- == Why this is a builtin
--
-- Before any tool exists in the store, the Windows bootstrap fetches
-- GitHub's @.tar.gz@ archives of the sources stage0-pe32's chain
-- assembles.  Nothing in the store can unpack them - the unpacker is the
-- thing being bootstrapped - and ambient @tar.exe@ is unpinned.  So, like
-- 'Nix.Builder.runBuiltinFetchurl', extraction runs in-process: a
-- derivation whose @builder@ is @builtin:unpack@ is handled by this module
-- instead of being spawned as a subprocess.
--
-- == Derivation interface
--
-- * @srcs@ - whitespace-separated archive store paths, extracted in order
--   into the single @out@ output.  Each is read as the derivation's inputs
--   ("Nix.Store.Inputs") allow: an archive outside their closure, or a
--   link that leads out of it, fails the build.
-- * @omit@ - optional, whitespace-separated paths of archive members left
--   out of the tree, each as an archive names its entries, from its root.
--   Each has to be in one of the archives: a path none holds fails the
--   build, so a list of members to leave out cannot go stale unnoticed.
-- * @out@ - the merged tree.
--
-- == Determinism
--
-- Extraction is a pure function of the archive bytes: entries are written in
-- archive order, and a file appearing in two archives is an error, since
-- which one the tree kept would depend on their order in @srcs@.
--
-- Symlink and hardlink entries are materialized by __copying__ their target:
-- symlinks on Windows require elevation or Developer Mode, so a link in the
-- store would make the output machine-dependent.  Copying is deterministic
-- everywhere at a small size cost.
module Nix.Builder.Unpack
  ( -- * Builder name
    builtinUnpackBuilder,
    unpackLabel,

    -- * Derivation environment keys
    envSrcs,
    envOmit,

    -- * Extraction budget
    UnpackLimits (..),
    defaultUnpackLimits,

    -- * Running
    runBuiltinUnpack,

    -- * Path validation (exposed for testing)
    entryComponents,
    resolveLinkTarget,
  )
where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Archive.Tar.Entry as TarEntry
import qualified Codec.Compression.GZip as GZip
import Control.Exception (Handler (..), IOException, catches)
import Control.Monad (when)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (toLower)
import Data.Int (Int64)
import Data.List (intercalate, isSuffixOf)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Derivation (Derivation (..))
import Nix.Store (createTreeDirectory)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Inputs (InputClosure, Resolution (..), failAbsent, inputStoreDir, loopFailure, notInInputsReason, resolveInput)
import Nix.Store.Path (defaultStoreDir, parseStorePath, storePathToFilePath)
import System.Directory
  ( copyFile,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    doesPathExist,
    getFileSize,
    listDirectory,
  )
import System.FilePath (isAbsolute, isPathSeparator, joinPath, splitDirectories, takeDirectory, (</>))
import qualified System.OsPath as OP

-- ---------------------------------------------------------------------------
-- Named constants
-- ---------------------------------------------------------------------------

-- | The magic builder string for the built-in archive extractor.  A
-- derivation with this builder is not executed as a process - the Builder
-- extracts its @srcs@ archives into @$out@ (see 'runBuiltinUnpack').
-- Bytes, matching the 'drvBuilder' field it is compared against.
builtinUnpackBuilder :: BS.ByteString
builtinUnpackBuilder = "builtin:unpack"

-- | The builtin's name as the messages that report on it spell it.
unpackLabel :: Text
unpackLabel = TE.decodeLatin1 builtinUnpackBuilder

-- | Derivation environment key holding the whitespace-separated archive
-- store paths to extract.  Store paths never contain whitespace (store-name
-- validation rejects it), so splitting on words is unambiguous.
envSrcs :: Text
envSrcs = "srcs"

-- | Derivation environment key holding the whitespace-separated paths of
-- archive members to leave out of the tree.  A member's path holds no
-- whitespace where an archive this unpacks names it.
envOmit :: Text
envOmit = "omit"

-- | Name of the output the merged tree is extracted into.
unpackOutputName :: Text
unpackOutputName = "out"

-- | Extraction budget for one @builtin:unpack@ build, across every
-- archive in @srcs@: total bytes materialized and total entries made, one
-- per file, directory or link an archive lists and per entry a directory
-- link's copy makes; a parent directory only implied by an entry's path
-- is not counted.  Archive bytes decompress and expand with no
-- relation to their compressed size, so extraction without a budget
-- lets a small input produce an output with no upper bound.
data UnpackLimits = UnpackLimits
  { ulMaxBytes :: !Int64,
    ulMaxEntries :: !Int
  }
  deriving (Eq, Show)

-- | Default extraction budget: 4 GiB, the largest NAR nova-cache's
-- server accepts, and one million entries.
defaultUnpackLimits :: UnpackLimits
defaultUnpackLimits =
  UnpackLimits
    { ulMaxBytes = 4 * 1024 * 1024 * 1024,
      ulMaxEntries = 1000000
    }

-- | Charge one created entry plus its bytes against the remaining
-- budget; a breached budget is a loud extraction failure.
chargeBudget :: Text -> Int64 -> UnpackLimits -> Either Text UnpackLimits
chargeBudget label bytes (UnpackLimits remainingBytes remainingEntries)
  | remainingEntries < 1 =
      Left ("extraction exceeds the entry budget at: " <> label)
  | bytes > remainingBytes =
      Left ("extraction exceeds the size budget at: " <> label)
  | otherwise = Right (UnpackLimits (remainingBytes - bytes) (remainingEntries - 1))

-- | Owner-execute bit of a tar header's mode field (octal @0o100@).
ownerExecuteMode :: TarEntry.Permissions
ownerExecuteMode = 0o100

-- | Pax per-file extended header (@x@) and global header (@g@) type codes.
-- 'Tar.decodeLongNames' already applies pax path\/linkpath overrides; any
-- header entries still present carry only metadata we do not record (mtime,
-- xattrs), so they are skipped rather than rejected.
paxPerFileCode, paxGlobalCode :: Char
paxPerFileCode = 'x'
paxGlobalCode = 'g'

-- ---------------------------------------------------------------------------
-- Entry types after long-name decoding
-- ---------------------------------------------------------------------------

-- | Entries as produced by 'Tar.decodeLongNames': GNU\/pax long names are
-- resolved, so paths and link targets are plain 'FilePath's.
type DecodedEntries =
  Tar.GenEntries BL.ByteString FilePath FilePath DecodeError

-- | A single decoded entry.
type DecodedEntry = Tar.GenEntry BL.ByteString FilePath FilePath

-- | Format errors from 'Tar.read' or long-name decoding.
type DecodeError = Either Tar.FormatError Tar.DecodeLongNamesError

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

-- | Run a @builtin:unpack@ derivation: extract every archive listed in its
-- @srcs@ env into the @out@ output directory.  A failure is the message of
-- the error the builtin threw, which "Nix.Builder" writes to the build
-- log.
--
-- @srcs@ carries eval's canonical @\/nix\/store@ spelling, and the physical
-- root may live elsewhere - @C:\\nix\\store@ on Windows, where a bare
-- \/-rooted path resolves against the current DRIVE - so each entry is
-- parsed as a store path and rendered through the store dir rather than
-- opened verbatim.  For a store at @\/nix\/store@ the rendering is the
-- identity.  An archive is read only when the closure of the derivation's
-- inputs holds it, with every link on its path followed ('resolveInput'),
-- and the output directory is created exclusively ('createTreeDirectory').
runBuiltinUnpack :: InputClosure -> UnpackLimits -> Derivation -> [(Text, FilePath)] -> IO (Either Text ())
runBuiltinUnpack closure limits drv outputDirs =
  case (Map.lookup envSrcs (drvEnv drv), lookup unpackOutputName outputDirs) of
    (Nothing, _) -> failure "derivation has no 'srcs'"
    (Just srcsBytes, mOutDir) -> case TE.decodeUtf8' srcsBytes of
      -- Store paths are ASCII; a non-UTF-8 srcs value cannot name any.
      Left _ -> failure "'srcs' contains invalid UTF-8"
      Right srcs
        | null (T.words srcs) -> failure "'srcs' is empty"
        | otherwise -> case (traverse resolveSrc (T.words srcs), omitted) of
            (Left bad, _) -> failure ("'srcs' entry is not a store path: " <> bad)
            (_, Left msg) -> failure msg
            (Right archives, Right omit) -> case mOutDir of
              Nothing -> failure "derivation defines no 'out' output"
              Just outDir -> do
                created <- OP.encodeFS outDir >>= createTreeDirectory
                case created of
                  Left msg -> failure msg
                  Right () -> do
                    result <- unpackAll closure outDir omit limits archives
                    pure $ case result of
                      Left msg -> Left (unpackLabel <> ": " <> msg)
                      Right seen -> case Set.toList (Set.difference omit seen) of
                        [] -> Right ()
                        missing : _ -> Left (unpackLabel <> ": 'omit' names " <> T.pack (joinMember missing) <> ", which no archive in 'srcs' holds")
  where
    failure msg = pure (Left (unpackLabel <> ": " <> msg))
    resolveSrc word = case parseStorePath defaultStoreDir word of
      Just sp -> Right (storePathToFilePath (inputStoreDir closure) sp)
      Nothing -> Left word
    omitted = case Map.lookup envOmit (drvEnv drv) of
      Nothing -> Right Set.empty
      Just bytes -> case TE.decodeUtf8' bytes of
        Left _ -> Left "'omit' contains invalid UTF-8"
        Right paths -> Set.fromList <$> traverse omittedMember (T.words paths)
    omittedMember word = case entryComponents (T.unpack word) of
      Left err -> Left ("'omit': " <> err)
      Right [] -> Left ("'omit' names the archive root: " <> word)
      Right comps -> Right comps
    joinMember = intercalate "/"

-- | Extract archives in order, stopping at the first failure, and return
-- the members of @omit@ they held and left out.  One budget spans all of
-- them: the caps bound the BUILD's output, not any single archive.
unpackAll :: InputClosure -> FilePath -> Set [FilePath] -> UnpackLimits -> [FilePath] -> IO (Either Text (Set [FilePath]))
unpackAll closure outDir omit = go Set.empty
  where
    go seen _ [] = pure (Right seen)
    go seen budget (archive : rest) = do
      result <- unpackArchive closure outDir omit budget archive
      case result of
        Left err -> pure (Left err)
        Right (remaining, held) -> go (Set.union seen held) remaining rest

-- | Unpack one archive into @outDir@, leaving out the members @omit@
-- names, and return the budget left for the archives after it with the
-- members of @omit@ it held.  The decompressor is chosen by file
-- extension; the tar stream is decoded (GNU + pax long names) and
-- extracted entry by entry.  The archive is read whole, and its file
-- closed, before any of it is decoded, so no handle on it outlives the
-- extraction, whichever entry stops it: a lazy read would hold the file
-- open until a collection, and an open file on Windows cannot be deleted.
-- Its path is resolved first ('resolveInput'), and it is read at the
-- path that gives, link-free; one the closure of the inputs does not hold
-- is refused, and one that is not there, or goes through a loop of links,
-- fails as a read of it does, as any failure to read the archive.
-- It is decompressed and decoded as the entries are forced, so a failure
-- surfaces mid-extraction as an exception, and the whole extraction is
-- wrapped to turn each kind into a clean failure: an 'IOException'
-- reading the archive or writing the tree, or the 'GZip.DecompressError'
-- the gzip decoder throws for a corrupt or truncated stream.
unpackArchive :: InputClosure -> FilePath -> Set [FilePath] -> UnpackLimits -> FilePath -> IO (Either Text (UnpackLimits, Set [FilePath]))
unpackArchive closure outDir omit budget archivePath =
  run
    `catches` [ Handler (\(e :: IOException) -> failed e),
                Handler (\(e :: GZip.DecompressError) -> failed e)
              ]
  where
    failed e = pure (Left (T.pack archivePath <> ": " <> T.pack (show e)))
    readArchive resolved = OP.decodeFS resolved >>= BS.readFile
    run = case decoderFor archivePath of
      Nothing -> pure (Left ("unsupported archive format: " <> T.pack archivePath))
      Just decoder -> do
        resolution <- OP.encodeFS archivePath >>= resolveInput closure
        case resolution of
          Absent -> failAbsent readArchive
          Outside -> pure (Left (T.pack archivePath <> ": " <> notInInputsReason))
          Loop -> ioError loopFailure
          Within resolved -> do
            raw <- BL.fromStrict <$> readArchive resolved
            extractEntries outDir omit budget (Tar.decodeLongNames (Tar.read (decoder raw)))

-- | Choose a decompressor from the archive file name: @.tar.gz@ (GitHub's
-- archive of a commit) and plain @.tar@ are supported.
decoderFor :: FilePath -> Maybe (BL.ByteString -> BL.ByteString)
decoderFor path
  | ".tar.gz" `isSuffixOf` lowered = Just GZip.decompress
  | ".tar" `isSuffixOf` lowered = Just id
  | otherwise = Nothing
  where
    lowered = map toLower path

-- ---------------------------------------------------------------------------
-- Entry extraction
-- ---------------------------------------------------------------------------

-- | Walk the entry stream, extracting each entry under @outDir@ but those
-- @omit@ names, threading the remaining extraction budget and the members
-- of @omit@ the stream held.  A member left out is not charged.
extractEntries :: FilePath -> Set [FilePath] -> UnpackLimits -> DecodedEntries -> IO (Either Text (UnpackLimits, Set [FilePath]))
extractEntries outDir omit = go Set.empty
  where
    go seen budget stream = case stream of
      Tar.Done -> pure (Right (budget, seen))
      Tar.Fail err -> pure (Left ("malformed archive: " <> T.pack (show err)))
      Tar.Next entry rest -> case entryComponents (TarEntry.entryTarPath entry) of
        Right comps | Set.member comps omit -> go (Set.insert comps seen) budget rest
        _ -> do
          result <- extractEntry outDir budget entry
          case result of
            Left err -> pure (Left err)
            Right remaining -> go seen remaining rest

-- | Extract a single entry, after validating its path stays inside the
-- archive root.
extractEntry :: FilePath -> UnpackLimits -> DecodedEntry -> IO (Either Text UnpackLimits)
extractEntry outDir budget entry =
  case entryComponents (TarEntry.entryTarPath entry) of
    Left err -> pure (Left err)
    -- The archive root itself (an entry for "." or "./").
    Right [] -> pure (Right budget)
    Right comps -> extractContent outDir budget comps entry

-- | Extract a path-validated entry's content, charging every created
-- entry and its bytes against the budget.  @comps@ is non-empty (the
-- empty case is consumed by 'extractEntry').
extractContent :: FilePath -> UnpackLimits -> [FilePath] -> DecodedEntry -> IO (Either Text UnpackLimits)
extractContent outDir budget comps entry =
  case TarEntry.entryContent entry of
    Tar.Directory ->
      case chargeBudget pathText 0 budget of
        Left err -> pure (Left err)
        Right remaining -> do
          createDirectoryIfMissing True dest
          pure (Right remaining)
    Tar.NormalFile bytes size ->
      -- The header size is charged before the lazy content is realized,
      -- so a breach rejects the entry rather than materializing it.
      case chargeBudget pathText size budget of
        Left err -> pure (Left err)
        Right remaining -> do
          fresh <- freshDestination dest
          case fresh of
            Left err -> pure (Left err)
            Right () -> do
              createDirectoryIfMissing True (takeDirectory dest)
              BL.writeFile dest bytes
              when (executableEntry entry) (ExecBit.markExecutable dest)
              pure (Right remaining)
    -- A symlink target is relative to the link's own directory.
    Tar.SymbolicLink target ->
      copyLinkTarget "symlink" (resolveLinkTarget parentComps target)
    -- A hardlink target is relative to the archive root.
    Tar.HardLink target ->
      copyLinkTarget "hardlink" (entryComponents target)
    Tar.OtherEntryType code _ _
      | code == paxPerFileCode || code == paxGlobalCode -> pure (Right budget)
      | otherwise ->
          pure (Left ("unsupported tar entry type '" <> T.singleton code <> "': " <> pathText))
    Tar.CharacterDevice _ _ -> unsupportedSpecial "character device"
    Tar.BlockDevice _ _ -> unsupportedSpecial "block device"
    Tar.NamedPipe -> unsupportedSpecial "named pipe"
  where
    dest = outDir </> joinPath comps
    parentComps = take (length comps - 1) comps
    pathText = T.pack (TarEntry.entryTarPath entry)
    unsupportedSpecial kind =
      pure (Left ("unsupported " <> kind <> " entry: " <> pathText))
    copyLinkTarget kind resolved = case resolved of
      Left err -> pure (Left err)
      Right targetComps -> do
        let targetPath = outDir </> joinPath targetComps
        isFile <- doesFileExist targetPath
        isDir <- doesDirectoryExist targetPath
        copyTarget kind targetPath isFile isDir
    copyTarget kind targetPath isFile isDir
      | isFile = do
          fresh <- freshDestination dest
          case fresh of
            Left err -> pure (Left err)
            Right () -> do
              size <- getFileSize targetPath
              case chargeBudget pathText (fromIntegral size) budget of
                Left err -> pure (Left err)
                Right remaining -> do
                  createDirectoryIfMissing True (takeDirectory dest)
                  copyFile targetPath dest
                  -- copyFile carries the unnamed stream only, so on
                  -- Windows a hardlink entry materialized as a copy would
                  -- arrive without its target's exec mark.
                  ExecBit.copyExecMark targetPath dest
                  pure (Right remaining)
      | isDir = do
          -- The same collision guard as regular entries: without it a
          -- directory link copy silently merges into content another
          -- archive extracted, making the result entry-order-dependent.
          fresh <- freshDestination dest
          case fresh of
            Left err -> pure (Left err)
            Right () -> case chargeBudget pathText 0 budget of
              Left err -> pure (Left err)
              Right remaining -> copyTree remaining targetPath dest
      | otherwise =
          pure
            ( Left
                ( kind
                    <> " target not present (links must follow their targets in the archive): "
                    <> pathText
                    <> " -> "
                    <> T.pack targetPath
                )
            )

-- ---------------------------------------------------------------------------
-- Path validation
-- ---------------------------------------------------------------------------

-- | Split a tar entry path into validated components: relative, no @..@, no
-- @:@ (drive letters, NTFS alternate data streams).  Tar paths use @/@;
-- 'splitDirectories' accepts both separators on Windows.  @.@ components are
-- dropped, so @./src@ and @src@ agree.
entryComponents :: FilePath -> Either Text [FilePath]
entryComponents raw
  | isAbsolute raw = Left ("absolute entry path: " <> T.pack raw)
  | startsAtRoot comps = Left ("rooted entry path: " <> T.pack raw)
  | ".." `elem` comps = Left ("entry path escapes archive root: " <> T.pack raw)
  | any (elem ':') comps = Left ("entry path contains ':': " <> T.pack raw)
  | otherwise = Right comps
  where
    comps = filter (/= ".") (splitDirectories raw)

-- | Resolve a symlink target (relative to the link's parent directory)
-- against the archive root.  @..@ components are allowed but must not climb
-- above the root.
resolveLinkTarget :: [FilePath] -> FilePath -> Either Text [FilePath]
resolveLinkTarget parentComps target
  | isAbsolute target = Left ("absolute symlink target: " <> T.pack target)
  | startsAtRoot targetComps = Left ("rooted symlink target: " <> T.pack target)
  | otherwise = walk (reverse parentComps) targetComps
  where
    targetComps = filter (/= ".") (splitDirectories target)
    walk stack remaining = case (stack, remaining) of
      (_, []) -> Right (reverse stack)
      ([], ".." : _) ->
        Left ("symlink target escapes archive root: " <> T.pack target)
      (_ : popped, ".." : rest) -> walk popped rest
      (_, comp : rest)
        | ':' `elem` comp -> Left ("symlink target contains ':': " <> T.pack target)
        | otherwise -> walk (comp : stack) rest

-- | True when the first path component is a bare separator, i.e. a path rooted
-- at the current drive rather than a named location (a leading @/@ or @\\@ with
-- no drive letter).  On Windows 'isAbsolute' returns 'False' for such paths -
-- it wants a drive letter or a UNC prefix - yet 'System.FilePath.combine' still
-- discards the output directory when the right operand begins with a separator,
-- so joining one onto @outDir@ drops @outDir@ and the write lands at the drive
-- root.  'isPathSeparator' follows the host convention, so on POSIX a leading
-- @\\@ is an ordinary filename character and correctly is not treated as rooted.
startsAtRoot :: [FilePath] -> Bool
startsAtRoot comps = case comps of
  (comp : _) -> not (null comp) && all isPathSeparator comp
  [] -> False

-- ---------------------------------------------------------------------------
-- Filesystem helpers
-- ---------------------------------------------------------------------------

-- | Guard that nothing was already extracted at @dest@: an entry whose
-- path another archive, or an earlier entry, already extracted fails the
-- build rather than leaving whichever came last.
freshDestination :: FilePath -> IO (Either Text ())
freshDestination dest = do
  exists <- doesPathExist dest
  pure $
    if exists
      then Left ("file collision between archives: " <> T.pack dest)
      else Right ()

-- | True when the entry's tar mode has the owner-execute bit.
executableEntry :: DecodedEntry -> Bool
executableEntry entry = TarEntry.entryPermissions entry .&. ownerExecuteMode /= 0

-- | Recursively copy a directory tree (used to materialize directory
-- symlinks, which cannot be store-portable links on Windows), charging
-- every created entry and byte against the budget: each tree copy
-- duplicates content already extracted and charged once, so uncharged
-- copies would let K link entries multiply the output roughly 2^K-fold.
copyTree :: UnpackLimits -> FilePath -> FilePath -> IO (Either Text UnpackLimits)
copyTree budget0 src dest = do
  createDirectoryIfMissing True dest
  names <- listDirectory src
  go budget0 names
  where
    go budget [] = pure (Right budget)
    go budget (name : rest) = do
      let from = src </> name
          to = dest </> name
      isDir <- doesDirectoryExist from
      copied <-
        if isDir
          then case chargeBudget (T.pack to) 0 budget of
            Left err -> pure (Left err)
            Right remaining -> copyTree remaining from to
          else do
            size <- getFileSize from
            case chargeBudget (T.pack to) (fromIntegral size) budget of
              Left err -> pure (Left err)
              Right remaining -> do
                copyFile from to
                ExecBit.copyExecMark from to
                pure (Right remaining)
      case copied of
        Left err -> pure (Left err)
        Right remaining -> go remaining rest
