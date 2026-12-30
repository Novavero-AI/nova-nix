{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | The entries of a directory, each with the type upstream gives it:
-- @"regular"@, @"directory"@, @"symlink"@ or @"unknown"@, or none; and
-- the lstat of a host path, whether an entry is there and whether it is
-- a link ('entryIsLink').
--
-- Upstream types an entry two ways.  @builtins.readDir@ takes the type
-- the listing gives each entry (@d_type@ from @readdir@ in
-- @PosixDirectorySourceAccessor::readDirectory@, posix-source-accessor.cc
-- at 2.36.0, and from 2.30.0 through @std::filesystem@'s cached entry
-- type), with none where the listing gives none, so even an entry of a
-- directory that can be read but not searched is typed.  A tree walk
-- types each entry it visits by an lstat (@callPathFilter@ in primops.cc,
-- @dumpPath@ in archive.cc), which fails where the directory cannot be
-- searched.
module Nix.Eval.DirEntry
  ( listedEntries,
    statedEntries,
    classifyPath,
    NodeKind (..),
    classifyNode,
    nodeModified,
    entryIsLink,
  )
where

#if defined(mingw32_HOST_OS)
import Control.Exception (catchJust, throwIO, try)
#else
import Control.Exception (bracket, catchJust, throwIO, try)
#endif
import Data.Int (Int64)
import Data.Text (Text)
import Nix.Eval.SourceError (absentPath, refusedSearch)
import qualified System.Directory as Dir
import System.FilePath ((</>))
import System.OsPath (OsPath)
#if defined(mingw32_HOST_OS)
import Data.Bits ((.&.))
import Data.Maybe (fromMaybe)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Foreign.C.String (CString, CWString, peekCString, withCWString)
import Foreign.C.Types (CULong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (maybePeek)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import Nix.Store.Access (errorInvalidName)
import Nix.Store.Win32Path (win32FilePath)
import System.IO.Error (ioeSetFileName, modifyIOError)
import qualified System.OsPath as OP
import System.Win32.File (fILE_ATTRIBUTE_REPARSE_POINT)
import System.Win32.Types (ErrCode, failWith)
#else
import Foreign.C.Types (CTime (..))
import qualified System.Directory.OsPath as OsDir
import System.Posix.Directory (closeDirStream, openDirStream)
import System.Posix.Directory.Internals (DirType, dirEntName, dirEntType, isBlockDeviceType, isCharacterDeviceType, isDirectoryType, isNamedPipeType, isRegularFileType, isSocketType, isSymbolicLinkType, readDirStreamWith)
import System.Posix.Files (getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, modificationTime)
import System.Posix.Internals (peekFilePath)
#endif

-- | The entries of a directory the predicate keeps, each with the type
-- its listing gives it, as @builtins.readDir@ has them, and none where
-- the listing gives none (@DT_UNKNOWN@), which readDir reads later as
-- @readFileType@ would.
--
-- On Windows nova-nix differs from upstream.  Upstream types an entry from
-- the attributes its listing gives (@FILE_ID_BOTH_DIR_INFO@: a reparse
-- point a symlink, a directory a directory, anything else a regular
-- file), so it never leaves one untyped or calls one unknown.  The
-- directory package's listing gives no attributes, and the Win32
-- package's find record keeps them unexported, so each entry is typed as
-- 'statedEntries' types it: one that reads as neither a link, a directory
-- nor a file is @"unknown"@ where upstream says @"regular"@, and one whose
-- lstat is refused has no type.
listedEntries :: (FilePath -> Bool) -> FilePath -> IO [(FilePath, Maybe Text)]
#if defined(mingw32_HOST_OS)
listedEntries = statedEntries
#else
listedEntries keep dir = bracket (openDirStream dir) closeDirStream (collect [])
  where
    collect acc stream =
      readDirStreamWith entry stream >>= \case
        Nothing -> pure (reverse acc)
        Just (name, ty)
          | name == "." || name == ".." || not (keep name) -> collect acc stream
          | otherwise -> collect ((name, ty) : acc) stream
    entry ent = (,) <$> (dirEntName ent >>= peekFilePath) <*> (listedType <$> dirEntType ent)

-- | The type upstream gives an entry whose @d_type@ is the one given: a
-- device, pipe or socket is @"unknown"@ (@fileTypeToString@ in
-- primops.cc), and one the listing does not name, @DT_UNKNOWN@ among
-- them, has none.
listedType :: DirType -> Maybe Text
listedType ty
  | isRegularFileType ty = Just "regular"
  | isDirectoryType ty = Just "directory"
  | isSymbolicLinkType ty = Just "symlink"
  | any ($ ty) [isCharacterDeviceType, isBlockDeviceType, isNamedPipeType, isSocketType] = Just "unknown"
  | otherwise = Nothing
#endif

-- | The entries of a directory the predicate keeps, each typed by an lstat
-- of it ('classifyPath'), as a tree walk types an entry it visits, and
-- none where that lstat is refused for want of permission
-- ('refusedSearch'), so the walk fails where it reads the type, as
-- upstream's lstat fails there.  Any other failure fails the listing.
statedEntries :: (FilePath -> Bool) -> FilePath -> IO [(FilePath, Maybe Text)]
statedEntries keep dir = Dir.listDirectory dir >>= mapM typed . filter keep
  where
    typed name = (,) name <$> catchJust refused (Just <$> classifyPath (dir </> name)) (\() -> pure Nothing)
    refused err = if refusedSearch err then Just () else Nothing

-- | The type of the node at a path, by an lstat of it, as
-- @builtins.readFileType@ gives it: @"regular"@, @"directory"@ or
-- @"symlink"@, and @"unknown"@ for anything else, a device, a pipe or a
-- socket (@sourceAccessorStatFromPosixStat@ in posix-source-accessor.cc
-- and @fileTypeToString@ in primops.cc, at 2.36.0).  A node that is not
-- there fails with the 'Control.Exception.IOException' the lstat raised.
-- On Windows the directory package tells only a symlink and a directory
-- from a file, so any other node is @"regular"@.
classifyPath :: FilePath -> IO Text
classifyPath fp = label <$> classifyNode fp
  where
    label kind = case kind of
      RegularNode -> "regular"
      DirectoryNode -> "directory"
      SymlinkNode -> "symlink"
      OtherNode -> "unknown"

-- | The kind of node at a path ('classifyNode').
data NodeKind
  = RegularNode
  | DirectoryNode
  | SymlinkNode
  | -- | A device, a pipe or a socket.
    OtherNode
  deriving (Eq, Show)

-- | The kind of node at a path, as 'classifyPath' names it.  On POSIX an
-- lstat of the path tells it, and a node that is not there fails with
-- the 'Control.Exception.IOException' the lstat raised.  On Windows the
-- directory package is asked in turn whether the path is a symbolic
-- link, a directory and a file, the first that holds telling the kind and
-- none a node of another kind; a node that is not there fails with the
-- exception the first of those checks raised.
classifyNode :: FilePath -> IO NodeKind
#if defined(mingw32_HOST_OS)
classifyNode fp =
  firstMatch
    OtherNode
    [ (Dir.pathIsSymbolicLink fp, SymlinkNode),
      (Dir.doesDirectoryExist fp, DirectoryNode),
      (Dir.doesFileExist fp, RegularNode)
    ]

-- | Return the kind of the first predicate that holds, or the default.
firstMatch :: NodeKind -> [(IO Bool, NodeKind)] -> IO NodeKind
firstMatch def [] = pure def
firstMatch def ((test, kind) : rest) =
  test >>= \case
    True -> pure kind
    False -> firstMatch def rest
#else
classifyNode fp = nodeKind <$> getSymbolicLinkStatus fp
  where
    nodeKind status
      | isRegularFile status = RegularNode
      | isDirectory status = DirectoryNode
      | isSymbolicLink status = SymlinkNode
      | otherwise = OtherNode
#endif

-- | When the node at a path was last modified, in seconds since the epoch,
-- by an lstat of it.  The directory package reads the time of what a link
-- leads to, so on Windows a link has none here, which is the epoch.
nodeModified :: FilePath -> IO Int64
#if defined(mingw32_HOST_OS)
nodeModified fp =
  Dir.pathIsSymbolicLink fp >>= \case
    True -> pure 0
    False -> floor . utcTimeToPOSIXSeconds <$> Dir.getModificationTime fp
#else
nodeModified fp = seconds . modificationTime <$> getSymbolicLinkStatus fp
  where
    seconds (CTime since) = fromIntegral since
#endif

-- | Whether an entry is at a host path and whether it is a link, by an
-- lstat of the path itself, a link not followed: 'Nothing' where nothing
-- is there ('absentPath'), and any other failure raised.
--
-- On POSIX the lstat is the directory package's.  On Windows it is
-- CreateFileW of the entry itself and its attributes
-- (@nn_entry_attributes@ in cbits\/nn_winfs.c), which answer as the
-- directory package's lstat answers, every reparse point a link, and give
-- the Win32 error where they fail, which the directory package's error
-- does not keep: it keeps only the errno base's table maps the error to,
-- @EINVAL@ for every error the table does not hold, @ERROR_INVALID_NAME@
-- among them.  A name Windows cannot hold (@ERROR_INVALID_NAME@) names
-- nothing there.  Any other error is raised as the Win32 package raises
-- one (@failWith@), and nothing is there by the rule POSIX follows
-- ('absentPath'): for an error the table maps to @ENOENT@
-- (@ERROR_FILE_NOT_FOUND@, @ERROR_PATH_NOT_FOUND@,
-- @ERROR_INVALID_DRIVE@, @ERROR_NO_MORE_FILES@, @ERROR_BAD_NETPATH@,
-- @ERROR_BAD_NET_NAME@, @ERROR_BAD_PATHNAME@ and
-- @ERROR_FILENAME_EXCED_RANGE@, in Win32Utils.c of GHC 9.14.2), or to
-- @ENOTDIR@, which the table maps none to.
entryIsLink :: OsPath -> IO (Maybe Bool)
#if defined(mingw32_HOST_OS)
entryIsLink path = do
  target <- OP.decodeFS path
  try (modifyIOError (`ioeSetFileName` target) (attributesAt target)) >>= \case
    Right found -> pure found
    Left err
      | absentPath err -> pure Nothing
      | otherwise -> throwIO err
  where
    attributesAt target = do
      named <- win32FilePath target
      withCWString named $ \cNamed ->
        alloca $ \attributesOut -> alloca $ \failedOut -> do
          code <- c_nn_entry_attributes cNamed attributesOut failedOut
          case code of
            0 -> Just . (/= 0) . (.&. fILE_ATTRIBUTE_REPARSE_POINT) . fromIntegral <$> peek attributesOut
            _
              | code == errorInvalidName -> pure Nothing
              | otherwise -> do
                  call <- maybePeek peekCString =<< peek failedOut
                  failWith (fromMaybe "nn_entry_attributes" call) code

foreign import ccall unsafe "nn_winfs.h nn_entry_attributes"
  c_nn_entry_attributes :: CWString -> Ptr CULong -> Ptr CString -> IO ErrCode
#else
entryIsLink path =
  try (OsDir.pathIsSymbolicLink path) >>= \case
    Right isLink -> pure (Just isLink)
    Left err
      | absentPath err -> pure Nothing
      | otherwise -> throwIO err
#endif
