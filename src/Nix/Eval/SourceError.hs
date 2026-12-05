-- | The messages upstream gives a failed read of a source path.
--
-- Nix 2.36.0 reads source paths through @UnionSourceAccessor@, which
-- lstats a path before it reads it, over @PosixDirectorySourceAccessor@
-- (posix-source-accessor.cc), which names the access that failed and the
-- path, and appends @strerror@ to a failed system call's.  GHC raises the
-- same failures as 'IOException's whose text names the Haskell function
-- instead, so each access the evaluator makes is tagged and its failure
-- reworded here.
--
-- That accessor reaches a path by opening the directory above it for
-- traversal alone (@openParentAndUpsert@), so a directory on the way that
-- cannot be searched stops the access there, whatever the access was
-- ('unsearchedMessage').
module Nix.Eval.SourceError
  ( SourceAccess (..),
    sourceErrorMessage,
    notRegularFileMessage,
    openingFileMessage,

    -- * Directories that cannot be searched
    Traversal (..),
    hostTraversal,
    Reach (..),
    refusedSearch,
    unsearchedMessage,
  )
where

import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Foreign.C.Error (Errno (..), eACCES, eISDIR, eLOOP, eNOTDIR, ePERM)
import GHC.IO.Exception (IOErrorType (InappropriateType), IOException (..))
import Nix.Eval.Policy (joinComponents, pathComponents)
import System.IO.Error (isDoesNotExistError)
import qualified System.Info

-- | The access to a source path that failed.
data SourceAccess
  = -- | An lstat.  An absent path (@ENOENT@ or @ENOTDIR@, which
    -- @maybeLstat@ in file-system.cc treats alike) is
    -- @SourceAccessor::lstat@'s @path '%s' does not exist@, anything else
    -- @maybeLstat@'s @getting status of '%s'@.
    StatPath
  | -- | Opening a file and reading it: an absent path is
    -- @path '%s' does not exist@, as @UnionSourceAccessor@'s lstat finds it
    -- (from 2.32.0), a symlink loop @infinite symlink recursion in path
    -- '%s'@, a directory @file '%s' is not a regular file@, and anything
    -- else @opening '%s'@ (@PosixDirectorySourceAccessor::readFile@, from
    -- 2.35.0).
    ReadFile
  | -- | Listing a directory: an absent path is @path '%s' does not exist@,
    -- as the lstat before it finds it (from 2.34.0), a symlink loop
    -- @infinite symlink recursion in path '%s'@, one that is no directory
    -- @'%s' is not a directory@, and anything else @opening directory '%s'@
    -- (@PosixDirectorySourceAccessor::readDirectory@, from 2.35.0).
    ReadDirectory
  deriving (Eq, Show)

-- | Upstream's message for an access to a path that raised an exception.
sourceErrorMessage :: SourceAccess -> Text -> IOException -> Text
sourceErrorMessage access path err = case access of
  StatPath
    | isDoesNotExistError err || errnoIs eNOTDIR -> "path '" <> path <> "' does not exist"
    | otherwise -> "getting status of '" <> path <> "': " <> reason
  ReadFile
    | isDoesNotExistError err || errnoIs eNOTDIR -> "path '" <> path <> "' does not exist"
    | errnoIs eLOOP -> loopMessage
    | isDirectory -> notRegularFileMessage path
    | otherwise -> "opening '" <> path <> "': " <> reason
  ReadDirectory
    | isDoesNotExistError err -> "path '" <> path <> "' does not exist"
    | errnoIs eLOOP -> loopMessage
    | errnoIs eNOTDIR -> "'" <> path <> "' is not a directory"
    | otherwise -> openingDirectory path err
  where
    errnoIs code = errnoOf err == Just code
    reason = failureReason err
    loopMessage = "infinite symlink recursion in path '" <> path <> "'"
    -- A read of a directory fails with EISDIR, or GHC's openFile refuses
    -- the directory itself, with no errno and its own lower-case wording.
    isDirectory =
      errnoIs eISDIR || (ioe_type err == InappropriateType && isNothing (ioe_errno err) && ioe_description err == ghcIsDirectory)
    ghcIsDirectory = "is a directory"

-- | A read refused because what is there is no regular file, a directory
-- or a device (@PosixDirectorySourceAccessor::readFile@, from 2.35.0),
-- which a caller that checks the type before it reads gives itself.
notRegularFileMessage :: Text -> Text
notRegularFileMessage path = "file '" <> path <> "' is not a regular file"

-- | Upstream's refusal of the root an accessor is made over when the
-- root cannot be reached (@makeFSSourceAccessor@ in
-- posix-source-accessor.cc at 2.36.0).  It opens the root by its whole
-- path, so a path that is not there and one a file or a directory that
-- cannot be searched stops on the way are refused alike, as
-- @opening file \"%s\"@ with the reason.  A symlink loop on the way fails
-- that open as a root that is a symlink does, so upstream turns to the
-- directory above the root, and it is the open of that directory the
-- loop fails: @opening \"%s\"@.
openingFileMessage :: Text -> IOException -> Text
openingFileMessage path err = opening <> " \"" <> path <> "\": " <> failureReason err
  where
    opening
      | errnoOf err == Just eLOOP = "opening"
      | otherwise = "opening file"

-- | How the host opens a directory it only passes through on the way to a
-- path, upstream's @traversableDirAccessMode@ (unix-modes.hh at 2.36.0).
data Traversal
  = -- | @O_SEARCH@, where the host defines it (macOS, the BSDs; Windows
    -- asks for @FILE_TRAVERSE@ alike): the open needs search permission
    -- on the directory itself.
    SearchOpen
  | -- | Linux's @O_PATH@: the open needs search permission only on the
    -- directories above, and an lstat in the directory needs it there.
    PathOpen
  deriving (Eq, Show)

-- | The 'Traversal' of the host evaluation runs on.
hostTraversal :: Traversal
hostTraversal
  | System.Info.os == "linux" = PathOpen
  | otherwise = SearchOpen

-- | How the path an access names was reached.
data Reach
  = -- | Through upstream's walk of its symlinks, which lstats each of its
    -- prefixes in turn before the access (@SourceAccessor::resolveSymlinks@,
    -- as @realisePath@ and @pathExists@ in primops.cc run it), so the
    -- first directory that cannot be searched stops it.
    Walked
  | -- | In place, with no walk (@readFileType@): the directory above the
    -- path is opened as one.
    InPlace
  deriving (Eq, Show)

-- | Whether an lstat failed for want of permission, which on a path whose
-- every ancestor lstats is the directory above it refusing a search.
refusedSearch :: IOException -> Bool
refusedSearch err = errnoOf err `elem` [Just eACCES, Just ePERM]

-- | Upstream's message for an access stopped by a directory that cannot be
-- searched, given the path accessed, the first of its prefixes whose
-- lstat is refused ('refusedSearch'), and that refusal.  The accessor
-- lstats a path by opening the directory above it for traversal and
-- stating the path's name in it (@PosixDirectorySourceAccessor::maybeLstat@
-- in posix-source-accessor.cc at 2.36.0).  A walk stops at the refused
-- prefix, and an access in place at the path: the open fails, as
-- @opening directory@ naming the directory above, when a directory it
-- passes through cannot be searched, or under 'SearchOpen' that directory
-- itself; otherwise the stat fails, naming the path as @maybeFstatat@
-- (file-system-at.cc) quotes it.
unsearchedMessage :: Traversal -> Reach -> Text -> Text -> IOException -> Text
unsearchedMessage traversal reach path refused err
  | traversal == PathOpen && stated == refused = "getting status of \"" <> stated <> "\": " <> failureReason err
  | otherwise = openingDirectory (joinComponents (dropLast (pathComponents stated))) err
  where
    stated = case reach of
      Walked -> refused
      InPlace -> path
    dropLast = reverse . drop 1 . reverse

-- | @opening directory '%s'@, the accessor's refusal of a directory it
-- cannot open.
openingDirectory :: Text -> IOException -> Text
openingDirectory path err = "opening directory '" <> path <> "': " <> failureReason err

-- | The errno a failed system call raised, if it was one.
errnoOf :: IOException -> Maybe Errno
errnoOf = fmap Errno . ioe_errno

-- | Why a system call failed, in the host's words: an errno-derived
-- 'IOException' carries @strerror@ as its description, and one the
-- Windows API raised the system's message for its own error.
failureReason :: IOException -> Text
failureReason = T.pack . ioe_description
