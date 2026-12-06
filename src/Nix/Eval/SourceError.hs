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

    -- * A walk's lstat
    absentPath,
    prefixStatMessage,

    -- * Symlinked ancestors
    AncestorOpen (..),
    ancestorOpen,
    hostAncestorOpen,
    symlinkedAncestorMessage,
  )
where

import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Foreign.C.Error (Errno (..), eACCES, eISDIR, eLOOP, eNOTDIR, ePERM)
import Foreign.C.Types (CInt (..))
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
    | absentPath err -> "path '" <> path <> "' does not exist"
    | otherwise -> "getting status of '" <> path <> "': " <> reason
  ReadFile
    | absentPath err -> "path '" <> path <> "' does not exist"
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
  | traversal == PathOpen && stated == refused = statingMessage stated err
  | otherwise = openingDirectory (joinComponents (dropLast (pathComponents stated))) err
  where
    stated = case reach of
      Walked -> refused
      InPlace -> path
    dropLast = reverse . drop 1 . reverse

-- | Whether a failed lstat found nothing at its path: @ENOENT@, or
-- @ENOTDIR@ for a path through a file, which upstream's @maybeLstat@
-- answers alike, with no stat (posix-source-accessor.cc, and
-- @maybeFstatat@ in file-system-at.cc, at 2.36.0).
absentPath :: IOException -> Bool
absentPath err = isDoesNotExistError err || errnoOf err == Just eNOTDIR

-- | Upstream's message for the lstat of a prefix its symlink walk has
-- come to, when it fails and the prefix is not simply absent
-- ('absentPath'), given the prefix and the failure.  The walk has
-- lstat'ed every prefix above it, so the failure is this prefix's own.
-- The accessor opens the directory above for traversal and stats the
-- name in it (@PosixDirectorySourceAccessor::maybeLstat@ in
-- posix-source-accessor.cc at 2.36.0): a refusal for want of search
-- permission is the open's where the open needs it
-- ('unsearchedMessage'), and any other failure, a name too long among
-- them, is the stat's.
prefixStatMessage :: Traversal -> Text -> IOException -> Text
prefixStatMessage traversal prefix err
  | refusedSearch err = unsearchedMessage traversal Walked prefix prefix err
  | otherwise = statingMessage prefix err

-- | @getting status of "%s"@, the refusal of a stat by name in an open
-- directory, the path quoted as @maybeFstatat@ quotes it
-- (file-system-at.cc at 2.36.0).
statingMessage :: Text -> IOException -> Text
statingMessage path err = "getting status of \"" <> path <> "\": " <> failureReason err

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

-- | How upstream opens the directory above a path with no symlink on the
-- way (@openFileEnsureBeneathNoSymlinks@ in file-system-at.cc at 2.36.0),
-- which decides the ancestor its refusal of a link there names.
data AncestorOpen
  = -- | A Linux kernel that answers @openat2@ (Linux 5.6 and later, where
    -- nothing filters the call): the whole directory in one call under
    -- @RESOLVE_NO_SYMLINKS@, which fails without saying which component
    -- was the link.
    WholeOpen
  | -- | A kernel that answers @openat2@ with @ENOSYS@, and every host that
    -- is not Linux: a component at a time, each refused where it is a
    -- link.
    ComponentOpen
  deriving (Eq, Show)

-- | The 'AncestorOpen' upstream settles on, given whether the kernel
-- answers @openat2@: it tries the call, and from the first @ENOSYS@ the
-- process opens by component (@linux::openat2@ and
-- @openFileEnsureBeneathNoSymlinks@ in unix/file-system-at.cc at 2.36.0).
ancestorOpen :: Bool -> AncestorOpen
ancestorOpen kernelAnswers
  | kernelAnswers = WholeOpen
  | otherwise = ComponentOpen

-- | The 'AncestorOpen' of the host evaluation runs on, asked of its
-- kernel as upstream asks (@nn_openat2_answers@).  The kernel's answer
-- does not change while a process runs, so asking again each time gives
-- what upstream's one remembered answer gives.
hostAncestorOpen :: IO AncestorOpen
hostAncestorOpen = ancestorOpen . (/= 0) <$> c_nn_openat2_answers

foreign import ccall unsafe "nn_openat2.h nn_openat2_answers"
  c_nn_openat2_answers :: IO CInt

-- | Upstream's refusal of a path with a symlink among its ancestors
-- (@PosixDirectorySourceAccessor::openParent@ in posix-source-accessor.cc
-- at 2.36.0), given the directory above the path and the first of its
-- ancestors, from the root, that is a link: an open of the whole
-- directory names the directory, an open by component the link.
symlinkedAncestorMessage :: AncestorOpen -> Text -> Text -> Text
symlinkedAncestorMessage open parent firstLink = "path '" <> named <> "' (or its ancestor) is a symlink"
  where
    named = case open of
      WholeOpen -> parent
      ComponentOpen -> firstLink
