-- | The messages upstream gives a failed read of a source path.
--
-- Nix 2.36.0 reads source paths through @UnionSourceAccessor@, which
-- lstats a path before it reads it, over @PosixDirectorySourceAccessor@
-- (posix-source-accessor.cc), which names the access that failed and the
-- path, and appends @strerror@ to a failed system call's.  GHC raises the
-- same failures as 'IOException's whose text names the Haskell function
-- instead, so each access the evaluator makes is tagged and its failure
-- reworded here.
module Nix.Eval.SourceError
  ( SourceAccess (..),
    sourceErrorMessage,
    notRegularFileMessage,
  )
where

import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Foreign.C.Error (Errno (..), eISDIR, eLOOP, eNOTDIR)
import GHC.IO.Exception (IOErrorType (InappropriateType), IOException (..))
import System.IO.Error (isDoesNotExistError)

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
    | otherwise -> "opening directory '" <> path <> "': " <> reason
  where
    errnoIs code = fmap Errno (ioe_errno err) == Just code
    -- An errno-derived IOException carries strerror as its description.
    reason = T.pack (ioe_description err)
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
