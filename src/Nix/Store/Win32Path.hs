-- | What the store's direct Win32 calls need to hand CreateFileW: a path,
-- and a flag the Win32 package does not export.  Built on Windows only:
-- the POSIX store opens through @unix@, which takes a path as it is.
module Nix.Store.Win32Path
  ( win32FilePath,
    win32LiteralPath,
    fileFlagOpenReparsePoint,
  )
where

import Data.List (isPrefixOf)
import Nix.HostPath (absolutePath)
import System.OsPath (decodeFS, encodeFS)
import qualified System.OsPath as OP
import System.Win32.File (FileAttributeOrFlag)
import System.Win32.Info (getFullPathName)

-- | The Win32 file-namespace spelling of a path (@\\\\?\\@), which
-- CreateFileW takes past MAX_PATH.  @base@ converts every path it
-- opens to this form, under either I\/O manager
-- (@__hs_create_device_name@ in GHC's utils\/fs\/fs.c), so a raw
-- CreateFileW without it would refuse long paths @base@ accepts.  The
-- namespace form is taken literally, so separators, @.@ and @..@ are
-- resolved first by GetFullPathNameW, as that conversion does.
win32FilePath :: FilePath -> IO FilePath
win32FilePath path
  | inNamespace path = pure path
  | otherwise = toNamespace <$> getFullPathName path

-- | 'win32FilePath' with each name of an absolute path taken as it is
-- written.  GetFullPathNameW drops the dots and spaces that a path ends in
-- and the dot that a folder's name ends in, and a node whose own name ends
-- so, which one made through the file namespace may, would be looked for
-- under another name.
win32LiteralPath :: FilePath -> IO FilePath
win32LiteralPath path = do
  collapsed <- OP.normalise . absolutePath mempty <$> encodeFS path
  if OP.isAbsolute collapsed && not (inNamespace path)
    then toNamespace <$> decodeFS collapsed
    else win32FilePath path

-- | Whether a path is spelled in a namespace already.
inNamespace :: FilePath -> Bool
inNamespace path = any (`isPrefixOf` path) [fileNamespace, "\\\\.\\", "\\??\\"]

-- | A full path, whose separators are backslashes, in the file namespace.
toNamespace :: FilePath -> FilePath
toNamespace full = case full of
  '\\' : '\\' : share -> fileNamespace <> "UNC\\" <> share
  _ -> fileNamespace <> full

-- | The prefix of a path that the system takes literally.
fileNamespace :: FilePath
fileNamespace = "\\\\?\\"

-- | @FILE_FLAG_OPEN_REPARSE_POINT@ (winbase.h), which "System.Win32.File"
-- does not export: open a link itself rather than what it points to.  A
-- create without it follows a link at the last component of the path, so
-- one that leads nowhere is created through; with it, the link is the
-- entry that exists.
fileFlagOpenReparsePoint :: FileAttributeOrFlag
fileFlagOpenReparsePoint = 0x00200000
