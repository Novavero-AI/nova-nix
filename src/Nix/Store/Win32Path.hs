-- | What the store's direct Win32 calls need to hand CreateFileW: a path,
-- and a flag the Win32 package does not export.  Built on Windows only:
-- the POSIX store opens through @unix@, which takes a path as it is.
module Nix.Store.Win32Path
  ( win32FilePath,
    fileFlagOpenReparsePoint,
  )
where

import Data.List (isPrefixOf)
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
  | any (`isPrefixOf` path) namespacePrefixes = pure path
  | otherwise = toNamespace <$> getFullPathName path
  where
    namespacePrefixes = [fileNamespace, "\\\\.\\", "\\??\\"]
    toNamespace full = case full of
      '\\' : '\\' : share -> fileNamespace <> "UNC\\" <> share
      _ -> fileNamespace <> full
    fileNamespace = "\\\\?\\"

-- | @FILE_FLAG_OPEN_REPARSE_POINT@ (winbase.h), which "System.Win32.File"
-- does not export: open a link itself rather than what it points to.  A
-- create without it follows a link at the last component of the path, so
-- one that leads nowhere is created through; with it, the link is the
-- entry that exists.
fileFlagOpenReparsePoint :: FileAttributeOrFlag
fileFlagOpenReparsePoint = 0x00200000
