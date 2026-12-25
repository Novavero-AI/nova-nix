{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The executable bit, on a platform that does not have one.
--
-- Windows' 'System.Directory.getPermissions' answers from the file
-- extension, not a real bit, so a NAR round-trip through it loses
-- executability and the substituter rejects a mismatched hash. The bit is
-- instead stored in an NTFS alternate data stream ('execStreamName') whose
-- presence is the bit and whose bytes are always 'execStreamContent': set
-- before a store path is sealed read-only, and carried across copies
-- explicitly since 'Dir.copyFile' drops it. On Unix this all collapses to
-- the mode bit.
module Nix.Store.ExecBit
  ( ownerExecuteBit,
    isExecutable,
    markExecutable,
    markExecutableOsPath,
    copyExecMark,
    recordedExecutable,
    serialiseOptions,
    serialiseFromPath,
    serialiseIfReadable,
    withNarSource,
    foldNar,
    narOfPath,
    narHashOfPath,
    execStreamName,
    execStreamContent,
  )
where

import Control.Exception (Handler (..), IOException, bracket_, catches)
import Control.Monad (unless, when)
#if defined(mingw32_HOST_OS)
import Control.Exception (bracket, catch)
import Data.Bits ((.|.))
#else
import Data.Bits (testBit)
#endif
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified NovaCache.Hash as Hash
import qualified NovaCache.NAR as NAR
import qualified System.Directory as Dir
import qualified System.Directory.OsPath as OsDir
import qualified System.Info
import System.OsPath (OsPath, decodeFS, encodeFS)
#if defined(mingw32_HOST_OS)
import Nix.Store.Win32Path (win32FilePath)
import System.Win32.File (closeHandle, createFile, fILE_ATTRIBUTE_NORMAL, fILE_SHARE_DELETE, fILE_SHARE_READ, fILE_SHARE_WRITE, oPEN_EXISTING)
#else
import System.Posix.Files (fileMode, getSymbolicLinkStatus)
#endif

-- | The bit of a POSIX mode that lets the owner execute the node
-- (@S_IXUSR@), counted from the least significant.  A store node's
-- canonical mode and a tar header's mode both use it.
ownerExecuteBit :: Int
ownerExecuteBit = 6

-- | The alternate data stream whose presence marks a file executable.
-- Named for this project so it cannot collide with @Zone.Identifier@ or
-- another tool's stream.
execStreamName :: String
execStreamName = "nova.exec"

-- | What the stream that marks a file executable holds.  Only its presence
-- says anything, so a store node's stream holds these bytes and no others,
-- and a build's own bytes in it are replaced when the node is made
-- canonical.
execStreamContent :: BS.ByteString
execStreamContent = BS8.pack "1"

-- | Whether the exec bit needs the stream representation.  A plain
-- comparison rather than CPP: the same binary is not built for both, but
-- keeping one code path means the Unix branch is type-checked on Windows
-- and vice versa.  'isExecutable' is the exception: reading a mode needs
-- the @unix@ package, which only a POSIX build has, so it is split by CPP.
usesStream :: Bool
usesStream = System.Info.os == "mingw32"

-- | The stream that marks a file, addressable through ordinary file IO.
execStreamPath :: FilePath -> FilePath
execStreamPath path = path ++ ":" ++ execStreamName

-- | Whether a regular file is executable, by whichever representation the
-- platform keeps it in.  On Unix that is the owner-execute bit of the
-- file's own mode, as upstream's dump reads it, not what this process may
-- do, which root or an access control entry would answer otherwise;
-- the flag lands in NAR bytes, so a divergence moves a hash.  On Windows
-- it is whether the file has the stream, asked of the system by the name
-- 'markExecutable' writes the stream under, whatever the file is named.
isExecutable :: FilePath -> IO Bool
#if defined(mingw32_HOST_OS)
-- The stream is opened by its name spelled as @base@ spells a path it
-- opens, which the write goes through ('win32FilePath'), and is not asked
-- of "System.Directory": that rebuilds a path from its components with
-- @filepath@'s @joinPath@, which reads a component that starts with an
-- ASCII letter and a colon as a drive and drops every component before
-- it, so the stream of a file whose name is one ASCII letter would be
-- looked for on a file of that name at the root of the drive.  No right
-- to the stream's data is asked for, so an access list that refuses its
-- reading does not stop the open; any open that fails, nothing having the
-- name or the volume keeping no streams among the causes, reads as a file
-- that is not executable, as the read answered before.
isExecutable path =
  bracket (open =<< win32FilePath (execStreamPath path)) closeHandle (const (pure True)) `catch` absent
  where
    open stream = createFile stream 0 (fILE_SHARE_READ .|. fILE_SHARE_WRITE .|. fILE_SHARE_DELETE) Nothing oPEN_EXISTING fILE_ATTRIBUTE_NORMAL Nothing
    absent :: IOException -> IO Bool
    absent _ = pure False
#else
isExecutable path = (`testBit` ownerExecuteBit) . fileMode <$> getSymbolicLinkStatus path
#endif

-- | Mark a regular file executable.
--
-- A stream cannot be created on a read-only file, and a copy out of a
-- sealed store path is read-only by the time it exists: @directory@'s
-- 'Dir.copyFile' is @atomicCopyFileContents@ with @copyPermissions@ from
-- the source as its post-action, and that post-action runs on the
-- replacement file just before it is renamed into place, so on Windows the
-- destination carries the source's @FILE_ATTRIBUTE_READONLY@ from the
-- moment it appears.  Marking before the copy is not an option either --
-- the rename would replace whatever stream had been written.  So the write
-- is bracketed by clearing and restoring the attribute, which leaves an
-- already-writable file exactly as it was, and every caller gets this
-- rather than each remembering the order.
markExecutable :: FilePath -> IO ()
markExecutable path = markExecutableOsPath =<< encodeFS path

-- | 'markExecutable' on a platform-native path, for a writer holding a
-- name as bytes: on POSIX the mode is set on exactly those bytes.
markExecutableOsPath :: OsPath -> IO ()
markExecutableOsPath path
  | usesStream = do
      perms <- OsDir.getPermissions path
      let writable = Dir.writable perms
      -- The stream is reached by name through the 'FilePath' file API;
      -- a Windows path is UTF-16, so decoding it is exact.
      streamPath <- execStreamPath <$> decodeFS path
      bracket_
        (unless writable (OsDir.setPermissions path (Dir.setOwnerWritable True perms)))
        (unless writable (OsDir.setPermissions path perms))
        (BS.writeFile streamPath execStreamContent)
  | otherwise = do
      perms <- OsDir.getPermissions path
      OsDir.setPermissions path (Dir.setOwnerExecutable True perms)

-- | Carry a file's exec mark from one path to another.  'Dir.copyFile'
-- copies the unnamed stream only, so without this a copy silently
-- de-executables its result.
copyExecMark :: FilePath -> FilePath -> IO ()
copyExecMark from to = do
  exec <- isExecutable from
  when exec (markExecutable to)

-- | A file's entry with the executable bit a record gives it, where the
-- platform keeps the bit in a stream ('execStreamName'), which only this
-- project writes, so a file another program made carries none; on any
-- other platform, and for an entry that is no regular file, the entry as
-- it was read.  A Git work tree's file takes the mode git's index
-- records, which is where git keeps the bit on such a platform.
recordedExecutable :: Bool -> NAR.NarEntry -> NAR.NarEntry
recordedExecutable recorded entry = case entry of
  NAR.NarRegular _ contents | usesStream -> NAR.NarRegular recorded contents
  _ -> entry

-- | nova-cache serialise options under a case-hack mode, with each
-- regular file's executable flag taken from where its host keeps it.  On
-- POSIX the walk takes the flag from the mode it read when it classified
-- the entry, as upstream's dump does, so the flag is the listed file's
-- own even when a directory on its way is replaced by a symlink during
-- the walk, which a read by the file's path would follow.  Windows has no
-- mode bit, so nova-nix's own rule decides: the walk asks 'isExecutable'
-- per regular file, with the on-disk (case-hack-suffixed) name, which is
-- exactly the file 'isExecutable' stats.
serialiseOptions :: NAR.CaseHack -> NAR.SerialiseOptions
serialiseOptions mode =
  NAR.defaultSerialiseOptions {NAR.soCaseHack = mode, NAR.soExecBit = execBit}
  where
    execBit
      | usesStream = NAR.ExecBitFromPath isExecutable
      | otherwise = NAR.ExecBitFromMode

-- | 'NovaCache.NAR.serialiseFromPath', with every regular file's
-- executable flag taken as 'serialiseOptions' says.  The walk is
-- nova-cache's own -- name safety, case-hack folding and entry ordering
-- are subtle and belong there -- and it answers the flag during the
-- walk, so the archive needs no rewrite after it.
-- The case-hack mode is the reader's: a store path's volume decides
-- it ('Nix.Store.CaseSensitive.volumeCaseHack'), and the process does
-- for a source ('Nix.Store.CaseSensitive.processCaseHack').
serialiseFromPath :: NAR.CaseHack -> FilePath -> IO NAR.NarEntry
serialiseFromPath = NAR.serialiseFromPathOpts . serialiseOptions

-- | 'serialiseFromPath', or 'Nothing' when the tree cannot be read into
-- an archive: an access that failed ('NAR.NarWalkError') or an entry the
-- walk refuses, such as one of a type a NAR cannot hold (an
-- 'IOException').  For a caller that treats an unreadable tree as one
-- that is not there; anything else, an asynchronous exception included,
-- passes through.
serialiseIfReadable :: NAR.CaseHack -> FilePath -> IO (Maybe NAR.NarEntry)
serialiseIfReadable mode path =
  (Just <$> serialiseFromPath mode path)
    `catches` [ Handler (\(_ :: NAR.NarWalkError) -> pure Nothing),
                Handler (\(_ :: IOException) -> pure Nothing)
              ]

-- | 'NovaCache.NAR.withNarSource' through the same exec-bit source of
-- truth: the path's NAR as a pull source of chunks, no file's contents
-- held whole.
withNarSource :: NAR.CaseHack -> FilePath -> (IO BS.ByteString -> IO a) -> IO a
withNarSource = NAR.withNarSourceOpts . serialiseOptions

-- | Pull a NAR to its end ('withNarSource') and answer its SHA-256, still
-- to be finished, its size, and what a step over its chunks makes from the
-- start given.  Each result of the step is forced as it is made, so no
-- chunk is held once the step has let go of it.
foldNar :: (a -> BS.ByteString -> a) -> a -> IO BS.ByteString -> IO (Hash.HashContext, Int, a)
foldNar step start pull = go Hash.hashInit 0 start
  where
    go !hashing !size !made = do
      chunk <- pull
      if BS.null chunk
        then pure (hashing, size, made)
        else go (Hash.hashUpdate hashing chunk) (size + BS.length chunk) (step made chunk)

-- | The SHA-256 and the size of a path's NAR, read as it streams through
-- the exec-bit source of truth 'serialiseFromPath' reads.
narOfPath :: NAR.CaseHack -> FilePath -> IO (Hash.NixHash, Int)
narOfPath mode path = do
  (hashing, size, ()) <- withNarSource mode path (foldNar const ())
  pure (Hash.hashFinalize hashing, size)

-- | The hash of 'narOfPath' alone.
narHashOfPath :: NAR.CaseHack -> FilePath -> IO Hash.NixHash
narHashOfPath mode path = fst <$> narOfPath mode path
