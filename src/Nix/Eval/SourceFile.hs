{-# LANGUAGE CPP #-}

-- | A source file's bytes, the file opened and typed as upstream's
-- accessor opens and types a file.
--
-- Nix 2.36.0 opens the file and states what it opened
-- (@PosixDirectorySourceAccessor::readFile@ in posix-source-accessor.cc):
-- what is no regular file there, a directory, a device, a pipe or a socket
-- that opens, is refused before a byte of it is read.  The type is the
-- open file's, so nothing put in its place after a check can be read
-- instead.  On POSIX the open is a blocking one, as upstream's is, so a
-- pipe with no writer holds it until a writer opens the pipe, and an
-- interrupt ends the wait.  On Windows upstream opens the file with no
-- @FILE_NON_DIRECTORY_FILE@, so that a directory opens and is refused as
-- one on Unix is; the open here asks for backup semantics, which GHC's
-- own open does not, for the same reason.
module Nix.Eval.SourceFile
  ( readRegularFile,
  )
where

import Control.Exception (finally, mask, onException)
import qualified Data.ByteString as BS
import GHC.IO.Device (IODeviceType (RegularFile))
import GHC.IO.IOMode (IOMode (ReadMode))
import System.IO (Handle, hClose)
import System.IO.Error (eofErrorType, ioeSetFileName, mkIOError, modifyIOError)

#if defined(mingw32_HOST_OS)
import Data.Bits ((.&.), (.|.))
import Foreign.C.Error (throwErrnoIfMinus1)
import Foreign.Ptr (ptrToIntPtr)
import GHC.IO.Handle.FD (fdToHandle')
import GHC.IO.SubSystem (IoSubSystem (..), ioSubSystem)
import Nix.Store.Win32Path (win32FilePath)
import System.Posix.Internals (c_close, o_BINARY, o_RDONLY)
import System.Win32.File
  ( BY_HANDLE_FILE_INFORMATION (..),
    closeHandle,
    createFile,
    fILE_ATTRIBUTE_DIRECTORY,
    fILE_FLAG_BACKUP_SEMANTICS,
    fILE_FLAG_OVERLAPPED,
    fILE_SHARE_READ,
    fILE_SHARE_WRITE,
    fILE_TYPE_DISK,
    gENERIC_READ,
    getFileInformationByHandle,
    getFileType,
    oPEN_EXISTING,
  )
import System.Win32.Types (hANDLEToHandle, _open_osfhandle)
#else
import Data.Bits ((.|.))
import Foreign.C.Error (throwErrnoIfMinus1Retry, throwErrnoIfMinus1Retry_)
import Foreign.Marshal.Alloc (allocaBytes)
import qualified GHC.IO.Device as Device
import qualified GHC.IO.FD as FD
import GHC.IO.Handle.FD (mkHandleFromFD)
import System.Posix.Internals (c_close, c_fstat, c_interruptible_open, o_NOCTTY, o_RDONLY, s_isreg, sizeof_stat, st_dev, st_ino, st_mode, st_size, withFilePath)
#endif

-- | The bytes of the file at a path, or 'Nothing' when what opens there is
-- no regular file, a directory among them.  The open waits as a blocking
-- open waits: on a pipe, for a writer.  Exactly the size the open file's
-- status gives is read into one buffer, so a regular file whose status
-- gives size zero reads as empty, as upstream's accessor reads one
-- (@readFile@ in posix-source-accessor.cc at 2.36.0); a file whose bytes
-- end before that size, as a shrunk file's would, raises an end-of-file
-- 'Control.Exception.IOException', which the evaluator words as upstream
-- words @copyFdRange@'s refusal: @unexpected end-of-file reading from
-- \"%s\"@.  A failed open or read raises its own 'Control.Exception.IOException',
-- naming the path, as GHC's own open names it.
readRegularFile :: FilePath -> IO (Maybe BS.ByteString)
#if defined(mingw32_HOST_OS)
readRegularFile path = modifyIOError (`ioeSetFileName` path) $ do
  target <- win32FilePath path
  -- The handle is adopted with interrupts masked, so it is closed once,
  -- by the adopting handle or here.
  mask $ \restore -> do
    file <- createFile target gENERIC_READ (fILE_SHARE_READ .|. fILE_SHARE_WRITE) Nothing oPEN_EXISTING flags Nothing
    stated <- regularSize file `onException` closeHandle file
    case stated of
      Nothing -> Nothing <$ closeHandle file
      Just size -> do
        handle <- adopted file
        Just <$> restore (readSized size handle) `finally` hClose handle
  where
    -- The overlapped flag is what the native I/O manager needs from a
    -- handle it adopts.
    flags = case ioSubSystem of
      IoPOSIX -> fILE_FLAG_BACKUP_SEMANTICS
      IoNative -> fILE_FLAG_BACKUP_SEMANTICS .|. fILE_FLAG_OVERLAPPED
    -- The handle made a Haskell one for reading.  The native I/O manager
    -- takes the access the handle was opened with.  The descriptor-based
    -- one would take any descriptor it adopts for reading and writing
    -- (@fdGetMode@ has no flags to read on Windows), and so lock the file
    -- against every other handle the process opens on it; the descriptor
    -- is made read-only and adopted for reading, which locks it as GHC's
    -- own open for reading does.
    adopted file = case ioSubSystem of
      IoNative -> hANDLEToHandle file `onException` closeHandle file
      IoPOSIX -> do
        fd <- throwErrnoIfMinus1 "_open_osfhandle" (_open_osfhandle (fromIntegral (ptrToIntPtr file)) (o_RDONLY .|. o_BINARY)) `onException` closeHandle file
        fdToHandle' fd (Just RegularFile) False path ReadMode True `onException` c_close fd
    -- The size of a file on a disk that is no directory, from the handle.
    regularSize file = do
      kind <- getFileType file
      if kind /= fILE_TYPE_DISK
        then pure Nothing
        else do
          info <- getFileInformationByHandle file
          pure $
            if bhfiFileAttributes info .&. fILE_ATTRIBUTE_DIRECTORY /= 0
              then Nothing
              else Just (fromIntegral (bhfiSize info))
#else
readRegularFile path =
  modifyIOError (`ioeSetFileName` path) . withFilePath path $ \file ->
    -- The descriptor is made a handle with interrupts masked, as GHC's
    -- own open makes one, so it is closed once, by the handle or here.
    -- The open is interruptible all the same.
    mask $ \restore -> do
      fd <- throwErrnoIfMinus1Retry "openFile" (c_interruptible_open file (o_RDONLY .|. o_NOCTTY) 0)
      stated <- regularStatus fd `onException` c_close fd
      case stated of
        Nothing -> Nothing <$ c_close fd
        Just (size, device, inode) -> do
          (descriptor, _) <- FD.mkFD fd ReadMode (Just (RegularFile, device, inode)) False False `onException` c_close fd
          handle <- mkHandleFromFD descriptor RegularFile path ReadMode False Nothing `onException` Device.close descriptor
          Just <$> restore (readSized size handle) `finally` hClose handle
  where
    -- The size, device and inode of a regular file, from one fstat of the
    -- descriptor.
    regularStatus fd = allocaBytes sizeof_stat $ \status -> do
      throwErrnoIfMinus1Retry_ "fstat" (c_fstat fd status)
      mode <- st_mode status
      if s_isreg mode
        then (\size device inode -> Just (fromIntegral size, device, inode)) <$> st_size status <*> st_dev status <*> st_ino status
        else pure Nothing
#endif

-- | A regular file's bytes through its handle: exactly the size its
-- status gave read into one buffer.  A file whose bytes end before that
-- size, as a shrunk file's would, raises an 'Control.Exception.IOException'
-- typed as end-of-file, which 'Nix.Eval.SourceError.sourceErrorMessage'
-- words as upstream 2.36.0's @copyFdRange@ words it
-- (@unexpected end-of-file reading from \"%s\"@, in file-descriptor.cc).
-- 'mkIOError' stores its string argument in @ioe_location@ and leaves
-- @ioe_description@ empty; the evaluator reads @ioe_description@ for a
-- read's reason ('Nix.Eval.SourceError.failureReason'), so the location
-- names the Haskell call site and the end-of-file text is given by the
-- type, which 'Nix.Eval.SourceError.sourceErrorMessage' turns into
-- upstream's line.
readSized :: Int -> Handle -> IO BS.ByteString
readSized size handle = do
  bytes <- BS.hGet handle size
  if BS.length bytes < size
    then ioError (mkIOError eofErrorType "hGet" (Just handle) Nothing)
    else pure bytes
