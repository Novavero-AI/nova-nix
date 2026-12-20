-- | Why a file could not be read, in upstream's words, for the readers
-- that read a file as upstream reads one: opened, then read 64 KiB at a
-- time.  Upstream names the file where its open fails, and on a Unix host
-- names none where a read fails.
--
-- GHC refuses to open a directory as of an inappropriate type, where a
-- Unix host opens one and refuses to read it, so on a Unix host a
-- directory is refused as upstream's read of it is.  On Windows, whose
-- open of a directory fails for upstream too, it is refused as an open.
--
-- Each wording takes the 'Host' it is for, so both hosts' can be had, and
-- tested, on either; a reader passes 'Nix.Host.currentHost'.  The reason
-- is GHC's description of the failure, which on Windows is not the
-- system's message upstream gives (such as @Access is denied.@).
module Nix.FileRead
  ( openingFailure,
    readingFailure,
  )
where

import Data.ByteString (ByteString)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign.C.Error (eISDIR, errnoToIOError)
import GHC.IO.Exception (IOErrorType (InappropriateType), IOException (..))
import Nix.Host (Host (..))

-- | Why the file named, spelled as given, could not be opened to be read
-- on the host given: @opening file \"NAME\": @ and the reason, as upstream
-- words the failure of its open.  On a Unix host, a refusal of an
-- inappropriate type, when the action given says the file is a directory,
-- is the refusal of upstream's read of it ('readingFailure'); the action
-- is run for no other refusal, and on no other host.
openingFailure :: Host -> ByteString -> IO Bool -> IOException -> IO ByteString
openingFailure host name isDirectory err = do
  directory <- if ioe_type err == InappropriateType && host == PosixHost then isDirectory else pure False
  pure $
    if directory
      then readingFailure host name (errnoToIOError "" eISDIR Nothing Nothing)
      else "opening file \"" <> name <> "\": " <> reasonOf err

-- | Why a read of the open file named, spelled as given, failed on the
-- host given, as upstream words the failure of a read of the 64 KiB it
-- reads at a time: on a Unix host @read of 65536 bytes: @ and the reason,
-- naming no file, and on Windows @reading 65536 bytes from \"NAME\": @ and
-- the reason, where upstream names the file its handle resolves to.
readingFailure :: Host -> ByteString -> IOException -> ByteString
readingFailure host name err = case host of
  PosixHost -> "read of " <> chunk <> " bytes: " <> reasonOf err
  WindowsHost -> "reading " <> chunk <> " bytes from \"" <> name <> "\": " <> reasonOf err
  where
    chunk = TE.encodeUtf8 (T.pack (show readChunkBytes))

-- | How many bytes upstream reads of a file at a time.
readChunkBytes :: Int
readChunkBytes = 64 * 1024

-- | The reason a call failed, as GHC describes it.
reasonOf :: IOException -> ByteString
reasonOf = TE.encodeUtf8 . T.pack . ioe_description
