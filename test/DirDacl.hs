{-# LANGUAGE CPP #-}

-- | A directory's or a file's DACL as Windows reads it back, for the store
-- access tests: whether it is protected and each of its entries, through
-- GetNamedSecurityInfoW (test/cbits/nn_test_dacl.c), an entry's owner,
-- and the user the process runs as.  A POSIX entry has no DACL, so each
-- answers 'Nothing' there.  It also holds a file open with no sharing, as
-- another process that locks a file does, and for the right to delete it, as
-- one that renames a file does.
module DirDacl
  ( Dacl (..),
    DaclEntry (..),
    entryDacl,
    linkDacl,
    entryOwner,
    processUserSid,
    withFileHeldOpen,
    withFileHeldToDelete,
  )
where

import Data.Text (Text)
import Data.Word (Word32, Word8)

#if defined(mingw32_HOST_OS)
import Control.Exception (bracket, finally)
import Control.Monad (when)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import Foreign.C.String (CString, CWString, peekCString, peekCWString, withCWString)
import Foreign.C.Types (CInt (..), CLong (..), CULong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Marshal.Utils (maybePeek)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
#endif

-- | One entry of a DACL: its type (0 allows, 1 denies), its flags (the
-- inheritance bits among them), its access mask, and the SID it names,
-- which only an allow or deny entry is read for.
data DaclEntry = DaclEntry
  { deType :: !Word8,
    deFlags :: !Word8,
    deMask :: !Word32,
    deSid :: !(Maybe Text)
  }
  deriving (Eq, Ord, Show)

-- | A directory's or a file's DACL: whether it is protected, taking no
-- entry from its parent, and its entries in order.
data Dacl = Dacl
  { daclProtected :: !Bool,
    daclEntries :: ![DaclEntry]
  }
  deriving (Eq, Show)

-- | The DACL of the directory or file at the path, or 'Nothing' off
-- Windows.  A failure to read it, or an entry with no DACL to read,
-- throws.
entryDacl :: FilePath -> IO (Maybe Dacl)

-- | 'entryDacl' of the link at the path itself, and not of what it leads to.
linkDacl :: FilePath -> IO (Maybe Dacl)

-- | The SID of the user this process runs as, as nova-nix reads it for
-- the grants it writes, or 'Nothing' off Windows.
processUserSid :: IO (Maybe Text)

-- | The SID of the owner of the entry at the path, or 'Nothing' off
-- Windows.  A failure to read it throws.
entryOwner :: FilePath -> IO (Maybe Text)

-- | Run an action while the file at the path is held open for reading with
-- no sharing, so that any other open of its data is refused, and release it
-- after.  Off Windows the action runs with the file as it is.  A failure to
-- open it throws.
withFileHeldOpen :: FilePath -> IO a -> IO a

-- | Run an action while the file at the path is held open for the right to
-- delete it, all access shared, so that any open that does not share delete
-- access is refused, and release it after.  Off Windows the action runs with
-- the file as it is.  A failure to open it throws.
withFileHeldToDelete :: FilePath -> IO a -> IO a

#if defined(mingw32_HOST_OS)

foreign import ccall unsafe "nn_test_dacl_read"
  c_nn_test_dacl_read :: CWString -> Ptr (Ptr ()) -> IO CULong

foreign import ccall unsafe "nn_test_link_dacl_read"
  c_nn_test_link_dacl_read :: CWString -> Ptr (Ptr ()) -> IO CULong

foreign import ccall unsafe "nn_test_dacl_protected"
  c_nn_test_dacl_protected :: Ptr () -> IO CInt

foreign import ccall unsafe "nn_test_dacl_count"
  c_nn_test_dacl_count :: Ptr () -> IO CLong

foreign import ccall unsafe "nn_test_dacl_entry"
  c_nn_test_dacl_entry :: Ptr () -> CULong -> Ptr CULong -> Ptr CWString -> IO CULong

foreign import ccall unsafe "nn_token_user_sid"
  c_nn_token_user_sid :: Ptr CWString -> Ptr CString -> IO CULong

foreign import ccall unsafe "LocalFree"
  c_LocalFree :: Ptr a -> IO (Ptr a)

foreign import ccall unsafe "nn_test_owner_read"
  c_nn_test_owner_read :: CWString -> Ptr CWString -> IO CULong

foreign import ccall unsafe "nn_test_hold_open"
  c_nn_test_hold_open :: CWString -> Ptr (Ptr ()) -> IO CULong

foreign import ccall unsafe "nn_test_hold_to_delete"
  c_nn_test_hold_to_delete :: CWString -> Ptr (Ptr ()) -> IO CULong

foreign import ccall unsafe "nn_test_release_open"
  c_nn_test_release_open :: Ptr () -> IO ()

entryDacl = daclThrough "GetNamedSecurityInfoW" c_nn_test_dacl_read

linkDacl = daclThrough "nn_test_link_dacl_read" c_nn_test_link_dacl_read

-- | The DACL a call, given by its name, reads at the path.
daclThrough :: String -> (CWString -> Ptr (Ptr ()) -> IO CULong) -> FilePath -> IO (Maybe Dacl)
daclThrough call reading path =
  withCWString path $ \cPath -> alloca $ \out -> do
    succeeded call =<< reading cPath out
    descriptor <- peek out
    (Just <$> readDacl descriptor) `finally` c_LocalFree descriptor

entryOwner path =
  withCWString path $ \cPath -> alloca $ \sidOut -> do
    succeeded "GetNamedSecurityInfoW" =<< c_nn_test_owner_read cPath sidOut
    Just <$> (takeWideString =<< peek sidOut)

withFileHeldOpen = heldBy c_nn_test_hold_open

withFileHeldToDelete = heldBy c_nn_test_hold_to_delete

-- | Run an action while the handle a call opens at the path is held.
heldBy :: (CWString -> Ptr (Ptr ()) -> IO CULong) -> FilePath -> IO a -> IO a
heldBy hold path action = bracket open c_nn_test_release_open (const action)
  where
    open = withCWString path $ \cPath -> alloca $ \handleOut -> do
      succeeded "CreateFileW" =<< hold cPath handleOut
      peek handleOut

processUserSid =
  alloca $ \sidOut -> alloca $ \failedOut -> do
    code <- c_nn_token_user_sid sidOut failedOut
    call <- maybePeek peekCString =<< peek failedOut
    succeeded (fromMaybe "nn_token_user_sid" call) code
    Just <$> (takeWideString =<< peek sidOut)

-- | The protection and entries of a security descriptor's DACL.
readDacl :: Ptr () -> IO Dacl
readDacl descriptor = do
  protected <- c_nn_test_dacl_protected descriptor
  count <- c_nn_test_dacl_count descriptor
  when (protected < 0) (ioError (userError "GetSecurityDescriptorControl failed"))
  when (count < 0) (ioError (userError "the entry has no DACL to read"))
  Dacl (protected == 1) <$> traverse (readEntry descriptor . fromIntegral) [0 .. count - 1]

-- | One entry of a security descriptor's DACL.
readEntry :: Ptr () -> CULong -> IO DaclEntry
readEntry descriptor index =
  allocaArray entryFieldCount $ \fields -> alloca $ \sidOut -> do
    succeeded "GetAce" =<< c_nn_test_dacl_entry descriptor index fields sidOut
    values <- peekArray entryFieldCount fields
    sid <- peek sidOut
    named <- maybePeek takeWideString sid
    case values of
      [kind, flags, mask] -> pure (DaclEntry (fromIntegral kind) (fromIntegral flags) (fromIntegral mask) named)
      _ -> ioError (userError "nn_test_dacl_entry wrote the wrong number of fields")

-- | The fields nn_test_dacl_entry writes: type, flags and mask.
entryFieldCount :: Int
entryFieldCount = 3

-- | A string the Win32 API allocated, read and then released.
takeWideString :: CWString -> IO Text
takeWideString str = (T.pack <$> peekCWString str) `finally` c_LocalFree str

-- | Throw unless a Win32 call's error code is 0.
succeeded :: String -> CULong -> IO ()
succeeded call code =
  when (code /= 0) (ioError (userError (call <> " failed with Win32 error " <> show code)))

#else

entryDacl _ = pure Nothing

linkDacl _ = pure Nothing

entryOwner _ = pure Nothing

processUserSid = pure Nothing

withFileHeldOpen _ action = action

withFileHeldToDelete _ action = action

#endif
