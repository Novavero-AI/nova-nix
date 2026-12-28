-- | The Windows calls that @nova-nix pc@ makes: on the registry of the user a
-- process runs as, on the programs that run in the user's session, and on what
-- the process itself may do.  @nova-nix self upgrade@ makes those on the
-- registry too, for the list of installed apps, which is the machine's where
-- an install is for every user.
--
-- A key is named by its path below @HKEY_CURRENT_USER@, or below the t'Hive' a
-- call is given, and each call opens it and closes it.  A call that Windows
-- refuses raises an 'IOError' with the name of the call and Windows' own words.
--
-- Windows only: the module is built on Windows alone.
module Nix.Pc.Win32
  ( -- * The user's registry
    keyThere,
    makeKey,
    removeEmptyKey,
    removeKeyTree,
    flushUserRegistry,
    readValue,
    writeValue,
    removeValue,

    -- * Any registry
    Hive (..),
    keyThereIn,
    makeKeyIn,
    readValueIn,
    peekValueIn,
    writeValueIn,
    removeValueIn,
    removeKeyTreeIn,
    subKeysIn,

    -- * The user's session
    tellSettingsChanged,
    setMouse,
    isElevatedHalf,
    isLimitedHalf,
  )
where

import Control.Exception (bracket)
import Control.Monad (join, void, when)
import Data.Bits ((.|.))
import qualified Data.ByteString as BS
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word32, Word8)
import Foreign.C.String (CWString, peekCWString, withCWString)
import Foreign.C.Types (CInt (..), CIntPtr (..), CUInt (..), CUIntPtr (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (allocaArray, withArray)
import Foreign.Ptr (Ptr, castPtr, intPtrToPtr, nullPtr, ptrToIntPtr)
import Foreign.Storable (peek, poke, sizeOf)
import Nix.Pc.Registry (RegistryValue (..))
import Nix.Store.Access (errorFileNotFound)
import System.Win32.Registry (REGSAM, kEY_QUERY_VALUE, kEY_READ, kEY_SET_VALUE)
import System.Win32.Types (ErrCode, HANDLE, failIf_, failUnlessSuccess, failWith)

-- ---------------------------------------------------------------------------
-- The user's registry
-- ---------------------------------------------------------------------------

-- | A root that the path of a key begins below.
data Hive
  = -- | @HKEY_CURRENT_USER@, the settings of the user a process runs as.
    UserHive
  | -- | @HKEY_LOCAL_MACHINE@, the machine's, which administrators write.
    MachineHive
  deriving (Eq, Show)

-- | The handle of a root (winreg.h), which is always open.
hiveHandle :: Hive -> HANDLE
hiveHandle UserHive = intPtrToPtr (-0x7FFFFFFF)
hiveHandle MachineHive = intPtrToPtr (-0x7FFFFFFE)

-- | @HKEY_CURRENT_USER@.
currentUser :: HANDLE
currentUser = hiveHandle UserHive

-- | Run an action on a key of the user's registry, or answer that there is
-- none.
withKey :: REGSAM -> String -> (HANDLE -> IO a) -> IO (Maybe a)
withKey = withKeyIn UserHive

-- | Run an action on a key, or answer that there is none.
withKeyIn :: Hive -> REGSAM -> String -> (HANDLE -> IO a) -> IO (Maybe a)
withKeyIn hive access path action = bracket open (traverse_ closeKey) (traverse action)
  where
    open = withCWString path $ \cPath -> alloca $ \keyOut -> do
      code <- c_RegOpenKeyExW (hiveHandle hive) cPath 0 access keyOut
      if code == errorFileNotFound
        then pure Nothing
        else do
          when (code /= 0) (failWith "RegOpenKeyExW" code)
          Just <$> peek keyOut

closeKey :: HANDLE -> IO ()
closeKey = failUnlessSuccess "RegCloseKey" . c_RegCloseKey

-- | Whether there is a key.
keyThere :: String -> IO Bool
keyThere = keyThereIn UserHive

-- | 'keyThere' of a key below any root.  It is opened to be read alone, so a
-- key the user may not write answers too.
keyThereIn :: Hive -> String -> IO Bool
keyThereIn hive path = isJust <$> withKeyIn hive kEY_QUERY_VALUE path (const (pure ()))

-- | Remove a key with every key and value below it, if it is there.
removeKeyTree :: String -> IO ()
removeKeyTree = removeKeyTreeIn UserHive

-- | 'removeKeyTree' of a key below any root.
removeKeyTreeIn :: Hive -> String -> IO ()
removeKeyTreeIn hive path = do
  there <- keyThereIn hive path
  when there $
    withCWString path (failUnlessSuccess "RegDeleteTreeW" . c_RegDeleteTreeW (hiveHandle hive))

-- | The names of the keys in a key, none where there is no key.
subKeysIn :: Hive -> String -> IO [String]
subKeysIn hive path = fmap (fromMaybe []) . withKeyIn hive kEY_READ path $ \key ->
  allocaArray keyNameRoom $ \name -> alloca $ \lengthOut ->
    let from index = do
          poke lengthOut (fromIntegral keyNameRoom)
          code <- c_RegEnumKeyExW key index name lengthOut nullPtr nullPtr nullPtr nullPtr
          if code == errorNoMoreItems
            then pure []
            else do
              when (code /= 0) (failWith "RegEnumKeyExW" code)
              found <- peekCWString name
              (found :) <$> from (index + 1)
     in from 0
  where
    -- A key's name has at most 255 characters (winreg.h), and its end.
    keyNameRoom = 256

-- | Make a key in one that is there.
makeKey :: String -> IO ()
makeKey = makeKeyIn UserHive

-- | 'makeKey' below any root.
makeKeyIn :: Hive -> String -> IO ()
makeKeyIn hive path = withCWString path $ \cPath -> alloca $ \keyOut -> do
  failUnlessSuccess "RegCreateKeyExW" (c_RegCreateKeyExW (hiveHandle hive) cPath 0 nullPtr 0 kEY_QUERY_VALUE nullPtr keyOut nullPtr)
  peek keyOut >>= closeKey

-- | Remove a key, if it is there and has no key and no value in it.
removeEmptyKey :: String -> IO ()
removeEmptyKey path = do
  empty <- withKey kEY_QUERY_VALUE path $ \key -> alloca $ \keysOut -> alloca $ \valuesOut -> do
    failUnlessSuccess "RegQueryInfoKeyW" (c_RegQueryInfoKeyW key nullPtr nullPtr nullPtr keysOut nullPtr nullPtr valuesOut nullPtr nullPtr nullPtr nullPtr)
    (\keys values -> keys == 0 && values == 0) <$> peek keysOut <*> peek valuesOut
  when (empty == Just True) $
    withCWString path (failUnlessSuccess "RegDeleteKeyW" . c_RegDeleteKeyW currentUser)

-- | Wait until all that was set in the user's registry is on the disk.  The
-- user's classes are a hive, and so a file, of their own.
flushUserRegistry :: IO ()
flushUserRegistry = do
  flush currentUser
  void (withKey kEY_QUERY_VALUE "Software\\Classes" flush)
  where
    flush = failUnlessSuccess "RegFlushKey" . c_RegFlushKey

-- | The value of a name in a key, if there is one.  The key is opened to be
-- written as well, so that one the user may not write is refused before
-- anything is changed.
readValue :: String -> String -> IO (Maybe RegistryValue)
readValue = readValueIn UserHive

-- | 'readValue' of a key below any root.
readValueIn :: Hive -> String -> String -> IO (Maybe RegistryValue)
readValueIn = valueWith (kEY_QUERY_VALUE .|. kEY_SET_VALUE)

-- | 'readValueIn' of a key that the user may not write, such as most of the
-- machine's.
peekValueIn :: Hive -> String -> String -> IO (Maybe RegistryValue)
peekValueIn = valueWith kEY_QUERY_VALUE

-- | The value of a name in a key opened with these rights.
valueWith :: REGSAM -> Hive -> String -> String -> IO (Maybe RegistryValue)
valueWith rights hive path name =
  fmap join . withKeyIn hive rights path $ \key ->
    withCWString name $ \cName -> alloca $ \typeOut -> alloca $ \sizeOut ->
      -- A value may grow after its size was asked for, and is then asked for
      -- again.
      let query room = do
            (code, size, found) <- allocaBytes (fromIntegral room) $ \buffer -> do
              poke sizeOut room
              code <- c_RegQueryValueExW key cName nullPtr typeOut buffer sizeOut
              size <- peek sizeOut
              found <- if code == 0 then BS.packCStringLen (castPtr buffer, fromIntegral size) else pure BS.empty
              pure (code, size, found)
            answer code size found
          answer code size found
            | code == 0 = Just . (`RegistryValue` found) <$> peek typeOut
            | code == errorFileNotFound = pure Nothing
            | code == errorMoreData = query size
            | otherwise = failWith "RegQueryValueExW" code
       in query firstRoom
  where
    -- Enough for most values, and a longer one says how much it needs.
    firstRoom = 256

-- | Set the value of a name in a key that is there.
writeValue :: String -> String -> RegistryValue -> IO ()
writeValue = writeValueIn UserHive

-- | 'writeValue' in a key below any root.
writeValueIn :: Hive -> String -> String -> RegistryValue -> IO ()
writeValueIn hive path name (RegistryValue kind bytes) =
  inKey hive path $ \key -> withCWString name $ \cName ->
    BS.useAsCStringLen bytes $ \(buffer, size) ->
      failUnlessSuccess "RegSetValueExW" (c_RegSetValueExW key cName 0 kind (castPtr buffer) (fromIntegral size))

-- | Remove the value of a name from a key.
removeValue :: String -> String -> IO ()
removeValue = removeValueIn UserHive

-- | 'removeValue' from a key below any root.
removeValueIn :: Hive -> String -> String -> IO ()
removeValueIn hive path name = inKey hive path $ \key -> withCWString name (failUnlessSuccess "RegDeleteValueW" . c_RegDeleteValueW key)

inKey :: Hive -> String -> (HANDLE -> IO ()) -> IO ()
inKey hive path action = withKeyIn hive kEY_SET_VALUE path action >>= maybe (failWith "RegOpenKeyExW" errorFileNotFound) pure

-- | @ERROR_NO_MORE_ITEMS@ (winerror.h).
errorNoMoreItems :: ErrCode
errorNoMoreItems = 259

-- | @ERROR_MORE_DATA@ (winerror.h).
errorMoreData :: ErrCode
errorMoreData = 234

-- ---------------------------------------------------------------------------
-- The user's session
-- ---------------------------------------------------------------------------

-- | Tell every window of the session that an area of the settings changed
-- (@WM_SETTINGCHANGE@), and wait for each to have read it, but not long for
-- one that does not answer.
tellSettingsChanged :: String -> IO ()
tellSettingsChanged area = withCWString area $ \cArea ->
  void (c_SendMessageTimeoutW everyWindow settingChange 0 (fromIntegral (ptrToIntPtr cArea)) abortIfHung answerMilliseconds nullPtr)
  where
    everyWindow = intPtrToPtr 0xFFFF
    settingChange = 0x001A
    abortIfHung = 0x0002
    answerMilliseconds = 1000

-- | Have the session's mouse move by these two thresholds and this speed,
-- which Windows otherwise reads from the registry only when the user signs in.
-- It refuses where the process is in no session with a mouse, over SSH for
-- one, and then the sign-in is still to come.
setMouse :: (CInt, CInt, CInt) -> IO ()
setMouse (threshold1, threshold2, speed) =
  withArray [threshold1, threshold2, speed] $ \motion -> void (c_SystemParametersInfoW spiSetMouse 0 motion 0)
  where
    spiSetMouse = 0x0004

-- | Whether the process is the full half of an administrator's split token:
-- started as administrator by a user who otherwise has the limited half.
-- Where there is no split, there is no other half, and it is not.
isElevatedHalf :: IO Bool
isElevatedHalf = (== fullHalf) <$> elevationType
  where
    fullHalf = 2

-- | Whether the process is the limited half of an administrator's split
-- token, so that the same account has a full one to be asked for.
isLimitedHalf :: IO Bool
isLimitedHalf = (== limitedHalf) <$> elevationType
  where
    limitedHalf = 3

-- | The @TOKEN_ELEVATION_TYPE@ of the process's token.
elevationType :: IO CInt
elevationType = alloca $ \kindOut -> alloca $ \sizeOut -> do
  failIf_ (== 0) "GetTokenInformation" (c_GetTokenInformation ownToken tokenElevationType kindOut (fromIntegral (sizeOf (0 :: CInt))) sizeOut)
  peek kindOut
  where
    -- What GetCurrentProcessToken gives: a handle that is always open.
    ownToken = intPtrToPtr (-4)
    tokenElevationType = 18

-- ---------------------------------------------------------------------------
-- The calls
-- ---------------------------------------------------------------------------

-- A registry call answers its failure as a LONG that is a Win32 error code,
-- none of which is negative.

foreign import ccall unsafe "windows.h RegOpenKeyExW"
  c_RegOpenKeyExW :: HANDLE -> CWString -> Word32 -> REGSAM -> Ptr HANDLE -> IO ErrCode

foreign import ccall unsafe "windows.h RegCreateKeyExW"
  c_RegCreateKeyExW :: HANDLE -> CWString -> Word32 -> CWString -> Word32 -> REGSAM -> Ptr () -> Ptr HANDLE -> Ptr Word32 -> IO ErrCode

foreign import ccall unsafe "windows.h RegCloseKey"
  c_RegCloseKey :: HANDLE -> IO ErrCode

foreign import ccall unsafe "windows.h RegDeleteKeyW"
  c_RegDeleteKeyW :: HANDLE -> CWString -> IO ErrCode

foreign import ccall unsafe "windows.h RegDeleteTreeW"
  c_RegDeleteTreeW :: HANDLE -> CWString -> IO ErrCode

foreign import ccall unsafe "windows.h RegQueryInfoKeyW"
  c_RegQueryInfoKeyW :: HANDLE -> CWString -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr () -> IO ErrCode

foreign import ccall unsafe "windows.h RegEnumKeyExW"
  c_RegEnumKeyExW :: HANDLE -> Word32 -> CWString -> Ptr Word32 -> Ptr Word32 -> CWString -> Ptr Word32 -> Ptr () -> IO ErrCode

foreign import ccall unsafe "windows.h RegQueryValueExW"
  c_RegQueryValueExW :: HANDLE -> CWString -> Ptr Word32 -> Ptr Word32 -> Ptr Word8 -> Ptr Word32 -> IO ErrCode

foreign import ccall unsafe "windows.h RegSetValueExW"
  c_RegSetValueExW :: HANDLE -> CWString -> Word32 -> Word32 -> Ptr Word8 -> Word32 -> IO ErrCode

foreign import ccall unsafe "windows.h RegDeleteValueW"
  c_RegDeleteValueW :: HANDLE -> CWString -> IO ErrCode

-- It waits for the disk.
foreign import ccall safe "windows.h RegFlushKey"
  c_RegFlushKey :: HANDLE -> IO ErrCode

-- It waits for other programs.
foreign import ccall safe "windows.h SendMessageTimeoutW"
  c_SendMessageTimeoutW :: HANDLE -> CUInt -> CUIntPtr -> CIntPtr -> CUInt -> CUInt -> Ptr CUIntPtr -> IO CIntPtr

foreign import ccall unsafe "windows.h SystemParametersInfoW"
  c_SystemParametersInfoW :: CUInt -> CUInt -> Ptr CInt -> CUInt -> IO CInt

foreign import ccall unsafe "windows.h GetTokenInformation"
  c_GetTokenInformation :: HANDLE -> CInt -> Ptr CInt -> Word32 -> Ptr Word32 -> IO CInt
