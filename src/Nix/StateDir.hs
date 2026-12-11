{-# LANGUAGE CPP #-}

-- | The system state directory, where upstream Nix keeps root's profiles
-- (and so root's channels), the daemon's socket and the build users'
-- pool.  One reading serves every one of them, so they cannot disagree.
--
-- It is @NIX_STATE_DIR@ when that is set and not empty, collapsed
-- lexically; otherwise the host's own directory: @\/nix\/var\/nix@ on a
-- Posix host, and on Windows @nix\\state@ in the all-users application
-- data folder, which Windows is asked for rather than the environment
-- being read.  Upstream refuses a relative @NIX_STATE_DIR@ as not an
-- absolute path when it starts, and so does this reading.
module Nix.StateDir
  ( readSystemStateDirectory,
    readSystemStateDirectoryBytes,
    absoluteStateDirectory,
    posixStateDirectory,
  )
where

import Control.Monad (mfilter)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.Config (collapsedAbsolutePath)
import Nix.HostPath (asciiPath, hostPathBytes, hostPathText)
import Nix.Profile.Generation (variablePath)
import System.OsPath (OsPath)
import qualified System.OsPath as OP
#if defined(mingw32_HOST_OS)
import Data.Text (pack)
import Foreign.Ptr (nullPtr)
import System.IO.Error (tryIOError)
import System.OsPath ((</>))
import System.Win32.Shell (CSIDL, sHGFP_TYPE_CURRENT, sHGetFolderPath)
#endif

-- | The system state directory.  A @NIX_STATE_DIR@ that is set and not
-- empty names it, and a relative one is refused; any other leaves the
-- host's own directory, which a failure to find the Windows folder can
-- make an error.
readSystemStateDirectory :: IO (Either Text OsPath)
readSystemStateDirectory = runExceptT $ do
  given <- ExceptT (variablePath stateDirVariable)
  case mfilter (not . null . OP.unpack) given of
    Just dir -> liftEither (absoluteStateDirectory dir)
    Nothing -> ExceptT hostStateDirectory

-- | The system state directory as the bytes of its name, which is how a
-- socket's path and a build user's pool name it.
readSystemStateDirectoryBytes :: IO (Either Text ByteString)
readSystemStateDirectoryBytes = (>>= maybe (Left unspellable) Right . hostPathBytes) <$> readSystemStateDirectory
  where
    unspellable = "the system state directory has no UTF-8 form"

-- | What @NIX_STATE_DIR@ names, collapsed lexically (@.@ and @..@ folded
-- away, as upstream's path canonicalisation folds them), or the refusal of
-- a relative one.
absoluteStateDirectory :: OsPath -> Either Text OsPath
absoluteStateDirectory dir =
  maybe (Left (stateDirVariableName <> " is not an absolute path: '" <> hostPathText dir <> "'")) Right (collapsedAbsolutePath dir)

-- | The variable that names the system state directory.
stateDirVariableName :: Text
stateDirVariableName = "NIX_STATE_DIR"

-- | The variable's name as the bytes the environment is asked for.
stateDirVariable :: ByteString
stateDirVariable = TE.encodeUtf8 stateDirVariableName

-- | The system state directory of a Posix host when @NIX_STATE_DIR@
-- names none.
posixStateDirectory :: FilePath
posixStateDirectory = "/nix/var/nix"

-- | The host's own system state directory.
hostStateDirectory :: IO (Either Text OsPath)
#if defined(mingw32_HOST_OS)
hostStateDirectory = do
  -- The all-users application data folder is asked of the shell, as the
  -- user's Local AppData one is ("Nix.Profile.Generation"); the
  -- environment's @ProgramData@ is not read.
  found <- tryIOError (sHGetFolderPath nullPtr commonAppDataFolder nullPtr sHGFP_TYPE_CURRENT)
  case found of
    Left failure -> pure (Left ("failed to get known folder path: " <> pack (show failure)))
    Right dir -> Right . (</> windowsStateBelowAppData) <$> OP.encodeFS dir

-- | The shell's identifier of the all-users application data folder,
-- @CSIDL_COMMON_APPDATA@, which the Win32 package does not name.
commonAppDataFolder :: CSIDL
commonAppDataFolder = 0x23

-- | The state directory beneath that folder.
windowsStateBelowAppData :: OsPath
windowsStateBelowAppData = asciiPath "nix" </> asciiPath "state"
#else
hostStateDirectory = pure (Right (asciiPath posixStateDirectory))
#endif
