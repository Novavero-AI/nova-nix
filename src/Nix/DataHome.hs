{-# LANGUAGE CPP #-}

-- | The directory of what the user told nova-nix to keep, the one upstream
-- Nix keeps such files in.  It is @$NIX_DATA_HOME@, else
-- @$XDG_DATA_HOME\/nix@, else @~\/.local\/share\/nix@, and on Windows, where
-- the XDG variable is not read, @NIX_DATA_HOME@ else
-- @\<Local AppData\>\\nix\\data@.  The directory has to be absolute: a
-- variable with a relative path, an empty one among them, counts as unset,
-- and a home that is not absolute is refused.
--
-- The location and its spellings are pure ('dataDirectory'); the IO reads the
-- environment and the host.
module Nix.DataHome
  ( DataHome (..),
    dataDirectory,
    shownInDataDirectory,
    readDataHome,
  )
where

import Control.Monad (mfilter)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Nix.HostPath (asciiPath, hostPathText)
import System.OsPath (OsPath, (</>))
import qualified System.OsPath as OP
#if defined(mingw32_HOST_OS)
import Nix.Profile.Generation (localAppDataFolder, variablePath)
#else
import Nix.Profile.Generation (variablePath)
#endif

-- | What names the data directory.
data DataHome
  = -- | @NIX_DATA_HOME@, which names it.
    NixDataHome !OsPath
  | -- | On Unix, when @NIX_DATA_HOME@ is unset: @XDG_DATA_HOME@, under which
    -- it is @nix@.
    XdgDataHome !OsPath
  | -- | On Unix, when neither variable is set: the user's home, under which
    -- it is @.local\/share\/nix@.
    HomeDataHome !OsPath
  | -- | On Windows, when @NIX_DATA_HOME@ is unset: the Local AppData folder,
    -- under which it is @nix\\data@.
    LocalAppDataDataHome !OsPath
  deriving (Eq, Show)

-- | The data directory a t'DataHome' names.
dataDirectory :: DataHome -> OsPath
dataDirectory home = case home of
  NixDataHome dir -> dir
  XdgDataHome dir -> dir </> asciiPath "nix"
  HomeDataHome user -> user </> asciiPath ".local" </> asciiPath "share" </> asciiPath "nix"
  LocalAppDataDataHome dir -> dir </> asciiPath "nix" </> asciiPath "data"

-- | A file in the data directory as a message shows it: below @~@ where the
-- directory is in the user's home.
shownInDataDirectory :: DataHome -> OsPath -> Text
shownInDataDirectory home file = case home of
  HomeDataHome _ -> "~/.local/share/nix/" <> hostPathText file
  _ -> hostPathText (dataDirectory home </> file)

-- | Read what names the data directory from the environment and the host.
-- The user's home is the action that finds it, asked for only when no
-- variable names the directory.
readDataHome :: IO (Either Text OsPath) -> IO (Either Text DataHome)
readDataHome home = runExceptT $ do
  named <- ExceptT (absoluteVariable "NIX_DATA_HOME")
  case named of
    Just dir -> pure (NixDataHome dir)
    Nothing -> ExceptT (hostDataHome home)

-- | A variable's value, where it is an absolute path.
absoluteVariable :: ByteString -> IO (Either Text (Maybe OsPath))
absoluteVariable = fmap (fmap (mfilter OP.isAbsolute)) . variablePath

-- | What names the data directory on this host when @NIX_DATA_HOME@ does not.
hostDataHome :: IO (Either Text OsPath) -> IO (Either Text DataHome)
#if defined(mingw32_HOST_OS)
hostDataHome _ = fmap LocalAppDataDataHome <$> localAppDataFolder
#else
hostDataHome home = runExceptT $ do
  xdg <- ExceptT (absoluteVariable "XDG_DATA_HOME")
  case xdg of
    Just dir -> pure (XdgDataHome dir)
    Nothing -> ExceptT ((>>= ofUser) <$> home)
  where
    ofUser user
      | OP.isAbsolute user = Right (HomeDataHome user)
      | otherwise = Left ("the home directory '" <> hostPathText user <> "' is not an absolute path")
#endif
