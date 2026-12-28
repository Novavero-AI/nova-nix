{-# LANGUAGE CPP #-}

-- | The directory a session keeps its downloads in ("Nix.Fetch.Cache"):
-- the directory upstream Nix keeps its caches in.  It is
-- @$NIX_CACHE_HOME@, else @$XDG_CACHE_HOME\/nix@, else @~\/.cache\/nix@,
-- and on Windows, where the XDG variable is not read, @NIX_CACHE_HOME@
-- else @\<Local AppData\>\\nix\\cache@.  The home is found as the state
-- directory's is ("Nix.Profile.Generation"), and only when no variable
-- names the directory, so a warning finding it is given only then.
--
-- The location and its spellings are pure ('cacheDirectory'); the IO
-- reads the environment and the host.
module Nix.Fetch.CacheHome
  ( CacheHome (..),
    cacheDirectory,
    readCacheHome,
    lazyDownloadCache,
    fetchCacheDirectory,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Text (Text)
import Data.Word (Word32)
import Nix.Environment (readOnce)
import Nix.Fetch.Cache (DownloadCache (..))
import Nix.HostPath (asciiPath)
import Nix.Logger (Logger, logWarning)
import qualified System.Directory as Dir
import System.OsPath (OsPath, (</>))
import qualified System.OsPath as OP
#if defined(mingw32_HOST_OS)
import Nix.Profile.Generation (localAppDataFolder, variablePath)
#else
import Nix.Profile.Generation (variablePath)
#endif

-- | What names the cache directory.
data CacheHome
  = -- | @NIX_CACHE_HOME@, which names it.
    NixCacheHome !OsPath
  | -- | On Unix, when @NIX_CACHE_HOME@ is unset: @XDG_CACHE_HOME@, under
    -- which it is @nix@.
    XdgCacheHome !OsPath
  | -- | On Unix, when neither variable is set: the user's home, under
    -- which it is @.cache\/nix@.
    HomeCacheHome !OsPath
  | -- | On Windows, when @NIX_CACHE_HOME@ is unset: the Local AppData
    -- folder, under which it is @nix\\cache@.
    LocalAppDataCacheHome !OsPath
  deriving (Eq, Show)

-- | The cache directory a t'CacheHome' names.
cacheDirectory :: CacheHome -> OsPath
cacheDirectory home = case home of
  NixCacheHome dir -> dir
  XdgCacheHome dir -> dir </> asciiPath "nix"
  HomeCacheHome user -> user </> asciiPath ".cache" </> asciiPath "nix"
  LocalAppDataCacheHome dir -> dir </> asciiPath "nix" </> asciiPath "cache"

-- | Read what names the cache directory from the environment and the
-- host.  The user's home is the action that finds it, asked for only when
-- no variable names the directory.
readCacheHome :: IO (Either Text OsPath) -> IO (Either Text CacheHome)
readCacheHome home = runExceptT $ do
  named <- ExceptT (variablePath "NIX_CACHE_HOME")
  case named of
    Just dir -> pure (NixCacheHome dir)
    Nothing -> ExceptT (hostCacheHome home)

-- | What names the cache directory on this host when @NIX_CACHE_HOME@
-- does not.
hostCacheHome :: IO (Either Text OsPath) -> IO (Either Text CacheHome)
#if defined(mingw32_HOST_OS)
hostCacheHome _ = fmap LocalAppDataCacheHome <$> localAppDataFolder
#else
hostCacheHome home = runExceptT $ do
  xdg <- ExceptT (variablePath "XDG_CACHE_HOME")
  case xdg of
    Just dir -> pure (XdgCacheHome dir)
    Nothing -> HomeCacheHome <$> ExceptT home
#endif

-- | The cache a session keeps its downloads in, for the @tarball-ttl@
-- given, found the first time it is asked for and the answer kept
-- ('readOnce'), so that a command that downloads nothing reads no
-- environment and tells of no home it cannot find, and one that downloads
-- often finds it once.  The user's home is the action that finds it.  A
-- cache directory that cannot be found is told to the logger, once, and
-- leaves the session with none: a download is then made each time, as when
-- nothing is kept.
lazyDownloadCache :: Logger -> Word32 -> IO (Either Text OsPath) -> IO (IO (Maybe DownloadCache))
lazyDownloadCache logger ttl home = readOnce open
  where
    open = do
      found <- readCacheHome home
      case found of
        Left failure -> Nothing <$ logWarning logger ("downloads are not kept, since the cache directory is not known: " <> failure)
        Right named -> do
          directory <- OP.decodeFS (cacheDirectory named)
          pure (Just (DownloadCache directory ttl))

-- | The folder of what fetches record, @nova-nix\/fetch@ in the user cache
-- folder: @XDG_CACHE_HOME@ where that is absolute, and otherwise
-- @~\/.cache@, or the Local AppData folder on Windows.
fetchCacheDirectory :: IO FilePath
fetchCacheDirectory = Dir.getXdgDirectory Dir.XdgCache "nova-nix/fetch"
