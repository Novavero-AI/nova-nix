{-# LANGUAGE CPP #-}

-- | A test's connection to a daemon the suite runs, over the daemon's
-- Unix socket, or on Windows its named pipe ("Nix.Daemon.Pipe"); where
-- such a daemon listens; whom its socket or pipe is open to; and the
-- environment a command the suite runs starts from, which names no daemon
-- of the machine's.
module DaemonLink
  ( DaemonLink (..),
    daemonAddress,
    isolatedStoreEnvironment,
    withEmptyHome,
    builtExecutable,
    noCachesConfig,
    connectDaemon,
    listenerOpenToUsers,
  )
where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import qualified System.Process as Proc
import Test.Harness (TestResult, assertEqual)

#if defined(mingw32_HOST_OS)
import qualified Data.ByteString.Builder as BB
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Data.Text as T
import DirDacl (Dacl (..), DaclEntry (..), entryDacl)
import GHC.Clock (getMonotonicTimeNSec)
import Nix.Daemon.Connection (Transport (..))
import qualified Nix.Daemon.Pipe as Pipe
import Nix.Store.Access (sidText)
#else
import Control.Exception (onException)
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), SocketType (Stream), close, connect, defaultProtocol, socket)
import Network.Socket.ByteString (recv, sendAll)
import NodeStatus (NodeStatus (..), nodeStatus)
import Nix.Environment (argumentBytes)
#endif

-- | A connection to a daemon, as a test drives it byte by byte.
data DaemonLink = DaemonLink
  { -- | Send bytes, all of them.
    linkSend :: BS.ByteString -> IO (),
    -- | Up to as many bytes as asked, once some have arrived, or none once
    -- the daemon has closed the connection.
    linkReceive :: Int -> IO BS.ByteString,
    -- | Close the connection.
    linkClose :: IO ()
  }

-- | Where a test's daemon listens, given the directory it keeps its
-- store in, or 'Nothing' where that has no spelling as bytes: a socket in
-- the directory, or on Windows a pipe no other daemon of any run has.
daemonAddress :: FilePath -> IO (Maybe BS.ByteString)

-- | Connect to the daemon listening at an address.  A failure throws.
connectDaemon :: BS.ByteString -> IO DaemonLink

-- | Whether the daemon's socket is open to every user, as upstream's is,
-- or on Windows its pipe has the DACL "Nix.Daemon.Pipe" gives it: full
-- control to SYSTEM and Administrators, the daemon's own account the
-- access to create an instance only where it does not own the pipe as
-- Administrators, and Users the right to read and write but not to create
-- an instance.
listenerOpenToUsers :: BS.ByteString -> IO TestResult

#if defined(mingw32_HOST_OS)

daemonAddress _ = do
  pid <- Proc.getCurrentPid
  now <- getMonotonicTimeNSec
  pure (Just (BS8.pack ("\\\\.\\pipe\\nova-nix-test-" <> show pid <> "-" <> show now)))

connectDaemon address = case Pipe.pipePath address of
  Left reason -> ioError (userError (T.unpack reason))
  Right path ->
    Pipe.connectPipe path >>= \connected -> case connected of
      Left (Pipe.ConnectFailure _ reason) -> ioError (userError (T.unpack reason))
      Right conn -> do
        let transport = Pipe.connectionTransport conn
        held <- newIORef BS.empty
        let receive count =
              atomicModifyIORef' held (\kept -> (BS.empty, kept)) >>= \kept ->
                if BS.null kept
                  then maybe (pure BS.empty) (keep count) =<< transportReceive transport
                  else keep count kept
            keep count bytes = do
              let (now, later) = BS.splitAt count bytes
              atomicModifyIORef' held (\kept -> (later <> kept, ()))
              pure now
        pure
          DaemonLink
            { linkSend = transportSend transport . BB.byteString,
              linkReceive = receive,
              linkClose = Pipe.closeConnection conn
            }

-- Reading a pipe's DACL opens it, as a client does.
listenerOpenToUsers address = do
  dacl <- entryDacl (BS8.unpack address)
  owner <- Pipe.processPipeOwner
  let allowed mask sid = DaclEntry 0 0 mask (Just sid)
      fullControl = 0x1F01FF
      accountEntries = case owner of
        Pipe.OwnedByAdministrators -> []
        Pipe.OwnedByAccount account -> [allowed Pipe.daemonPipeAccess (sidText account)]
  pure $
    assertEqual
      "DACL"
      ( Just
          ( Dacl
              True
              ( [allowed fullControl "S-1-5-18", allowed fullControl "S-1-5-32-544"]
                  <> accountEntries
                  <> [allowed Pipe.clientPipeAccess "S-1-5-32-545"]
              )
          )
      )
      dacl

#else

daemonAddress root = argumentBytes (root </> "socket")

connectDaemon address = do
  sock <- socket AF_UNIX Stream defaultProtocol
  connect sock (SockAddrUnix (BS8.unpack address)) `onException` close sock
  pure DaemonLink {linkSend = sendAll sock, linkReceive = recv sock, linkClose = close sock}

listenerOpenToUsers address = assertEqual "mode" (Just 0o666) . fmap nsPermissions <$> nodeStatus (BS8.unpack address)

#endif

-- | The process's environment for a command a test runs, in which nothing
-- on the machine that runs the suite decides which store the command
-- uses: there is no @NIX_REMOTE@; the system configuration directory
-- (@NIX_CONF_DIR@) is one of the test's own, under its root, which holds
-- nothing, so the machine's nix.conf and the @store@ setting it may hold
-- are not read; the system state directory (@NIX_STATE_DIR@), whose root
-- channels directory would be a default search path entry, is one under
-- that root as well, so the machine's root channels are not found; the
-- download cache (@NIX_CACHE_HOME@) is one under that root too, so a fetch
-- neither reads the machine's nor leaves entries in it; the user's
-- configuration files (@NIX_USER_CONF_FILES@) are one file under that root,
-- so the nix.conf of whoever runs the suite, in the XDG config home or
-- @NIX_CONFIG_HOME@, is not read; there is no @NIX_PATH@, so the runner's
-- search path adds no entries; and the daemon's address
-- (@NIX_DAEMON_SOCKET_PATH@) is one under that root, or on Windows a pipe
-- name of the run's own, at which nothing listens, so a store command given
-- no @--store@ never reaches a daemon of the machine's.  The directories,
-- the file and the socket are named and not made.  @NIX_CONFIG@ names no
-- substituter and no trusted key, which nova-nix's defaults would
-- otherwise name, so no command reaches a cache.  A test that sets any of
-- these itself filters it out of what this returns.
isolatedStoreEnvironment :: FilePath -> IO [(String, String)]
isolatedStoreEnvironment root = do
  ambient <- getEnvironment
  address <- daemonAddress root
  pure
    ( [("NIX_DAEMON_SOCKET_PATH", BS8.unpack bytes) | Just bytes <- [address]]
        ++ [("NIX_CONF_DIR", root </> "empty-system-config")]
        ++ [("NIX_STATE_DIR", root </> "empty-system-state")]
        ++ [("NIX_CACHE_HOME", root </> "empty-download-cache")]
        ++ [("NIX_USER_CONF_FILES", root </> "empty-user-config" </> "nix.conf")]
        ++ [("NIX_CONFIG", noCachesConfig)]
        ++ filter ((`notElem` ["NIX_REMOTE", "NIX_DAEMON_SOCKET_PATH", "NIX_CONF_DIR", "NIX_STATE_DIR", "NIX_CACHE_HOME", "NIX_USER_CONF_FILES", "NIX_PATH", "NIX_CONFIG"]) . fst) ambient
    )

-- | An environment whose home is a directory under the root that holds
-- nothing, so no run finds the user's channels, state or shell
-- configuration of the machine's: @HOME@ and @USERPROFILE@ name it,
-- @ZDOTDIR@ too, and @XDG_STATE_HOME@ and @NIX_STATE_HOME@ name places in
-- it.  The directories are named and not made.  A test that prints the
-- lookup path or relies on a name being absent from it takes its
-- environment through this, and runs the binary by its path
-- ('builtExecutable'), since @cabal run@ needs the machine's own home.
withEmptyHome :: FilePath -> [(String, String)] -> [(String, String)]
withEmptyHome root environment = emptied ++ filter ((`notElem` map fst emptied) . fst) environment
  where
    home = root </> "empty-home"
    emptied =
      [ ("HOME", home),
        ("USERPROFILE", home),
        ("ZDOTDIR", home),
        ("XDG_STATE_HOME", home </> "state"),
        ("NIX_STATE_HOME", home </> "nix-state")
      ]

-- | The path of the built executable, built first if it is not.  Cabal
-- runs in the suite's own environment, which it needs, and a command run
-- by this path takes whatever environment a test gives it.  A cabal that
-- fails, building the executable or naming it, throws with what it wrote
-- to stderr; one that succeeds but names no path throws saying so.  No
-- @nova-nix@ on @PATH@ stands in for the one under test.  A group asks for the path in its
-- setup, outside any test's runner, so the exception stops the suite at
-- that group.
builtExecutable :: IO FilePath
builtExecutable = do
  _ <- cabal ["build", "-v0", "exe:nova-nix"]
  listed <- cabal ["list-bin", "-v0", "exe:nova-nix"]
  case reverse (filter (not . null) (lines (filter (/= '\r') listed))) of
    path : _ -> pure path
    [] -> ioError (userError "cabal list-bin -v0 exe:nova-nix printed no path")
  where
    cabal args = do
      (code, out, err) <- Proc.readCreateProcessWithExitCode (Proc.proc "cabal" args) ""
      case code of
        ExitSuccess -> pure out
        ExitFailure status -> ioError (userError ("cabal " <> unwords args <> " exited " <> show status <> ": " <> err))

-- | A nix.conf that replaces the default substituters and trusted keys
-- with none.
noCachesConfig :: String
noCachesConfig = "substituters =\ntrusted-public-keys =\n"
