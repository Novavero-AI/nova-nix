{-# LANGUAGE CPP #-}

-- | Installing and removing the daemon's Windows service: what
-- @nova-nix daemon install@ and @nova-nix daemon uninstall@ do.  The
-- service runs the daemon ("Nix.Daemon.Service") over one store, as the
-- virtual account @NT SERVICE\\nova-nix@, and the commands change the
-- machine, so they run elevated and on Windows alone.
--
-- == Install
--
-- Everything that can refuse is checked before anything changes: the
-- account that runs the install, the executable and the directories on
-- the way to it (@checkServiceBinary@ of "Nix.Store.Access", which gives
-- the path it checked, and that is the path registered), a service
-- installed for another store, and every node of the store
-- (@checkHandover@).  A store that does not exist is refused, since
-- install makes none.  Then a service already there is stopped and the
-- store is handed to the service (@handStore@): in the store's root and
-- every node in it, the user who runs the install is replaced by the
-- service in the access list, and in the owner too where the user owns the
-- node, which then goes to Administrators; a node another account owns
-- keeps its owner.  The service is then the one account that writes the
-- store, and a user who cannot write it reads it and has paths added to it
-- through the daemon.  Last, the service is registered under
-- 'serviceName': a service with a process of its own that starts at boot,
-- runs @nova-nix daemon --store DIR@ as the virtual account, has its SID
-- in its token, and is started again when it fails.  Its token keeps
-- SeChangeNotifyPrivilege and no other privilege.  Registering last
-- means a failure before it leaves no service, and a run again carries on
-- from the nodes already handed over.  An install over a service already
-- there updates it, so that moving or upgrading nova-nix is one install
-- and not an uninstall first, which would hand the whole store back and
-- forth; it refuses a service installed for another store, which an
-- uninstall hands back.  The Event Log source the service writes under is
-- registered with a message file that gives each message as it is
-- written, so that the event viewer shows it with no note that the source
-- has no description.  The service is not started.
--
-- == Uninstall
--
-- The store the service was installed for, read from its command line, or
-- the one named where the service is gone, is checked first: a store that
-- cannot be handed back is refused before anything changes, and one that
-- does not exist has nothing to hand back.  Then the service is stopped,
-- waiting a bounded time for it to stop, and the store is handed back: in
-- the store's root and every node in it, the service is replaced by the
-- user who runs the uninstall in the access list, and in the owner too
-- where the service owns the node; a node another account owns keeps its
-- owner.  The store goes to the user who runs it, and not to whoever
-- installed the service, because nothing records who that was.  Last, the
-- service is deleted and the Event Log source is removed.  A run of
-- either command after one that stopped carries on from where it stopped:
-- a service already gone, a store already handed back and a source already
-- removed are not failures.
module Nix.Daemon.ServiceInstall
  ( -- * The service's registration
    serviceAccount,
    serviceDisplayName,
    serviceDescription,
    serviceCommandLine,
    commandLineRefusal,
    installedStore,
    sameDirectory,

    -- * Command lines
    quoteArgument,
    splitCommandLine,

    -- * Installing
    Registration (..),
    Installation (..),
    installService,

    -- * Uninstalling
    Removal (..),
    uninstallService,
  )
where

import Data.Text (Text)
import Nix.Daemon.Service (serviceName)
import Nix.Store.Access (sameDirectory)
#if defined(mingw32_HOST_OS)
import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T
import Foreign.C.String (CString, CWString, peekCString, peekCWString, withCWString)
import Foreign.C.Types (CInt, CULong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (maybePeek)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import Nix.Store.Access (HandoverDirection (..), HandoverPlan, checkHandover, checkServiceBinary, handStore)
import Nix.Store.DB (metaDirName)
import System.FilePath ((</>))
import System.Win32.Types (ErrCode, failWith, localFree)
#endif

-- ---------------------------------------------------------------------------
-- The service's registration
-- ---------------------------------------------------------------------------

-- | The account the service runs as: the virtual account Windows makes for
-- a service of its name, which needs no password and which no one can log
-- on as.
serviceAccount :: Text
serviceAccount = "NT SERVICE\\" <> serviceName

-- | The name the service is listed under.
serviceDisplayName :: Text
serviceDisplayName = "nova-nix daemon"

-- | What the service says it is.
serviceDescription :: Text
serviceDescription = "Keeps the nova-nix store and serves it to the users who cannot write it, over the named pipe nova-nix-daemon."

-- | The command line the service is registered with, given the path of
-- the nova-nix executable and of the store's directory: the executable,
-- always quoted, so that a path with a space in it is one and the
-- service's start is not the program a path's first word names, and the
-- daemon with the store named.  They are text in the form Windows takes a
-- path in, which a command line holds, so they are not decoded.
serviceCommandLine :: FilePath -> FilePath -> String
serviceCommandLine executable store =
  unwords (('"' : executable <> "\"") : map quoteArgument daemonArguments)
  where
    daemonArguments = ["daemon", "--store", store]

-- | Why a service cannot be registered for the executable and the store
-- given, or 'Nothing' where it can.  The Service Control Manager replaces
-- each @%NAME%@ in a service's command line with the value of that
-- environment variable, so a path with a percent sign in it could run
-- another program or serve another store.
commandLineRefusal :: FilePath -> FilePath -> Maybe Text
commandLineRefusal executable store
  | any ('%' `elem`) [executable, store] = Just "the service's command line is one Windows expands environment variable references in, and a path with a percent sign in it would be expanded; install nova-nix and the store where no path holds one"
  | otherwise = Nothing

-- | The store a command line, as 'serviceCommandLine' writes it, serves:
-- the argument after @--store@ of a command line that runs the daemon.
-- 'Nothing' for any other command line.
installedStore :: String -> Maybe FilePath
installedStore command = case splitCommandLine command of
  _ : "daemon" : arguments -> storeOf arguments
  _ -> Nothing
  where
    storeOf arguments = case dropWhile (/= "--store") arguments of
      _ : store : _ -> Just store
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- Command lines
-- ---------------------------------------------------------------------------

-- | An argument as the C runtime's reading of a command line gives it
-- back: as it is where it holds no space, tab, line feed, vertical tab or
-- quote and is not empty, and otherwise in quotes, in which a quote is
-- written @\\"@, and the backslashes before it, or before the closing
-- quote, are doubled.
quoteArgument :: String -> String
quoteArgument argument
  | not (null argument) && not (any (`elem` needsQuotes) argument) = argument
  | otherwise = '"' : quoted argument
  where
    needsQuotes = " \t\n\v\"" :: String
    quoted rest = case span (== '\\') rest of
      (slashes, []) -> slashes <> slashes <> "\""
      (slashes, '"' : more) -> slashes <> slashes <> "\\\"" <> quoted more
      (slashes, char : more) -> slashes <> [char] <> quoted more

-- | Whether the characters read so far of an argument are in quotes.
data Quoting = Unquoted | Quoted
  deriving (Eq)

-- | The words of a command line as the C runtime reads them: the program's
-- name first, which is the text to the next quote where it starts with
-- one, with no escapes, and otherwise to the next blank, then each
-- argument, separated by blanks outside quotes.  In an argument a quote
-- starts or ends quotes, unless backslashes lead it: each pair of
-- backslashes before one is one backslash, and an odd one out makes the
-- quote a character of the argument.  Backslashes before anything else are
-- themselves, and a quote in quotes that another follows is one character
-- of the argument, as the C runtime reads it.
splitCommandLine :: String -> [String]
splitCommandLine line = case dropWhile isBlank line of
  [] -> []
  '"' : rest ->
    let (program, after) = break (== '"') rest
     in program : splitArguments (drop 1 after)
  rest ->
    let (program, after) = break isBlank rest
     in program : splitArguments after

-- | The arguments of the part of a command line after the program's name.
splitArguments :: String -> [String]
splitArguments line = case dropWhile isBlank line of
  [] -> []
  rest ->
    let (argument, after) = readArgument Unquoted rest
     in argument : splitArguments after

-- | The characters of the argument a command line starts with, in or out
-- of quotes as the first argument says, and what follows it.
readArgument :: Quoting -> String -> (String, String)
readArgument quoting input = case input of
  [] -> ([], [])
  char : rest
    | quoting == Unquoted && isBlank char -> ([], input)
    | char == '\\' ->
        let (slashes, after) = span (== '\\') input
            halved = replicate (length slashes `div` 2) '\\'
         in case after of
              '"' : more
                | even (length slashes) -> prepend halved (readArgument (toggled quoting) more)
                | otherwise -> prepend (halved <> "\"") (readArgument quoting more)
              _ -> prepend slashes (readArgument quoting after)
    | char == '"' -> case rest of
        '"' : more | quoting == Quoted -> prepend "\"" (readArgument quoting more)
        _ -> readArgument (toggled quoting) rest
    | otherwise -> prepend [char] (readArgument quoting rest)
  where
    prepend front (argument, after) = (front <> argument, after)
    toggled Unquoted = Quoted
    toggled Quoted = Unquoted

-- | A space or a tab, which separate the words of a command line.
isBlank :: Char -> Bool
isBlank char = char == ' ' || char == '\t'

-- ---------------------------------------------------------------------------
-- Installing
-- ---------------------------------------------------------------------------

-- | What an install did to the service.
data Registration
  = -- | It made the service.
    Registered
  | -- | It found the service and changed it to what an install registers.
    Updated
  deriving (Eq, Show)

-- | What an install did.
data Installation = Installation
  { -- | What it did to the service.
    insRegistration :: !Registration,
    -- | How many nodes of the store it handed to the service: none for a
    -- store the service already keeps.
    insNodes :: !Int
  }
  deriving (Eq, Show)

-- | Install the service, given the path of the nova-nix executable it runs
-- and the directory of the store it serves (the module header says what
-- that does), or why it was refused: a system with no Windows services, a
-- process that is not elevated, an account the install is not made for,
-- an executable where an account other than administrators could change
-- it, a service installed for another store, or a store that does not
-- exist or cannot be handed to the service.  A failure of a call to Windows is thrown as the
-- error it is.
installService :: FilePath -> FilePath -> IO (Either Text Installation)

-- | What an uninstall did.
data Removal
  = -- | There was no service.  It handed back this many nodes of the store
    -- it was given, none where it was given none.
    NotInstalled !Int
  | -- | It deleted the service, after handing back this many nodes of the
    -- store it served: none for one already handed back, or one the
    -- service's command line does not name.
    Removed !Int
  deriving (Eq, Show)

-- | Remove the service (the module header says what that does), handing
-- back the store given, or where none is the one the service is installed
-- for, or say why it did not: a system with no Windows services, a
-- process that is not elevated, an account the removal is not made for, a
-- store other than the one the service is installed for, a service that
-- did not stop in time, or a store that cannot be handed back.  A failure
-- of a call to Windows is thrown as the error it is.
uninstallService :: Maybe FilePath -> IO (Either Text Removal)

#if defined(mingw32_HOST_OS)

installService executable store = runExceptT $ do
  requireElevated
  verdict <- liftIO (checkServiceBinary executable)
  path <- either (throwError . T.pack) pure verdict
  forM_ (commandLineRefusal path store) throwError
  existing <- liftIO installedCommand
  forM_ (existing >>= installedStore) $ \other ->
    unless (sameDirectory other store) (throwError (installedElsewhere other))
  plan <- handover (checkHandover ToService (stateDirectory store))
  when (isJust existing) (ExceptT stopService)
  nodes <- handedNodes (handStore plan ToService (stateDirectory store))
  registration <- liftIO (registerService (serviceCommandLine path store))
  liftIO addEventSource
  pure (Installation registration nodes)

uninstallService given = runExceptT $ do
  requireElevated
  existing <- liftIO installedCommand
  let registered = existing >>= installedStore
  target <- case (given, registered) of
    (Just wanted, Just other)
      | not (sameDirectory wanted other) -> throwError (uninstallElsewhere wanted other)
    (Just wanted, _) -> pure (Just wanted)
    (Nothing, _) -> pure registered
  planned <- forM target $ \store -> (,) store <$> handover (checkHandover FromService (stateDirectory store))
  when (isJust existing) (ExceptT stopService)
  nodes <- maybe (pure 0) (\(store, plan) -> handedNodes (handStore plan FromService (stateDirectory store))) planned
  when (isJust existing) (liftIO deleteService)
  liftIO removeEventSource
  pure (if isJust existing then Removed nodes else NotInstalled nodes)

-- | The state directory of the store whose directory is given, which a
-- handover names the store by.
stateDirectory :: FilePath -> FilePath
stateDirectory store = store </> metaDirName

-- | A check of a handover as a step of an install or an uninstall, its
-- refusal as the text of one.
handover :: IO (Either String HandoverPlan) -> ExceptT Text IO HandoverPlan
handover = withExceptT T.pack . ExceptT

-- | A handover that writes, as a step of an install or an uninstall, its
-- refusal as the text of one.
handedNodes :: IO (Either String Int) -> ExceptT Text IO Int
handedNodes = withExceptT T.pack . ExceptT

-- | Fail unless the process is elevated.
requireElevated :: ExceptT Text IO ()
requireElevated = do
  elevated <- liftIO isElevated
  unless elevated (throwError notElevated)

-- | Why a process that is not elevated is refused.
notElevated :: Text
notElevated = "this changes the system's services and needs an elevated session: run it from a terminal started as an administrator"

-- | Why an install is refused where the service is installed for another
-- store, given that store.
installedElsewhere :: FilePath -> Text
installedElsewhere other =
  "the service " <> serviceName <> " is installed for the store " <> T.pack other <> ", not this one; run nova-nix daemon uninstall first, which hands that store back"

-- | Why an uninstall of the store given is refused where the service is
-- installed for another, given that store.
uninstallElsewhere :: FilePath -> FilePath -> Text
uninstallElsewhere wanted other =
  "the service " <> serviceName <> " is installed for the store " <> T.pack other <> ", not " <> T.pack wanted <> "; run nova-nix daemon uninstall without --store to hand that store back"

-- ---------------------------------------------------------------------------
-- The calls to Windows
-- ---------------------------------------------------------------------------

-- | How long, in seconds, an install or an uninstall waits for the service
-- to stop.
stopTimeoutSeconds :: Int
stopTimeoutSeconds = 30

-- | Milliseconds in a second, which the wait is given in.
millisecondsPerSecond :: Int
millisecondsPerSecond = 1000

-- | The Win32 errors the calls answer that are no failure of an install
-- or an uninstall, or are one a message is made for: @ERROR_SERVICE_DOES_NOT_EXIST@
-- and @ERROR_TIMEOUT@ (winerror.h).
errorServiceDoesNotExist, errorTimeout :: ErrCode
errorServiceDoesNotExist = 1060
errorTimeout = 1460

-- | Throw the failure of a call that answered the error code, naming the
-- call it says failed.
failure :: Ptr CString -> ErrCode -> IO a
failure failedOut code = do
  call <- maybePeek peekCString =<< peek failedOut
  failWith (fromMaybe "nn_service_admin" call) code

-- | Run a call that answers an error code and names the call that failed,
-- throwing its failure.
checked :: (Ptr CString -> IO ErrCode) -> IO ()
checked call = alloca $ \failedOut -> do
  code <- call failedOut
  when (code /= 0) (failure failedOut code)

-- | Run an action given the service's name, as Windows takes one.
withServiceName :: (CWString -> IO a) -> IO a
withServiceName = withCWString (T.unpack serviceName)

-- | Whether this process is elevated.
isElevated :: IO Bool
isElevated = alloca $ \elevatedOut -> do
  checked (c_elevated elevatedOut)
  (/= 0) <$> peek elevatedOut

-- | The command line the service is registered with, or 'Nothing' where
-- there is no such service.
installedCommand :: IO (Maybe String)
installedCommand =
  withServiceName $ \name -> alloca $ \commandOut -> alloca $ \failedOut -> do
    code <- c_command name commandOut failedOut
    case code of
      0 -> Just <$> bracket (peek commandOut) (void . localFree) peekCWString
      _
        | code == errorServiceDoesNotExist -> pure Nothing
        | otherwise -> failure failedOut code

-- | Register the service for the command line, or change one registered.
registerService :: String -> IO Registration
registerService command =
  withServiceName $ \name ->
    withCWString (T.unpack serviceDisplayName) $ \display ->
      withCWString (T.unpack serviceDescription) $ \description ->
        withCWString command $ \cCommand ->
          withCWString (T.unpack serviceAccount) $ \account ->
            alloca $ \createdOut -> do
              checked (c_install name display description cCommand account createdOut)
              created <- peek createdOut
              pure (if created /= 0 then Registered else Updated)

-- | Stop the service, waiting at most 'stopTimeoutSeconds'; it is stopped
-- already, or there is none, when this answers a success.
stopService :: IO (Either Text ())
stopService =
  withServiceName $ \name -> alloca $ \failedOut -> do
    code <- c_stop name (fromIntegral (stopTimeoutSeconds * millisecondsPerSecond)) failedOut
    case code of
      0 -> pure (Right ())
      _
        | code == errorServiceDoesNotExist -> pure (Right ())
        | code == errorTimeout -> pure (Left (stoppingTimedOut stopTimeoutSeconds))
        | otherwise -> failure failedOut code

-- | Why an install or an uninstall stopped when the service did not stop
-- in time, given how many seconds it waited.
stoppingTimedOut :: Int -> Text
stoppingTimedOut seconds =
  "the service " <> serviceName <> " did not stop within " <> T.pack (show seconds) <> " seconds, and is left as it is"

-- | Delete the service, which is no failure where it is already gone.
deleteService :: IO ()
deleteService =
  withServiceName $ \name -> alloca $ \failedOut -> do
    code <- c_delete name failedOut
    unless (code == 0 || code == errorServiceDoesNotExist) (failure failedOut code)

-- | Register the Event Log source the service writes under.
addEventSource :: IO ()
addEventSource = withServiceName $ \name -> checked (c_source_add name)

-- | Remove the Event Log source.
removeEventSource :: IO ()
removeEventSource = withServiceName $ \name -> checked (c_source_remove name)

-- ---------------------------------------------------------------------------
-- Foreign calls
-- ---------------------------------------------------------------------------

-- The calls that reach the Service Control Manager or the registry are
-- safe, so they block only the thread that makes them.

foreign import ccall unsafe "nn_service_admin.h nn_service_admin_elevated"
  c_elevated :: Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_install"
  c_install :: CWString -> CWString -> CWString -> CWString -> CWString -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_command"
  c_command :: CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_stop"
  c_stop :: CWString -> CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_delete"
  c_delete :: CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_event_source_add"
  c_source_add :: CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_event_source_remove"
  c_source_remove :: CWString -> Ptr CString -> IO ErrCode

#else

installService _ _ = pure (Left notWindows)

uninstallService _ = pure (Left notWindows)

-- | Why a system with no Windows services refuses.
notWindows :: Text
notWindows = "the daemon runs as a service on Windows only"

#endif
