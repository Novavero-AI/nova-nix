{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | How a @nova-nix self@ command gets the administrator rights of Windows
-- for an install for every user, in the window it was started in: the rights
-- the process has, the command line of the run with rights, the prompt and
-- the relay that brings that run to the window (@cbits/nn_elevate.c@).  On
-- any other system no such rights are asked for.
module Nix.Cli.Self.Elevate
  ( rightsFor,
    Again (..),
    againArguments,

    -- * The command line of the process that is started with rights
    relayLine,
    readRelay,
    RelayRefusal (..),
    relayRefusal,

    -- * The calls to Windows
    askForRights,
    relayWithRights,
    consoleNow,
  )
where

import Data.Version (Version, showVersion)
import Nix.Cli.Self.Plan (Console (..))
import Nix.Cli.Self.Run (Prompted (..), Rights (..))
import Nix.Cli.Self.Windows.Plan (Audience (..), StoreFate (..))
import System.Exit (ExitCode (..))
#if defined(mingw32_HOST_OS)
import Control.Exception (IOException, displayException, try)
import Data.Bits ((.&.), (.|.))
import qualified Data.Text as T
import Foreign.C.String (CString, CWString, peekCString, withCWString)
import Foreign.C.Types (CULong (..))
import Foreign.Marshal.Array (allocaArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Nix.Daemon.ServiceInstall (actAsAdministrators, quoteArgument)
import Nix.Pc.Win32 (isLimitedHalf)
import Nix.Store.Access (sidText, tokenUserSid)
import qualified System.Directory as Dir
import System.Environment (getExecutablePath)
import System.IO (hFlush, stderr, stdout)
import System.Win32.Info (getSystemDirectory)
import System.Win32.Types (DWORD, failWith)
#endif

-- | The command that is run again with rights.
data Again
  = InstallEveryUser
  | UninstallEveryUser !StoreFate
  | -- | To this release, which the run without rights found.
    UpgradeEveryUser !Version
  deriving (Eq, Show)

-- | The arguments of the run with rights, which asks no question.
againArguments :: Again -> [String]
againArguments = \case
  InstallEveryUser -> ["self", "install", "--daemon", "--yes"]
  UninstallEveryUser fate -> ["self", "uninstall", "--daemon"] <> ["--remove-store" | fate == RemoveStore] <> ["--yes"]
  UpgradeEveryUser release -> ["self", "upgrade", showVersion release]

-- | The command line, after the program, of the process that asks Windows to
-- start: the verb that makes it a relay, for an uninstall the SID of the
-- account that asks, and the command.  The store goes to the account that
-- removes an install, so the run with rights has to be that account's.
relayLine :: String -> Again -> [String]
relayLine account again = relayVerb : [account | UninstallEveryUser _ <- [again]] <> againArguments again

-- | A command line that asks for a relay: the SID of the account the run has
-- to be of, where it has to be one, and the command.
readRelay :: [String] -> Maybe (Maybe String, [String])
readRelay = \case
  verb : rest | verb == relayVerb -> Just $ case rest of
    command@("self" : _) -> (Nothing, command)
    account : command -> (Just account, command)
    [] -> (Nothing, [])
  _ -> Nothing

-- | The first argument of the command line of a relay.
relayVerb :: String
relayVerb = "self-elevated"

-- | Why a relay runs nothing.
data RelayRefusal
  = -- | It has no administrator rights: with User Account Control off,
    -- Windows starts it with none for a user who is no administrator, and the
    -- program would start itself for ever.
    WithoutRights
  | -- | Its account is not the one that asked, where it has to be, as when
    -- another administrator's password is typed into Windows' prompt.
    AsAnotherAccount
  deriving (Eq, Show)

-- | Whether a relay is to run nothing, given its rights, the SID of the
-- account the run has to be of and its own.  A SID on a command line is only
-- ever a reason to refuse.
relayRefusal :: Rights -> Maybe String -> String -> Maybe RelayRefusal
relayRefusal rights asked own
  | rights /= RightsHeld = Just WithoutRights
  | any (/= own) asked = Just AsAnotherAccount
  | otherwise = Nothing

-- | The rights this process has to act on the install for an audience.  A
-- process that has those for every user acts for the machine's administrators
-- from then on ('actAsAdministrators').
rightsFor :: Audience -> IO Rights

-- | Have Windows ask for rights and run the command again with them, and wait
-- for it.  The working directory is left, so that it holds no folder that the
-- run is to remove.
askForRights :: Again -> IO Prompted

-- | The work of the process that Windows started with rights, for a command
-- line that asks for it ('readRelay'), and 'Nothing' for any other.  The
-- command line is this program's own to write.
relayWithRights :: [String] -> Maybe (IO ExitCode)

-- | Whether this process is alone in its console.
consoleNow :: IO Console

#if defined(mingw32_HOST_OS)

rightsFor = \case
  OneUser -> pure RightsHeld
  EveryUser -> actAsAdministrators >>= either (const (ofAccount <$> isLimitedHalf)) (const (pure RightsHeld))
  where
    ofAccount limited = if limited then RightsOfOwnAccount else RightsOfOtherAccount

askForRights again = do
  program <- getExecutablePath
  account <- ownAccount
  getSystemDirectory >>= Dir.setCurrentDirectory
  hFlush stdout
  hFlush stderr
  withCWString program $ \cProgram ->
    withCWString (unwords (map quoteArgument (relayLine account again))) $ \cArguments ->
      with 0 $ \statusOut -> do
        (code, call) <- calling (c_nn_elevate_ask cProgram cArguments statusOut)
        if code == 0
          then peek statusOut >>= ran
          else
            if code == errorCancelled
              then pure PromptDeclined
              else PromptFailed <$> errorText call code
  where
    ran status
      | status == refusedStatus AsAnotherAccount = pure PromptOtherAccount
      | status .&. relayMark /= 0 = PromptFailed <$> errorText "the program it started" (status - relayMark)
      | status == 0 = pure (PromptRan ExitSuccess)
      | otherwise = pure (PromptRan (ExitFailure (fromIntegral status)))
    errorText call code =
      either (\(failure :: IOException) -> T.pack (displayException failure)) id <$> try (failWith call (fromIntegral code))

relayWithRights arguments = relayed <$> readRelay arguments
  where
    relayed (asked, command) = do
      rights <- rightsFor EveryUser
      own <- ownAccount
      case relayRefusal rights asked own of
        Just refusal -> pure (exit (refusedStatus refusal))
        Nothing -> do
          program <- getExecutablePath
          withCWString program $ \cProgram ->
            withCWString (unwords (('"' : program <> "\"") : map quoteArgument command)) $ \cLine ->
              -- It returns on failure alone.
              exit . (relayMark .|.) . fst <$> calling (c_nn_elevate_relay cProgram cLine)
    exit = ExitFailure . fromIntegral

-- | The SID of this process's account, as text.
ownAccount :: IO String
ownAccount = T.unpack . sidText <$> tokenUserSid

-- | The exit status of a relay that refused.
refusedStatus :: RelayRefusal -> CULong
refusedStatus refusal =
  relayMark .|. case refusal of
    WithoutRights -> errorElevationRequired
    AsAnotherAccount -> errorNotSameObject

consoleNow = allocaArray room $ \processes -> do
  count <- c_GetConsoleProcessList processes (fromIntegral room)
  pure (if count == 1 then OwnConsole else SharedConsole)
  where
    -- Two tell one process from more.
    room = 2

-- | Make a call of the C that answers an error code and names the call that
-- failed.
calling :: (Ptr CString -> IO CULong) -> IO (CULong, String)
calling call =
  with nullPtr $ \named -> do
    code <- call named
    name <- peek named
    (,) code <$> if name == nullPtr then pure "nn_elevate" else peekCString name

-- | The bit that marks the exit status of a relay that did not run the
-- program, the rest being a Win32 error code.  Windows keeps the bit for
-- codes of programs' own, and no command of nova-nix exits with such a status.
relayMark :: CULong
relayMark = 0x20000000

errorCancelled, errorElevationRequired, errorNotSameObject :: CULong
errorCancelled = 1223
errorElevationRequired = 740
-- A code that no call of the relay answers.
errorNotSameObject = 1656

-- It waits for the user and for another process.
foreign import ccall safe "nn_elevate_ask"
  c_nn_elevate_ask :: CWString -> CWString -> Ptr CULong -> Ptr CString -> IO CULong

-- It waits for another process.
foreign import ccall safe "nn_elevate_relay"
  c_nn_elevate_relay :: CWString -> CWString -> Ptr CString -> IO CULong

foreign import ccall unsafe "windows.h GetConsoleProcessList"
  c_GetConsoleProcessList :: Ptr DWORD -> DWORD -> IO DWORD

#else

rightsFor _ = pure RightsHeld

askForRights _ = pure (PromptFailed "this system has no prompt for them")

relayWithRights _ = Nothing

consoleNow = pure SharedConsole

#endif
