{-# LANGUAGE CPP #-}

-- | The shell @nova-nix develop@ starts, as upstream Nix 2.35.4's
-- @CmdDevelop::run@ starts it (@src\/nix\/develop.cc@) through
-- @execProgramInStore@ (@src\/nix\/run.cc@).
--
-- What the shell runs, its arguments and the environment it starts with
-- are pure: 'shellModeFor', 'shellProgramFor', 'shellArguments' and
-- 'shellEnvironment', each refusing what upstream refuses in upstream's
-- words, and 'rcfileRemovalFor', which says who removes the rcfile.  The
-- functions that differ between hosts take the host as an argument, so that
-- both hosts' answers are computed, and tested, on any system.  The rest
-- belongs to the host, a t'DevelopHost': the temporary files upstream
-- names, the process's environment, and the shell itself.
--
-- A POSIX host replaces nova-nix with the shell, as upstream's replaces
-- @nix@, so that the shell has the terminal, its signals and its exit
-- status to itself, and the rcfile removes itself.  Windows has no exec: a
-- Windows host starts the shell as a child that shares nova-nix's console,
-- waits for it while nova-nix ignores Ctrl+C and Ctrl+Break, which the
-- shell answers as it chooses, and gives its exit status, which the caller
-- exits with after removing what the shell used.  The shell there is the
-- program the derivation's builder names, which the capture ran when it
-- built the environment, so it is a bash that runs the standard
-- environment's setup, where @bash@ on a Windows @PATH@ may be the launcher
-- of a Linux shell.
module Nix.Develop.Shell
  ( -- * What the shell runs
    shellModeFor,
    bashProgram,
    shellProgramFor,
    shellArguments,

    -- * The shell's environment
    EnvironmentBase (..),
    EnvironmentChanges (..),
    NameMatching (..),
    nameMatchingFor,
    sameVariable,
    ProcessEnvironment (..),
    UnreadableVariable (..),
    shellEnvironment,

    -- * The rcfile
    rcfileRemovalFor,

    -- * The host
    DevelopHost (..),
    developHost,
    windowsStart,
  )
where

import Data.Bifunctor (bimap)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAsciiUpper, toLower)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Builder (BuilderSpawn (..), asExecString)
import Nix.Develop.Environment (Prompt, RcfileRemoval (..), ShellMode (..))
import Nix.Host (Host (..))
import Nix.Store.Path (StoreDir (..), defaultStoreDirText)
import System.Exit (ExitCode)
#if defined(mingw32_HOST_OS)
import Control.Exception (bracket, bracket_, tryJust)
import Control.Monad (guard, replicateM)
import qualified Data.Char as Char
import Data.Either (lefts, rights)
import Data.Word (Word32)
import Nix.Environment (argumentBytes)
import Nix.HostPath (asciiPath, hostPathBytes)
import Nix.Store.Exclusive (openNewBinaryFile)
import qualified System.Directory.OsPath as OsDir
import System.Environment (getEnvironment)
import System.IO (hClose, hFlush, stderr, stdout)
import System.IO.Error (isAlreadyExistsError)
import qualified System.OsPath as OP
import qualified System.Process as Proc
import System.Random (randomIO, randomRIO)
import System.Win32.Process (getCurrentProcessId)
import System.Win32.Types (ErrCode, failUnlessSuccess)
#else
import Control.Exception (bracket, catchJust, try, tryJust)
import Control.Monad (guard)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Word (Word32)
import Foreign.C.Error (Errno (..), eBADF, eINVAL)
import Foreign.C.Types (CInt)
import GHC.IO.Exception (IOException (..))
import qualified Nix.Develop.Environment as Environment
import qualified System.Directory.OsPath as OsDir
import System.IO (hClose, hFlush, stderr, stdout)
import System.IO.Error (isAlreadyExistsError)
import qualified System.OsPath as OP
import System.Posix.Directory.ByteString (closeDirStream, createDirectory, openDirStream, readDirStream)
import qualified System.Posix.Env.ByteString as PosixEnv
import System.Posix.IO (FdOption (CloseOnExec), setFdOption)
import System.Posix.Process.ByteString (executeFile, getProcessID)
import System.Posix.Resource (Resource (ResourceOpenFiles), ResourceLimit (..), getResourceLimit, softLimit)
import System.Posix.Temp.ByteString (mkstemp)
import System.Posix.Types (Fd (..), FileMode)
import System.Posix.Unistd (SysVar (OpenFileLimit), getSysVar)
import System.Random (randomIO)
import Text.Read (readMaybe)
#endif

-- ---------------------------------------------------------------------------
-- What the shell runs
-- ---------------------------------------------------------------------------

-- | What the shell does once the environment is set, from the words
-- @--command@ took and the phase the phase flags named last, as
-- upstream's @CmdDevelop::run@ decides it (develop.cc): the phase, the
-- command, or else an interactive shell with the prompt settings.  Upstream
-- refuses the two together once the environment is built, in these words.
shellModeFor :: Maybe (NonEmpty ByteString) -> Maybe ByteString -> Prompt -> Either Text ShellMode
shellModeFor command phase prompt = case (command, phase) of
  (Just _, Just _) -> Left "you cannot use both '--command' and '--phase'"
  (Nothing, Just name) -> Right (RunPhase name)
  (Just commandWords, Nothing) -> Right (RunCommand commandWords)
  (Nothing, Nothing) -> Right (Interactive prompt)

-- | The shell upstream starts when @nixpkgs#bashInteractive@ does not
-- resolve, as it cannot without flakes (@CmdDevelop::run@ in develop.cc):
-- @bash@, found on the @PATH@ of the environment the shell starts with.
-- It is the shell of a POSIX host ('shellProgramFor') and what @SHELL@ holds
-- there.
bashProgram :: ByteString
bashProgram = "bash"

-- | The program the shell is, given the host, how this machine spawns the
-- derivation's builder (@Nix.Builder.execWrapperFor@), the store the capture
-- was built in and the builder of the derivation captured.  A POSIX host
-- starts 'bashProgram'.  A Windows host starts the builder, which the
-- capture ran when it built the environment and so is a @bash@ that runs
-- the standard environment's setup, where the @bash@ a Windows @PATH@ finds
-- may be the launcher of a Linux shell.  The canonical store directory in
-- the builder is replaced by the store's and the name is cut at its first
-- NUL (@Nix.Builder.asExecString@), as the build's spawn does both, since a
-- Windows command line ends at a NUL and would lose every argument after
-- it, the rcfile included.  It is then started directly, where the build of
-- a derivation for another system starts it through that system's launcher.
-- 'Left' for a derivation whose builder the build would start through a
-- launcher or could not start at all, which develop does not do, and for a
-- builder with no UTF-8 reading, which names no Windows program.
shellProgramFor :: Host -> BuilderSpawn -> StoreDir -> ByteString -> Either Text ByteString
shellProgramFor host spawn storeDir builder = case host of
  PosixHost -> Right bashProgram
  WindowsHost -> case spawn of
    SpawnNative -> bimap (const unreadable) (TE.encodeUtf8 . asExecString . onStore) (TE.decodeUtf8' builder)
    SpawnThrough launcher -> Left ("the derivation's builder runs through the launcher " <> T.pack launcher <> " in a build, and a shell on Windows starts it without one")
    SpawnUnsupported system -> Left ("no way to run a " <> system <> " builder on this machine, so there is no shell to start")
  where
    unreadable = "the derivation's builder is not valid UTF-8, so it names no Windows program"
    onStore = T.replace (defaultStoreDirText <> "/") (T.pack (unStoreDir storeDir) <> "/")

-- | The shell's arguments after its name (@CmdDevelop::run@ in develop.cc):
-- the rcfile alone for a command or a phase, which bash then runs as a
-- script, so that an interrupt ends it rather than leaving an interactive
-- shell behind; @--rcfile@ and the rcfile for an interactive shell.
shellArguments :: ShellMode -> ByteString -> [ByteString]
shellArguments mode rcfile = case mode of
  Interactive _ -> ["--rcfile", rcfile]
  RunCommand _ -> [rcfile]
  RunPhase _ -> [rcfile]

-- ---------------------------------------------------------------------------
-- The shell's environment
-- ---------------------------------------------------------------------------

-- | What the shell's environment starts from.
data EnvironmentBase
  = -- | The caller's: the environment nova-nix was started with.
    CallerEnvironment
  | -- | Only the variables @--keep-env-var@ names: @--ignore-env@.
    EmptyEnvironment
  deriving (Eq, Show)

-- | How the command line changes the shell's environment, upstream's
-- @MixEnvironment@ (its constructor in @src\/libcmd\/command.cc@, from
-- 2.34.9).  A variable is named by its bytes, and two names are one variable
-- as the 'NameMatching' in use says.
data EnvironmentChanges = EnvironmentChanges
  { -- | Where it starts: @--ignore-env@.
    ecBase :: !EnvironmentBase,
    -- | @--keep-env-var@: the caller's variables kept under
    -- @--ignore-env@.
    ecKeep :: !(Set ByteString),
    -- | @--unset-env-var@: the variables removed.
    ecUnset :: !(Set ByteString),
    -- | @--set-env-var@: each variable set, with its value.
    ecSet :: !(Map ByteString ByteString)
  }
  deriving (Eq, Show)

-- | When two names are the same variable.  The environment of a Windows
-- process reads two spellings that differ in case as one variable, so the
-- names the flags give must find the caller's variable whatever case it has.
data NameMatching
  = -- | Names are the same only when their bytes are.
    MatchExactly
  | -- | Names are the same when their bytes are, ASCII letters of either case
    -- counting as one.  Windows folds the case of every letter its tables
    -- give a case, and only ASCII is folded here, so two names that differ in
    -- the case of another letter stay two variables to 'shellEnvironment'.
    MatchIgnoringAsciiCase
  deriving (Eq, Show)

-- | How a host matches variable names: exactly on POSIX, ignoring ASCII case
-- on Windows.
nameMatchingFor :: Host -> NameMatching
nameMatchingFor host = case host of
  PosixHost -> MatchExactly
  WindowsHost -> MatchIgnoringAsciiCase

-- | Whether two names are one variable under a matching, as the strings
-- the command line gave them.  It compares as 'shellEnvironment' does, and
-- folds ASCII letters only, which are the same characters in a name's string
-- and in its bytes, so a flag refused here for naming a variable twice
-- names it twice for 'shellEnvironment' too.  Where nothing is folded the
-- strings are compared as they are.
sameVariable :: NameMatching -> String -> String -> Bool
sameVariable matching first second = map (nameCharacter matching) first == map (nameCharacter matching) second

-- | What a name is compared as under a matching: itself, or its ASCII letters
-- in lower case.
nameKey :: NameMatching -> ByteString -> ByteString
nameKey = BC.map . nameCharacter

-- | What a character of a name is compared as.
nameCharacter :: NameMatching -> Char -> Char
nameCharacter matching = case matching of
  MatchExactly -> id
  MatchIgnoringAsciiCase -> \letter -> if isAsciiUpper letter then toLower letter else letter

-- | The caller's environment as a host reads it: the variables it reads as
-- bytes, and those it cannot.
data ProcessEnvironment = ProcessEnvironment
  { -- | Each variable's name and value, as bytes.
    peVariables :: !(Map ByteString ByteString),
    -- | Each variable whose name or value has no byte reading.
    peUnreadable :: ![UnreadableVariable]
  }
  deriving (Eq, Show)

-- | A variable of the process's environment that has no byte reading, as an
-- unpaired UTF-16 surrogate on Windows has no UTF-8 form.
data UnreadableVariable = UnreadableVariable
  { -- | Its name's bytes, or 'Nothing' when the name is what has none.  A
    -- flag names a variable by its bytes, so no flag names such a variable.
    uvName :: !(Maybe ByteString),
    -- | The refusal naming it, said when it would reach the shell.
    uvRefusal :: !Text
  }
  deriving (Eq, Show)

-- | The environment the shell starts with, given how names are matched, the
-- shell program ('shellProgramFor'), the store path of the environment the
-- capture built and the caller's environment: upstream's @setEnviron@
-- (command.cc), the variables @--set-env-var@ sets replacing the caller's
-- and those @--unset-env-var@ names removed after, then @NIX_GCROOT@ naming
-- the store path and @SHELL@ the shell program, whatever the flags said of
-- either (@CmdDevelop::run@ in develop.cc).  Upstream replaces the process's
-- environment through @setenv@, which refuses a name that is empty or holds
-- @=@, and goes on without it; such a name is left out here.
--
-- Under 'MatchIgnoringAsciiCase' a flag's name finds the caller's variable
-- in any case, and a variable set replaces the caller's of any case, taking
-- the name the flag spells it with, so that the shell's environment never
-- holds one variable twice.
--
-- A variable the caller's environment holds with no byte reading
-- ('peUnreadable') is refused only when it reaches the shell: not when
-- @--ignore-env@ leaves it out, @--unset-env-var@ removes it, or a variable
-- set, @NIX_GCROOT@ or @SHELL@ replaces it.
--
-- 'Left' for @--unset-env-var@ under @--ignore-env@ and for
-- @--keep-env-var@ without it, in upstream's words, and for an unreadable
-- variable that reaches the shell, in its refusal.
shellEnvironment :: NameMatching -> ByteString -> EnvironmentChanges -> ByteString -> ProcessEnvironment -> Either Text (Map ByteString ByteString)
shellEnvironment matching program changes gcroot caller = do
  (inherited, unnameable) <- case ecBase changes of
    EmptyEnvironment
      | not (Set.null (ecUnset changes)) -> Left "--unset-env-var does not make sense with --ignore-env"
      | otherwise -> Right (Map.restrictKeys callerEntries (keys (ecKeep changes)), [])
    CallerEnvironment
      | not (Set.null (ecKeep changes)) -> Left "--keep-env-var does not make sense without --ignore-env"
      | otherwise -> Right (callerEntries, [refusal | UnreadableVariable Nothing refusal <- peUnreadable caller])
  let final =
        Map.filter (settable . fst)
          $ Map.insert (nameKey matching shellVariable) (shellVariable, Right program) . Map.insert (nameKey matching gcrootVariable) (gcrootVariable, Right gcroot)
          $ Map.withoutKeys (Map.union setEntries inherited) (keys (ecUnset changes))
  case [refusal | (_, Left refusal) <- Map.elems final] <> unnameable of
    refusal : _ -> Left refusal
    [] -> Right (Map.fromList [(name, value) | (name, Right value) <- Map.elems final])
  where
    keys = Set.map (nameKey matching)
    settable name = not (BC.null name) && BC.notElem '=' name
    -- Each variable by the key its name is compared as, with its name as it
    -- is spelled and its value, or the refusal when the value has no byte
    -- reading.  Of two that share a key the first by name wins, a readable
    -- one before an unreadable one.
    callerEntries :: Map ByteString (ByteString, Either Text ByteString)
    callerEntries = Map.union (entries [(name, Right value) | (name, value) <- Map.toList (peVariables caller)]) (entries [(name, Left refusal) | UnreadableVariable (Just name) refusal <- peUnreadable caller])
    setEntries :: Map ByteString (ByteString, Either Text ByteString)
    setEntries = Map.fromList [(nameKey matching name, (name, Right value)) | (name, value) <- Map.toList (ecSet changes)]
    entries :: [(ByteString, Either Text ByteString)] -> Map ByteString (ByteString, Either Text ByteString)
    entries = Map.fromListWith (\_ earlier -> earlier) . map (\(name, value) -> (nameKey matching name, (name, value)))

-- | The variable naming the environment's store path, which upstream's
-- collector on Linux keeps while a process's environment holds it
-- (@findRuntimeRootsUnchecked@ in @src\/libstore\/local-gc.cc@ from 2.34.9,
-- @LocalStore::findRuntimeRoots@ in gc.cc at 2.24.9).
gcrootVariable :: ByteString
gcrootVariable = "NIX_GCROOT"

-- | The variable naming the shell.
shellVariable :: ByteString
shellVariable = "SHELL"

-- ---------------------------------------------------------------------------
-- The rcfile
-- ---------------------------------------------------------------------------

-- | Who removes the rcfile on this host.  A POSIX host replaces nova-nix
-- with the shell, so nothing of nova-nix is left to remove it and the rcfile
-- does ('RemovedByRcfile'), through a program the shell's @PATH@ is
-- expected to hold.  A Windows host waits for the shell, and its caller
-- removes the rcfile once the shell has ended ('RemovedByCaller').
rcfileRemovalFor :: Host -> RcfileRemoval
rcfileRemovalFor host = case host of
  PosixHost -> RemovedByRcfile
  WindowsHost -> RemovedByCaller

-- ---------------------------------------------------------------------------
-- The host
-- ---------------------------------------------------------------------------

-- | What @develop@ and @print-dev-env@ ask of the host beyond its store:
-- the temporary files upstream makes, the process's environment, and the
-- shell.  'developHost' gives this host's.
data DevelopHost = DevelopHost
  { -- | Make a fresh directory @PREFIX-PID-N@ in the temporary root with
    -- its links resolved, as upstream's @createTempDir@ makes one (with
    -- @makeTempPath@, in @src\/libutil\/file-system.cc@ from 2.34.9), @N@
    -- counting up from a random number past each name that exists, and
    -- give its path's bytes.  On POSIX it has mode 0755 less the umask and
    -- the root is @TMPDIR@, else @\/tmp@.  Windows has no mode bits to
    -- give: the root is the folder @GetTempPathW@ names, by default the
    -- user's own temporary folder, whose inherited access control list
    -- limits access to the user, SYSTEM and Administrators.
    makeTemporaryDirectory :: !(ByteString -> IO ByteString),
    -- | Make a fresh file @nix-shell.XXXXXX@ in the temporary root, mode
    -- 0600 on POSIX and the folder's inherited access on Windows, as
    -- upstream's @createTempFile@ makes the rcfile (file-system.cc),
    -- write to it what the function makes of its path, close it and give
    -- the path's bytes.
    createRcfile :: !((ByteString -> ByteString) -> IO ByteString),
    -- | The process's environment, as upstream's @getEnv@ reads it: of two
    -- entries with one name the first is kept, and an entry without @=@ is
    -- passed over on POSIX, where the environment is read from the raw
    -- entries (on Windows base keeps one with an empty value).  A Windows
    -- variable is read as its UTF-8 bytes, and one holding an unpaired
    -- UTF-16 surrogate, which has none, is left unread ('peUnreadable') for
    -- 'shellEnvironment' to refuse if it reaches the shell.
    processEnvironment :: !(IO ProcessEnvironment),
    -- | Start this shell program with these arguments in this environment
    -- and give the status it ends with.  A POSIX host replaces the
    -- process with the shell, so that it has the terminal, its signals and
    -- its exit status to itself, finds the program on the new
    -- environment's @PATH@, and returns only by throwing the failure to
    -- start it.  Windows has no exec: a Windows host starts the shell as a
    -- child that shares the console and waits for it, ignoring Ctrl+C and
    -- Ctrl+Break meanwhile, which the shell answers as it chooses.  A
    -- failure to start the shell is an @IOException@ on either host.  On
    -- Windows so are an argument or variable with no UTF-16 form and a
    -- failure to ignore Ctrl+C and Ctrl+Break, each before the shell starts.
    runShell :: !(ByteString -> [ByteString] -> Map ByteString ByteString -> IO ExitCode)
  }

-- | The program, arguments and environment as the strings a Windows
-- process is started with, which are UTF-16 and so hold only what has a
-- UTF-8 reading.  'Left' for the first that has none, naming it.
windowsStart :: ByteString -> [ByteString] -> Map ByteString ByteString -> Either Text (String, [String], [(String, String)])
windowsStart program arguments variables =
  (,,) <$> utf16 "the shell's path" program <*> traverse (utf16 "an argument of the shell") arguments <*> windowsVariables variables

-- | An environment as the pairs a Windows process is started with
-- ('windowsStart'): each name and value as text, or 'Left' naming the
-- variable whose name or value has no UTF-8 reading.
windowsVariables :: Map ByteString ByteString -> Either Text [(String, String)]
windowsVariables = traverse entry . Map.toList
  where
    entry (name, value) = (,) <$> utf16 ("the name of the environment variable " <> quoted name) name <*> utf16 ("the value of the environment variable " <> quoted name) value
    quoted name = "'" <> TE.decodeUtf8Lenient name <> "'"

-- | Bytes as the text of a UTF-16 string, or why they are not one, with
-- what they are in the words.
utf16 :: Text -> ByteString -> Either Text String
utf16 what = bimap (const (what <> " is not valid UTF-8, so it has no UTF-16 form")) T.unpack . TE.decodeUtf8'

-- | A t'DevelopHost' for this host.
developHost :: DevelopHost
#if defined(mingw32_HOST_OS)
developHost = DevelopHost windowsTemporaryDirectory windowsRcfile windowsEnvironment windowsRun

-- | 'makeTemporaryDirectory': the root is what @GetTempPathW@ names, as
-- upstream's Windows @defaultTempDir@ does, with its links resolved, and the
-- name is upstream's @PREFIX-PID-N@.
windowsTemporaryDirectory :: ByteString -> IO ByteString
windowsTemporaryDirectory prefix = do
  root <- OsDir.getTemporaryDirectory >>= OsDir.canonicalizePath
  pid <- getCurrentProcessId
  start <- randomIO
  let attempt :: Word32 -> IO ByteString
      attempt counter = do
        let path = root OP.</> asciiPath (BC.unpack prefix <> "-" <> show pid <> "-" <> show counter)
        made <- tryJust (guard . isAlreadyExistsError) (OsDir.createDirectory path)
        either (const (attempt (counter + 1))) (const (pathBytes path)) made
  attempt start

-- | 'createRcfile': the file is created exclusively, as @mkstemp@ creates
-- one, and a name already taken is replaced by another.  The root is the
-- folder @GetTempPathW@ names, its links left as they are.
windowsRcfile :: (ByteString -> ByteString) -> IO ByteString
windowsRcfile render = do
  root <- OsDir.getTemporaryDirectory
  let attempt = do
        name <- replicateM temporarySuffixLength randomNameCharacter
        let path = root OP.</> asciiPath (BC.unpack rcfilePrefix <> name)
        written <- tryJust (guard . isAlreadyExistsError) $
          bracket (openNewBinaryFile path) hClose $ \handle -> do
            bytes <- pathBytes path
            bytes <$ BS.hPut handle (render bytes)
        either (const attempt) pure written
  attempt

-- | What the rcfile's name starts with, before the six characters
-- @mkstemp@ adds.
rcfilePrefix :: ByteString
rcfilePrefix = "nix-shell."

-- | How many characters @mkstemp@ draws for the @XXXXXX@ it replaces.
temporarySuffixLength :: Int
temporarySuffixLength = 6

-- | One of the characters @mkstemp@ draws from, the ASCII letters and
-- digits, each as likely as any other.
randomNameCharacter :: IO Char
randomNameCharacter = do
  candidate <- randomRIO ('0', 'z')
  if Char.isDigit candidate || Char.isAsciiLower candidate || Char.isAsciiUpper candidate
    then pure candidate
    else randomNameCharacter

-- | A path's bytes, refused when it holds an unpaired UTF-16 surrogate,
-- which has no UTF-8 form.
pathBytes :: OP.OsPath -> IO ByteString
pathBytes path = maybe (ioError (userError "the temporary folder's path holds an unpaired UTF-16 surrogate, which has no UTF-8 form")) pure (hostPathBytes path)

-- | 'processEnvironment': each name and value as its UTF-8 bytes
-- ('argumentBytes'), a variable with none left unread.  The hidden entries
-- that keep each drive's current directory, @=C:@ and the like, have an
-- empty name, which 'shellEnvironment' leaves out.
windowsEnvironment :: IO ProcessEnvironment
windowsEnvironment = do
  decoded <- getEnvironment >>= traverse variable
  pure (ProcessEnvironment (Map.fromListWith (\_ earlier -> earlier) (rights decoded)) (lefts decoded))
  where
    variable (name, value) = do
      nameBytes <- argumentBytes name
      valueBytes <- argumentBytes value
      pure $ case (nameBytes, valueBytes) of
        (Just readName, Just readValue) -> Right (readName, readValue)
        (Just readName, Nothing) -> Left (UnreadableVariable (Just readName) (refusal name "value"))
        (Nothing, _) -> Left (UnreadableVariable Nothing (refusal name "name"))
    refusal name what = "the " <> what <> " of environment variable '" <> T.pack name <> "' holds an unpaired UTF-16 surrogate, which has no UTF-8 form"

-- | 'runShell': the standard handles flushed, then the shell started as a
-- child that inherits the console and its standard handles, and waited for.
-- Ctrl+C and Ctrl+Break are held from before the child exists until it has
-- ended: every process on the console receives them, the shell answers them
-- as it chooses, and nova-nix ignores them to outlive it, to give its exit
-- status and to remove the files it used.  The hold is a console handler,
-- which a child does not inherit, so the child answers both as it would
-- without nova-nix.  An exception that ends the wait terminates the process
-- nova-nix started, and only it: what a launcher such as Git's @bash.exe@
-- started goes on running.
windowsRun :: ByteString -> [ByteString] -> Map ByteString ByteString -> IO ExitCode
windowsRun program arguments variables = do
  (name, args, environment) <- either (ioError . userError . T.unpack) pure (windowsStart program arguments variables)
  hFlush stdout
  hFlush stderr
  bracket_ holdInterrupts c_console_release_interrupts $
    Proc.withCreateProcess (Proc.proc name args) {Proc.env = Just environment} $ \_ _ _ process ->
      Proc.waitForProcess process

-- | Hold Ctrl+C and Ctrl+Break ('c_console_hold_interrupts'), failing with
-- the system's message for the error when they cannot be held: nova-nix
-- would otherwise end while the shell it started went on.
holdInterrupts :: IO ()
holdInterrupts = failUnlessSuccess "nn_console_hold_interrupts" c_console_hold_interrupts

-- | Answer Ctrl+C and Ctrl+Break in this process, leaving it running, and
-- give 0 or the Win32 error that stopped it.  The handler is C, for it
-- runs on a thread of Windows' making.
foreign import ccall unsafe "nn_console.h nn_console_hold_interrupts"
  c_console_hold_interrupts :: IO ErrCode

-- | Undo 'c_console_hold_interrupts'.
foreign import ccall unsafe "nn_console.h nn_console_release_interrupts"
  c_console_release_interrupts :: IO ()
#else
developHost = DevelopHost posixTemporaryDirectory posixRcfile posixEnvironment posixReplace

-- | Upstream's @defaultTempDir@ (@src\/libutil\/unix\/file-system.cc@ from
-- 2.34.9, file-system.cc at 2.24.9): @TMPDIR@ when it is set and not empty,
-- else @\/tmp@.
temporaryRoot :: IO ByteString
temporaryRoot = fromMaybe "/tmp" . (>>= nonEmpty) <$> PosixEnv.getEnv "TMPDIR"
  where
    nonEmpty value
      | BS.null value = Nothing
      | otherwise = Just value

-- | The mode upstream's @createTempDir@ gives a directory.
temporaryDirectoryMode :: FileMode
temporaryDirectoryMode = 0o755

-- | 'makeTemporaryDirectory'.  The root's links are resolved as upstream's
-- @canonPath@ resolves them, through the directory package's @realpath@
-- on the root's own bytes.
posixTemporaryDirectory :: ByteString -> IO ByteString
posixTemporaryDirectory prefix = do
  root <- temporaryRoot >>= fmap osPathBytes . OsDir.canonicalizePath . bytesOsPath
  pid <- getProcessID
  start <- randomIO
  let attempt :: Word32 -> IO ByteString
      attempt counter = do
        let path = Environment.appendPath root (prefix <> "-" <> BC.pack (show pid) <> "-" <> BC.pack (show counter))
        made <- tryJust (guard . isAlreadyExistsError) (createDirectory path temporaryDirectoryMode)
        either (const (attempt (counter + 1))) (const (pure path)) made
  attempt start

-- | 'createRcfile'.  The root is upstream's, its links left as they are.
posixRcfile :: (ByteString -> ByteString) -> IO ByteString
posixRcfile render = do
  root <- temporaryRoot
  bracket (mkstemp (Environment.appendPath root rcfilePrefix)) (hClose . snd) $ \(path, handle) ->
    path <$ BS.hPut handle (render path)

-- | What the rcfile's name starts with, before the six characters
-- @mkstemp@ adds.
rcfilePrefix :: ByteString
rcfilePrefix = "nix-shell."

-- | 'processEnvironment': every variable is bytes, so none is unread.
posixEnvironment :: IO ProcessEnvironment
posixEnvironment = (`ProcessEnvironment` []) . Map.fromListWith (\_ earlier -> earlier) . concatMap entry <$> PosixEnv.getEnvironmentPrim
  where
    entry raw = case BC.break (== '=') raw of
      (name, rest) | Just ('=', value) <- BC.uncons rest -> [(name, value)]
      _ -> []

-- | 'runShell': the standard handles flushed, every variable unset
-- and the new ones set, as upstream's @replaceEnv@ does
-- (with @clearEnv@, in @src\/libutil\/environment-variables.cc@), every other
-- descriptor marked close-on-exec ('closeOnExec'), then @execvp@, which finds
-- the shell on the new environment's @PATH@, as upstream's does
-- (@execProgramInStore@ in run.cc).  unix's @executeFile@ with no environment
-- is that call; given one it is @execvpe@, which searches the old @PATH@.  An
-- entry @unsetenv@ refuses, one with an empty name, stays, as upstream goes
-- on past the refusal.
--
-- GHC's runtime installs its own handlers for SIGINT, SIGPIPE, SIGQUIT
-- and SIGTSTP at start, whatever the process inherited, an ignored
-- signal included (@initDefaultHandlers@ and @set_sigtstp_action@ in
-- rts\/posix\/Signals.c at 9.14.1), and the exec resets a handled
-- signal to its default.  So the shell starts with those four at their
-- defaults even where nova-nix was started with one ignored.  Upstream
-- leaves them as it found them on Linux, so an ignored one stays ignored
-- in its shell, and sets SIGINT, SIGPIPE and SIGQUIT to their defaults on
-- macOS (@initNix@ in @src\/libmain\/shared.cc@ at 2.35.4).
posixReplace :: ByteString -> [ByteString] -> Map ByteString ByteString -> IO ExitCode
posixReplace program arguments variables = do
  hFlush stdout
  hFlush stderr
  posixEnvironment >>= mapM_ (passingOver eINVAL . PosixEnv.unsetEnv) . Map.keys . peVariables
  mapM_ (\(name, value) -> PosixEnv.setEnv name value True) (Map.toList variables)
  closeOnExec
  executeFile program True arguments Nothing

-- | Mark every descriptor from 3 up close-on-exec, so that none the
-- process holds reaches the shell: base opens a file without the flag
-- (@openFile@ at GHC 9.14.1), and so does unix's @openFd@ unless asked
-- for it.  The descriptors are those the process's descriptor directory
-- lists, @\/proc\/self\/fd@ on Linux and @\/dev\/fd@ on macOS, or where
-- neither can be read, every number below the soft limit on open files,
-- or below @OPEN_MAX@ when that limit is infinite, and never past the
-- largest a descriptor can be.  One closed since it was listed, as the
-- listing's own is, is passed over.
closeOnExec :: IO ()
closeOnExec = do
  listed <- firstListing descriptorDirectories
  descriptors <- maybe everyDescriptor pure listed
  mapM_ (\descriptor -> passingOver eBADF (setFdOption (Fd descriptor) CloseOnExec True)) (filter (>= firstOtherDescriptor) descriptors)
  where
    firstListing [] = pure Nothing
    firstListing (directory : rest) = descriptorListing directory >>= maybe (firstListing rest) (pure . Just)
    everyDescriptor = do
      limits <- getResourceLimit ResourceOpenFiles
      bound <- case softLimit limits of
        ResourceLimit limit -> pure limit
        _ -> getSysVar OpenFileLimit
      pure [firstOtherDescriptor .. fromInteger (min bound (toInteger (maxBound :: CInt))) - 1]

-- | The first descriptor past standard input, output and error.
firstOtherDescriptor :: CInt
firstOtherDescriptor = 3

-- | The directories that list a process's own descriptors, by name.
descriptorDirectories :: [ByteString]
descriptorDirectories = ["/proc/self/fd", "/dev/fd"]

-- | The descriptors a directory lists, or 'Nothing' when it cannot be
-- read.
descriptorListing :: ByteString -> IO (Maybe [CInt])
descriptorListing directory = do
  listed <- try (bracket (openDirStream directory) closeDirStream readAll) :: IO (Either IOException [ByteString])
  pure (either (const Nothing) (Just . mapMaybe (readMaybe . BC.unpack)) listed)
  where
    readAll stream = do
      entry <- readDirStream stream
      if BS.null entry then pure [] else (entry :) <$> readAll stream

-- | Run an action, passing over its failure with this errno and no
-- other.
passingOver :: Errno -> IO () -> IO ()
passingOver expected action = catchJust (\failure -> guard (fmap Errno (ioe_errno failure) == Just expected)) action pure

-- | The host path a POSIX path's bytes name: each byte one unit.
bytesOsPath :: ByteString -> OP.OsPath
bytesOsPath = OP.pack . map OP.unsafeFromChar . BC.unpack

-- | A POSIX host path's bytes, the inverse of 'bytesOsPath'.
osPathBytes :: OP.OsPath -> ByteString
osPathBytes = BC.pack . map OP.toChar . OP.unpack
#endif
