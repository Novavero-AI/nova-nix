{-# LANGUAGE ScopedTypeVariables #-}

-- | The start of a program that is not a builder ("Nix.Process"): that the
-- program holds no descriptor of this process past its standard ones,
-- that closing them costs what is open and not what the limit on open
-- files allows, and that in all else a program starts, runs and fails to
-- start as one the process library starts does.  POSIX only, since on
-- Windows the start is the process library's own.
module Test.Process
  ( testProcessIO,
    standardInputChildFlag,
    standardInputChild,
  )
where

import Control.Exception (IOException, bracket, try)
import Data.Bifunctor (first)
import Data.Bool (bool)
import Data.Foldable (for_, traverse_)
import Data.Maybe (catMaybes)
import qualified Data.Set as Set
import qualified Data.Text as T
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import GHC.IO.Exception (IOErrorType (UnsupportedOperation), IOException (ioe_description, ioe_type))
import qualified Nix.Process as Process
import qualified System.Directory as Dir
import System.Environment (getExecutablePath, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (WriteMode), hClose, hGetContents', hIsClosed, openFile, readFile')
import qualified System.Info as SI
import qualified System.Process as Proc
import Test.Harness (TestResult (..), andThen, assertEqual, runTestM)
import UserResources (startedWithInput, withDescriptorsPastFileLimit, withHangupIgnored, withInputClosedAtExec)

-- | What a start gives: the handles on the pipes it made, and the process.
type Started = (Maybe Handle, Maybe Handle, Maybe Handle, Proc.ProcessHandle)

-- | The start of a program that is not a builder, on POSIX.
testProcessIO :: IO [Bool]
testProcessIO = do
  putStrLn "process/start"
  if SI.os == "mingw32"
    then [] <$ putStrLn "  SKIP  POSIX only"
    else do
      base <- Dir.getTemporaryDirectory
      self <- getExecutablePath
      let root = base </> "nova-nix-test-process"
          listing = Proc.proc "/bin/ls" ["/dev/fd/"]
          -- The test's own child says whether it holds an input.  A
          -- utility may read a closed one without a word: one whose
          -- runtime puts the null device on a standard descriptor it
          -- finds closed, as Rust's does, reads an empty input.
          probing = Proc.proc self [standardInputChildFlag]
          -- What ls lists started with no descriptor past its standard
          -- ones but its own.
          listedAlone = (\(_, out, _) -> out) <$> Proc.readCreateProcessWithExitCode listing {Proc.close_fds = True} ""
      bracket (Dir.removePathForcibly root *> Dir.createDirectoryIfMissing True root) (const (Dir.removePathForcibly root)) $ \_ ->
        sequence
          [ -- ls lists what it holds, which for one started with every
            -- other descriptor closed is its standard ones and the
            -- directory it reads.
            runTestM "a program started holds no descriptor of this process past its standard ones, among them more than one listing names, numbered past the soft limit on open files" $ do
              alone <- listedAlone
              held <- withDescriptorsPastFileLimit $ \descriptors -> do
                (_, inherited, _) <- Proc.readCreateProcessWithExitCode listing ""
                (_, readBack, _) <- Process.readCreateProcessWithExitCode listing ""
                created <- Process.createProcess listing {Proc.std_in = Proc.CreatePipe, Proc.std_out = Proc.CreatePipe} >>= outputOf
                pure (descriptors, inherited, readBack, created)
              case held of
                Nothing -> Pass <$ putStrLn "  SKIP  no descriptor can be held past the soft limit on open files here"
                Just (descriptors, inherited, readBack, created) ->
                  pure $
                    assertEqual "those a program started without closing them does not hold" [] (filter (`Set.notMember` Set.fromList (lines inherited)) (map show descriptors))
                      `andThen` assertEqual "read back" alone readBack
                      `andThen` assertEqual "created" (ExitSuccess, alone) created,
            -- Where the kernel refuses close_range, as before Linux 5.9 or
            -- under a container's filter, the child that starts a program
            -- reads /proc/self/fd for the descriptors to close.  The test's
            -- child refuses itself the call and starts ls through the start
            -- Nix.Process makes (close_range_refused.c).
            runTestM "on Linux, a program whose kernel refuses close_range holds no descriptor past its standard ones, among them more than one read of /proc/self/fd names, numbered past the soft limit on open files" $
              if SI.os /= "linux"
                then Pass <$ putStrLn "  SKIP  Linux only"
                else do
                  alone <- listedAlone
                  let listingFile = root </> "listing"
                  started <- withCString listingFile c_nova_test_program_list_without_close_range
                  case started of
                    1 -> assertEqual "the program's descriptors" alone <$> readFile' listingFile
                    0 -> Pass <$ putStrLn "  SKIP  this kernel takes no filter, or the hard limit on open files leaves no room for the descriptors"
                    _ -> pure (Fail "the test's child could not start ls with close_range refused"),
            -- A child that closed by number would make a call for each
            -- number below the top, which is a million for the larger.  On
            -- Linux the count is taken again with close_range refused, so
            -- that it is of the walk of /proc/self/fd.
            runTestM "a child closes the descriptors it holds in no more calls than it holds, whatever the top of the range it would close by number" $ do
              counted <- traverse (uncurry (closeCalls heldDescriptors)) [(top, refused) | refused <- [CloseRangeAllowed, CloseRangeRefused], top <- [smallTop, largeTop]]
              pure $ case sequence counted of
                Left failure -> Fail ("the count failed: " <> T.pack (show failure))
                Right counts ->
                  let made = catMaybes counts
                   in assertEqual "counts taken" True (length made >= 2)
                        `andThen` assertEqual "left open" [] (filter (/= 0) (map snd made))
                        `andThen` assertEqual "counts past the descriptors held" [] (filter (> heldDescriptors) (map fst made)),
            -- The file is a script with no #! line, which execve refuses
            -- with ENOEXEC and execvp hands to the shell.
            runTestM "a program the system cannot execute is run as a shell script, as upstream's start runs one" $ do
              let scriptFile = root </> "unmarked-script"
              writeFile scriptFile "echo \"ran $0 $1\"\n"
              Dir.getPermissions scriptFile >>= Dir.setPermissions scriptFile . Dir.setOwnerExecutable True
              ran <- Process.readCreateProcessWithExitCode (Proc.proc scriptFile ["given"]) ""
              pure (assertEqual "its run" (ExitSuccess, "ran " <> scriptFile <> " given\n", "") ran),
            runTestM "a program ends as one the process library starts does: with its status, by a signal this process catches, and not by one it ignores" $ do
              let cases = map script ["exit 3", "kill -TERM $$; echo survived", "kill -PIPE $$; echo survived"]
                  hangUp = script "kill -HUP $$; echo survived"
              ours <- traverse (`Process.readCreateProcessWithExitCode` "") cases
              theirs <- traverse (`Proc.readCreateProcessWithExitCode` "") cases
              ignored <- withHangupIgnored ((,) <$> Process.readCreateProcessWithExitCode hangUp "" <*> Proc.readCreateProcessWithExitCode hangUp "")
              pure $
                assertEqual "the ends" theirs ours
                  `andThen` assertEqual "a status of its own" [ExitFailure 3, ExitFailure (-15)] (take 2 (map exitOf ours))
                  `andThen` assertEqual "SIGHUP ignored" ((ExitSuccess, "survived\n", ""), (ExitSuccess, "survived\n", "")) ignored,
            runTestM "a program's standard streams are those the process library gives: input written, output and error read, a handle given used and then closed, and a stream given none closed" $ do
              let echoing = script "cat; echo error >&2"
                  unfed = probing {Proc.std_in = Proc.NoStream, Proc.std_err = Proc.CreatePipe}
              ours <- Process.readCreateProcessWithExitCode echoing "given\n"
              theirs <- Proc.readCreateProcessWithExitCode echoing "given\n"
              ourFile <- intoFile (root </> "ours") (\handle -> Process.createProcess unfed {Proc.std_out = Proc.UseHandle handle})
              theirFile <- intoFile (root </> "theirs") (\handle -> Proc.createProcess unfed {Proc.std_out = Proc.UseHandle handle})
              fed <- traverse (\start -> start probing "") [Process.readCreateProcessWithExitCode, Proc.readCreateProcessWithExitCode]
              pure $
                assertEqual "read back" (ExitSuccess, "given\n", "error\n") ours
                  `andThen` assertEqual "read back by the process library" theirs ours
                  `andThen` assertEqual "into a file" theirFile ourFile
                  `andThen` assertEqual "the input of one given none, and the handle closed" IntoFile {fileExit = ExitSuccess, fileText = "closed\n", fileErrors = "", handleClosed = True} ourFile
                  `andThen` assertEqual "the input of one given a pipe, by each start" (replicate 2 (ExitSuccess, "open\n", "")) fed,
            -- The runtime opens descriptors of its own marked to close at
            -- an exec, and holds one as 0 where this process was started
            -- with no input.
            runTestM "a program given a standard stream to inherit holds it as this process does, closed at the exec where this process marks it so, as the process library leaves it" $ do
              held <- withInputClosedAtExec (traverse (\start -> start probing {Proc.std_out = Proc.CreatePipe} >>= outputOf) [Process.createProcess, Proc.createProcess])
              case held of
                Nothing -> Pass <$ putStrLn "  SKIP  this process has no standard input"
                Just inputs -> pure (assertEqual "the input of each start's program" (replicate 2 (ExitSuccess, "closed\n")) inputs),
            runTestM "a program's directory, environment and search for a name without a slash are those the process library gives" $ do
              let cases =
                    [ (script "pwd; echo \"$GIVEN\"") {Proc.cwd = Just root, Proc.env = Just [("GIVEN", "value")]},
                      Proc.proc "sh" ["-c", "echo found"],
                      Proc.shell "echo \"$0\""
                    ]
              ours <- traverse (`Process.readCreateProcessWithExitCode` "") cases
              theirs <- traverse (`Proc.readCreateProcessWithExitCode` "") cases
              pure $
                assertEqual "the runs" theirs ours
                  `andThen` assertEqual "the found program" [ExitSuccess, ExitSuccess, ExitSuccess] (map exitOf ours),
            -- The process library's start that closes descriptors is its
            -- fork, whose words a failure here is told in.
            runTestM "a program that cannot be started raises the process library's error, in its words: one that is not there, one that may not be executed, one not on the search path, and one whose directory is not there" $ do
              let unexecutable = root </> "unexecutable"
              writeFile unexecutable "#!/bin/sh\n"
              let cases =
                    [ Proc.proc (root </> "absent") [],
                      Proc.proc unexecutable [],
                      Proc.proc "nova-nix-test-no-such-program" [],
                      (script "true") {Proc.cwd = Just (root </> "absent")}
                    ]
              ours <- traverse (failureOf . (`Process.readCreateProcessWithExitCode` "")) cases
              theirs <- traverse (failureOf . (`Proc.readCreateProcessWithExitCode` "") . closingDescriptors) cases
              pure (assertEqual "the failures" theirs ours `andThen` assertEqual "each failed" (map (const True) cases) (map (/= Nothing) ours)),
            -- sysctl is in a directory of the system's standard search
            -- path that macOS leaves out of the one it searches where PATH
            -- is unset.
            runTestM "with PATH unset, a program named without a slash is looked for where the process library's start looks for it" $ do
              let sbin = Proc.proc "sysctl" []
              (ours, theirs) <- withoutPath ((,) <$> outcomeOf (Process.readCreateProcessWithExitCode sbin "") <*> outcomeOf (Proc.readCreateProcessWithExitCode (closingDescriptors sbin) ""))
              pure (assertEqual "the outcomes" theirs ours),
            runTestM "a start asked to give the program a session of its own, which it does not make, is refused" $ do
              refused <- try (Process.createProcess (script "true") {Proc.new_session = True})
              pure $ case refused of
                Left (failure :: IOException) -> assertEqual "refused" (UnsupportedOperation, "new_session is not supported here") (ioe_type failure, ioe_description failure)
                Right _ -> Fail "it started"
          ]

-- | The flag that makes the test binary a program that writes whether it
-- was started holding a standard input.
standardInputChildFlag :: String
standardInputChildFlag = "--standard-input-child"

-- | Write @open@ where this process was started holding a standard input
-- and @closed@ where it was not, or fail where there is no telling.
standardInputChild :: IO ()
standardInputChild = startedWithInput >>= maybe exitFailure (putStrLn . bool "closed" "open")

-- | A shell running a script.
script :: String -> Proc.CreateProcess
script body = Proc.proc "/bin/sh" ["-c", body]

-- | How a run read back ended.
exitOf :: (ExitCode, String, String) -> ExitCode
exitOf (code, _, _) = code

-- | Close the input a start made a pipe for, read its output to the end,
-- and wait for it.
outputOf :: Started -> IO (ExitCode, String)
outputOf (input, output, _, process) = do
  for_ input hClose
  listed <- maybe (pure "") hGetContents' output
  code <- Proc.waitForProcess process
  pure (code, listed)

-- | What a run whose standard output went to a file came to.
data IntoFile = IntoFile
  { fileExit :: !ExitCode,
    fileText :: !String,
    fileErrors :: !String,
    handleClosed :: !Bool
  }
  deriving (Eq, Show)

-- | Start a program with its standard output on a new file at the path
-- given, through the start given, and say how it ended, what the file
-- holds, what it wrote on the error pipe its start made, and whether the
-- start closed the file's handle.
intoFile :: FilePath -> (Handle -> IO Started) -> IO IntoFile
intoFile path start = do
  handle <- openFile path WriteMode
  (_, _, errorEnd, process) <- start handle
  closed <- hIsClosed handle
  errors <- maybe (pure "") hGetContents' errorEnd
  code <- Proc.waitForProcess process
  hClose handle
  written <- readFile' path
  pure (IntoFile code written errors closed)

-- | The error a start raised, as it is shown, if it raised one.
failureOf :: IO a -> IO (Maybe String)
failureOf run = either Just (const Nothing) <$> outcomeOf run

-- | What a start came to: the error it raised, as it is shown, or what it
-- answered.
outcomeOf :: IO a -> IO (Either String a)
outcomeOf run = first (\(failure :: IOException) -> show failure) <$> try run

-- | A specification the process library starts with its fork, which
-- closes the descriptors past the standard ones, as the start here stands
-- in for.
closingDescriptors :: Proc.CreateProcess -> Proc.CreateProcess
closingDescriptors spec = spec {Proc.close_fds = True}

-- | Run an action with @PATH@ unset, and put it back afterwards.
withoutPath :: IO a -> IO a
withoutPath action = bracket (lookupEnv "PATH") (traverse_ (setEnv "PATH")) (const (unsetEnv "PATH" *> action))

-- | The descriptors the counting child holds.
heldDescriptors :: Int
heldDescriptors = 16

-- | Tops of the range a child would close by number: the soft limit a
-- macOS process usually starts with, and one a macOS shell can have.
smallTop, largeTop :: Int
smallTop = 256
largeTop = 1048576

-- | Whether the counting child refuses itself close_range first, which
-- only Linux can.
data CloseRange = CloseRangeAllowed | CloseRangeRefused

-- | The calls a forked child makes to close the given number of
-- descriptors it holds, given the top of the range it would close by
-- number, and how many it left open; 'Nothing' where close_range was to
-- be refused and the kernel takes no filter.
closeCalls :: Int -> Int -> CloseRange -> IO (Either IOException (Maybe (Int, Int)))
closeCalls held top refusal = try $ alloca $ \callsPtr -> alloca $ \openPtr -> do
  answer <- c_nova_test_close_calls (fromIntegral held) (fromIntegral top) refused callsPtr openPtr
  case answer of
    1 -> do
      calls <- peek callsPtr
      left <- peek openPtr
      pure (Just (fromIntegral calls, fromIntegral left))
    0 -> pure Nothing
    _ -> ioError (userError "the counting child failed")
  where
    refused = case refusal of
      CloseRangeAllowed -> 0
      CloseRangeRefused -> 1

foreign import ccall safe "nova_test_close_calls"
  c_nova_test_close_calls :: CInt -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO CInt

-- | Start ls on @\/dev\/fd@ as Nix.Process starts a program, writing its
-- listing to the file named, from a child of this process that refuses
-- itself close_range and holds descriptors past its soft limit on open
-- files: 1 once ls has listed, 0 where there is nothing to test, -1 where
-- it failed ("close_range_refused.c").
foreign import ccall safe "nova_test_program_list_without_close_range"
  c_nova_test_program_list_without_close_range :: CString -> IO CInt
