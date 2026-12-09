{-# LANGUAGE CPP #-}

-- | The console a run of nova-nix writes to.
--
-- nova-nix writes its text as UTF-8.  A Windows console shows the bytes a
-- program writes in its output code page, by default a legacy one such as
-- 437, which shows each byte of the UTF-8 of a character past ASCII as a
-- character of its own: the empty-set sign profile history prints comes
-- out as three other characters.  For as long as a run that writes to a
-- console lasts, 'withUtf8Console' sets that console's output code page
-- to UTF-8, and sets the old one back when the run ends.  On other
-- systems a terminal takes the bytes as they are, and nothing changes.
module Nix.Cli.Console
  ( CodePage (..),
    utf8CodePage,
    OutputTarget (..),
    codePageToRestore,
    withUtf8Console,
  )
where

import Data.Word (Word32)
#if defined(mingw32_HOST_OS)
import Control.Exception (bracket_, finally)
import Control.Monad (when)
import Data.Bool (bool)
import System.IO (hFlush, hIsTerminalDevice, stderr, stdout)
import System.Win32.Console (getConsoleOutputCP, setConsoleOutputCP)
#endif

-- ---------------------------------------------------------------------------
-- The switch
-- ---------------------------------------------------------------------------

-- | A Windows code page, as GetConsoleOutputCP and SetConsoleOutputCP
-- number one.
newtype CodePage = CodePage Word32
  deriving (Eq, Show)

-- | UTF-8's code page, CP_UTF8.
utf8CodePage :: CodePage
utf8CodePage = CodePage 65001

-- | Where a run's text goes: to a console, which shows the bytes in its
-- output code page, or elsewhere, such as a file or a pipe, which keeps
-- the bytes as they are.
data OutputTarget = ConsoleOutput | OtherOutput
  deriving (Eq, Show)

-- | The output code page to set back when a run ends, for a run that
-- sets its console's to UTF-8: the console's own, when the run writes to
-- a console whose code page is another.  GetConsoleOutputCP answers 0 in
-- a process with no console, which has no code page to set.
codePageToRestore :: OutputTarget -> CodePage -> Maybe CodePage
codePageToRestore OtherOutput _ = Nothing
codePageToRestore ConsoleOutput current
  | current == noConsole || current == utf8CodePage = Nothing
  | otherwise = Just current
  where
    noConsole = CodePage 0

-- | Run an action with the console's output code page set to UTF-8, when
-- stdout or stderr is a console whose code page is another, and set the
-- old one back when the action ends, however it ends.  What is left in
-- stdout's buffer is written first, while the console still shows UTF-8:
-- GHC flushes it only after @main@ returns.
withUtf8Console :: IO a -> IO a
#if defined(mingw32_HOST_OS)
withUtf8Console action = do
  stdoutConsole <- hIsTerminalDevice stdout
  stderrConsole <- hIsTerminalDevice stderr
  current <- CodePage <$> getConsoleOutputCP
  let target = bool OtherOutput ConsoleOutput (stdoutConsole || stderrConsole)
      setTo (CodePage page) = setConsoleOutputCP page
      flushConsole = when stdoutConsole (hFlush stdout)
  case codePageToRestore target current of
    Nothing -> action
    Just previous -> bracket_ (setTo utf8CodePage) (flushConsole `finally` setTo previous) action
#else
withUtf8Console = id
#endif
