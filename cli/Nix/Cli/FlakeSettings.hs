{-# LANGUAGE TupleSections #-}

-- | The settings a flake asks for, its @nixConfig@, brought to the user:
-- which of them a command uses, asked where the user has not said, and the
-- answers the user has kept.  What becomes of each is decided in
-- "Nix.Flake.Settings".
module Nix.Cli.FlakeSettings
  ( Question,
    terminalQuestion,
    takenSettings,
    settledConfig,
  )
where

import Control.Exception (IOException, try)
import Control.Monad (filterM, unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.Bifunctor (bimap)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Nix.Config (AssignedSettings, NixConfig, applyWithWarnings, assignedSettings)
import Nix.DataHome (dataDirectory, readDataHome, shownInDataDirectory)
import Nix.Environment (readOnce)
import Nix.ErrorText (escapedControls, ioFailureMessage)
import Nix.FileWrite (replaceFile)
import Nix.Flake.File (ConfigSetting)
import Nix.Flake.Settings (AcceptSettings, AskedSetting, Asker, SettingRule (..), TrustedSettings, allowQuestion, ignoredWarning, neverUsedWarning, noTrustedSettings, readTrustedSettings, rememberAnswer, rememberQuestion, rememberedAnswer, renderTrustedSettings, savedNotice, saysYes, settingAssignments, settingRule)
import Nix.HostPath (asciiPath)
import Nix.Logger (Logger, logMessage, logWarning)
import System.Directory (canonicalizePath, createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import System.IO (hFlush, hIsTerminalDevice, isEOF, stderr, stdin)
import System.IO.Error (isDoesNotExistError)
import System.OsPath (OsPath)
import qualified System.OsPath as OP

-- ---------------------------------------------------------------------------
-- Asking
-- ---------------------------------------------------------------------------

-- | Puts a question to the user, and says whether the answer is yes.
type Question = Text -> IO Bool

-- | The user at the terminal, when both standard input and standard error are
-- one.  An input that ends answers a question with no.
terminalQuestion :: IO (Maybe Question)
terminalQuestion = do
  terminal <- (&&) <$> hIsTerminalDevice stdin <*> hIsTerminalDevice stderr
  pure (if terminal then Just ask else Nothing)
  where
    ask question = do
      TIO.hPutStr stderr (question <> " ")
      hFlush stderr
      ended <- isEOF
      if ended then pure False else saysYes . TE.decodeUtf8Lenient <$> BC.hGetLine stdin

-- | The settings a command uses of those a flake asks for, or why the user's
-- answers cannot be read or kept.  One that is not used is warned of.  With
-- no one to ask, a setting the user has not answered for is not used.  The
-- user's home, below which the answers may be, is the action that finds it,
-- and like the answers it is asked for only where one is needed.
takenSettings :: Logger -> Maybe Question -> IO (Either Text OsPath) -> Asker -> AcceptSettings -> [AskedSetting] -> IO (Either Text [AskedSetting])
takenSettings logger question home asker accept asked = do
  answers <- readOnce (runExceptT (findAnswers home))
  runExceptT (filterM (used (ExceptT answers)) asked)
  where
    used answers setting = case settingRule accept setting of
      UsedUnasked -> pure True
      NeverUsed -> False <$ lift (logWarning logger (neverUsedWarning asker setting))
      UserSays -> do
        kept <- answers
        taken <- case rememberedAnswer (anKept kept) setting of
          Just answer -> answer <$ lift (logMessage logger (savedNotice (anShown kept) setting))
          Nothing -> maybe (pure False) (askedOf asker kept setting) question
        taken <$ unless taken (lift (logWarning logger (ignoredWarning asker setting)))

-- | The configuration a command goes on with, given the settings of a flake
-- that the user takes, as they are used: they are set over what the command
-- line set, as upstream sets them.  Beside it are the names of what they set,
-- which a daemon is told of, and what they are warned of.  What is said of a
-- setting has the flake's own text in it, so no control character of that is
-- left as it is.
settledConfig :: NixConfig -> Map Text ConfigSetting -> ([Text], Either Text (NixConfig, AssignedSettings))
settledConfig config settings = bimap (map escapedControls) (bimap escapedControls (,assignedSettings assignments)) (applyWithWarnings config assignments)
  where
    assignments = settingAssignments settings

-- | Ask the user whether a setting is used, and whether to keep the answer.
askedOf :: Asker -> Answers -> AskedSetting -> Question -> ExceptT Text IO Bool
askedOf asker answers setting ask = do
  allowed <- lift (ask (allowQuestion asker setting))
  when (isJust (rememberAnswer setting allowed noTrustedSettings)) $ do
    keep <- lift (ask (rememberQuestion allowed))
    when keep (keepAnswer answers setting allowed)
  pure allowed

-- ---------------------------------------------------------------------------
-- The answers the user has kept
-- ---------------------------------------------------------------------------

-- | The answers, the file they are in, and what messages call it.
data Answers = Answers
  { anKept :: !TrustedSettings,
    anFile :: !FilePath,
    anShown :: !Text
  }

findAnswers :: IO (Either Text OsPath) -> ExceptT Text IO Answers
findAnswers home = do
  directory <- ExceptT (readDataHome home)
  file <- lift (OP.decodeFS (dataDirectory directory OP.</> trustedSettingsFile))
  let shown = shownInDataDirectory directory trustedSettingsFile
  kept <- readAnswers file shown
  pure (Answers kept file shown)

trustedSettingsFile :: OsPath
trustedSettingsFile = asciiPath "trusted-settings.json"

-- | The answers in a file, given with what messages call it, none where
-- there is no file.  One that cannot be read fails the command: it may say
-- that a value is not trusted, and a new answer would be written over it.
readAnswers :: FilePath -> Text -> ExceptT Text IO TrustedSettings
readAnswers file shown = lift (try (BS.readFile file)) >>= either unread (either malformed pure . readTrustedSettings)
  where
    unread :: IOException -> ExceptT Text IO TrustedSettings
    unread failure
      | isDoesNotExistError failure = pure noTrustedSettings
      | otherwise = throwError ("cannot read the trusted settings: " <> ioFailureMessage failure)
    malformed :: Text -> ExceptT Text IO TrustedSettings
    malformed why = throwError ("cannot read the trusted settings in " <> shown <> ": " <> why)

-- | Keep an answer, beside those that are in the file by now.  Where the
-- file is a link, the file it leads to is written.
keepAnswer :: Answers -> AskedSetting -> Bool -> ExceptT Text IO ()
keepAnswer answers setting allowed = do
  kept <- readAnswers (anFile answers) (anShown answers)
  for_ (rememberAnswer setting allowed kept) $ \updated -> do
    file <- lift $ do
      createDirectoryIfMissing True (takeDirectory (anFile answers))
      canonicalizePath (anFile answers)
    replaceFile file (renderTrustedSettings updated)
