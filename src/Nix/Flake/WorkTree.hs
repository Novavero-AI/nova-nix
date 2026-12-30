{-# LANGUAGE LambdaCase #-}

-- | Git in a work tree of the user's, for what a command writes there: a lock
-- file, or the files of a new flake.
--
-- What is written to a repository goes to the one at the path and to no
-- other, whatever this process was started by, and a file is named to Git by
-- a path that it reads neither as an option nor as a pattern.
module Nix.Flake.WorkTree
  ( GitRunner,
    gitAt,
    gitSaid,
    gitFailed,
    gitResult,
    literally,
    pathArgument,
  )
where

import Control.Monad (unless, (>=>))
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Builder (BuilderEnding (..), endingOfStatus, endingText, hostStatusReading)
import Nix.Eval (repositoryVariables)
import Nix.Eval.IO (foldHostProgram)
import Nix.Eval.SourceError (failureReason)
import Nix.Eval.Types (ErrorStream (..), InputStream (..), ProgramResult (..), ProgramRun (..))
import Nix.HostPath (hostPathBytes, hostPathFromBytes, hostPathText)
import System.Directory.OsPath (canonicalizePath)
import System.Environment (lookupEnv)
import System.IO.Error (tryIOError)
import System.OsPath (OsPath, (</>))
import qualified System.OsPath as OsPath

-- | Run Git in a work tree with the arguments and the standard input given,
-- or say why it did not run to its end.  What it reports goes to this
-- process's standard error.
type GitRunner m = [Text] -> InputStream -> m (Either Text (ProgramResult ByteString))

-- | What Git writes, given nothing to read, where its status is no failure.
gitSaid :: (Monad m) => GitRunner m -> [Text] -> ExceptT Text m ByteString
gitSaid run arguments = do
  result <- ExceptT (run arguments (WrittenInput ""))
  unless (resultStatus result == 0) $ throwError (gitFailed (resultStatus result))
  pure (resultOutput result)

-- | The refusal of a status of Git's, which has said itself why it failed.
gitFailed :: Int -> Text
gitFailed status = "program \"git\" failed with exit code " <> T.pack (show status)

-- | The file at a path from the top of a work tree, as an argument of a
-- command that reads patterns.  An option of Git's that turns patterns off
-- would do so for every Git that a hook of the repository runs, too.
literally :: Text -> Text
literally = (":(literal)" <>)

-- | A path as an argument of a program, refused where it cannot be one.
pathArgument :: OsPath -> Either Text Text
pathArgument path =
  maybe (Left ("the path '" <> hostPathText path <> "' is not valid UTF-8")) Right (hostPathBytes path >>= either (const Nothing) Just . TE.decodeUtf8')

-- | Git in the work tree at a path, once it has said that a repository is
-- there and has one.
--
-- It finds the repository from there itself, since it refuses one of another
-- user only then, and starts no file system monitor that the repository
-- names.
gitAt :: OsPath -> IO (Either Text (GitRunner IO))
gitAt directory = runExceptT $ do
  shown <- liftEither (pathArgument directory)
  let outside = runIn shown (repositoryVariables ++ pathspecVariables)
  -- Where there is none, Git would work in the one a directory further up is
  -- in, from whose top it answers once it has found that one: so this is the
  -- first question.
  found <- gitSaid outside ["rev-parse", "--resolve-git-dir", ".git", "--is-inside-work-tree"]
  unless ("\ntrue\n" `BS.isSuffixOf` found) $ throwError ("the Git repository '" <> shown <> "' has no work tree")
  own <- lift (lookupEnv (T.unpack indexVariable)) >>= maybe (pure False) (lift . OsPath.encodeFS >=> isOwnIndex outside)
  pure (if own then runIn shown (filter (/= indexVariable) (repositoryVariables ++ pathspecVariables)) else outside)
  where
    -- Git tells a hook the index its commit is made of.  A hook of this
    -- repository has files made known there, and one of another says nothing
    -- about this one.
    isOwnIndex run index = do
      repository <- gitSaid run ["rev-parse", "--absolute-git-dir"]
      lift $ case BS.stripSuffix "\n" repository >>= hostPathFromBytes of
        Nothing -> pure False
        Just repositoryPath -> (==) <$> canonicalizePath (directory </> OsPath.takeDirectory index) <*> canonicalizePath repositoryPath

-- | Run Git at a path, without some of the variables of this process.
runIn :: Text -> [Text] -> GitRunner IO
runIn directory without arguments input =
  gitResult
    ProgramRun
      { runName = "git",
        runArguments = ["-C", directory, "-c", "core.fsmonitor="] ++ arguments,
        runWithout = without,
        runWith = [],
        runInput = input,
        runErrors = InheritedErrors
      }

-- | Run Git as a run says, to its status and what it wrote on its standard
-- output, or to why it came to none.
gitResult :: ProgramRun -> IO (Either Text (ProgramResult ByteString))
gitResult git =
  tryIOError (foldHostProgram git BS.empty (<>)) >>= \case
    Left failure -> pure (Left ("executing \"git\": " <> failureReason failure))
    Right result -> case endingOfStatus hostStatusReading (resultStatus result) of
      ExitedWith _ -> pure (Right result)
      signalled@(SignalledBy _) -> Left . ("program \"git\" " <>) <$> endingText hostStatusReading signalled

-- | The variable that names the index Git works on.
indexVariable :: Text
indexVariable = "GIT_INDEX_FILE"

-- | The variables that say how Git reads the paths it is given.
pathspecVariables :: [Text]
pathspecVariables = ["GIT_LITERAL_PATHSPECS", "GIT_GLOB_PATHSPECS", "GIT_NOGLOB_PATHSPECS", "GIT_ICASE_PATHSPECS"]
