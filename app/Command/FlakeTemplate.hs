{-# LANGUAGE LambdaCase #-}

-- | @flake init@ and @flake new@: the files of a flake's template made in a
-- directory ("Nix.Flake.Template").
module Command.FlakeTemplate
  ( makeFromTemplate,
    TemplateTarget (..),
  )
where

import Command.Locking (lockFlakeWith, readLockFlags)
import Command.NamedFlake (NamedFlake (..), openNamedFlake, readNamedFlake, settleFlake)
import Command.Session (CommandStore, addMade, bytesHostPath, cliLogger, commandLineBytes, commandStoreDir, evalOrExit, failError, withCliSession, withReadWriteSession)
import Command.Target (flakeOutputs)
import Control.Monad ((>=>))
import Control.Monad.Except (ExceptT, runExceptT)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.Cli.Args (CliOpts)
import Nix.Cli.Locking (LockFlag (..), Locker (..))
import Nix.Config (NixConfig)
import Nix.ErrorText (escapedControls)
import Nix.Eval (MonadEval (..), coerceToPath, currentSystemStr, force)
import Nix.Eval.CRegion (Regions (..))
import Nix.Eval.IO (sourceTree)
import Nix.Flake.Attribute (Wanted (..), attributeCandidates, findAttribute)
import Nix.Flake.Directory (FlakeSearch (..))
import Nix.Flake.Installable (lookUpOutput)
import Nix.Flake.Place (Place (..), attributeAt, requiredAt, stringAt)
import Nix.Flake.Template (carryOut, checkTemplate, conflictRefusal, planTemplate, welcomeLines, writtenPaths)
import Nix.Flake.Template.Host (hostLooking, hostWriting)
import Nix.Flake.WorkTree (gitAt, trackFiles)
import Nix.HostPath (absolutePath, asciiPath)
import Nix.Logger (Level (..), logTextAt, logWarning)
import Nix.Store.CaseSensitive (nearestCaseSensitivity)
import Nix.Store.EntryName (hostNameRules)
import Nix.Substituter (OpeningScope)
import NovaCache.NAR (NarEntry (..))
import System.Directory (getCurrentDirectory)
import qualified System.Directory.OsPath as OsDir
import System.OsPath (OsPath, (</>))

-- | Where a template is put.
data TemplateTarget
  = -- | In the working directory.
    WorkingDirectory
  | -- | In a directory, which is made if it is not there.
    NewDirectory !FilePath

-- | Make the files of a template, which a reference names, in a directory,
-- under the settings its flake asks for that the user takes.
--
-- What can be asked is asked before anything is written: the template, its
-- names, and Git where the directory is a repository's.  Git may still refuse
-- what it said it takes, as it does a link named @.gitmodules@, which its dry
-- run passes.  The flake the template is from is no part of what is made, so
-- its lock file is not written.
makeFromTemplate :: NixConfig -> CliOpts -> IO CommandStore -> OpeningScope -> FilePath -> TemplateTarget -> Maybe String -> IO ()
makeFromTemplate configured opts chosenStore openings dataDir target given = do
  (reference, fragment) <- commandLineBytes "--template" (fromMaybe defaultTemplate given) >>= readNamedFlake configured SearchUp
  attribute <- either (const (failError "the attribute after the '#' is not valid UTF-8")) pure (TE.decodeUtf8' fragment)
  destination <- destinationOf target
  options <- readLockFlags configured UsesFlake [NoWriteLockFile]
  chosen <- chosenStore
  cwd <- getCurrentDirectory
  (config, store, named) <- settleFlake configured opts chosen openings dataDir reference
  -- A template may be in what the store holds of a string, which takes a
  -- session that writes there, and that adds the trees it fetched once told.
  (origin, tree, welcome) <- withReadWriteSession config opts store openings $ \session ->
    withCliSession opts config (commandStoreDir store) session dataDir cwd RegionsCollect $ \st -> do
      made <- evalOrExit st $ do
        callable <- openNamedFlake named >>= lockFlakeWith config options named
        outputs <- flakeOutputs named callable
        (names, cell) <- findAttribute (lookUpOutput outputs) (nfShown named) (templateCandidates attribute) >>= either throwEvalError pure
        let place = Place (reverse names) cell
        Place _ path <- requiredAt "path" place
        origin <- force path >>= coerceToPath
        (,,) origin <$> sourceTree origin <*> (attributeAt "welcomeText" place >>= traverse stringAt)
      made <$ addMade session st
  entries <- case tree of
    NarDirectory entries -> pure entries
    NarSymlink _ -> failError ("path '" <> escapedControls origin <> "' is a symlink")
    NarRegular _ _ -> failError ("path '" <> escapedControls origin <> "' is not a directory")
  template <- nearestCaseSensitivity destination >>= \sensitivity -> either failError pure (checkTemplate hostNameRules sensitivity entries)
  OsDir.createDirectoryIfMissing True destination
  putTemplate destination origin template welcome
  where
    templateCandidates :: Text -> NonEmpty Text
    templateCandidates = attributeCandidates WantedTemplate currentSystemStr
    putTemplate destination origin template welcome = do
      logger <- cliLogger
      let sayLine = \case
            LevelWarn -> logWarning logger
            level -> logTextAt logger level
      steps <- planTemplate hostLooking destination origin template
      repository <- OsDir.doesPathExist (destination </> asciiPath ".git")
      let written = writtenPaths steps
      track <-
        if repository && not (null written)
          then gitAt destination >>= either failError (settled . (\git -> trackFiles hostNameRules git written))
          else pure (const (pure ()))
      (done, failure) <- carryOut (hostWriting sayLine) steps
      -- Git is told of what was written before a failure, too: another run
      -- finds it there and tells nothing of it.
      told <- runExceptT (track (writtenPaths done))
      traverse_ failError failure
      either failError pure told
      traverse_ (traverse_ (sayLine LevelNotice) . welcomeLines) (welcome :: Maybe ByteString)
      traverse_ failError (conflictRefusal steps)

-- | What Git comes to, or the end of the command where it refuses.
settled :: ExceptT Text IO a -> IO a
settled = runExceptT >=> either failError pure

-- | The reference of the template that is used where none is given.
defaultTemplate :: String
defaultTemplate = "templates"

-- | The directory a template goes to, as an absolute path.
destinationOf :: TemplateTarget -> IO OsPath
destinationOf target = do
  here <- OsDir.getCurrentDirectory
  case target of
    WorkingDirectory -> pure here
    NewDirectory path -> absolutePath here <$> (commandLineBytes "the directory" path >>= bytesHostPath)
