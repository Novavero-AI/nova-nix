{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TupleSections #-}

-- | Writing the lock file of a flake: where it goes on this machine, and
-- what a plan for it comes to there ("Nix.Flake.Lock.Plan").
--
-- A flake in a Git work tree is what Git tracks of it, so a lock file that is
-- written there is made known to Git, and committed where that was asked for.
module Nix.Flake.Lock.Write
  ( -- * Where a lock file goes
    lockPlace,
    inStoreDirectory,

    -- * Writing one
    LockWriter (..),
    carryOut,
    hostLockWriter,
  )
where

import Control.Exception (bracket)
import Control.Monad (guard, unless, (>=>))
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (for_, traverse_)
import Data.Functor (void)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Eval.SourceError (failureReason, openingFileMessage)
import Nix.Eval.TreePath (treeDirectory, treePathNames)
import Nix.Eval.Types (InputStream (..), ProgramResult (..))
import Nix.Fetch.Attrs (strAttr)
import Nix.Fetch.Input (Input (..), InputContext (..), Scheme (..), inputRelativePath)
import Nix.Fetch.Url (Leniency (..), ParsedUrl (..), gitUrlPath, parseUrl, runChecked)
import Nix.FileWrite (replaceFile)
import Nix.Flake.Lock (LockFile, lockFileName, renderLockFile)
import Nix.Flake.Lock.Plan (LockPlace (..), LockPlan (..), LockPresence (..), LockTree (..))
import Nix.Flake.Ref (FlakeRef (..))
import Nix.Flake.WorkTree (GitRunner, gitAt, gitFailed, gitSaid, literally, pathArgument)
import Nix.HostPath (asciiPath, hostPathFromBytes, hostPathText)
import Nix.Store.Path (StoreDir (..), defaultStoreDir, platformStoreDir)
import System.Directory (getTemporaryDirectory, makeAbsolute, removeFile)
import System.Directory.OsPath (canonicalizePath, pathIsSymbolicLink)
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (isDoesNotExistError, tryIOError)
import System.OsPath (OsPath, (</>))
import qualified System.OsPath as OsPath

-- ---------------------------------------------------------------------------
-- Where a lock file goes
-- ---------------------------------------------------------------------------

-- | The place of the lock file of the flake a reference names, given whether
-- something is at a path, and whether a directory is in the store
-- ('inStoreDirectory').  Only a flake on this machine has one: at an absolute
-- path, or in a Git repository that has files checked out, where the lock file
-- goes to those whichever branch or commit the reference names.  One in the
-- store has none, since what is there is not to change, though root could write
-- to it.
lockPlace :: (Monad m) => (OsPath -> m Bool) -> (OsPath -> m Bool) -> InputContext -> FlakeRef -> m (Maybe LockPlace)
lockPlace isThere isStored ctx ref = case (,) <$> treeOnDisk ctx (flakeInput ref) <*> subdirectory of
  Nothing -> pure Nothing
  Just ((directory, tree), names) -> do
    stored <- isStored directory
    writable <- case tree of
      _ | stored -> pure False
      PlainTree -> pure True
      GitWorkTree _ -> isThere (directory </> asciiPath ".git")
    let inTree = T.intercalate "/" (names ++ [lockFileName])
        place path held = LockPlace path tree inTree (if held then LockIsThere else LockIsMissing)
    if writable
      then traverse (\relative -> place (directory </> relative) <$> isThere (directory </> relative)) (hostPathFromBytes (TE.encodeUtf8 inTree))
      else pure Nothing
  where
    -- As a flake's directory is found where it is read.
    subdirectory = do
      named <- either (const Nothing) Just (TE.decodeUtf8' (flakeSubdir ref))
      either (const Nothing) (Just . treePathNames) (treeDirectory (icPathRules ctx) named)

-- | The directory of an input's tree, for one that is on this machine.
treeOnDisk :: InputContext -> Input -> Maybe (OsPath, LockTree)
treeOnDisk ctx input = case inputScheme input of
  Just SchemePath | isNothing (inputRelativePath ctx input) -> (,PlainTree) <$> (hostPathFromBytes =<< accepted (strAttr "path" (inputAttrs input)))
  Just SchemeGit -> do
    url <- accepted (strAttr "url" (inputAttrs input) >>= parseUrl Strict)
    guard (urlScheme url == "file")
    directory <- hostPathFromBytes =<< accepted (gitUrlPath (icPathRules ctx) (urlPath url))
    pure (directory, GitWorkTree directory)
  _ -> Nothing
  where
    accepted = either (const Nothing) Just . fst . runChecked

-- | Whether a directory is the store's, or is in it, once every link on the way
-- is followed.  A path in the store may be spelled with the store's own
-- directory, or with the one that a store has by default, which may be there
-- too as another store.
inStoreDirectory :: StoreDir -> OsPath -> IO Bool
inStoreDirectory storeDir directory = do
  resolved <- canonicalizePath directory
  stores <- traverse ((OsPath.encodeFS . unStoreDir) >=> canonicalizePath) [storeDir, platformStoreDir, defaultStoreDir]
  pure (or (OsPath.equalFilePath <$> stores <*> upwards resolved))
  where
    upwards path = path : if parent == path then [] else upwards parent
      where
        parent = OsPath.takeDirectory path

-- ---------------------------------------------------------------------------
-- Writing one
-- ---------------------------------------------------------------------------

-- | What carrying out a plan takes from outside.  What fails says why.
data LockWriter m = LockWriter
  { lwWarn :: !(Text -> m ()),
    -- | Put the bytes in the place of a flake's lock file, all of them or
    -- none.
    lwReplace :: !(LockPlace -> ByteString -> m (Either Text ())),
    -- | Write the bytes to a file the user names, in place, since it may be
    -- a link or a device.
    lwFile :: !(OsPath -> ByteString -> m (Either Text ())),
    -- | How Git is run in the work tree at a path, once it has said that it
    -- can work there.
    lwGit :: !(OsPath -> m (Either Text (GitRunner m))),
    -- | An action with the path of a file that holds the bytes, which nobody
    -- else can read and which is gone afterwards.
    lwMessage :: !(forall a. ByteString -> (Text -> m (Either Text a)) -> m (Either Text a))
  }

-- | Do with a lock file what a plan says, or give the reason it cannot be
-- done.
--
-- What Git makes of the file is asked before anything is written.  Where it
-- fails after that, as a commit does that a hook refuses, the lock file stays
-- written: it is right, and what is left to do is Git's.
carryOut :: (Monad m) => LockWriter m -> LockFile -> LockPlan -> m (Either Text ())
carryOut writer lock plan = runExceptT $ case plan of
  LeaveLock -> pure ()
  UseChanged warning -> lift (lwWarn writer warning)
  UseUnlocked warning -> lift (for_ warning (lwWarn writer))
  WriteOutput path -> rendered >>= ExceptT . lwFile writer path
  WriteLock place warning message -> do
    bytes <- rendered
    finish <- case lpTree place of
      PlainTree -> pure (pure ())
      GitWorkTree directory -> ExceptT (lwGit writer directory) >>= \git -> trackLock writer git (lpInTree place) message
    lift (lwWarn writer warning)
    ExceptT (lwReplace writer place bytes)
    finish
  where
    rendered = liftEither (renderLockFile lock)

-- | Ask Git what it makes of a file of a work tree, and give what is left to
-- do there once the file is written: it is made known to Git, so that a flake
-- there has it, and committed alone where there is a message.  One that Git
-- is told to ignore is left at that, whatever was asked for.
--
-- One that Git tracks is known already.  To make a file known that is in
-- conflict would end the conflict with no lock file at all.
trackLock :: (Monad m) => LockWriter m -> GitRunner m -> Text -> Maybe ByteString -> ExceptT Text m (ExceptT Text m ())
trackLock writer git file message = do
  tracked <- not . BS.null <$> gitSaid git ["ls-files", "--stage", "--", literally file]
  passedOver <- if tracked then pure False else ignored
  -- Git refuses to add what is in a submodule, or behind a link.  It is asked
  -- with every option it is to be told with, as without one of them it reads a
  -- file that is there, and may refuse that one.
  unless (tracked || passedOver) . void $ gitSaid git ["add", "--dry-run", "--intent-to-add", "--ignore-missing", "--", literally file]
  pure . unless passedOver $ do
    unless tracked . void $ gitSaid git ["add", "--intent-to-add", "--", literally file]
    commit
  where
    -- This one reads no pattern where it does not look at the index, and
    -- refuses to be told of one.
    ignored = do
      status <- resultStatus <$> ExceptT (git ["check-ignore", "--no-index", "--quiet", "--", "./" <> file] (WrittenInput ""))
      if status > 1 then throwError (gitFailed status) else pure (status == 0)
    -- A program that signs the commit may ask for a passphrase, so Git keeps
    -- this process's standard input and reads the message from a file.
    commit = for_ message $ \text -> do
      status <- ExceptT . lwMessage writer text $ \from ->
        fmap resultStatus <$> git ["commit", "--file=" <> from, "--", literally file] InheritedInput
      unless (status == 0) $ throwError (gitFailed status)

-- ---------------------------------------------------------------------------
-- On this machine
-- ---------------------------------------------------------------------------

-- | What writes on this machine, given how to warn.  What Git reports goes to
-- this process's standard error.
hostLockWriter :: (Text -> IO ()) -> LockWriter IO
hostLockWriter showWarning =
  LockWriter
    { lwWarn = showWarning,
      lwReplace = \place bytes -> do
        link <- linkInTree place
        path <- OsPath.decodeFS (lpPath place)
        maybe (runExceptT (replaceFile path bytes)) (pure . Left) link,
      lwFile = \path bytes ->
        first (openingFileMessage (hostPathText path)) <$> tryIOError (OsPath.decodeFS path >>= (`BS.writeFile` bytes)),
      lwGit = gitAt,
      lwMessage = withMessage
    }

-- | An action with the path of a file of this user's alone that holds a
-- message.
withMessage :: ByteString -> (Text -> IO (Either Text a)) -> IO (Either Text a)
withMessage message use = bracket (tryIOError made) (traverse_ discarded) $ \case
  Left failure -> pure (Left (unwritten failure))
  Right (path, handle) ->
    tryIOError (BS.hPut handle message >> hClose handle >> OsPath.encodeFS path) >>= \case
      Left failure -> pure (Left (unwritten failure))
      Right file -> either (pure . Left) use (pathArgument file)
  where
    -- Git reads a relative path from the work tree.
    made = getTemporaryDirectory >>= makeAbsolute >>= (`openBinaryTempFile` "nova-nix-message")
    discarded (path, handle) = tryIOError (hClose handle) >> tryIOError (removeFile path)
    unwritten failure = "writing the message of a commit to a temporary file: " <> failureReason failure

-- | The refusal of a lock file that is a link, or that a directory of its
-- tree that is one leads to, as one is refused where it is read.  It is not
-- read where Git does not track it, nor where another is given in its place.
linkInTree :: LockPlace -> IO (Maybe Text)
linkInTree place = go (reverse (zip refusals (iterate OsPath.takeDirectory (lpPath place))))
  where
    -- The file, and each directory of the tree above it.
    refusals = "' is a symlink" : map (const "' (or its ancestor) is a symlink") (drop 1 (T.splitOn "/" (lpInTree place)))
    go [] = pure Nothing
    go ((refusal, path) : below) = do
      link <- tryIOError (pathIsSymbolicLink path)
      case link of
        Right True -> pure (Just ("path '" <> hostPathText path <> refusal))
        Right False -> go below
        Left failure
          | isDoesNotExistError failure -> pure Nothing
          | otherwise -> pure (Just (openingFileMessage (hostPathText path) failure))
