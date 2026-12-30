{-# LANGUAGE LambdaCase #-}

-- | Flake references as a command reads them: against a directory, the one
-- the command runs in.
--
-- A path is then relative to that directory, and leads to the flake it is
-- in: its symlinks are followed, and the first directory from there up
-- that holds a @flake.nix@ is the flake's.  Where that directory is in a
-- Git or a Mercurial work tree the reference is to the work tree, the
-- flake's directory its subdirectory, so that the flake is what the
-- repository tracks and not whatever lies beside it.  A URL is taken as it
-- is written, but for a relative path in a @path:@ or a @git+file:@ one: a
-- reference written as a URL says which tree it means, so nothing is
-- searched for.
--
-- The file system is read through a function the reader is given
-- ('LookAt'), so the reading itself is pure.
module Nix.Flake.Directory
  ( -- * Looking at a path
    LookAt,
    PathLook (..),
    PathNode (..),
    PathKind (..),

    -- * Reading a reference
    FlakeSearch (..),
    Remark (..),
    parseFlakeRefIn,
  )
where

import Control.Monad (when)
import Control.Monad.Except (ExceptT, liftEither, runExceptT, throwError)
import Control.Monad.Trans (lift)
import Control.Monad.Writer.Strict (WriterT, runWriterT, tell)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (toUpper)
import Data.List (unsnoc)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Nix.Eval.CanonPath (driveDesignatorLength)
import Nix.Eval.Policy (PathRules (..), bytesComponents, isDriveBytes, joinUnder, lexicallyFrom, walkHostPath)
import Nix.Fetch.FileUrl (isNetworkPath)
import Nix.Fetch.Input (InputContext (..), TreeRequirement (..))
import Nix.Fetch.Url (Checked, ParsedUrl (..), bytesToTextLossy, emptyAuthority, isAbsoluteHostPath, pathToUrlPath, refuse, runChecked, urlPathToPath)
import Nix.Flake.Ref (FlakeRef, PathSpelling (..), RefSpelling (..), dirParam, flakeRefFromUrl, pathSpellingUrl, refSpelling)

-- ---------------------------------------------------------------------------
-- Looking at a path
-- ---------------------------------------------------------------------------

-- | A look at an absolute path, which follows no symlink at the path itself
-- but says that one is there, and its target.  On Windows some links have a
-- target that names no path, as a volume or a network share does, and the
-- walk through a path's links leaves them in place ("Nix.Eval.Policy").  Of
-- such a one the look says what the link opens, since nothing here follows
-- it.
type LookAt m = ByteString -> m PathLook

-- | What a look came to.  A reason is the system's own words for its error,
-- with no path.
data PathLook
  = PathThere !PathNode
  | -- | Nothing has that name, or the way to it leads through something that
    -- is no directory, and the reason the system gives.
    PathAbsent !Text
  | -- | The system does not say what is there, and its reason.
    PathUnread !Text
  deriving (Eq, Show)

-- | What is at a path.
data PathNode = PathNode
  { nodeKind :: !PathKind,
    -- | The file system it is on, a number each has to itself.
    nodeDevice :: !Integer
  }
  deriving (Eq, Show)

-- | What kind of thing is at a path, as far as a reference depends on it.
data PathKind
  = DirectoryPath
  | -- | A symlink that can be followed, and the target it holds.
    LinkPath !ByteString
  | OtherPath
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Reading a reference
-- ---------------------------------------------------------------------------

-- | Where the flake of a path is.
data FlakeSearch
  = -- | In the first directory from the path up that holds a @flake.nix@: the
    -- flake a command works on.
    SearchUp
  | -- | In the directory the path leads to, whatever it holds: the flake an
    -- input is overridden with.
    TakeAsGiven
  deriving (Eq, Show)

-- | What a reading says beside its result, each with no prefix.
data Remark
  = RemarkWarning !Text
  | RemarkNotice !Text
  deriving (Eq, Show)

-- | A reading, which may refuse the reference.  What it remarks outlives a
-- refusal, as each remark is made before a later step refuses.
type Reading m = ExceptT Text (WriterT [Remark] m)

-- | Read a flake reference and its fragment against a directory, given by
-- its absolute path.  The empty reference and one that is a fragment alone
-- are that directory.  The remarks are in the order they are made, before
-- any refusal.
parseFlakeRefIn :: (Monad m) => InputContext -> LookAt m -> FlakeSearch -> ByteString -> ByteString -> m (Either Text (FlakeRef, ByteString), [Remark])
parseFlakeRefIn ctx look search directory ref = runWriterT . runExceptT $ do
  url <-
    checked (onDrive rules ref *> refSpelling rules ref) >>= \case
      SpelledUrl url -> checked (rootedUrl rules directory url)
      SpelledPath spelled -> do
        given <- checked (absoluteUnder rules directory (spelledPath spelled)) >>= resolvedPath rules look >>= flakeDirectory rules look
        flakeDir <- case search of
          SearchUp -> enclosingFlake rules look given
          TakeAsGiven -> pure given
        enclosingRepository rules look flakeDir >>= \case
          Just found -> inRepository ref spelled found
          Nothing -> pure (pathSpellingUrl rules spelled {spelledPath = joinUnder rules flakeDir})
  checked (flakeRefFromUrl ctx RequireTree url)
  where
    rules = icPathRules ctx

-- | A checked step as one of a reading.
checked :: (Monad m) => Checked a -> Reading m a
checked step = do
  let (result, warnings) = runChecked step
  lift (tell (map RemarkWarning warnings))
  liftEither result

-- | A @path:@ or a @git+file:@ URL with a relative path made absolute
-- against a directory, no symlink followed, and any other URL as it is.
rootedUrl :: PathRules -> ByteString -> ParsedUrl -> Checked ParsedUrl
rootedUrl rules directory url
  | urlScheme url `elem` ["path", gitFileScheme] = do
      -- As the URL spells it, since the path made of the segments has one
      -- separator where the URL has two.
      onDrive rules (BC.intercalate "/" (urlPath url))
      path <- urlPathToPath rules (urlPath url)
      if isAbsoluteHostPath rules path
        then pure url
        else do
          absolute <- absoluteUnder rules directory path
          pure url {urlPath = pathToUrlPath rules (lexical absolute)}
  | otherwise = pure url
  where
    lexical = joinUnder rules . lexicallyFrom rules [] . bytesComponents

-- ---------------------------------------------------------------------------
-- From a path to its flake
-- ---------------------------------------------------------------------------

-- | The directory a resolved path names a flake by: itself, or for a
-- @flake.nix@ the one that holds it, with a warning.
flakeDirectory :: (Monad m) => PathRules -> LookAt m -> [ByteString] -> Reading m [ByteString]
flakeDirectory rules look path = do
  node <- nodeAt look (joinUnder rules path)
  case (nodeKind node, unsnoc path) of
    (DirectoryPath, _) -> pure path
    (_, Just (parent, name)) | name == flakeFileName -> do
      remark (RemarkWarning ("Path " <> shownPath rules path <> " should point at the directory containing the 'flake.nix' file, not the file itself. Pretending that you meant " <> shownPath rules parent))
      pure parent
    _ -> throwError ("path " <> shownPath rules path <> " is not a flake (because it's not a directory)")

-- | The first directory that holds a @flake.nix@, from the one given up.
-- The search ends at the top of a work tree, and where the next directory
-- is on another file system than the first.  That is asked only of a
-- directory with no @flake.nix@, so the one just past a mount point may
-- still be the flake's.
enclosingFlake :: (Monad m) => PathRules -> LookAt m -> [ByteString] -> Reading m [ByteString]
enclosingFlake rules look start =
  orElse start $ do
    remark (RemarkNotice ("path " <> shownPath rules start <> " does not contain a 'flake.nix', searching up"))
    device <- deviceOf start
    let past directory further = mayLeave device directory >> further
    case fst <$> directoriesUp rules start of
      [] -> noFlake
      _ : above -> past start (foldr (\directory -> orElse directory . past directory) noFlake above)
  where
    -- A directory where it holds a flake.nix, or else what is further on.
    orElse directory further = do
      found <- isThere look (joinUnder rules (directory ++ [flakeFileName]))
      if found then pure directory else further
    noFlake = throwError "could not find a flake.nix file"
    mayLeave device directory = do
      repository <- repositoryAt rules look directory
      when (isJust repository) $
        throwError ("path " <> shownPath rules directory <> " is not part of a flake (neither it nor its parent directories contain a 'flake.nix' file)")
      here <- deviceOf directory
      when (here /= device) $
        throwError ("unable to find a flake before encountering filesystem boundary at " <> shownPath rules directory)
    deviceOf directory = nodeDevice <$> nodeAt look (joinUnder rules directory)

-- | The nearest work tree a directory is in, as the URL of its repository,
-- and the names that lead from its top to the directory.
enclosingRepository :: (Monad m) => PathRules -> LookAt m -> [ByteString] -> Reading m (Maybe (ParsedUrl, [ByteString]))
enclosingRepository rules look = go . directoriesUp rules
  where
    go [] = pure Nothing
    go ((directory, below) : above) = repositoryAt rules look directory >>= maybe (go above) (\url -> pure (Just (url, below)))

-- | The repository whose work tree has its top at a directory, as the URL
-- it is fetched by.  A Git repository with part of its history says so in
-- the URL, since such a clone is refused where nothing says it is one.
repositoryAt :: (Monad m) => PathRules -> LookAt m -> [ByteString] -> Reading m (Maybe ParsedUrl)
repositoryAt rules look directory = do
  isGit <- holds [".git"]
  if isGit
    then Just . repositoryUrl gitFileScheme . shallowQuery <$> holds [".git", "shallow"]
    else do
      isMercurial <- holds [".hg"]
      pure (if isMercurial then Just (repositoryUrl "hg+file" Map.empty) else Nothing)
  where
    holds names = isThere look (joinUnder rules (directory ++ names))
    repositoryUrl scheme query = ParsedUrl scheme (Just emptyAuthority) (pathToUrlPath rules (joinUnder rules directory)) query BS.empty
    shallowQuery shallow = Map.fromList [("shallow", "1") | shallow]

-- | The URL of a flake in a repository: the repository's, with the
-- reference's own query and fragment and the flake's directory.  What the
-- repository's URL says of itself stands over the query.
inRepository :: (Monad m) => ByteString -> PathSpelling -> (ParsedUrl, [ByteString]) -> Reading m ParsedUrl
inRepository ref spelled (repository, below) = do
  when (not (null below) && Map.member dirParam (spelledQuery spelled)) $
    throwError ("flake URL '" <> bytesToTextLossy ref <> "' has an inconsistent 'dir' parameter")
  pure
    repository
      { urlQuery = Map.unions [urlQuery repository, Map.fromList [(dirParam, BC.intercalate "/" below) | not (null below)], spelledQuery spelled],
        urlFragment = spelledFragment spelled
      }

-- | A flake's file.
flakeFileName :: ByteString
flakeFileName = "flake.nix"

-- | The scheme of a repository on the host's file system.
gitFileScheme :: ByteString
gitFileScheme = "git+file"

-- ---------------------------------------------------------------------------
-- Paths
-- ---------------------------------------------------------------------------

-- | A path as it reads from a directory, its separators @\/@.  On Windows
-- one that starts with a separator is on the directory's drive, and one that
-- names a drive and no root, as @C:sub@ does, is relative to the directory
-- where that is its drive.  Another drive's own directory is not known here,
-- so a path relative to that one is refused.
absoluteUnder :: PathRules -> ByteString -> ByteString -> Checked ByteString
absoluteUnder rules directory path
  | isAbsoluteHostPath rules path = pure (slashed path)
  | otherwise = onDrive rules directory *> fromDirectory
  where
    fromDirectory
      | rules == PosixPaths = pure (below path)
      | "/" `BS.isPrefixOf` slashed path = pure (directoryDrive <> slashed path)
      | not (isDriveBytes pathDrive) = pure (below path)
      | BC.map toUpper pathDrive == BC.map toUpper directoryDrive = pure (below afterDrive)
      | otherwise = refuse ("path " <> quotedPath path <> " is relative to drive " <> bytesToTextLossy pathDrive <> ", which " <> quotedPath directory <> " is not on")
    below name = slashed directory <> "/" <> slashed name
    directoryDrive = BS.take driveDesignatorLength directory
    (pathDrive, afterDrive) = BS.splitAt driveDesignatorLength path
    slashed = case rules of
      PosixPaths -> id
      WindowsPaths -> BC.map (\c -> if c == '\\' then '/' else c)

-- | Refuse, on Windows, what starts as the path of a network share or a device
-- does, with two separators.  With one of them lost it would name another
-- place, on a drive.
onDrive :: PathRules -> ByteString -> Checked ()
onDrive rules path =
  when (rules == WindowsPaths && isNetworkPath path) $
    refuse (quotedPath path <> " names a network share or a device, and a flake's path must be on a drive")

-- | An absolute path's components with every symlink on the way followed,
-- the last one too.  A name nothing has is kept, for the look at the path
-- to refuse.
resolvedPath :: (Monad m) => PathRules -> LookAt m -> ByteString -> Reading m [ByteString]
resolvedPath rules look path =
  walkHostPath rules linkAt path >>= maybe (throwError ("infinite symlink recursion in path '" <> bytesToTextLossy path <> "'")) (pure . bytesComponents)
  where
    linkAt at = (>>= targetOf . nodeKind) <$> maybeNodeAt look at
    targetOf = \case
      LinkPath target -> Just target
      DirectoryPath -> Nothing
      OtherPath -> Nothing

-- | A directory and each one above it short of the root, the nearest first,
-- each with the names that lead from it back to the first.
directoriesUp :: PathRules -> [ByteString] -> [([ByteString], [ByteString])]
directoriesUp rules directory = [splitAt n directory | n <- [length directory, length directory - 1 .. rootLength + 1]]
  where
    rootLength = case rules of
      PosixPaths -> 0
      -- The drive.
      WindowsPaths -> 1

-- | What is at a path, where something must be.
nodeAt :: (Monad m) => LookAt m -> ByteString -> Reading m PathNode
nodeAt look path =
  lift (lift (look path)) >>= \case
    PathThere node -> pure node
    PathAbsent reason -> refuseLook path reason
    PathUnread reason -> refuseLook path reason

-- | What is at a path, if anything is.
maybeNodeAt :: (Monad m) => LookAt m -> ByteString -> Reading m (Maybe PathNode)
maybeNodeAt look path =
  lift (lift (look path)) >>= \case
    PathThere node -> pure (Just node)
    PathAbsent _ -> pure Nothing
    PathUnread reason -> refuseLook path reason

-- | Whether anything is at a path, a symlink to nothing included.
isThere :: (Monad m) => LookAt m -> ByteString -> Reading m Bool
isThere look path = isJust <$> maybeNodeAt look path

-- | The refusal of a path the system does not say what is at.
refuseLook :: (Monad m) => ByteString -> Text -> Reading m a
refuseLook path reason = throwError ("getting status of " <> quotedPath path <> ": " <> reason)

-- | Make a remark.
remark :: (Monad m) => Remark -> Reading m ()
remark said = lift (tell [said])

-- | A path as a message quotes one.
quotedPath :: ByteString -> Text
quotedPath path = "\"" <> bytesToTextLossy path <> "\""

-- | 'quotedPath' of a path given by its components.
shownPath :: PathRules -> [ByteString] -> Text
shownPath rules = quotedPath . joinUnder rules
