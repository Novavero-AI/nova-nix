{-# LANGUAGE LambdaCase #-}

-- | Making the files of a template in a directory, as @flake init@ and
-- @flake new@ do: what is written, what is there already, and what is in the
-- way.
--
-- A template is someone else's tree, and it is written among the user's own
-- files, so none of it may be written anywhere but in the directory it is
-- for:
--
-- * Each of its names has to be a single name to the host, and no two in a
--   directory may be one name ('checkTemplate').  Nothing of a template with
--   any other is written.
-- * What is in the directory stays as it is.  A template's directory is
--   entered only where there is a directory or nothing: a link in its place
--   may lead anywhere, so it is in the way, as a file with other contents is
--   ('planTemplate').
-- * Whatever is written is new, by the rule for every t'Writing'.  A file
--   system may take two names for one that no check here knows to be, and the
--   second then fails.  The links are made last, so nothing is written while
--   one is there to lead it elsewhere ('carryOut').
-- * A repository of Git's is no part of a template.  What it holds says what
--   Git runs, so a @.git@ is left out with everything below it, by any name
--   that a file system reads as that one ('isGitName').
--
-- A link in the template is made as it is, wherever it leads.  Nothing is
-- written through it, and nothing here looks where it leads.
module Nix.Flake.Template
  ( -- * Templates
    Template,
    checkTemplate,
    namesApart,

    -- * The plan
    Looking (..),
    Found (..),
    Step (..),
    Action (..),
    planTemplate,
    writtenPaths,
    conflictRefusal,

    -- * Carrying it out
    Writing (..),
    carryOut,

    -- * What is said
    stepLine,
    welcomeLines,
  )
where

import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (for_, traverse_)
import Data.List (partition, uncons)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.ErrorText (escapedControls)
import Nix.Fetch.Archive (refusedTreeName)
import Nix.Fetch.Url (bytesToTextLossy)
import Nix.HostPath (hostNarTargets, hostPathBytes, hostPathFromBytes, hostPathText, narLinkTarget)
import Nix.Logger (Level (..))
import Nix.Store (CaseSensitivity, firstNameCollision)
import Nix.Store.EntryName (NameRules (..), checkEntryName, checkLinkTarget)
import Nix.Store.Symlink (LinkKind (..))
import NovaCache.NAR (NarEntry (..))
import System.OsPath (OsPath, (</>))
import qualified System.OsPath as OP

-- ---------------------------------------------------------------------------
-- Templates
-- ---------------------------------------------------------------------------

-- | What a directory of a template holds, by its names, each a name on this
-- host that leads to nothing but an entry of the directory it is in.  Only
-- 'checkTemplate' makes one.
newtype Template = Template (Map ByteString Entry)
  deriving (Eq, Show)

-- | A name in a template as this host spells it, and what it names.
data Entry = Entry !OsPath !Node
  deriving (Eq, Show)

-- | A node of a template.  Whether a file is executable is left out, as a
-- file made from a template is not, here as with upstream.
data Node
  = File !ByteString
  | Link !OsPath
  | Directory !Template
  | -- | Git's own, whatever it is.
    GitOwn
  deriving (Eq, Show)

-- | The template a directory with these entries is, where every name in it can
-- be a file's on a host with these rules and none is another's on a file
-- system that tells names apart so.  A name that leads elsewhere, as @..@
-- does, or on Windows a drive, a device or one with a backslash, is none.
-- What is below a @.git@ is not looked at.
checkTemplate :: NameRules -> CaseSensitivity -> [(ByteString, NarEntry)] -> Either Text Template
checkTemplate rules sensitivity = first escapedControls . directory []
  where
    directory above entries = do
      namesApart "template" sensitivity above (filter (not . isGitName rules) (map fst entries))
      Template <$> Map.traverseWithKey (entry above) (Map.fromList entries)
    entry above name node
      | isGitName rules name = (`Entry` GitOwn) <$> first (cannotWrite above name) (spelled name)
      | otherwise = do
          here <- first (cannotWrite above name) (hostName name)
          Entry here <$> case node of
            NarRegular _ contents -> pure (File contents)
            NarSymlink target -> first (("cannot make the template's link '" <> shownBelow above name <> "': ") <>) (Link <$> hostTarget target)
            NarDirectory entries -> Directory <$> directory (name : above) entries
    cannotWrite above name = (("cannot write the template's '" <> shownBelow above name <> "': ") <>)
    hostName name = checkEntryName rules name *> spelled name
    hostTarget target = checkLinkTarget rules target *> spelled target
    spelled bytes = maybe (Left "it has no spelling on this host") Right (hostPathFromBytes bytes)

-- | Refuse the names of a directory where two would be one file, on a file
-- system that tells names apart so, given what the tree is called and the
-- names above the directory, the innermost first.
namesApart :: Text -> CaseSensitivity -> [ByteString] -> [ByteString] -> Either Text ()
namesApart tree sensitivity above names =
  for_ (firstNameCollision sensitivity names) $ \(one, other) ->
    Left ("the " <> tree <> "'s '" <> shownBelow above one <> "' and '" <> shownBelow above other <> "' would be one file here")

-- | A name as a message shows it, below the names above it, which come
-- innermost first.
shownBelow :: [ByteString] -> ByteString -> Text
shownBelow above name = T.intercalate "/" (map bytesToTextLossy (reverse (name : above)))

-- | Whether a name may be a repository's own @.git@, to Git or to a file
-- system.  Git holds a name to what NTFS reads as that one on every host
-- ('refusedTreeName'), and on macOS to what HFS+ does, which passes over some
-- characters that show nothing.
isGitName :: NameRules -> ByteString -> Bool
isGitName rules name = refusedTreeName name || rules == DarwinNames && refusedTreeName (TE.encodeUtf8 (T.filter (not . isPassedOver) (bytesToTextLossy name)))
  where
    isPassedOver c = any (\(low, high) -> c >= low && c <= high) [('\x200C', '\x200F'), ('\x202A', '\x202E'), ('\x206A', '\x206F'), ('\xFEFF', '\xFEFF')]

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | How the plan sees the directory a template is for.
data Looking m = Looking
  { -- | What is at a path, a link as itself.
    lookAt :: OsPath -> m Found,
    -- | The contents of the file that the link at a path leads to, where it
    -- leads to one.  It is asked only where the template has a file.
    readThrough :: OsPath -> m (Maybe ByteString)
  }

-- | What is at a path of the directory a template is for.
data Found
  = -- | Nothing, or what is above the path is not there either.
    FoundNothing
  | FoundDirectory
  | FoundFile !ByteString
  | -- | A link, a junction on Windows among them, by its target.
    FoundLink !OsPath
  | -- | Something else, such as a socket.
    FoundOther
  deriving (Eq, Show)

-- | What becomes of one path.
data Step = Step
  { stepPath :: !OsPath,
    -- | The names that lead to it from the directory the template is for, and
    -- to where it is in the template.
    stepNames :: ![ByteString],
    -- | Where it is in the template, as a message names it.
    stepSource :: !Text,
    stepAction :: !Action
  }
  deriving (Eq, Show)

-- | What is done at a path, where there is nothing yet, or why nothing is.
data Action
  = MakeDirectory
  | WriteFile !ByteString
  | -- | Make a link to a target.
    WriteLink !LinkKind !OsPath
  | -- | A directory, made or there before, has all it gets.
    FinishDirectory
  | -- | What is there is the template's already.
    KeepSame
  | -- | Something else is there.
    KeepOther
  | -- | It is Git's own, and so is what is below it.
    LeaveOut
  deriving (Eq, Show)

-- | The steps that put a template into a directory, given how the directory is
-- seen, its path, and that of the template as a message names it.  They are in
-- the order upstream takes them: each directory before what it holds.
planTemplate :: (Monad m) => Looking m -> OsPath -> Text -> Template -> m [Step]
planTemplate looking destination origin template = directory [] destination origin template
  where
    -- The names above come innermost first.
    directory above to from (Template entries) = concat <$> traverse (uncurry (entry above to from)) (Map.toAscList entries)
    entry above to from name (Entry here node) = case node of
      GitOwn -> pure [step LeaveOut]
      _ -> do
        there <- lookAt looking path
        case (node, there) of
          (Directory inner, FoundNothing) -> (step MakeDirectory :) <$> within inner
          (Directory inner, FoundDirectory) -> within inner
          (File contents, FoundNothing) -> pure [step (WriteFile contents)]
          (File contents, FoundFile found) -> kept (found == contents)
          (File contents, FoundLink _) -> readThrough looking path >>= kept . (== Just contents)
          (Link target, FoundNothing) -> pure [step (WriteLink (linkKind template above target) target)]
          (Link target, FoundLink found) -> kept (asWritten found == asWritten target)
          _ -> kept False
      where
        path = to </> here
        source = from <> "/" <> bytesToTextLossy name
        step = Step path (reverse (name : above)) source
        within inner = (++ [step FinishDirectory]) <$> directory (name : above) path source inner
        -- Compared at once, so that no step holds on to what was read.
        kept same = pure . pure $! step (if same then KeepSame else KeepOther)
    -- Windows gives a target back with its own separators.
    asWritten = fmap (narLinkTarget hostNarTargets) . hostPathBytes

-- | Whether a template's link is one to a directory, which Windows wants to
-- know as it is made, given the names of the directory it is in, the innermost
-- first.  That is told from the template alone, and nothing outside it is
-- looked at.  One that leads out of the template is made as a link to a file.
linkKind :: Template -> [ByteString] -> OsPath -> LinkKind
linkKind template from = maybe FileLink (const DirectoryLink) . followed linksFollowed from . names
  where
    names = map hostPathBytes . OP.splitDirectories
    -- The directory that is reached, if one is, from a directory by names.
    followed :: Int -> [ByteString] -> [Maybe ByteString] -> Maybe [ByteString]
    followed fuel at = \case
      [] -> Just at
      Just "." : rest -> followed fuel at rest
      Just ".." : rest -> uncons at >>= \(_, up) -> followed fuel up rest
      name : rest -> do
        here <- (: at) <$> name
        nodeAt template (reverse here) >>= \case
          Directory _ -> followed fuel here rest
          Link target | fuel > 0 -> followed (fuel - 1) at (names target ++ rest)
          _ -> Nothing

-- | How many links are followed to find what one leads to, as many as Linux
-- follows.
linksFollowed :: Int
linksFollowed = 40

-- | The node a template has at a path.
nodeAt :: Template -> [ByteString] -> Maybe Node
nodeAt (Template entries) = \case
  [] -> Nothing
  name : below -> do
    Entry _ node <- Map.lookup name entries
    case (below, node) of
      ([], _) -> Just node
      (_, Directory inner) -> nodeAt inner below
      _ -> Nothing

-- | The files and links that are written, each by its path from the directory
-- the template is for, its names separated by slashes, for Git to be told of.
-- A directory is not among them, whether it was made or was there: Git would
-- take in whatever else the user has in it, a file it is told to ignore too.
writtenPaths :: [Step] -> [ByteString]
writtenPaths steps = [BS.intercalate "/" (stepNames step) | step <- steps, isWritten (stepAction step)]
  where
    isWritten action = case action of
      WriteFile _ -> True
      WriteLink _ _ -> True
      MakeDirectory -> False
      FinishDirectory -> False
      KeepSame -> False
      KeepOther -> False
      LeaveOut -> False

-- | What the command fails with once every step is taken, where something was
-- in the way of one.
conflictRefusal :: [Step] -> Maybe Text
conflictRefusal steps = case length (filter ((== KeepOther) . stepAction) steps) of
  0 -> Nothing
  conflicts -> Just ("encountered " <> T.pack (show conflicts) <> " conflicts - see above")

-- ---------------------------------------------------------------------------
-- Carrying it out
-- ---------------------------------------------------------------------------

-- | How the steps are taken.  Each of the first three makes something new, and
-- must fail where the path is taken, by a link too, even one to nothing.  A
-- failure says why, and leaves nothing at the path that it made.
data Writing m = Writing
  { makeDirectory :: OsPath -> m (Either Text ()),
    writeNewFile :: OsPath -> ByteString -> m (Either Text ()),
    -- | Make a link of a kind at a path, to a target, with no look at what the
    -- target leads to.
    makeLink :: LinkKind -> OsPath -> OsPath -> m (Either Text ()),
    say :: Level -> Text -> m ()
  }

-- | Take the steps, up to the first that fails, and say what was done.  The
-- steps that were taken are given, and why the next could not be, if so.
--
-- The links are made last, so no file is written while a link of the template
-- is there.  The lines come in the order of the steps, as upstream says them,
-- once everything is made.
carryOut :: (Monad m) => Writing m -> [Step] -> m ([Step], Maybe Text)
carryOut writing steps = do
  (made, failed) <- taken Set.empty others
  (complete, broken) <- maybe (taken made links) (const (pure (made, Nothing))) failed
  let done = [step | (number, step) <- numbered, Set.member number complete]
  traverse_ (traverse_ (uncurry (say writing)) . stepLine) done
  pure (done, failed <|> broken)
  where
    numbered = zip [0 :: Int ..] steps
    (links, others) = partition (isLink . stepAction . snd) numbered
    isLink = \case
      WriteLink _ _ -> True
      _ -> False
    -- The numbers of the steps that were taken, beside those given, and why
    -- the next could not be.
    taken done = \case
      [] -> pure (done, Nothing)
      (number, step) : rest -> act (stepPath step) (stepAction step) >>= either (\why -> pure (done, Just why)) (const (taken (Set.insert number done) rest))
    act path = \case
      MakeDirectory -> makeDirectory writing path
      WriteFile contents -> writeNewFile writing path contents
      WriteLink kind target -> makeLink writing kind path target
      FinishDirectory -> pure (Right ())
      KeepSame -> pure (Right ())
      KeepOther -> pure (Right ())
      LeaveOut -> pure (Right ())

-- ---------------------------------------------------------------------------
-- What is said
-- ---------------------------------------------------------------------------

-- | What is said of a step, if anything, and at which level, a warning with
-- no lead.  The names are the template's, so their control characters are
-- escaped here ('escapedControls').
stepLine :: Step -> Maybe (Level, Text)
stepLine step = case stepAction step of
  MakeDirectory -> Nothing
  WriteFile _ -> wrote
  WriteLink _ _ -> wrote
  FinishDirectory -> wrote
  KeepSame -> Just (LevelNotice, "skipping identical file: " <> source)
  KeepOther -> Just (LevelError, "refusing to overwrite existing file " <> path <> "\n please merge it manually with '" <> source <> "'")
  LeaveOut -> Just (LevelWarn, "leaving out '" <> source <> "' and all that is below it, which would be a Git repository's own")
  where
    wrote = Just (LevelNotice, "wrote: " <> path)
    path = "\"" <> escapedControls (hostPathText (stepPath step)) <> "\""
    source = escapedControls (stepSource step)

-- | The lines of a template's @welcomeText@, blank ones around it.  It is
-- shown as it is written, its control characters but tabs escaped.  A line
-- may end as Windows ends one.
welcomeLines :: ByteString -> [Text]
welcomeLines text = ["", ""] ++ map (shown . withoutReturn) (T.lines (bytesToTextLossy text)) ++ [""]
  where
    withoutReturn line = fromMaybe line (T.stripSuffix "\r" line)
    shown = T.intercalate "\t" . map escapedControls . T.splitOn "\t"
