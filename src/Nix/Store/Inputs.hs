-- | What a builtin may read: the files of its derivation's inputs.
--
-- A builtin runs inside nova-nix's own process, so what it could read is
-- whatever that process can.  This module holds each path it reads to the
-- closure of its derivation's inputs, in every sandbox mode.  Upstream
-- runs a builtin as the build user in the builder's child process, and
-- confines it only when the sandbox is on: the Linux sandbox shows it the
-- closure and the sandbox paths, and nothing else.
--
-- A path is resolved one component at a time with @lstat@ and @readlink@,
-- from the store directory resolved once when the t'InputClosure' is made,
-- and the answer is a value ('Resolution'):
--
-- * 'Within': every component exists and none is a link, so the path is
--   the one a read finds, under a path of the closure.  It holds no @.@
--   or @..@ component.
-- * 'Absent': a component is not there, or a component follows something
--   that is not a directory, as a system fails either.  No path is
--   returned: one with a component left unresolved could be read
--   differently by a system that folds a @..@ in its text.
-- * 'Outside': the path, or a link on it, leads out of the closure.  A
--   link's target leaves when it is absolute and does not come back in
--   through the store directory into a path of the closure, or is
--   relative and climbs out of the store directory, or names a store path
--   the closure does not hold, or holds a drive or a device, which no path
--   of the closure is reached through.  So does a component that Windows
--   would open as another name.
-- * 'Loop': the path goes through more links than 'hopLimit'.
--
-- Every component the resolution inspects is inside a registered store
-- path of the closure, which no one changes, and the path it returns has
-- no link left on it, so a read of that path finds what the resolution
-- saw.  On Windows that holds because a component that opening a path
-- rewrites, or that is no entry's name there (a trailing dot or space, a
-- device name, a character Windows does not allow in a name), is
-- 'Outside': the read would open another entry than the one inspected.  A
-- read site reads the resolved path and never the one it was given.
--
-- What a builtin does with 'Outside' and 'Absent' is its own.
-- @builtin:unpack@ refuses an archive 'Outside' and fails an 'Absent'
-- one as a missing file.  @builtin:buildenv@ reads either as a path that
-- is not there, which is what its upstream builder meets in the Linux
-- sandbox.
module Nix.Store.Inputs
  ( -- * The inputs
    InputClosure,
    newInputClosure,
    newInputClosureWith,
    inputStoreDir,
    inputRoot,

    -- * Resolving a path
    Resolution (..),
    hopLimit,
    resolveInput,
    reachInput,
    reachInputIfPresent,
    isDirectoryInput,

    -- * Failures
    notInInputsReason,
    failAbsent,
    loopFailure,
    isAbsence,

    -- * The walk, apart from the file system
    Entry (..),
    resolveWith,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (bracket)
import Control.Monad (void, (>=>))
import Data.Char (isAsciiLower, isAsciiUpper)
import Data.Either (isLeft)
import Data.List (stripPrefix)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign.C.Error (Errno (..), eLOOP, eNOENT, eNOTDIR, errnoToIOError)
import GHC.IO.Exception (IOException (ioe_description, ioe_errno, ioe_filename, ioe_location))
import Nix.HostPath (asciiPath, hostPathBytes)
import Nix.Store.Access (NamePrefix (..), createPrivateDirectory)
import Nix.Store.EntryName (NameRules (..), checkEntryName, hostNameRules)
import Nix.Store.Path (StoreDir (..), StorePath, parseStorePathBaseName)
import Nix.Store.Tree (removeTree)
import qualified System.Directory.OsPath as OsDir
import System.IO.Error (isDoesNotExistError, tryIOError)
import qualified System.Info as SI
import System.OsPath (OsPath)
import qualified System.OsPath as OP

-- ---------------------------------------------------------------------------
-- The inputs
-- ---------------------------------------------------------------------------

-- | The inputs of a build: the store they are in, and the closure of the
-- store paths its derivation takes as inputs under the references the
-- store records.  It holds the store directory as the builder spells it
-- and as the system resolves it, and the failure a path that is not there
-- gives, so none is worked out again for each path.
data InputClosure = InputClosure
  { icStoreDir :: !StoreDir,
    -- The store directory as the builder spells it, in components.
    icSpelled :: ![OsPath],
    -- The store directory with every link on it resolved, and in
    -- components.
    icRoot :: !OsPath,
    icRootParts :: ![OsPath],
    icPaths :: !(Set StorePath),
    -- The rules of the names the host's file system holds.
    icRules :: !NameRules
  }

-- | The closure of the given store paths in a store, on this host.  The
-- store directory is resolved here, once, and 'Left' says why it could not
-- be.
newInputClosure :: StoreDir -> Set StorePath -> IO (Either Text InputClosure)
newInputClosure = newInputClosureWith hostNameRules

-- | 'newInputClosure' under the given rules for the names a file system
-- holds.  Only Windows's rules refuse a component of a path
-- ('resolveWith'); 'newInputClosure' gives the host's, and a test gives
-- another's.
newInputClosureWith :: NameRules -> StoreDir -> Set StorePath -> IO (Either Text InputClosure)
newInputClosureWith rules storeDir paths = do
  spelled <- OP.encodeFS (unStoreDir storeDir)
  resolved <- tryIOError (OsDir.canonicalizePath spelled)
  case resolved of
    Left failure -> pure (Left ("cannot resolve the store directory '" <> T.pack (unStoreDir storeDir) <> "': " <> T.pack (ioe_description failure)))
    Right root -> pure (Right (InputClosure storeDir (OP.splitDirectories spelled) root (OP.splitDirectories root) paths rules))

-- | The store directory the closure's paths are in, as the builder spells
-- it.
inputStoreDir :: InputClosure -> StoreDir
inputStoreDir = icStoreDir

-- | The store directory with every link on it resolved, which the paths
-- 'resolveInput' returns are under.
inputRoot :: InputClosure -> OsPath
inputRoot = icRoot

-- ---------------------------------------------------------------------------
-- Resolving a path
-- ---------------------------------------------------------------------------

-- | Where a path leads.
data Resolution
  = -- | The path with every component there and none a link, under a path
    -- of the closure.
    Within !OsPath
  | -- | A component is not there, or follows a non-directory.  A store
    -- path of the closure that is not on disk is absent too.
    Absent
  | -- | Out of the closure.
    Outside
  | -- | Through more links than 'hopLimit'.
    Loop
  deriving (Eq, Show)

-- | What @lstat@ finds at a path, as far as a resolution needs it.
data Entry
  = -- | A directory.
    IsDirectory
  | -- | Something that is neither a directory nor a link.
    IsNotDirectory
  | -- | A link, and the target it holds.
    IsLink !OsPath
  | -- | Nothing there, or something that follows a non-directory.
    IsMissing
  | -- | A link whose target cannot be read, which no path leads through.
    IsUnreadableLink
  deriving (Eq, Show)

-- | The most links a path may go through.  On macOS and Linux it is the
-- kernel's own count, which fails a path through more; on Windows it is the
-- documented ceiling on reparse points in a path.  A path that needs more
-- is a 'Loop' here.  The count starts at the store directory resolved when
-- the closure was made: links on that directory's own path are not
-- counted, though the kernel counts them for a path it follows whole.
hopLimit :: Int
hopLimit = case SI.os of
  "darwin" -> darwinHopLimit
  "mingw32" -> windowsHopLimit
  _ -> linuxHopLimit

-- | A path through more than this many links fails on macOS.
darwinHopLimit :: Int
darwinHopLimit = 32

-- | A path through more than this many links fails on Linux.
linuxHopLimit :: Int
linuxHopLimit = 40

-- | The ceiling Windows documents on reparse points, links among them, in
-- a path.
windowsHopLimit :: Int
windowsHopLimit = 63

-- | Resolve a path against the closure, looking at the file system with
-- @lstat@ and @readlink@ only.  A failure of @lstat@ other than a path
-- that is not there is raised: the read it stands in front of would fail
-- with it as well.
resolveInput :: InputClosure -> OsPath -> IO Resolution
resolveInput closure = resolveWith closure entryAt

-- | What @lstat@ and @readlink@ make of a path.  A failure of @lstat@ that
-- says nothing is there, or that something that is not a directory is in
-- the way, is 'IsMissing'; any other is raised, never taken for absence.
-- A link whose target cannot be read, as one of a kind the system does
-- not read as a link is, is 'IsUnreadableLink'.
entryAt :: OsPath -> IO Entry
entryAt path = do
  linked <- tryIOError (OsDir.pathIsSymbolicLink path)
  case linked of
    Left failure
      | isAbsence failure -> pure IsMissing
      | otherwise -> ioError failure
    Right False -> (\isDirectory -> if isDirectory then IsDirectory else IsNotDirectory) <$> OsDir.doesDirectoryExist path
    Right True -> either (const IsUnreadableLink) IsLink <$> tryIOError (OsDir.getSymbolicLinkTarget path)

-- | Whether a failure says nothing is at a path: @ENOENT@, or @ENOTDIR@
-- where something that is not a directory is in the way.  A read of a
-- path that may not be there, such as a package's kind or its file of
-- propagated packages, takes either as absence and fails on any other.  On
-- Windows a failure carries the C runtime's error number for the Win32
-- one, so the same test holds.
isAbsence :: IOException -> Bool
isAbsence failure = isDoesNotExistError failure || fmap Errno (ioe_errno failure) == Just eNOTDIR

-- | Run a read of a path at the path the closure resolves it to.  A path
-- outside the closure, or one that is not there, fails as a path that is
-- not there does at that read ('failAbsent'), and a loop as the system
-- fails one ('loopFailure').  The words of a loop's failure are the
-- system's own on POSIX; on Windows they are the C runtime's for the same
-- error, and the tests there check that a read site reports the words of
-- 'loopFailure', not that they are the system's.
reachInput :: InputClosure -> OsPath -> (OsPath -> IO a) -> IO a
reachInput closure path readAt = do
  resolution <- resolveInput closure path
  case resolution of
    Within resolved -> readAt resolved
    Absent -> failAbsent readAt
    Outside -> failAbsent readAt
    Loop -> ioError loopFailure

-- | 'reachInput' for a caller that takes a path that is not there, or is
-- outside the closure, as absence and says nothing of it: 'Nothing',
-- where 'reachInput' fails in the words of the read.  Those words cost a
-- directory made and removed in the system's temporary directory, which
-- a caller that discards them does not pay.  A loop still fails as
-- 'loopFailure'.
reachInputIfPresent :: InputClosure -> OsPath -> (OsPath -> IO a) -> IO (Maybe a)
reachInputIfPresent closure path readAt = do
  resolution <- resolveInput closure path
  case resolution of
    Within resolved -> Just <$> readAt resolved
    Absent -> pure Nothing
    Outside -> pure Nothing
    Loop -> ioError loopFailure

-- | Whether a path is a directory, as 'reachInput' reads it.  Like
-- @doesDirectoryExist@ it is total: a path outside the closure, one that
-- is not there, one in a loop, and one the system fails to look at are
-- not.
isDirectoryInput :: InputClosure -> OsPath -> IO Bool
isDirectoryInput closure path = do
  resolution <- tryIOError (resolveInput closure path)
  case resolution of
    Right (Within resolved) -> OsDir.doesDirectoryExist resolved
    _ -> pure False

-- ---------------------------------------------------------------------------
-- Failures
-- ---------------------------------------------------------------------------

-- | Why a path is refused, to follow the path in a message.
notInInputsReason :: Text
notInInputsReason = "not in the closure of the derivation's inputs"

-- | Fail as a read of a path that is not there does, in the words of that
-- read: it is run at a name that nothing is at, so the failure is the
-- system's for that operation, which differs by operation on Windows (a
-- listing of a directory that is not there and a read of a file that is
-- not there give different messages).  Only a failure that says nothing
-- is there is kept, without the name and the location of the probe;
-- where the read finds something, or fails otherwise, or the directory it
-- is run in cannot be made, @strerror(ENOENT)@ stands.  A path 'Outside'
-- the closure, or 'Absent', fails with it.
--
-- The name is in a directory made for the read, in the system's
-- temporary directory, open to the user nova-nix runs as alone and
-- removed after, so nothing is at it.  A name in the store directory
-- would not do: other users may create entries there, and a read opens
-- whatever is at its name, a pipe that never gives data or a link to a
-- file it was not meant to read.
failAbsent :: (OsPath -> IO a) -> IO b
failAbsent readAt = do
  probed <- tryIOError (withProbeDirectory (\directory -> tryIOError (readAt (directory OP.</> absentProbeName))))
  ioError $ case probed of
    Right (Left failure) | isDoesNotExistError failure -> failure {ioe_location = "", ioe_filename = Nothing}
    _ -> errnoToIOError "" eNOENT Nothing Nothing

-- | Run an action in a new directory of the system's temporary directory,
-- open to the user nova-nix runs as alone ('createPrivateDirectory'), and
-- remove it however the action ends ('removeTree').  A removal that fails
-- is let be: all it leaves is an empty directory only this user can open,
-- and its failure must not stand in for how the action ended, an
-- interrupt among them.
withProbeDirectory :: (OsPath -> IO a) -> IO a
withProbeDirectory use = do
  temporary <- OsDir.getTemporaryDirectory >>= OP.decodeFS
  bracket (createPrivateDirectory temporary probeDirectoryPrefix) removeLeavingEmpty (OP.encodeFS >=> use)
  where
    removeLeavingEmpty directory = void (tryIOError (removeTree directory))

-- | The prefix of the name of the directory a read for the failure of a
-- path that is not there is run in.
probeDirectoryPrefix :: NamePrefix
probeDirectoryPrefix = NamePrefix "nova-nix-absent-"

-- | The name a read is run at in that directory, where nothing is.
absentProbeName :: OsPath
absentProbeName = asciiPath ".absent"

-- | The failure of a path that goes through more links than a system
-- follows, @strerror(ELOOP)@.
loopFailure :: IOException
loopFailure = errnoToIOError "" eLOOP Nothing Nothing

-- ---------------------------------------------------------------------------
-- The walk
-- ---------------------------------------------------------------------------

-- | Where a link's target begins.
data Target
  = -- | At the store directory, naming these components below it.
    Anchored ![OsPath]
  | -- | In the directory the link is in.
    Relative ![OsPath]
  | -- | Nowhere a path of the closure can be reached from.
    Beyond

-- | Where the walk stands: in a directory, which a component can go on
-- from, or at something that is not one, which nothing follows.
data Standing = InDirectory | AtNonDirectory

-- | Resolve a path against the closure over a look at the file system,
-- one component at a time.
--
-- The path is read below the store directory, spelled as the builder
-- spells it or resolved.  The walk keeps the components it has passed,
-- every one there and none a link, and the ones to come.  A component that
-- is a link is replaced by its target: an absolute one starts again below
-- the store directory, and must be there, and a relative one is taken from
-- where the link was.  The first component below the store directory must
-- be a store path of the closure, and nothing above the store directory is
-- entered.  A @.@ is left out and a @..@ takes off the directory before
-- it, as the system reads one once the links before it are followed.  A
-- path that ends in a separator, or a target that does, ends in a @.@,
-- so what it ends at must be a directory.  A component that follows one
-- that is not a directory is 'Absent', as is one that is not there.  A
-- component that holds a drive or is only separators is 'Outside', and
-- under Windows's rules so is one that opening a path rewrites or that is
-- no entry's name there ('refused').  The links counted are those the
-- walk follows: links on the store directory's own path are not
-- ('hopLimit').
resolveWith :: (Monad m) => InputClosure -> (OsPath -> m Entry) -> OsPath -> m Resolution
resolveWith closure entryOf path = case belowStore closure (componentsOf path) of
  Nothing -> pure Outside
  Just parts -> walk 0 [] InDirectory parts
  where
    inRoot done = OP.joinPath (icRoot closure : reverse done)
    walk !hops done standing todo = case todo of
      [] -> pure (if null done then Outside else Within (inRoot done))
      component : rest
        | refused (icRules closure) component -> pure Outside
        | AtNonDirectory <- standing -> pure Absent
        | component == here -> walk hops done InDirectory rest
        | component == parent -> case done of
            [] -> pure Outside
            _ : above -> walk hops above InDirectory rest
        | null done && not (isInput component) -> pure Outside
        | otherwise -> do
            entry <- entryOf (inRoot (component : done))
            case entry of
              IsDirectory -> walk hops (component : done) InDirectory rest
              IsNotDirectory -> walk hops (component : done) AtNonDirectory rest
              IsMissing -> pure Absent
              IsUnreadableLink -> pure Outside
              IsLink target
                | hops >= hopLimit -> pure Loop
                | otherwise -> case targetFrom closure target of
                    Beyond -> pure Outside
                    Anchored inside -> walk (hops + 1) [] InDirectory (inside ++ rest)
                    Relative comps -> walk (hops + 1) done InDirectory (comps ++ rest)
    isInput component = maybe False (`Set.member` icPaths closure) (storePathNamed component)

-- | The components of a path, with a @.@ after the last where the path
-- ends in a separator: @f/@ names what @f/.@ does, which is @f@ only where
-- @f@ is a directory.
componentsOf :: OsPath -> [OsPath]
componentsOf path
  | OP.hasTrailingPathSeparator path = parts ++ [here]
  | otherwise = parts
  where
    parts = OP.splitDirectories path

-- | The components of a path below the store directory, resolved or as
-- the builder spells it.
belowStore :: InputClosure -> [OsPath] -> Maybe [OsPath]
belowStore closure parts = stripPrefix (icRootParts closure) parts <|> stripPrefix (icSpelled closure) parts

-- | Where a link's target begins, which the host's paths decide.
targetFrom :: InputClosure -> OsPath -> Target
targetFrom closure target = case SI.os of
  "mingw32" -> windowsTarget closure target
  _ -> posixTarget closure target

-- | On POSIX a target that starts with a slash is absolute, and any other
-- is relative to the link's directory.
posixTarget :: InputClosure -> OsPath -> Target
posixTarget closure target
  | null parts = Beyond
  | OP.isAbsolute target = maybe Beyond Anchored (belowStore closure parts)
  | otherwise = Relative parts
  where
    parts = componentsOf target

-- | On Windows a target with a drive and a root (@C:\\x@) is absolute,
-- and is compared with the store directory as it is spelled, so one that
-- differs in case or in a separator is 'Beyond'.  One with a root and no
-- drive (@\\x@) is on the link's own volume, the store directory's.  One
-- with a drive and no root (@C:x@), a share (@\\\\server\\x@) or a device
-- path is 'Beyond', and so is such a target when the store is on a share.
windowsTarget :: InputClosure -> OsPath -> Target
windowsTarget closure target
  | null parts = Beyond
  | not (OP.hasDrive target) = case parts of
      anchor : rest | isSeparators anchor -> maybe Beyond Anchored (onStoreVolume closure rest)
      _ -> Relative parts
  | isDriveWithRoot (OP.takeDrive target) = maybe Beyond Anchored (belowStore closure parts)
  | otherwise = Beyond
  where
    parts = componentsOf target

-- | The components below the store directory of a path on the link's own
-- volume, which is the store directory's, given the components after its
-- root.  The path is compared with the store directory as it is spelled
-- and as it is resolved, under the one volume.
onStoreVolume :: InputClosure -> [OsPath] -> Maybe [OsPath]
onStoreVolume closure rest = case icRootParts closure of
  volume : _ -> belowStore closure (volume : rest)
  [] -> Nothing

-- | Whether a drive is a letter, a colon and a root.
isDriveWithRoot :: OsPath -> Bool
isDriveWithRoot drive = case OP.unpack drive of
  letter : colon : _ : _ -> isAsciiLetter (OP.toChar letter) && OP.toChar colon == ':'
  _ -> False
  where
    isAsciiLetter c = isAsciiLower c || isAsciiUpper c

-- | Whether a component is nothing but separators.
isSeparators :: OsPath -> Bool
isSeparators component = case OP.unpack component of
  [] -> False
  units -> all OP.isPathSeparator units

-- | Whether the walk refuses a component.  One that holds a drive, or is
-- only separators, starts another path when it is joined to one.  Under
-- Windows's rules a component is also refused when 'hostPathBytes' has no
-- reading of it (an unpaired surrogate) or 'checkEntryName' refuses it,
-- as it does a name that holds a character Windows does not allow, a
-- device name, and a name that ends in a dot or a space.  Opening a path
-- rewrites a device name and strips a trailing dot or space, so such a
-- component would open another entry than the one inspected.  @.@ and
-- @..@ are not refused: the walk takes them as they are.
refused :: NameRules -> OsPath -> Bool
refused rules component = component /= here && component /= parent && (isAnchor || unnameable)
  where
    isAnchor = OP.hasDrive component || isSeparators component
    unnameable = case rules of
      WindowsNames -> maybe True (isLeft . checkEntryName WindowsNames) (hostPathBytes component)
      _ -> False

-- | The store path a component of the store directory names, read from
-- the bytes the component holds.
storePathNamed :: OsPath -> Maybe StorePath
storePathNamed component = do
  bytes <- hostPathBytes component
  name <- either (const Nothing) Just (TE.decodeUtf8' bytes)
  parseStorePathBaseName name

-- | The component that is the directory itself.
here :: OsPath
here = asciiPath "."

-- | The component that names a directory's parent.
parent :: OsPath
parent = asciiPath ".."
