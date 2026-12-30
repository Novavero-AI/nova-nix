-- | The evaluation policy: upstream's @restrict-eval@ and @pure-eval@
-- settings, the @allowed-uris@ list, and the pure decisions they drive,
-- plus the @trace-verbose@ setting, which decides what
-- @builtins.traceVerbose@ does, @allow-import-from-derivation@ and
-- @trace-import-from-derivation@, which decide whether a path reader may
-- build what its argument's context names, @allow-dirty@ and @warn-dirty@,
-- which decide what a fetch makes of a dirty Git work tree, and
-- @experimental-features@, which decides what a flake reference may name.
--
-- Upstream gates evaluation in two layers.  Under either setting the root
-- filesystem is wrapped in an accessor that admits a path when it lies
-- within an allowed prefix or is an ancestor of one, and the allowed set
-- starts as the search path roots and grows as the evaluation copies,
-- fetches or writes store objects.  Under @restrict-eval@ alone a fetch is
-- also checked against @allowed-uris@.  @pure-eval@ additionally empties the
-- search path, hides the impure constants, and makes the fetchers demand
-- a hash or revision.  The search path is the caller's to choose as it
-- starts the session, the constants are left out by
-- 'Nix.Builtins.builtinEnv' from the policy it is given, and the fetchers'
-- demand lives with the builtins and consults t'EvalPolicy' through
-- 'Nix.Eval.Types.MonadEval'.
--
-- Everything here is pure so each rule can be tested on its own, the
-- walk of a path through its symlinks ('walkPath') and the links an
-- import follows ('followExprLinks') included, which take the read of a
-- link as an argument; "Nix.Eval.IO" hands them the filesystem.  Both
-- are over bytes: a path value is text, but the names and link targets
-- a file system holds are bytes, and a walk that finds the file a path
-- names has to carry them as they are.
module Nix.Eval.Policy
  ( -- * Policy
    EvalPolicy (..),
    ImportFromDerivation (..),
    DirtyTrees (..),
    ForgeArchives (..),
    unrestrictedPolicy,
    pathsRestricted,

    -- * Allowed paths
    AllowedPaths,
    noAllowedPaths,
    allowPathIn,
    isAllowedPath,
    isAllowedPrefix,
    isWithinAllowedPath,
    pathComponents,
    joinComponents,
    isAbsolutePath,
    bytesComponents,
    joinUnder,
    lexicallyFrom,
    isDriveBytes,
    storeRootPrefix,
    windowsLinkTargetJoins,

    -- * Walking a path's symlinks
    PathRules (..),
    hostPathRules,
    SymlinkResolution (..),
    LinkTarget (..),
    linkTarget,
    LinkRead (..),
    readTarget,
    isLinkRead,
    WalkStop (..),
    walkPath,
    walkHostPath,
    symlinkFollowLimit,
    symlinkedAncestor,
    ExprPath (..),
    followExprLinks,
    directoryExpression,
    forbiddenPathMessage,

    -- * Allowed URIs
    isAllowedUri,
    uriAccess,
    fileUrlPath,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord)
import Data.Either (fromLeft)
import Data.List (inits, isPrefixOf, unsnoc)
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Eval.CanonPath (canonPathValueOn, driveDesignatorLength, isDriveOn, splitDriveOn)
import Nix.ExperimentalFeature (FeatureSet, noFeatures)
import Nix.Fetch.FileUrl (FileRead (..), fileUrlRead, fragmentStart, isNetworkPath, percentDecodedBytes, queryStart)
import Nix.Host (Host (..), currentHost)
import Nix.Store.Path (StoreDir, defaultStoreDirText, isAsciiLetter, qualifyPathText, storeDirDrive)
import Numeric (readHex)
import qualified System.Info

-- ---------------------------------------------------------------------------
-- Policy
-- ---------------------------------------------------------------------------

-- | What an evaluation may reach, and whether @builtins.traceVerbose@
-- traces.  The two modes are independent, as upstream's settings are:
-- @pure-eval@ does not imply the URI check (@checkURI@ consults
-- @restrictEval@ alone), and @restrict-eval@ does not hide the impure
-- constants or empty the search path.
data EvalPolicy = EvalPolicy
  { -- | Upstream @restrict-eval@: filesystem reads are confined to the
    -- allowed prefixes, @getEnv@ answers empty, and a fetch must match
    -- 'epAllowedUris'.
    epRestrictEval :: !Bool,
    -- | Upstream @pure-eval@: the same filesystem confinement, no search
    -- path, no @currentTime@ or @currentSystem@, no @storePath@, and the
    -- fetchers require a hash or revision.
    epPureEval :: !Bool,
    -- | Upstream @allowed-uris@: prefixes a fetch may reach under
    -- @restrict-eval@.
    epAllowedUris :: ![Text],
    -- | Upstream @trace-verbose@: @builtins.traceVerbose@ traces as
    -- @builtins.trace@ does, where otherwise it returns its second
    -- argument without forcing its first.
    epTraceVerbose :: !Bool,
    -- | Whether a path reader may build or substitute what its argument's
    -- context names.
    epImportFromDerivation :: !ImportFromDerivation,
    -- | What a fetch makes of a dirty Git work tree.
    epDirtyTrees :: !DirtyTrees,
    -- | What a forge's revision says of the archive served of it.
    epForgeArchives :: !ForgeArchives,
    -- | Upstream's @use-registries@: whether a flake reference that is a
    -- flake ID, and an input that is one, are looked up in the flake
    -- registries, which pure evaluation does not do either.
    epUseRegistries :: !Bool,
    -- | Upstream's @experimental-features@: what reading a flake
    -- reference or a fetcher input may need.
    epExperimentalFeatures :: !FeatureSet
  }
  deriving (Eq, Show)

-- | What upstream's @allow-import-from-derivation@ and
-- @trace-import-from-derivation@ settings say together
-- (eval-settings.hh at 2.34.9): the second has no effect when the
-- first is off, so the three cases are all there are.
data ImportFromDerivation
  = -- | @allow-import-from-derivation = false@: a context that names an
    -- output is refused before anything is built, even an output that is
    -- valid already.
    RefuseImportFromDerivation
  | -- | The default: an output a context names is realised.
    AllowImportFromDerivation
  | -- | @trace-import-from-derivation = true@ as well: it is realised after
    -- a warning naming the first output.
    TraceImportFromDerivation
  deriving (Eq, Show)

-- | What upstream's @allow-dirty@ and @warn-dirty@ settings say together
-- of a Git work tree whose tracked files are not its HEAD commit's: the
-- second has no effect when the first is off, so the three cases are all
-- there are.
data DirtyTrees
  = -- | @allow-dirty = false@: its fetch fails.
    RefuseDirtyTrees
  | -- | The default: it is fetched as it is, and warned of.
    WarnOfDirtyTrees
  | -- | @warn-dirty = false@: it is fetched as it is, and nothing is said.
    AllowDirtyTrees
  deriving (Eq, Show)

-- | Whether a forge is trusted to serve, as the archive of a revision, that
-- revision's tree, which nothing in the archive shows: upstream's
-- @trust-tarballs-from-git-forges@.
data ForgeArchives = TrustForgeArchives | CheckForgeArchives
  deriving (Eq, Show)

-- | Upstream's default: every confinement off, nothing listed, an import
-- from derivation allowed and not traced, a dirty work tree fetched with a
-- warning, a forge's archives trusted, and no experimental feature.
unrestrictedPolicy :: EvalPolicy
unrestrictedPolicy =
  EvalPolicy
    { epRestrictEval = False,
      epPureEval = False,
      epAllowedUris = [],
      epTraceVerbose = False,
      epImportFromDerivation = AllowImportFromDerivation,
      epDirtyTrees = WarnOfDirtyTrees,
      epForgeArchives = TrustForgeArchives,
      epUseRegistries = True,
      epExperimentalFeatures = noFeatures
    }

-- | Whether filesystem access goes through the allow list: upstream wraps
-- the root filesystem when either setting is on.
pathsRestricted :: EvalPolicy -> Bool
pathsRestricted policy = epRestrictEval policy || epPureEval policy

-- | The clause a path refusal ends with.  Upstream names pure mode when
-- it is on, restricted mode otherwise (@eval.cc@, the accessor's error
-- callback).  The @--impure@ hint is upstream's text, kept for parity.
modeInformation :: EvalPolicy -> Text
modeInformation policy
  | epPureEval policy = "in pure evaluation mode (use '--impure' to override)"
  | otherwise = "in restricted mode"

-- ---------------------------------------------------------------------------
-- Allowed paths
-- ---------------------------------------------------------------------------

-- | The allowed prefixes, as component lists under lexicographic order.
-- That order is upstream's @CanonPath@ order (a separator sorts before
-- every other character), which is what makes "the smallest element at
-- or after a path is its descendant or nothing is" a correct test.
newtype AllowedPaths = AllowedPaths (Set [ByteString])
  deriving (Eq, Show)

-- | Nothing allowed yet.
noAllowedPaths :: AllowedPaths
noAllowedPaths = AllowedPaths Set.empty

-- | Grant access to a prefix (upstream @allowPrefix@).  The text is
-- canonicalized first, so the spelling that arrives does not matter.
allowPathIn :: Text -> AllowedPaths -> AllowedPaths
allowPathIn path (AllowedPaths allowed) = AllowedPaths (Set.insert (textComponents path) allowed)

-- | Upstream @CanonPath::isAllowed@: access is allowed when the path is
-- within an allowed prefix (the prefix itself included) or when an
-- allowed prefix is within the path, which keeps the ancestors of an
-- allowed path reachable.
isAllowedPath :: AllowedPaths -> Text -> Bool
isAllowedPath allowed = isAllowedPrefix allowed . textComponents

-- | Whether a path lies within an allowed prefix, the prefix itself
-- included, so that every path below it is allowed too: 'isAllowedPath'
-- without the ancestors of an allowed path.
isWithinAllowedPath :: AllowedPaths -> Text -> Bool
isWithinAllowedPath (AllowedPaths allowed) = any (`Set.member` allowed) . inits . textComponents

-- | 'isAllowedPath' over components, for a caller walking a path one
-- component at a time.  The components are bytes, as a walk carries
-- them and as upstream's @CanonPath@ holds them: an allowed path is
-- text, so a component with no UTF-8 reading matches none, and a path
-- through one is allowed where a prefix before it is.
isAllowedPrefix :: AllowedPaths -> [ByteString] -> Bool
isAllowedPrefix (AllowedPaths allowed) path =
  descendantAllowed || any (`Set.member` allowed) (inits path)
  where
    descendantAllowed = maybe False (path `isPrefixOf`) (Set.lookupGE path allowed)

-- | Whether a prefix of a path, both as components, is the canonical
-- store directory or one of its ancestors while the path lies in the
-- store.  Such a prefix stands for the store an evaluation was given,
-- wherever that is, as upstream's store accessor has the store
-- directory for its root and looks for links only beneath it, so no
-- link is read there; under any other path it is a host directory.
storeRootPrefix :: [ByteString] -> [ByteString] -> Bool
storeRootPrefix path prefix = prefix `isPrefixOf` storeDirComponents && storeDirComponents `isPrefixOf` path

-- | The canonical store directory's components.
storeDirComponents :: [ByteString]
storeDirComponents = textComponents defaultStoreDirText

-- | Whether a link target as Windows reports it names a place a path
-- value can spell.  Windows answers for every reparse point: a volume
-- mount point's target is the volume's GUID name (@Volume{...}@ once its
-- @\\??\\@ prefix is stripped) and a remote link's a UNC or device path,
-- neither of which a path value names, so a walk leaves such a link in
-- place for the read to follow.
windowsLinkTargetJoins :: ByteString -> Bool
windowsLinkTargetJoins target = not (windowsVolumeTarget target || any (`BS.isPrefixOf` target) ["UNC\\", "\\\\"])

-- | Whether a link target as Windows reports it is a volume's GUID name,
-- the target of a volume mount point.
windowsVolumeTarget :: ByteString -> Bool
windowsVolumeTarget = BS.isPrefixOf "Volume{"

-- | A canonical path's components on a host ('canonPathValueOn'): the
-- root has none, and on Windows a drive designator is the first one.
pathComponents :: Host -> Text -> [Text]
pathComponents host = filter (not . T.null) . T.splitOn "/" . canonPathValueOn host

-- | The canonical text of a component list on a host, inverse of
-- 'pathComponents': a first component that is a drive on the host
-- ('isDriveOn') leads the path, and any other is a name below the root,
-- as @C:@ always is on POSIX.
joinComponents :: Host -> [Text] -> Text
joinComponents host components = case components of
  (drive : rest)
    | isDriveOn host drive -> drive <> "/" <> T.intercalate "/" rest
  _ -> "/" <> T.intercalate "/" components

-- | A canonical path's components as the bytes a walk carries: the
-- UTF-8 of 'pathComponents' on the host this binary runs on, whose
-- paths the allowed prefixes hold.
textComponents :: Text -> [ByteString]
textComponents = map TE.encodeUtf8 . pathComponents currentHost

-- | The components of a path a walk carries, 'pathComponents' over its
-- bytes.  Nothing is collapsed: a walk meets @.@ and @..@ itself.
bytesComponents :: ByteString -> [ByteString]
bytesComponents = filter (not . BS.null) . BS8.split '/'

-- | The bytes of a component list under the rules given, inverse of
-- 'bytesComponents': a drive designator leads only a Windows path, and
-- on POSIX @C:@ is a name like any other.
joinUnder :: PathRules -> [ByteString] -> ByteString
joinUnder rules components = case (rules, components) of
  (WindowsPaths, drive : rest)
    | isDriveBytes drive -> drive <> "/" <> BS.intercalate "/" rest
  _ -> "/" <> BS.intercalate "/" components

-- | The components reached from those of a directory by taking others one
-- after another with no link read: @.@ stays where it is and @..@ leaves by
-- name, staying at the root there.
lexicallyFrom :: PathRules -> [ByteString] -> [ByteString] -> [ByteString]
lexicallyFrom rules from = reverse . foldl' step (reverse from)
  where
    step done component
      | component == "." = done
      | component == ".." = parentReversed rules done
      | otherwise = component : done

-- | Whether a component a walk carries is a Windows drive designator.
isDriveBytes :: ByteString -> Bool
isDriveBytes component = case BS8.unpack component of
  [letter, ':'] -> isAsciiLetter letter
  _ -> False

-- | Whether a path's text is rooted on a host: a leading @/@, or on
-- Windows a drive designator and a @/@ (a canonical Windows path value
-- spells @C:/...@).  On POSIX only a leading @/@ roots a path, as
-- upstream takes a string for an absolute path only when it starts with
-- one, so @C:/x@ is relative there.  The gates refuse anything else,
-- since a relative path would be checked against one location and
-- opened at another.  A leading @/@ with no drive is fixed in place too:
-- on Windows it names the store directory's drive
-- ('Nix.Store.Path.qualifyPathText'), which the gates check and the
-- reads open.
isAbsolutePath :: Host -> Text -> Bool
isAbsolutePath host path = T.isPrefixOf "/" path || leadsWithDrive host path

-- | Whether a path's text begins with a drive designator on a host
-- ('splitDriveOn') and a @/@.
leadsWithDrive :: Host -> Text -> Bool
leadsWithDrive host path = maybe False (T.isPrefixOf "/" . snd) (splitDriveOn host path)

-- | The host whose rules a store directory's paths are read by: a store
-- on a drive is a Windows one, and any other a POSIX one
-- ('storeDirDrive'), as a store directory is made absolute on its host.
storeDirHost :: StoreDir -> Host
storeDirHost storeDir = maybe PosixHost (const WindowsHost) (storeDirDrive storeDir)

-- ---------------------------------------------------------------------------
-- Walking a path's symlinks
-- ---------------------------------------------------------------------------

-- | The path rules a link's target is read under: the host's, since the
-- host's file system wrote it.  A walk takes them as an argument, so the
-- Windows rules are tested on every host.
data PathRules
  = -- | @/@ separates, and a target leading with it is absolute.
    PosixPaths
  | -- | @/@ and @\\@ separate, a target leading with either or with a
    -- drive designator is absolute, and a drive designator is a root
    -- only where it leads a path: anywhere else (@D:@ in @C:\/D:\/x@) it
    -- is a name, as Windows reads it.
    WindowsPaths
  deriving (Eq, Show)

-- | The rules of the host evaluation runs on.
hostPathRules :: PathRules
hostPathRules
  | System.Info.os == "mingw32" = WindowsPaths
  | otherwise = PosixPaths

-- | Which symlinks a walk follows, upstream's @SymlinkResolution@: every
-- one, or every one but the last component's, which is then checked in
-- place.
data SymlinkResolution = ResolveFull | ResolveAncestors
  deriving (Eq, Show)

-- | A link's target as a walk splices it, as components: an absolute one
-- restarts the walk at the root, a relative one resumes it in the link's
-- own directory.
data LinkTarget = AbsoluteTarget [ByteString] | RelativeTarget [ByteString]
  deriving (Eq, Show)

-- | A link's target, the bytes the link holds, under the host's rules,
-- or 'Nothing' for one a walk leaves in place for the read, which
-- Windows then resolves: a volume, UNC or device target, which no path
-- value names ('windowsLinkTargetJoins'), and a rooted Windows target
-- whose first component is spelled like a drive (@\\D:\\x@).  That
-- target's components are those of @D:\\x@, so where a walk starts it
-- ('restartedAt') cannot tell the two apart, and Windows reads it on the
-- link's own drive.  A target leading with a separator is absolute
-- on every host, store text among them, where Windows' own @isAbsolute@
-- wants a drive.  The separators and a drive designator are ASCII, so
-- the rules read them off the bytes whatever the rest spells.
linkTarget :: PathRules -> ByteString -> Maybe LinkTarget
linkTarget rules target = case rules of
  WindowsPaths
    | not (windowsLinkTargetJoins target) -> Nothing
    | rooted, any isDriveBytes (take 1 components) -> Nothing
    | rooted || startsWithDrive -> Just (AbsoluteTarget components)
  PosixPaths
    | rooted -> Just (AbsoluteTarget components)
  _ -> Just (RelativeTarget components)
  where
    separates c = c == '/' || (rules == WindowsPaths && c == '\\')
    components = filter (not . BS.null) (BS8.splitWith separates target)
    rooted = maybe False (separates . fst) (BS8.uncons target)
    -- @C:@ alone or before a separator; @C:name@ is drive-relative.
    startsWithDrive = case BS8.unpack (BS.take (driveDesignatorLength + 1) target) of
      [letter, ':'] -> isAsciiLetter letter
      [letter, ':', next] -> isAsciiLetter letter && separates next
      _ -> False

-- | What a walk finds where it reads the link at a path.  Whether a link
-- is there is the lstat's answer; whether a walk follows it is the
-- target's ('linkTarget').
data LinkRead
  = -- | No link: what is there is none, or on Windows a reparse point of
    -- another kind than a link, or a volume mount point, which is a
    -- mount ('readTarget').
    NoLink
  | -- | A link a walk follows, with its target as the bytes the link
    -- holds.
    LinkTo !ByteString
  | -- | A link a walk leaves in place, for the read to follow as Windows
    -- resolves it ('linkTarget').
    LinkInPlace
  | -- | A link whose target the host holds in a form no bytes spell: on
    -- Windows, one with an unpaired surrogate.  The walk cannot follow
    -- it and the host would, so it is never passed over as no link.
    LinkUnspelled
  deriving (Eq, Show)

-- | What a walk makes of a link's target, given the bytes the host
-- holds for it, or 'Nothing' when it holds none.
--
-- On Windows a volume mount point reads as a link whose target is a
-- volume ('windowsVolumeTarget'), and it is a mount, as one is on POSIX:
-- no link, so a walk enters it as a directory, as Windows does, and a
-- path below it is not refused, as upstream refuses no path below a
-- mount.  The directory package reads a link's target without its
-- reparse tag, and a symbolic link to a volume's GUID path reports the
-- same target, so it is taken for a mount too.
readTarget :: PathRules -> Maybe ByteString -> LinkRead
readTarget rules = maybe LinkUnspelled spelled
  where
    spelled target
      | WindowsPaths <- rules, windowsVolumeTarget target = NoLink
      | isJust (linkTarget rules target) = LinkTo target
      | otherwise = LinkInPlace

-- | Whether what was read at a path is a link, whether or not a walk
-- follows it: a link above a path is refused whatever its target
-- ('symlinkedAncestor').
isLinkRead :: LinkRead -> Bool
isLinkRead NoLink = False
isLinkRead (LinkTo _) = True
isLinkRead LinkInPlace = True
isLinkRead LinkUnspelled = True

-- | Why a walk stopped short of a path: the check's refusal, or a chain of
-- links past upstream's bound.
data WalkStop e = WalkRefused e | WalkLoops
  deriving (Eq, Show)

-- | The symlink-resolving prefix walk of upstream's
-- @SourceAccessor::resolveSymlinks@ (source-accessor.cc at 2.35.4) over
-- an absolute path, giving the path it resolves to.  The path is its
-- bytes ('bytesComponents'), a path value's the UTF-8 of its canonical
-- text, and so is every link target, so a target no text spells is
-- followed like any other and a @..@ after it leaves the directory it
-- led to.  Each component is pushed, the check is asked about the prefix
-- so far where upstream's @maybeLstat@ would be, and a link at that
-- prefix, read with the reader given, has its target ('linkTarget')
-- spliced in front of what remains.  The host's rules decide how a
-- target reads and where a rooted one starts ('restartedAt'), and that
-- a drive is a root only where it leads the path ('PathRules').  Under
-- 'ResolveAncestors' the last component's own link is left alone, as
-- upstream consults @maybeLstat@ only while something remains to
-- resolve.  For a path in the store the canonical store directory and
-- its ancestors stand for the store an evaluation was given, wherever
-- that is, so no link is read there ('storeRootPrefix').
--
-- A walk stops at the first prefix the check refuses, and reads nothing at it
-- or below it.  The refusal is of the whole path from there, the names that
-- remain taken as they are written, as upstream names it.  Where a @..@ among
-- them leads back to a path the check admits, the prefix is refused by itself.
-- Upstream passes over the prefix unread and reads that path.
walkPath ::
  (Monad m) =>
  PathRules ->
  SymlinkResolution ->
  ([ByteString] -> ByteString -> Either e ()) ->
  (ByteString -> m (Maybe ByteString)) ->
  ByteString ->
  m (Either (WalkStop e) ByteString)
walkPath = walkOver ValuePath

-- | The path one of the host's own resolves to, given by its bytes, every
-- link in it followed: 'walkPath' where nothing is refused and the store
-- directory is a place like any other, so a link at it or above it is
-- followed too.  'Nothing' is a chain of links that reaches upstream's bound.
walkHostPath :: (Monad m) => PathRules -> (ByteString -> m (Maybe ByteString)) -> ByteString -> m (Maybe ByteString)
walkHostPath rules readLink path = either (const Nothing) Just <$> walkOver HostPath rules ResolveFull (\_ _ -> Right ()) readLink path

-- | Whose path a walk is over, which is what the store directory in it is.
data WalkedPath
  = -- | An evaluation's: the store directory stands for the store the
    -- evaluation was given.
    ValuePath
  | -- | The host's: what the host has there.
    HostPath

-- | The walk of 'walkPath' and 'walkHostPath'.
walkOver ::
  (Monad m) =>
  WalkedPath ->
  PathRules ->
  SymlinkResolution ->
  ([ByteString] -> ByteString -> Either e ()) ->
  (ByteString -> m (Maybe ByteString)) ->
  ByteString ->
  m (Either (WalkStop e) ByteString)
walkOver walked rules mode refusalAt readLink path = go mostLinks [] (bytesComponents path)
  where
    -- Upstream's reader of the host's paths counts a link before it holds
    -- the count to the bound, so there the link of that number is refused.
    mostLinks = case walked of
      ValuePath -> symlinkFollowLimit
      HostPath -> symlinkFollowLimit - 1
    go _ done [] = pure (Right (joined (reverse done)))
    go linksLeft done (component : rest)
      | component == "." = go linksLeft done rest
      | component == ".." = go linksLeft (parentReversed rules done) rest
      | Left refusal <- check prefix = pure (Left (WalkRefused (fromLeft refusal (check (lexicallyFrom rules prefix rest)))))
      | otherwise = do
          target <- if followsLinkAt prefix rest then readLink (joined prefix) else pure Nothing
          case target >>= linkTarget rules of
            Nothing -> go linksLeft prefixReversed rest
            Just _ | linksLeft <= 0 -> pure (Left WalkLoops)
            Just (AbsoluteTarget spliced) -> go (linksLeft - 1) [] (restartedAt walked rules prefix spliced ++ rest)
            Just (RelativeTarget spliced) -> go (linksLeft - 1) done (spliced ++ rest)
      where
        prefixReversed = component : done
        prefix = reverse prefixReversed
    followsLinkAt prefix rest =
      not (standsForStore (prefix ++ rest) prefix) && (mode == ResolveFull || not (null rest))
    standsForStore = case walked of
      ValuePath -> storeRootPrefix
      HostPath -> \_ _ -> False
    check components = refusalAt components (joined components)
    joined = joinUnder rules

-- | The components above the last, of a path kept last component first.
-- A root is above itself, and on Windows a drive is a root.
parentReversed :: PathRules -> [ByteString] -> [ByteString]
parentReversed rules reversed = case (rules, reversed) of
  (WindowsPaths, [drive]) | isDriveBytes drive -> reversed
  _ -> drop 1 reversed

-- | Where an absolute target starts, as components, for a link at the
-- path given.  On Windows a rooted target that names no drive
-- (@\\dir\\file@) is on the drive of the link itself, as Windows
-- resolves it, so it takes the drive the link's own path leads with.
-- Store text is the exception in an evaluation's path: it names the store
-- the evaluation was given wherever that is kept, and a link in the store,
-- whose path leads with no drive, is on the drive every rooted path with
-- none is read on ('Nix.Store.Path.qualifyPathText').
restartedAt :: WalkedPath -> PathRules -> [ByteString] -> [ByteString] -> [ByteString]
restartedAt walked rules link target = case (rules, link) of
  (WindowsPaths, drive : _)
    | isDriveBytes drive, not (any isDriveBytes (take 1 target)), not namesStore -> drive : target
  _ -> target
  where
    namesStore = case walked of
      ValuePath -> storeDirComponents `isPrefixOf` target
      HostPath -> False

-- | The symlink upstream's accessor refuses above a path it lstats or
-- reads the link of in place: it opens the directory above the path
-- with no symlink on the way.  Given the host whose path it is and
-- whether an ancestor is a link, the answer is the directory above the
-- path and the first of its ancestors, from the root, that is one, or
-- 'Nothing' when none is.  The ancestors are those below the root, a
-- Windows path's from its drive's root ('joinComponents').  For a path
-- in the store the canonical store directory and its ancestors are not
-- asked about ('storeRootPrefix'): upstream's store accessor has the
-- store directory for its root and looks only beneath it.
symlinkedAncestor :: (Monad m) => Host -> (Text -> m Bool) -> Text -> m (Maybe (Text, Text))
symlinkedAncestor host isLink path = case unsnoc ancestors of
  Nothing -> pure Nothing
  Just (_, parent) -> do
    link <- firstLink ancestors
    pure ((,) parent <$> link)
  where
    components = pathComponents host path
    ancestors = [joinComponents host prefix | n <- [1 .. length components - 1], let prefix = take n components, beneathRoot prefix]
    beneathRoot prefix = not (storeRootPrefix (utf8 components) (utf8 prefix))
    utf8 = map TE.encodeUtf8
    firstLink [] = pure Nothing
    firstLink (ancestor : deeper) = do
      found <- isLink ancestor
      if found then pure (Just ancestor) else firstLink deeper

-- | Upstream's bound on symlinks followed while resolving one path.
symlinkFollowLimit :: Int
symlinkFollowLimit = 1024

-- | The file that stands for a directory where an import is given one.
directoryExpression :: Text
directoryExpression = "default.nix"

-- | Where the links an import follows leave its path ('followExprLinks').
data ExprPath = ExprPath
  { -- | The path as the import names its file from here on: the name
    -- its positions carry, its value is kept under, and whose directory
    -- the file's relative paths start from.  The directories above keep
    -- the names they were given, links or not.
    exprPathNamed :: !ByteString,
    -- | Where that name was found: the directory above with its links
    -- followed, and the name in it, which is no link.
    exprPathFound :: !ByteString
  }
  deriving (Eq, Show)

-- | The links upstream's @resolveExprPath@ (eval.cc at 2.36.0) follows
-- in the path an import is given, an absolute one as its bytes
-- ('bytesComponents'): while the
-- path is itself a link it becomes the link's target, so that the
-- relative paths in the file start beside the file and not beside a
-- link to it.  Only the last component is ever followed.  A round finds
-- the path in place, in the directory above it with its links followed
-- (the first action), and reads the link there (the second, which fails when
-- nothing is there).  The target is
-- taken lexically, as @CanonPath@ takes one, against the directory above
-- as it is named and not as it was found: a @..@ in it leaves a
-- directory by the name it was reached by, where a walk
-- ('walkPath') leaves it by where its links lead.
--
-- The rounds are bounded ('exprLinkRounds'), and 'Left' is the path the
-- bound was reached at.  A target no path names ('linkTarget') is not
-- followed, and the store directory is not read as a link, as in a walk
-- ('storeRootPrefix').  A rooted target starts where a walk starts one
-- ('restartedAt'), from the place the link was found at.  On Windows a
-- drive is a root, with nothing above it and no link to read, where it
-- leads the path, and a name anywhere else, as in a walk ('PathRules').
followExprLinks ::
  (Monad m) =>
  PathRules ->
  (ByteString -> m ByteString) ->
  (ByteString -> m (Maybe ByteString)) ->
  ByteString ->
  m (Either ByteString ExprPath)
followExprLinks rules findInPlace readLink = go (1 :: Int) . lexicallyFrom rules [] . bytesComponents
  where
    go rounds components = case unsnoc components of
      Nothing -> pure (Right (ExprPath named named))
      Just ([], drive)
        | WindowsPaths <- rules, isDriveBytes drive -> pure (Right (ExprPath named named))
      Just (above, _)
        | rounds >= exprLinkRounds -> pure (Left named)
        | otherwise -> do
            found <- findInPlace named
            let foundComponents = bytesComponents found
            target <- if storeRootPrefix foundComponents foundComponents then pure Nothing else readLink found
            case target >>= linkTarget rules of
              Nothing -> pure (Right (ExprPath named found))
              Just (AbsoluteTarget spliced) -> go (rounds + 1) (lexicallyFrom rules [] (restartedAt ValuePath rules foundComponents spliced))
              Just (RelativeTarget spliced) -> go (rounds + 1) (lexicallyFrom rules above spliced)
      where
        named = joinUnder rules components

-- | Upstream's bound on the rounds of 'followExprLinks', its
-- @maxFollow@.  A round is counted before it looks
-- (@++followCount >= maxFollow@), so the round of that number is the one
-- refused: a path that is a chain of 1022 links is followed to its end,
-- and one of 1023 is refused once they are followed.
exprLinkRounds :: Int
exprLinkRounds = 1024

-- | Upstream's refusal, from the accessor's error callback in @eval.cc@.
forbiddenPathMessage :: EvalPolicy -> Text -> Text
forbiddenPathMessage policy path =
  "access to absolute path '" <> path <> "' is forbidden " <> modeInformation policy

-- ---------------------------------------------------------------------------
-- Allowed URIs
-- ---------------------------------------------------------------------------

-- | Upstream @isAllowedURI@ (@eval.cc@ at 2.24.9): a URI is allowed when
-- it equals a prefix, or extends a prefix at a @/@ boundary (the prefix
-- ends in @/@, or the URI's next character is @/@), or the prefix is a
-- bare scheme ending in @:@.  @https://github.co@ therefore does not
-- admit @https://github.com@.
isAllowedUri :: [Text] -> Text -> Bool
isAllowedUri prefixes uri = any admits prefixes
  where
    admits prefix =
      uri == prefix
        || ( T.length uri > T.length prefix
               && not (T.null prefix)
               && T.isPrefixOf prefix uri
               && ( T.isSuffixOf "/" prefix
                      || T.isPrefixOf "/" (T.drop (T.length prefix) uri)
                      || isJustSchemePrefix prefix
                  )
           )

-- | Upstream @isJustSchemePrefix@: a scheme name followed by a colon and
-- nothing else, the scheme spelled as @url-parts.hh@ allows
-- (@[a-z][a-z0-9+.-]*@).
isJustSchemePrefix :: Text -> Bool
isJustSchemePrefix prefix = case T.unsnoc prefix of
  Just (scheme, ':') -> isValidSchemeName scheme
  _ -> False

isValidSchemeName :: Text -> Bool
isValidSchemeName scheme = case T.uncons scheme of
  Just (leading, rest) -> isAsciiLower leading && T.all schemeChar rest
  Nothing -> False
  where
    schemeChar c = isAsciiLower c || isDigit c || c `elem` schemePunctuation

-- | The punctuation a scheme name may carry after its first character.
schemePunctuation :: [Char]
schemePunctuation = "+.-"

-- | Whether restricted evaluation lets a fetch reach a URI, as upstream
-- decides it: nothing is checked unless @restrict-eval@ is on; an allowed
-- URI passes; a URI that is a path is checked against the allowed paths
-- instead, and so is a @file://@ URL upstream's URL parser takes
-- ('fileUrlParses'), by the path upstream's own reading of the URL names
-- ('fileUrlPath').  Any other @file://@ URL is refused, as is anything
-- else.  The path is read by the rules of the host the given store
-- directory is on ('storeDirHost'), and checked on the drive the store
-- directory puts it on ('qualifyPathText'), the one the fetch reads it
-- from.
--
-- One check is not upstream's.  The transfer that reads the file reads
-- the URL by its own rules ('fileUrlRead'), and upstream checks the one
-- path and reads the other, so a URL with an empty segment before a
-- @..@ passes the check for a path inside an allowed root and is read
-- outside it.  Here the path the transfer reads is held to the allowed
-- paths as well, and one outside them is refused under its own name:
-- stricter than upstream, and never looser.
uriAccess :: StoreDir -> EvalPolicy -> AllowedPaths -> Text -> Either Text ()
uriAccess storeDir policy allowed uri
  | not (epRestrictEval policy) = Right ()
  | isAllowedUri (epAllowedUris policy) uri = Right ()
  | T.isPrefixOf "/" uri = pathAccess uri
  | Just path <- fileUrlPath storeDir uri, fileUrlParses storeDir uri = pathAccess path >> readAccess
  | otherwise = Left (forbiddenUriMessage uri)
  where
    pathAccess path =
      let canonical = qualifyPathText storeDir (canonPathValueOn storeHost path)
       in if isAllowedPath allowed canonical then Right () else Left (forbiddenPathMessage policy canonical)
    -- A URL the transfer takes no file from reads nothing, and the fetch
    -- refuses it in the transfer's words.  A path it reads is checked by
    -- its text: one with no UTF-8 reading is no path the allowed paths
    -- hold, and one that is not rooted would be checked at one place and
    -- opened at another.  On a store with a drive a path that leads with
    -- two separators is opened as a network share, which no allowed
    -- path names (a path value never leads with two), so it is refused
    -- as it is spelled.
    readAccess = case fileUrlRead storeDir uri of
      Just (Right file) -> case TE.decodeUtf8' (frPath file) of
        Right path
          | WindowsHost <- storeHost, isNetworkPath (frPath file) -> Left (forbiddenPathMessage policy path)
          | isAbsolutePath storeHost path -> pathAccess path
        _ -> Left (forbiddenUriMessage uri)
      _ -> Right ()
    storeHost = storeDirHost storeDir

-- | What a local file URL begins with, its path or its drive after it.
fileUrlPrefix :: Text
fileUrlPrefix = "file://"

-- | The path a @file://@ URL names as upstream's own URL parser reads
-- it (@urlPathToPath@ in url.cc), which restricted evaluation checks once
-- it has made it canonical ('uriAccess', @checkURI@ in eval.cc) and the
-- tarball fetcher asks the file system about: 'Nothing' for a URL of any
-- other scheme, and for one that names no local path so.  The query and
-- the fragment are not part of the path.  The authority is empty; on a
-- Windows store a drive may stand in its place (@file://C:/...@).  The
-- path is percent-decoded, naming nothing when it decodes to a NUL or to
-- bytes that are not UTF-8, and its dot segments are kept.  On a Windows
-- store the decoded path loses a leading slash that a drive follows
-- (@file:\/\/\/C:\/...@, the URL upstream writes for a drive's path), as
-- @urlPathToPath@ reads a drive in the first segment; a path with no
-- drive is named on the store's drive ('qualifyPathText').
--
-- The transfer that reads the file reads the URL by curl's rules, which
-- are others ('fileUrlRead').
fileUrlPath :: StoreDir -> Text -> Maybe Text
fileUrlPath storeDir url = T.stripPrefix fileUrlPrefix url >>= located . T.takeWhile (`notElem` urlPathEnds)
  where
    located spelled = do
      decoded <- localPart spelled >>= percentDecoded
      if T.null decoded
        then Nothing
        else Just (qualifyPathText storeDir (fromDrive decoded))
    storeHost = storeDirHost storeDir
    fromDrive path = case T.stripPrefix "/" path of
      Just afterRoot | leadsWithDrive storeHost afterRoot -> afterRoot
      _ -> path
    localPart spelled
      | leadsWithDrive storeHost spelled = Just spelled
      | otherwise = case T.break (== '/') spelled of
          (authority, path) | T.null authority -> Just path
          _ -> Nothing

-- | Whether upstream's URL parser takes a @file://@ URL as naming a local
-- path, which upstream's restricted evaluation requires before it checks
-- the path: an empty authority, a path, query and fragment spelled in the
-- characters RFC 3986 allows in each or in escapes of two hex digits, and
-- no path segment that decodes to a @/@ or a NUL.  On a Windows store a
-- drive in the authority's place is that drive's path, as 'fileUrlPath'
-- reads it.  The transfer that reads the file is laxer on all three, so a
-- URL this refuses may still be fetched where evaluation is not
-- restricted.
fileUrlParses :: StoreDir -> Text -> Bool
fileUrlParses storeDir url = maybe False parses (T.stripPrefix fileUrlPrefix url)
  where
    parses rest =
      let (beforeFragment, fragment) = T.break (== fragmentStart) rest
          (spelled, query) = T.break (== queryStart) beforeFragment
       in maybe False (all (spelledIn pathChar segmentRefusedBytes) . T.splitOn "/") (pathOf spelled)
            && spelledIn queryChar [] (T.drop 1 query)
            && spelledIn queryChar [] (T.drop 1 fragment)
    pathOf spelled
      | leadsWithDrive (storeDirHost storeDir) spelled = Just spelled
      | otherwise = case T.break (== '/') spelled of
          (authority, path) | T.null authority -> Just path
          _ -> Nothing
    pathChar char = isAsciiLower char || isAsciiUpper char || isDigit char || char `elem` urlPathPunctuation
    queryChar char = pathChar char || char `elem` urlQueryPunctuation

-- | Whether a URL component is spelled in the characters it may hold and
-- in escapes of two hex digits, none of which decodes to one of the given
-- bytes.
spelledIn :: (Char -> Bool) -> [Int] -> Text -> Bool
spelledIn allowed refused = go . T.unpack
  where
    go chars = case chars of
      '%' : high : low : rest | [(value, "")] <- readHex [high, low] -> value `notElem` refused && go rest
      '%' : _ -> False
      char : rest -> allowed char && go rest
      [] -> True

-- | What a path segment may not decode to: a separator, or a NUL.
segmentRefusedBytes :: [Int]
segmentRefusedBytes = [ord '/', 0]

-- | The punctuation RFC 3986 allows in a path segment as it is: the
-- unreserved marks, the sub-delimiters, a colon and an at sign.
urlPathPunctuation :: [Char]
urlPathPunctuation = "-._~!$&'()*+,;=:@"

-- | What a query or a fragment may hold beyond a path segment's
-- characters.
urlQueryPunctuation :: [Char]
urlQueryPunctuation = "/?"

-- | Where a URL's path ends: at its query or its fragment.
urlPathEnds :: [Char]
urlPathEnds = [queryStart, fragmentStart]

-- | A URL path with each @%XX@ escape decoded to its byte
-- ('percentDecodedBytes'), read as UTF-8.  A NUL, or bytes that are not
-- UTF-8, name no path the allowed paths hold.
percentDecoded :: Text -> Maybe Text
percentDecoded encoded
  | BS.elem 0 bytes = Nothing
  | otherwise = either (const Nothing) Just (TE.decodeUtf8' bytes)
  where
    bytes = percentDecodedBytes (TE.encodeUtf8 encoded)

-- | Upstream's refusal of a URI restricted evaluation does not let a fetch
-- reach.
forbiddenUriMessage :: Text -> Text
forbiddenUriMessage uri = "access to URI '" <> uri <> "' is forbidden in restricted mode"
