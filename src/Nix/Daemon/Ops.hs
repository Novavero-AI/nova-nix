{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | The operations a daemon serves, as upstream's daemon reads and judges
-- them: what each one reads before its work begins ('getRequest'), what a
-- client the daemon does not trust may not ask ('authorize'), what a
-- client's settings change for its connection ('applyClientSettings'),
-- and what the store must provide to serve them, a t'DaemonStore' in the
-- protocol's own terms.  "Nix.Daemon.Connection" runs them on a
-- connection.
--
-- The operations served are the ones upstream's clients send for
-- building, substituting, copying, querying and collecting with a
-- daemon as their store.  Any other operation code is refused as
-- upstream refuses one it does not know.
--
-- The messages nova-nix composes are plain: upstream's formatter puts
-- colour around the values it interpolates and around the lead of some of
-- its reports, and none of it is in a message composed here.  The bytes
-- written to a build log keep the colour their writer, a builder or a
-- builtin, put in them.
module Nix.Daemon.Ops
  ( -- * Requests
    Request (..),
    getRequest,
    putRequest,
    getUploadPathInfo,
    putUploadPathInfo,
    Substitute (..),
    Repair (..),
    CheckSigs (..),
    CheckContents (..),
    Liveness (..),
    RootCensoring (..),
    AddToStoreRequest (..),
    GCRequest (..),

    -- ** The versions requests change at
    substituteFlagSince,
    framedAddToStoreSince,
    framedAddToStoreNarSince,
    queryMissingSince,
    outputMapSince,
    buildResultsSince,

    -- * Trust
    BuilderAccount (..),
    builderAccountFor,
    serviceBuilderAccount,
    Authorization (..),
    authorize,
    rootCensoring,

    -- * Client settings
    ClientSettings (..),
    unsetCores,
    getClientSettings,
    putClientSettings,
    ConnectionSettings (..),
    applyClientSettings,

    -- * The store
    DaemonStore (..),
    Work (..),
    LogEvent (..),
    logVerbosity,
    storeActivity,
    activityStart,
    Intake (..),
    DumpUpload (..),
    daemonError,
    daemonErrorBytes,

    -- * Archives in uploads
    NarBoundary (..),
    narSizeBoundary,
  )
where

import Control.Monad (replicateM, replicateM_, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.ByteString.Builder (Builder)
import qualified Data.ByteString.Char8 as BS8
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word64)
import Nix.Builder.BuildUser (ProcessPrivilege (CanStartAsAccount), classifyPrivileges, privilegesBeyondChangeNotify)
import Nix.Config (ConfigAssignment (..), NixConfig (..), applyAssignment)
import Nix.Daemon.Protocol
  ( Activity (..),
    ActivityId (..),
    BuildMode (..),
    ContentAddressMethod,
    DaemonError (..),
    DerivedPath,
    Field (..),
    GCAction (..),
    GCPaths (..),
    GCResult,
    KeyedBuildResult,
    Missing,
    OutputName,
    ResultType,
    Signature,
    Trust (..),
    UnkeyedValidPathInfo (..),
    ValidPathInfo (..),
    Verbosity (..),
    Version (..),
    VersionNumber (..),
    actBuild,
    actCopyPath,
    actSubstitute,
    defaultExitStatus,
    errorVerbosity,
    featureDeleteDeadSpecificReferrers,
    getBuildMode,
    getDerivedPath,
    getGCAction,
    getGCPaths,
    getSignatureSet,
    getStorePath,
    getStorePathSet,
    getValidPathInfo,
    putBuildMode,
    putDerivedPath,
    putGCAction,
    putGCPaths,
    putSignatureSet,
    putStorePath,
    putStorePathSet,
    putValidPathInfo,
  )
import Nix.Daemon.Wire (Decoder, getBool, getBytes, getList, getWord32, getWord64, malformed, putBool, putBytes, putNum)
import Nix.Host (Host (..))
import Nix.Logger (ActivityStart (..), Level (..), activityText, checkingVerb, indentedUnder)
import Nix.Store.Path (StoreDir, StorePath, parseStorePath, storePathToText)
#if defined(mingw32_HOST_OS)
import Nix.HostPath (absolutePath, hostPathBytes, hostPathFromBytes)
import qualified System.OsPath as OP
#endif

-- ---------------------------------------------------------------------------
-- Requests
-- ---------------------------------------------------------------------------

-- | Whether a query first substitutes the paths it asks about.
data Substitute = NoSubstitute | Substitute
  deriving (Eq, Show)

-- | Whether an import replaces the contents of a path that is valid.
data Repair = NoRepair | Repair
  deriving (Eq, Show)

-- | Whether an import holds a path to the signatures the store trusts.
data CheckSigs = CheckSigs | NoCheckSigs
  deriving (Eq, Show)

-- | Whether a verification of the store reads each path's contents.
data CheckContents = SkipContents | CheckContents
  deriving (Eq, Show)

-- | Whether a collection takes live paths for dead ones, which upstream's
-- daemon refuses every client.
data Liveness = KeepLiveness | IgnoreLiveness
  deriving (Eq, Show)

-- | Whether the roots a client is shown name what holds them, or hide
-- the names upstream calls privacy-sensitive (a temporary root's owner,
-- a process's open file).
data RootCensoring = ShowRoots | CensorRoots
  deriving (Eq, Show)

-- | An upload of a dump to make a content-addressed path from, as far as
-- it is read before its work begins.  Its method is parsed once that work
-- has begun, as upstream parses it.
data AddToStoreRequest = AddToStoreRequest
  { -- | The name of the path to make, as the client sent it.
    atsName :: !ByteString,
    -- | The method and algorithm, spelled as the client sent them.
    atsMethod :: !ByteString,
    -- | The paths the dump refers to.
    atsReferences :: !(Set StorePath),
    -- | Whether a valid path's contents are replaced.
    atsRepair :: !Repair
  }
  deriving (Eq, Show)

-- | A collection, as far as the store performs it.
data GCRequest = GCRequest
  { -- | What it does.
    gcAction :: !GCAction,
    -- | Which paths it considers.
    gcPaths :: !GCPaths,
    -- | How many bytes it may free before it stops: the sweep ends after
    -- the deletion that takes the total above it, and a collection of
    -- the whole store that may free 0 does nothing.  Upstream's client
    -- sends the largest number to set no limit.
    gcMaxFreed :: !Word64
  }
  deriving (Eq, Show)

-- | An operation a client asks of the daemon, with what it sends before
-- the daemon begins its work.  An upload's bytes follow its request.
data Request
  = -- | Settings for the rest of the connection.
    SetOptions !ClientSettings
  | -- | Whether a path is valid.
    IsValidPath !StorePath
  | -- | Which of the paths are valid.
    QueryValidPaths !(Set StorePath) !Substitute
  | -- | Which of the paths a substituter offers.
    QuerySubstitutablePaths !(Set StorePath)
  | -- | The valid paths that refer to a path.
    QueryReferrers !StorePath
  | -- | The valid derivations that output a path.
    QueryValidDerivers !StorePath
  | -- | A derivation's outputs and the paths they have, where known.
    QueryDerivationOutputMap !StorePath
  | -- | Every valid path.
    QueryAllValidPaths
  | -- | What the store records of a path.
    QueryPathInfo !StorePath
  | -- | What realising the paths would build, substitute or not find.
    QueryMissing ![DerivedPath]
  | -- | Make a content-addressed path from a dump that follows.
    AddToStore !AddToStoreRequest
  | -- | Import a path from the NAR that follows.
    AddToStoreNar !ValidPathInfo !Repair !CheckSigs
  | -- | Import the paths that follow, each its info and its NAR.
    AddMultipleToStore !Repair !CheckSigs
  | -- | Realise the paths.
    BuildPaths ![DerivedPath] !BuildMode
  | -- | Realise the paths, with each one's result.
    BuildPathsWithResults ![DerivedPath] !BuildMode
  | -- | Make a path valid, substituting it if need be.
    EnsurePath !StorePath
  | -- | Keep a path from collection while the connection lasts.
    AddTempRoot !StorePath
  | -- | Keep what a link names from collection while the link exists.
    AddIndirectRoot !ByteString
  | -- | The roots that keep paths from collection.
    FindRoots
  | -- | Collect garbage.
    CollectGarbage !GCRequest !Liveness
  | -- | Share identical files in the store.
    OptimiseStore
  | -- | Check the store's consistency.
    VerifyStore !CheckContents !Repair
  | -- | Add signatures to a path's info.
    AddSignatures !StorePath !(Set Signature)
  | -- | A path's NAR serialisation.
    NarFromPath !StorePath
  deriving (Eq, Show)

-- | The operations served, each with its code on the wire.
data Op
  = OpIsValidPath
  | OpQueryReferrers
  | OpAddToStore
  | OpBuildPaths
  | OpEnsurePath
  | OpAddTempRoot
  | OpAddIndirectRoot
  | OpFindRoots
  | OpSetOptions
  | OpCollectGarbage
  | OpQueryAllValidPaths
  | OpQueryPathInfo
  | OpQueryValidPaths
  | OpQuerySubstitutablePaths
  | OpQueryValidDerivers
  | OpOptimiseStore
  | OpVerifyStore
  | OpAddSignatures
  | OpNarFromPath
  | OpAddToStoreNar
  | OpQueryMissing
  | OpQueryDerivationOutputMap
  | OpAddMultipleToStore
  | OpBuildPathsWithResults
  deriving (Eq, Show, Enum, Bounded)

-- | An operation's code.
opCode :: Op -> Word32
opCode = \case
  OpIsValidPath -> 1
  OpQueryReferrers -> 6
  OpAddToStore -> 7
  OpBuildPaths -> 9
  OpEnsurePath -> 10
  OpAddTempRoot -> 11
  OpAddIndirectRoot -> 12
  OpFindRoots -> 14
  OpSetOptions -> 19
  OpCollectGarbage -> 20
  OpQueryAllValidPaths -> 23
  OpQueryPathInfo -> 26
  OpQueryValidPaths -> 31
  OpQuerySubstitutablePaths -> 32
  OpQueryValidDerivers -> 33
  OpOptimiseStore -> 34
  OpVerifyStore -> 35
  OpAddSignatures -> 37
  OpNarFromPath -> 38
  OpAddToStoreNar -> 39
  OpQueryMissing -> 40
  OpQueryDerivationOutputMap -> 41
  OpAddMultipleToStore -> 44
  OpBuildPathsWithResults -> 46

-- | The operations served, by code.
opsByCode :: Map Word32 Op
opsByCode = Map.fromList [(opCode op, op) | op <- [minBound .. maxBound]]

-- | The version an upload's path info is read and written at, whatever
-- version was agreed: the one that carries it whole.
uploadInfoVersion :: Version
uploadInfoVersion = Version (VersionNumber 1 16) Set.empty

-- | The info an upload sends for a path, which upstream reads as the
-- version that carries it whole sends it, whatever version was agreed.
getUploadPathInfo :: StoreDir -> Decoder ValidPathInfo
getUploadPathInfo storeDir = getValidPathInfo storeDir uploadInfoVersion

-- | Write the info an upload sends for a path.
putUploadPathInfo :: StoreDir -> ValidPathInfo -> Builder
putUploadPathInfo storeDir = putValidPathInfo storeDir uploadInfoVersion

-- | A query's substitute flag is sent from this version.
substituteFlagSince :: VersionNumber
substituteFlagSince = VersionNumber 1 27

-- | AddToStore sends a method and a framed dump from this version, and an
-- unframed NAR before it.
framedAddToStoreSince :: VersionNumber
framedAddToStoreSince = VersionNumber 1 25

-- | AddToStoreNar sends its NAR framed from this version, and before it
-- either unframed or on the daemon's request.
framedAddToStoreNarSince :: VersionNumber
framedAddToStoreNarSince = VersionNumber 1 23

-- | The versions from which upstream's client asks a daemon what
-- realising some paths would take (QueryMissing), a derivation's outputs
-- and their paths (QueryDerivationOutputMap), and each path's build
-- result (BuildPathsWithResults).  Below each, it works the answer out
-- from other operations itself.
queryMissingSince, outputMapSince, buildResultsSince :: VersionNumber
queryMissingSince = VersionNumber 1 19
outputMapSince = VersionNumber 1 22
buildResultsSince = VersionNumber 1 34

-- | Upstream's refusal of a form older than this daemon reads, in which
-- an upload is not framed.
unframedRefusal :: Text -> VersionNumber -> Text
unframedRefusal name gate = name <> " before protocol 1." <> T.pack (show (vnMinor gate)) <> " is not supported by this daemon"

-- | The request an operation code names, read as upstream's daemon reads
-- it before the operation's work begins, or 'Nothing' for a code this
-- daemon does not serve.  A form older than this daemon reads, in which
-- an upload is not framed, is refused as the request begins.
getRequest :: StoreDir -> Version -> Word32 -> Maybe (Decoder Request)
getRequest storeDir version code = requestFor <$> Map.lookup code opsByCode
  where
    path = getStorePath storeDir
    paths = getStorePathSet storeDir
    derivedPaths = getList (getDerivedPath storeDir version)
    since gate = versionNumber version >= gate
    requestFor = \case
      OpSetOptions -> SetOptions <$> getClientSettings
      OpIsValidPath -> IsValidPath <$> path
      OpQueryValidPaths ->
        QueryValidPaths <$> paths <*> (if since substituteFlagSince then substituteFrom <$> intFlag else pure NoSubstitute)
      OpQuerySubstitutablePaths -> QuerySubstitutablePaths <$> paths
      OpQueryReferrers -> QueryReferrers <$> path
      OpQueryValidDerivers -> QueryValidDerivers <$> path
      OpQueryDerivationOutputMap -> QueryDerivationOutputMap <$> path
      OpQueryAllValidPaths -> pure QueryAllValidPaths
      OpQueryPathInfo -> QueryPathInfo <$> path
      OpQueryMissing -> QueryMissing <$> derivedPaths
      OpAddToStore
        | since framedAddToStoreSince ->
            fmap AddToStore $
              AddToStoreRequest <$> getBytes <*> getBytes <*> paths <*> (repairFrom <$> getBool)
        | otherwise -> unframedForm "AddToStore" framedAddToStoreSince
      OpAddToStoreNar
        | since framedAddToStoreNarSince ->
            AddToStoreNar <$> getUploadPathInfo storeDir <*> (repairFrom <$> getBool) <*> (checkSigsFrom <$> getBool)
        | otherwise -> unframedForm "AddToStoreNar" framedAddToStoreNarSince
      OpAddMultipleToStore -> AddMultipleToStore . repairFrom <$> getBool <*> (checkSigsFrom <$> getBool)
      OpBuildPaths -> BuildPaths <$> derivedPaths <*> getBuildMode
      OpBuildPathsWithResults -> BuildPathsWithResults <$> derivedPaths <*> getBuildMode
      OpEnsurePath -> EnsurePath <$> path
      OpAddTempRoot -> AddTempRoot <$> path
      OpAddIndirectRoot -> getBytes >>= either malformed (pure . AddIndirectRoot) . absoluteLink
      OpFindRoots -> pure FindRoots
      OpCollectGarbage -> getCollectGarbage storeDir version
      OpOptimiseStore -> pure OptimiseStore
      OpVerifyStore -> VerifyStore . checkContentsFrom <$> getBool <*> (repairFrom <$> getBool)
      OpAddSignatures -> AddSignatures <$> path <*> getSignatureSet
      OpNarFromPath -> NarFromPath <$> path
    unframedForm name gate = malformed (unframedRefusal name gate)

-- | The operation a request is.
requestOp :: Request -> Op
requestOp = \case
  SetOptions _ -> OpSetOptions
  IsValidPath _ -> OpIsValidPath
  QueryValidPaths _ _ -> OpQueryValidPaths
  QuerySubstitutablePaths _ -> OpQuerySubstitutablePaths
  QueryReferrers _ -> OpQueryReferrers
  QueryValidDerivers _ -> OpQueryValidDerivers
  QueryDerivationOutputMap _ -> OpQueryDerivationOutputMap
  QueryAllValidPaths -> OpQueryAllValidPaths
  QueryPathInfo _ -> OpQueryPathInfo
  QueryMissing _ -> OpQueryMissing
  AddToStore _ -> OpAddToStore
  AddToStoreNar {} -> OpAddToStoreNar
  AddMultipleToStore _ _ -> OpAddMultipleToStore
  BuildPaths _ _ -> OpBuildPaths
  BuildPathsWithResults _ _ -> OpBuildPathsWithResults
  EnsurePath _ -> OpEnsurePath
  AddTempRoot _ -> OpAddTempRoot
  AddIndirectRoot _ -> OpAddIndirectRoot
  FindRoots -> OpFindRoots
  CollectGarbage _ _ -> OpCollectGarbage
  OptimiseStore -> OpOptimiseStore
  VerifyStore _ _ -> OpVerifyStore
  AddSignatures _ _ -> OpAddSignatures
  NarFromPath _ -> OpNarFromPath

-- | A request as upstream's client writes it: its operation's code, then
-- what 'getRequest' reads before the operation's work begins.  A version
-- that cannot carry the request is refused in upstream's words: an
-- upload whose form is older than a framed one, a derived path the
-- version cannot spell, and, without
-- 'featureDeleteDeadSpecificReferrers', a collection of some paths that
-- deletes other than those, or their referrers.  Below 1.27 a query's
-- substitute flag is not sent, as upstream's client does not send it.
putRequest :: StoreDir -> Version -> Request -> Either Text Builder
putRequest storeDir version request = (putNum (opCode (requestOp request)) <>) <$> body
  where
    since gate = versionNumber version >= gate
    path = putStorePath storeDir
    paths = putStorePathSet storeDir
    derivedPaths targets = (\spelled -> putNum (length targets) <> mconcat spelled) <$> traverse (putDerivedPath storeDir version) targets
    body = case request of
      SetOptions settings -> Right (putClientSettings settings)
      IsValidPath p -> Right (path p)
      QueryValidPaths ps substitute ->
        Right (paths ps <> (if since substituteFlagSince then putBool (substitute == Substitute) else mempty))
      QuerySubstitutablePaths ps -> Right (paths ps)
      QueryReferrers p -> Right (path p)
      QueryValidDerivers p -> Right (path p)
      QueryDerivationOutputMap p -> Right (path p)
      QueryAllValidPaths -> Right mempty
      QueryPathInfo p -> Right (path p)
      QueryMissing targets -> derivedPaths targets
      AddToStore upload
        | since framedAddToStoreSince ->
            Right (putBytes (atsName upload) <> putBytes (atsMethod upload) <> paths (atsReferences upload) <> putBool (atsRepair upload == Repair))
        | otherwise -> Left (unframedRefusal "AddToStore" framedAddToStoreSince)
      AddToStoreNar info repair checkSigs
        | since framedAddToStoreNarSince ->
            Right (putUploadPathInfo storeDir info <> putBool (repair == Repair) <> putBool (checkSigs == NoCheckSigs))
        | otherwise -> Left (unframedRefusal "AddToStoreNar" framedAddToStoreNarSince)
      AddMultipleToStore repair checkSigs -> Right (putBool (repair == Repair) <> putBool (checkSigs == NoCheckSigs))
      BuildPaths targets mode -> (<> putBuildMode mode) <$> derivedPaths targets
      BuildPathsWithResults targets mode -> (<> putBuildMode mode) <$> derivedPaths targets
      EnsurePath p -> Right (path p)
      AddTempRoot p -> Right (path p)
      AddIndirectRoot link -> Right (putBytes link)
      FindRoots -> Right mempty
      CollectGarbage (GCRequest action considered maxFreed) liveness ->
        (\pathsSent -> putGCAction action <> pathsSent <> putBool (liveness == IgnoreLiveness) <> putNum maxFreed <> obsoleteFields)
          <$> collectedPaths action considered
      OptimiseStore -> Right mempty
      VerifyStore contents repair -> Right (putBool (contents == CheckContents) <> putBool (repair == Repair))
      AddSignatures p sigs -> Right (path p <> putSignatureSet sigs)
      NarFromPath p -> Right (path p)
    obsoleteFields = mconcat (replicate obsoleteCollectionFields (putNum obsoleteWord))
    collectedPaths action considered
      | Set.member featureDeleteDeadSpecificReferrers (versionFeatures version) = Right (putGCPaths storeDir considered)
      | otherwise = case considered of
          WholeStore -> Right (paths Set.empty)
          SpecificPaths specific referrers
            | action /= DeleteSpecific -> Left "Your daemon version is too old to support garbage collecting a specific set of paths"
            | referrers -> Left "Your daemon version is too old to support deleting referrers."
            | otherwise -> Right (paths specific)

-- | The value upstream's client sends in each obsolete field.
obsoleteWord :: Word64
obsoleteWord = 0

-- | A flag upstream reads as an @unsigned int@ and takes as set when it is
-- not 0.
intFlag :: Decoder Bool
intFlag = (/= 0) <$> getWord32

substituteFrom :: Bool -> Substitute
substituteFrom set = if set then Substitute else NoSubstitute

repairFrom :: Bool -> Repair
repairFrom set = if set then Repair else NoRepair

-- | A client's flag that the signatures need not be checked.
checkSigsFrom :: Bool -> CheckSigs
checkSigsFrom dontCheck = if dontCheck then NoCheckSigs else CheckSigs

checkContentsFrom :: Bool -> CheckContents
checkContentsFrom set = if set then CheckContents else SkipContents

-- | A collection's request.  Without 'featureDeleteDeadSpecificReferrers'
-- its paths are a bare set: none means the whole store, unless the action
-- is to delete the paths given, and a collection of the dead limited to
-- some paths is refused once everything is read.  The three numbers after
-- the limit are obsolete.
getCollectGarbage :: StoreDir -> Version -> Decoder Request
getCollectGarbage storeDir version = do
  action <- getGCAction
  considered <-
    if withFeature
      then getGCPaths storeDir
      else bareSet action <$> getStorePathSet storeDir
  liveness <- (\ignore -> if ignore then IgnoreLiveness else KeepLiveness) <$> getBool
  maxFreed <- getWord64
  replicateM_ obsoleteCollectionFields getWord32
  when (action == DeleteDead && specific considered && not withFeature) $
    malformed "Garbage collecting specific paths requested but it is not supported by the negotiated protocol"
  pure (CollectGarbage (GCRequest action considered maxFreed) liveness)
  where
    withFeature = Set.member featureDeleteDeadSpecificReferrers (versionFeatures version)
    bareSet action given
      | action /= DeleteSpecific && Set.null given = WholeStore
      | otherwise = SpecificPaths given False
    specific = \case
      SpecificPaths _ _ -> True
      WholeStore -> False

-- | How many obsolete numbers follow a collection's limit.
obsoleteCollectionFields :: Int
obsoleteCollectionFields = 3

-- | A link's path made absolute and collapsed lexically, no link followed,
-- or the reason the daemon refuses it.  The refusal fails the request's
-- decoding, so it ends the connection before any work begins, as an
-- argument the daemon cannot read does.
--
-- On POSIX the link is made as upstream's daemon makes it, in the
-- directory its workers run in, @/@: a relative path is taken from @/@.
-- No link is refused.
--
-- On Windows the link is made as a client makes its out-link: read as
-- UTF-8, then collapsed over the host's own separators and roots, @.@
-- dropped and @..@ taking off what precedes it, a drive or a share staying
-- as it is.  A link that is not absolute (without a drive and a
-- separator, or a share; a drive alone as in @C:foo@; or rooted without a
-- drive) is refused: upstream builds no daemon for Windows, so no
-- behaviour is there to match, and the directory a link is relative to
-- would be a guess, since a client's directory is not the daemon's.
absoluteLink :: ByteString -> Either Text ByteString
#if defined(mingw32_HOST_OS)
-- An absolute path takes no base, so 'absolutePath' is given none.
absoluteLink link = case hostPathFromBytes link of
  Just path
    | OP.isAbsolute path,
      Just spelled <- hostPathBytes (absolutePath mempty path) ->
        Right spelled
  _ -> Left ("the link '" <> TE.decodeUtf8Lenient link <> "' is not an absolute Windows path: it needs a drive and a backslash, as in C:\\result, or a UNC share")
#else
absoluteLink link = Right (BS.cons slash (BS.intercalate (BS.singleton slash) (reverse (foldl' step [] (BS.split slash link)))))
  where
    slash = 0x2f
    step kept component
      | BS.null component || component == "." = kept
      | component == ".." = drop 1 kept
      | otherwise = component : kept
#endif

-- ---------------------------------------------------------------------------
-- Trust
-- ---------------------------------------------------------------------------

-- | Which clients a daemon lets run builders for a build, which follows from
-- the account its builds run as.  A client the daemon does not let run
-- builders is still served every output that is valid or that a cache
-- holds, and every build whose builder is a builtin that decodes nothing the
-- client supplies; the daemon refuses it a build that would spawn a program
-- or run a builtin that decodes data the client supplies
-- ("Nix.Daemon.LocalStore"), once the outputs are found neither valid nor
-- substitutable.  A builtin runs in the daemon's own process as its account,
-- where upstream runs one in a sandboxed child as a build user, so one that
-- decodes client data would run that decoding at the daemon's privilege.
data BuilderAccount
  = -- | Every client the daemon admits may have its builders run, as
    -- upstream's daemon builds for each whatever its builds run as: a build
    -- user where the daemon is root on Linux or macOS, and its own account
    -- where it is not.
    AdmittedRunBuilders
  | -- | Only a client the daemon trusts may have its builders run.  A build
    -- that runs as the account the daemon runs as lets a client that could
    -- ask for one run any builder as that account and write the store
    -- paths other clients run, and the rule is the same where the daemon
    -- builds as a build slot.
    OnlyTrustedRunBuilders
  | -- | A service whose token holds both privileges that start a process as
    -- another account: a builder runs as a build account, never as the
    -- service's own account, for every client the daemon admits, one it does
    -- not trust included, as upstream's daemon runs every client's builds as
    -- build users.  A process of the service's own account holds the
    -- service's user, groups and integrity level, so it could take a
    -- privilege that starts a process as any account from the service's
    -- token.  A builtin runs in the daemon's own process whatever a program
    -- would run as, so a client the daemon does not trust has no builtin run
    -- that decodes data it supplies.  A connection whose settings name no
    -- build users has no program run for it, one that is trusted included,
    -- while a builtin runs for a client the daemon trusts.
    RunsInSlots
  | -- | A service that cannot build as a build account and must not build
    -- as its own: its token does not hold both privileges that start a
    -- process as another account, and it either holds a privilege besides
    -- @SeChangeNotifyPrivilege@, one of the two or another, which are the
    -- ones given, or its own configuration does not set
    -- @build-users-group@ to nothing, so nothing said it is to build as its
    -- own account.  No client has a program run, one the daemon trusts
    -- included.  Every builtin runs for a client the daemon trusts, those
    -- that unpack an archive or a NAR a client supplies (unpack and
    -- fetchzip, and a fetch that unpacks) included, since a builtin runs in
    -- the daemon's own process whatever a program would run as.  A client
    -- the daemon does not trust is refused as under
    -- 'OnlyTrustedRunBuilders': a builtin that decodes nothing a client
    -- supplies runs, and one that decodes what a client supplies does not.
    NoProgramsRun ![Text]
  deriving (Eq, Show)

-- | The rule of a daemon on a host.  A Windows daemon that is no service
-- holding the privileges that start a process as another account
-- ('serviceBuilderAccount') builds as the account it runs as, so it lets
-- only a client it trusts have its builders run.
builderAccountFor :: Host -> BuilderAccount
builderAccountFor PosixHost = AdmittedRunBuilders
builderAccountFor WindowsHost = OnlyTrustedRunBuilders

-- | The rule of a daemon that runs as a Windows service, given the names of
-- the privileges its token holds (@Nix.Builder.BuildUser.heldPrivileges@)
-- and the @build-users-group@ its own configuration sets, if it sets one.
-- A service that holds both privileges that start a process as another
-- account builds only as a build slot ('RunsInSlots'), where
-- upstream's root daemon builds as root if its group is empty: a builder
-- that ran as the service's own account could take a privilege that starts
-- a process as any account from the service's token.  A service whose
-- token holds nothing but @SeChangeNotifyPrivilege@, as the registration an
-- earlier release made leaves it, has nothing to take, and builds as its
-- own account where its configuration sets the group to nothing.  Any
-- other service has no program run ('NoProgramsRun'): one that holds one
-- of the two privileges, one that holds another privilege (a registration
-- edited by hand could add @SeImpersonatePrivilege@ or
-- @SeDebugPrivilege@), whose builder could use it, and one that holds
-- nothing else where its configuration does not set the group to nothing.
-- A service the install registers names the privileges in its
-- required-privileges list, and Windows does not start a service whose
-- account lacks one the list names, so a service that does not hold both is
-- one registered by an earlier release, whose list does not name them, or
-- one whose list was edited by hand.
serviceBuilderAccount :: [Text] -> Maybe ByteString -> BuilderAccount
serviceBuilderAccount held group
  | classifyPrivileges held == CanStartAsAccount = RunsInSlots
  | null beyond, Just named <- group, BS.null named = builderAccountFor WindowsHost
  | otherwise = NoProgramsRun beyond
  where
    beyond = privilegesBeyondChangeNotify held

-- | What becomes of a request.
data Authorization
  = -- | The request, as the daemon performs it for this client.
    Permitted !Request
  | -- | Refused before the request's work begins, which ends the
    -- connection.
    RefusedBeforeWork !Text
  | -- | Refused once its work has begun: the client is told, and the
    -- connection goes on.
    RefusedInWork !Text
  deriving (Eq, Show)

-- | Upstream's rules for what a client may ask.  A client the daemon
-- does not trust may not repair (an import's or a build's repair is not
-- atomic), its imports are always held to the signatures the store
-- trusts and are never ultimate, and the roots it is shown are censored
-- ('rootCensoring').  No client may have a collection ignore liveness.
-- A refusal before work and one in work differ only in that the second
-- leaves the connection open, which is where upstream checks each.
authorize :: Trust -> Request -> Authorization
authorize trust request = case request of
  AddToStore upload
    | untrusted && atsRepair upload == Repair -> RefusedBeforeWork repairPathsRefusal
  AddToStoreNar (ValidPathInfo path info) repair _
    | untrusted && repair == Repair -> RefusedBeforeWork repairStorePathsRefusal
    | untrusted -> Permitted (AddToStoreNar (ValidPathInfo path info {upiUltimate = False}) repair CheckSigs)
  AddMultipleToStore repair _
    | untrusted && repair == Repair -> RefusedBeforeWork repairStorePathsRefusal
    | untrusted -> Permitted (AddMultipleToStore repair CheckSigs)
  BuildPaths _ BuildRepair
    | untrusted -> RefusedBeforeWork repairBuildRefusal
  BuildPathsWithResults _ BuildRepair
    | untrusted -> RefusedBeforeWork repairBuildRefusal
  VerifyStore _ Repair
    | untrusted -> RefusedInWork repairPathsRefusal
  CollectGarbage _ IgnoreLiveness -> RefusedInWork "you are not allowed to ignore liveness"
  _ -> Permitted request
  where
    untrusted = trust == NotTrusted

-- | Upstream's refusals of a repair to a client it does not trust, each
-- worded as the operations that raise it word it.
repairPathsRefusal, repairStorePathsRefusal, repairBuildRefusal :: Text
repairPathsRefusal = "you are not privileged to repair paths"
repairStorePathsRefusal = "you are not privileged to repair store paths"
repairBuildRefusal = "repairing is not allowed because you are not in 'trusted-users'"

-- | Whether a client is shown what holds each root.
rootCensoring :: Trust -> RootCensoring
rootCensoring = \case
  Trusted -> ShowRoots
  NotTrusted -> CensorRoots

-- ---------------------------------------------------------------------------
-- Client settings
-- ---------------------------------------------------------------------------

-- | The settings a client sends, as upstream's daemon reads them.
data ClientSettings = ClientSettings
  { csKeepFailed :: !Bool,
    csKeepGoing :: !Bool,
    csTryFallback :: !Bool,
    -- | How much the client is told, at most upstream's loudest level, 7:
    -- a louder one is taken as that.
    csVerbosity :: !Verbosity,
    csMaxBuildJobs :: !Word32,
    -- | @max-silent-time@, which upstream holds in a @time_t@: its client
    -- writes the number as it holds it, and its daemon reads it as an
    -- @unsigned int@, which a negative one is not.
    csMaxSilentTime :: !Int64,
    csVerboseBuild :: !Bool,
    -- | The cores a builder may use, 'unsetCores' for the machine's own
    -- default.
    csBuildCores :: !Word32,
    csUseSubstitutes :: !Bool,
    -- | Other settings by name, the first a name is sent with winning, as
    -- upstream keeps them.
    csOverrides :: !(Map ByteString ByteString)
  }
  deriving (Eq, Show)

-- | The cores setting where nothing sets it: upstream's @cores@ defaults to
-- 0, which its builder reads as the default count of the machine it runs
-- on.
unsetCores :: Word32
unsetCores = 0

-- | Upstream's loudest verbosity (@lvlVomit@).
loudestVerbosity :: Word32
loudestVerbosity = 7

-- | A client's settings, as upstream's daemon reads them: three flags,
-- its verbosity, its build limits, an obsolete build-hook flag, its
-- build-log verbosity (verbose when it is the error level), two obsolete
-- logging numbers, its cores and substitution flag, and the other
-- settings as name and value pairs.  Each number is an @unsigned int@.
getClientSettings :: Decoder ClientSettings
getClientSettings = do
  keepFailed <- intFlag
  keepGoing <- intFlag
  tryFallback <- intFlag
  verbosity <- Verbosity . min loudestVerbosity <$> getWord32
  maxBuildJobs <- getWord32
  maxSilentTime <- fromIntegral <$> getWord32
  _useBuildHook <- getWord32
  verboseBuild <- (== errorVerbosity) . Verbosity <$> getWord32
  _logType <- getWord32
  _printBuildTrace <- getWord32
  buildCores <- getWord32
  useSubstitutes <- intFlag
  count <- getWord32
  overrides <- replicateM (fromIntegral count) ((,) <$> getBytes <*> getBytes)
  pure
    ClientSettings
      { csKeepFailed = keepFailed,
        csKeepGoing = keepGoing,
        csTryFallback = tryFallback,
        csVerbosity = verbosity,
        csMaxBuildJobs = maxBuildJobs,
        csMaxSilentTime = maxSilentTime,
        csVerboseBuild = verboseBuild,
        csBuildCores = buildCores,
        csUseSubstitutes = useSubstitutes,
        csOverrides = Map.fromListWith (\_later earlier -> earlier) overrides
      }

-- | Write a client's settings as upstream's client writes them: the
-- obsolete build-hook flag set, the build log's verbosity the error
-- level for a verbose build and the loudest otherwise, and the obsolete
-- logging numbers 0, then the other settings in name order.
putClientSettings :: ClientSettings -> Builder
putClientSettings settings =
  putBool (csKeepFailed settings)
    <> putBool (csKeepGoing settings)
    <> putBool (csTryFallback settings)
    <> putNum verbosity
    <> putNum (csMaxBuildJobs settings)
    <> putNum (csMaxSilentTime settings)
    <> putBool obsoleteBuildHook
    <> putNum (if csVerboseBuild settings then errorLevel else loudestVerbosity)
    <> putNum obsoleteWord
    <> putNum obsoleteWord
    <> putNum (csBuildCores settings)
    <> putBool (csUseSubstitutes settings)
    <> putNum (Map.size (csOverrides settings))
    <> foldMap (\(name, value) -> putBytes name <> putBytes value) (Map.toAscList (csOverrides settings))
  where
    Verbosity verbosity = csVerbosity settings
    Verbosity errorLevel = errorVerbosity

-- | The obsolete build-hook flag, which upstream's client still sends
-- set.
obsoleteBuildHook :: Bool
obsoleteBuildHook = True

-- | What a connection's operations run under: the daemon's own until the
-- client sends settings, and then those its trust lets it change.
data ConnectionSettings = ConnectionSettings
  { -- | How much the client is told.
    connVerbosity :: !Verbosity,
    -- | The daemon's settings, as the client changed them.
    connConfig :: !NixConfig,
    -- | What the client last sent, where it has.
    connClient :: !(Maybe ClientSettings)
  }
  deriving (Eq, Show)

-- | A client's settings applied to its connection, as upstream's daemon
-- applies them, with the warnings it gives on the way, each the message a
-- warning-level line carries.
--
-- The client's verbosity, keep-failed, fallback, @max-silent-time@ and
-- cores apply whatever its trust.  The client's cores replace the daemon's
-- own, a 0 included: a build reads a 0 as the default count of the machine
-- it runs on, whatever the daemon's own @cores@ says.  Then each other
-- setting, in name order: an obsolete one is ignored, as are experimental features
-- (nova-nix knows none, so a client's list always reads as the daemon's
-- own, and upstream's note that it differs never fires), and @plugin-files@ is
-- ignored with upstream's warning.  A trusted client's setting applies as
-- a @nix.conf@ line would ('applyAssignment'), one nova-nix does not
-- model being ignored as upstream ignores an unknown one; so does an
-- untrusted client's @timeout@, @max-silent-time@, @build-poll-interval@,
-- @connect-timeout@ or empty @builders@.  An untrusted client's
-- substituters keep only those the connection trusts (its
-- @trusted-substituters@ and the substituters it already uses), each
-- other one warned of, and its other settings are refused with upstream's
-- warning.  A value a
-- setting cannot take is warned of as upstream warns of a value it
-- refuses, and the setting keeps its value.
--
-- On Windows the client's @build-users-group@ is never applied, whether the
-- client is trusted or not, and is warned of as @plugin-files@ is: the
-- accounts a daemon builds as are the ones its own configuration names, so
-- that no client can change who builds, or point the pool of build slots at
-- another group of accounts, as upstream lets a trusted client.
--
-- One divergence: upstream compares substituters as parsed store
-- references, and these are compared by their spelling, a URL that has
-- no slash ending what precedes its query also matching one that has, as
-- upstream's comparison allows.  Two spellings of one reference's
-- parameters in different orders match there and not here.
applyClientSettings :: Host -> Trust -> ClientSettings -> ConnectionSettings -> (ConnectionSettings, [ByteString])
applyClientSettings host trust client current =
  ( current {connVerbosity = csVerbosity client, connConfig = configured, connClient = Just client},
    reverse warnings
  )
  where
    fixed =
      (connConfig current)
        { ncKeepFailed = csKeepFailed client,
          ncFallback = csTryFallback client,
          ncMaxSilentTime = csMaxSilentTime client,
          ncCores = Just (csBuildCores client),
          ncSubstitute = csUseSubstitutes client
        }
    (configured, warnings) = foldl' override (fixed, []) (Map.toAscList (csOverrides client))
    override (config, said) (name, value)
      | name `elem` ignoredSettings = (config, said)
      | name == pluginFilesSetting = (config, warningLine pluginFilesWarning : said)
      | name == buildUsersGroupSetting, host == WindowsHost = (config, warningLine buildUsersGroupWarning : said)
      | trust == Trusted || name `elem` unrestrictedSettings || (name == buildersSetting && BS.null value) =
          either (\refusal -> (config, usageWarning refusal : said)) (,said) (applyAssignment config (ConfigAssignment name value))
      | name `elem` substituterSettings =
          let (kept, refused) = trustedOnly (ncTrustedSubstituters config ++ ncSubstituters config) value
           in (config {ncSubstituters = kept}, reverse (map (warningLine . untrustedSubstituterWarning) refused) ++ said)
      | otherwise = (config, warningLine (restrictedWarning name) : said)

-- | Settings upstream's daemon ignores from a client: an obsolete one,
-- and the experimental features.
ignoredSettings :: [ByteString]
ignoredSettings = ["ssh-auth-sock", "experimental-features"]

-- | The setting a Windows daemon takes from its own configuration alone,
-- with a warning of its own.
buildUsersGroupSetting :: ByteString
buildUsersGroupSetting = "build-users-group"

-- | The setting a client may not set, with a warning of its own.
pluginFilesSetting :: ByteString
pluginFilesSetting = "plugin-files"

-- | The settings an untrusted client may set (each upstream setting's own
-- name, not an alias).
unrestrictedSettings :: [ByteString]
unrestrictedSettings = ["timeout", "max-silent-time", "build-poll-interval", "connect-timeout"]

-- | The setting an untrusted client may set only to nothing.
buildersSetting :: ByteString
buildersSetting = "builders"

-- | The names of the substituters setting.
substituterSettings :: [ByteString]
substituterSettings = ["substituters", "binary-caches"]

-- | The substituters a list names that are trusted, as the trusted
-- spelling, and the ones that are not, as sent.
trustedOnly :: [Text] -> ByteString -> ([Text], [ByteString])
trustedOnly trusted value = (mapMaybe snd matched, [token | (token, Nothing) <- matched])
  where
    known = Map.fromList [(TE.encodeUtf8 name, name) | name <- trusted]
    matched = [(token, trustedSpelling token) | token <- BS8.splitWith (`BS8.elem` " \t\n\r") value, not (BS.null token)]
    trustedSpelling token = case Map.lookup token known of
      Just name -> Just name
      Nothing
        | "://" `BS.isInfixOf` token,
          (base, query) <- BS8.break (== '?') token,
          not ("/" `BS.isSuffixOf` base) ->
            Map.lookup (base <> "/" <> query) known
        | otherwise -> Nothing

-- | A warning as upstream logs one it raises itself: its prefix, the
-- message, and the line feed every logged line ends with.
warningLine :: ByteString -> ByteString
warningLine message = warningPrefix <> message <> "\n"

-- | A refused value as upstream shows the error that refuses it, at the
-- warning level: its prefix, then the message with each line after the
-- first indented to the prefix's width and each line's trailing space
-- dropped ('indentedUnder').
usageWarning :: Text -> ByteString
usageWarning refusal = indentedUnder warningPrefix (TE.encodeUtf8 refusal)

warningPrefix :: ByteString
warningPrefix = "warning: "

buildUsersGroupWarning :: ByteString
buildUsersGroupWarning =
  "ignoring the client-specified setting 'build-users-group': a daemon on Windows builds as the accounts of the group its own configuration names"

pluginFilesWarning :: ByteString
pluginFilesWarning =
  "Ignoring the client-specified plugin-files.\nThe client specifying plugins to the daemon never made sense, and was removed in Nix >=2.14."

untrustedSubstituterWarning :: ByteString -> ByteString
untrustedSubstituterWarning substituter =
  "ignoring untrusted substituter '"
    <> substituter
    <> "', you are not a trusted user.\nRun `man nix.conf` for more information on the `substituters` configuration option."

restrictedWarning :: ByteString -> ByteString
restrictedWarning name =
  "ignoring the client-specified setting '" <> name <> "', because it is a restricted setting and you are not a trusted user"

-- ---------------------------------------------------------------------------
-- The store
-- ---------------------------------------------------------------------------

-- | What an operation reports while it works, which the daemon forwards
-- to the client as upstream's daemon forwards its logger's calls.
data LogEvent
  = -- | A message at a level, without its line feed.  The client is sent
    -- it if its verbosity reaches that level.
    LogLine !Verbosity !ByteString
  | -- | An error or a warning as upstream's daemon sends one it is handed
    -- as an error's record: without a line feed after it, if the client's
    -- verbosity reaches its level.
    ErrorLine !Verbosity !ByteString
  | -- | An activity started.
    ActivityStarted !Activity
  | -- | An activity stopped.
    ActivityStopped !ActivityId
  | -- | An activity reported a result of a type, with fields: a build's
    -- log line, for one, is a result of its build's activity.
    ActivityResult !ActivityId !ResultType ![Field]
  deriving (Eq, Show)

-- | The verbosity upstream gives a message of a level.
logVerbosity :: Level -> Verbosity
logVerbosity = \case
  LevelError -> errorVerbosity
  LevelWarn -> Verbosity 1
  LevelNotice -> Verbosity 2
  LevelInfo -> Verbosity 3

-- | The activity upstream's daemon sends its client for one of the
-- store's, by its number and the number of the activity it is part of: a
-- build or a check as upstream's derivation goal starts one, at the info
-- level, naming the derivation, the machine it is on if it is on another,
-- and round 1 of 1; a substitution as its substitution goal starts one, at
-- the error level, naming the path and the cache; and a copy as upstream's
-- copy of a path between stores starts one, at the info level, naming the
-- path and the two stores.  Each says what 'activityText' gives.
storeActivity :: StoreDir -> ActivityId -> ActivityId -> ActivityStart -> Activity
storeActivity storeDir number parent start = case start of
  Building drv machine -> derivationActivity drv (maybe BS.empty TE.encodeUtf8 machine)
  Checking drv -> derivationActivity drv BS.empty
  Substituting path cache -> activity errorVerbosity actSubstitute [FieldString (spelled path), FieldString (TE.encodeUtf8 cache)]
  Copying path from to -> activity (logVerbosity LevelInfo) actCopyPath [FieldString (spelled path), FieldString (TE.encodeUtf8 from), FieldString (TE.encodeUtf8 to)]
  where
    spelled = TE.encodeUtf8 . storePathToText storeDir
    activity verbosity kind fields = Activity number verbosity kind (fromMaybe BS.empty (activityText storeDir start)) fields parent
    derivationActivity drv machine = activity (logVerbosity LevelInfo) actBuild [FieldString (spelled drv), FieldString machine, FieldInt 1, FieldInt 1]

-- | The store's activity an activity a daemon started is, if it is one:
-- what 'storeActivity' makes, and what upstream's daemon sends of the same
-- work.  A build is an activity of the build type whose first field names
-- the derivation, a check when its text says it checks outputs and a build
-- otherwise, with the machine its second field names, so a repair, whose
-- text says it repairs, reads as a build.  A
-- substitution is an activity of the substitution type whose first two
-- fields name the path and the cache, and a copy one of the copy type
-- whose first three name the path, the store it comes from and the one it
-- goes to, each store read as UTF-8.  Any other activity, and one whose
-- fields do not read so, is none.
activityStart :: StoreDir -> Activity -> Maybe ActivityStart
activityStart storeDir activity = case actFields activity of
  FieldString named : rest
    | actType activity == actBuild -> derivationStart (machineIn rest) <$> path named
    | actType activity == actSubstitute,
      FieldString cache : _ <- rest ->
        Substituting <$> path named <*> utf8 cache
    | actType activity == actCopyPath,
      FieldString from : FieldString to : _ <- rest ->
        Copying <$> path named <*> utf8 from <*> utf8 to
  _ -> Nothing
  where
    path = either (const Nothing) (parseStorePath storeDir) . TE.decodeUtf8'
    utf8 = either (const Nothing) Just . TE.decodeUtf8'
    derivationStart machine
      | checkingVerb `BS.isPrefixOf` actText activity = Checking
      | otherwise = (`Building` machine)
    -- The machine is empty for a build on the daemon's own.
    machineIn = \case
      FieldString machine : _ | not (BS.null machine) -> utf8 machine
      _ -> Nothing

-- | What the store is given for an operation's work: where it reports, the
-- connection's settings, and who the client is to the daemon.  The report
-- is the operation's for as long as the call runs.
data Work m = Work
  { workReport :: !(LogEvent -> m ()),
    workSettings :: !ConnectionSettings,
    -- | Whether the daemon trusts the client.
    workTrust :: !Trust,
    -- | Which clients the daemon lets have their builders run, which with
    -- 'workTrust' decides whether a build for this client may.
    workBuilderAccount :: !BuilderAccount
  }

-- | The store taking in the bytes of an upload as the daemon receives
-- them.  It may stop before they end, having what it needs or having
-- failed; the daemon then reads past the rest itself.
data Intake m a
  = -- | It takes the next bytes, hears that they have ended, or hears
    -- that the upload broke off before its end could be read, the
    -- operation failing with the reason the daemon has, so it releases
    -- what it holds for the upload.
    Taking !(ByteString -> m (Intake m a)) !(m (Either DaemonError a)) !(m ())
  | -- | It needs nothing more.
    Taken !(Either DaemonError a)

-- | A dump to make a content-addressed path from: the name, the method
-- and the algorithm it is hashed with, the paths it refers to, and
-- whether a valid path's contents are replaced.  A flat dump is a file's
-- contents and a recursive one a NAR.
data DumpUpload = DumpUpload
  { duName :: !ByteString,
    duMethod :: !ContentAddressMethod,
    duAlgo :: !Text,
    duReferences :: !(Set StorePath),
    duRepair :: !Repair
  }
  deriving (Eq, Show)

-- | The store a daemon serves, as one connection sees it: each of
-- upstream's store calls an operation makes, given the operation's
-- t'Work', in the protocol's own terms.  An expected failure is a
-- t'DaemonError', which the client is sent as upstream's daemon sends
-- the error its store throws.  A connection's temporary roots are the
-- ones its record adds, so each connection is given a record of its own.
data DaemonStore m = DaemonStore
  { dsIsValidPath :: !(Work m -> StorePath -> m (Either DaemonError Bool)),
    -- | The valid paths among those given, having first substituted them
    -- where asked to.
    dsQueryValidPaths :: !(Work m -> Substitute -> Set StorePath -> m (Either DaemonError (Set StorePath))),
    dsQuerySubstitutablePaths :: !(Work m -> Set StorePath -> m (Either DaemonError (Set StorePath))),
    dsQueryReferrers :: !(Work m -> StorePath -> m (Either DaemonError (Set StorePath))),
    dsQueryValidDerivers :: !(Work m -> StorePath -> m (Either DaemonError (Set StorePath))),
    -- | Each output of the derivation, and its path where it is known.
    dsQueryDerivationOutputMap :: !(Work m -> StorePath -> m (Either DaemonError (Map OutputName (Maybe StorePath)))),
    dsQueryAllValidPaths :: !(Work m -> m (Either DaemonError (Set StorePath))),
    -- | A valid path's info, or 'Nothing' for a path that is not valid.
    dsQueryPathInfo :: !(Work m -> StorePath -> m (Either DaemonError (Maybe UnkeyedValidPathInfo))),
    dsQueryMissing :: !(Work m -> [DerivedPath] -> m (Either DaemonError Missing)),
    -- | Make a path from a dump, and give its info.
    dsAddToStore :: !(Work m -> DumpUpload -> m (Intake m ValidPathInfo)),
    -- | Import a path from its NAR.
    dsAddToStoreNar :: !(Work m -> ValidPathInfo -> Repair -> CheckSigs -> m (Intake m ())),
    dsBuildPaths :: !(Work m -> [DerivedPath] -> BuildMode -> m (Either DaemonError ())),
    -- | Each path's result, keyed by the path as it was asked for.
    dsBuildPathsWithResults :: !(Work m -> [DerivedPath] -> BuildMode -> m (Either DaemonError [KeyedBuildResult])),
    dsEnsurePath :: !(Work m -> StorePath -> m (Either DaemonError ())),
    dsAddTempRoot :: !(Work m -> StorePath -> m (Either DaemonError ())),
    -- | Record a link, as the bytes of its absolute path, as a root.
    dsAddIndirectRoot :: !(Work m -> ByteString -> m (Either DaemonError ())),
    -- | Each rooted path and what holds it.
    dsFindRoots :: !(Work m -> RootCensoring -> m (Either DaemonError (Map StorePath (Set ByteString)))),
    dsCollectGarbage :: !(Work m -> GCRequest -> m (Either DaemonError GCResult)),
    dsOptimiseStore :: !(Work m -> m (Either DaemonError ())),
    -- | Whether the check found errors.
    dsVerifyStore :: !(Work m -> CheckContents -> Repair -> m (Either DaemonError Bool)),
    dsAddSignatures :: !(Work m -> StorePath -> Set Signature -> m (Either DaemonError ())),
    -- | Write a path's NAR, a chunk at a time, to what is given.  It runs
    -- after the operation's work is reported done, where upstream's
    -- daemon writes the NAR, so it has nothing to report through.
    dsNarFromPath :: !(StorePath -> (ByteString -> m ()) -> m (Either DaemonError ()))
  }

-- | An error with upstream's defaults for one its daemon raises itself:
-- the error level, no traces, and exit status 1.
daemonError :: Text -> DaemonError
daemonError = daemonErrorBytes . TE.encodeUtf8

-- | 'daemonError' for a message that is bytes, as a report is that holds
-- lines a builder wrote.
daemonErrorBytes :: ByteString -> DaemonError
daemonErrorBytes message = DaemonError errorVerbosity message [] defaultExitStatus

-- ---------------------------------------------------------------------------
-- Archives in uploads
-- ---------------------------------------------------------------------------

-- | Where an archive ends in the bytes of an upload, told a chunk at a
-- time from the archive's first byte.  The daemon gives the store an
-- archive's bytes up to its end and reads what follows itself, so the
-- store's reader sees exactly one archive.
data NarBoundary
  = -- | The archive goes on past what has been fed: every byte so far is
    -- its, and the next chunk is fed here.
    BoundaryAhead !(ByteString -> NarBoundary)
  | -- | The archive ended, followed by these bytes of the last chunk fed.
    BoundaryReached !ByteString

-- | An archive's end as the size its path's info declares: the boundary
-- an upload's NAR has here.  Upstream instead parses the NAR to its root
-- node's close, and then skips to the declared size where its store read
-- less, which words its refusal of a declared size that does not match
-- the archive differently; a store that holds the archive to its info's
-- size and hash accepts the same uploads either way.
narSizeBoundary :: Word64 -> NarBoundary
narSizeBoundary remaining
  | remaining == 0 = BoundaryReached BS.empty
  | otherwise = BoundaryAhead $ \chunk ->
      let size = fromIntegral (BS.length chunk)
       in if size <= remaining
            then narSizeBoundary (remaining - size)
            else BoundaryReached (BS.drop (fromIntegral remaining) chunk)
