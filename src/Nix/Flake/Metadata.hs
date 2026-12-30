-- | What @flake metadata@ says of a flake, as lines or as JSON, and the
-- flake's fingerprint, which both of them have.
--
-- The description and the names of the inputs are whatever the flakes'
-- authors wrote.  The lines have them with each control character escaped
-- ('escapedControls'), so that none of them can move the cursor or pass for a
-- line of its own; the JSON has them as they are.
module Nix.Flake.Metadata
  ( -- * What is known of a flake
    FlakeMetadata (..),
    lastModifiedTime,

    -- * Fingerprints
    Fingerprint (..),
    flakeFingerprint,

    -- * Lines
    metadataLines,

    -- * JSON
    metadataJson,
    countedRevisions,
  )
where

import Control.Monad.State.Strict (State, evalState, state)
import qualified Crypto.Hash as CH
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (TimeZone, UTCTime, defaultTimeLocale, formatTime, utc, utcToLocalTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Tree (Forest, Tree (..), unfoldForestM)
import Data.Word (Word64)
import Nix.ErrorText (escapedControls)
import Nix.Fetch.Attrs (Attrs, maybeBoolAttr, maybeIntAttr, maybeStrAttr)
import Nix.Fetch.Input (FetchedInput (..), Input (..), InputContext (..), Scheme (..), finalInput, inputLocked, inputRev, isNullRev, lockedInput, narHashText, schemeName)
import Nix.Fetch.Tree (narString)
import Nix.Fetch.Url (Checked, bytesToTextLossy, refuse)
import Nix.Fetch.WorkTree (WorkTreeChanges (..))
import Nix.Flake.Lock (DirtyLocks, InputName, LockFile, LockedNode (..), NodeInput (..), NodeKey, inputPathText, lockFileJson, lockInputs, lockNodes, unlockedInput)
import Nix.Flake.Rails (Rail, renderRails, withRails)
import Nix.Flake.Ref (FlakeRef (..), flakeRefJson, flakeRefToString)
import Nix.Hash (bytesToHexText, sha256Hex)
import Nix.Json (Json (..), renderIndentedJson, utf8Text)
import Nix.Logger (ansiBold, ansiNormal)
import qualified NovaCache.NAR as NAR

-- ---------------------------------------------------------------------------
-- What is known of a flake
-- ---------------------------------------------------------------------------

-- | A flake that was fetched and whose inputs were locked.
data FlakeMetadata = FlakeMetadata
  { mdDescription :: !(Maybe ByteString),
    -- | The reference that was given.
    mdOriginal :: !FlakeRef,
    -- | What the registries made of it, which is what was fetched.
    mdResolved :: !FlakeRef,
    -- | What the fetch gave, with its revision also where the lock file is
    -- not the one the flake has.
    mdFetched :: !FetchedInput,
    -- | The lock file its inputs came to, which need not be the one it has.
    mdLock :: !LockFile
  }
  deriving (Eq, Show)

-- | The reference of the very tree that was fetched.
lockedRef :: FlakeMetadata -> FlakeRef
lockedRef flake = (mdResolved flake) {flakeInput = lockedInput (mdFetched flake)}

-- | The attributes of the tree that was fetched.
lockedAttrs :: FlakeMetadata -> Attrs
lockedAttrs = inputAttrs . flakeInput . lockedRef

-- | When a flake was last modified, where that is known.  'metadataLines'
-- shows it in the time zone that was in force then.
lastModifiedTime :: FlakeMetadata -> Checked (Maybe UTCTime)
lastModifiedTime = fmap (fmap timeOf) . lastModified . lockedAttrs

-- | The @lastModified@ of an input, in seconds since the epoch.  Upstream
-- takes the number for a signed one.
lastModified :: Attrs -> Checked (Maybe Int64)
lastModified = fmap (fmap fromIntegral) . maybeIntAttr "lastModified"

timeOf :: Int64 -> UTCTime
timeOf = posixSecondsToUTCTime . fromIntegral

-- | How many revisions led to a tree that was fetched, where its scheme
-- counts them.  A count that could not be made is refused, with the reason.
countedRevisions :: FetchedInput -> Checked (Maybe Word64)
countedRevisions fetched = do
  count <- maybeIntAttr "revCount" (inputAttrs (fetchedInput fetched))
  case (count, fetchedUncounted fetched) of
    (Nothing, Just reason) -> refuse reason
    _ -> pure count

-- ---------------------------------------------------------------------------
-- Fingerprints
-- ---------------------------------------------------------------------------

-- | A digest in hex that two flakes have in common only where their outputs
-- are the same: it is of the flake's tree, its directory in the tree, its
-- lock file, and what its outputs are told of its revisions and its age.
newtype Fingerprint = Fingerprint {fingerprintText :: Text}
  deriving (Eq, Show)

-- | A flake's fingerprint, given which lock files are taken for locked, and
-- what changed in the work tree the flake was fetched from, if it was one
-- that is dirty.  There is none where the lock file is not locked, nor for a
-- dirty work tree of which nothing is given, as nothing is to be of one with
-- submodules.
flakeFingerprint :: InputContext -> DirtyLocks -> Maybe WorkTreeChanges -> FlakeMetadata -> Checked (Maybe Fingerprint)
flakeFingerprint ctx dirtyLocks changes flake = do
  unlocked <- unlockedInput ctx dirtyLocks (mdLock flake)
  tree <- treeFingerprint ctx changes (mdFetched flake)
  case (unlocked, tree) of
    (Nothing, Just own) -> do
      lock <- converted (lockFileJson (mdLock flake))
      revisions <- revisionsMark ctx flake
      modified <- lastModified (lockedAttrs flake)
      pure . Just . Fingerprint . sha256Hex . BS.concat $
        [own, ";", flakeSubdir (mdResolved flake), ";", BC.dropWhileEnd (== '\n') (renderIndentedJson lock), revisions]
          ++ [";lastModified=" <> decimal seconds | Just seconds <- [modified]]
    _ -> pure Nothing

-- | What a fingerprint has of the count of revisions.  One that follows from
-- the revision, since the fetch of a Git repository made it, is only said to
-- be there, so that it need not be made; any other is given.
revisionsMark :: InputContext -> FlakeMetadata -> Checked ByteString
revisionsMark ctx flake = do
  count <- maybeIntAttr "revCount" (lockedAttrs flake)
  given <- maybeIntAttr "revCount" (inputAttrs (flakeInput (mdResolved flake)))
  noCommit <- maybe False isNullRev <$> inputRev (icFeatures ctx) (lockedAttrs flake)
  pure $ case count of
    Nothing -> if isJust (fetchedUncounted fetched) then counted else BS.empty
    Just number
      | inputScheme (fetchedInput fetched) == Just SchemeGit && given /= count && not noCommit -> counted
      | otherwise -> ";revCount=" <> decimal number
  where
    fetched = mdFetched flake
    counted = ";hasRevCount"

decimal :: (Show number) => number -> ByteString
decimal = BC.pack . show

-- | The fingerprint of the tree alone, after its scheme's name: its revision,
-- where the scheme has those, and else its NAR hash.  A Git tree's says what
-- was asked of the fetch as well, and a dirty one's what changed since the
-- commit it is of.
treeFingerprint :: InputContext -> Maybe WorkTreeChanges -> FetchedInput -> Checked (Maybe ByteString)
treeFingerprint ctx changes fetched = case inputScheme (fetchedInput fetched) of
  Nothing -> pure Nothing
  Just scheme -> fmap ((TE.encodeUtf8 (schemeName scheme) <> ":") <>) <$> own scheme
  where
    attrs = inputAttrs (fetchedInput fetched)
    revision = fmap (TE.encodeUtf8 . bytesToHexText . snd) <$> inputRev (icFeatures ctx) attrs
    narHash = pure (Just (narHashText (fetchedNarHash fetched)))
    own scheme = case scheme of
      SchemeGit -> do
        flags <- BS.concat <$> traverse (uncurry flag) [("submodules", ";s"), ("exportIgnore", ";e"), ("lfs", ";l")]
        dirtyFrom <- maybe nullCommit withoutDirty <$> maybeStrAttr "dirtyRev" attrs
        let dirty changed = dirtyFrom <> flags <> ";d=" <> changesDigest changed
        maybe (dirty <$> changes) (Just . (<> flags)) <$> revision
      SchemeMercurial -> revision
      SchemeGitHub -> revision
      SchemeGitLab -> revision
      SchemeSourceHut -> revision
      SchemePath -> narHash
      SchemeTarball -> narHash
      SchemeFile -> narHash
      SchemeIndirect -> pure Nothing
    flag name mark = (\value -> if value == Just True then mark else BS.empty) <$> maybeBoolAttr name attrs
    withoutDirty commit = fromMaybe commit (BS.stripSuffix "-dirty" commit)
    -- The revision of no commit, for a repository that has none.
    nullCommit = BC.replicate 40 '0'

-- | The SHA-512 digest, in hex, of what changed in a work tree: the changed
-- files in the order of their paths, then the deleted ones, each string
-- framed as a NAR frames one.
changesDigest :: WorkTreeChanges -> ByteString
changesDigest (WorkTreeChanges changed deleted) = BC.pack (show (CH.hashlazy (BB.toLazyByteString framed) :: CH.Digest CH.SHA512))
  where
    framed = Map.foldMapWithKey (\path entry -> marked "modified:" path <> BB.byteString (NAR.serialise entry)) changed <> foldMap (marked "deleted:") deleted
    marked mark path = narString mark <> narString (foldMap ("/" <>) path)

-- ---------------------------------------------------------------------------
-- Lines
-- ---------------------------------------------------------------------------

-- | The lines @flake metadata@ prints, with a terminal's styles, given the
-- time zone the flake's own time ('lastModifiedTime') is shown in.  Those of
-- its inputs are in UTC.
metadataLines :: InputContext -> TimeZone -> Maybe Fingerprint -> FlakeMetadata -> Checked [Text]
metadataLines ctx zone fingerprint flake = do
  resolved <- shownRef ctx (mdResolved flake)
  isLocked <- inputLocked ctx (flakeInput (lockedRef flake))
  locked <- if isLocked then Just <$> shownRef ctx (lockedRef flake) else pure Nothing
  revision <- inputRev (icFeatures ctx) (lockedAttrs flake)
  dirtyRevision <- maybeStrAttr "dirtyRev" (lockedAttrs flake)
  revisions <- countedRevisions (mdFetched flake)
  modified <- lastModifiedTime flake
  inputs <- inputLines ctx (mdLock flake)
  pure $
    catMaybes
      [ Just (labelled "Resolved URL:" resolved),
        labelled "Locked URL:" <$> locked,
        labelled "Description:" . bytesToTextLossy <$> mdDescription flake,
        Just (labelled "Path:" (fetchedPath (mdFetched flake))),
        labelled "Revision:" . bytesToHexText . snd <$> revision,
        labelled "Revision:" . bytesToTextLossy <$> dirtyRevision,
        labelled "Revisions:" . T.pack . show <$> revisions,
        labelled "Last modified:" . shownTime zone <$> modified,
        labelled "Fingerprint:" . fingerprintText <$> fingerprint
      ]
      ++ [bold "Inputs:" | not (null inputs)]
      ++ inputs

-- | A line that says one thing of a flake, its control characters escaped.
labelled :: Text -> Text -> Text
labelled label value = bold label <> T.replicate (labelColumns - T.length label) " " <> escapedControls value

-- | How far in the values of the lines start.
labelColumns :: Int
labelColumns = 15

bold :: Text -> Text
bold text = ansiBold <> text <> ansiNormal

shownRef :: InputContext -> FlakeRef -> Checked Text
shownRef ctx ref = bytesToTextLossy <$> flakeRefToString ctx ref

shownTime :: TimeZone -> UTCTime -> Text
shownTime zone = T.pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" . utcToLocalTime zone

-- | The lines of the inputs, each below the flake that takes it.
inputLines :: InputContext -> LockFile -> Checked [Text]
inputLines ctx lock = drawn [] <$> traverse (traverse shownInput) (inputForest lock)
  where
    shownInput (name, input) = (bold (escapedControls name) <>) <$> shownEnd input
    shownEnd input = case input of
      Follows path -> pure (" follows input '" <> inputPathText path <> "'")
      LeadsTo ref -> do
        url <- shownRef ctx ref
        modified <- lastModified (inputAttrs (flakeInput ref))
        pure (": " <> escapedControls url <> foldMap (\seconds -> " (" <> shownTime utc (timeOf seconds) <> ")") modified)

-- | An input, with the node it leads to by the node's key.
type KnownInput = (InputName, NodeInput (NodeKey, LockedNode NodeKey))

-- | The inputs of a lock file, each over those of the node it leads to.  Two
-- inputs may lead to one node, or a node back to one above it, in a file no
-- lock was made for: its inputs are then over the first alone.
inputForest :: LockFile -> Forest (InputName, NodeInput FlakeRef)
inputForest lock = evalState (unfoldForestM grown (found (lockInputs lock))) Set.empty
  where
    grown :: KnownInput -> State (Set NodeKey) ((InputName, NodeInput FlakeRef), [KnownInput])
    grown (name, input) = case input of
      Follows path -> pure ((name, Follows path), [])
      LeadsTo (key, node) -> do
        isNew <- state (\met -> (Set.notMember key met, Set.insert key met))
        pure ((name, LeadsTo (nodeLocked node)), if isNew then found (nodeInputs node) else [])
    found :: Map InputName (NodeInput NodeKey) -> [KnownInput]
    found inputs = [(name, known) | (name, input) <- Map.toList inputs, Just known <- [nodeOf input]]
    nodeOf input = case input of
      Follows path -> Just (Follows path)
      LeadsTo key -> (\node -> LeadsTo (key, node)) <$> Map.lookup key (lockNodes lock)

-- | A forest's labels, each after the branches that lead to it, given those
-- of what the forest is below.
drawn :: [Rail] -> Forest Text -> [Text]
drawn outer trees = concat [(renderRails rails <> label) : drawn rails below | (rail, Node label below) <- withRails trees, let rails = rail : outer]

-- ---------------------------------------------------------------------------
-- JSON
-- ---------------------------------------------------------------------------

-- | What @flake metadata --json@ prints.
metadataJson :: InputContext -> Maybe Fingerprint -> FlakeMetadata -> Checked Json
metadataJson ctx fingerprint flake = do
  description <- traverse (converted . utf8Text) (mdDescription flake)
  original <- describedRef (mdOriginal flake)
  resolved <- describedRef (mdResolved flake)
  revisions <- countedRevisions (mdFetched flake)
  -- The one place upstream shows the mark it gives an input it fetched.
  locked <- converted . flakeRefJson $ (lockedRef flake) {flakeInput = finalInput (flakeInput (lockedRef flake))}
  url <- shownRef ctx (lockedRef flake)
  revision <- inputRev (icFeatures ctx) (lockedAttrs flake)
  dirtyRevision <- maybeStrAttr "dirtyRev" (lockedAttrs flake) >>= traverse (converted . utf8Text)
  modified <- lastModified (lockedAttrs flake)
  locks <- converted (lockFileJson (mdLock flake))
  pure . JsonObject . Map.fromList $
    [ ("original", snd original),
      ("originalUrl", fst original),
      ("resolved", snd resolved),
      ("resolvedUrl", fst resolved),
      ("locked", locked),
      ("url", JsonString url),
      ("path", JsonString (fetchedPath (mdFetched flake))),
      ("locks", locks)
    ]
      ++ catMaybes
        [ (,) "description" . JsonString <$> description,
          (,) "revision" . JsonString . bytesToHexText . snd <$> revision,
          (,) "dirtyRevision" . JsonString <$> dirtyRevision,
          (,) "revCount" . JsonInt . toInteger <$> revisions,
          (,) "lastModified" . JsonInt . toInteger <$> modified,
          (,) "fingerprint" . JsonString . fingerprintText <$> fingerprint
        ]
  where
    describedRef ref = (,) . JsonString <$> shownRef ctx ref <*> converted (flakeRefJson ref)

-- | A conversion's result, or its refusal.
converted :: Either Text a -> Checked a
converted = either refuse pure
