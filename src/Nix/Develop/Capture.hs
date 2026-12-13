-- | The derivation @nix develop@ builds to capture a target's build
-- environment, as upstream Nix 2.36.0 makes it
-- (@getDerivationEnvironment@ in @src\/nix\/develop.cc@).
--
-- The capture is the target's derivation with upstream's @get-env.sh@ as
-- its builder's one argument.  Its builder sources the stdenv's setup as
-- the target's build would, then writes what bash holds as JSON to the
-- first output, which "Nix.Develop.Environment" reads.  The checks on
-- what the outputs refer to are dropped, the derivation is renamed
-- @NAME-env@, and its outputs are input-addressed again, so a fixed-output
-- target's capture is input-addressed too.
--
-- Everything here is pure: the caller adds the script to the store,
-- writes and builds the capture, and reads which of its outputs holds
-- the environment.
module Nix.Develop.Capture
  ( -- * The script
    getEnvScriptName,
    getEnvScriptPath,

    -- * The capture
    CaptureFailure (..),
    captureFailureMessage,
    captureDerivation,

    -- * The environment's output
    OutputObject (..),
    environmentOutput,
    noEnvironmentMessage,
  )
where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (toLower)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import Nix.Derivation (Derivation (..), DerivationOutput (..), DrvFile, impureOutputHash, inputAddressed)
import Nix.Derivation.StructuredAttrs (StructuredAttrs (..), encodeStructuredAttrs, structuredAttrsKey)
import Nix.Hash (makeTextPath, sha256Digest)
import Nix.Host (Host (..))
import Nix.Json (Json (..), parseJson)
import Nix.Store.Path (BadStorePath, StorePath)
import qualified Nix.Store.Path as SP

-- ---------------------------------------------------------------------------
-- The script
-- ---------------------------------------------------------------------------

-- | The name upstream adds @get-env.sh@ to the store under.
getEnvScriptName :: Text
getEnvScriptName = "get-env.sh"

-- | The store path of @get-env.sh@, given the file's bytes: a text object
-- with no references, as upstream adds it (@getDerivationEnvironment@ in
-- develop.cc), and holding the file's bytes as they are, which the caller
-- writes under this path.  Bash then numbers the script's lines as the file
-- does: @LINENO@ in the captured environment is a line of the file.
--
-- Upstream 2.34.9 and 2.35.4 store a newline before the file, left by the
-- raw string literal their build wraps it in, and 2.36.0 embeds the file
-- with @#embed@, which adds nothing.  nova-nix follows the newest release.
getEnvScriptPath :: ByteString -> Either BadStorePath StorePath
getEnvScriptPath file = makeTextPath getEnvScriptName (sha256Digest file) []

-- ---------------------------------------------------------------------------
-- The capture
-- ---------------------------------------------------------------------------

-- | Why a derivation has no capture.
data CaptureFailure
  = -- | Its builder is not @bash@ ('captureDerivation').
    NotBashBuilder
  | -- | An output is floating content-addressed or impure, which upstream
    -- keeps in the capture and nova-nix builds for no derivation.
    UncapturableOutputs
  | -- | Its structured attributes are not a JSON object, with why.
    UnreadableStructuredAttrs !Text
  | -- | The capture's name breaks the store-path name rules.
    BadCaptureName !BadStorePath
  deriving (Eq, Show)

-- | A capture failure in upstream's words where upstream has them.
captureFailureMessage :: CaptureFailure -> Text
captureFailureMessage failure = case failure of
  NotBashBuilder -> "'nix develop' only works on derivations that use 'bash' as their builder"
  UncapturableOutputs -> "the derivation has a floating content-addressed or impure output, which nova-nix does not build"
  UnreadableStructuredAttrs reason -> "cannot process " <> structuredAttrsKey <> " attribute: " <> reason
  BadCaptureName bad -> SP.badStorePathText bad

-- | The capture of the derivation whose @.drv@ is named @NAME.drv@, on a
-- host, given @get-env.sh@'s store path and the modulo hashes of its input
-- derivations as 'inputAddressed' takes them.  Upstream's steps
-- (@getDerivationEnvironment@ in develop.cc):
--
-- * a builder whose base name is not @bash@ is refused; on Windows a base
--   name follows the last @\/@ or @\\@, and @bash@ and @bash.exe@ are bash
--   in any case;
-- * the script is the one argument, and an input source;
-- * the checks on what the outputs refer to are removed: the four
--   variables, or under structured attributes their @outputChecks@, with
--   @__json@ written again as nlohmann's @dump()@ writes it
--   (@StructuredAttrs::unparse@ in parsed-derivations.cc);
-- * @name@ is @NAME-env@, the capture's name, and a variable even under
--   structured attributes;
-- * each input-addressed or fixed output is deferred and then filled in
--   input-addressed (@fillInOutputPaths@).
--
-- Everything else is kept.  An output that is neither, which upstream
-- would keep as it is, is refused.
captureDerivation :: Host -> StorePath -> Text -> [(Text, [Text])] -> Derivation -> Either CaptureFailure DrvFile
captureDerivation host script name inputHashes drv
  | not (isBashBuilder host (drvBuilder drv)) = Left NotBashBuilder
  | not (capturable drv) = Left UncapturableOutputs
  | otherwise = do
      env <- withoutChecks (drvEnv drv)
      first BadCaptureName $
        inputAddressed
          captureName
          inputHashes
          drv
            { drvArgs = [TE.encodeUtf8 (SP.storePathToText SP.defaultStoreDir script)],
              drvInputSrcs = if script `elem` drvInputSrcs drv then drvInputSrcs drv else drvInputSrcs drv <> [script],
              drvEnv = Map.insert "name" (TE.encodeUtf8 captureName) env
            }
  where
    captureName = name <> captureSuffix

-- | What upstream appends to the target's name.
captureSuffix :: Text
captureSuffix = "-env"

-- | Whether a builder is bash on a host: a base name of exactly @bash@ on
-- POSIX, and on Windows @bash@ or @bash.exe@ in any case, after either
-- separator.
isBashBuilder :: Host -> ByteString -> Bool
isBashBuilder host builder = case host of
  PosixHost -> builderBaseName (== '/') builder == bashBuilder
  WindowsHost -> BC.map toLower (builderBaseName (`elem` ['/', '\\']) builder) `elem` [bashBuilder, bashBuilder <> ".exe"]

-- | The base name a builder must have.
bashBuilder :: ByteString
bashBuilder = "bash"

-- | Upstream's @baseNameOf@ (file-system.cc): what follows the last
-- separator, once trailing ones but the first byte are dropped.  The
-- separators are the host's.
builderBaseName :: (Char -> Bool) -> ByteString -> ByteString
builderBaseName isSeparator path = case BS.uncons path of
  Nothing -> BS.empty
  Just (start, rest) -> BC.takeWhileEnd (not . isSeparator) (BS.cons start (BC.dropWhileEnd isSeparator rest))

-- | Whether every output is one upstream defers in the capture: an
-- input-addressed output, or a fixed one, beside others or under another
-- name than @out@ too, since upstream defers each before anything reads
-- the derivation's outputs together.
capturable :: Derivation -> Bool
capturable = all deferred . drvOutputs
  where
    deferred output = T.null (doHashAlgo output) || not (T.null (doHash output) || doHash output == impureOutputHash)

-- | The environment less the checks on what the outputs refer to
-- (@getDerivationEnvironment@ in develop.cc).  A derivation is structured
-- when it has @__json@, as upstream's @StructuredAttrs::tryExtract@ in
-- parsed-derivations.cc decides, and its @__json@ is read as
-- @StructuredAttrs::parse@ there reads it, into an object (the
-- @structuredAttrs@ field in parsed-derivations.hh): @null@ is refused there,
-- where 'Nix.Derivation.StructuredAttrs.decodeStructuredAttrs', which reads
-- the entry for a build as 2.24.9 does, takes it as an empty object.
withoutChecks :: Map Text ByteString -> Either CaptureFailure (Map Text ByteString)
withoutChecks env = case Map.lookup structuredAttrsKey env of
  Nothing -> Right (foldr Map.delete env referenceChecks)
  Just encoded -> do
    text <- first (UnreadableStructuredAttrs . T.pack . show) (TE.decodeUtf8' encoded)
    parsed <- first UnreadableStructuredAttrs (parseJson text)
    case parsed of
      JsonObject attrs -> Right (Map.insert structuredAttrsKey (encodeStructuredAttrs (StructuredAttrs (Map.delete outputChecks attrs))) env)
      _ -> Left (UnreadableStructuredAttrs "type must be object")

-- | The structured attribute that holds the checks.
outputChecks :: Text
outputChecks = "outputChecks"

-- | The variables that hold the checks without structured attributes.
referenceChecks :: [Text]
referenceChecks = ["allowedReferences", "allowedRequisites", "disallowedReferences", "disallowedRequisites"]

-- ---------------------------------------------------------------------------
-- The environment's output
-- ---------------------------------------------------------------------------

-- | What one of a capture's built outputs is, as upstream's @maybeLstat@
-- of its root answers.
data OutputObject
  = -- | A regular file of this many bytes.
    RegularFile !Word64
  | -- | A directory or a symlink.
    NotRegularFile
  deriving (Eq, Show)

-- | The output the environment is read from: the first, in name order,
-- that is a regular file of at least one byte, as upstream reads the
-- outputs (@getDerivationEnvironment@ in develop.cc).  'Nothing' when none
-- is, where upstream fails with 'noEnvironmentMessage'.
environmentOutput :: Map Text OutputObject -> Maybe Text
environmentOutput outputs = listToMaybe [name | (name, RegularFile size) <- Map.toAscList outputs, size > 0]

-- | Upstream's failure when no output holds an environment.
noEnvironmentMessage :: Text
noEnvironmentMessage = "get-env.sh failed to produce an environment"
