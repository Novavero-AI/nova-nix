-- | Derivations as the JSON upstream's @nix derivation show@ prints, in
-- the format of version 4.
--
-- A document is an object holding the format version and,
-- under @derivations@, each derivation by the base name of its @.drv@
-- path, as upstream keys them.  A derivation is an object of its @name@,
-- @version@, @outputs@, @inputs@ (its @srcs@, and under @drvs@ each input
-- derivation with the outputs taken from it), @system@, @builder@, @args@
-- and @env@, and, when its environment holds @__json@, of the
-- @structuredAttrs@ that entry holds, which then leave @env@.  Every store
-- path is a base name, and members are in name order, as nlohmann writes
-- them ("Nix.Json").
--
-- An output is its @path@ when it is input-addressed, and its @method@ and
-- @hash@ when it is fixed.  nova-nix reads no other output ("Nix.Derivation"
-- refuses the rest), and records no dynamic derivations, so each input
-- derivation's @dynamicOutputs@ is empty.
module Nix.Derivation.Json
  ( derivationsJson,
  )
where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word8)
import Nix.Derivation (Derivation (..), DerivationOutput (..), drvExtension, platformToText)
import Nix.Derivation.StructuredAttrs (StructuredAttrs (..), readStructuredAttrs, structuredAttrsKey)
import Nix.ExperimentalFeature (noFeatures)
import Nix.Hash (FileIngestionMethod (..), byteToHex, digestByLength, fileIngestionPrefix)
import Nix.Json (Json (..))
import Nix.Refusal (refusalText)
import Nix.Store.Path (StorePath (spName), storePathBasename)
import qualified NovaCache.Base64 as B64

-- ---------------------------------------------------------------------------
-- The document
-- ---------------------------------------------------------------------------

-- | The format version a document and each derivation in it states.
derivationJsonVersion :: Integer
derivationJsonVersion = 4

-- | The members of a document and of a derivation, as the JSON names them.
versionMember, derivationsMember, nameMember, outputsMember, inputsMember, srcsMember, drvsMember, dynamicOutputsMember, systemMember, builderMember, argsMember, envMember, structuredAttrsMember :: Text
versionMember = "version"
derivationsMember = "derivations"
nameMember = "name"
outputsMember = "outputs"
inputsMember = "inputs"
srcsMember = "srcs"
drvsMember = "drvs"
dynamicOutputsMember = "dynamicOutputs"
systemMember = "system"
builderMember = "builder"
argsMember = "args"
envMember = "env"
structuredAttrsMember = "structuredAttrs"

-- | The members of an output, as the JSON names them.
pathMember, methodMember, hashMember :: Text
pathMember = "path"
methodMember = "method"
hashMember = "hash"

-- | The document @nix derivation show@ prints for the derivations given,
-- each with the store path its @.drv@ is at.  A path that is not a
-- derivation's is left out, as upstream leaves out the paths of a closure
-- that are not derivations.  As upstream reads every derivation before it
-- dumps any, 'Left' is the refusal of the first, in order of base name,
-- that cannot be read (an output whose hash is not one, an @__json@ entry
-- that is not an object), else of the first that cannot be dumped (a
-- string that is not UTF-8, which nlohmann cannot dump).
derivationsJson :: [(StorePath, Derivation)] -> Either Text Json
derivationsJson derivations = do
  readAll <- traverse (\(name, drv) -> (,) (name, drv) <$> readDerivation drv) named
  shown <- traverse (\((name, drv), settled) -> dumpDerivation name drv settled) readAll
  pure (JsonObject (Map.fromList [(versionMember, JsonInt derivationJsonVersion), (derivationsMember, JsonObject shown)]))
  where
    named = Map.fromList [(storePathBasename path, (name, drv)) | (path, drv) <- derivations, Just name <- [derivationName path]]

-- | The name of the derivation a @.drv@ path holds: the path's name without
-- its extension.
derivationName :: StorePath -> Maybe Text
derivationName path = T.stripSuffix drvExtension (spName path)

-- ---------------------------------------------------------------------------
-- A derivation
-- ---------------------------------------------------------------------------

-- | What upstream settles as it reads a derivation, before it dumps any:
-- the JSON of each output, which needs its hash read, and the structured
-- attributes, which leave the environment.
readDerivation :: Derivation -> Either Text (Map.Map Text Json, Maybe Json)
readDerivation drv =
  (,)
    <$> traverse outputJson (Map.fromList [(doName output, output) | output <- drvOutputs drv])
    <*> traverse structuredAttrsJson (Map.lookup structuredAttrsKey (drvEnv drv))

-- | A derivation read ('readDerivation') as JSON, its strings dumped.
dumpDerivation :: Text -> Derivation -> (Map.Map Text Json, Maybe Json) -> Either Text Json
dumpDerivation name drv (outputs, structured) = do
  args <- traverse utf8String (drvArgs drv)
  builder <- utf8String (drvBuilder drv)
  env <- traverse utf8String (Map.delete structuredAttrsKey (drvEnv drv))
  pure . JsonObject . Map.fromList $
    [ (nameMember, JsonString name),
      (versionMember, JsonInt derivationJsonVersion),
      (outputsMember, JsonObject outputs),
      (inputsMember, inputsJson drv),
      (systemMember, JsonString (platformToText (drvPlatform drv))),
      (builderMember, JsonString builder),
      (argsMember, JsonArray (map JsonString args)),
      (envMember, JsonObject (Map.map JsonString env))
    ]
      ++ [(structuredAttrsMember, attrs) | Just attrs <- [structured]]

-- | A derivation's inputs: its sources and each input derivation by base
-- name, with its outputs as a set.
inputsJson :: Derivation -> Json
inputsJson drv =
  JsonObject . Map.fromList $
    [ (srcsMember, JsonArray (map JsonString (Set.toAscList (Set.fromList (map storePathBasename (drvInputSrcs drv)))))),
      (drvsMember, JsonObject (Map.fromList [(storePathBasename input, inputDrv outputNames) | (input, outputNames) <- Map.toList (drvInputDrvs drv)]))
    ]
  where
    inputDrv outputNames =
      JsonObject . Map.fromList $
        [ (outputsMember, JsonArray (map JsonString (Set.toAscList (Set.fromList outputNames)))),
          (dynamicOutputsMember, JsonObject Map.empty)
        ]

-- ---------------------------------------------------------------------------
-- Outputs
-- ---------------------------------------------------------------------------

-- | An output as upstream writes it: its path when it is input-addressed,
-- and its method and hash, the hash in SRI, when it is fixed.  The
-- algorithm is one the derivation's reading accepted, so no experimental
-- feature decides how it is read here.
outputJson :: DerivationOutput -> Either Text Json
outputJson output
  | T.null (doHashAlgo output) = Right (JsonObject (Map.singleton pathMember (JsonString (storePathBasename (doPath output)))))
  | otherwise = do
      digest <- first (refusalText noFeatures) (digestByLength algo (doHash output))
      pure (JsonObject (Map.fromList [(methodMember, JsonString (methodName method)), (hashMember, JsonString (algo <> "-" <> B64.encode digest))]))
  where
    (method, algo) = splitMethod (doHashAlgo output)

-- | The method an algorithm field's prefix names, and the algorithm after
-- it: @r:@ marks a NAR hash, and a field without it hashes a flat file.
splitMethod :: Text -> (FileIngestionMethod, Text)
splitMethod algoField = case T.stripPrefix (fileIngestionPrefix NarIngestion) algoField of
  Just algo -> (NarIngestion, algo)
  Nothing -> (FlatIngestion, algoField)

-- | A method's name in the JSON, as upstream writes it.
methodName :: FileIngestionMethod -> Text
methodName method = case method of
  FlatIngestion -> "flat"
  NarIngestion -> "nar"

-- ---------------------------------------------------------------------------
-- Structured attributes
-- ---------------------------------------------------------------------------

-- | The attributes a @__json@ entry holds, as the object they are.
structuredAttrsJson :: ByteString -> Either Text Json
structuredAttrsJson encoded = (\(StructuredAttrs members) -> JsonObject members) <$> readStructuredAttrs encoded

-- ---------------------------------------------------------------------------
-- Strings that are not UTF-8
-- ---------------------------------------------------------------------------

-- | The text a string of bytes is, or nlohmann's refusal to dump it.  The
-- bytes are decoded once 'utf8Fault' has found them well-formed, so the
-- decode substitutes nothing.
utf8String :: ByteString -> Either Text Text
utf8String bytes = case utf8Fault bytes of
  Just fault -> Left (faultMessage fault)
  Nothing -> Right (TE.decodeUtf8With lenientDecode bytes)

-- | Where bytes stop being well-formed UTF-8, as nlohmann's string escape
-- finds it.
data Utf8Fault
  = -- | A byte, at this index, that no well-formed sequence has there.
    BadByte !Int !Word8
  | -- | The bytes end inside a sequence; this is their last byte.
    Incomplete !Word8

-- | The first fault of a string of bytes as UTF-8, by the table of
-- well-formed byte sequences in the Unicode standard (Table 3-7), which
-- bounds the second byte of a sequence by its first.
utf8Fault :: ByteString -> Maybe Utf8Fault
utf8Fault bytes = BS.unsnoc bytes >>= \(_, final) -> lead final 0 bytes
  where
    lead final !index remaining = case BS.uncons remaining of
      Nothing -> Nothing
      Just (byte, rest)
        | byte < firstNonAscii -> lead final (index + 1) rest
        | Just (low, high, more) <- sequenceShape byte -> second final (index + 1) low high more rest
        | otherwise -> Just (BadByte index byte)
    second final !index low high more remaining = case BS.uncons remaining of
      Nothing -> Just (Incomplete final)
      Just (byte, rest)
        | byte >= low && byte <= high -> trailing final (index + 1) more rest
        | otherwise -> Just (BadByte index byte)
    trailing final !index !count remaining
      | count == 0 = lead final index remaining
      | otherwise = case BS.uncons remaining of
          Nothing -> Just (Incomplete final)
          Just (byte, rest)
            | byte >= continuationLow && byte <= continuationHigh -> trailing final (index + 1) (count - 1) rest
            | otherwise -> Just (BadByte index byte)

-- | What follows a first byte that starts a multi-byte sequence: the range
-- of the second byte, and how many continuation bytes come after it.  A
-- byte that starts none, a continuation byte among them, has no shape.
sequenceShape :: Word8 -> Maybe (Word8, Word8, Int)
sequenceShape byte
  | byte >= 0xC2 && byte <= 0xDF = Just (continuationLow, continuationHigh, 0)
  | byte == 0xE0 = Just (0xA0, continuationHigh, 1)
  | byte >= 0xE1 && byte <= 0xEC = Just (continuationLow, continuationHigh, 1)
  | byte == 0xED = Just (continuationLow, 0x9F, 1)
  | byte >= 0xEE && byte <= 0xEF = Just (continuationLow, continuationHigh, 1)
  | byte == 0xF0 = Just (0x90, continuationHigh, 2)
  | byte >= 0xF1 && byte <= 0xF3 = Just (continuationLow, continuationHigh, 2)
  | byte == 0xF4 = Just (continuationLow, 0x8F, 2)
  | otherwise = Nothing

-- | The lowest byte that is not ASCII, and the lowest and highest
-- continuation byte.
firstNonAscii, continuationLow, continuationHigh :: Word8
firstNonAscii = 0x80
continuationLow = 0x80
continuationHigh = 0xBF

-- | nlohmann's refusal of a fault, as its serializer words it: the byte in
-- upper-case hex.
faultMessage :: Utf8Fault -> Text
faultMessage fault =
  "[json.exception.type_error.316] " <> case fault of
    BadByte index byte -> "invalid UTF-8 byte at index " <> T.pack (show index) <> ": 0x" <> hexByte byte
    Incomplete byte -> "incomplete UTF-8 string; last byte: 0x" <> hexByte byte
  where
    hexByte = T.toUpper . T.pack . byteToHex
