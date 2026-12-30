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
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Derivation (Derivation (..), DerivationOutput (..), drvExtension, platformToText)
import Nix.Derivation.StructuredAttrs (StructuredAttrs (..), readStructuredAttrs, structuredAttrsKey)
import Nix.ExperimentalFeature (noFeatures)
import Nix.Hash (FileIngestionMethod (..), digestByLength, fileIngestionPrefix)
import Nix.Json (Json (..), utf8Text, versionMember)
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
derivationsMember, nameMember, outputsMember, inputsMember, srcsMember, drvsMember, dynamicOutputsMember, systemMember, builderMember, argsMember, envMember, structuredAttrsMember :: Text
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
  args <- traverse utf8Text (drvArgs drv)
  builder <- utf8Text (drvBuilder drv)
  env <- traverse utf8Text (Map.delete structuredAttrsKey (drvEnv drv))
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
