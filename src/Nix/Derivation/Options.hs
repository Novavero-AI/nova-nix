-- | A derivation's options: what its attributes ask of whatever realises
-- it, read as upstream reads them.
--
-- A derivation's attributes are the structured attributes its environment
-- holds under @__json@, when it holds that entry, and otherwise the
-- environment itself ('environmentAttrs').  Its options are read from them
-- ('derivationOptions').  Upstream reads every option together, as the goal
-- for a derivation starts and as evaluation fills in an input-addressed
-- derivation's output paths, and refuses a structured attribute of the
-- wrong type, an t'AttributeRefusal', under a line naming it, whatever the
-- option would have decided.  The sandbox reads its own options as a build
-- starts, with the same readers ('derivationBoolAttr',
-- 'derivationStringAttr', 'derivationStringsAttr').
module Nix.Derivation.Options
  ( -- * A derivation's attributes
    DerivationAttrs (..),
    environmentAttrs,
    derivationAttrs,

    -- * Reading an attribute
    AttributeRefusal (..),
    attributeContext,
    attributeRefusal,
    derivationBoolAttr,
    derivationStringAttr,
    derivationStringsAttr,

    -- * A derivation's options
    DerivationOptions (..),
    derivationOptions,
  )
where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.Derivation (Derivation (..))
import Nix.Derivation.StructuredAttrs (structuredAttrsKey)
import Nix.Json (Json (..), expectJson, parseJsonBytes, refusalText)
import Nix.Store.Path (StorePath, defaultStoreDir, storePathBasename, storePathToText)

-- ---------------------------------------------------------------------------
-- A derivation's attributes
-- ---------------------------------------------------------------------------

-- | Where a derivation's attributes are read from.
data DerivationAttrs
  = -- | The structured attributes of a derivation that has them, parsed.
    AttrsInJson !Json
  | -- | The environment of a derivation without structured attributes.
    AttrsInEnvironment !(Map Text ByteString)
  deriving (Eq, Show)

-- | The attributes an environment holds, told apart as upstream tells
-- them apart: the structured attributes its @__json@ entry holds, its
-- bytes parsed as JSON, when it has that entry, and otherwise the
-- environment itself.  Evaluation reads a derivation's attributes this way
-- as it makes the derivation, and the goal for a derivation as it starts,
-- so the two find the same attributes, though an attribute named @__json@
-- set them without @__structuredAttrs@.  A refusal is the JSON library's
-- words for an entry that is not JSON.
environmentAttrs :: Map Text ByteString -> Either Text DerivationAttrs
environmentAttrs env = case Map.lookup structuredAttrsKey env of
  Nothing -> Right (AttrsInEnvironment env)
  Just encoded -> AttrsInJson <$> first refusalText (parseJsonBytes encoded)

-- | The attributes of the derivation at a @.drv@ path ('environmentAttrs'),
-- structured attributes that are not JSON refused naming the derivation.
-- Upstream reads them for every derivation it has a goal for, before it
-- looks at the outputs.
derivationAttrs :: StorePath -> Derivation -> Either Text DerivationAttrs
derivationAttrs drvPath drv = first unreadable (environmentAttrs (drvEnv drv))
  where
    unreadable reason =
      "cannot process " <> structuredAttrsKey <> " attribute of '" <> storePathBasename drvPath <> "': " <> reason

-- ---------------------------------------------------------------------------
-- Reading an attribute
-- ---------------------------------------------------------------------------

-- | An attribute of a derivation's structured attributes whose value is
-- not of the type upstream reads it as: the attribute's name, and
-- upstream's refusal of the value, which it reports under a line naming
-- the attribute ('attributeContext').
data AttributeRefusal = AttributeRefusal
  { -- | The attribute's name.
    refusedAttribute :: !Text,
    -- | Why its value is refused ('Nix.Json.expectJson').
    valueRefusal :: !Text
  }
  deriving (Eq, Show)

-- | The line of context upstream reports an t'AttributeRefusal' under,
-- naming the attribute.
attributeContext :: AttributeRefusal -> Text
attributeContext refusal = "while parsing attribute \"" <> refusedAttribute refusal <> "\""

-- | An t'AttributeRefusal' of the derivation at a @.drv@ path as upstream's
-- goal for the derivation reports it: under a line naming the derivation
-- and the line naming the attribute ('attributeContext'), put on one line
-- as nova-nix reports such context.
attributeRefusal :: StorePath -> AttributeRefusal -> Text
attributeRefusal drvPath refusal =
  "while parsing derivation '" <> storePathToText defaultStoreDir drvPath <> "': " <> attributeContext refusal <> ": " <> valueRefusal refusal

-- | The one environment value upstream reads as a true Boolean attribute,
-- which is how evaluation writes @true@; @false@ is written as the empty
-- string.
environmentTrue :: ByteString
environmentTrue = "1"

-- | A Boolean attribute, as upstream reads one: the default when the
-- derivation lacks the attribute.  In structured attributes it is a JSON
-- Boolean, and any other value there is refused; in the environment only
-- @1@ is true.  Structured attributes that are not a JSON object hold no
-- attribute, as nlohmann's @find@ finds nothing in such a value.
boolAttr :: Text -> Bool -> DerivationAttrs -> Either AttributeRefusal Bool
boolAttr name def (AttrsInEnvironment env) =
  Right (maybe def (== environmentTrue) (Map.lookup name env))
boolAttr name def (AttrsInJson (JsonObject members)) =
  maybe (Right def) (first (AttributeRefusal name) . expectJson "boolean" jsonBool) (Map.lookup name members)
  where
    jsonBool value = case value of
      JsonBool flag -> Just flag
      _ -> Nothing
boolAttr _ def (AttrsInJson _) = Right def

-- | A Boolean attribute of the derivation at a @.drv@ path ('boolAttr'),
-- refused as the derivation's goal refuses it ('attributeRefusal').
derivationBoolAttr :: StorePath -> Text -> Bool -> DerivationAttrs -> Either Text Bool
derivationBoolAttr drvPath name def = first (attributeRefusal drvPath) . boolAttr name def

-- | A string attribute of the derivation at a @.drv@ path: 'Nothing' when
-- the derivation lacks the attribute.  In the environment it is the
-- variable's bytes; in structured attributes it is a JSON string, its
-- UTF-8 bytes, and any other value there is upstream's refusal
-- ('attributeRefusal').
derivationStringAttr :: StorePath -> Text -> DerivationAttrs -> Either Text (Maybe ByteString)
derivationStringAttr _ name (AttrsInEnvironment env) = Right (Map.lookup name env)
derivationStringAttr drvPath name (AttrsInJson (JsonObject members)) =
  traverse (first (attributeRefusal drvPath . AttributeRefusal name) . fmap TE.encodeUtf8 . expectJson "string" jsonString) (Map.lookup name members)
derivationStringAttr _ _ (AttrsInJson _) = Right Nothing

-- | An attribute of the derivation at a @.drv@ path that is a set of
-- strings: 'Nothing' when the derivation lacks the attribute.  In the
-- environment it is the variable's bytes split at spaces, tabs, carriage
-- returns and newlines, the separators upstream splits at, with no empty
-- token; in structured attributes it is a JSON array of strings, and
-- anything else there is upstream's refusal of the first value of the
-- wrong type ('attributeRefusal').
derivationStringsAttr :: StorePath -> Text -> DerivationAttrs -> Either Text (Maybe [ByteString])
derivationStringsAttr _ name (AttrsInEnvironment env) =
  Right (filter (not . BS.null) . BS.splitWith (`BS.elem` tokenSeparators) <$> Map.lookup name env)
  where
    tokenSeparators = " \t\n\r"
derivationStringsAttr drvPath name (AttrsInJson (JsonObject members)) =
  traverse (first (attributeRefusal drvPath . AttributeRefusal name) . strings) (Map.lookup name members)
  where
    strings value = expectJson "array" jsonArray value >>= traverse (fmap TE.encodeUtf8 . expectJson "string" jsonString)
    jsonArray value = case value of
      JsonArray items -> Just items
      _ -> Nothing
derivationStringsAttr _ _ (AttrsInJson _) = Right Nothing

-- | A JSON value's text, when it is a string.
jsonString :: Json -> Maybe Text
jsonString value = case value of
  JsonString text -> Just text
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- A derivation's options
-- ---------------------------------------------------------------------------

-- | The options a derivation's attributes give it, which upstream reads
-- together: as the goal for the derivation starts, whatever the settings
-- say and whether or not its outputs are valid, and as evaluation fills in
-- the output paths of an input-addressed derivation.  So an option of the
-- wrong type is refused there, before anything asks whether it matters.
-- These are the options nova-nix reads there; the sandbox's are read as a
-- build starts ("Nix.Builder.Sandbox").
newtype DerivationOptions = DerivationOptions
  { -- | @allowSubstitutes@: whether the derivation's own outputs may come
    -- from a cache, which "Nix.Realise" weighs with the settings, true when
    -- the derivation lacks the attribute.
    optionsAllowSubstitutes :: Bool
  }
  deriving (Eq, Show)

-- | The attribute a derivation forbids substitutes with.
allowSubstitutesAttr :: Text
allowSubstitutesAttr = "allowSubstitutes"

-- | A derivation's options, read from its attributes as upstream reads
-- them, or the refusal of the first one of the wrong type.
derivationOptions :: DerivationAttrs -> Either AttributeRefusal DerivationOptions
derivationOptions attrs = DerivationOptions <$> boolAttr allowSubstitutesAttr True attrs
