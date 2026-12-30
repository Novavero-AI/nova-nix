{-# LANGUAGE LambdaCase #-}

-- | The attributes of a flake's outputs as the commands read them, each known
-- by the names that lead to it.  What a string refers to in the store is
-- passed over.
module Nix.Flake.Place
  ( Place (..),
    pathText,
    attributesAt,
    attributeAt,
    requiredAt,
    stringAt,
  )
where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.ErrorText (escapedControls)
import Nix.Eval (MonadEval (..), NixValue (..), Thunk, attrSetLookup, attrSetToAscList, force, typeName)
import Nix.Eval.Types (throwOutside)

-- | A value below a flake's outputs, and the names that lead to it, the
-- innermost first.
data Place = Place ![Text] !Thunk

-- | A place as messages name it, a control character in a name escaped.
pathText :: [Text] -> Text
pathText = T.intercalate "." . map escapedControls . reverse

-- | A set's attributes in the order of their names.
attributesAt :: (MonadEval m) => Place -> m [(Text, Place)]
attributesAt (Place names thunk) =
  force thunk >>= \case
    VAttrs attrs -> map (\(name, value) -> (name, Place (name : names) value)) <$> attrSetToAscList attrs
    _ -> throwEvalError ("'" <> pathText names <> "' is not an attribute set")

-- | An attribute of a set, and none of any other value.
attributeAt :: (MonadEval m) => Text -> Place -> m (Maybe Place)
attributeAt name (Place names thunk) =
  force thunk >>= \case
    VAttrs attrs -> fmap (Place (name : names)) <$> attrSetLookup name attrs
    _ -> pure Nothing

-- | An attribute a value must have.  Upstream does not count a missing one
-- as a failure to evaluate, so it ends the command in legacy packages too.
requiredAt :: (MonadEval m) => Text -> Place -> m Place
requiredAt name place@(Place names _) =
  attributeAt name place >>= maybe (throwOutside ("attribute '" <> pathText (name : names) <> "' does not exist")) pure

-- | A string's bytes, or a path's.
stringAt :: (MonadEval m) => Place -> m ByteString
stringAt (Place names thunk) =
  force thunk >>= \case
    VStr bytes _ -> pure bytes
    VPath path -> pure (TE.encodeUtf8 path)
    other -> throwEvalError ("'" <> pathText names <> "' is not a string but " <> typeName other)
