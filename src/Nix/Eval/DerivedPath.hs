{-# LANGUAGE LambdaCase #-}

-- | A target value that names one store path or one output of a derivation
-- instead of holding derivations, which the installables of upstream's
-- @nix derivation show@, @nix develop@ and @nix print-dev-env@ read a
-- value as before they search it for derivations ("Nix.Eval.GetDrvs").
--
-- A path value names the store path it is copied to, under the name
-- @source@.  A string is read through its context, which must hold exactly
-- one element: a store path, which the string must spell, or an output of a
-- derivation, which the string must spell the path of as the derivation's
-- recipe gives it.
module Nix.Eval.DerivedPath
  ( DerivedTarget (..),
    singleDerivedTarget,
  )
where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAscii, isPrint, ord)
import Data.Either (fromRight)
import Data.Foldable (find)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Derivation (Derivation (..), DerivationOutput (..))
import Nix.Eval (MonadEval (..), NixValue (..), derivationAt)
import Nix.Eval.Types (StringContext (..), StringContextElement (..), addErrorTrace)
import Nix.Hash (byteToHex)
import Nix.Store.Path (StorePath, defaultStoreDir, parseStorePath, storePathToText)

-- | What a value names.
data DerivedTarget
  = -- | A store path itself.
    OpaqueTarget !StorePath
  | -- | An output of a derivation: its @.drv@ path and the output's name.
    BuiltTarget !StorePath !Text
  deriving (Eq, Show)

-- | The name a path value's copy is given.
sourceCopyName :: Text
sourceCopyName = "source"

-- | What a value names when it is a path or a string, and none when it is
-- anything else, which is searched for derivations.  The target is named
-- as @-A@ names it, none for the target itself, in the line a failure is
-- given.
singleDerivedTarget :: (MonadEval m) => Maybe Text -> NixValue -> m (Maybe DerivedTarget)
singleDerivedTarget attrPath = \case
  VPath path -> do
    copied <- storeSourcePath (Just sourceCopyName) path
    maybe (throwEvalError ("path '" <> copied <> "' is not in the Nix store")) (pure . Just . OpaqueTarget) (parseStorePath defaultStoreDir copied)
  VStr bytes (StringContext context) -> Just <$> fromContext attrPath bytes (Set.toList context)
  _ -> pure Nothing

-- | The target a string's context names, when the string spells that
-- target's path: a context of any other size, a context of a whole
-- derivation's closure and a string that spells something else are refused
-- in upstream's words, with the line naming the target, whatever bytes the
-- string holds ('shownString').  A derivation that does not have the output
-- the context names is refused without it, as reading a derivation's recipe
-- fails without it.
fromContext :: (MonadEval m) => Maybe Text -> BS.ByteString -> [StringContextElement] -> m DerivedTarget
fromContext attrPath bytes = \case
  [SCPlain path] -> do
    let expected = storePathToText defaultStoreDir path
    unless (spellsAs expected) $
      refusedAbout (\shown -> "path string '" <> shown <> "' has context with the different path '" <> expected <> "'")
    pure (OpaqueTarget path)
  [SCAllOutputs _] ->
    refusedAbout (\shown -> "string '" <> shown <> "' has a context which refers to a complete source and binary closure. This is not supported at this time")
  [SCDrvOutput drvPath output] -> do
    let printed = storePathToText defaultStoreDir drvPath
    drv <- derivationAt drvPath
    case find ((== output) . doName) (drvOutputs drv) of
      Nothing -> throwEvalError ("derivation '" <> printed <> "' does not have output '" <> output <> "'")
      Just out -> do
        let expected = storePathToText defaultStoreDir (doPath out)
        unless (spellsAs expected) $
          refusedAbout $ \shown ->
            "string '"
              <> shown
              <> "' has context with the output '"
              <> output
              <> "' from derivation '"
              <> printed
              <> "', but the string is not the right placeholder for this derivation output. It should be '"
              <> expected
              <> "'"
        pure (BuiltTarget drvPath output)
  context ->
    refusedAbout (\shown -> "string '" <> shown <> "' has " <> T.pack (show (length context)) <> " entries in its context. It should only have exactly one entry")
  where
    spellsAs expected = bytes == TE.encodeUtf8 expected
    refusedAbout message = refusedAt attrPath (message (shownString bytes))

-- | A string as a refusal names it: as it reads when it is UTF-8, and
-- otherwise byte by byte, each byte that is no printable ASCII character
-- written as @\\xNN@, so a byte is never replaced by another.
shownString :: BS.ByteString -> Text
shownString bytes = fromRight escaped (TE.decodeUtf8' bytes)
  where
    escaped = T.concat (map shownByte (BC.unpack bytes))
    shownByte char
      | isAscii char && isPrint char = T.singleton char
      | otherwise = "\\x" <> T.pack (byteToHex (fromIntegral (ord char)))

-- | A refusal of a string's context, given the line naming the target.
refusedAt :: (MonadEval m) => Maybe Text -> Text -> m a
refusedAt attrPath message = addErrorTrace ("while evaluating the attribute '" <> fromMaybe "" attrPath <> "'") (throwEvalError message)
