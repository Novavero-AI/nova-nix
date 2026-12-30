{-# LANGUAGE LambdaCase #-}

-- | What an attribute of a flake is to a command that builds, installs or
-- shows it: one derivation, with the outputs that are wanted of it, or one
-- store path.
--
-- A flake names its packages, so unlike the value of a file, a set here is
-- not searched for the derivations in it.
module Nix.Flake.Installable
  ( -- * Looking an attribute up
    lookUpOutput,
    attributePathText,
    spelledAttributePath,

    -- * What it is
    Installable (..),
    Package (..),
    flakeInstallable,
    wantedOutputs,
  )
where

import Control.Monad (join, unless, (>=>))
import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Daemon.Protocol (OutputName (..), OutputsSpec, namedOutputs, outputsSpecNames, someOutputs)
import Nix.Derivation (Derivation (..), DerivationOutput (..), absentOutputMessage, drvExtension)
import Nix.Eval (MonadEval (..), NixValue (..), Thunk (..), attrSetLookup, attrSetToAscList, decodedText, force, forceStringNoCtx, typeName)
import Nix.Eval.DerivedPath (DerivedTarget, singleDerivedTarget)
import Nix.Eval.Print (PrintOptions (..), printValue)
import Nix.Eval.Types (clistThunks)
import Nix.Flake.Attribute (Lookup (..))
import Nix.Store.Path (StorePath (spName), defaultStoreDir, parseStorePath, storePathBasename)

-- ---------------------------------------------------------------------------
-- Looking an attribute up
-- ---------------------------------------------------------------------------

-- | Look the names of an attribute path up, one in the value of the one
-- before it, from the cell of a flake's outputs.  Each value is evaluated to
-- look in it, and the one found is not.  No function is called and no list
-- is indexed, and a value that is no set has no names in it.
lookUpOutput :: (MonadEval m) => Thunk -> [Text] -> m (Lookup Thunk)
lookUpOutput cell = \case
  [] -> pure (Provided cell)
  name : below ->
    force cell >>= \case
      VAttrs attrs ->
        attrSetLookup name attrs >>= \case
          Just found -> lookUpOutput found below
          Nothing -> Missing name . map fst <$> attrSetToAscList attrs
      _ -> pure (Missing name [])

-- | An attribute path as messages write it, which quote no name.
attributePathText :: [Text] -> Text
attributePathText = T.intercalate "."

-- | An attribute path as a profile keeps it, to be read again: a name that
-- holds a dot is in quotes, where upstream leaves them out and then reads
-- another path.
spelledAttributePath :: [Text] -> Text
spelledAttributePath = T.intercalate "." . map spelled
  where
    spelled name
      | T.any (== '.') name = "\"" <> name <> "\""
      | otherwise = name

-- ---------------------------------------------------------------------------
-- What it is
-- ---------------------------------------------------------------------------

-- | What an attribute of a flake names.
data Installable
  = -- | A store path, or an output of a derivation, which a path or a string
    -- names.
    NamedPath !DerivedTarget
  | NamedPackage !Package
  deriving (Eq, Show)

-- | A derivation, and what is wanted of it.
data Package = Package
  { pkDerivation :: !StorePath,
    pkOutputs :: !OutputsSpec,
    -- | The priority it asks for in a profile, its @meta.priority@.
    pkPriority :: !(Maybe Int64)
  }
  deriving (Eq, Show)

-- | What the attribute at a path names, given its cell and the outputs that
-- were asked for with a @^@.  With none, the outputs are the one that
-- @outputName@ names, for a set that says it stands for that output, or
-- else those that @meta.outputsToInstall@ names, or else @out@.
flakeInstallable :: (MonadEval m) => Maybe OutputsSpec -> [Text] -> Thunk -> m Installable
flakeInstallable asked path cell = do
  derivation <- member "type" located >>= maybe (pure False) (fmap (== "derivation") . string)
  if derivation then NamedPackage <$> package asked located else force cell >>= named
  where
    located = Located path cell
    shown = "'" <> attributePathText path <> "'"
    named value = singleDerivedTarget ("while evaluating the flake output attribute " <> shown) value >>= maybe (refused value) (pure . NamedPath)
    refused value = do
      printed <- printValue PrintForError value
      throwEvalError ("expected flake output attribute " <> shown <> " to be a derivation or path but found " <> typeName value <> ": " <> printed)

-- | A derivation and what is wanted of it.  It is read in upstream's order,
-- which decides what is refused first, and what no answer depends on is not
-- evaluated.
package :: (MonadEval m) => Maybe OutputsSpec -> Located -> m Package
package asked located@(Located path _) = do
  derivation <- member "drvPath" located >>= maybe missingPath string >>= derivationPath
  specified <- member "outputSpecified" located
  meta <- maybe (member "meta" located) (const (pure Nothing)) specified
  priority <- traverse (member "priority") meta >>= traverse integer . join
  outputs <- maybe (named <$> chosen specified meta) pure asked
  pure (Package derivation outputs priority)
  where
    missingPath = throwEvalError ("attribute '" <> attributePathText (path ++ ["drvPath"]) <> "' does not exist")
    named = fromMaybe (someOutputs (OutputName "out" :| [])) . namedOutputs
    chosen specified meta = case specified of
      Just flag ->
        boolean flag >>= \stands ->
          if stands then member "outputName" located >>= maybe (pure Set.empty) (fmap Set.singleton . (string >=> outputName)) else pure Set.empty
      Nothing -> traverse (member "outputsToInstall") meta >>= maybe (pure Set.empty) outputNames . join
    outputNames = list >=> fmap Set.fromList . traverse (addErrorTrace "while evaluating an attribute for caching" . forceStringNoCtx >=> outputName)
    outputName = fmap OutputName . decodedText "the output name of a derivation"

-- | The store path of a derivation that a string spells.
derivationPath :: (MonadEval m) => ByteString -> m StorePath
derivationPath bytes = do
  text <- decodedText "the path of a derivation" bytes
  path <- maybe (throwEvalError ("path '" <> text <> "' is not in the Nix store")) pure (parseStorePath defaultStoreDir text)
  unless (drvExtension `T.isSuffixOf` spName path) $
    throwEvalError ("store path '" <> storePathBasename path <> "' is not a valid derivation path")
  pure path

-- | The outputs of a derivation that are wanted, in the order of their
-- names, or the refusal of one it has not.
wantedOutputs :: StorePath -> Derivation -> OutputsSpec -> Either Text [DerivationOutput]
wantedOutputs path drv = maybe (Right (Map.elems outputs)) (traverse output . Set.toAscList) . outputsSpecNames
  where
    outputs = Map.fromList [(doName given, given) | given <- drvOutputs drv]
    output (OutputName name) = maybe (Left (absentOutputMessage path name)) Right (Map.lookup name outputs)

-- ---------------------------------------------------------------------------
-- Attributes on the way
-- ---------------------------------------------------------------------------

-- | A cell, and the attribute path it is at.
data Located = Located ![Text] !Thunk

-- | An attribute of what a cell holds, if that is a set that has it.
member :: (MonadEval m) => Text -> Located -> m (Maybe Located)
member name (Located path cell) =
  force cell >>= \case
    VAttrs attrs -> fmap (Located (path ++ [name])) <$> attrSetLookup name attrs
    _ -> pure Nothing

-- | What a function takes from what a cell holds, or the refusal of a value
-- it takes nothing from, which says what the value is not.
taken :: (MonadEval m) => (NixValue -> Text) -> (NixValue -> Maybe a) -> Located -> m a
taken isNot from (Located path cell) = do
  value <- force cell
  maybe (throwEvalError ("'" <> attributePathText path <> "' is not " <> isNot value)) pure (from value)

string :: (MonadEval m) => Located -> m ByteString
string = taken (("a string but " <>) . typeName) $ \case
  VStr bytes _ -> Just bytes
  _ -> Nothing

boolean :: (MonadEval m) => Located -> m Bool
boolean = taken (const "a Boolean") $ \case
  VBool flag -> Just flag
  _ -> Nothing

integer :: (MonadEval m) => Located -> m Int64
integer = taken (const "an integer") $ \case
  VInt n -> Just n
  _ -> Nothing

list :: (MonadEval m) => Located -> m [Thunk]
list = taken (const "a list") listed >=> fmap (map Thunk) . clistThunks
  where
    listed = \case
      VList elements -> Just elements
      _ -> Nothing
