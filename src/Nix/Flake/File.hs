{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | What a @flake.nix@ says of its flake: its description, the inputs it
-- takes, and the settings it asks for.
--
-- A flake's inputs are read to lock them, so what the file says of them is
-- written out: a string, a number, a set and so on, or a variable that stands
-- for a value there is already ('Nix.Eval.forceLiteral').  Anything that
-- takes a computation, such as a string that interpolates another, is
-- refused and not computed.  Three things are computed all the same: a name
-- of the file's own set that is not written out and the @__overrides@ of a
-- recursive set, wherever one is, as evaluating a set to its attributes
-- computes them, and the @publicKeys@ of an input, which any value may be.
--
-- The outputs are a function, which nothing here calls.  The arguments it
-- names are inputs too, and one the file says nothing else of is the flake
-- the registries know by that name.
module Nix.Flake.File
  ( -- * Flakes
    FlakeFile (..),
    FlakeInput (..),
    InputSource (..),
    FlakeSetting (..),
    ConfigSetting (..),
    parseInputPath,

    -- * Reading
    FlakeSource (..),
    readFlakeFile,
  )
where

import Control.Monad (foldM, forM_, unless, (>=>))
import Data.Bifunctor (first)
import Data.Bits (toIntegralSized)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.ErrorText (escapedControls)
import Nix.Eval (EvalPolicy (..), MonadEval (..), NixValue (..), Thunk (..), force, forceLiteral, inputStep, typeName, valueToJSON)
import Nix.Eval.EvalFormals (EvalFormal (..), EvalFormals (..))
import Nix.Eval.Policy (hostPathRules)
import Nix.Eval.SourcePos (PosIdx, RecordedPos (..), lookupPos, printPos)
import Nix.Eval.Symbol (symbolText)
import Nix.Eval.TreePath (SourceTree, TreePath, shownTreePath, treePathNames, treePathOf)
import Nix.Eval.Types (AttrEntry (..), AttrSet, attrSetEntries, bytesToTextLossy, clistThunks, readThunkValueOrKind)
import Nix.ExperimentalFeature (requireFeature, verifiedFetchesFeature)
import Nix.Expr.Print (positionText)
import Nix.Fetch.Attrs (AttrValue (..), Attrs)
import Nix.Fetch.Input (TreeRequirement (..), isFlakeId)
import Nix.Flake.Lock (InputName, InputPath (..))
import Nix.Flake.Ref (FlakeRef, inputFlakeRefFromAttrs, parseFlakeRef, parseInputFlakeRef)
import Nix.Json (renderJson)

-- ---------------------------------------------------------------------------
-- Flakes
-- ---------------------------------------------------------------------------

-- | What a @flake.nix@ says of its flake, but for its outputs.
data FlakeFile = FlakeFile
  { ffDescription :: !(Maybe ByteString),
    -- | The inputs the flake takes, those only its outputs function names
    -- among them.
    ffInputs :: !(Map InputName FlakeInput),
    -- | What the flake asks of the fetch of its own tree, the attributes of
    -- its @self@ input.
    ffSelfAttrs :: !Attrs,
    -- | The settings the flake asks to be used with, its @nixConfig@.
    ffConfig :: !(Map Text FlakeSetting)
  }
  deriving (Eq, Show)

-- | An input as a flake writes it.
data FlakeInput = FlakeInput
  { -- | Where the input comes from.  One that says nothing of it is the
    -- flake the registries know by the input's name.
    fiSource :: !(Maybe InputSource),
    -- | Whether it is a flake, and not only a tree.
    fiIsFlake :: !Bool,
    -- | What the flake says in place of what the input's own @flake.nix@
    -- says of its inputs.
    fiOverrides :: !(Map InputName FlakeInput)
  }
  deriving (Eq, Show)

-- | Where an input comes from.
data InputSource
  = -- | What a reference names.  The path of a @path@ input may be relative,
    -- from the directory of the flake that writes it.
    FromReference !FlakeRef
  | -- | Another input, which it follows, by its path from the flake that
    -- writes it.
    FromInput !InputPath
  deriving (Eq, Show)

-- | Read the path a @follows@ names an input by, its names separated by
-- slashes, an empty one passed over.
parseInputPath :: ByteString -> Either Text InputPath
parseInputPath = fmap InputPath . traverse name . filter (not . BS.null) . BC.split '/'
  where
    name element
      | isFlakeId element = Right (bytesToTextLossy element)
      | otherwise = Left ("invalid flake input attribute path element '" <> escapedControls (bytesToTextLossy element) <> "'")

-- | The value of a setting a flake asks for.
data ConfigSetting
  = ConfigString !ByteString
  | ConfigInt !Int64
  | ConfigBool !Bool
  | ConfigStrings ![ByteString]
  deriving (Eq, Show)

-- | A setting as a flake writes it.
data FlakeSetting
  = SettingValue !ConfigSetting
  | -- | A path value.  The setting is the path of a copy in the store, which
    -- is for whoever uses the settings to make and not for reading them.
    SettingPath !Text
  deriving (Eq, Show)

-- | An input nothing is said of.
unstatedInput :: FlakeInput
unstatedInput = FlakeInput Nothing True Map.empty

-- ---------------------------------------------------------------------------
-- Where a flake is read
-- ---------------------------------------------------------------------------

-- | Where a flake is read from, and what messages call it.
data FlakeSource = FlakeSource
  { -- | The flake's reference.
    fsReference :: !Text,
    -- | The tree that holds the flake.
    fsTree :: !SourceTree,
    -- | The flake's directory in that tree.
    fsDirectory :: !TreePath
  }

-- | A path as messages write it: one in the flake's tree below what they
-- call the tree.
shownPath :: FlakeSource -> Text -> Text
shownPath source path = either (const path) (shownTreePath (fsTree source)) (treePathOf hostPathRules (fsTree source) path)

-- | Where something in the @flake.nix@ is, as messages write it.
shownPosition :: (MonadEval m) => FlakeSource -> PosIdx -> m Text
shownPosition source pos =
  lookupPos pos >>= \case
    Just (PosInFile path line column) -> pure (positionText (shownPath source path) line column)
    _ -> printPos pos

-- | The URL of the input a path value names: its path from the flake's
-- directory.  One that is not in the flake's tree is none.
pathUrl :: FlakeSource -> Text -> Maybe ByteString
pathUrl source = either (const Nothing) (Just . ("path:" <>) . TE.encodeUtf8 . relativeTo (treePathNames (fsDirectory source)) . treePathNames) . treePathOf hostPathRules (fsTree source)
  where
    relativeTo (step : from) (name : to) | step == name = relativeTo from to
    relativeTo from to = case map (const "..") from ++ to of
      [] -> "."
      names -> T.intercalate "/" names

-- ---------------------------------------------------------------------------
-- Reading
-- ---------------------------------------------------------------------------

-- | The attributes of a @flake.nix@.
descriptionAttr, inputsAttr, outputsAttr, configAttr :: Text
descriptionAttr = "description"
inputsAttr = "inputs"
outputsAttr = "outputs"
configAttr = "nixConfig"

-- | The input a flake takes itself by, which its @inputs@ say how to fetch
-- and nothing else of.
selfInput :: InputName
selfInput = "self"

-- | Read what a @flake.nix@ says from the set the file is.
readFlakeFile :: (MonadEval m) => FlakeSource -> AttrSet -> m FlakeFile
readFlakeFile source set = do
  attributes <- namedEntries set
  let attribute name = lookup name attributes
  description <- traverse (literal source "a string" stringBytes) (attribute descriptionAttr)
  (stated, selfAttrs) <- maybe (pure (Map.empty, Map.empty)) (readInputs source) (attribute inputsAttr)
  outputs <- maybe (throwEvalError ("flake '" <> fsReference source <> "' lacks attribute '" <> outputsAttr <> "'")) pure (attribute outputsAttr)
  named <- literal source "a function" argumentNames outputs >>= traverse registryInput . filter (/= selfInput)
  settings <- maybe (pure Map.empty) (readConfig source) (attribute configAttr)
  forM_ attributes $ \(name, entry) ->
    unless (name `elem` [descriptionAttr, inputsAttr, outputsAttr, configAttr]) $ do
      at <- shownPosition source (entryPos entry)
      throwEvalError ("flake '" <> fsReference source <> "' has an unsupported attribute '" <> escapedControls name <> "', at " <> at)
  pure (FlakeFile description (Map.union stated (Map.fromList named)) selfAttrs settings)
  where
    registryInput name = do
      ref <- inputStep (\ctx -> parseFlakeRef ctx RequireTree (TE.encodeUtf8 name))
      pure (name, unstatedInput {fiSource = Just (FromReference ref)})

-- | The names of the arguments a function takes from a set it is given, if
-- the value is a function.
argumentNames :: NixValue -> Maybe [Text]
argumentNames = \case
  VLambda _ formals _ -> Just $ case formals of
    EFName _ -> []
    EFSet arguments _ -> map name arguments
    EFNamedSet _ arguments _ -> map name arguments
  VBuiltin _ _ -> Just []
  _ -> Nothing
  where
    name = symbolText . efName

-- | The @inputs@ of a flake, and the attributes its @self@ input has.
readInputs :: (MonadEval m) => FlakeSource -> AttrEntry -> m (Map InputName FlakeInput, Attrs)
readInputs source = literalMembers source >=> foldM member (Map.empty, Map.empty)
  where
    member (inputs, selfAttrs) (name, entry)
      | name == selfInput = (inputs,) <$> (literalMembers source entry >>= foldM inputAttribute Map.empty)
      | otherwise = (\input -> (Map.insert name input inputs, selfAttrs)) <$> readInput source entry

-- | What an input's own @inputs@ say of the inputs of that input.
readOverrides :: (MonadEval m) => FlakeSource -> AttrEntry -> m (Map InputName FlakeInput)
readOverrides source = literalMembers source >=> fmap Map.fromList . traverse override
  where
    override (name, entry)
      | name == selfInput = do
          at <- shownPosition source (entryPos entry)
          throwEvalError ("'" <> selfInput <> "' input attribute not allowed at " <> at)
      | otherwise = (name,) <$> readInput source entry

-- | An input as it is read, one of its attributes after another.
data InputParts = InputParts
  { ipUrl :: !(Maybe ByteString),
    ipFollows :: !(Maybe InputPath),
    ipIsFlake :: !Bool,
    ipOverrides :: !(Map InputName FlakeInput),
    -- | The attributes that are the reference's own.
    ipAttrs :: !Attrs
  }

-- | One input.  Its reference is its @url@, or its attributes where they
-- name a scheme by their @type@.  It takes a call frame, as one that a
-- recursive set binds to a member of itself has no end.
readInput :: (MonadEval m) => FlakeSource -> AttrEntry -> m FlakeInput
readInput source entry = withCallFrame $ do
  parts <- literalMembers source entry >>= foldM part (InputParts Nothing Nothing True Map.empty Map.empty)
  reference <- inputReference parts
  origin <- case (reference, ipFollows parts) of
    (Just _, Just _) -> refused "flake input has both a flake reference and a follows attribute, at "
    (Just ref, Nothing) -> pure (Just (FromReference ref))
    (Nothing, followed) -> pure (FromInput <$> followed)
  pure (FlakeInput origin (ipIsFlake parts) (ipOverrides parts))
  where
    part parts attribute@(name, value) = addErrorTrace ("while evaluating flake attribute '" <> escapedControls name <> "'") $ case name of
      "url" -> (\url -> parts {ipUrl = Just url}) <$> inputUrl source value
      "flake" -> (\isFlake -> parts {ipIsFlake = isFlake}) <$> literal source "a Boolean" flag value
      "inputs" -> (\overrides -> parts {ipOverrides = overrides}) <$> readOverrides source value
      "follows" -> do
        followed <- literal source "a string" stringBytes value >>= either throwEvalError pure . parseInputPath
        pure parts {ipFollows = Just followed}
      _ -> (\attrs -> parts {ipAttrs = attrs}) <$> inputAttribute (ipAttrs parts) attribute
    flag = \case
      VBool given -> Just given
      _ -> Nothing
    inputReference parts
      | Map.member "type" (ipAttrs parts) =
          addErrorTrace "while evaluating flake input" $
            Just <$> inputStep (`inputFlakeRefFromAttrs` maybe id (Map.insert "url" . AttrString) (ipUrl parts) (ipAttrs parts))
      | Just (name, _) <- Map.lookupMin (ipAttrs parts) = refused ("unexpected flake input attribute '" <> escapedControls name <> "', at ")
      | otherwise = traverse (\url -> inputStep (\ctx -> parseInputFlakeRef ctx (if ipIsFlake parts then RequireTree else AllowFile) url)) (ipUrl parts)
    refused message = shownPosition source (entryPos entry) >>= throwEvalError . (message <>)

-- | The @url@ of an input: a string, or a path in the flake's tree.
inputUrl :: (MonadEval m) => FlakeSource -> AttrEntry -> m ByteString
inputUrl source entry = literal source "a string or a path" given entry >>= either url pure
  where
    given = \case
      VStr text _ -> Just (Right text)
      VPath path -> Just (Left path)
      _ -> Nothing
    url path = maybe (outside path) pure (pathUrl source path)
    outside path = do
      at <- shownPosition source (entryPos entry)
      throwEvalError ("input attribute path '" <> escapedControls path <> "' at " <> at <> " must be in the same source tree as " <> shownTreePath (fsTree source) (fsDirectory source))

-- | One attribute of an input's reference added to those before it: a
-- string, a Boolean or an integer.  Public keys may be any value, which is
-- evaluated and held as its JSON.
inputAttribute :: (MonadEval m) => Attrs -> (Text, AttrEntry) -> m Attrs
inputAttribute attrs (name, AttrEntry _ thunk) = do
  value <- readThunkValueOrKind thunk
  (\attr -> Map.insert name attr attrs) <$> case value of
    Right (VStr text _) -> pure (AttrString text)
    Right (VBool flag) -> pure (AttrBool flag)
    Right (VInt n) -> maybe (throwEvalError ("negative value given for flake input attribute " <> escapedControls name <> ": " <> T.pack (show n))) (pure . AttrInt) (toIntegralSized n)
    other
      | name == "publicKeys" -> do
          features <- epExperimentalFeatures <$> evalPolicy
          either throwEvalError pure (requireFeature verifiedFetchesFeature features)
          AttrString . renderJson . fst <$> valueToJSON (force thunk)
      | otherwise -> throwEvalError ("flake input attribute '" <> escapedControls name <> "' is " <> either id typeName other <> " while a string, Boolean, or integer is expected")

-- | The settings of a @nixConfig@.
readConfig :: (MonadEval m) => FlakeSource -> AttrEntry -> m (Map Text FlakeSetting)
readConfig source = literalMembers source >=> fmap Map.fromList . traverse (\(name, entry) -> (name,) <$> setting name (entryThunk entry))
  where
    written = pure . SettingValue
    setting name thunk =
      forceLiteral thunk >>= \case
        Right (VStr text _) -> written (ConfigString text)
        Right (VPath path) -> pure (SettingPath path)
        Right (VInt n) -> written (ConfigInt n)
        Right (VBool flag) -> written (ConfigBool flag)
        Right list@(VList elements) -> do
          values <- clistThunks elements >>= traverse (readThunkValueOrKind . Thunk)
          -- Upstream names the type of the list here, not the element's.
          SettingValue . ConfigStrings <$> traverse (maybe (throwEvalError ("list element in flake configuration setting '" <> escapedControls name <> "' is " <> typeName list <> " while a string is expected")) pure . either (const Nothing) stringBytes) values
        other -> throwEvalError ("flake configuration setting '" <> escapedControls name <> "' is " <> either id typeName other)

-- ---------------------------------------------------------------------------
-- Literals
-- ---------------------------------------------------------------------------

-- | A set's attributes by their names, in the order the set holds them,
-- which decides what is refused first.
namedEntries :: (MonadEval m) => AttrSet -> m [(Text, AttrEntry)]
namedEntries = fmap (map (first symbolText)) . attrSetEntries

-- | What a function makes of an attribute's value, when the value is
-- written out and is of a type the function takes, which is named first.
literal :: (MonadEval m) => FlakeSource -> Text -> (NixValue -> Maybe a) -> AttrEntry -> m a
literal source wanted taken (AttrEntry pos thunk) =
  forceLiteral thunk >>= \value -> case either (const Nothing) taken value of
    Just found -> pure found
    Nothing -> do
      at <- shownPosition source pos
      throwEvalError ("expected " <> wanted <> " but got " <> either id kindName value <> " at " <> at)

-- | The attributes of a set that is written out.
literalMembers :: (MonadEval m) => FlakeSource -> AttrEntry -> m [(Text, AttrEntry)]
literalMembers source = literal source "a set" members >=> namedEntries
  where
    members = \case
      VAttrs set -> Just set
      _ -> Nothing

-- | The kind of a value, which says less than its type does: a builtin is
-- a function, and a string is one whatever its context.
kindName :: NixValue -> Text
kindName = \case
  VBuiltin _ _ -> "a function"
  VStr _ _ -> "a string"
  other -> typeName other

-- | A string's bytes.
stringBytes :: NixValue -> Maybe ByteString
stringBytes = \case
  VStr text _ -> Just text
  _ -> Nothing
