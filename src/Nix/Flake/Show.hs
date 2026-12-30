{-# LANGUAGE LambdaCase #-}

-- | What @flake show@ shows of a flake's outputs, given as a value: a tree
-- of lines, or JSON.
--
-- Either is read off one tree, whose sets are opened as the reader reaches
-- them ('Below'), so the lines before a failure have been given out.  A set
-- that is left out when it is empty is evaluated before the first line below
-- the set it is in, each system's in @legacyPackages@ among them, whether its
-- packages are shown or not.  Anything else is evaluated only as it is
-- reached.  What the reader wants of a derivation is its own to say, since
-- the JSON tells its description, which the lines do not evaluate.
module Nix.Flake.Show
  ( -- * Showing
    ShowOptions (..),
    LegacyPackages (..),
    showOutputs,
    outputsJson,

    -- * Lines
    ShownLine (..),
    Rail (..),
    renderLine,
    renderHeading,

    -- * What a line shows
    Leaf (..),
    NamedThing (..),
    Omission (..),
  )
where

import Control.Monad (filterM, join, unless, (>=>))
import Data.Bool (bool)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.ErrorText (escapedControls)
import Nix.Eval (MonadEval (..), NixValue (..), Thunk, attrSetLookup, attrSetToAscList, decodedText, evaluated, force, typeName)
import Nix.Eval.Types (FailureOrigin (..), bytesToTextLossy, throwOutside, warnMessage)
import Nix.Expr.Print (printSymbol)
import Nix.Flake.Output (Content (..), DerivationUse (..), OutputKind (..), Shape (..), Systems, covers, outputKind)
import Nix.Json (Json (..))
import Nix.Logger (ansiBold, ansiGreen, ansiMagenta, ansiNormal)

-- ---------------------------------------------------------------------------
-- What is shown
-- ---------------------------------------------------------------------------

-- | What a command shows of the outputs.
data ShowOptions = ShowOptions
  { -- | The systems whose derivations are shown.
    showSystems :: !Systems,
    showLegacyPackages :: !LegacyPackages
  }
  deriving (Eq, Show)

-- | Whether the packages in @legacyPackages@ are shown, which are often
-- all of Nixpkgs.
data LegacyPackages
  = OmitLegacyPackages
  | -- | Under @--legacy@.
    ShowLegacyPackages
  deriving (Eq, Show)

-- | What is shown at a place, a derivation as what was read of it.
data Shown m drv
  = -- | A set, by its name and what is below it.
    Branch !(Below m drv)
  | Leaf !(Leaf drv)
  | -- | Nothing, not even its name.
    Hidden

-- | What is below a set, by name and in the order of the names: opening the
-- set gives the names, and each gives what is shown there.
type Below m drv = m [(Text, m (Shown m drv))]

-- | What is shown of a value that is not opened further.
data Leaf drv
  = DerivationLeaf !DerivationUse !drv
  | -- | An app, with its description if it has one.
    AppLeaf !(Maybe ByteString)
  | -- | A template, with its description.
    TemplateLeaf !ByteString
  | -- | A thing shown as what its output's name says it is, without
    -- evaluating it.
    NamedLeaf !NamedThing
  | OmittedLeaf !Omission
  deriving (Eq, Show)

-- | What a thing is that is shown without evaluating it.
data NamedThing
  = NixpkgsOverlay
  | NixosConfiguration
  | NixosModule
  | -- | What upstream shows no more of, though it may check it.
    UnknownThing
  deriving (Eq, Show)

-- | Why something is named and not shown.
data Omission
  = -- | It is another system's.
    OtherSystem
  | -- | It is in @legacyPackages@.
    LegacyPackage
  | -- | Evaluating it takes a build, which the session refuses.
    ImportFromDerivation
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Places
-- ---------------------------------------------------------------------------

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

-- | The description in a value's @meta@.
descriptionAt :: (MonadEval m) => Place -> m (Maybe ByteString)
descriptionAt = attributeAt "meta" >=> traverse (attributeAt "description") >=> traverse stringAt . join

-- | Whether something is shown at a place.  A set of an output's that is
-- empty is not, nor is one that holds only such sets.  One that fails to
-- evaluate is, to fail where it is opened.
isShown :: (MonadEval m) => Place -> m Bool
isShown place@(Place names _)
  | hidesEmpty names = (attributesAt place >>= foldr (\(_, inner) others -> isShown inner >>= bool others (pure True)) (pure False)) `orWhenItFails` True
  | otherwise = pure True

-- | Whether an empty set at a place is not shown.
hidesEmpty :: [Text] -> Bool
hidesEmpty = \case
  [output] -> hiddenLevels (outputKind output) >= 1
  [_, output] -> hiddenLevels (outputKind output) >= 2
  _ -> False

-- | How many levels of sets an output has whose empty ones are not shown.
-- An output written for every system often has nothing for some.
-- Templates, and the outputs with old names, are shown as they are.
hiddenLevels :: OutputKind -> Int
hiddenLevels = \case
  OutputKind _ _ (Just _) -> 0
  OutputKind _ Template _ -> 0
  OutputKind _ Bundler _ -> 0
  OutputKind _ PackageTree _ -> 2
  OutputKind shape _ _ -> case shape of
    Itself -> 0
    ByName -> 1
    BySystem -> 1
    BySystemAndName -> 2
    AnyDepth -> 0

-- ---------------------------------------------------------------------------
-- Failures
-- ---------------------------------------------------------------------------

-- | Another answer where the expression fails.  Any other failure, such as
-- of a file it reads, a build or the refusal of one, is raised on.
orWhenItFails :: (MonadEval m) => m a -> a -> m a
orWhenItFails action other =
  handleEvalFailure
    ( \failure ->
        failureOrigin failure >>= \case
          FromExpression -> pure other
          FromOutside -> failure
          FromImportRefusal -> failure
    )
    action

-- | What is shown at a place, or that it takes a build the session refuses.
omittingImports :: (MonadEval m) => m (Shown m drv) -> m (Shown m drv)
omittingImports = handleEvalFailure $ \failure ->
  failureOrigin failure >>= \case
    FromImportRefusal -> omitted ImportFromDerivation
    FromExpression -> failure
    FromOutside -> failure

-- | What is shown at a place, with nothing in the place of an expression
-- that fails there or as its set is opened.
hidingFailures :: (MonadEval m) => m (Shown m drv) -> m (Shown m drv)
hidingFailures shown =
  (shown `orWhenItFails` Hidden) >>= \case
    Branch open -> pure (Branch (open `orWhenItFails` []))
    leaf -> pure leaf

-- ---------------------------------------------------------------------------
-- The tree
-- ---------------------------------------------------------------------------

-- | How a reader looks at a tree: what is shown, and what it reads of a
-- derivation.
data View m drv = View !ShowOptions !(Place -> m drv)

-- | What is shown at a place.
type Visit m drv = Place -> m (Shown m drv)

-- | A flake's outputs.
shownOutputs :: (MonadEval m) => View m drv -> NixValue -> m (Below m drv)
shownOutputs view outputs = below (shownOutput view) . Place [] <$> evaluated outputs

-- | What is below a set, given what is shown at an attribute of a name.
below :: (MonadEval m) => (Text -> Visit m drv) -> Place -> Below m drv
below visit place = do
  entries <- attributesAt place >>= filterM (isShown . snd)
  pure [(name, visit name inner) | (name, inner) <- entries]

-- | A set, given what is shown at an attribute of a name.
branch :: (MonadEval m) => (Text -> Visit m drv) -> Visit m drv
branch visit = pure . Branch . below visit

omitted :: (MonadEval m) => Omission -> m (Shown m drv)
omitted = pure . Leaf . OmittedLeaf

-- | An output, as its name says what is in it.
shownOutput :: (MonadEval m) => View m drv -> Text -> Visit m drv
shownOutput view name = case kindContent kind of
  PackageTree -> hidingFailures . branch (legacyPackages view)
  Bundler -> content
  _ -> case kindShape kind of
    Itself -> content
    ByName -> branch (const content)
    BySystem -> branch ofSystem
    BySystemAndName -> branch (branch . const . ofSystem)
    AnyDepth -> jobs view
  where
    kind = outputKind name
    content = shownContent view (kindContent kind)
    ofSystem = shownFor view (kindContent kind)

-- | A thing of a system, whose derivations alone are left out where the
-- command does not look at the system.
shownFor :: (MonadEval m) => View m drv -> Content -> Text -> Visit m drv
shownFor view@(View options _) content system place = case content of
  Derivation _ | not (covers (showSystems options) system) -> omitted OtherSystem
  _ -> shownContent view content place

-- | A thing an output holds.
shownContent :: (MonadEval m) => View m drv -> Content -> Visit m drv
shownContent view content place@(Place names _) = case content of
  Derivation use -> omittingImports (derivationOr noDerivation view use place)
  App -> Leaf . AppLeaf <$> appAt place
  Template -> Leaf . TemplateLeaf <$> (requiredAt "description" place >>= stringAt)
  Overlay -> named NixpkgsOverlay
  Configuration -> named NixosConfiguration
  Module -> named NixosModule
  Bundler -> named UnknownThing
  PackageTree -> named UnknownThing
  Unchecked -> named UnknownThing
  Unknown -> named UnknownThing
  where
    named = pure . Leaf . NamedLeaf
    noDerivation _ = Hidden <$ warnMessage (pathText ("name" : names) <> " is not a derivation")

-- | An app's description, once it is known to be an app.
appAt :: (MonadEval m) => Place -> m (Maybe ByteString)
appAt place = do
  description <- descriptionAt place
  kind <- attributeAt "type" place >>= traverse stringAt
  unless (kind == Just "app") (throwEvalError "not an app definition")
  pure description

-- | Hydra's jobs, sets inside sets.
jobs :: (MonadEval m) => View m drv -> Visit m drv
jobs view = omittingImports . derivationOr (branch (const (jobs view))) view Job

-- | A system's packages in @legacyPackages@: those in its set itself, and
-- nothing of the sets inside it.
legacyPackages :: (MonadEval m) => View m drv -> Text -> Visit m drv
legacyPackages view@(View options _) system
  | showLegacyPackages options == OmitLegacyPackages = const (omitted LegacyPackage)
  | not (covers (showSystems options) system) = const (omitted OtherSystem)
  | otherwise = packageOr (branch (const (packageOr (const (pure Hidden)))))
  where
    packageOr other = hidingFailures . omittingImports . derivationOr other view Package

-- | A derivation as what the view reads of it, or what another value is
-- shown as.
derivationOr :: (MonadEval m) => Visit m drv -> View m drv -> DerivationUse -> Visit m drv
derivationOr other (View _ readDerivation) use place = do
  kind <- attributeAt "type" place >>= traverse stringAt
  if kind == Just "derivation"
    then Leaf . DerivationLeaf use <$> readDerivation place
    else other place

-- ---------------------------------------------------------------------------
-- Lines
-- ---------------------------------------------------------------------------

-- | A line of the tree: the rails that lead to a name, the innermost first,
-- the name, and what is shown of it when it is no set.
data ShownLine = ShownLine ![Rail] !Text !(Maybe (Leaf ByteString))
  deriving (Eq, Show)

-- | Whether more names follow a name in its set.
data Rail = Continues | Ends
  deriving (Eq, Show)

-- | Give out a line for each output and what is below it, a derivation's
-- holding its name.  Each is given out as it is reached, so those before a
-- failure have been.  The line of the flake itself ('renderHeading') is the
-- caller's to write before it evaluates the outputs, which may fail.
showOutputs :: (MonadEval m) => ShowOptions -> (ShownLine -> m ()) -> NixValue -> m ()
showOutputs options put = shownOutputs (View options nameAt) >=> linesBelow []
  where
    linesBelow rails open = open >>= traverse_ (uncurry (linesAt rails)) . withRails
    linesAt outer rail (name, visit) =
      visit >>= \case
        Branch open -> put (ShownLine rails name Nothing) *> withCallFrame (linesBelow rails open)
        Leaf leaf -> put (ShownLine rails name (Just leaf))
        Hidden -> pure ()
      where
        rails = rail : outer

nameAt :: (MonadEval m) => Place -> m ByteString
nameAt = requiredAt "name" >=> stringAt

-- | Each item with its rail: the last ends its set.
withRails :: [a] -> [(Rail, a)]
withRails items = zip (map (const Continues) (drop 1 items) <> [Ends]) items

-- | A flake's own line, by its reference, as 'renderLine' writes a line.
renderHeading :: Text -> ByteString
renderHeading = styled ansiBold . TE.encodeUtf8

-- | A line as upstream writes it, styled, without its line feed.  An
-- attribute's name is quoted where Nix would have to quote it.  The names
-- and descriptions are a flake's, so a control character in one is escaped
-- ('escapedControls'), which leaves the line's own styles the only escape
-- sequences in it.
renderLine :: ShownLine -> ByteString
renderLine (ShownLine rails name leaf) =
  styled ansiGreen (TE.encodeUtf8 (renderRails rails)) <> styled ansiBold (untrusted (TE.encodeUtf8 (printSymbol name))) <> foldMap renderLeaf leaf

renderRails :: [Rail] -> Text
renderRails = \case
  [] -> ""
  rail : outer -> foldMap passing (reverse outer) <> joining rail
  where
    passing Continues = "\x2502   "
    passing Ends = "    "
    joining Continues = "\x251C\x2500\x2500\x2500"
    joining Ends = "\x2514\x2500\x2500\x2500"

renderLeaf :: Leaf ByteString -> ByteString
renderLeaf = \case
  DerivationLeaf use name -> ": " <> useWords use <> " '" <> untrusted name <> "'"
  AppLeaf description -> ": app: " <> styled ansiBold (maybe "no description" untrusted description)
  TemplateLeaf description -> ": template: " <> styled ansiBold (untrusted description)
  NamedLeaf thing -> ": " <> styled ansiMagenta (thingWords thing)
  OmittedLeaf omission -> let (what, hint) = omissionWords omission in " " <> styled ansiMagenta (TE.encodeUtf8 what) <> TE.encodeUtf8 hint
  where
    useWords = \case
      Package -> "package"
      DevelopmentEnvironment -> "development environment"
      Check -> "derivation"
      Job -> "derivation"
    thingWords = \case
      NixpkgsOverlay -> "Nixpkgs overlay"
      NixosConfiguration -> "NixOS configuration"
      NixosModule -> "NixOS module"
      UnknownThing -> "unknown"

-- | What a flake wrote, as a line shows it.
untrusted :: ByteString -> ByteString
untrusted = TE.encodeUtf8 . escapedControls . bytesToTextLossy

styled :: Text -> ByteString -> ByteString
styled style text = TE.encodeUtf8 style <> text <> TE.encodeUtf8 ansiNormal

-- | That something is left out, and what shows it.
omissionWords :: Omission -> (Text, Text)
omissionWords = \case
  OtherSystem -> ("omitted", " (use '--all-systems' to show)")
  LegacyPackage -> ("omitted", " (use '--legacy' to show)")
  ImportFromDerivation -> ("omitted due to use of import from derivation", "")

-- ---------------------------------------------------------------------------
-- JSON
-- ---------------------------------------------------------------------------

-- | What the JSON tells of a derivation.
data Described = Described !ByteString !(Maybe ByteString)

-- | The outputs as JSON, an object for each name.  What is left out is an
-- empty one, and is warned of.
outputsJson :: (MonadEval m) => ShowOptions -> NixValue -> m Json
outputsJson options = shownOutputs (View options describedAt) >=> objectBelow []
  where
    describedAt place = Described <$> nameAt place <*> descriptionAt place
    objectBelow names open = JsonObject . Map.fromList <$> (open >>= traverse (memberAt names))
    memberAt names (name, visit) = (,) name <$> (visit >>= shownJson (name : names))
    shownJson names = \case
      Branch open -> withCallFrame (objectBelow names open)
      Leaf leaf -> leafJson names leaf
      Hidden -> object []

leafJson :: (MonadEval m) => [Text] -> Leaf Described -> m Json
leafJson names = \case
  DerivationLeaf _ (Described name description) -> object [("type", "derivation"), ("name", name), ("description", fromMaybe "" description)]
  AppLeaf description -> object (("type", "app") : foldMap (\text -> [("description", text)]) description)
  TemplateLeaf description -> object [("type", "template"), ("description", description)]
  NamedLeaf thing -> object [("type", thingType thing)]
  OmittedLeaf omission -> let (what, hint) = omissionWords omission in warnMessage (pathText names <> " " <> what <> hint) *> object []
  where
    thingType = \case
      NixpkgsOverlay -> "nixpkgs-overlay"
      NixosConfiguration -> "nixos-configuration"
      NixosModule -> "nixos-module"
      UnknownThing -> "unknown"

-- | An object of strings.
object :: (MonadEval m) => [(Text, ByteString)] -> m Json
object members = JsonObject . Map.fromList <$> traverse (traverse (fmap JsonString . decodedText "flake show")) members
