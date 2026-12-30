-- | What a command takes out of a flake it is given as
-- @REFERENCE#ATTRIBUTE^OUTPUTS@: the attributes the part after the @#@ may
-- mean, in the order they are looked for, and the outputs the part after
-- the @^@ selects.
module Nix.Flake.Attribute
  ( -- * Outputs
    splitOutputs,

    -- * Attributes
    Wanted (..),
    attributeCandidates,
    Lookup (..),
    findAttribute,
  )
where

import Control.Monad.Except (liftEither, runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import Data.Foldable (asum)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (for)
import Nix.Daemon.Protocol (OutputsSpec, parseOutputsSpec)
import Nix.Eval.AttrPath (parseAttrPath)
import Nix.Fetch.Url (bytesToTextLossy)
import Nix.Suggestion (alternatives, didYouMean)

-- ---------------------------------------------------------------------------
-- Outputs
-- ---------------------------------------------------------------------------

-- | A command's argument without the outputs it selects, and those outputs:
-- every one for @^*@, those named for @^out,dev@, and 'Nothing' for an
-- argument that leaves the choice to the derivation.  The last @^@ starts
-- them, so one before it belongs to the attribute.
splitOutputs :: ByteString -> Either Text (ByteString, Maybe OutputsSpec)
splitOutputs argument = case BC.unsnoc upToCaret of
  Nothing -> Right (argument, Nothing)
  Just (target, _) -> first (const refusal) ((,) target . Just <$> parseOutputsSpec outputs)
  where
    (upToCaret, outputs) = BC.breakEnd (== '^') argument
    refusal = "invalid extended outputs specifier '" <> bytesToTextLossy argument <> "'"

-- ---------------------------------------------------------------------------
-- Attributes
-- ---------------------------------------------------------------------------

-- | What a command wants of a flake, which decides where an attribute is
-- looked for.
data Wanted
  = -- | A package: what is built, evaluated, installed or shown.
    WantedPackage
  | -- | A development shell, or else the package whose build environment
    -- makes one: what @develop@ and @print-dev-env@ take.
    WantedShell
  | -- | A template, which is for every system: what a new flake is made from.
    WantedTemplate
  deriving (Eq, Show)

-- | The attribute paths a reference's fragment may mean on a system, as
-- they are spelled, in the order they are looked for.  With no fragment
-- they are the defaults.  A fragment is looked for below each set of what
-- is wanted and then as it is, and one that starts with a @.@ only as what
-- follows the @.@, where nothing is every output of the flake.
attributeCandidates :: Wanted -> Text -> Text -> NonEmpty Text
attributeCandidates wanted system fragment
  | T.null fragment = defaults
  | Just exact <- T.stripPrefix "." fragment = NE.singleton exact
  | otherwise = NE.appendList (fmap (<> "." <> fragment) sets) [fragment]
  where
    (defaults, sets) = case wanted of
      WantedPackage -> package
      WantedShell -> kept (onSystem "devShells") (onSystem "devShell") <> package
      WantedTemplate -> kept "templates" "defaultTemplate"
    package = (<> NE.singleton (onSystem "legacyPackages")) <$> kept (onSystem "packages") (onSystem "defaultPackage")
    -- The default of a set is an attribute of it, and was one beside it.
    kept set besideIt = (set <> ".default" :| [besideIt], NE.singleton set)
    onSystem name = name <> "." <> system

-- | What looking an attribute path up comes to.
data Lookup a
  = Provided !a
  | -- | The first name of the path that is not there, and the names that are
    -- in its place.  A value on the way that is no set holds none, so
    -- what is below it is missing like any other name.
    Missing !Text ![Text]
  deriving (Eq, Show)

-- | The first of the candidates a flake provides, as its names, with what is
-- there.  The flake is named by its reference, for the refusal when it
-- provides none of them, which asks whether a name like one was meant.
--
-- Every candidate is looked up, also after one that is there, as upstream
-- does.  One whose way leads through a value that is no set is not there, and
-- an evaluation that fails on the way to one fails the command, also where
-- another is there.  Upstream passes over such a failure where it is a type
-- error, which a lookup here does not tell from any other.
findAttribute :: (Monad m) => ([Text] -> m (Lookup a)) -> Text -> NonEmpty Text -> m (Either Text ([Text], a))
findAttribute look flake candidates = runExceptT $ do
  found <- for candidates $ \spelled -> do
    names <- liftEither (parseAttrPath spelled)
    (,) names <$> lift (look names)
  maybe (throwError (notProvided found)) pure (asum (provided <$> found))
  where
    provided (names, result) = case result of
      Provided value -> Just (names, value)
      Missing _ _ -> Nothing
    notProvided found =
      "flake '"
        <> flake
        <> "' does not provide attribute "
        <> alternatives (("'" <>) . (<> "'") <$> candidates)
        <> foldMap ("\n" <>) (didYouMean [(name, there) | (_, Missing name there) <- NE.toList found])
