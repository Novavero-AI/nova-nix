-- | What the build scripts of a Cargo project need.
--
-- A build script looks for a library as its author likes, so only running it
-- says what it needs.  A look is a build of the package set's that runs those of
-- the project which look for something, and answers what they do not find.  The
-- packages that have it are in the next look, since cargo runs a script only
-- after those that it depends on, until a look asks for no more.
module Nix.Init.Cargo.Look
  ( -- * Crates that look for something
    Crate (..),
    finders,
    linkers,
    featureLinkers,

    -- * What they need
    Inputs (..),
    noInputs,
    neededInputs,
    unasked,
  )
where

import Control.Monad.Except (ExceptT (..), liftEither, throwError)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Init.Library (Asked (..), LibraryNames, Provider (..), provider)
import Nix.Init.Look (Answer (..), lookExpression, readAnswer, unmet)
import Nix.Init.Recipe (Attribute (..), Looks (..), attribute, because, listAttribute, nixString)
import Nix.Json (Json (..))

-- ---------------------------------------------------------------------------
-- Crates that look for something
-- ---------------------------------------------------------------------------

-- | A crate, by its name and version.
data Crate = Crate
  { crateName :: !Text,
    crateVersion :: !Text
  }
  deriving (Eq, Ord, Show)

crateLabel :: Crate -> Text
crateLabel crate = crateName crate <> " " <> crateVersion crate

-- | The crates that a build script looks for a library or a program with.  A
-- project that builds none of them, and none of the 'linkers', gets no look.
finders :: Set Text
finders = Set.fromList ["bindgen", "cmake", "nasm-rs", "pkg-config", "prost-build", "system-deps", "vcpkg"]

-- | The crates whose scripts have the linker take a library by its name, or run a
-- program, and in some of their versions look for it with none of the 'finders'.
-- Nothing else in such a project tells of it, so they are named here, also where
-- the package set lacks it, which a look says before a recipe is written that
-- cannot build.
linkers :: Set Text
linkers = Set.fromList ["libmpv-sys", "libmpv2-sys", "pq-sys", "pyo3-ffi", "python3-sys", "sdl2-sys", "sdl3-sys"]

-- | The crates that do so only with one of their features, each with the name of
-- it.  Many projects have them without it, and get no look for them.
featureLinkers :: Map Text Text
featureLinkers = Map.fromList [("ash", "linked"), ("libffi-sys", "system")]

-- ---------------------------------------------------------------------------
-- What they need
-- ---------------------------------------------------------------------------

-- | The packages of the set that a recipe gives the build.
data Inputs = Inputs
  { -- | Those with programs that the build runs.
    inputTools :: !(Set Text),
    -- | Those with libraries that it links.
    inputLibraries :: !(Set Text)
  }
  deriving (Eq, Show)

-- | A build that is given no package.
noInputs :: Inputs
noInputs = Inputs Set.empty Set.empty

-- | A name that a crate looks for and the build does not have.
data Need = Need
  { needCrate :: !Crate,
    needKind :: !Asked,
    needName :: !Text
  }

-- | The version of the look's answer that 'readNeeds' reads.
lookVersion :: Text
lookVersion = "1"

-- | The inputs that these crates need, and what a person is to know of them, or
-- what the package set does not have.  The function gives the lines of the
-- project's derivation with some inputs, of which each look adds a package.
neededInputs :: (Monad m) => Looks m -> Text -> [Crate] -> (Inputs -> NonEmpty Text) -> ExceptT Text m (Inputs, [Text])
neededInputs looks project crates derivation = go asking
  where
    -- A look has pkg-config, which the scripts ask.
    asking = noInputs {inputTools = Set.singleton "pkg-config"}
    go given = do
      answer <- liftEither . readAnswer readNeeds =<< ExceptT (looksEvaluate looks (expression given))
      case answer of
        Refusal why -> pure (noInputs, unasked crates why)
        Answer names (needs, stopped)
          | next /= given -> go next
          | not (null missing) -> throwError (T.intercalate "\n" (unmet missing <> said))
          | otherwise -> pure (if given == asking then noInputs else given, said)
          where
            said = stops (T.lines (T.stripEnd stopped))
            next = foldl' (supplied names) given needs
            missing = [because (needName need) (crateLabel (needCrate need)) | need <- needs, Nothing <- [supplier names need]]
    expression given =
      lookExpression
        "cargo-look.nix"
        project
        [ attribute "version" lookVersion,
          Attribute [] Nothing "recipe" (derivation given),
          listAttribute "finders" (map nixString (Set.toList (Set.unions [finders, linkers, Map.keysSet featureLinkers])))
        ]
    -- cargo names the crate of a script that stops.  Where it names none, it
    -- failed itself, and that nothing is asked for then does not say that
    -- nothing is needed.
    stops stopped
      | null stopped = []
      | any isStop stopped = ["cargo stops when init looks at the project, and is likely to in a build of it:\n\n" <> lastWords stopped]
      | otherwise = unasked crates ("cargo stopped before it had run them all:\n\n" <> lastWords stopped)

-- | Whether this is the line in which cargo names a crate whose build script
-- stops.
isStop :: Text -> Bool
isStop = T.isPrefixOf "error: failed to run custom build command for "

-- | The end of what each script says, or cargo, below the first line of it.  A
-- script that runs a C compiler may say pages before that.
lastWords :: [Text] -> Text
lastWords said = T.intercalate "\n" $ case said of
  [] -> []
  title : rest
    | (own, others) <- break isStop rest ->
        title : drop (length own - mostLines) own <> [lastWords others | not (null others)]
  where
    mostLines = 20

-- | The note that these crates, if any, were not asked, and why.  A crate that
-- others look with, as tonic-prost-build, may have no script of its own.
unasked :: [Crate] -> Text -> [Text]
unasked crates why =
  [ "init has not asked the build scripts of these crates, or of what is built with them, what they need, so the recipe may lack a library or a program: "
      <> T.intercalate ", " (map crateLabel crates)
      <> "; "
      <> why
  | not (null crates)
  ]

-- | The names that the look says are needed, and what cargo says where it stops.
readNeeds :: Map Text Json -> Maybe ([Need], Text)
readNeeds fields = case (Map.lookup "asked" fields, Map.lookup "stopped" fields) of
  (Just (JsonString asked), Just (JsonString stopped)) -> (,) <$> traverse (need . T.split (== '\t')) (T.lines asked) <*> pure stopped
  _ -> Nothing
  where
    need parts = case parts of
      [name, version, "pkg-config", wanted] -> Just (Need (Crate name version) PkgConfigModule wanted)
      [name, version, "link", wanted] -> Just (Need (Crate name version) LinkedLibrary wanted)
      [name, version, "program", wanted] -> Just (Need (Crate name version) ProgramFile wanted)
      _ -> Nothing

supplier :: LibraryNames -> Need -> Maybe Provider
supplier names need = provider names (needKind need) [needName need]

-- | The inputs with the package that has what is needed.
supplied :: LibraryNames -> Inputs -> Need -> Inputs
supplied names inputs need = case supplier names need of
  Just (Package package)
    | needKind need == ProgramFile -> inputs {inputTools = Set.insert package (inputTools inputs)}
    | otherwise -> inputs {inputLibraries = Set.insert package (inputLibraries inputs)}
  _ -> inputs
