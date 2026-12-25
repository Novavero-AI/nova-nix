{-# LANGUAGE TupleSections #-}

-- | Which files a bundle holds, and where.
--
-- A bundle is the files of one package's output, each where the output has
-- it, and the DLLs that they ask for by a path in the store.  Such a path is
-- put back to the DLL's bare name, and Windows looks for a bare name in the
-- folder of the program that runs, whichever DLL asks for it.  So a DLL goes
-- beside each program that needs it, directly or through another DLL.  A
-- program can load a DLL so that Windows looks in that DLL's folder instead,
-- so what a plugin needs goes beside the plugin too, but for a DLL that is in
-- memory by then: Windows takes that one for its name, wherever it is.
module Nix.Bundle.Plan
  ( -- * Files
    StoreFile (..),
    storeFilePath,
    inStore,
    Facts (..),
    Role (..),
    factsOf,
    needsOf,
    bundledBytes,
    pathsAskedFor,

    -- * Planning
    Place,
    Clash (..),
    planBundle,
  )
where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import Data.Char (toUpper)
import Data.Foldable (foldlM)
import Data.List (stripPrefix)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Bundle.Image (ImageKind (..), imageFirstUseImports, imageImports, imageKind, imageStartImports, readImage, revert)
import Nix.Hash (sha256Hex)
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Store.Path (StoreDir (..), StorePath, parseStorePathBaseName, storePathToFilePath)
import System.FilePath ((</>))
import System.FilePath.Windows (isPathSeparator)

-- ---------------------------------------------------------------------------
-- Files
-- ---------------------------------------------------------------------------

-- | The names that lead from a folder to a file below it.
type Place = NonEmpty FilePath

-- | A file of a package.
data StoreFile = StoreFile
  { filePackage :: !StorePath,
    -- | Where the package has it.
    filePlace :: !Place
  }
  deriving (Eq, Ord, Show)

-- | The path of a file in a store.
storeFilePath :: StoreDir -> StoreFile -> FilePath
storeFilePath storeDir (StoreFile package place) = foldl' (</>) (storePathToFilePath storeDir package) place

-- | The file that an image asks for, where it asks by a path in the store
-- rather than by a name.  The store's folder is found in any case of its
-- letters, with either separator, and after the prefix that says to take a path
-- as it is.  The package's name is not, so one whose hash is in capitals is
-- none, and neither is a path that leaves its package again.
inStore :: StoreDir -> ByteString -> Maybe StoreFile
inStore storeDir name = do
  path <- either (const Nothing) Just (TE.decodeUtf8' name)
  below <- stripPrefix (parts (T.pack (unStoreDir storeDir))) (parts (fromMaybe path (T.stripPrefix "\\\\?\\" path)))
  (package, place) <- case map anyCaseText below of
    [] -> Nothing
    package : place -> (package,) <$> nonEmpty (map T.unpack place)
  guard (not (any leaves place))
  (`StoreFile` place) <$> parseStorePathBaseName package
  where
    parts = map AnyCase . filter (`notElem` ["", "."]) . T.split isPathSeparator
    leaves part = part == ".." || ':' `elem` part

-- | What a plan depends on of a file.
data Facts = Facts
  { -- | The digest of what the bundle would hold of the file: its bytes with
    -- the names of its DLLs put back.
    factsDigest :: !Text,
    factsRole :: !Role
  }
  deriving (Eq, Show)

-- | What a file is to Windows.
data Role
  = -- | No image.
    Plain
  | -- | An image, and the files it asks for by a path in the store: those
    -- that load with it, and those that load when it first uses them.
    Runs !ImageKind ![StoreFile] ![StoreFile]
  deriving (Eq, Show)

-- | The facts of a file with these bytes.  A refusal says why the file cannot
-- be in a bundle and leaves its name to the caller.
factsOf :: StoreDir -> ByteString -> Either Text Facts
factsOf storeDir bytes = do
  image <- readImage bytes
  bundled <- bundledBytes storeDir bytes
  pure (Facts (sha256Hex bundled) (maybe Plain role image))
  where
    role image = Runs (imageKind image) (filesIn (imageStartImports image)) (filesIn (imageFirstUseImports image))
    filesIn = mapMaybe (inStore storeDir)

-- | What a bundle holds of a file with these bytes: an image names each DLL
-- that it asked for by a path in the store as the linker did.
bundledBytes :: StoreDir -> ByteString -> Either Text ByteString
bundledBytes storeDir = revert (isJust . inStore storeDir)

-- | The paths that a file asks for DLLs by, rather than by their names.  In a
-- file of a bundle they are those that 'inStore' does not find in the store.
pathsAskedFor :: ByteString -> Either Text [ByteString]
pathsAskedFor = fmap (maybe [] (filter (BC.any isPathSeparator) . imageImports)) . readImage

-- | The files that a file asks for by a path in the store.
needsOf :: Facts -> [StoreFile]
needsOf facts = case factsRole facts of
  Plain -> []
  Runs _ atStart atFirstUse -> atStart <> atFirstUse

-- | The 'needsOf' a file that load with it.
startNeedsOf :: Facts -> [StoreFile]
startNeedsOf facts = case factsRole facts of
  Plain -> []
  Runs _ atStart _ -> atStart

-- ---------------------------------------------------------------------------
-- Planning
-- ---------------------------------------------------------------------------

-- | Two different files that a bundle would need at one place.
data Clash = Clash !Place !StoreFile !StoreFile
  deriving (Eq, Show)

-- | Where each file of a bundle comes from, given the facts of every file it
-- can hold and the files that go where their package has them.  The answer
-- does not depend on the order in which an image names its DLLs.
--
-- A DLL of the output that no program asks for by a path is one that a
-- program loads by itself, such as a plugin, and which program that is cannot
-- be read from the files, nor whether Windows then looks in the program's
-- folder or in the DLL's.  What such a DLL needs goes beside every program,
-- and beside the DLL unless every program loads it at its start.
planBundle :: Map StoreFile Facts -> Set StoreFile -> Either Clash [(Place, StoreFile)]
planBundle facts kept = Map.elems <$> foldlM settle Map.empty (inTheirPlaces <> besidePlugins <> besidePrograms)
  where
    inTheirPlaces = [(filePlace file, file) | file <- Set.toList kept]
    besidePlugins =
      [ (filePlace plugin `beside` file, file)
      | (plugin, needs) <- plugins,
        file <- Set.toList (reachable needsOf facts needs),
        nameOf file `Set.notMember` inMemory
      ]
    besidePrograms =
      [ (filePlace program `beside` file, file)
      | (program, needs) <- programs,
        file <- Set.toList (reachable needsOf facts (needs <> concatMap snd plugins))
      ]
    programs = images Program
    plugins = [(file, needs) | (file, needs) <- images Library, file `Set.notMember` loadedByPath]
    loadedByPath = reachable needsOf facts (concatMap snd programs)
    images kind = [(file, needsOf known) | file <- Set.toList kept, Just known <- [Map.lookup file facts], Runs found _ _ <- [factsRole known], found == kind]
    -- The names that every program has loaded once it has started.  A plugin
    -- that needs another file of such a name is a clash beside the program,
    -- so the name says which file it is.
    inMemory = case [Set.map nameOf (reachable startNeedsOf facts [program]) | (program, _) <- programs] of
      [] -> Set.empty
      names : others -> foldl' Set.intersection names others
    nameOf = map toUpper . NE.last . filePlace
    settle placed (place, file) = case Map.lookup found placed of
      Nothing -> Right (Map.insert found (place, file) placed)
      Just (_, other)
        | other `sameAs` file -> Right placed
        | otherwise -> Left (Clash place other file)
      where
        -- Windows finds a name in any case of its letters.
        found = NE.map (map toUpper) place
    sameAs one other = one == other || fromMaybe False ((==) <$> digestOf one <*> digestOf other)
    digestOf file = factsDigest <$> Map.lookup file facts

-- | The place of a file in the folder that this place is in.
beside :: Place -> StoreFile -> Place
beside place file = NE.prependList (NE.init place) (NE.last (filePlace file) :| [])

-- | These files and every file they need, directly or through another, where
-- the first argument says which of its needs count for a file.
reachable :: (Facts -> [StoreFile]) -> Map StoreFile Facts -> [StoreFile] -> Set StoreFile
reachable needs facts = go Set.empty
  where
    go !reached [] = reached
    go reached (file : rest)
      | file `Set.member` reached = go reached rest
      | otherwise = go (Set.insert file reached) (maybe [] needs (Map.lookup file facts) <> rest)
