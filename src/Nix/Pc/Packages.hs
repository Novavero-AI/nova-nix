-- | The packages whose programs a PC is to have: had from the store, looked
-- at, and kept from collection.
--
-- The @PATH@ names the folder of each package's programs in the store, so a
-- program runs from where the files it comes with are.  One folder of links
-- to the programs of them all would take the right to make links, which
-- Windows gives an ordinary user in Developer Mode alone.  For the same
-- reason a package is kept by a file and not by a link
-- ('Nix.Store.GC.makeFileRoot').
module Nix.Pc.Packages
  ( -- * The store that packages come from
    Supply (..),
    storeSupply,

    -- * Packages beside one another
    checkTogether,
    packageNames,
  )
where

import Control.Exception (displayException)
import Control.Monad (foldM_, unless)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, withExceptT)
import Data.Bifunctor (first)
import Data.Foldable (traverse_)
import Data.List (partition, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Pc.Plan (Package (..), programsName)
import Nix.Store.Ops (BuildStop, StoreOps (..), StoreQueries (..), stopReported)
import Nix.Store.Path (StoreDir, StorePath (spName), storePathBasename, storePathToFilePath)
import System.Directory (doesDirectoryExist, listDirectory, removeFile)
import System.FilePath (dropExtension, takeExtension, (</>))
import System.IO.Error (tryIOError)

-- ---------------------------------------------------------------------------
-- The store that packages come from
-- ---------------------------------------------------------------------------

-- | What a command asks of the store that packages come from.
data Supply m = Supply
  { -- | The directory of the store.
    supplyStoreDir :: !StoreDir,
    -- | Those of the packages that the store has, and those that it lacks.
    supplyHas :: !([Package] -> m ([Package], [Package])),
    -- | Have all of the packages in the store, fetched or built, or say why
    -- one cannot be had.
    supplyObtain :: !([Package] -> m (Either Text ())),
    -- | The names of the programs of a package in the store.
    supplyPrograms :: !(Package -> m (Either Text [Text])),
    -- | Keep these store paths from collection by files in a folder, and no
    -- others by that folder.
    supplyKeep :: !(FilePath -> [StorePath] -> m (Either Text ()))
  }

-- | The packages of a store, given its directory, what answers for it and
-- what works on it.
storeSupply :: StoreDir -> StoreQueries IO -> StoreOps IO -> Supply IO
storeSupply storeDir queries ops =
  Supply
    { supplyStoreDir = storeDir,
      supplyHas = hadAndLacked queries,
      supplyObtain = obtain queries ops,
      supplyPrograms = programsOf storeDir,
      supplyKeep = keepOnly ops
    }

hadAndLacked :: StoreQueries IO -> [Package] -> IO ([Package], [Package])
hadAndLacked queries packages = do
  valid <- sqValidPaths queries (Set.fromList (map packagePath packages))
  pure (partition ((`Set.member` valid) . packagePath) packages)

-- | A package that the store lacks is built where the store has its
-- derivation, which a build also looks for in the caches.  For any other the
-- store is asked for the path, which also keeps one it has until the session
-- with the store ends.
obtain :: StoreQueries IO -> StoreOps IO -> [Package] -> IO (Either Text ())
obtain queries ops packages = do
  (had, lacked) <- hadAndLacked queries packages
  derivations <- sqValidPaths queries (Set.fromList (map packageDerivation lacked))
  let (built, fetched) = partition ((`Set.member` derivations) . packageDerivation) lacked
      outputs = Map.fromListWith Set.union [(packageDerivation package, Set.singleton (packageOutput package)) | package <- built]
  runExceptT $ do
    unless (Map.null outputs) (withExceptT reason (ExceptT (soBuild ops (Map.toAscList outputs))))
    traverse_ (withExceptT reason . ensured) had
    traverse_ (\package -> withExceptT ((<> underived package) . reason) (ensured package)) fetched
  where
    ensured :: Package -> ExceptT BuildStop IO ()
    ensured = ExceptT . soEnsurePath ops . packagePath
    reason = TE.decodeUtf8Lenient . fst . stopReported
    underived package = "\nthe store no longer has the derivation that builds " <> packageNames [package] <> "; nova-nix pc switch with the file as it was then brings both back"

programsOf :: StoreDir -> Package -> IO (Either Text [Text])
programsOf storeDir package = first unread <$> tryIOError (sort . filter isProgram . map T.pack <$> entriesOf folder)
  where
    folder = storePathToFilePath storeDir (packagePath package) </> T.unpack programsName
    unread failure = "the programs of " <> packageNames [package] <> " cannot be listed: " <> T.pack (displayException failure)

keepOnly :: StoreOps IO -> FilePath -> [StorePath] -> IO (Either Text ())
keepOnly ops folder paths = runExceptT $ do
  traverse_ (ExceptT . soAddFileRoot ops folder) paths
  ExceptT (first (T.pack . displayException) <$> tryIOError (entriesOf folder >>= traverse_ (removeFile . (folder </>)) . filter (`Set.notMember` kept)))
  where
    kept = Set.fromList (map (T.unpack . storePathBasename) paths)

-- | The names in a folder, or none where there is no folder.
entriesOf :: FilePath -> IO [FilePath]
entriesOf folder = do
  there <- doesDirectoryExist folder
  if there then listDirectory folder else pure []

-- ---------------------------------------------------------------------------
-- Packages beside one another
-- ---------------------------------------------------------------------------

-- | Refuse packages, all of them in the store, where one has no program or two
-- have the same one.
checkTogether :: (Monad m) => Supply m -> [Package] -> m (Either Text ())
checkTogether supply packages = runExceptT $ do
  programs <- traverse (ExceptT . supplyPrograms supply) packages
  liftEither (standTogether (zip packages programs))

-- | Refuse a package without a program, and a second one with a program that
-- another has: the @PATH@ would find one of the two, and which one would
-- depend on the order they came in.  Each package is given with the names of
-- its programs.
standTogether :: [(Package, [Text])] -> Either Text ()
standTogether = foldM_ beside Map.empty
  where
    beside :: Map AnyCase Package -> (Package, [Text]) -> Either Text (Map AnyCase Package)
    beside taken (package, programs)
      | null programs = Left (packageNames [package] <> " has no program in its folder " <> programsName <> "; leave it out of packages, or name the output of it that has one")
      | (program, other) : _ <- [(program, other) | program <- programs, Just other <- [Map.lookup (commandOf program) taken]] =
          Left (packageNames [other] <> " and " <> packageNames [package] <> " both have the program " <> program <> ", and only one of them would be found; leave one out")
      | otherwise = Right (taken <> Map.fromList [(commandOf program, package) | program <- programs])

-- | Whether Windows finds a file by its name without the extension, as one of
-- the kinds that every Windows runs by itself.
isProgram :: Text -> Bool
isProgram name = AnyCase (T.pack (takeExtension (T.unpack name))) `elem` map AnyCase [".exe", ".com", ".bat", ".cmd"]

-- | What a program is started by.
commandOf :: Text -> AnyCase
commandOf = AnyCase . T.pack . dropExtension . T.unpack

-- | Packages as a message names them.
packageNames :: [Package] -> Text
packageNames = T.intercalate ", " . map (spName . packagePath)
