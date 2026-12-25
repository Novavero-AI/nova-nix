-- | @nova-nix bundle@: make a folder from a built package that runs on a PC
-- without a store.
--
-- "Nix.Bundle.Image" reads what each program and DLL asks for, and
-- "Nix.Bundle.Plan" says where each file goes.  This module reads the files
-- that they ask about and writes the folder.
module Nix.Bundle
  ( bundleOutput,
    defaultFolder,
    freeFolder,
  )
where

import Control.Exception (bracketOnError)
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Foldable (toList, traverse_)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Bundle.Plan (Clash (..), Facts, Place, StoreFile (..), bundledBytes, factsOf, inStore, needsOf, pathsAskedFor, planBundle, storeFilePath)
import Nix.Eval.RealiseContext (referenceClosure)
import Nix.Logger (Logger)
import Nix.Store.Ops (StoreQueries (..))
import Nix.Store.Path (StoreDir, StorePath, hashPartsIn, spHash, storePathToFilePath)
import Nix.Store.Tree (removeTemporary)
import qualified System.Directory as Dir
import System.FilePath (dropTrailingPathSeparator, joinPath, takeDirectory, (</>))

-- | The folder a bundle is written to where none is given.  The recipes of
-- @nova-nix init@ leave it out of a project's source, so that a bundle in the
-- project's folder does not make the next build another one.
defaultFolder :: FilePath
defaultFolder = "result-bundle"

-- | Refuse a folder that is there already, since a bundle is written whole
-- and never over other files, and an empty name, which no folder has.
freeFolder :: FilePath -> IO (Either Text ())
freeFolder "" = pure (Left "the name of the folder for the bundle is empty")
freeFolder folder = do
  taken <- Dir.doesPathExist folder
  pure (when taken (Left (T.pack folder <> " is there already, and a bundle goes into a new folder")))

-- | Write a bundle of a package's output, which the store holds, to a new
-- folder.  The answer is a line for each path outside the store that a file
-- asks for a DLL by and for each store path of the output's closure that a file
-- still holds, or why there is no bundle, and then there is no folder either.
bundleOutput :: Logger -> StoreDir -> StoreQueries IO -> StorePath -> FilePath -> IO (Either Text [Text])
bundleOutput logger storeDir queries output folder = runExceptT $ do
  let root = storePathToFilePath storeDir output
  isFolder <- lift (Dir.doesDirectoryExist root)
  unless isFolder (throwError (T.pack root <> " is a file, and a bundle is made from a folder"))
  closure <- ExceptT (referenceClosure (sqReferences queries) [output])
  own <- filter ((/= supportFolder) . NE.head . filePlace) <$> filesBelow storeDir output []
  ownAndNeeded <- readFacts storeDir Map.empty own
  copied <- lift (packagesCopiedFrom (root </> supportFolder </> "runtime-dlls"))
  licenses <- concat <$> traverse (licenseFilesOf storeDir) (toList (Set.delete output (copied <> Set.map filePackage (Map.keysSet ownAndNeeded))))
  facts <- readFacts storeDir ownAndNeeded licenses
  plan <- liftEither (first (clashText storeDir) (planBundle facts (Set.fromList (own <> licenses))))
  lift (writeBundle logger storeDir closure (dropTrailingPathSeparator folder) plan)
  where
    -- What a package says to the builds that use it.
    supportFolder = "nix-support"
    -- nova-pkgs copies a DLL that a program loads by its name into the output,
    -- and records there, a line each, the path that it copied.
    packagesCopiedFrom record = do
      recorded <- Dir.doesFileExist record
      if recorded then Set.fromList . map filePackage . mapMaybe (inStore storeDir) . BC.lines <$> BS.readFile record else pure Set.empty

-- | Every file of a package below a folder of it, with links followed, since
-- what a link leads to is not on the other PC.
filesBelow :: StoreDir -> StorePath -> [FilePath] -> ExceptT Text IO [StoreFile]
filesBelow storeDir package start = walk Set.empty (joinPath (storePathToFilePath storeDir package : start)) (reverse start)
  where
    -- The names that lead to a folder are held from its own back to the
    -- package's.
    walk :: Set FilePath -> FilePath -> [FilePath] -> ExceptT Text IO [StoreFile]
    walk above path names = do
      itself <- lift (Dir.canonicalizePath path)
      when (itself `Set.member` above) (throwError (T.pack path <> " is a link to a folder that it is in, so it has no end"))
      entries <- lift (Dir.listDirectory path)
      concat <$> traverse (entry (Set.insert itself above) path names) (sort entries)
    entry :: Set FilePath -> FilePath -> [FilePath] -> FilePath -> ExceptT Text IO [StoreFile]
    entry above folder names name = do
      let path = folder </> name
      isFolder <- lift (Dir.doesDirectoryExist path)
      if isFolder
        then walk above path (name : names)
        else do
          isFile <- lift (Dir.doesFileExist path)
          unless isFile (throwError (T.pack path <> " leads to no file"))
          pure [StoreFile package (NE.reverse (name :| names))]

-- | The license files of a package.
licenseFilesOf :: StoreDir -> StorePath -> ExceptT Text IO [StoreFile]
licenseFilesOf storeDir package = do
  there <- lift (Dir.doesDirectoryExist (joinPath (storePathToFilePath storeDir package : licenseFolder)))
  if there then filesBelow storeDir package licenseFolder else pure []
  where
    licenseFolder = ["share", "licenses"]

-- | What is known of files, with these files added and every file that they
-- need, directly or through another.
readFacts :: StoreDir -> Map StoreFile Facts -> [StoreFile] -> ExceptT Text IO (Map StoreFile Facts)
readFacts storeDir = go
  where
    go :: Map StoreFile Facts -> [StoreFile] -> ExceptT Text IO (Map StoreFile Facts)
    go known [] = pure known
    go known (file : rest)
      | file `Map.member` known = go known rest
      | otherwise = do
          bytes <- lift (BS.readFile (pathOf file))
          facts <- liftEither (first ((T.pack (pathOf file) <> " ") <>) (factsOf storeDir bytes))
          traverse_ (present file) (needsOf facts)
          go (Map.insert file facts known) (needsOf facts <> rest)
    present :: StoreFile -> StoreFile -> ExceptT Text IO ()
    present file needed = do
      there <- lift (Dir.doesFileExist (pathOf needed))
      unless there (throwError (T.pack (pathOf file) <> " needs " <> T.pack (pathOf needed) <> ", which is not there"))
    pathOf = storeFilePath storeDir

clashText :: StoreDir -> Clash -> Text
clashText storeDir (Clash place one other) =
  "the bundle would need two different files as " <> T.pack (joinPath (toList place)) <> ": " <> shown one <> " and " <> shown other
  where
    shown = T.pack . storeFilePath storeDir

-- | Write the files of a plan to a new folder, which goes again if one cannot
-- be written.  The answer is 'notesOf' what was written.
writeBundle :: Logger -> StoreDir -> Set StorePath -> FilePath -> [(Place, StoreFile)] -> IO [Text]
writeBundle logger storeDir closure folder plan = do
  Dir.createDirectoryIfMissing True (takeDirectory folder)
  bracketOnError (Dir.createDirectory folder) (const (removeTemporary logger folder)) (const (notesOf storeDir <$> traverse write plan))
  where
    write (place, file) = do
      let path = joinPath (folder : toList place)
      bytes <- BS.readFile (storeFilePath storeDir file)
      -- The plan was made of these bytes, so a refusal here is of a store that
      -- changed since.
      (bundled, asked) <- either (ioError . userError . ((storeFilePath storeDir file <> " ") <>) . T.unpack) pure $ do
        reverted <- bundledBytes storeDir bytes
        (,) reverted <$> pathsAskedFor reverted
      Dir.createDirectoryIfMissing True (takeDirectory path)
      BS.writeFile path bundled
      -- UTF-16 text without its NULs is ASCII text, and a hash part that is
      -- ASCII already has no NUL to lose.
      let !held = hashPartsIn hashParts (BS.filter (/= 0) bundled)
      pure (Written (T.pack path) asked held)
    hashParts :: Map ByteString StorePath
    hashParts = Map.fromList [(TE.encodeUtf8 (spHash storePath), storePath) | storePath <- Set.toList closure]

-- | A file of a bundle: its path, the paths that it asks for DLLs by, and the
-- store paths that it holds.
data Written = Written !Text ![ByteString] !(Set StorePath)

-- | What may keep a bundle from running on another PC: a line for each path
-- that a file asks for a DLL by, and one for each store path that files hold,
-- which names the first of them.
notesOf :: StoreDir -> [Written] -> [Text]
notesOf storeDir written =
  [path <> " asks for a DLL by the path " <> TE.decodeUtf8Lenient name <> ", which may not be there on another PC" | Written path asked _ <- written, name <- asked]
    <> [holding files <> " the store path " <> T.pack (storePathToFilePath storeDir storePath) <> "; if a program reads it, the program may not run on another PC" | (storePath, files) <- Map.toAscList holders]
  where
    holders = Map.fromListWith (<>) [(storePath, path :| []) | Written path _ held <- reverse written, storePath <- Set.toList held]
    holding (path :| others) = case length others of
      0 -> path <> " holds"
      1 -> path <> " and 1 other file hold"
      count -> path <> " and " <> T.pack (show count) <> " other files hold"
