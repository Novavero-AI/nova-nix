-- | The commands on flake registries: what each prints, and the change each
-- makes to a registry file.
--
-- Only a pin needs a store, for the flake it fetches: the registries are read
-- where they are, and the global one is downloaded where it is at a URL.
module Nix.Cli.Registry
  ( RegistryAccess (..),
    registryCommand,
  )
where

import Control.Monad (unless, (>=>))
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (for_, traverse_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Cli.Args (RegistryCommand (..))
import Nix.Environment (argumentBytes, readOnce)
import Nix.Fetch.Attrs (attrsToQuery)
import Nix.Fetch.Input (FetchedInput, Input, InputContext, TreeRequirement (RequireTree), foundInput, inputLocked, inputToUrlString)
import Nix.Fetch.Url (Checked, bytesToTextLossy, runChecked)
import Nix.Flake.Ref (FlakeRef (..), flakeRefToString, parseFlakeRef)
import Nix.Flake.Registry (Registries, RegistryEntry (..), RegistryKind (..), RegistrySource, RegistryUse (AllRegistries), lookupInRegistries, registryEntry)
import Nix.Flake.Registry.Edit (addEntry, removeEntry)
import Nix.Flake.Registry.File (editRegistryFile, readRegistrySource)
import Nix.Logger (Logger, logWarning)
import System.OsPath (OsPath)
import qualified System.OsPath as OP

-- | What the commands read and change, and what they say it through.
data RegistryAccess = RegistryAccess
  { -- | What a flake reference is read under.
    raContext :: !InputContext,
    -- | The user's registry file, which a command changes unless it is given
    -- another.
    raUserRegistry :: !OsPath,
    -- | Every registry a reference is looked up in.
    raSources :: !(Map RegistryKind RegistrySource),
    -- | A URL's download, or why it failed.
    raDownload :: !(Text -> IO (Either Text ByteString)),
    -- | Fetch an input into the store.  A fetch that fails is reported, and
    -- ends the program.
    raFetch :: !(Input -> IO FetchedInput),
    raLogger :: !Logger,
    -- | Print a line.
    raPrint :: !(Text -> IO ())
  }

-- | Run a command, or say why it stopped.  Each line is printed as it is
-- made, so those before a failure are.
registryCommand :: RegistryAccess -> RegistryCommand -> IO (Either Text ())
registryCommand access asked = runExceptT $ case asked of
  RegistryList -> do
    registries <- readRegistries access
    for_ (Map.toList registries) $ \(kind, entries) ->
      traverse_ (checked access . entryLine (raContext access) kind >=> liftIO . raPrint access) entries
  RegistryAdd named from to -> do
    entry <- registryEntry <$> reference access from <*> reference access to
    changing named (addEntry entry)
  RegistryRemove named from -> do
    input <- flakeInput <$> reference access from
    changing named (removeEntry input)
  RegistryPin named from to -> do
    source <- reference access from
    wanted <- maybe (pure source) (reference access) to
    registries <- readRegistries access
    resolved <- liftEither (lookupInRegistries (raContext access) AllRegistries registries wanted)
    pinned <- foundInput <$> liftIO (raFetch access (flakeInput resolved))
    locked <- checked access (inputLocked (raContext access) pinned)
    unless locked $ do
      shown <- checked access (inputToUrlString (raContext access) [] pinned)
      warning access ["flake '" <> bytesToTextLossy shown <> "' is not locked"]
    changing named (addEntry (registryEntry source (FlakeRef pinned (pinnedDirectory source resolved))))
  RegistryResolve references -> do
    registries <- liftIO (readOnce (runExceptT (readRegistries access)))
    for_ references $ \given -> do
      unresolved <- reference access given
      consulted <- ExceptT registries
      resolved <- liftEither (lookupInRegistries (raContext access) AllRegistries consulted unresolved)
      shown <- checked access (flakeRefToString (raContext access) resolved)
      liftIO (raPrint access (bytesToTextLossy shown))
  where
    changing named edit =
      maybe (pure (raUserRegistry access)) (liftIO . OP.encodeFS) named
        >>= editRegistryFile (raContext access) edit

-- | The directory an entry gives a pinned flake: the one of the flake that was
-- found, or else the one of the reference that is mapped to it.  Upstream gives
-- only the second, and so loses the first.
pinnedDirectory :: FlakeRef -> FlakeRef -> ByteString
pinnedDirectory source resolved
  | BS.null (flakeSubdir resolved) = flakeSubdir source
  | otherwise = flakeSubdir resolved

-- | An entry as @registry list@ prints it: its registry, the reference it
-- maps, and the one it maps it to.
entryLine :: InputContext -> RegistryKind -> RegistryEntry -> Checked Text
entryLine ctx kind entry = do
  from <- inputToUrlString ctx [] (reFrom entry)
  to <- inputToUrlString ctx (Map.toList (attrsToQuery (reExtraAttrs entry))) (reTo entry)
  pure (T.unwords [T.justifyLeft kindWidth ' ' (kindName kind), bytesToTextLossy from, bytesToTextLossy to])

-- | A registry's name in a list.
kindName :: RegistryKind -> Text
kindName kind = case kind of
  FlagRegistry -> "flags"
  UserRegistry -> "user"
  SystemRegistry -> "system"
  GlobalRegistry -> "global"

-- | The width of the longest name, which the others are padded to.
kindWidth :: Int
kindWidth = 6

-- | Every registry, read in order, with what reading each warned of said as
-- it is read.
readRegistries :: RegistryAccess -> ExceptT Text IO Registries
readRegistries access = traverse entriesOf (raSources access)
  where
    entriesOf source = do
      (entries, warnings) <- readRegistrySource (raContext access) (raDownload access) source
      entries <$ warning access warnings

-- | The flake an argument refers to, a path in it absolute.
reference :: RegistryAccess -> String -> ExceptT Text IO FlakeRef
reference access argument =
  liftIO (argumentBytes argument)
    >>= maybe (throwError "the flake reference holds an unpaired UTF-16 surrogate, which has no UTF-8 form") (checked access . parseFlakeRef (raContext access) RequireTree)

-- | A checked step's result, its warnings said.
checked :: RegistryAccess -> Checked a -> ExceptT Text IO a
checked access step = warning access warnings *> liftEither outcome
  where
    (outcome, warnings) = runChecked step

warning :: RegistryAccess -> [Text] -> ExceptT Text IO ()
warning access = liftIO . traverse_ (logWarning (raLogger access))
