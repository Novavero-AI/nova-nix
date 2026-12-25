-- | SQLite database for store path registration.
--
-- == Why a database?
--
-- The store directory is just files on disk.  But Nix needs to track
-- metadata about each path that isn't in the filesystem:
--
-- * __References__: which other store paths does this path depend on?
--   (Needed for garbage collection - can't delete a path that others
--   reference.)
-- * __Registration time__: when the path was registered.
-- * __Deriver__: which .drv file produced this output? (For @nix-store -q
--   --deriver@.)
-- * __NAR hash__: SHA-256 of the path's NAR serialization. (For integrity
--   verification.)
-- * __NAR size__: byte count of the NAR. (For disk usage reporting.)
-- * __Validity__: has this path been verified? (A path can exist on disk
--   but be invalid if the build was interrupted.)
-- * __Trust__: whether this store built the path, the signatures it
--   carries, and the content address its name was made from, if it was.
--
-- C++ Nix uses SQLite for this.  So do we.  The database lives at
-- @\/nix\/store\/.nova-nix\/db.sqlite@ (or @C:\\nix\\store\\.nova-nix\\db.sqlite@).
--
-- == The schema
--
-- The tables and columns are upstream's, under upstream's names, and the
-- trust columns hold what upstream's hold: @ultimate@ 1 for a path this
-- store built and NULL otherwise, @sigs@ the signatures spelled as a
-- narinfo spells them and separated by spaces, or NULL for none, and
-- @ca@ the content address as upstream renders it, or NULL for none.
-- @DerivationOutputs@ lists each valid derivation's outputs, so the
-- derivations that make a path are found without reading a @.drv@.  A
-- database an earlier nova-nix made has neither the trust columns nor
-- that table, and gains both when it is opened for writing
-- ('openStoreDB'), the table filled from the derivations it holds.
-- Unlike upstream's, a row names its path in the platform's spelling of
-- the store directory, the NAR hash is spelled in nix-base32, @narSize@
-- is never NULL, and @Refs@ has neither upstream's delete actions nor its
-- trigger, since this module removes a path's edges itself.
--
-- A row names its path under the directory the store was opened at when
-- the path was registered, so a store opened at a directory with none of
-- its rows under it finds none of them: every lookup misses, and the paths
-- and outputs in it name the old directory besides.  Both opens refuse
-- such a store ('foreignStoreDir').  A store with a row under the
-- directory it is opened at opens, as one that was moved and then built
-- into at its new directory does.
module Nix.Store.DB
  ( -- * Database handle
    StoreDB,

    -- * Types
    PathRegistration (..),
    RegistrationTime (..),
    statedRegistrationTime,
    PathInfo (..),
    Ultimate (..),

    -- * Lifecycle
    openStoreDB,
    openStoreDBReadOnly,
    storeTablesExist,
    foreignStoreDir,
    storeRowRange,
    closeStoreDB,
    createStoreDirectories,

    -- * Registration
    registerPath,
    registerPaths,
    referenceCycleMessage,
    isValidPath,
    queryReferences,
    queryAllReferences,
    queryDeriver,
    queryPathInfo,
    queryAllValidPaths,
    queryReferrers,
    queryValidDerivers,
    queryPathFromHashPart,

    -- * Unregistration
    UnregisterResult (..),
    unregisterPathRow,
    unregisterPathRows,

    -- * Constants
    metaDirName,
    linksDirName,
    dbFileName,
  )
where

import Control.Exception (IOException, bracketOnError, throwIO, try, tryJust)
import Control.Monad (filterM, guard, mfilter, unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (for_, traverse_)
import Data.IORef (newIORef)
import Data.Int (Int64)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Database.SQLite.Simple
  ( Connection (..),
    Only (..),
    Query (..),
    SQLData (..),
    close,
    execute,
    executeMany,
    execute_,
    open,
    query,
    query_,
    withImmediateTransaction,
  )
import qualified Database.SQLite3 as SQLite3
import Nix.Daemon.Protocol (ContentAddress, Signature, parseContentAddress, parseSignature, renderContentAddress, renderSignature)
import Nix.Derivation (DerivationOutput (..), drvExtension, drvOutputs, fromATerm, readStoredDerivation)
import Nix.ExperimentalFeature (noFeatures)
import Nix.ReferenceOrder (ReferenceCycle (..), orderByReferences)
import Nix.Store.Access (checkStateDirectory, createStateDirectory)
import Nix.Store.Path (StoreDir (..), StorePath, defaultStoreDir, spName, storePathHashLen, storePathToFilePath, storePathToText)
import Nix.Store.SharedRead (readStoreFile)
import System.FilePath (isAbsolute, takeDirectory, takeFileName, (</>))

-- ---------------------------------------------------------------------------
-- Named constants
-- ---------------------------------------------------------------------------

-- | Subdirectory under the store for metadata.
metaDirName :: FilePath
metaDirName = ".nova-nix"

-- | Upstream's directory in the store that holds one name for each file
-- content an optimisation linked, named for its NAR hash
-- ("Nix.Store.Optimise").
linksDirName :: FilePath
linksDirName = ".links"

-- | SQLite database filename.
dbFileName :: FilePath
dbFileName = "db.sqlite"

-- ---------------------------------------------------------------------------
-- Types
-- ---------------------------------------------------------------------------

-- | Opaque handle to the store database.
-- Wraps a SQLite connection and the store directory.
data StoreDB = StoreDB
  { sdbDir :: !StoreDir,
    sdbConn :: !Connection
  }

-- | Information needed to register a store path.
data PathRegistration = PathRegistration
  { prPath :: !StorePath,
    prNarHash :: !Text,
    prNarSize :: !Int,
    prDeriver :: !(Maybe Text),
    prReferences :: ![StorePath],
    -- | Whether this store built the path.
    prUltimate :: !Ultimate,
    -- | The signatures the path carries.
    prSignatures :: !(Set Signature),
    -- | The content address the path's name was made from, if it was.
    prContentAddress :: !(Maybe ContentAddress),
    -- | When the path is recorded as registered.
    prRegistrationTime :: !RegistrationTime
  }
  deriving (Eq, Show)

-- | When a path is recorded as registered, as its row's
-- @registrationTime@ holds it.
data RegistrationTime
  = -- | The time its registration commits.
    RegisteredNow
  | -- | A time its info states, in seconds since the epoch.
    RegisteredAt !Int64
  deriving (Eq, Show)

-- | The time a path's info states it was registered, as upstream's store
-- records it: 0 states no time, and the path is recorded at the time its
-- registration commits.
statedRegistrationTime :: Int64 -> RegistrationTime
statedRegistrationTime 0 = RegisteredNow
statedRegistrationTime seconds = RegisteredAt seconds

-- | Stored information about a registered path.
data PathInfo = PathInfo
  { piPath :: !Text,
    piNarHash :: !Text,
    piNarSize :: !Int,
    piDeriver :: !(Maybe Text),
    piRegTime :: !Int,
    -- | Whether this store built the path.
    piUltimate :: !Ultimate,
    -- | The signatures the path carries.
    piSignatures :: !(Set Signature),
    -- | The content address the path's name was made from, if it was.
    piContentAddress :: !(Maybe ContentAddress)
  }
  deriving (Eq, Show)

-- | Whether a path is ultimately trusted, upstream's @ultimate@: a
-- derivation output this store built is, and a path that reached it any
-- other way is not.
data Ultimate
  = Ultimate
  | NotUltimate
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- SQL statements
-- ---------------------------------------------------------------------------

-- | Create the ValidPaths table.
createValidPathsSQL :: String
createValidPathsSQL =
  "CREATE TABLE IF NOT EXISTS ValidPaths (\
  \  id               INTEGER PRIMARY KEY AUTOINCREMENT,\
  \  path             TEXT UNIQUE NOT NULL,\
  \  hash             TEXT NOT NULL,\
  \  registrationTime INTEGER NOT NULL,\
  \  deriver          TEXT,\
  \  narSize          INTEGER NOT NULL,\
  \  ultimate         INTEGER,\
  \  sigs             TEXT,\
  \  ca               TEXT\
  \)"

-- | The trust columns, with their types, which a ValidPaths table an
-- earlier nova-nix made lacks.
trustColumns :: [(Text, Text)]
trustColumns = [("ultimate", "INTEGER"), ("sigs", "TEXT"), ("ca", "TEXT")]

-- | The table of each valid derivation's outputs, upstream's: the
-- derivation's row, the output's name, and its path.  A derivation's
-- outputs go with its row.
derivationOutputsTable :: Text
derivationOutputsTable = "DerivationOutputs"

-- | Create the DerivationOutputs table and the index that finds a path's
-- derivations.
createDerivationOutputsSQL :: [Query]
createDerivationOutputsSQL =
  [ "CREATE TABLE IF NOT EXISTS DerivationOutputs (\
    \  drv  INTEGER NOT NULL,\
    \  id   TEXT NOT NULL,\
    \  path TEXT NOT NULL,\
    \  PRIMARY KEY (drv, id),\
    \  FOREIGN KEY (drv) REFERENCES ValidPaths(id) ON DELETE CASCADE\
    \)",
    "CREATE INDEX IF NOT EXISTS IndexDerivationOutputs ON DerivationOutputs(path)"
  ]

-- | The tables a store's database holds, as 'createValidPathsSQL' and
-- 'createRefsSQL' make them.
storeTables :: Set.Set Text
storeTables = Set.fromList ["ValidPaths", "Refs"]

-- | Create the Refs table.
createRefsSQL :: String
createRefsSQL =
  "CREATE TABLE IF NOT EXISTS Refs (\
  \  referrer  INTEGER NOT NULL REFERENCES ValidPaths(id),\
  \  reference INTEGER NOT NULL REFERENCES ValidPaths(id),\
  \  PRIMARY KEY (referrer, reference)\
  \)"

-- | Upstream's index that finds a path's referrers.
createReferenceIndexSQL :: Query
createReferenceIndexSQL = "CREATE INDEX IF NOT EXISTS IndexReference ON Refs(reference)"

-- ---------------------------------------------------------------------------
-- Lifecycle
-- ---------------------------------------------------------------------------

-- | Open (or create) the store database.
-- Creates the store directory and metadata subdirectory
-- ('createStoreDirectories') and the database tables if they don't
-- exist.  Enables WAL mode for concurrency and foreign-key enforcement
-- for referential integrity.  A statement that fails closes the
-- connection it ran on.  A database that holds rows, none of them under
-- the directory given ('storeRowRange'), is refused with an 'IOError'
-- before anything is written to it.
openStoreDB :: StoreDir -> IO StoreDB
openStoreDB dir = do
  createStoreDirectories dir
  bracketOnError (open dbPath) close (configureDB dir)
  where
    dbPath = unStoreDir dir </> metaDirName </> dbFileName

-- | Create the store directory, its metadata subdirectory and its links
-- directory ('linksDirName') where they are missing, with any missing
-- parent of the store directory, as 'createStateDirectory' creates them:
-- on Windows the store directory is open to whom
-- 'Nix.Store.Access.StoreAccess' says, the metadata and links directories
-- to whom 'Nix.Store.Access.StateAccess' says, so no build account can
-- add a name to the links, and a parent this creates to whom
-- 'Nix.Store.Access.RootAccess' says.  A directory already there keeps
-- the access it has, and on Windows one another account could change is
-- refused before anything is created in it.  Upstream's local store makes
-- its links directory as it opens, whether or not anything is linked.
createStoreDirectories :: StoreDir -> IO ()
createStoreDirectories dir = traverse_ (createStateDirectory . (unStoreDir dir </>)) [metaDirName, linksDirName]

-- | Set a connection to a store's database up: its pragmas and its
-- tables, bringing a database an earlier nova-nix made up to the schema
-- ('migrateSchema').
configureDB :: StoreDir -> Connection -> IO StoreDB
configureDB dir conn = do
  waitWhileBusy conn
  useWriteAheadLog conn
  -- SQLite leaves foreign keys OFF per connection; without this the Refs
  -- REFERENCES clauses are inert, and deleting a ValidPaths row (path
  -- deletion, garbage collection) would leave dangling Refs edges that
  -- closure JOINs silently under-report.
  execute_ conn "PRAGMA foreign_keys=ON"
  -- Before any table statement and the migration, so that a refused open
  -- writes nothing: the migration lists a derivation's outputs from its
  -- file at the path its row holds, and a store opened away from its files
  -- would be given none, and keep none once used where it was made.
  refuseForeignStore db
  execute_ conn (fromString createValidPathsSQL)
  execute_ conn (fromString createRefsSQL)
  execute_ conn createReferenceIndexSQL
  migrateSchema db
  pure db
  where
    db = StoreDB {sdbDir = dir, sdbConn = conn}
    fromString = Query . T.pack

-- | Add what a database an earlier nova-nix made lacks: the trust columns,
-- NULL in every row it holds, so each path reads back as not ultimate,
-- unsigned and with no content address, and the DerivationOutputs table,
-- filled from each valid derivation's file.  A derivation whose file
-- cannot be read or parsed has no outputs listed, as upstream would not
-- have registered it.  The upgrade runs in a write transaction and looks
-- again inside it, so of two processes opening the database at once one
-- upgrades it and the other finds nothing left to do; a database that
-- needs nothing takes no write lock.
migrateSchema :: StoreDB -> IO ()
migrateSchema db = do
  outdated <- schemaOutdated conn
  when outdated (writeTransaction db upgrade)
  where
    conn = sdbConn db
    upgrade = do
      columns <- validPathsColumns conn
      for_ trustColumns $ \(column, kind) ->
        unless (Set.member column columns) $
          execute_ conn (Query ("ALTER TABLE ValidPaths ADD COLUMN " <> column <> " " <> kind))
      tables <- databaseTables conn
      unless (Set.member derivationOutputsTable tables) $ do
        traverse_ (execute_ conn) createDerivationOutputsSQL
        derivations <- query_ conn "SELECT path FROM ValidPaths WHERE path LIKE '%.drv'" :: IO [Only Text]
        for_ derivations $ \(Only pathText) -> do
          contents <- try (BS.readFile (T.unpack pathText)) :: IO (Either IOException ByteString)
          case fromATerm <$> contents of
            Right (Right drv) -> insertDerivationOutputs db pathText (drvOutputs drv)
            _ -> pure ()

-- | Whether a database lacks a trust column or the DerivationOutputs
-- table.
schemaOutdated :: Connection -> IO Bool
schemaOutdated conn = do
  columns <- validPathsColumns conn
  tables <- databaseTables conn
  pure (not (all ((`Set.member` columns) . fst) trustColumns && Set.member derivationOutputsTable tables))

-- | The columns of a database's ValidPaths table.
validPathsColumns :: Connection -> IO (Set Text)
validPathsColumns conn = Set.fromList . map fromOnly <$> query_ conn "SELECT name FROM pragma_table_info('ValidPaths')"

-- | The tables a database holds.
databaseTables :: Connection -> IO (Set Text)
databaseTables conn = Set.fromList . map fromOnly <$> query_ conn "SELECT name FROM sqlite_master WHERE type = 'table'"

-- | Have a connection wait up to an hour for a peer's lock, as upstream's
-- does, where SQLite's default timeout of zero fails at once with
-- ErrorBusy.  The pragma writes nothing.
waitWhileBusy :: Connection -> IO ()
waitWhileBusy conn = execute_ conn "PRAGMA busy_timeout=3600000"

-- | Have the database keep a write-ahead log, a mode that is the database's
-- own and stays once it is set.
--
-- The pragma reads the mode, and takes the write lock only where it has to
-- change it, which makes it a transaction that writes after it has read:
-- where a peer holds the lock it fails at once with ErrorBusy, whatever the
-- timeout ('writeTransaction').  That peer is another opening of a new
-- database, most often setting the mode.  A transaction that takes the lock as
-- it begins waits for the peer, and then the pragma is tried again.  It finds
-- the mode set, or sets it where the peer has ended without doing so, or
-- meets the next peer.  Each round waits until a peer that holds the lock has
-- done its write, and once one of them has set the mode the pragma writes
-- nothing and cannot be refused, so the rounds are no more than the writes of
-- the other openings.
useWriteAheadLog :: Connection -> IO ()
useWriteAheadLog conn = tryJust peerWrites setMode >>= either (const (withImmediateTransaction conn (pure ()) *> useWriteAheadLog conn)) pure
  where
    setMode = execute_ conn "PRAGMA journal_mode=WAL"
    peerWrites failure = guard (SQLite3.sqlError failure == SQLite3.ErrorBusy)

-- | Run an action in a transaction that takes the write lock as it begins,
-- waiting for a peer's ('waitWhileBusy').  One that reads before it writes
-- would otherwise fail at once with ErrorBusy while a peer writes, whatever
-- the timeout: SQLite does not wait for the write lock in a transaction
-- that has read, since what it read may be out of date.
writeTransaction :: StoreDB -> IO a -> IO a
writeTransaction db = withImmediateTransaction (sdbConn db)

-- | Open the database of a store that has one, for reading only.  The
-- connection is opened read-only and wrapped in sqlite-simple's
-- t'Connection', whose two fields the cabal file's bound on sqlite-simple
-- pins.  It runs no pragma that writes and no table statement, so the
-- database file is never written and nothing is created around it but
-- what SQLite itself needs.  For a database in WAL
-- mode, which a store's is, that is a wal-index: SQLite creates the
-- @-wal@ and @-shm@ files beside one that has none, and leaves them when
-- the connection closes, since a read-only connection cannot checkpoint;
-- the next connection that writes removes them as it closes.  Only an
-- immutable open creates neither, and it reads with no locks, so a
-- concurrent writer can give it wrong answers or corruption errors;
-- upstream opens immutably only a store it is told is read-only
-- (@LocalStore::openDB@ in local-store.cc).  Before the database is
-- opened, on Windows the directories on the way to it are checked as
-- 'checkStateDirectory' checks them, and a store another account could
-- change is refused.  So is a database that holds rows, none of them under
-- the directory given ('storeRowRange'), with an 'IOError'.
openStoreDBReadOnly :: StoreDir -> IO StoreDB
openStoreDBReadOnly dir = do
  checkStateDirectory (unStoreDir dir </> metaDirName)
  bracketOnError opened close $ \conn -> do
    waitWhileBusy conn
    let db = StoreDB dir conn
    refuseForeignStore db
    pure db
  where
    dbPath = unStoreDir dir </> metaDirName </> dbFileName
    opened = Connection <$> SQLite3.open2 (T.pack dbPath) [SQLite3.SQLOpenReadOnly] SQLite3.SQLVFSDefault <*> newIORef 0

-- | Whether a database holds the store's tables ('storeTables').  One
-- whose first open was cut short, or that another process is opening for
-- the first time, holds none of them yet.
storeTablesExist :: StoreDB -> IO Bool
storeTablesExist db = (storeTables `Set.isSubsetOf`) <$> databaseTables (sdbConn db)

-- | The directory a ValidPaths row was recorded under, when it is not the
-- one given.  A row is under a directory when it is that directory joined
-- to the row's own file name, as 'registerPaths' writes a row and the
-- queries build the text they look one up by, so a row spelled any other
-- way is not, and its directory is the row's own.
foreignStoreDir :: StoreDir -> Text -> Maybe StoreDir
foreignStoreDir dir row
  | T.pack (unStoreDir dir </> takeFileName rowPath) == row = Nothing
  | otherwise = Just (StoreDir (takeDirectory rowPath))
  where
    rowPath = T.unpack row

-- | The range of ValidPaths row text that lies under a store directory: the
-- rows from the first component up to, and excluding, the second.  The
-- first is the directory with the separator that joins it to a name, as
-- the join spells it, so a trailing separator or a drive root is spelled
-- as the lookups spell it, and a sibling directory whose name extends
-- this one's is outside the range.  The second is the first with its last
-- character replaced by the next.  A join ends the first in a separator
-- or a drive's colon, which have a next, so the second is absent only for
-- the empty directory, whose first is empty and whose range is every row.
storeRowRange :: StoreDir -> (Text, Maybe Text)
storeRowRange dir = (prefix, upperBound)
  where
    prefix = T.dropEnd 1 (T.pack (unStoreDir dir </> "x"))
    upperBound = do
      (rest, final) <- T.unsnoc prefix
      guard (final /= maxBound)
      Just (T.snoc rest (succ final))

-- | Refuse, with an 'IOError', a database that holds rows when none of them
-- is under the store's directory ('storeRowRange'): none of its rows would
-- be found, so it would read as empty.  A database with no row, or none of
-- the store's tables yet ('storeTablesExist'), is not refused, and neither
-- is one with a row under the directory, however many lie elsewhere.  The
-- directory the message names is the newest row's ('foreignStoreDir').
--
-- The rows under the directory are found by a range over the @path@
-- column, which its UNIQUE constraint indexes under SQLite's default
-- BINARY collation: it compares the UTF-8 bytes, which order as code
-- points do, so the range holds exactly the text beginning with the
-- prefix.
refuseForeignStore :: StoreDB -> IO ()
refuseForeignStore db = do
  ready <- storeTablesExist db
  when ready $ do
    underDirectory <- rowUnderDirectory
    unless underDirectory $ do
      newest <- query_ conn "SELECT path FROM ValidPaths ORDER BY id DESC LIMIT 1" :: IO [Only Text]
      case newest of
        (Only row : _)
          | Just recorded <- foreignStoreDir dir row -> throwIO (userError (refusal row recorded))
        _ -> pure ()
  where
    conn = sdbConn db
    dir = sdbDir db
    rowUnderDirectory = case storeRowRange dir of
      (from, Just before) -> not . null <$> (query conn "SELECT 1 FROM ValidPaths WHERE path >= ? AND path < ? LIMIT 1" (from, before) :: IO [Only Int])
      (from, Nothing) -> not . null <$> (query conn "SELECT 1 FROM ValidPaths WHERE path >= ? LIMIT 1" (Only from) :: IO [Only Int])
    refusal row recorded
      | isAbsolute (unStoreDir recorded) =
          "store '" <> unStoreDir dir <> "' was made at '" <> unStoreDir recorded <> "', and its paths and the outputs built in it name that directory; use it from there"
      | otherwise =
          "store '" <> unStoreDir dir <> "' records its paths under another directory, as in '" <> T.unpack row <> "', and its outputs name that directory"

-- | Close the store database.
closeStoreDB :: StoreDB -> IO ()
closeStoreDB db = close (sdbConn db)

-- ---------------------------------------------------------------------------
-- Registration
-- ---------------------------------------------------------------------------

-- | Register a single store path as valid with its metadata and references.
-- A convenience wrapper over 'registerPaths' for one path.
registerPath :: StoreDB -> PathRegistration -> IO ()
registerPath db reg = registerPaths db [reg]

-- | Register several store paths as valid in one transaction.
--
-- ALL path rows are inserted BEFORE any reference edge, so references among the
-- paths in this batch - e.g. intra-derivation cross-output references -
-- resolve whatever the batch order.  (Registering one path at a time would
-- refuse a referrer registered before its referent.)
--
-- Re-registering an existing path refreshes its metadata (NAR hash, size,
-- deriver) via @ON CONFLICT DO UPDATE@, so a path first registered with a
-- placeholder hash is corrected on a later real registration.  A trust
-- field the new registration states replaces the recorded one, and one it
-- leaves absent (not ultimate, no signatures, no content address) keeps
-- what was recorded, so writing a derivation again does not drop the
-- signatures it was substituted with.
--
-- A derivation's outputs are listed in DerivationOutputs from its file in
-- the store, as upstream lists them from the file when it adds one, so
-- the file must be in place: one that cannot be read or parsed refuses
-- the batch with upstream's message, @error parsing derivation ...@.  The
-- store holds no configuration, so a derivation that needs an experimental
-- feature is refused as it is with every feature off.  A
-- derivation the store holds already is not read again, as upstream
-- updates what it records for one and reads nothing; the derivations
-- added are read in path order.
--
-- A reference to a path neither registered nor in the batch refuses the
-- whole batch, recording nothing, with an 'IOError' carrying upstream's
-- message, @path \'\/nix\/store\/\<hash\>-\<name\>\' is not valid@
-- (@queryValidPathId@, local-store.cc at 2.24.9).  The path is spelled
-- under the logical store directory, as upstream's @printStorePath@
-- spells it, wherever the store's files are kept: a relocated store
-- still has @\/nix\/store@ as its @storeDir@ and only its @realStoreDir@
-- moves (local-fs-store.hh).  The edges go in upstream's order, the batch
-- by path and each path's references as a sorted set, so of several
-- unregistered references the one named is the one upstream names.  The
-- sort is stable, so of two registrations of one path in a batch the
-- later's edges still win.
--
-- A cycle among the batch's references refuses the whole batch too, with
-- 'referenceCycleMessage'.  The cycle is looked for last, as upstream
-- does, and only within the batch, so a cycle closed through a path
-- registered before it is not refused.
registerPaths :: StoreDB -> [PathRegistration] -> IO ()
registerPaths db regs = writeTransaction db $ do
  unregistered <- filterM (fmap not . isValidPath db) (Set.toAscList (Set.fromList (filter isDerivation (map prPath regs))))
  mapM_ (insertPathRow db) regs
  mapM_ (insertPathRefs db) (sortOn prPath regs)
  mapM_ (registerDerivationOutputs db) unregistered
  case orderByReferences (Set.fromList . prReferences) (Map.fromList [(prPath reg, reg) | reg <- regs]) of
    Left (ReferenceCycle node referrer) -> throwIO (userError (T.unpack (referenceCycleMessage (logical node) (logical referrer))))
    Right _ -> pure ()
  where
    logical = storePathToText defaultStoreDir

-- | Upstream's refusal of paths that reference one another in a cycle where
-- they need an order, to be registered together or deleted together, given
-- the reference that closes it: the path reached again and the path whose
-- reference reached it.
referenceCycleMessage :: Text -> Text -> Text
referenceCycleMessage path referrer = "cycle detected in the references of '" <> path <> "' from '" <> referrer <> "'"

-- | Whether a store path names a derivation, by its name, as upstream
-- tells one.
isDerivation :: StorePath -> Bool
isDerivation sp = drvExtension `T.isSuffixOf` spName sp

-- | List a registered derivation's outputs, read from its file, which another
-- evaluation may have placed a moment ago ('readStoreFile').
registerDerivationOutputs :: StoreDB -> StorePath -> IO ()
registerDerivationOutputs db sp = do
  contents <- readStoreFile file
  case readStoredDerivation noFeatures sp contents of
    Left err -> throwIO (userError (T.unpack err))
    Right drv -> insertDerivationOutputs db (T.pack file) (drvOutputs drv)
  where
    file = storePathToFilePath (sdbDir db) sp

-- | Record a derivation's outputs against its row, the derivation and its
-- outputs' paths spelled as rows spell them.
insertDerivationOutputs :: StoreDB -> Text -> [DerivationOutput] -> IO ()
insertDerivationOutputs db drvText outputs =
  for_ outputs $ \out ->
    execute
      (sdbConn db)
      "INSERT OR REPLACE INTO DerivationOutputs (drv, id, path) \
      \VALUES ((SELECT id FROM ValidPaths WHERE path = ?), ?, ?)"
      (drvText, doName out, T.pack (storePathToFilePath (sdbDir db) (doPath out)))

-- | Insert (or refresh) a single ValidPaths row.  A path registered
-- again keeps the registration time its row has, as upstream's store
-- keeps it when it updates a valid path's info.
insertPathRow :: StoreDB -> PathRegistration -> IO ()
insertPathRow db reg = do
  -- DB rows key store paths in PLATFORM spelling (storePathToFilePath):
  -- the database is host-local state describing this host's store tree,
  -- every writer and reader in this module uses the same spelling, and
  -- the store dir itself is host configuration.  Identity artifacts
  -- (drv ATerm, narinfo, eval-visible store-path strings) spell
  -- canonically; the DB is deliberately not one of them.
  let pathText = T.pack (storePathToFilePath (sdbDir db) (prPath reg))
  execute
    (sdbConn db)
    "INSERT INTO ValidPaths (path, hash, registrationTime, deriver, narSize, ultimate, sigs, ca) \
    \VALUES (?, ?, COALESCE(?, strftime('%s','now')), ?, ?, ?, ?, ?) \
    \ON CONFLICT(path) DO UPDATE SET hash = excluded.hash, narSize = excluded.narSize, deriver = excluded.deriver, \
    \ultimate = COALESCE(excluded.ultimate, ultimate), sigs = COALESCE(excluded.sigs, sigs), ca = COALESCE(excluded.ca, ca)"
    ( pathText,
      prNarHash reg,
      registrationTimeField (prRegistrationTime reg),
      prDeriver reg,
      prNarSize reg,
      ultimateField (prUltimate reg),
      signaturesField (prSignatures reg),
      SQLText . renderContentAddress <$> prContentAddress reg
    )

-- | The time a row is recorded as registered at, or NULL for the time the
-- row is written, which the statement reads from SQLite's clock.
registrationTimeField :: RegistrationTime -> Maybe Int64
registrationTimeField RegisteredNow = Nothing
registrationTimeField (RegisteredAt seconds) = Just seconds

-- | The @ultimate@ column of a row: 1 for an ultimately trusted path and
-- NULL otherwise, as upstream writes it.
ultimateField :: Ultimate -> SQLData
ultimateField Ultimate = SQLInteger 1
ultimateField NotUltimate = SQLNull

-- | A row's @ultimate@ column as upstream reads it: 1 is ultimately
-- trusted, and anything else, NULL included, is not.
ultimateFromField :: Maybe Int -> Ultimate
ultimateFromField (Just 1) = Ultimate
ultimateFromField _ = NotUltimate

-- | The @sigs@ column of a row: the signatures as a narinfo spells them,
-- in order and separated by spaces, or NULL for none, as upstream writes
-- them.  The column is text, and a key name that is not UTF-8, which no
-- key nova-nix reads has, is kept as the bytes it is.
signaturesField :: Set Signature -> SQLData
signaturesField sigs
  | Set.null sigs = SQLNull
  | otherwise = either (const (SQLBlob spelled)) SQLText (TE.decodeUtf8' spelled)
  where
    spelled = BS.intercalate " " (map renderSignature (Set.toAscList sigs))

-- | Insert the reference edges for a path whose row already exists.
--
-- Re-registration REPLACES the edge set: the metadata-refresh contract
-- (see 'registerPaths') applies to references too, and keeping the union
-- of old and new edges would over-report - 'queryReferences' feeds pushed
-- narinfos, which would advertise references the path no longer has.
--
-- A reference to an unregistered path is an error, not a skip: silently
-- dropping the edge under-reports the same narinfos and hands a future GC
-- permission to delete a live dependency.  Referents must be registered
-- first or in the same 'registerPaths' batch (path rows are all inserted
-- before any edge).
insertPathRefs :: StoreDB -> PathRegistration -> IO ()
insertPathRefs db reg = do
  let conn = sdbConn db
      pathText = T.pack (storePathToFilePath (sdbDir db) (prPath reg))
  referrerRows <- query conn "SELECT id FROM ValidPaths WHERE path = ?" (Only pathText) :: IO [Only Int]
  case referrerRows of
    (Only referrerId : _) -> do
      execute conn "DELETE FROM Refs WHERE referrer = ?" (Only referrerId)
      mapM_ (insertRef conn referrerId) (Set.toAscList (Set.fromList (prReferences reg)))
    [] -> pure () -- Should not happen: the row was just inserted above.
  where
    insertRef conn referrerId refPath = do
      let refPathText = T.pack (storePathToFilePath (sdbDir db) refPath)
      refRows <- query conn "SELECT id FROM ValidPaths WHERE path = ?" (Only refPathText) :: IO [Only Int]
      case refRows of
        (Only refId : _) ->
          execute conn "INSERT OR IGNORE INTO Refs (referrer, reference) VALUES (?, ?)" (referrerId, refId)
        [] ->
          throwIO (userError ("path '" <> T.unpack (storePathToText defaultStoreDir refPath) <> "' is not valid"))

-- ---------------------------------------------------------------------------
-- Queries
-- ---------------------------------------------------------------------------

-- | Check if a store path is registered as valid.
isValidPath :: StoreDB -> StorePath -> IO Bool
isValidPath db sp = do
  let pathText = T.pack (storePathToFilePath (sdbDir db) sp)
  rows <- query (sdbConn db) "SELECT 1 FROM ValidPaths WHERE path = ? LIMIT 1" (Only pathText) :: IO [Only Int]
  pure (not (null rows))

-- | Query the references of a registered store path.
-- Returns the full path strings of referenced store paths.
--
-- Reads return the stored text without re-parsing: every row was
-- written from a validated 'StorePath' inside this module's
-- transactions, so this is trust-on-read of host-local state the
-- module itself wrote (the delete path documents the same stance for
-- its raw-basename key).  Callers that need a 'StorePath' back parse
-- at their own boundary.
queryReferences :: StoreDB -> StorePath -> IO [Text]
queryReferences db sp = do
  let pathText = T.pack (storePathToFilePath (sdbDir db) sp)
  rows <-
    query
      (sdbConn db)
      "SELECT vp2.path FROM Refs r \
      \JOIN ValidPaths vp1 ON r.referrer = vp1.id \
      \JOIN ValidPaths vp2 ON r.reference = vp2.id \
      \WHERE vp1.path = ?"
      (Only pathText) ::
      IO [Only Text]
  pure [p | Only p <- rows]

-- | Query every registered valid path, as full path text, sorted by that
-- text for determinism.
queryAllValidPaths :: StoreDB -> IO [Text]
queryAllValidPaths db = do
  rows <- query (sdbConn db) "SELECT path FROM ValidPaths ORDER BY path" () :: IO [Only Text]
  pure [p | Only p <- rows]

-- | Every reference edge in the store as @(referrer, reference)@ path
-- text, in one query: the collector's reachability walk is over the
-- whole graph, and one round trip beats one per valid path.
queryAllReferences :: StoreDB -> IO [(Text, Text)]
queryAllReferences db =
  query
    (sdbConn db)
    "SELECT vp1.path, vp2.path FROM Refs r \
    \JOIN ValidPaths vp1 ON r.referrer = vp1.id \
    \JOIN ValidPaths vp2 ON r.reference = vp2.id \
    \ORDER BY vp1.path, vp2.path"
    ()

-- | Query the deriver of a registered store path.
queryDeriver :: StoreDB -> StorePath -> IO (Maybe Text)
queryDeriver db sp = do
  let pathText = T.pack (storePathToFilePath (sdbDir db) sp)
  rows <- query (sdbConn db) "SELECT deriver FROM ValidPaths WHERE path = ?" (Only pathText) :: IO [Only (Maybe Text)]
  case rows of
    (Only deriver : _) -> pure deriver
    [] -> pure Nothing

-- ---------------------------------------------------------------------------
-- Unregistration
-- ---------------------------------------------------------------------------

-- | Outcome of 'unregisterPathRow'.
data UnregisterResult
  = -- | The row and its outgoing reference edges were removed.
    RowUnregistered
  | -- | No row carries this path text.
    RowAbsent
  | -- | Other valid paths still reference this one (their path texts,
    -- sorted); nothing was changed.
    RowReferenced ![Text]
  deriving (Eq, Show)

-- | Remove a path's ValidPaths row and outgoing Refs edges, keyed by the
-- EXACT stored path text.  Deliberately not keyed by 'StorePath': the
-- rows this exists to clean up include ones whose names the current
-- validator rejects, and those cannot round-trip through a parse.
--
-- Refuses while any OTHER valid path references this one; a
-- self-reference does not block.  Lookup, referrer check, and deletion
-- run in one transaction, so a registration cannot interleave between
-- the check and the delete.
unregisterPathRow :: StoreDB -> Text -> IO UnregisterResult
unregisterPathRow db pathText = writeTransaction db $ do
  idRows <- query conn "SELECT id FROM ValidPaths WHERE path = ?" (Only pathText) :: IO [Only Int]
  case idRows of
    [] -> pure RowAbsent
    (Only pathId : _) -> do
      referrerRows <-
        query
          conn
          "SELECT vp.path FROM Refs r \
          \JOIN ValidPaths vp ON r.referrer = vp.id \
          \WHERE r.reference = ? AND r.referrer != ? \
          \ORDER BY vp.path"
          (pathId, pathId) ::
          IO [Only Text]
      case [p | Only p <- referrerRows] of
        referrers@(_ : _) -> pure (RowReferenced referrers)
        [] -> do
          execute conn "DELETE FROM Refs WHERE referrer = ?" (Only pathId)
          execute conn "DELETE FROM ValidPaths WHERE id = ?" (Only pathId)
          pure RowUnregistered
  where
    conn = sdbConn db

-- | Remove a SET of rows and every edge leaving them, in one
-- transaction, keyed by exact stored path text like 'unregisterPathRow'.
-- Exists for the collector: dead paths reference each other freely
-- (cross-output references run both ways between the outputs of one
-- derivation), and no order of one-row deletes gets through a cycle,
-- while deleting every dead referrer's edges before any dead row makes
-- the order irrelevant.
--
-- Refuses, changing nothing, when a path OUTSIDE the set still
-- references a path inside it: by construction a dead path's referrers
-- are all dead, so an outside referrer means the set is not the dead set
-- of this database, and dropping its edge would under-report that
-- referrer's references.  The outside referrers are returned as
-- 'RowReferenced'; 'RowAbsent' is never returned, since an absent row in
-- the set simply has nothing to remove.
--
-- The set goes through a temporary table rather than an @IN (?, ?, ...)@
-- list: SQLite caps bound variables per statement, and a dead set at
-- nixpkgs scale is larger than that cap.
unregisterPathRows :: StoreDB -> [Text] -> IO UnregisterResult
unregisterPathRows db paths = writeTransaction db $ do
  execute_ conn "CREATE TEMP TABLE IF NOT EXISTS DeadPaths (path TEXT PRIMARY KEY)"
  execute_ conn "DELETE FROM DeadPaths"
  executeMany conn "INSERT OR IGNORE INTO DeadPaths (path) VALUES (?)" (map Only paths)
  outsideReferrers <-
    query
      conn
      "SELECT DISTINCT vp1.path FROM Refs r \
      \JOIN ValidPaths vp1 ON r.referrer = vp1.id \
      \JOIN ValidPaths vp2 ON r.reference = vp2.id \
      \WHERE vp2.path IN (SELECT path FROM DeadPaths) \
      \AND vp1.path NOT IN (SELECT path FROM DeadPaths) \
      \ORDER BY vp1.path"
      () ::
      IO [Only Text]
  result <- case [p | Only p <- outsideReferrers] of
    referrers@(_ : _) -> pure (RowReferenced referrers)
    [] -> do
      execute_ conn "DELETE FROM Refs WHERE referrer IN (SELECT id FROM ValidPaths WHERE path IN (SELECT path FROM DeadPaths))"
      execute_ conn "DELETE FROM ValidPaths WHERE path IN (SELECT path FROM DeadPaths)"
      pure RowUnregistered
  execute_ conn "DELETE FROM DeadPaths"
  pure result
  where
    conn = sdbConn db

-- | Query full path info for a registered store path.  A @sigs@ or @ca@
-- column that does not read back, which only an edit outside nova-nix can
-- leave, fails the query with a user error in upstream's words, the
-- refusal of the signature or the content address alone, as upstream's
-- query fails on one (@LocalStore::queryPathInfoInternal@ in
-- local-store.cc at 2.36.0).  An empty @ca@ is no content address, as
-- upstream reads one (@ContentAddress::parseOpt@).
queryPathInfo :: StoreDB -> StorePath -> IO (Maybe PathInfo)
queryPathInfo db sp = do
  let pathText = T.pack (storePathToFilePath (sdbDir db) sp)
  rows <-
    query
      (sdbConn db)
      "SELECT path, hash, narSize, deriver, registrationTime, ultimate, sigs, ca FROM ValidPaths WHERE path = ?"
      (Only pathText) ::
      IO [(Text, Text, Int, Maybe Text, Int, Maybe Int, SQLData, Maybe Text)]
  case rows of
    ((pth, hsh, sz, drv, regTime, ultimate, sigs, ca) : _) ->
      either (throwIO . userError . T.unpack) (pure . Just) $ do
        signatures <- signaturesFromField sigs
        address <- traverse parseContentAddress (mfilter (not . T.null) ca)
        pure
          PathInfo
            { piPath = pth,
              piNarHash = hsh,
              piNarSize = sz,
              piDeriver = drv,
              piRegTime = regTime,
              piUltimate = ultimateFromField ultimate,
              piSignatures = signatures,
              piContentAddress = address
            }
    [] -> pure Nothing

-- | The signatures a @sigs@ column holds, separated by spaces, as
-- upstream reads them: none for NULL, the column's bytes whether SQLite
-- holds it as text or as a blob.
signaturesFromField :: SQLData -> Either Text (Set Signature)
signaturesFromField field = case field of
  SQLNull -> Right Set.empty
  SQLText spelled -> fromBytes (TE.encodeUtf8 spelled)
  SQLBlob spelled -> fromBytes spelled
  _ -> Left "the signatures column holds neither text nor bytes"
  where
    fromBytes = fmap Set.fromList . traverse parseSignature . filter (not . BS.null) . BS.split space
    space = 0x20

-- | The valid paths that reference a path, as full path text, sorted: a
-- path that references itself is among its own referrers, as upstream
-- lists it.
queryReferrers :: StoreDB -> StorePath -> IO [Text]
queryReferrers db sp = do
  let pathText = T.pack (storePathToFilePath (sdbDir db) sp)
  rows <-
    query
      (sdbConn db)
      "SELECT vp.path FROM Refs r \
      \JOIN ValidPaths vp ON r.referrer = vp.id \
      \WHERE r.reference = (SELECT id FROM ValidPaths WHERE path = ?) \
      \ORDER BY vp.path"
      (Only pathText) ::
      IO [Only Text]
  pure [p | Only p <- rows]

-- | The valid derivations with an output at a path, as full path text,
-- sorted: upstream's @queryValidDerivers@, which reads them from
-- DerivationOutputs.  The path need not be valid itself.
queryValidDerivers :: StoreDB -> StorePath -> IO [Text]
queryValidDerivers db sp = do
  let pathText = T.pack (storePathToFilePath (sdbDir db) sp)
  rows <-
    query
      (sdbConn db)
      "SELECT DISTINCT vp.path FROM DerivationOutputs d \
      \JOIN ValidPaths vp ON d.drv = vp.id \
      \WHERE d.path = ? \
      \ORDER BY vp.path"
      (Only pathText) ::
      IO [Only Text]
  pure [p | Only p <- rows]

-- | The valid path whose hash part is the one given, as full path text,
-- or why the hash part is refused: upstream's @queryPathFromHashPart@,
-- which takes the first valid path at or after the store directory and
-- the hash part and answers it when it begins with them.  A hash part
-- that is not a store path hash's length is refused in upstream's words.
queryPathFromHashPart :: StoreDB -> Text -> IO (Either Text (Maybe Text))
queryPathFromHashPart db hashPart
  | T.length hashPart /= storePathHashLen = pure (Left "invalid hash part")
  | otherwise = do
      rows <- query (sdbConn db) "SELECT path FROM ValidPaths WHERE path >= ? ORDER BY path LIMIT 1" (Only prefix) :: IO [Only Text]
      pure
        ( Right
            ( case rows of
                (Only found : _) | prefix `T.isPrefixOf` found -> Just found
                _ -> Nothing
            )
        )
  where
    prefix = T.pack (unStoreDir (sdbDir db) </> T.unpack hashPart)
