-- | A tree of a test's own that stands for a machine, for the tests of
-- @daemon install@ and @daemon uninstall@, on POSIX.
module Test.DaemonTree
  ( onFolder,
    writeNode,
    otherGroup,
    placesIn,
    noAccounts,
    nodeAt,
  )
where

import Control.Exception (bracket)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Text as T
import Data.Word (Word32)
import Nix.Cli.Daemon.Posix (Accounts (..), Places (..))
import Nix.Cli.Daemon.Posix.Linux (linuxHost)
import Nix.Cli.Daemon.Posix.Plan (Account (..), Convention (..), Group (..), Owner (..), buildUserId, buildUserNote, linuxConvention)
import Nix.Store.Tree (removeTree)
import qualified System.Directory as Dir
import System.FilePath (takeDirectory, (</>))
import qualified System.Posix.Files as Posix
import qualified System.Posix.Temp as Temp
import qualified System.Posix.User as User

onFolder :: (FilePath -> IO a) -> IO a
onFolder = bracket (Temp.mkdtemp "/tmp/nova-handback-" >>= Dir.canonicalizePath) removeTree

writeNode :: FilePath -> Word32 -> IO ()
writeNode path mode = do
  Dir.createDirectoryIfMissing True (takeDirectory path)
  BS.writeFile path "x"
  Posix.setFileMode path (fromIntegral mode)

-- | A group of the test user's other than the one its files get, so that
-- giving the store away changes each node, where the user has one.
otherGroup :: IO Word32
otherGroup = do
  own <- User.getEffectiveGroupID
  groups <- User.getGroups
  pure (fromIntegral (case filter (/= own) groups of group : _ -> group; [] -> own))

-- | The places on a machine with none of an install's accounts.
noAccounts :: Places -> Places
noAccounts places = places {placeAccounts = (placeAccounts places) {accountNamed = \_ -> pure Nothing, groupNamed = \_ -> pure Nothing}}

-- | The places of a folder, and the programs run there, the last last.
-- @userdel@ and @groupdel@ take from the accounts as they would.
placesIn :: FilePath -> IO (Places, IO [(String, [String])])
placesIn base = do
  user <- fromIntegral <$> User.getEffectiveUserID
  own <- fromIntegral <$> User.getEffectiveGroupID
  given <- otherGroup
  ran <- newIORef []
  let was program arguments = elem (program, arguments) <$> readIORef ran
      accounts =
        Accounts
          { accountNamed = \name -> do
              gone <- was "userdel" [T.unpack name]
              pure (if name == "nixbld1" && not gone then Just (Account (buildUserId linuxConvention 1) (conventionGroupId linuxConvention) (buildUserNote 1)) else Nothing),
            nameOfId = \_ -> pure Nothing,
            ownerOfId = \asked -> pure (if asked == user then Just (Owner user given) else Nothing),
            groupNamed = \_ -> do
              gone <- was "groupdel" ["nixbld"]
              pure (if gone then Nothing else Just (Group 30000 ["nixbld1"] ["nixbld1"])),
            groupNameOfId = \_ -> pure Nothing,
            privateGroupOf = \_ -> pure Nothing
          }
  pure
    ( Places
        { placeNix = base </> "nix",
          placeUnit = base </> "unit",
          placeSystemd = base,
          placeStartup = [base </> "bashrc"],
          placeRootUser = user,
          placeRootGroup = own,
          placeAccounts = accounts,
          placeRoot = base,
          placePrograms = [base </> "programs"],
          placeMounts = pure [],
          placeHost = linuxHost,
          placeUserOf = fromIntegral . Posix.fileOwner,
          placeRun = \program arguments -> do
            modifyIORef' ran (<> [(program, arguments)])
            -- The service is neither running nor failed.
            pure (if take 1 arguments `elem` [["is-active"], ["is-failed"]] then Left "no" else Right "")
        },
      readIORef ran
    )

-- | A node's mode and group, a link as itself.
nodeAt :: FilePath -> IO (Word32, Word32)
nodeAt path = do
  status <- Posix.getSymbolicLinkStatus path
  pure (fromIntegral (Posix.fileMode status) `mod` 0o10000, fromIntegral (Posix.fileGroup status))
