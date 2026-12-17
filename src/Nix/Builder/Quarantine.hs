-- | The build slots a build set aside.
--
-- A slot whose account had a process running when no build of it was, which
-- the sandbox helper says, is set aside: the service writes the file
-- @SID.quarantine@ in the user pool ("Nix.Builder.BuildUser"), beside the
-- lock files, and the pool passes over the slot from then on, so that no
-- later build runs as an account that has a process outside a build.  That
-- is a process found before a build, or after it once the build's job held
-- none, which was started outside the job, one the helper cannot end, a
-- sweep that outlasts its wait, and, after a build, a listing of the
-- processes that cannot be made.  So is a slot whose build directory could
-- not be removed, because a process holds a node of it open and did not let
-- go.  A listing that cannot be made before a build says nothing of the
-- slot: the build fails and the slot stays, since a cause that fails the
-- listing for one slot fails it for every slot, and each would be set aside
-- in turn.  A build refused before its builder started is given the next
-- free slot.  The file's text says why.  While every slot is set aside a
-- build fails with a message that says so, and does not wait.  A process
-- the sweep cannot open is not one it can tell is the account's, and so is
-- not one a slot is set aside for.  The install gives the slots back
-- ('giveSlotsBack'), and so does removing a file by hand.
--
-- A slot is also set aside for its logon sessions
-- ("Nix.Builder.LogonSession"): when, once a build ended and its own session
-- is gone, the account is logged on once more and has a session besides that
-- logon's, which says that a process the build started in a logon of its own,
-- or a copy of a token, outlived the build; and when the account has a
-- session besides the one it was just logged on for, before a build started
-- in it, which says that a process outlived an earlier build or a restart of
-- the service, and the build goes on to the next free slot.  A build's own
-- session still listed some seconds after it ended fails the build and
-- leaves the slot in the pool, for the second of these checks to settle in
-- the next build that takes it.  The sessions are
-- asked about on every path a build can end by, a build that threw or was
-- stopped included, and a build that fails for them fails before anything it
-- wrote is registered, so the access a lingering process kept is not the
-- access to a registered output.
--
-- Setting a slot aside is the check that finds what a build left, and not
-- what keeps a build from leaving anything.  A build's processes can start
-- a process as their account outside the build's job through a service that
-- starts processes for a client, and the slot's token and the machine's
-- settings stop some such routes and not all.  A slot's token is at the Low
-- integrity level, which WMI, the Secondary Logon service and a Task
-- Scheduler task of the account's own principal each refuse, and which
-- cannot write the store or open the service's processes for more than
-- reading.  The install denies the build accounts' group the right to log
-- on as a service and the launch and access rights of COM
-- ("Nix.Daemon.ComLimit"), which refuse the group's accounts WMI whatever
-- their integrity level.  No check tries BITS.  A raw RPC call to a
-- launcher none of these refuses is not stopped, and what it starts is
-- found by the check.  A user allowed to build who finds a route that
-- stays open can set every slot aside, and builds then fail until the
-- slots are given back.  When the file that sets a slot aside cannot be
-- written, the slot stays in the pool, the build's refusal is returned as
-- it is and the reason the file could not be written is logged.
--
-- The module is built on every platform so that the names and the removal
-- are tested everywhere; only Windows has slots to set aside.
module Nix.Builder.Quarantine
  ( quarantineFileName,
    slotSetAside,
    setSlotAside,
    giveSlotsBack,
    allSetAsideMessage,
  )
where

import Control.Exception (IOException, displayException, try)
import Control.Monad (when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.List (isSuffixOf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Store.Access (Sid, sidText)
import Nix.Store.Symlink (WalkNode (..), classifyWalkNode)
import Nix.Store.Tree (removeTree, writeNewFile)
import qualified System.Directory as Dir
import System.FilePath ((</>))
import System.IO.Error (isAlreadyExistsError)

-- | The name of the file in the pool that sets a slot aside, given its
-- account's SID: the name of the slot's lock file and 'quarantineSuffix'.
quarantineFileName :: Sid -> FilePath
quarantineFileName sid = T.unpack (sidText sid) <> quarantineSuffix

-- | What ends the name of a file that sets a slot aside.
quarantineSuffix :: String
quarantineSuffix = ".quarantine"

-- | Whether the slot of the account with the SID given is set aside in the
-- pool's directory given.  A link in the file's place counts as the file,
-- whether or not it leads anywhere: the name is read as the node it is.
slotSetAside :: FilePath -> Sid -> IO Bool
slotSetAside pool sid = (/= WalkAbsent) <$> classifyWalkNode (pool </> quarantineFileName sid)

-- | Set a slot aside in the pool's directory, given its account's SID and
-- the reason, which the file keeps: the file is made new, and one already
-- there, which the slot is already set aside by, is left.  'Left' is why
-- the file could not be written, which leaves the slot in the pool.
setSlotAside :: FilePath -> Sid -> Text -> IO (Either Text ())
setSlotAside pool sid reason = do
  written <- try (writeNewFile (pool </> quarantineFileName sid) (TE.encodeUtf8 reason))
  pure $ case written of
    Right () -> Right ()
    Left problem
      | isAlreadyExistsError problem -> Right ()
      | otherwise -> Left ("setting the build account " <> sidText sid <> " aside: " <> T.strip (T.pack (displayException problem)))

-- | Give back every slot set aside in a pool's directory, as the install
-- does, so that the accounts are taken again once whoever runs the machine
-- has looked at what their builds left.  A pool that does not exist has
-- none.  'Left' is why a file could not be removed.
giveSlotsBack :: FilePath -> IO (Either Text ())
giveSlotsBack pool = do
  cleared <- try (Dir.doesDirectoryExist pool >>= \present -> when present (clearAll pool))
  pure (first (\problem -> "giving back the build accounts set aside in \"" <> T.pack pool <> "\": " <> T.strip (T.pack (displayException (problem :: IOException)))) cleared)
  where
    clearAll directory = do
      names <- Dir.listDirectory directory
      for_ (filter (quarantineSuffix `isSuffixOf`) names) (removeTree . (directory </>))

-- | Why there is no slot to take where every one is set aside, given the
-- build users' group and the pool's directory.
allSetAsideMessage :: ByteString -> FilePath -> Text
allSetAsideMessage group pool = "every build account in the group '" <> TE.decodeUtf8Lenient group <> "' is set aside, because processes of each ran outside a build; 'nova-nix daemon install' gives the accounts back, as does removing the files ending in '" <> T.pack quarantineSuffix <> "' in \"" <> T.pack pool <> "\""
