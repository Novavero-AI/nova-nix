-- | The walk of a tree a build controls, which never follows a link.
--
-- A walk the service makes over a tree a build account wrote, to remove
-- it, to make it canonical or to read who owns it, must not be led out of
-- the tree by a link the build planted in it.  The walk here is the same
-- one for each of them: a node is a file, a directory or a link, a link
-- is a node of its own that is never entered, and what a walk reads of the
-- tree it reads through the operations it is given, a t'TreeOps', which on
-- Windows are those of an open node's handle (@Nix.Store.NodeTree@) and in
-- a test those of a model.  The module is built on every platform so that
-- the walk is tested everywhere.
module Nix.Store.TreeWalk
  ( -- * What a node is
    TreeKind (..),
    kindOfAttributes,
    attributeDirectory,
    attributeReparsePoint,
    Facts (..),
    Entry (..),
    posixSemanticsUnsupported,

    -- * What a removal frees
    freesBytes,

    -- * A node another process holds open
    heldNodeWaitSeconds,
    heldOpenError,
    isHeldOpenError,
    heldOpenStatus,
    heldOpenOfStatus,

    -- * The walk
    TreeOps (..),
    Order (..),
    walkTree,
  )
where

import Data.Bits ((.&.))
import Data.Word (Word32)
import GHC.IO.Exception (IOErrorType (TimeExpired), IOException (..))

-- | What a node is to a walk.
data TreeKind
  = -- | A regular file, which has nothing below it.
    TreeFile
  | -- | A directory, whose entries the walk visits.
    TreeDirectory
  | -- | A symbolic link, a junction, a mount point or any other reparse
    -- point: a node of its own, which the walk never enters, since what it
    -- leads to is not the tree's.
    TreeLink
  deriving (Eq, Show)

-- | What a node is, from its Windows file attributes.  A reparse point is
-- a link first, whether or not it is also marked a directory, as the
-- link to a directory is: a directory link is never entered.
kindOfAttributes :: Word32 -> TreeKind
kindOfAttributes attributes
  | attributes .&. attributeReparsePoint /= 0 = TreeLink
  | attributes .&. attributeDirectory /= 0 = TreeDirectory
  | otherwise = TreeFile

-- | @FILE_ATTRIBUTE_DIRECTORY@ and @FILE_ATTRIBUTE_REPARSE_POINT@
-- (winnt.h).
attributeDirectory, attributeReparsePoint :: Word32
attributeDirectory = 0x10
attributeReparsePoint = 0x400

-- | Whether a deletion or a rename of a node that the system answered with
-- this Win32 error is to be made again with the plain operation: a volume
-- or a system that lacks the POSIX form of either, as FAT32, exFAT and SMB
-- shares do, says @ERROR_NOT_SUPPORTED@, @ERROR_INVALID_FUNCTION@ or
-- @ERROR_INVALID_PARAMETER@.  Any other answer, a refusal of access
-- included, is the node's own and is not worked around.
posixSemanticsUnsupported :: Word32 -> Bool
posixSemanticsUnsupported code = code `elem` [errorNotSupported, errorInvalidFunction, errorInvalidParameter]

-- | @ERROR_INVALID_FUNCTION@, @ERROR_NOT_SUPPORTED@ and
-- @ERROR_INVALID_PARAMETER@ (winerror.h).
errorInvalidFunction, errorNotSupported, errorInvalidParameter :: Word32
errorInvalidFunction = 1
errorNotSupported = 50
errorInvalidParameter = 87

-- | The most seconds each system call on a node that can wait for another
-- process waits for it: a deletion, a rename, a read, a write, the removal
-- of a stream or the setting of a security descriptor can wait for the
-- process that holds an oplock on the node to acknowledge the break, and the
-- system sets no limit to that wait, so a process that never acknowledges
-- would hold the caller up for good.  Which of these calls wait depends on
-- the oplock's level and on the call, so each is bounded whether or not it
-- is known to wait.  The limit is the time a Windows file server gives a
-- client to acknowledge an oplock break by default (the server's
-- @OplockBreakWait@), so a holder that answers a break within what Windows
-- itself allows on a file server is not cut off.
--
-- The limit is a call's and not an operation's: a removal of a tree gives
-- each of its nodes this long, and a read or a write gives each of its
-- chunks this long.  A call that has not ended by then is cancelled, and
-- fails as held where it failed; one that completes in spite of the cancel
-- is a success.  A call cut off may have changed the node in part: a write
-- leaves the bytes of the chunks before it.
heldNodeWaitSeconds :: Int
heldNodeWaitSeconds = 35

-- | The failure of a call on the node at the path, which another process
-- holds open and did not let go of within 'heldNodeWaitSeconds'.  It is an
-- 'IOException' that names the node, and 'isHeldOpenError' tells it from
-- every other.
heldOpenError :: FilePath -> IOException
heldOpenError path =
  IOError
    { ioe_handle = Nothing,
      ioe_type = TimeExpired,
      ioe_location = "",
      ioe_description = heldOpenDescription,
      ioe_errno = Nothing,
      ioe_filename = Just path
    }

-- | Whether the failure is 'heldOpenError'.
isHeldOpenError :: IOException -> Bool
isHeldOpenError failure = ioe_type failure == TimeExpired && ioe_description failure == heldOpenDescription

-- | What 'heldOpenError' says of the node.
heldOpenDescription :: String
heldOpenDescription = "another process holds it open and did not let go"

-- | The status the C layer answers for a call on a node that it cancelled
-- for waiting longer than 'heldNodeWaitSeconds' (@NN_NODE_HELD@ in
-- @cbits\/nn_status.h@, which a test reads and a Windows service check
-- agrees with).  It is a code of the range an application owns, which no
-- Windows error uses, and is distinct from every other status the C layer
-- answers of its own, so it is never taken for an error the system gave or
-- for another status.
heldOpenStatus :: Word32
heldOpenStatus = 0x20000007

-- | The failure a status of a call on the node at the path stands for
-- where it is 'heldOpenStatus', which is 'heldOpenError'; 'Nothing' for any
-- other, a cancellation the system reports (@ERROR_OPERATION_ABORTED@
-- included) among them, which the caller reports as the system's error.
heldOpenOfStatus :: FilePath -> Word32 -> Maybe IOException
heldOpenOfStatus path code
  | code == heldOpenStatus = Just (heldOpenError path)
  | otherwise = Nothing

-- | What a walk reads of a node it has open: what it is, and the number
-- of names the file has, which is more than one for a file with a hard
-- link.
data Facts = Facts
  { factKind :: !TreeKind,
    factNames :: !Word32
  }
  deriving (Eq, Show)

-- | Whether removing one name of a file, given the number of names it has
-- just before, counts its bytes as freed, as upstream's deletion counts
-- them: a file with one name is freed, and one with two is taken to be,
-- since a file the store optimised has its other name in the links
-- directory, which the collection then removes ("Nix.Store.Optimise").
-- Any other number counts nothing: a file with more names keeps its bytes
-- for the others.
freesBytes :: (Integral a) => a -> Bool
freesBytes names = names == 1 || names == 2

-- | An entry a directory lists: its name, and whether the listing says it
-- is a directory to list, which an open of it asks the right to list for.
-- What the node is is read from the node once it is open, not from this.
data Entry = Entry
  { entryName :: !FilePath,
    entryListable :: !Bool
  }
  deriving (Eq, Show)

-- | What a walk asks of the tree it walks, for nodes of the type @n@ in
-- the monad @m@, and what an action that stops the walk answers, @r@.
data TreeOps m n r = TreeOps
  { -- | What an open node is.
    opsFacts :: n -> m Facts,
    -- | The entries of an open directory.
    opsEntries :: n -> m [Entry],
    -- | Open an entry of an open directory by its name, run the walk of it
    -- on the node, and close the node.  An entry that is gone since it was
    -- listed is passed over, and the walk of the others goes on; any
    -- other refusal ends the walk.
    opsEnter :: n -> Entry -> (n -> m (Maybe r)) -> m (Maybe r)
  }

-- | Whether the walk acts on a directory before its entries or after.
data Order
  = -- | A directory is acted on after every entry of it, as removing a
    -- tree needs, and as a directory's own time is set once what is in it
    -- is done.
    EntriesFirst
  | -- | A directory is acted on before its entries, as checking and
    -- canonicalizing a tree do, so that a check reports a directory that
    -- is wrong before anything inside it.
    NodeFirst
  deriving (Eq, Show)

-- | Walk the tree from the open node given, in the order given, acting on
-- every node once, and on a link without entering it.  An action that
-- answers a result stops the walk with it, so the first thing a walk finds
-- is the first in the order of the walk; the walk of a tree in which no
-- action does answers nothing.
walkTree :: (Monad m) => TreeOps m n r -> Order -> (Facts -> n -> m (Maybe r)) -> n -> m (Maybe r)
walkTree ops order act = visit
  where
    visit node = do
      facts <- opsFacts ops node
      case (factKind facts, order) of
        (TreeDirectory, EntriesFirst) -> inside node `orElse` act facts node
        (TreeDirectory, NodeFirst) -> act facts node `orElse` inside node
        _ -> act facts node
    inside node = opsEntries ops node >>= firstOf node
    firstOf _ [] = pure Nothing
    firstOf node (entry : rest) = opsEnter ops node entry visit `orElse` firstOf node rest

-- | The first action's answer, or where it answers nothing, the second's.
orElse :: (Monad m) => m (Maybe a) -> m (Maybe a) -> m (Maybe a)
orElse first second = first >>= maybe second (pure . Just)
