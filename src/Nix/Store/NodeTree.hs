-- | Trees a build account wrote, walked and changed through the handles of
-- their nodes on Windows, so that a link the build planted in one leads the
-- service nowhere.
--
-- A walk opens its root once, by path, as the node it is (a link there is
-- opened as the link), and every node below it by its name relative to the
-- handle of the directory that lists it: no path is ever resolved past the
-- root, so a directory swapped for a junction after it was listed is
-- either the node that was opened and never entered, or a refusal.  What a
-- walk does to a node it does through the node's handle: it reads the node,
-- sets its attributes, security and time, rewrites a file's bytes, renames
-- an entry within its directory, or deletes it, always as the node
-- itself ("Nix.Store.TreeWalk" says how links are treated).  A node is
-- opened for exactly the access its walk needs, with the rights to wait on
-- its handle and to read its attributes added ('walkNodeTree'), which a
-- directory's listing and the walk's look at every node need: an open by
-- name adds neither as @CreateFileW@ does.
--
-- What a walk does to a node can wait for another process that holds an
-- oplock on it to acknowledge the break, and each such call is given up on
-- after 'Nix.Store.TreeWalk.heldNodeWaitSeconds' ("Nix.Store.Node" says
-- how): the walk then fails naming the node, and what it has not yet
-- reached is as it was.  The limit is a call's, so a walk of many nodes may
-- wait that long on each node that is held.
--
-- A walk's root is opened by its path, and what that path leads through
-- on the way to the root is resolved as any path is: its ancestors are
-- followed, links among them.  A root must therefore be a path under a
-- directory the service controls, whose ancestors no build account can
-- replace with a link; nothing below the root is resolved by path at all.
--
-- Windows only: the module is built on Windows alone.
module Nix.Store.NodeTree
  ( -- * Walking
    Held (..),
    Refused (..),
    walkNodeTree,
    walkNodeTreeFrom,
    maximumWalkDepth,

    -- * Reading a tree
    foreignToService,
    nodeThere,
    ownedNodeTree,
    keepsNodeFile,

    -- * Copying a tree
    CopiedLink (..),
    copyNodeTree,
    validNodeFor,

    -- * Changing a tree
    removeNodeTree,
    removeNodeTreeCounting,
    moveNodeTree,
    moveNodeTreeIf,
    stripNodeExtras,
    writeNodeFile,
    withStagedNodeFile,
    rewriteNodeTree,
    rewriteNodeFile,
  )
where

import Control.Exception (IOException, bracket, bracket_, mask, onException, throwIO, try)
import Control.Monad (join, unless, void, when)
import Data.Bits ((.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (for_, traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Word (Word32, Word64)
import Foreign.Ptr (nullPtr)
import Nix.Store.Access (DirSecurity, Distrust, ValidNode (..), canonicalNodeJudge, distrustWhy, errorFileNotFound, errorPathNotFound, ownedNodeJudge, parseSecurityDescriptor)
import Nix.Store.ExecBit (execStreamContent, execStreamName)
import Nix.Store.Node
  ( Child (..),
    KeptStream (..),
    Node,
    NodeInfo (..),
    ReadOnlyAttribute (..),
    accessDelete,
    accessListDirectory,
    accessReadAttributes,
    accessReadControl,
    accessReadData,
    accessSynchronize,
    accessWriteAttributes,
    accessWriteData,
    closeNode,
    copyNodeData,
    deleteNode,
    errorAccessDenied,
    errorAlreadyExists,
    failNode,
    nodeBytes,
    nodeCaseSensitivity,
    nodeChildren,
    nodeHasStream,
    nodeInfo,
    nodeLinkTarget,
    nodeMakeStream,
    nodeSecurity,
    nodeSize,
    openNodeAs,
    renameNode,
    setNodeCaseSensitivity,
    setNodeReadOnly,
    stripNode,
    withCreatedDirectory,
    withCreatedNode,
    withEntryNode,
    withNewFile,
    withNodeAtAs,
    withNodeToMove,
    withReopenedNode,
    writeNodeBytes,
  )
import Nix.Store.Symlink (LinkKind (..))
import Nix.Store.TreeWalk (Entry (..), Facts (..), Order (..), TreeKind (..), TreeOps (..), attributeDirectory, freesBytes, kindOfAttributes, walkTree)
import Numeric (showHex)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Error (doesNotExistErrorType, ioeSetErrorString, isDoesNotExistError, isPermissionError, mkIOError, permissionErrorType)
import System.Random (randomIO)

-- | An open node of a walk, with the path it is named by in a failure and
-- how many directories lie between it and the walk's root.
data Held = Held
  { heldPath :: !FilePath,
    heldNode :: !Node,
    heldDepth :: !Int
  }

-- | How many directories deep a walk goes before it fails.  A path the
-- system accepts is at most 'maximumPathUnits' UTF-16 units, and each
-- directory in it takes at least a name of one unit and a separator, so no
-- tree the service names by a path is deeper than half that.  A build can
-- make a deeper one through relative opens, where a walk would hold a
-- handle for every level of it.
maximumWalkDepth :: Int
maximumWalkDepth = maximumPathUnits `div` 2

-- | The most UTF-16 units an extended-length path holds (@\\?\@ paths,
-- as the system's path length limit gives).
maximumPathUnits :: Int
maximumPathUnits = 32767

-- | The errors opening an entry by its name answers when it is no longer
-- there.
entryGone :: [Word32]
entryGone = [errorFileNotFound, errorPathNotFound]

-- | What a walk does with an entry the system refuses it access to.
data Refused
  = -- | The walk fails, naming the entry.
    RefusalFails
  | -- | The entry is left as it is and not entered, which is what a walk
    -- that opens up what it can wants of a node an account closed on
    -- purpose.
    RefusalPassedOver
  deriving (Eq, Show)

-- | What a walk asks of the tree, through open nodes, each entry opened
-- for the access given, with the right to list it added where the listing
-- says it is a directory.
nodeOps :: Refused -> Word32 -> TreeOps IO Held r
nodeOps refused access = TreeOps {opsFacts = facts, opsEntries = entries, opsEnter = enter}
  where
    facts (Held path node _) = do
      info <- nodeInfo path node
      pure (Facts (kindOfAttributes (niAttributes info)) (niNames info))
    entries (Held path node _) = map entryOf <$> nodeChildren path node
    entryOf child = Entry (childName child) (kindOfAttributes (childAttributes child) == TreeDirectory)
    enter (Held path node depth) entry action = do
      let name = entryName entry
          child = path </> name
          wanted
            | entryListable entry = access .|. accessListDirectory
            | otherwise = access
      when (depth >= maximumWalkDepth) (ioError (userError (path <> " is nested more deeply than a walk goes")))
      opened <- withEntryNode node name wanted (\entered -> action (Held child entered (depth + 1)))
      case opened of
        Right found -> pure found
        Left failure@(_, code)
          | code `elem` entryGone -> pure Nothing
          | refused == RefusalPassedOver && code == errorAccessDenied -> pure Nothing
          | otherwise -> failNode child failure

-- | Open the root of a walk for the access given, with the right to list it
-- first, which a file whose access list grants the service nothing to read
-- refuses and is opened without.  A root that is not there is no node.
openRoot :: Word32 -> FilePath -> IO (Maybe Node)
openRoot access root = do
  listing <- try (openNodeAs (access .|. accessListDirectory) root)
  case listing of
    Right node -> pure (Just node)
    Left failure
      | isDoesNotExistError failure -> pure Nothing
      | isPermissionError failure -> absentIsNothing (openNodeAs access root)
      | otherwise -> throwIO failure
  where
    absentIsNothing open = do
      opened <- try open
      case opened of
        Right node -> pure (Just node)
        Left failure
          | isDoesNotExistError failure -> pure Nothing
          | otherwise -> throwIO (failure :: IOException)

-- | Walk the tree at the path ("Nix.Store.TreeWalk.walkTree"), every node
-- opened, as itself and by its name below the root, for the access given
-- and the rights to wait on its handle and to read its attributes
-- ('walkRights'), and each acted on through its handle.  An action that
-- answers a result ends the walk with it.  A root that is not there is a
-- walk of nothing.  A node that is opened and then refused fails, naming
-- its path.
walkNodeTree :: Order -> Word32 -> (Facts -> Held -> IO (Maybe r)) -> FilePath -> IO (Maybe r)
walkNodeTree order access act = fmap join . walkNodeTreeFrom RefusalFails order access act

-- | 'walkNodeTree' that says whether the root was there, 'Nothing' for a
-- root that is not, and what is to be done with an entry the system
-- refuses the walk access to ('Refused').
walkNodeTreeFrom :: Refused -> Order -> Word32 -> (Facts -> Held -> IO (Maybe r)) -> FilePath -> IO (Maybe (Maybe r))
walkNodeTreeFrom refused order access act root =
  bracket (openRoot opened root) (traverse_ closeNode) (traverse (\node -> walkTree (nodeOps refused opened) order act (Held root node 0)))
  where
    opened = access .|. walkRights

-- | What a walk opens every node for besides what its action asks: to wait
-- on its handle, which the listing of a directory needs, and to read its
-- attributes, which the walk does to every node to learn what it is
-- ('nodeInfo').
walkRights :: Word32
walkRights = accessSynchronize .|. accessReadAttributes

-- ---------------------------------------------------------------------------
-- Reading a tree
-- ---------------------------------------------------------------------------

-- | Whether anything is at the path, a link there read as the node it is,
-- whether or not it leads anywhere.  A node the service is refused the
-- opening of is there.
nodeThere :: FilePath -> IO Bool
nodeThere path = do
  opened <- try (withNodeAtAs accessReadAttributes path (const (pure ())))
  case opened of
    Right () -> pure True
    Left failure
      | isDoesNotExistError failure -> pure False
      | isPermissionError failure -> pure True
      | otherwise -> throwIO failure

-- | What a check of a node's owner and DACL opens it for: to read both.
ownedAccess :: Word32
ownedAccess = accessReadControl .|. accessReadAttributes

-- | Whether an open node is not one the service can take as its own: the
-- judge ('Nix.Store.Access.ownedNodeJudge') finds its owner or its DACL
-- wrong or cannot read its descriptor, or it is a file with another name,
-- which may be a name of a file that is not the tree's.
foreignToService :: (DirSecurity -> Maybe Distrust) -> Facts -> Held -> IO Bool
foreignToService judge facts (Held path node _) = case (factKind facts, factNames facts) of
  (TreeFile, names) | names > 1 -> pure True
  _ -> do
    descriptor <- nodeSecurity path node
    pure (maybe True (isJust . judge) (parseSecurityDescriptor descriptor))

-- | Whether the service can take every node of the tree at the path as its
-- own ('foreignToService'), each opened as itself by its name below the
-- root, links never followed.  A tree the service cannot read the owner of
-- is not its own.  A path with nothing at it holds no tree to take, so it
-- is not owned either: a caller that goes on to read what is at the path
-- reads only a tree this walk found and judged, which no build account can
-- change from then on, and not one that was made after the walk.
ownedNodeTree :: FilePath -> IO Bool
ownedNodeTree root = do
  judge <- ownedNodeJudge
  let find facts held = (\notOurs -> if notOurs then Just () else Nothing) <$> foreignToService judge facts held
  found <- try (walkNodeTreeFrom RefusalFails NodeFirst ownedAccess find root)
  case found of
    Right (Just fault) -> pure (isNothing fault)
    Right Nothing -> pure False
    Left failure
      | isPermissionError failure -> pure False
      | otherwise -> throwIO failure

-- | Whether the path holds a regular file of exactly the bytes given, not
-- marked executable ('execStreamName'), that the service can take as its own
-- ('foreignToService'), opened as itself, so that a link at the path is no
-- file.  Where the file is another size its bytes are not read.
keepsNodeFile :: FilePath -> ByteString -> IO Bool
keepsNodeFile path bytes = do
  judge <- ownedNodeJudge
  let check facts held@(Held heldAt node _)
        | factKind facts /= TreeFile = pure (Just False)
        | otherwise = do
            notOurs <- foreignToService judge facts held
            size <- nodeSize heldAt node
            if notOurs || size /= fromIntegral (BS.length bytes)
              then pure (Just False)
              else do
                executable <- nodeHasStream heldAt node execStreamName
                if executable then pure (Just False) else Just . (== bytes) <$> nodeBytes heldAt node
  found <- try (walkNodeTree NodeFirst (ownedAccess .|. accessReadData .|. accessSynchronize) check path)
  case found of
    Right verdict -> pure (verdict == Just True)
    Left failure
      | isPermissionError failure -> pure False
      | otherwise -> throwIO failure

-- ---------------------------------------------------------------------------
-- Copying a tree
-- ---------------------------------------------------------------------------

-- | A link in a tree 'copyNodeTree' copied, which the copy leaves for its
-- caller to make: where it lies, as the names from the root of the copy to
-- it (none for the root itself), its kind, which is the link node's own
-- mark of a link to a directory, and where it leads, as the link says it.
data CopiedLink = CopiedLink
  { copiedLinkBelow :: ![FilePath],
    copiedLinkKind :: !LinkKind,
    copiedLinkTarget :: !FilePath
  }
  deriving (Eq, Show)

-- | What a copy opens each node of the tree it reads for: to read a file's
-- data in order and to list a directory, to read its owner and access list,
-- which it judges before it reads anything of the node, with the rights to
-- wait on the handle and to read its attributes ('walkRights'), which the
-- look at every node needs.  A link's target and a file's streams are read
-- through the handle, which asks for nothing more.
copyAccess :: Word32
copyAccess = accessReadData .|. accessReadControl .|. walkRights

-- | Copy the tree at the first path into a new entry called @name@ of the
-- directory at the third path, which is to be a directory the service
-- controls and is opened as itself, and say which links the tree holds.
-- The tree is read the way a walk reads it ('walkNodeTree'): its root is
-- opened once, as the node it is and never followed, and every node below
-- it by its name relative to the handle of the directory that lists it, as
-- the node it is and never followed, so what a node is, a file, a directory
-- or a link, is read from the node that was opened and not from a name that
-- something else may have changed since.  Nothing is read by a path past
-- the root, which is how a build account that holds a node of the tree open
-- cannot lead the copy anywhere else by making a junction of a directory or
-- by putting one where a directory was.
--
-- Each node is judged through the handle it is read through, before
-- anything of it is read: the service must own it, and its access list must
-- be the protected one @Nix.Store.Metadata.canonicalizeOutput@ gives every
-- node of an output ('canonicalNodeJudge'), which a node made since by a
-- process that held a node open from the build does not have: the owner of
-- a node made in a directory a build account may create in is that account,
-- and a list that an account with the right to change one rewrote is not
-- the valid path's.  A node that is not as it was left fails the copy,
-- naming it.  No file is refused for having another name: a file of the
-- output may have more than one, and the copy writes each name as a file of
-- its own, as an archive of it does.
--
-- A directory is made in the copy with the case sensitivity of the one it
-- copies, which is a flag of each NTFS directory that a build may have set,
-- and a file is made there with the bytes of the file read through its own
-- handle and its executable mark, the stream 'execStreamName', if the file
-- has one.  Every node of the copy is made relative to the handle of the
-- directory it is made in, with the access list that directory passes down,
-- so that no node of the copy is given to anyone the directory it was made
-- in does not give it to.  A link is not made: its target is read through
-- its handle, and it is answered with its kind, a link to a directory or to
-- a file as the link node's own attributes say, for the caller to make once
-- the tree lies where it stays.  A root that is a link is no entry of the
-- directory, and is answered as the link with no names below the root.  Of
-- a tree with a link made of another kind of reparse point, which leads
-- nowhere, the copy fails naming the node.  A file or a directory that is
-- not there once it has been listed is passed over, as a walk passes it
-- over; any other failure fails the copy, naming the node, and what was
-- copied stays for the caller to remove.
copyNodeTree :: FilePath -> FilePath -> FilePath -> IO [CopiedLink]
copyNodeTree source directory name = do
  judge <- canonicalNodeJudge
  bracket (openRoot copyAccess source) (traverse_ closeNode) $
    maybe (ioError (mkIOError doesNotExistErrorType "copying a tree" Nothing (Just source))) $ \root ->
      withNodeAtAs accessReadAttributes directory $ \into ->
        copyEntry judge (nodeOps RefusalFails copyAccess) (Destination directory into) [] name (Held source root 0)

-- | The directory of a copy that a node is made in, as the path it is named
-- by in a failure and the open node.
data Destination = Destination !FilePath !Node

-- | The kind of descriptor a node of an output is given when it is made
-- canonical: a directory's, which passes its entries down, and a file's or
-- a link's, which do not.
validNodeFor :: TreeKind -> ValidNode
validNodeFor kind = case kind of
  TreeDirectory -> ValidDirectory
  TreeFile -> ValidLeaf
  TreeLink -> ValidLeaf

-- | Fail, naming the node, unless the node held is as it was left when it
-- was made canonical, by the judge given ('canonicalNodeJudge'): its owner
-- and access list are read through its handle.
requireCanonical :: (ValidNode -> ByteString -> Maybe Distrust) -> Facts -> Held -> IO ()
requireCanonical judge facts (Held path node _) = do
  descriptor <- nodeSecurity path node
  for_ (judge (validNodeFor (factKind facts)) descriptor) $ \reason ->
    ioError (ioeSetErrorString (mkIOError permissionErrorType "copying a tree" Nothing (Just path)) (distrustWhy "the service" reason <> ", so it is not as the build left it"))

-- | Copy the node held, which is an entry called @name@ of its directory
-- of the source, into the destination, the names from the root to it given
-- last first, after it is judged ('requireCanonical').
copyEntry :: (ValidNode -> ByteString -> Maybe Distrust) -> TreeOps IO Held [CopiedLink] -> Destination -> [FilePath] -> FilePath -> Held -> IO [CopiedLink]
copyEntry judge ops destination@(Destination intoPath into) namesBack name held = do
  facts <- opsFacts ops held
  requireCanonical judge facts held
  case factKind facts of
    TreeLink -> do
      info <- nodeInfo (heldPath held) (heldNode held)
      target <- nodeLinkTarget (heldPath held) (heldNode held)
      pure [CopiedLink (reverse namesBack) (linkKindOf (niAttributes info)) target]
    TreeFile -> [] <$ copyFile destination name held
    TreeDirectory -> do
      made <- withCreatedDirectory into name nullPtr (accessReadAttributes .|. accessWriteAttributes) $ \directory -> do
        carryCaseSensitivity held madePath directory
        entries <- opsEntries ops held
        concat <$> traverse (copyChild (Destination madePath directory)) entries
      either (failNode madePath) pure made
  where
    madePath = intoPath </> name
    copyChild inside entry =
      fromMaybe [] <$> opsEnter ops held entry (fmap Just . copyEntry judge ops inside (entryName entry : namesBack) (entryName entry))

-- | The kind a copy of a link is made of, from the attributes of the link
-- node: a link to a directory carries the directory attribute, which is what
-- the system made it a link to a directory by.  The target is never looked
-- at.
linkKindOf :: Word32 -> LinkKind
linkKindOf attributes
  | attributes .&. attributeDirectory /= 0 = DirectoryLink
  | otherwise = FileLink

-- | Give the directory just made in the copy the case sensitivity of the
-- directory held, read through its handle, so that the names it holds that
-- differ in case only can be made in the copy as they are in the source.
-- The flag is set on an empty directory, which the new one is.
carryCaseSensitivity :: Held -> FilePath -> Node -> IO ()
carryCaseSensitivity (Held path node _) madePath directory = do
  wanted <- nodeCaseSensitivity path node
  made <- nodeCaseSensitivity madePath directory
  when (made /= wanted) (setNodeCaseSensitivity madePath directory wanted)

-- | Make the file held in the destination, called @name@ there, holding the
-- bytes it holds and the executable mark it has.
copyFile :: Destination -> FilePath -> Held -> IO ()
copyFile (Destination intoPath into) name (Held path node _) = do
  executable <- nodeHasStream path node execStreamName
  withNewFile intoPath into name nullPtr (accessWriteData .|. accessSynchronize) $ \file -> do
    copyNodeData path node file
    when executable (nodeMakeStream (intoPath </> name) file (KeptStream execStreamName execStreamContent))

-- ---------------------------------------------------------------------------
-- Changing a tree
-- ---------------------------------------------------------------------------

-- | Remove the tree at the path, nothing if it is not there: every node
-- below the root, then the root, each deleted as the node it is.  A link,
-- of any kind, is deleted as itself and never entered, so what it leads to
-- stays as it was; a read-only node is deleted as it is.  A node that
-- cannot be deleted fails the removal, naming it, and so does one that
-- another process holds open and does not let go of, which is left in
-- place.  Each node is opened for the right to delete it
-- and to read its attributes, which a walk's look at it needs, and for the
-- rights the plain deletion needs only where a volume asks for it
-- ('deleteNode').
removeNodeTree :: FilePath -> IO ()
removeNodeTree = void . walkNodeTree EntriesFirst removalAccess remove
  where
    remove _ (Held path node _) = (Nothing :: Maybe ()) <$ deleteNode path node

-- | What a removal opens each node for: to delete it, and to read its
-- attributes, as every walk does ('walkRights') and as the size of a file
-- counted before it is deleted needs.
removalAccess :: Word32
removalAccess = accessDelete .|. accessReadAttributes

-- | 'removeNodeTree', answering the bytes of the files it removed: each
-- file's size, read through its handle before it is deleted, counted for a
-- name it is removed by where the file then has a number of names
-- 'Nix.Store.TreeWalk.freesBytes' counts, so a file another path shares
-- counts for nothing.  A link counts for nothing, since its size is not
-- read from its handle.  A tree that is not there is 0 bytes.
removeNodeTreeCounting :: FilePath -> IO Integer
removeNodeTreeCounting root = do
  -- The sum is kept in a cell the walk's action adds to, which only this
  -- call reads and one thread writes: the walk answers a result only to
  -- stop, and no result stops this one.
  total <- newIORef 0
  let remove facts (Held path node _) = do
        size <- if factKind facts == TreeFile && freesBytes (factNames facts) then nodeSize path node else pure 0
        deleteNode path node
        modifyIORef' total (+ toInteger size)
        pure (Nothing :: Maybe ())
  void (walkNodeTree EntriesFirst removalAccess remove root)
  readIORef total

-- | Move the tree at the path to the entry called @name@ of the directory
-- at the second path, which is on its volume, by one rename of the tree's
-- root through the handles of the root and of the directory, each opened as
-- itself, so a link at the root is moved as the link and nothing below the
-- root is opened.  An entry of that name is never merged into the tree: a
-- file moved over a file and a directory over an empty directory replace
-- it, and a directory moved over a file, or any tree over a directory with
-- an entry, fails.  The rename waits for the holder of an oplock on any
-- node of the tree, at most 'Nix.Store.TreeWalk.heldNodeWaitSeconds', where
-- the root's own access list lets the caller open it for synchronous I/O; a
-- root whose list grants the caller nothing is moved through its
-- directory's right to delete what it holds ('withNodeToMove').
moveNodeTree :: FilePath -> FilePath -> FilePath -> IO ()
moveNodeTree = moveNodeTreeIf (pure True)

-- | 'moveNodeTree' where the check given holds, which runs just before the
-- rename, while the root is held open to be renamed through its handle.
-- Where it does not hold the tree stays where it is.
moveNodeTreeIf :: IO Bool -> FilePath -> FilePath -> FilePath -> IO ()
moveNodeTreeIf check path directory name =
  withNodeToMove path $ \node ->
    withNodeAtAs accessReadAttributes directory $ \parent -> do
      moves <- check
      when moves (renameNode path node parent name)

-- | Take from an open node what a store node is without: every extended
-- attribute, and every named stream of data but, on a regular file, the
-- one that marks it executable ('execStreamName'), which is the file's
-- mode where Windows has none and which is made to hold the bytes
-- 'execStreamContent' says, so that nothing a build wrote to it stays.  A
-- file that is read-only is made writable for the removal and put back as
-- it was, whatever the removal does.  The node is opened with the rights
-- to read and write its attributes and its extended attributes.
stripNodeExtras :: Facts -> Held -> IO ()
stripNodeExtras facts (Held path node _) = case factKind facts of
  TreeFile -> do
    info <- nodeInfo path node
    let readOnly = niAttributes info .&. attributeReadOnly /= 0
    bracket_
      (when readOnly (setNodeReadOnly path node ClearReadOnly))
      (when readOnly (setNodeReadOnly path node SetReadOnly))
      (stripNode path node (Just (KeptStream execStreamName execStreamContent)))
  _ -> stripNode path node Nothing

-- | Make the file at the path hold the bytes given, made new in its
-- directory, which is opened as itself and must be a directory that is no
-- link: a name that is taken, by a link a build planted among them, fails,
-- and nothing is written through it.  The file takes the access its
-- directory passes down.
writeNodeFile :: FilePath -> ByteString -> IO ()
writeNodeFile path bytes = withNodeAtAs accessReadAttributes directory $ \node -> do
  info <- nodeInfo directory node
  case kindOfAttributes (niAttributes info) of
    TreeDirectory -> withNewFile directory node (takeFileName path) nullPtr (accessWriteData .|. accessSynchronize) (\file -> writeNodeBytes path file bytes)
    _ -> ioError (userError (directory <> " is a link or not a directory, and a file is not written into it"))
  where
    directory = takeDirectory path

-- | Write the bytes given to a file made new for the path, under a private
-- name in the path's directory, and run an action with the file's path, the
-- file, which is held open to be renamed ('Nix.Store.Node.renameNewNode',
-- 'Nix.Store.Node.tryReplaceNode'), and the directory.  Whatever has the
-- private name once the action has ended, or once the bytes could not be
-- written, is given to the first argument to remove, so a file the action has
-- renamed stays.  It is removed by the private name and not through its
-- handle, which after the rename is a handle of the file at the path.  Only
-- the action and the writing run with asynchronous exceptions as the caller
-- has them, as in 'bracket', so one leaves no file behind.
--
-- While the file is held open to be renamed, no process can open it without
-- sharing delete access, so none can refuse the rename that way.  The handle
-- is closed as soon as the action has ended, since until then a reader that
-- does not share delete access cannot open the renamed file.  The bytes are
-- written through a handle of their own, closed before the action, because
-- the system sets a file's time once more when a handle that wrote to it is
-- closed.
--
-- The directory is opened as itself and must be a directory that is no link.
-- The file takes the access its directory passes down.  A failure to make or
-- to write the file names the path it is for.
withStagedNodeFile :: (FilePath -> IO ()) -> FilePath -> ByteString -> (FilePath -> Node -> Node -> IO ()) -> IO ()
withStagedNodeFile remove path bytes use = withNodeAtAs accessReadAttributes directory $ \parent -> do
  info <- nodeInfo directory parent
  case kindOfAttributes (niAttributes info) of
    TreeDirectory -> stageIn parent
    _ -> ioError (userError (directory <> " is a link or not a directory, and a file is not written into it"))
  where
    directory = takeDirectory path
    stageIn parent = do
      number <- randomIO :: IO Word64
      let name = stagedPrefix <> showHex number ""
          staged = directory </> name
      made <- mask $ \restore -> do
        ended <- withCreatedNode parent name nullPtr (accessDelete .|. accessSynchronize) (\file -> restore (write file *> use staged file parent)) `onException` remove staged
        ended <$ for_ ended (\() -> remove staged)
      case made of
        Right () -> pure ()
        Left failure@(_, code)
          | code == errorAlreadyExists -> stageIn parent
          | otherwise -> failNode path failure
    write file = withReopenedNode path file (accessWriteData .|. accessSynchronize) (\writer -> writeNodeBytes path writer bytes)

-- | The start of the name a file 'withStagedNodeFile' writes has until it is
-- renamed.
stagedPrefix :: FilePath
stagedPrefix = "tmp-"

-- | What a rewrite opens each node for: to read a file's bytes in order, to
-- list a directory, to read and change a file's attributes.
rewriteAccess :: Word32
rewriteAccess = accessReadData .|. accessSynchronize .|. accessReadAttributes .|. accessWriteAttributes

-- | Rewrite a tree in place, entries before the directory that lists them:
-- the bytes of each file, which the first function gives the new bytes of;
-- the name of each entry, which the second gives the new name of, an entry
-- renamed in its directory without replacing one that is there; and what
-- the third does for each link, given its path, which a link's target is
-- rewritten by.  Each file is read and written through its own handle, the
-- file made writable for the write only, and its read-only attribute put
-- back after.
rewriteNodeTree :: (FilePath -> FilePath) -> (ByteString -> ByteString) -> (FilePath -> IO ()) -> FilePath -> IO ()
rewriteNodeTree rewriteName rewriteContents retarget = void . walkNodeTree EntriesFirst rewriteAccess act
  where
    act facts held =
      (Nothing :: Maybe ()) <$ case factKind facts of
        TreeFile -> rewriteFile rewriteContents held
        TreeLink -> retarget (heldPath held)
        TreeDirectory -> renameEntries rewriteName held

-- | Change the bytes of the regular file at the path, which is opened as
-- itself, so a link there, or a directory, is refused.
rewriteNodeFile :: (ByteString -> ByteString) -> FilePath -> IO ()
rewriteNodeFile change path = withNodeAtAs rewriteAccess path $ \node -> do
  info <- nodeInfo path node
  case kindOfAttributes (niAttributes info) of
    TreeFile -> rewriteFile change (Held path node 0)
    _ -> ioError (userError (path <> " is not a regular file"))

-- | Change a file's bytes through its handle, where the change makes any.
rewriteFile :: (ByteString -> ByteString) -> Held -> IO ()
rewriteFile change (Held path node _) = do
  bytes <- nodeBytes path node
  let updated = change bytes
  unless (updated == bytes) $ do
    info <- nodeInfo path node
    let readOnly = niAttributes info .&. attributeReadOnly /= 0
    bracket_
      (when readOnly (setNodeReadOnly path node ClearReadOnly))
      (when readOnly (setNodeReadOnly path node SetReadOnly))
      (withReopenedNode path node (accessWriteData .|. accessSynchronize) (\writer -> writeNodeBytes path writer updated))

-- | @FILE_ATTRIBUTE_READONLY@ (winnt.h).
attributeReadOnly :: Word32
attributeReadOnly = 0x1

-- | Rename each entry of a directory whose name the function changes.
renameEntries :: (FilePath -> FilePath) -> Held -> IO ()
renameEntries rewriteName (Held path directory _) = do
  children <- nodeChildren path directory
  for_ children $ \child -> do
    let renamed = rewriteName (childName child)
    unless (renamed == childName child) (renameEntry path directory (childName child) renamed)

-- | Rename the entry of the directory called @name@ to @renamed@, which
-- nothing may be called already.
renameEntry :: FilePath -> Node -> FilePath -> FilePath -> IO ()
renameEntry path directory name renamed = do
  taken <- withEntryNode directory renamed accessReadAttributes (const (pure ()))
  case taken of
    Right () -> ioError (userError ("rewriting a store hash would overwrite " <> (path </> renamed)))
    Left failure@(_, code)
      | code `elem` entryGone -> pure ()
      | otherwise -> failNode (path </> renamed) failure
  moved <- withEntryNode directory name (accessDelete .|. accessReadAttributes) (\entry -> renameNode (path </> name) entry directory renamed)
  either (failNode (path </> name)) pure moved
