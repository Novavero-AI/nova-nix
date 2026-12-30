{-# LANGUAGE LambdaCase #-}

-- | The links of the host's own file system, read as the evaluator's walks
-- read them, and a path with every link in it followed.
--
-- A walk of a path the evaluator was given goes through the store it was
-- given and its access checks ("Nix.Eval.IO").  The walk here goes through
-- neither: it is for the files upstream reads past both, a flake registry's
-- among them.
module Nix.Eval.HostLink
  ( hostLstat,
    hostLink,
    hostLinkAs,
    followedLink,
    walkLoopMessage,
    ParentSteps (..),
    resolveHostPath,
  )
where

import Control.Exception (IOException, catch, throwIO, try)
import Control.Monad.Except (ExceptT (..), liftEither, throwError)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import GHC.IO.Exception (IOErrorType (InappropriateType), ioe_errno, ioe_type)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.DirEntry (entryIsLink)
import Nix.Eval.Policy (LinkRead (..), PathRules (..), hostPathRules, isAbsolutePath, readTarget, walkHostPath)
import Nix.Eval.SourceError (hostTraversal, prefixStatMessage)
import Nix.Fetch.Url (bytesToTextLossy)
import Nix.Host (currentHost)
import Nix.HostPath (hostPathBytes, hostPathFromBytes, hostPathText)
import qualified System.Directory.OsPath as OsDir
import System.OsPath (OsPath)

-- | Whether an entry is at a host path and whether it is a link, by an
-- lstat: 'Nothing' when nothing is there, and any other failure raised,
-- as upstream raises it ('entryIsLink').  On Windows a name Windows
-- cannot hold, which its CreateFileW refuses with @ERROR_INVALID_NAME@,
-- names nothing there, as a name that is not there does: upstream ships
-- no Windows release, and on every platform it ships the lookup of such a
-- path finds nothing.
hostLstat :: OsPath -> IO (Maybe Bool)
hostLstat = entryIsLink

-- | 'hostLstat' with the link read where there is one: what a walk
-- finds at a host path ('LinkRead'), or 'Nothing' when nothing is
-- there.  The target is the bytes the link holds, never the locale's
-- reading of them ('hostPathBytes', 'readTarget').  On Windows the
-- directory package's lstat counts every reparse point a link, and its
-- read of the target refuses one that is neither a symbolic link nor a
-- junction ('otherReparsePoint'): that is no link, and the read that
-- follows lets Windows resolve it, as it does a volume mount point
-- ('readTarget') and as a POSIX read crosses a mount.
hostLink :: OsPath -> IO (Maybe LinkRead)
hostLink = hostLinkAs (readTarget hostPathRules)

-- | 'hostLink', given what to make of a link's target.
hostLinkAs :: (Maybe ByteString -> LinkRead) -> OsPath -> IO (Maybe LinkRead)
hostLinkAs target path =
  hostLstat path >>= \case
    Nothing -> pure Nothing
    Just False -> pure (Just NoLink)
    Just True -> Just <$> (target . hostPathBytes <$> OsDir.getSymbolicLinkTarget path) `catch` otherKind
  where
    otherKind err
      | otherReparsePoint err = pure NoLink
      | otherwise = throwIO err

-- | Whether a read of a link's target failed because the reparse point
-- there is of another kind than a link.  The directory package's
-- Windows @readSymbolicLink@ raises that itself once the reparse data
-- is read, as an 'InappropriateType' error with no system error behind
-- it (System.Directory.Internal.Windows at 1.3.10.0), where a failed
-- system call's error carries its errno.  No POSIX read of a link
-- fails so.
otherReparsePoint :: IOException -> Bool
otherReparsePoint err = ioe_type err == InappropriateType && isNothing (ioe_errno err)

-- | What a walk does with the link read at a path it has come to: a
-- target is followed, and what is no link is passed over, as is a link
-- the walk leaves in place for the read to follow.  A link whose
-- target the host holds in a form no bytes spell ('LinkUnspelled') is
-- refused, naming the link: the walk cannot follow it and the host
-- would, so passing over it would let the read that follows go where
-- nothing was checked.
followedLink :: ByteString -> LinkRead -> Either Text (Maybe ByteString)
followedLink walked = \case
  NoLink -> Right Nothing
  LinkTo target -> Right (Just target)
  LinkInPlace -> Right Nothing
  LinkUnspelled -> Left ("the target of the symlink '" <> bytesToTextLossy walked <> "' has no UTF-8 form")

-- | Upstream's refusal of a path whose links go past the bound of a walk
-- ('walkHostPath'), naming the path by its UTF-8 reading, U+FFFD where it has
-- none.
walkLoopMessage :: ByteString -> Text
walkLoopMessage path = "infinite symlink recursion in path '" <> bytesToTextLossy path <> "'"

-- | Which directory a @..@ in a path names.
data ParentSteps
  = -- | The one above the name before it, whatever a link of that name leads
    -- to, as upstream makes a path canonical before it reads it.
    ParentOfName
  | -- | The one the host's system goes to for a program that opens the path: on
    -- POSIX the one above where the links before it have led, and on Windows
    -- the one above the name.
    ParentOfPlace
  deriving (Eq, Show)

-- | An absolute path made canonical, with every link in it followed: the path
-- as a message names it, and the file its bytes name, if they name one on this
-- host.  An lstat that fails on the way, a link that cannot be followed and
-- a chain of links past upstream's bound are each refused in upstream's
-- words.  The path of a file on a share, which on Windows starts at no drive,
-- is as it was given: the system follows what links it has.
resolveHostPath :: ParentSteps -> OsPath -> ExceptT Text IO (Text, Maybe OsPath)
resolveHostPath parents given = case hostPathBytes given of
  Just bytes
    | isAbsolutePath currentHost canonical,
      not (onShare bytes) -> do
        let byName = either (const bytes) (TE.encodeUtf8 . canonPathValue) (TE.decodeUtf8' bytes)
            start = case (parents, hostPathRules) of
              (ParentOfPlace, PosixPaths) -> bytes
              _ -> byName
        walked <- walkHostPath hostPathRules linkAt start >>= maybe (throwError (walkLoopMessage start)) pure
        pure (bytesToTextLossy walked, hostPathFromBytes walked)
  _ -> pure (hostPathText given, Just given)
  where
    canonical = canonPathValue (hostPathText given)
    onShare bytes = hostPathRules == WindowsPaths && BC.length leading == 2 && BC.all (`elem` ("/\\" :: String)) leading
      where
        leading = BC.take 2 bytes
    linkAt walked =
      maybe (pure Nothing) (stated walked . hostLink) (hostPathFromBytes walked)
        >>= maybe (pure Nothing) (liftEither . followedLink walked)
    stated walked = ExceptT . fmap (first (prefixStatMessage hostTraversal (bytesToTextLossy walked))) . try
