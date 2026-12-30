{-# LANGUAGE CPP #-}

-- | A path as the host's file API takes it ('OsPath'), spelled from the
-- bytes nova-nix holds for it, and shown back in a message.  One spelling
-- serves every such path, among them a NAR's entry names and link
-- targets ("Nix.Store.EntryName"), and nix.conf's include targets and
-- directories ("Nix.Config").
--
-- Upstream keeps such a path as the bytes it read and hands them to the
-- file system unchanged (@RestoreSink@ in fs-sink.cc, @parseConfigFiles@
-- in config.cc, at Nix 2.24.9).  A POSIX path is bytes, and an 'OsPath'
-- holds them as such, so the call receives the same bytes whatever the
-- locale.  Spelling the path through 'Data.Text.Text' would replace a byte
-- with no UTF-8 reading by U+FFFD, and through 'FilePath' would pass it
-- through the file-system encoding and back, which is the locale's on Linux
-- unless the program calls 'Nix.Environment.useUtf8Names', and which does not
-- return every byte string where that is a multi-byte one; either way the
-- call could name a different file.
--
-- A Windows path is UTF-16, and the bytes nova-nix holds for one are UTF-8
-- (a NAR's names are, and "Nix.Environment" reads a Windows variable that
-- way), so a path is spelled from their UTF-8 reading, and bytes with none
-- name no Windows file.
--
-- A link target read from disk is held the same way ('hostPathBytes'),
-- and a NAR writes it with one more rule ('narLinkTarget').
module Nix.HostPath
  ( hostPathFromBytes,
    hostPathBytes,
    hostPathText,
    asciiPath,
    absolutePath,
    NarTargets (..),
    hostNarTargets,
    narLinkTarget,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Data.List (intercalate)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import System.OsPath (OsPath, (</>))
import qualified System.OsPath as OP
#if defined(mingw32_HOST_OS)
import qualified Data.Text as T
#endif

-- | The host path the bytes name: on POSIX the bytes themselves, on
-- Windows their UTF-8 reading, or 'Nothing' when they have none.
hostPathFromBytes :: ByteString -> Maybe OsPath
#if defined(mingw32_HOST_OS)
-- 'OP.encodeUtf' writes strict UTF-16LE, the form of every Windows path;
-- text read from UTF-8 always has one.
hostPathFromBytes bytes = either (const Nothing) (OP.encodeUtf . T.unpack) (TE.decodeUtf8' bytes)
#else
-- Each byte becomes one path unit.  'OP.unsafeFromChar' narrows a
-- character to the unit's width, which loses nothing on characters drawn
-- from bytes.
hostPathFromBytes = Just . OP.pack . map OP.unsafeFromChar . BS8.unpack
#endif

-- | The bytes nova-nix holds for a host path, the inverse of
-- 'hostPathFromBytes': on POSIX the path's own bytes, on Windows the
-- UTF-8 of its UTF-16, or 'Nothing' for one holding an unpaired
-- surrogate, which has no UTF-8 form.
hostPathBytes :: OsPath -> Maybe ByteString
#if defined(mingw32_HOST_OS)
hostPathBytes path = TE.encodeUtf8 . T.pack <$> OP.decodeUtf path
#else
hostPathBytes = Just . BS8.pack . map OP.toChar . OP.unpack
#endif

-- | A host path as a message shows it, for display only: its UTF-8
-- (POSIX) or UTF-16 (Windows) reading, with U+FFFD where that reading
-- fails.  Never the way back to a path.
hostPathText :: OsPath -> Text
#if defined(mingw32_HOST_OS)
-- 'T.pack' replaces each lone surrogate, which only the fallback holds.
hostPathText path = maybe (T.pack (map OP.toChar (OP.unpack path))) T.pack (OP.decodeUtf path)
#else
hostPathText = TE.decodeUtf8Lenient . BS8.pack . map OP.toChar . OP.unpack
#endif

-- | An 'OsPath' spelled from ASCII, for a name this code writes itself.
-- 'OP.unsafeFromChar' narrows a character to the platform's path unit (a
-- byte, or a UTF-16 unit), which loses nothing for ASCII on either.  The
-- argument must be ASCII: a character beyond it is narrowed lossily, its
-- code point cut to the unit's width and not encoded, so it names a
-- different path.
asciiPath :: String -> OsPath
asciiPath = OP.pack . map OP.unsafeFromChar

-- | A path made absolute against a directory and collapsed, @.@ dropped
-- and @..@ taking off what precedes it, without reading a link, as
-- upstream's @absPath@ makes one.  The path's root, its drive on Windows
-- and the separators that lead it, is where it starts, and every
-- component after it is a name, one spelled like a drive among them:
-- @C:\\a\\D:\\b@ is @D:@ inside @a@, not the drive, as upstream's
-- @canonPath@ keeps a drive only at the start (@canonPathInner@ in
-- file-path-impl.hh).  It works on the path's own units, so a path no
-- text can spell comes back as the same bytes.
absolutePath :: OsPath -> OsPath -> OsPath
absolutePath base path = root <> OP.pack (intercalate [OP.pathSeparator] (reverse (foldl' step [] (separated below))))
  where
    joined
      | OP.isAbsolute path = path
      | otherwise = base </> path
    -- A POSIX root is all separators, which 'OP.splitDrive' gives as the
    -- drive; on Windows a rooted path with no drive (@\/nix\/store@) has
    -- none, and its separator is its root.
    (drive, afterDrive) = OP.splitDrive joined
    (leading, below) = span OP.isPathSeparator (OP.unpack afterDrive)
    root = drive <> OP.pack leading
    -- The names between separators, none empty.
    separated units = case break OP.isPathSeparator (dropWhile OP.isPathSeparator units) of
      ([], _) -> []
      (name, rest) -> name : separated rest
    -- The names kept so far, last first.  A @..@ at the root stays at
    -- the root, and one with nothing above it in a relative path is kept.
    step kept component
      | component == dot = kept
      | component == dotDot, parent : rest <- kept, parent /= dotDot = rest
      | component == dotDot, null kept, OP.hasTrailingPathSeparator root = kept
      | otherwise = component : kept
    dot = OP.unpack (asciiPath ".")
    dotDot = OP.unpack (asciiPath "..")

-- | How a host's link targets are written in a NAR.
data NarTargets
  = -- | As their bytes, on every host but Windows.
    TargetBytes
  | -- | With @/@ for each @\\@, on Windows: a reparse point holds
    -- backslashes, and nova-cache's serialiser writes a target it reads
    -- from disk with slashes.  A NAR spelled otherwise describes a tree
    -- whose placed copy serialises to another NAR, and the store
    -- refuses to register a tree that does not serialise back to the NAR
    -- it was placed from.
    SlashedTargets
  deriving (Eq, Show)

-- | How this host's link targets are written in a NAR.
hostNarTargets :: NarTargets
#if defined(mingw32_HOST_OS)
hostNarTargets = SlashedTargets
#else
hostNarTargets = TargetBytes
#endif

-- | A link target's bytes as a NAR holds them.  A backslash is one byte,
-- @0x5C@, which no multi-byte UTF-8 sequence contains, so the replacement
-- is exact on a target's UTF-8.
narLinkTarget :: NarTargets -> ByteString -> ByteString
narLinkTarget targets bytes = case targets of
  TargetBytes -> bytes
  SlashedTargets -> BS8.map (\c -> if c == '\\' then '/' else c) bytes
