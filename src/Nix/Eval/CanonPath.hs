-- | Lexical path canonicalization for eval-produced path values.
--
-- Upstream Nix canonicalizes every path value (@CanonPath@): @.@ segments
-- drop, @..@ pops the previous segment (at a root it drops), repeated
-- separators collapse to one.  nova-nix applies the same algorithm at the
-- points a path value is produced - literal resolution, @toPath@, path
-- concatenation, search-path candidates - so the canonical text, not the
-- user's spelling, is what reaches store-copy names, string coercions, and
-- comparisons.
--
-- Purely lexical: no filesystem access, and symlinks are not resolved
-- (upstream resolves symlinks separately, where required).  The separator
-- style of the input is preserved: a canonical forward-slash path stays
-- forward-slash (this is the identity form for store paths, on every
-- platform), and a native Windows path keeps its backslashes.  A leading
-- separator marks a rooted path independent of platform, because eval-time
-- path values are rooted in the canonical @\/nix\/store@ sense even on
-- Windows, where 'System.FilePath.splitDrive' would not see a bare @\/@ as
-- rooted.  A relative input stays relative: leading @..@ segments are kept,
-- and a fully-collapsed relative path is @.@.
--
-- "Nix.Config" applies the same collapse to the native paths its includes
-- and @NIX_CONF_DIR@ name, over 'System.OsPath.OsPath' units rather than
-- text, since a native path there is bytes that text cannot hold.
module Nix.Eval.CanonPath
  ( canonPath,
    canonPathValue,
    canonPathValueOn,
    isDriveOn,
    splitDriveOn,
    driveDesignatorLength,
    canonBaseName,
    canonDirName,
  )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Host (Host (..), currentHost)
import Nix.Store.Path (isAsciiLetter)
import System.FilePath (isPathSeparator, pathSeparator)

-- | The producer gate for path VALUES: a path value's text is its
-- absolute path spelled with forward slashes; on Windows a drive
-- designator precedes the root.  Platform spelling exists only at the
-- filesystem boundary.  (The same split git's object model makes: tree
-- identity is slash-canonical, the working-tree boundary converts.)
--
-- The rules are those of the host this binary runs on
-- ('canonPathValueOn' 'currentHost').  Every site that produces a
-- 'Nix.Eval.Types.VPath' from platform-tainted text (literal resolution,
-- base-dir joins, search-path entries) goes through this gate; store-path
-- text is canonical by construction.
canonPathValue :: Text -> Text
canonPathValue = canonPathValueOn currentHost

-- | 'canonPathValue' under a host's rules, taken as an argument so that
-- both hosts' are computed, and tested, on any host.
--
-- On 'PosixHost' only @\/@ separates, so a backslash is an ordinary
-- file-name character, and nothing is a drive ('isDriveOn'): a
-- component spelled like one is a name wherever it stands, the @C:@ of
-- @\/C:\/x@ and of @C:\/x@ alike, as upstream reads both.  On
-- 'WindowsHost' a backslash separates too and folds to @\/@, a drive
-- leading the text is its drive, and a drive standing where a rooted
-- path's first component stands is that drive's root:
-- @\/. + \"C:\\\\x\"@ is @C:\/x@, the value nova-nix gives the same path
-- made natively, and @\/. + \"C:\"@ is @C:\/@.  A @..@ then stops at that
-- drive's root rather than climbing to the store drive's (@\/@).  In
-- rooted text, which a path value always is, a component spelled like a
-- drive anywhere else is a name, as a drive leads a native path only at
-- its start.  Relative text, which no path value is, keeps what its
-- collapse leaves first, so @x\/..\/C:\/y@ is @C:\/y@: on Windows a
-- drive then leads the result, and on POSIX a name does.
canonPathValueOn :: Host -> Text -> Text
canonPathValueOn host t = collapse host (== '/') '/' FirstDriveIsRoot (if T.any folds t then T.map slashed t else t)
  where
    -- Copy only when a separator other than '/' is present: on POSIX
    -- this is never, and the common already-canonical path shares its
    -- text on Windows too.
    folds c = case host of
      PosixHost -> False
      WindowsHost -> c == '\\'
    slashed c = if folds c then '/' else c

-- | Whether a path component is a drive designator on a host.  On
-- 'WindowsHost' it is an ASCII letter and a colon (@C:@): the drives
-- Windows assigns, and the only ones the other path rules read.  On
-- 'PosixHost' nothing is: @C:@ is a name like any other, as upstream
-- reads it.
isDriveOn :: Host -> Text -> Bool
isDriveOn host component = case host of
  PosixHost -> False
  WindowsHost
    | Just (letter, ":") <- T.uncons component -> isAsciiLetter letter
    | otherwise -> False

-- | The drive a text leads with on a host ('isDriveOn') and the text
-- after it, or 'Nothing' where it leads with none, as any POSIX text
-- does.
splitDriveOn :: Host -> Text -> Maybe (Text, Text)
splitDriveOn host t
  | isDriveOn host drive = Just (drive, afterDrive)
  | otherwise = Nothing
  where
    (drive, afterDrive) = T.splitAt driveDesignatorLength t

-- | The length of a drive designator, @C:@.
driveDesignatorLength :: Int
driveDesignatorLength = 2

-- | Canonicalize a path's text form under the rules of the host this
-- binary runs on.  See the module comment for the algorithm and the
-- separator-preservation guarantee.  In rooted text a drive
-- ('isDriveOn') leads the result only where it leads the text: the
-- @C:@ of @\/C:\/x@ is a name, so a name collapsed below a root stays
-- below it.  Relative text keeps what its collapse leaves first, so
-- @.\/C:\/x@ is @C:\/x@: on Windows a drive then leads the result, and
-- on POSIX a name does.
canonPath :: Text -> Text
canonPath t = collapse currentHost isPathSeparator sep FirstDriveIsName t
  where
    -- Preserve style: emit backslashes only when the input already uses the
    -- platform separator (Windows '\\').  On POSIX 'pathSeparator' is '/',
    -- so a literal backslash - an ordinary file-name character there - never
    -- flips the choice.
    sep = if T.any (== pathSeparator) t then pathSeparator else '/'

-- | How a drive (@C:@) standing where a rooted path's first component
-- stands reads, on a host that has drives ('isDriveOn').
data FirstDrive
  = -- | As a name, as any other component.
    FirstDriveIsName
  | -- | As that drive's root, which the path is then rooted at.
    FirstDriveIsRoot

-- | The collapse 'canonPath' and 'canonPathValueOn' share, given the
-- host whose drives it reads, what separates components, the separator
-- the result is written with, and how a drive where a rooted path's
-- first component stands reads.
collapse :: Host -> (Char -> Bool) -> Char -> FirstDrive -> Text -> Text
collapse host separates sep firstDrive t
  | T.null t = "."
  | otherwise = assemble
  where
    -- UNC roots are left to the leading-separator handling, which
    -- collapses them to a single root.
    (leadingDrive, afterDrive) = fromMaybe ("", t) (splitDriveOn host t)
    (leadingSeps, body) = T.span separates afterDrive
    rooted = not (T.null leadingSeps)
    segments = filter (not . T.null) (T.split separates body)
    Collapsed drive kept = foldl' (collapseStep host firstDrive rooted) (Collapsed leadingDrive []) segments
    resolved = reverse kept
    joined = T.intercalate (T.singleton sep) resolved
    rootTok = if rooted then T.singleton sep else ""
    assemble
      | rooted = drive <> rootTok <> joined
      | not (T.null drive) = drive <> joined -- drive-relative (@C:foo@)
      | null resolved = "."
      | otherwise = joined

-- | The collapse fold's state: the drive the path is rooted at, empty for
-- none, and the segments resolved so far, last first.
data Collapsed = Collapsed !Text ![Text]

-- | One segment of the collapse fold.  A @..@ pops a real predecessor,
-- drops at a root, and is otherwise kept (a relative path may lead with
-- @..@).  Under 'FirstDriveIsRoot' a drive met where a rooted path with
-- no drive would take its first component becomes the path's root, so
-- @\/.\/C:@ and @\/x\/..\/C:@ are rooted at @C:@ as @\/C:@ is, and the
-- result reads the same when it is collapsed again.
collapseStep :: Host -> FirstDrive -> Bool -> Collapsed -> Text -> Collapsed
collapseStep host firstDrive rooted (Collapsed drive acc) segment = case segment of
  "." -> Collapsed drive acc
  ".." -> Collapsed drive $ case acc of
    [] -> [".." | not rooted]
    (top : below)
      | top == ".." -> ".." : acc
      | otherwise -> below
  _
    | FirstDriveIsRoot <- firstDrive, rooted, T.null drive, null acc, isDriveOn host segment -> Collapsed segment []
    | otherwise -> Collapsed drive (segment : acc)

-- | Last segment of a path - upstream @baseNameOf@.  Empty for a root or a
-- trailing separator, which the caller treats as "no base name".
canonBaseName :: Text -> Text
canonBaseName = T.takeWhileEnd (not . isPathSeparator)

-- | Parent of a path VALUE - upstream @dirOf@ on paths.  Splits on the
-- platform's separators like 'canonBaseName', because path values may
-- be native-spelled; the textual '/'-only rule for STRING operands
-- lives with its builtin.  A sole leading separator is its own parent
-- (@dirOf \/foo@ is @\/@, and a drive root @C:\\foo@ keeps its rooted
-- @C:\\@ where the host has drives); a separatorless path has parent
-- @.@.
canonDirName :: Text -> Text
canonDirName t = case T.dropWhileEnd (not . isPathSeparator) t of
  "" -> "."
  prefix ->
    let dir = T.dropWhileEnd isPathSeparator prefix
     in if T.null dir || isDriveOn currentHost dir then prefix else dir
