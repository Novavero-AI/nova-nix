{-# LANGUAGE LambdaCase #-}

-- | The lines the installer writes into a shell's startup files, and their
-- removal.  A file is bytes: only a line that is exactly one of the
-- installer's goes, and every other byte stays.
module Nix.Cli.Self.StartupFile
  ( Dialect (..),
    StartupFile (..),
    ZshReads (..),
    startupFiles,
    Written (..),
    lineMark,
    installerLine,
    installerLines,
    systemInstallerLines,
    LineAt (..),
    withLine,
    withInstallerLine,
    withoutLines,
    withoutInstallerLines,
    strayLines,
    strayNotes,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrdOn)
import Data.Maybe (fromMaybe, maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import System.FilePath.Posix ((</>))

-- | The language a startup file is in.
data Dialect = PosixShell | Fish
  deriving (Eq, Show)

data StartupFile = StartupFile
  { startupPath :: !FilePath,
    startupDialect :: !Dialect,
    startupWritten :: !Written
  }
  deriving (Eq, Show)

-- | Which of zsh's startup files an install writes.  On macOS @\/etc\/zprofile@
-- runs @path_helper@ after @.zshenv@, which puts what was there last, so the
-- line goes in @.zprofile@ alone.
data ZshReads = BothZshFiles | ZprofileAlone
  deriving (Eq, Show)

-- | Every startup file the installer may have written to, given the home
-- folder, @ZDOTDIR@ and @XDG_CONFIG_HOME@, an empty variable being unset.
startupFiles :: ZshReads -> FilePath -> Maybe FilePath -> Maybe FilePath -> [StartupFile]
startupFiles zsh home zdotdir configHome =
  nubOrdOn
    startupPath
    ( [posix Always (home </> profileFile)]
        <> [posix WhereThere (home </> file) | file <- [".bash_profile", ".bash_login", ".bashrc"]]
        <> [posix (zshWritten file) (folder </> file) | folder <- home : maybeToList (set zdotdir), file <- [zshenv, ".zprofile"]]
    )
    <> [StartupFile (fromMaybe (home </> ".config") (set configHome) </> "fish" </> "conf.d" </> "nova-nix.fish") Fish (WithShell "fish")]
  where
    posix written path = StartupFile path PosixShell written
    zshenv = ".zshenv"
    zshWritten file
      | file == zshenv && zsh == ZprofileAlone = Never
      | otherwise = WithShell "zsh"
    set = \case
      Just "" -> Nothing
      named -> named

-- | The file of every login shell but those with a login file of their own.
profileFile :: FilePath
profileFile = ".profile"

-- | When an install writes to a startup file.
data Written
  = -- | On every machine, making the file where it is not there.
    Always
  | -- | Where the file is there.
    WhereThere
  | -- | Where the shell of this name is installed.
    WithShell !String
  | -- | Never: an uninstall alone looks in it.
    Never
  deriving (Eq, Show)

-- | What the installer ends its lines with.
lineMark :: ByteString
lineMark = "# added by the nova-nix installer"

-- | The line @self install@ writes in a dialect, without its newline: it reads
-- the install's script, where that is there.  A missing script leaves the
-- startup file with status 0.
installerLine :: Dialect -> ByteString
installerLine dialect = sourceLine dialect ("$HOME/.nova-nix/etc/profile.d/nova-nix." <> extension dialect)

-- | The line that reads a script, where it is there.
sourceLine :: Dialect -> ByteString -> ByteString
sourceLine dialect script = case dialect of
  PosixShell -> "if [ -e " <> quoted <> " ]; then . " <> quoted <> "; fi " <> lineMark
  Fish -> "if test -e " <> quoted <> "; source " <> quoted <> "; end " <> lineMark
  where
    quoted = "\"" <> script <> "\""

extension :: Dialect -> ByteString
extension = \case
  PosixShell -> "sh"
  Fish -> "fish"

-- | Every line that is the installer's in a dialect, without their newlines:
-- that of @self install@, and those of the installer's script, one for
-- nova-nix's programs and one for those of the user's profile.  Each names the
-- home folder by its variable.
installerLines :: Dialect -> [ByteString]
installerLines dialect = installerLine dialect : map (homeLine dialect) [".nova-nix/bin", ".nix-profile/bin"]

-- | Every line that is nova-nix's in a startup file of the system, given the
-- folder of the daemon's program: first that of @self install@, which reads the
-- release's script, and then those of the installer's script, one for
-- nova-nix's programs and one for those of the user's profile.
systemInstallerLines :: Dialect -> ByteString -> [ByteString]
systemInstallerLines dialect folder =
  [ sourceLine dialect (folder <> "/etc/profile.d/nova-nix-daemon." <> extension dialect),
    scriptLine dialect (folder <> "/bin"),
    homeLine dialect ".nix-profile/bin"
  ]

-- | The script's line for a folder in the home folder.
homeLine :: Dialect -> ByteString -> ByteString
homeLine dialect folder = scriptLine dialect $ case dialect of
  PosixShell -> "${HOME}/" <> folder
  Fish -> "$HOME/" <> folder

-- | The script's line that adds a folder, as it is named there, to @PATH@.
scriptLine :: Dialect -> ByteString -> ByteString
scriptLine dialect named = case dialect of
  PosixShell -> "case \":${PATH}:\" in *\":" <> named <> ":\"*) ;; *) export PATH=\"" <> named <> ":${PATH}\" ;; esac " <> lineMark
  Fish -> "if not contains -- " <> quoted <> " $PATH; set -gx PATH " <> quoted <> " $PATH; end " <> lineMark
  where
    quoted = "\"" <> named <> "\""

-- | A file's lines, each with its newline where it has one.
linesKeepingEnds :: ByteString -> [ByteString]
linesKeepingEnds bytes
  | BS.null bytes = []
  | otherwise = case BS.elemIndex newline bytes of
      Nothing -> [bytes]
      Just end -> let (line, rest) = BS.splitAt (end + 1) bytes in line : linesKeepingEnds rest

newline :: Word8
newline = 10

body :: ByteString -> ByteString
body line = fromMaybe line (BS.stripSuffix (BS.singleton newline) line)

-- | A file with every line of the installer's taken out.
withoutInstallerLines :: Dialect -> ByteString -> ByteString
withoutInstallerLines = withoutLines . installerLines

-- | A file with every line that is one of these taken out.
withoutLines :: [ByteString] -> ByteString -> ByteString
withoutLines ours = BS.concat . filter ((`notElem` ours) . body) . linesKeepingEnds

-- | Where a line that a file does not have goes.
data LineAt
  = -- | Before the lines that are there, for a file that returns early in a
    -- shell that is not interactive.
    AtStart
  | AtEnd
  deriving (Eq, Show)

-- | A file with a line, and with none of the others given.
withLine :: LineAt -> ByteString -> [ByteString] -> ByteString -> ByteString
withLine place ours others bytes
  | ours `elem` map body kept = BS.concat kept
  | otherwise = case place of
      AtStart -> line <> BS.concat kept
      AtEnd -> ended (BS.concat kept) <> line
  where
    line = ours <> BS.singleton newline
    kept = filter (\there -> body there == ours || body there `notElem` others) (linesKeepingEnds bytes)
    ended text
      | BS.null text || BS.singleton newline `BS.isSuffixOf` text = text
      | otherwise = text <> BS.singleton newline

-- | A file with the line of @self install@, at its end where it has none, and
-- with no line of the installer's script.
withInstallerLine :: Dialect -> ByteString -> ByteString
withInstallerLine dialect = withLine AtEnd (installerLine dialect) (installerLines dialect)

-- | The lines that end as the installer's do and are none of those given.
strayLines :: [ByteString] -> ByteString -> [ByteString]
strayLines ours bytes =
  [ line
  | line <- map body (linesKeepingEnds bytes),
    lineMark `BS.isSuffixOf` line,
    line `notElem` ours
  ]

-- | What is said of each of the 'strayLines' of the file at a path.
strayNotes :: [ByteString] -> FilePath -> ByteString -> [Text]
strayNotes ours path = map stray . strayLines ours
  where
    stray line = T.pack path <> " keeps a line that ends with '" <> TE.decodeUtf8Lenient lineMark <> "' and is not the installer's: " <> TE.decodeUtf8Lenient line
