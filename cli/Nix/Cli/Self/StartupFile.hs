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
    withInstallerLine,
    withoutInstallerLines,
    strayLines,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrdOn)
import Data.Maybe (fromMaybe, maybeToList)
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
installerLine = \case
  PosixShell -> "if [ -e \"$HOME/.nova-nix/etc/profile.d/nova-nix.sh\" ]; then . \"$HOME/.nova-nix/etc/profile.d/nova-nix.sh\"; fi " <> lineMark
  Fish -> "if test -e \"$HOME/.nova-nix/etc/profile.d/nova-nix.fish\"; source \"$HOME/.nova-nix/etc/profile.d/nova-nix.fish\"; end " <> lineMark

-- | Every line that is the installer's in a dialect, without their newlines:
-- that of @self install@, and those of the installer's script, one for
-- nova-nix's programs and one for those of the user's profile.  Each names the
-- home folder by its variable.
installerLines :: Dialect -> [ByteString]
installerLines dialect = installerLine dialect : map line [".nova-nix/bin", ".nix-profile/bin"]
  where
    line folder =
      let named = "${HOME}/" <> folder
          fishNamed = "\"$HOME/" <> folder <> "\""
       in case dialect of
            PosixShell -> "case \":${PATH}:\" in *\":" <> named <> ":\"*) ;; *) export PATH=\"" <> named <> ":${PATH}\" ;; esac " <> lineMark
            Fish -> "if not contains -- " <> fishNamed <> " $PATH; set -gx PATH " <> fishNamed <> " $PATH; end " <> lineMark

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
withoutInstallerLines dialect = BS.concat . filter ((`notElem` installerLines dialect) . body) . linesKeepingEnds

-- | A file with the line of @self install@, at its end where it has none, and
-- with no line of the installer's script.
withInstallerLine :: Dialect -> ByteString -> ByteString
withInstallerLine dialect bytes
  | ours `elem` map body kept = BS.concat kept
  | otherwise = ended (BS.concat kept) <> ours <> BS.singleton newline
  where
    ours = installerLine dialect
    kept = filter (\line -> body line == ours || body line `notElem` installerLines dialect) (linesKeepingEnds bytes)
    ended text
      | BS.null text || BS.singleton newline `BS.isSuffixOf` text = text
      | otherwise = text <> BS.singleton newline

-- | The lines that end as the installer's do and are none of them.
strayLines :: Dialect -> ByteString -> [ByteString]
strayLines dialect bytes =
  [ line
  | line <- map body (linesKeepingEnds bytes),
    lineMark `BS.isSuffixOf` line,
    line `notElem` installerLines dialect
  ]
