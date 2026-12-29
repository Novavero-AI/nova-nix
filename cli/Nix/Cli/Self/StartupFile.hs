{-# LANGUAGE LambdaCase #-}

-- | The lines the installer writes into a shell's startup files, and their
-- removal.  A file is bytes: only a line that is exactly one of the
-- installer's goes, and every other byte stays.
module Nix.Cli.Self.StartupFile
  ( Dialect (..),
    StartupFile (..),
    startupFiles,
    lineMark,
    installerLines,
    withoutInstallerLines,
    strayLines,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import System.FilePath.Posix ((</>))

-- | The language a startup file is in.
data Dialect = PosixShell | Fish
  deriving (Eq, Show)

data StartupFile = StartupFile
  { startupPath :: !FilePath,
    startupDialect :: !Dialect
  }
  deriving (Eq, Show)

-- | Every startup file the installer may have written to, given the home
-- folder, @ZDOTDIR@ and @XDG_CONFIG_HOME@, an empty variable being unset.
startupFiles :: FilePath -> Maybe FilePath -> Maybe FilePath -> [StartupFile]
startupFiles home zdotdir configHome =
  map (`StartupFile` PosixShell) (nubOrd (inHome <> [folder </> zshFile | Just folder <- [set zdotdir]]))
    <> [StartupFile (fromMaybe (home </> ".config") (set configHome) </> "fish" </> "conf.d" </> "nova-nix.fish") Fish]
  where
    inHome = map (home </>) [".profile", ".bash_profile", ".bash_login", ".bashrc", zshFile]
    zshFile = ".zshenv"
    set = \case
      Just "" -> Nothing
      named -> named

-- | What the installer ends its lines with.
lineMark :: ByteString
lineMark = "# added by the nova-nix installer"

-- | The lines the installer writes in a dialect, without their newlines: one
-- for nova-nix's programs and one for those of the user's profile.  They name
-- the home folder by its variable.
installerLines :: Dialect -> [ByteString]
installerLines dialect = map line [".nova-nix/bin", ".nix-profile/bin"]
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

-- | The lines that end as the installer's do and are none of them.
strayLines :: Dialect -> ByteString -> [ByteString]
strayLines dialect bytes =
  [ line
  | line <- map body (linesKeepingEnds bytes),
    lineMark `BS.isSuffixOf` line,
    line `notElem` installerLines dialect
  ]
