{-# LANGUAGE LambdaCase #-}

-- | A release of nova-nix: which one it is, where it is published, its
-- download, and the checks it passes before it is used.  Its archive has to
-- have the hash the release lists for it, and its program has to start on this
-- machine and say that it is that release.
module Nix.Cli.Release
  ( -- * Releases
    releaseName,
    saidRelease,
    parseRelease,
    releaseOfTag,
    releaseFile,
    archiveFor,
    listedHash,

    -- * What a release holds
    bundledDataSubdir,
    dataDirMarker,
    binFolder,
    programEntry,
    releaseContents,
    releaseRequired,

    -- * Finding and downloading a release
    Offer (..),
    newestRelease,
    findRelease,
    downloadRelease,

    -- * Checking a release's program
    saysRelease,
    programSays,
    readProgram,
  )
where

import Control.Exception (IOException, try)
import Control.Monad ((>=>))
import Data.Bits (toIntegralSized)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.Foldable (traverse_)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Version (Version, makeVersion, showVersion)
import Data.Void (Void)
import Nix.Builder.Settings (helperBeside)
import Nix.Concurrent (overlapped)
import Nix.Daemon.Protocol (novaNixVersionPrefix)
import Nix.ErrorText (ioFailureMessage)
import Nix.Fetch.Download (DownloadSource (RemoteUrl), withUrlBodyConditional)
import Nix.Hash (hexToBytes, sha256Digest)
import Nix.Http (Delivery (..), ETag, Provenance (..), TransferPolicy)
import Nix.Logger (Logger)
import Nix.Process (withCreateProcess)
import System.Directory (exeExtension)
import System.Exit (ExitCode (..))
import System.FilePath ((<.>), (</>))
import System.IO (hClose)
import qualified System.Info
import System.Process (CreateProcess (std_err, std_in, std_out), StdStream (CreatePipe), proc, waitForProcess)
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- Releases
-- ---------------------------------------------------------------------------

-- | A release as @nova-nix --version@ prints it.
releaseName :: Version -> Text
releaseName version = novaNixVersionPrefix <> T.pack (showVersion version)

-- | The version of the release that a name is of, as a service says its own.
saidRelease :: Text -> Maybe Version
saidRelease = T.stripPrefix novaNixVersionPrefix >=> parseRelease

-- | The version a person names: numbers between dots, with or without the
-- @v@ that a release's tag starts with.
parseRelease :: Text -> Maybe Version
parseRelease given = makeVersion <$> traverse number (T.splitOn "." (fromMaybe given (T.stripPrefix "v" given)))
  where
    number digits
      | T.all isDigit digits = readMaybe (T.unpack digits) >>= \value -> toIntegralSized (value :: Integer)
      | otherwise = Nothing

-- | The page with every release, below which GitHub has each release's page
-- and files.
releasesUrl :: Text
releasesUrl = "https://github.com/Novavero-AI/nova-nix/releases"

-- | The release whose page a URL names, as GitHub answers a request for the
-- newest one with a redirect to its page.
releaseOfTag :: Text -> Maybe Version
releaseOfTag url = T.stripPrefix (releasesUrl <> "/tag/") url >>= parseRelease

-- | Where a file of a release is.
releaseFile :: Version -> Text -> Text
releaseFile version name = releasesUrl <> "/download/v" <> T.pack (showVersion version) <> "/" <> name

-- | The archive that holds a release for a system, by the names that
-- "System.Info" has for the system and the processor.
archiveFor :: String -> String -> Maybe Text
archiveFor os arch = case (os, arch) of
  ("mingw32", "x86_64") -> Just "nova-nix-windows-x64.zip"
  ("darwin", "aarch64") -> Just "nova-nix-macos-arm64.tar.gz"
  ("linux", "x86_64") -> Just "nova-nix-linux-x64.tar.gz"
  _ -> Nothing

-- | The SHA-256 digest that a list of hashes, as @sha256sum@ writes one, has
-- for a file: 'Nothing' unless exactly one line names the file.
listedHash :: Text -> Text -> Maybe ByteString
listedHash name list = case [digest | [digest, file] <- map T.words (T.lines list), fromMaybe file (T.stripPrefix "*" file) == name] of
  [digest] -> hexToBytes digest
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- What a release holds
-- ---------------------------------------------------------------------------

-- | Where a release keeps the bundled expressions, relative to the directory
-- holding @bin@.
bundledDataSubdir :: FilePath
bundledDataSubdir = "share" </> "nova-nix"

-- | The one file a data dir must contain, used to tell a real one from a
-- directory that merely exists.
dataDirMarker :: FilePath
dataDirMarker = "nix" </> "fetchurl.nix"

-- | The folder of an install's or a release's programs, and in it the program.
binFolder, programEntry :: FilePath
binFolder = "bin"
programEntry = binFolder </> "nova-nix" <.> exeExtension

-- | What a release for this system has in its folder, each by its path there:
-- the program, the helper that a service runs builds through, the data files
-- and the documents, on Linux and macOS the scripts that set @PATH@, and on
-- Linux the programs of the sandbox.  Nothing else in a folder is part of a
-- release.
releaseContents :: [FilePath]
releaseContents =
  [ programEntry,
    helperBeside binFolder,
    bundledDataSubdir,
    "LICENSE",
    "NOTICE",
    "README.md",
    "THIRD-PARTY-NOTICES.txt"
  ]
    <> ["etc" </> "profile.d" </> script | System.Info.os /= "mingw32", script <- ["nova-nix.sh", "nova-nix.fish", "nova-nix-daemon.sh", "nova-nix-daemon.fish"]]
    <> ["libexec" </> "nova-nix" | System.Info.os == "linux"]

-- | What a release has to have to be whole: every entry of 'releaseContents',
-- and the file that marks its data folder.
releaseRequired :: [FilePath]
releaseRequired = releaseContents <> [bundledDataSubdir </> dataDirMarker]

-- ---------------------------------------------------------------------------
-- Finding and downloading a release
-- ---------------------------------------------------------------------------

-- | Reads what is at a URL, whole, or says why it could not.
type Download = Text -> IO (Either Text ByteString)

-- | A release that is there to be downloaded.
data Offer = Offer
  { offerRelease :: !Version,
    -- | The name of its archive for this system.
    offerArchive :: !Text,
    -- | The SHA-256 digest the release lists for the archive.
    offerDigest :: !ByteString
  }
  deriving (Eq, Show)

-- | The version of the newest release, read from the page that GitHub leads
-- to: the page itself is not read, and no API with a limit on requests is
-- asked.
newestRelease :: Logger -> TransferPolicy -> IO (Either Text Version)
newestRelease logger policy = (>>= named) <$> withUrlBodyConditional logger policy noneHeld newest (RemoteUrl newest) (const (pure ()))
  where
    newest = releasesUrl <> "/latest"
    noneHeld :: Maybe (ETag, Void)
    noneHeld = Nothing
    -- With nothing held, no answer says that it is unchanged.
    named :: Delivery Void () -> Either Text Version
    named (Delivered from ()) = maybe (Left (newest <> " led to " <> page <> ", which names no release")) Right (releaseOfTag page)
      where
        page = NE.last (pvUrls from)

-- | A release's offer of an archive.
findRelease :: Download -> Text -> Version -> IO (Either Text Offer)
findRelease download archive version = either (Left . (("cannot find " <> releaseName version <> ": ") <>)) offered <$> download (releaseFile version sums)
  where
    sums = "SHA256SUMS"
    offered list =
      maybe
        (Left (releaseFile version sums <> " does not have one hash for " <> archive))
        (Right . Offer version archive)
        (listedHash archive (TE.decodeUtf8Lenient list))

-- | A release's archive, refused unless it has the hash the release lists.
downloadRelease :: Download -> Offer -> IO (Either Text ByteString)
downloadRelease download offer = (>>= held) <$> download url
  where
    url = releaseFile (offerRelease offer) (offerArchive offer)
    held bytes
      | sha256Digest bytes == offerDigest offer = Right bytes
      | otherwise = Left (url <> " does not have the hash that the release lists for it")

-- ---------------------------------------------------------------------------
-- Checking a release's program
-- ---------------------------------------------------------------------------

-- | Start a program with @--version@, and refuse one that does not say it is
-- the release: a release that this machine cannot run takes no other's place.
saysRelease :: Version -> FilePath -> IO (Either Text ())
saysRelease version program = programSays version <$> try (readProgram (proc program ["--version"]))

-- | Whether a program is a release, by how its start with @--version@ ended.
programSays :: Version -> Either IOException (ExitCode, Text, Text) -> Either Text ()
programSays version = \case
  Right (ExitSuccess, printed, _) | T.strip printed == releaseName version -> Right ()
  Right (_, printed, errors) -> refuse (T.strip (printed <> errors))
  Left failure -> refuse (ioFailureMessage failure)
  where
    refuse said = Left (releaseName version <> " does not run on this machine, so nothing was changed: " <> said)

-- | Run a nova-nix that has nothing to read, and answer how it ended and what it
-- wrote on its output and on its errors.  It writes UTF-8 whatever the console's
-- code page is, so the bytes are decoded as that here: a handle that reads text
-- goes by the code page, and fails at a path which that cannot decode.  Windows
-- ends a line with a carriage return too, which is dropped.
readProgram :: CreateProcess -> IO (ExitCode, Text, Text)
readProgram program =
  withCreateProcess program {std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe} $ \input output errors process -> do
    traverse_ hClose input
    (printed, complaint) <- overlapped (written output) (written errors)
    code <- waitForProcess process
    pure (code, printed, complaint)
  where
    written = maybe (pure "") (fmap (T.filter (/= '\r') . TE.decodeUtf8Lenient) . BS.hGetContents)
