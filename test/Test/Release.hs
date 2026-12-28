-- | A release of nova-nix ("Nix.Cli.Release"): the versions and pages it is
-- known by, the hash its archive has to have, and the check that its program
-- runs.
module Test.Release
  ( testRelease,
  )
where

import Control.Exception (bracket_)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Version (Version, makeVersion, showVersion)
import Nix.Cli.Release
  ( downloadRelease,
    findRelease,
    listedHash,
    parseRelease,
    programSays,
    releaseOfTag,
    saysRelease,
  )
import Nix.Hash (sha256Digest, sha256Hex)
import Nix.Host (Host (..), currentHost)
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FilePath ((<.>), (</>))
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, assertLeft, forceRemoveIfExists, quickly, runTest, runTestM)
import qualified Test.QuickCheck as QC

testRelease :: IO [Bool]
testRelease = do
  putStrLn "release:"
  sequence
    [ runTestM "a version reads back as it is printed, with and without a tag's v" $
        quickly $
          QC.forAll (QC.listOf1 (QC.getNonNegative <$> QC.arbitrary)) $ \numbers ->
            let version = makeVersion numbers
                printed = T.pack (showVersion version)
             in (parseRelease printed, parseRelease ("v" <> printed)) QC.=== (Just version, Just version),
      runTest "what is no version is refused" $
        allFailures [assertEqual text Nothing (parseRelease text) | text <- ["", "v", "0.21.", ".21", "0..1", "latest", "0.21.0.0-rc1", "vv1", "-1", "0.21/../..", "1.99999999999999999999"]],
      runTest "the newest release is read from the page GitHub leads to" $
        allFailures
          [ assertEqual url expected (releaseOfTag url)
          | (url, expected) <-
              [ ("https://github.com/Novavero-AI/nova-nix/releases/tag/v0.21.0.0", Just (makeVersion [0, 21, 0, 0])),
                ("https://github.com/Novavero-AI/nova-nix/releases", Nothing),
                ("https://github.com/Novavero-AI/nova-nix/releases/latest", Nothing),
                ("https://example.org/releases/tag/v0.21.0.0", Nothing)
              ]
          ],
      runTest "a file's hash is the one line of the list that names it" $
        let digest = sha256Digest "archive"
            hex = sha256Hex "archive"
            other = sha256Hex "other"
         in allFailures
              [ assertEqual label expected (listedHash "a.zip" list)
              | (label, expected, list) <-
                  [ ("text mode", Just digest, other <> "  b.zip\n" <> hex <> "  a.zip\n"),
                    ("binary mode, with carriage returns", Just digest, hex <> " *a.zip\r\n" <> other <> " *b.zip\r\n"),
                    ("upper case", Just digest, T.toUpper hex <> "  a.zip\n"),
                    ("not listed", Nothing, other <> "  b.zip\n"),
                    ("listed twice", Nothing, hex <> "  a.zip\n" <> other <> "  a.zip\n"),
                    ("part of another name", Nothing, hex <> "  a.zip.sig\n"),
                    ("no hash", Nothing, "archive  a.zip\n")
                  ]
              ],
      runTestM "a release is taken only with the hash it lists" $ do
        let version = makeVersion [1, 2]
            serve files url = pure (maybe (Left "HTTP error 404") Right (Map.lookup url files))
            place name = "https://github.com/Novavero-AI/nova-nix/releases/download/v1.2/" <> name
            listing = (place "SHA256SUMS", TE.encodeUtf8 (sha256Hex "archive" <> "  a.zip\n"))
            taken files = findRelease (serve files) "a.zip" version >>= either (pure . Left) (downloadRelease (serve files))
        right <- taken (Map.fromList [listing, (place "a.zip", "archive")])
        wrong <- taken (Map.fromList [listing, (place "a.zip", "changed")])
        unlisted <- taken (Map.fromList [(place "SHA256SUMS", "")])
        missing <- taken Map.empty
        pure $
          assertEqual "the right bytes" (Right "archive") right
            `andThen` assertEqual "other bytes" (Left (place "a.zip" <> " does not have the hash that the release lists for it")) wrong
            `andThen` assertLeft "an archive that is not listed" unlisted
            `andThen` assertEqual "a release that is not there" (Left "cannot find nova-nix 1.2: HTTP error 404") missing,
      runTestM "a program is the release only if it runs and says so" $ do
        let says = programSays running
            printed = "nova-nix 0.23.0.0\n"
        absent <- saysRelease running ("nowhere" </> "nova-nix" <.> Dir.exeExtension)
        pure $
          assertEqual "the release" (Right ()) (says (Right (ExitSuccess, printed, "")))
            `andThen` assertEqual "another one" (Left "nova-nix 0.23.0.0 does not run on this machine, so nothing was changed: nova-nix 0.22.0.0") (says (Right (ExitSuccess, "nova-nix 0.22.0.0\n", "")))
            `andThen` assertLeft "one that fails after saying so" (says (Right (ExitFailure 1, printed, "")))
            `andThen` assertLeft "one that cannot be started" (says (Left (userError "refused")))
            `andThen` assertLeft "none" absent,
      runTestM "a program that says it is the release is, whatever bytes it writes besides" $ do
        tmpBase <- Dir.getTemporaryDirectory
        let root = tmpBase </> "nova-nix-test-release"
            speaks = root </> "speaks"
        bracket_ (forceRemoveIfExists root *> Dir.createDirectoryIfMissing True root) (forceRemoveIfExists root) $ do
          BS.writeFile speaks "#!/bin/sh\nprintf 'nova-nix 0.23.0.0\\n'\nprintf '\\377' >&2\n"
          Dir.getPermissions speaks >>= Dir.setPermissions speaks . Dir.setOwnerExecutable True
          -- Windows runs no such script.
          case currentHost of
            WindowsHost -> pure Pass
            PosixHost -> assertEqual "the answer" (Right ()) <$> saysRelease running speaks
    ]
  where
    running :: Version
    running = makeVersion [0, 23, 0, 0]
