-- | Tests of signing keys as @key generate-secret@ and
-- @key convert-secret-to-public@ make and read them ("Nix.Key").
module Test.Key
  ( testKeys,
  )
where

import Control.Exception (bracket_, try)
import Control.Monad (void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Either (fromLeft)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.IO.Exception (IOException (..))
import Nix.Daemon.Protocol (renderSignature)
import Nix.Environment (argumentBytes)
import Nix.Hash (hexToBytes)
import Nix.Key (ColonBase64Refusal (..), KeyRefusal (..), generateSecretKey, keyRefusalMessage, parseColonBase64, parseSecretKey, parseSignature, refusedKeyReport, renderColonBase64, renderPublicKey, renderSecretKey, sigBytes, sigKeyName, signDetached, signingKeys, trustedKeys)
import Nix.Push.Directory (narInfoFingerprint)
import qualified NovaCache.NarInfo as NarInfo
import qualified NovaCache.Signing as Signing
import System.Directory (createDirectoryIfMissing, createFileLink, getTemporaryDirectory)
import System.FilePath ((</>))
import qualified System.Info as SI
import Test.Harness (TestResult (..), andThen, assertEqual, assertRight, forceRemoveIfExists, runTest, runTestM)
import qualified Test.QuickCheck as QC

-- | Keys: upstream's own example of a secret key and the public key its
-- documentation prints for it, the keys a generation makes, which push
-- signs with and a substituter verifies under the converted key, the
-- spelling read back, each refusal in upstream's words, a key's signature
-- as upstream's signer makes it, and the keys a build signs with read
-- from the files secret-key-files names.
testKeys :: IO [Bool]
testKeys = do
  putStrLn "key"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-key"
      pathBytes path = argumentBytes path >>= maybe (ioError (userError ("'" <> path <> "' has no spelling as bytes"))) pure
      keyFileWith name contents = do
        let path = root </> name
        BS.writeFile path contents
        pathBytes path
  bracket_ (forceRemoveIfExists root >> createDirectoryIfMissing True root) (forceRemoveIfExists root) $
    sequence
      [ -- The pair in upstream's documentation of nix key
        -- convert-secret-to-public, read as its example reads it, from
        -- echo, with the line feed echo adds.
        runTest "upstream's example secret key gives the public key upstream's documentation prints for it, a line feed after it read" $
          assertRight "read" (parseSecretKey (upstreamSecret <> "\n")) $ \secretKey ->
            assertEqual "public key" "cache.example.org-0:tVeHVMaFaKi8lieGBErmScEOuxlSJLA7eO6IPrT1VGc=" (renderPublicKey secretKey)
              `andThen` assertEqual "secret key" upstreamSecret (renderSecretKey secretKey),
        runTestM "a generated key is its name, a colon and 88 characters of base64, and two are not the same" $ do
          first <- renderSecretKey <$> generateSecretKey "cache.example.org-1"
          second <- renderSecretKey <$> generateSecretKey "cache.example.org-1"
          pure $
            assertEqual "shape" (Just 88) (BS.length <$> BS.stripPrefix "cache.example.org-1:" first)
              `andThen` assertEqual "different" True (first /= second),
        -- The converted key is the generated key's second half, so the
        -- signature verifies under it only if that half is the public key
        -- of the seed the signature is made with.
        runTestM "a generated key read from its file, as a push and a build read one, signs a narinfo, and the signature verifies under its converted public key" $ do
          secretKey <- generateSecretKey "cache.example.org-1"
          keyFile <- keyFileWith "secret-key" (renderSecretKey secretKey)
          loaded <- signingKeys [keyFile]
          pure $ case loaded of
            Right [pushKey] ->
              assertRight "public key" (Signing.parsePublicKey (TE.decodeLatin1 (renderPublicKey secretKey))) $ \publicKey ->
                assertEqual "verified" True (Signing.verify publicKey narInfo (TE.decodeLatin1 (renderSignature (signDetached pushKey (narInfoFingerprint narInfo)))))
            other -> Fail ("expected the one key, got: " <> T.pack (show (map renderSecretKey <$> other))),
        holds "a key's spelling reads back as itself, its public key its name and its last 32 bytes" $
          QC.forAll ((,) <$> keyName <*> QC.vectorOf 64 QC.arbitrary) $ \(name, bytes) ->
            let spelled = renderColonBase64 name (BS.pack bytes)
             in case parseSecretKey spelled of
                  Right secretKey ->
                    renderSecretKey secretKey QC.=== spelled
                      QC..&&. renderPublicKey secretKey QC.=== renderColonBase64 name (BS.pack (drop 32 bytes))
                  Left refusal -> QC.counterexample (show refusal) False,
        runTest "a spelling with no colon, no name or no bytes is corrupt, and one with a byte outside base64 is refused for that byte" $
          assertEqual
            "read"
            [ Left ColonBase64Corrupt,
              Left ColonBase64Corrupt,
              Left ColonBase64Corrupt,
              Left ColonBase64Corrupt,
              Left ColonBase64Corrupt,
              Left (ColonBase64BadCharacter 0x40),
              Right ("k", "\0\0"),
              Right ("k", "\0\0")
            ]
            (map parseColonBase64 ["key", ":AAAA", "k:", "k:=AAAA", "k:A", "k:AA@A", "k:AAA=@", "k:A\nAA\n"]),
        runTest "a refused key is reported as upstream's command reports it, with the trace it adds while decoding" $
          assertEqual
            "messages"
            [ traced "key is corrupt",
              traced "key is corrupt",
              "error: secret key is not valid",
              "error: secret key is not valid",
              "error: secret key is not valid"
            ]
            ( map
                (either keyRefusalMessage (const "read") . parseSecretKey)
                [ "no-colon",
                  ":" <> upstreamBase64,
                  "k:AAAA",
                  renderColonBase64 "k" (BS.replicate 63 0),
                  renderColonBase64 "k" (BS.replicate 65 0)
                ]
            ),
        -- nix key convert-secret-to-public of 2.24.14, 2.34.9 and 2.36.0
        -- ends its report with this reason for each of these keys, off a
        -- terminal and on one.
        runTest "a key with a byte outside base64 is refused in upstream's words, which show no character whatever the byte" $
          assertEqual
            "messages"
            (replicate 6 (traced "invalid character in Base64 string: ''"))
            ( map
                (either keyRefusalMessage (const "read") . parseSecretKey)
                [ "k:" <> BS.take 86 upstreamBase64 <> "\r\n",
                  outsideBase64 " ",
                  outsideBase64 "@",
                  outsideBase64 "'",
                  outsideBase64 "\xff",
                  outsideBase64 "\xc3\xa9"
                ]
            ),
        -- What nix path-info of 2.34.9 and 2.36.0 says of a narinfo whose
        -- Sig is each; 2.24.9 keeps a signature as text until it checks
        -- one.
        runTest "a signature that does not read is refused in upstream's words, which show no character for a byte outside base64" $
          assertEqual
            "messages"
            (replicate 3 (Left "signature is corrupt") <> replicate 3 (Left "invalid character in Base64 string: ''"))
            (map (void . parseSignature) ["nocolon", ":AAAA", "k:", "k:AA@A", "k:AA A", "k:AA\xff\&A"]),
        runTest "what follows a padded key's base64 is not read, so a carriage return or a space after it is let be" $
          assertEqual
            "public keys"
            (replicate 2 (Right "cache.example.org-0:tVeHVMaFaKi8lieGBErmScEOuxlSJLA7eO6IPrT1VGc="))
            (map (fmap renderPublicKey . parseSecretKey) [upstreamSecret <> "\r\n", upstreamSecret <> " x"]),
        runTest "a key of the wrong size is refused as such, not as an unreadable one" $
          assertEqual "refusal" (Left SecretKeyNotValid) (void (parseSecretKey "k:AAAA")),
        -- RFC 8032's test vector TEST SHA(abc), section 7.1, which
        -- upstream's own tests sign with its signer (local-keys.cc).
        runTest "a secret key signs as upstream's signer does, giving RFC 8032's signature under the key's name" $
          case traverse hexToBytes [rfcSeed, rfcPublicKey, rfcMessage, rfcSignature] of
            Just [seed, publicKey, message, expected] ->
              assertRight "read" (parseSecretKey (renderColonBase64 "test" (seed <> publicKey))) $ \secretKey ->
                let signature = signDetached secretKey message
                 in assertEqual "name" "test" (sigKeyName signature) `andThen` assertEqual "bytes" expected (sigBytes signature)
            _ -> Fail "the test vector is not hex",
        -- Upstream reads every trusted public key before it reads
        -- secret-key-files, and its trace shows a public key's spelling
        -- but never a secret key's (getDefaultPublicKeys in keys.cc and
        -- Key::Key in local-keys.cc at 2.36.0).
        runTestM "a trusted public key that does not read refuses the keys before any file is read, in upstream's words, its trace showing the key" $ do
          corrupt <- keyFileWith "corrupt-trusted" "not a key\n"
          refusals <- traverse (fmap (either refusedKeyReport (const "read")) . uncurry trustedKeys) [(["nocolon"], [corrupt]), (["k:"], []), (["k:AAAA"], []), ([], [corrupt])]
          pure $
            assertEqual
              "reports"
              [ publicTraceReport "nocolon" "key is corrupt",
                publicTraceReport "k:" "key is corrupt",
                "public key is not valid",
                traceReport "key is corrupt"
              ]
              refusals,
        runTestM "a trusted public key that reads is trusted under its name and bytes" $
          assertEqual "keys" (Right [upstreamPublic]) . fmap (map Signing.renderPublicKey) <$> trustedKeys [TE.encodeUtf8 upstreamPublic] [],
        runTestM "a build signs with the key in each file secret-key-files names, in order, and with none when it names none" $ do
          keys <- traverse generateSecretKey ["cache.example.org-1", "cache.example.org-2"]
          files <- traverse (\(number, key) -> keyFileWith ("key-" <> show number) (renderSecretKey key)) (zip [1 :: Int ..] keys)
          signing <- signingKeys files
          none <- signingKeys []
          pure $
            assertEqual "read" (Right (map renderSecretKey keys)) (map renderSecretKey <$> signing)
              `andThen` assertEqual "none" (Right []) (map renderSecretKey <$> none),
        -- Upstream reads each file whole and as one key as it signs a path,
        -- and throws on the first it cannot read or that holds no key
        -- (Store::signPathInfo in store-api.cc, readFile in
        -- file-system.cc and file-descriptor.cc, at 2.36.0).
        runTestM "the first file secret-key-files names that cannot be read or holds no key refuses the keys, in upstream's words" $ do
          good <- generateSecretKey "cache.example.org-1" >>= keyFileWith "good" . renderSecretKey
          corrupt <- keyFileWith "corrupt" "not a key\n"
          short <- keyFileWith "short" "k:AAAA"
          let missingPath = root </> "missing"
          missing <- pathBytes missingPath
          reason <- either (TE.encodeUtf8 . T.pack . ioe_description) (const "read") <$> try (BS.readFile missingPath)
          refusals <- traverse (fmap (fromLeft "read") . signingKeys) [[good, corrupt, short], [good, short, corrupt], [missing, corrupt]]
          pure $
            assertEqual
              "refusals"
              [ traceReport "key is corrupt",
                "secret key is not valid",
                "opening file \"" <> missing <> "\": " <> reason
              ]
              refusals,
        -- A name that is not UTF-8 is a name on Unix, of a file that is not
        -- there; on Windows it has no UTF-16 form, so it names no file, and
        -- nova-nix refuses it in its own words.
        runTestM "a file secret-key-files names whose name is not UTF-8 refuses the keys, on Windows as naming no file" $ do
          directory <- pathBytes root
          -- The host's reason for a file that is not there.
          reason <- either (TE.encodeUtf8 . T.pack . ioe_description) (const "read") <$> try (BS.readFile (root </> "missing"))
          let name = directory <> "/\xff"
              expected
                | SI.os == "mingw32" = "opening file \"" <> name <> "\": its name is not valid UTF-8, so it names no Windows file"
                | otherwise = "opening file \"" <> name <> "\": " <> reason
          assertEqual "refusal" (Left expected) . fmap (map renderSecretKey) <$> signingKeys [name],
        -- Upstream on Unix opens a directory and fails to read it in the
        -- 64 KiB it reads at a time; GHC refuses to open one.  On Windows
        -- the refusal is the open's, with the host's reason.
        runTestM "a directory secret-key-files names refuses the keys, on Unix as upstream's first read of it fails" $ do
          directory <- pathBytes root
          reason <- either (TE.encodeUtf8 . T.pack . ioe_description) (const "read") <$> try (BS.readFile root)
          let expected
                | SI.os == "mingw32" = "opening file \"" <> directory <> "\": " <> reason
                | otherwise = "read of 65536 bytes: Is a directory"
          assertEqual "refusal" (Left expected) . fmap (map renderSecretKey) <$> signingKeys [directory],
        -- Linux opens a process's memory as a file whose read at its start
        -- fails, as nothing is mapped at address 0; upstream refuses the
        -- read in its words, which name no file.
        runTestM "on Linux a file secret-key-files names whose read fails refuses the keys as upstream's read of it fails" $
          if SI.os /= "linux"
            then pure Pass
            else do
              let link = root </> "unreadable-key"
              createFileLink "/proc/self/mem" link
              spelled <- pathBytes link
              assertEqual "refusal" (Left "read of 65536 bytes: Input/output error") . fmap (map renderSecretKey) <$> signingKeys [spelled]
      ]
  where
    rfcSeed = "833fe62409237b9d62ec77587520911e9a759cec1d19755b7da901b96dca3d42"
    rfcPublicKey = "ec172b93ad5e563bf4932c70e1245034c35467ef2efd4d64ebf819683467e2bf"
    rfcMessage = "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f"
    rfcSignature = "dc2a4459e7369633a52b1bf277839a00201009a3efbf3ecb69bea2186c26b58909351fc9ac90b3ecfdfbc7c66431e0303dca179c138ac17ad9bef1177331a704"
    upstreamBase64 = "E7lAO+MsPwTFfPXsdPtW8GKui/5ho4KQHVcAGnX+Tti1V4dUxoVoqLyWJ4YESuZJwQ67GVIksDt47og+tPVUZw=="
    upstreamSecret = "cache.example.org-0:" <> upstreamBase64
    outsideBase64 bytes = "k:" <> BS.take 40 upstreamBase64 <> bytes <> BS.drop 40 upstreamBase64
    traced message = "error:\n       " <> TE.encodeUtf8 (T.singleton '\x2026') <> " while decoding key named ''\n\n       error: " <> message
    traceReport message = "\n" <> TE.encodeUtf8 (T.singleton '\x2026') <> " while decoding key named ''\n\nerror: " <> message
    publicTraceReport spelled message = "\n" <> TE.encodeUtf8 (T.singleton '\x2026') <> " while decoding key named '' with raw value '" <> spelled <> "'\n\nerror: " <> message
    upstreamPublic = "cache.example.org-0:tVeHVMaFaKi8lieGBErmScEOuxlSJLA7eO6IPrT1VGc="
    keyName = BS8.pack <$> QC.listOf1 (QC.elements (['a' .. 'z'] <> ['0' .. '9'] <> ".-"))
    holds label prop = runTestM label $ do
      result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
      pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
    narInfo =
      NarInfo.NarInfo
        { NarInfo.niStorePath = "/nix/store/" <> T.replicate 32 "a" <> "-signed",
          NarInfo.niUrl = "nar/a.nar",
          NarInfo.niCompression = "none",
          NarInfo.niFileHash = Nothing,
          NarInfo.niFileSize = Nothing,
          NarInfo.niNarHash = "sha256:1b8m03r63zqhnjf7l5wnldhh7c134ap5vpj0850ymkq1iyzicy5s",
          NarInfo.niNarSize = 120,
          NarInfo.niReferences = [],
          NarInfo.niDeriver = Nothing,
          NarInfo.niSigs = [],
          NarInfo.niCA = Nothing
        }
