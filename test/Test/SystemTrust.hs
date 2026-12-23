{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Who judges a TLS server's certificate chain: the roots
-- @SSL_CERT_FILE@ and @SSL_CERT_DIR@ name where one is set, and the
-- system otherwise.  On Windows also Windows' own judgement
-- ("Nix.Http.SystemTrust"), against the system's roots, and against one
-- root given for the judgement alone, so no certificate is added to a
-- store of the machine's.
module Test.SystemTrust
  ( testSystemTrust,
  )
where

import Control.Exception (bracket, try)
import qualified Data.Text as T
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types.Status (statusCode)
import qualified Network.TLS as TLS
import Nix.Http (withTransfer)
import Nix.Http.Manager.Internal (managerFor, newTransferManagers, systemTrust)
import Nix.Http.Timeout (TransferTimeouts (..))
import System.Directory (copyFile, createDirectory, getTemporaryDirectory, removePathForcibly)
import System.FilePath ((</>))
import Test.Harness (TestResult (..), assertEqual, runTestM)
import Test.Proxy (withOnlyVariables)
import Test.Timeout (readRequestHead, withTlsServerAs)
#if defined(mingw32_HOST_OS)
import Control.Exception (SomeException)
import Data.X509 (CertificateChain (..), SignedCertificate)
import Data.X509.File (readSignedObject)
import Data.X509.Validation (FailedReason (..))
import Nix.Http.SystemTrust (systemRefusals)
#endif

testSystemTrust :: IO [Bool]
testSystemTrust = do
  putStrLn "http/system-trust"
  (<>) <$> testChosenRoots <*> testWindowsJudgement

-- | A server whose chain leads to a root no system holds, reached through
-- managers that judge as the system's do.
testChosenRoots :: IO [Bool]
testChosenRoots =
  bracket makeRootDirectory removePathForcibly $ \directory ->
    withTlsServerAs "system-leaf.pem" "system-leaf-key.pem" id serve $ \url -> do
      let answer settings = withOnlyVariables ["SSL_CERT_FILE", "SSL_CERT_DIR"] settings $ do
            manager <- newTransferManagers systemTrust >>= (`managerFor` TransferTimeouts 15 30)
            request <- HTTP.parseRequest (T.unpack url)
            try (withTransfer request manager (pure . statusCode . HTTP.responseStatus))
          trusted label settings = runTestM label $ do
            outcome <- answer settings
            pure $ case outcome of
              Right status -> assertEqual "status" 200 status
              Left (failure :: HTTP.HttpException) -> Fail ("refused: " <> T.pack (show failure))
      sequence
        [ runTestM "a chain to a root the system does not hold is refused" $ do
            outcome <- answer []
            pure $ case outcome of
              Right status -> Fail ("answered " <> T.pack (show status))
              Left (failure :: HTTP.HttpException)
                | "UnknownCa" `T.isInfixOf` T.pack (show failure) -> Pass
                | otherwise -> Fail ("refused as " <> T.pack (show failure)),
          trusted "SSL_CERT_FILE chooses the roots" [("SSL_CERT_FILE", rootFile)],
          trusted "SSL_CERT_DIR chooses the roots" [("SSL_CERT_DIR", directory)]
        ]
  where
    rootFile = "test" </> "data" </> "tls" </> "system-root.pem"
    makeRootDirectory = do
      temporary <- getTemporaryDirectory
      let directory = temporary </> "nova-nix-test-roots"
      removePathForcibly directory
      createDirectory directory
      copyFile rootFile (directory </> "root.pem")
      pure directory
    serve _ context = do
      readRequestHead context
      TLS.sendData context "HTTP/1.1 200 OK\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
      TLS.bye context

-- | Windows' judgement, which elsewhere there is none of.
testWindowsJudgement :: IO [Bool]
#if defined(mingw32_HOST_OS)
testWindowsJudgement = do
  loopback <- certificate "loopback-cert.pem"
  root <- certificate "system-root.pem"
  leaf <- certificate "system-leaf.pem"
  expired <- certificate "system-expired-leaf.pem"
  clientOnly <- certificate "system-client-leaf.pem"
  let judged trusted host chain = systemRefusals trusted host (CertificateChain chain)
      expecting label expected judgement =
        runTestM label (assertEqual "reasons" expected <$> judgement)
  sequence
    [ expecting "a self-signed certificate is refused by the system's roots" [UnknownCA] (judged Nothing "127.0.0.1" [loopback]),
      expecting "an empty chain is refused" [EmptyChain] (judged Nothing "trust.test" []),
      expecting "a chain to the given root is trusted for its DNS name" [] (judged (Just root) "trust.test" [leaf]),
      expecting "and for its IPv4 address" [] (judged (Just root) "127.0.0.1" [leaf]),
      expecting "and for its IPv6 address" [] (judged (Just root) "::1" [leaf]),
      expecting "a host the leaf does not name is refused" [NameMismatch "other.test"] (judged (Just root) "other.test" [leaf]),
      expecting "an address the leaf does not name is refused" [NameMismatch "127.0.0.2"] (judged (Just root) "127.0.0.2" [leaf]),
      expecting "an expired leaf is refused" [Expired] (judged (Just root) "trust.test" [expired]),
      expecting "a chain to another root is refused" [UnknownCA] (judged (Just loopback) "trust.test" [leaf]),
      runTestM "a refusal with no reason of the tls package's is raised in Windows' words, with its code" $ do
        outcome <- try (judged (Just root) "trust.test" [clientOnly])
        pure $ case outcome of
          Left (failure :: SomeException)
            | "Windows refuses it: " `T.isPrefixOf` T.pack (show failure), "(0x800b0110)" `T.isSuffixOf` T.pack (show failure) -> Pass
            | otherwise -> Fail ("raised " <> T.pack (show failure))
          Right reasons -> Fail ("expected a rejection, got " <> T.pack (show reasons))
    ]

-- | The first certificate of a file under @test\/data\/tls@.
certificate :: FilePath -> IO SignedCertificate
certificate name = do
  certificates <- readSignedObject ("test" </> "data" </> "tls" </> name)
  case certificates of
    first : _ -> pure first
    [] -> ioError (userError ("no certificate in " <> name))
#else
testWindowsJudgement = pure []
#endif
