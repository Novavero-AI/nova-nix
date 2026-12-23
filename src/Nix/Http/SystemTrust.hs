-- | Windows' judgement of a TLS server's certificate chain, which a
-- transfer on Windows takes in place of a comparison with the roots the
-- system's store holds: Windows adds a root it trusts to that store only
-- once a chain that needs it is verified through Windows
-- (@cbits\/nn_server_trust.h@).  Only Windows builds this module.
module Nix.Http.SystemTrust
  ( systemRefusals,
  )
where

import Control.Exception (Exception, bracket, throwIO)
import qualified Data.ByteString.Unsafe as BSU
import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import Data.X509 (CertificateChain (..), SignedCertificate, encodeSignedObject)
import Data.X509.Validation (FailedReason (..))
import Foreign.C.String (CWString, peekCWString, withCWString)
import Foreign.C.Types (CInt (..), CSize (..), CUChar (..), CULong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (withArrayLen)
import Foreign.Marshal.Utils (withMany)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import Numeric (showHex)
import System.Win32.Types (getErrorMessage, localFree)

foreign import ccall safe "nn_server_trust"
  c_serverTrust :: Ptr (Ptr CUChar) -> Ptr CSize -> CSize -> CWString -> Ptr CUChar -> CSize -> Ptr CULong -> IO CInt

-- | A chain's rejection that no t'FailedReason' names, shown as the
-- message alone.
newtype SystemRejection = SystemRejection String

instance Show SystemRejection where
  show (SystemRejection message) = message

instance Exception SystemRejection

-- | What @nn_server_trust@ answers of a chain Windows trusts, and of one
-- it refuses (@cbits\/nn_server_trust.h@); any other answer is of a chain
-- it could not judge.
serverTrusted, serverRefused :: CInt
serverTrusted = 0
serverRefused = 1

-- | Why Windows refuses the chain a server sent, leaf first, for the host
-- it was reached as, as the tls package's @onServerCertificate@ answers:
-- empty when Windows trusts it.  The trusted roots are the system's, or
-- the one certificate given.  A refusal that no t'FailedReason' names, and
-- a chain Windows could not judge, are thrown with Windows' message, which
-- the tls package gives as why it rejects the certificate.
systemRefusals :: Maybe SignedCertificate -> String -> CertificateChain -> IO [FailedReason]
systemRefusals _ _ (CertificateChain []) = pure [EmptyChain]
systemRefusals root host (CertificateChain certificates) =
  withMany withDer certificates $ \sent ->
    withMany withDer (maybeToList root) $ \roots ->
      withArrayLen (map fst sent) $ \count starts ->
        withArrayLen (map snd sent) $ \_ lengths ->
          withCWString host $ \name ->
            alloca $ \codeOut -> do
              let (rootStart, rootLength) = fromMaybe (nullPtr, 0) (listToMaybe roots)
              outcome <- c_serverTrust starts lengths (fromIntegral count) name rootStart rootLength codeOut
              peek codeOut >>= answer outcome
  where
    answer outcome code
      | outcome == serverTrusted = pure []
      | outcome == serverRefused = maybe (rejected "Windows refuses it" code) (\reason -> pure [reason]) (refusalReason host code)
      | otherwise = rejected "Windows could not judge it" code

-- | A certificate's DER, as the C function reads it.
withDer :: SignedCertificate -> ((Ptr CUChar, CSize) -> IO a) -> IO a
withDer certificate use =
  BSU.unsafeUseAsCStringLen (encodeSignedObject certificate) $ \(start, size) ->
    use (castPtr start, fromIntegral size)

-- | The reason the tls package has for an error of Windows' SSL policy,
-- where it has one.
refusalReason :: String -> CULong -> Maybe FailedReason
refusalReason host code
  | code `elem` [certUntrustedRoot, certChaining, certUntrustedCa] = Just UnknownCA
  -- Also what Windows answers of a certificate not yet valid.
  | code == certExpired = Just Expired
  | code == certNameMismatch = Just (NameMismatch host)
  | otherwise = Nothing

certExpired, certUntrustedRoot, certChaining, certNameMismatch, certUntrustedCa :: CULong
certExpired = 0x800B0101
certUntrustedRoot = 0x800B0109
certChaining = 0x800B010A
certNameMismatch = 0x800B010F
certUntrustedCa = 0x800B0112

-- | Reject a chain with Windows' own message for the code, and the code.
rejected :: String -> CULong -> IO a
rejected what code = do
  message <- bracket (getErrorMessage (fromIntegral code)) localFree $ \text ->
    if text == nullPtr then pure "" else dropWhileEnd isSpace <$> peekCWString text
  throwIO (SystemRejection (what <> ": " <> message <> " (0x" <> showHex code ")"))
