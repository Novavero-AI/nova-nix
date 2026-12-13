{-# LANGUAGE LambdaCase #-}

-- | Signing keys as upstream spells, reads and makes them, for
-- @key generate-secret@ and @key convert-secret-to-public@, the
-- signatures a secret key makes ('signDetached'), the public keys a store
-- trusts ('trustedKeys'), and the secret keys it signs the paths it builds
-- with, and a push to a directory the narinfos it writes ('signingKeys').
--
-- A key, like a signature, is spelled as a name, a colon and the base64 of
-- its bytes ('parseColonBase64').  An Ed25519 secret key is 64 bytes: the
-- seed it was made from and then the public key of that seed, as libsodium
-- lays one out, and its public key is read off as those last 32 bytes, as
-- upstream reads it, rather than derived again from the seed.  The two
-- agree for every key 'generateSecretKey' makes; for a key whose halves do
-- not match, the second half is what upstream prints and what it signs
-- with.
--
-- Names and keys are bytes from end to end: a name is whatever the command
-- line or standard input gave, and is printed back unchanged.
module Nix.Key
  ( -- * The spelling of keys and signatures
    ColonBase64Refusal (..),
    parseColonBase64,
    colonBase64Message,
    renderColonBase64,

    -- * Secret keys
    SecretKey,
    ed25519SeedBytes,
    KeyRefusal (..),
    keyRefusalReason,
    keyRefusalMessage,
    KeySpelling (..),
    RefusedKey (..),
    refusedKeyTrace,
    refusedKeyReport,
    parseSecretKey,
    parsePublicKey,
    generateSecretKey,
    renderSecretKey,
    renderPublicKey,

    -- * Signatures
    Signature,
    signatureFromParts,
    sigKeyName,
    sigBytes,
    parseSignature,
    renderSignature,
    signDetached,
    addSignatures,

    -- * The keys a store trusts
    trustedKeys,
    verifyingKey,

    -- * The keys a store signs with
    signingKeys,
  )
where

import Control.Exception (try)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Crypto.Error (CryptoFailable (..))
import qualified Crypto.PubKey.Ed25519 as Ed25519
import Data.Bifunctor (bimap, first)
import qualified Data.ByteArray as BA
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Maybe (catMaybes, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Foreign.C.Error (eISDIR, errnoToIOError)
import GHC.IO.Exception (IOErrorType (InappropriateType), IOException (..))
import Nix.ErrorText (errorPrefix, traceMarker)
import Nix.Hash (base64ToBytes)
import Nix.HostPath (hostPathFromBytes)
import Nix.Logger (indentedUnder)
import qualified NovaCache.Base64 as B64
import qualified NovaCache.Signing as Signing
import qualified System.Directory.OsPath as OsDir
import qualified System.Info
import qualified System.OsPath as OP

-- ---------------------------------------------------------------------------
-- The spelling of keys and signatures
-- ---------------------------------------------------------------------------

-- | Why a spelling is not a name, a colon and base64.
data ColonBase64Refusal
  = -- | It has no colon, nothing before its first colon, or no bytes
    -- after it.
    ColonBase64Corrupt
  | -- | Its base64 holds this byte, which base64 does not.
    ColonBase64BadCharacter !Word8
  deriving (Eq, Show)

-- | A name and the bytes its base64 gives, from a spelling, as upstream
-- reads a key or a signature: the name is what comes before the first
-- colon and must not be empty, and the base64 after it is read as
-- 'base64ToBytes' reads it, up to its first @=@ and skipping line feeds,
-- and must give at least one byte.
parseColonBase64 :: ByteString -> Either ColonBase64Refusal (ByteString, ByteString)
parseColonBase64 spelled = case BS.break (== colonByte) spelled of
  (name, rest)
    | not (BS.null name),
      Just encoded <- BS.stripPrefix (BS.singleton colonByte) rest ->
        -- Latin-1 gives each byte a character of its own, so a byte
        -- outside base64 is a character outside it.
        case base64ToBytes (TE.decodeLatin1 encoded) of
          Just bytes
            | not (BS.null bytes) -> Right (name, bytes)
            | otherwise -> Left ColonBase64Corrupt
          Nothing -> Left (maybe ColonBase64Corrupt ColonBase64BadCharacter (BS.find (not . readAsBase64) (BS.takeWhile (/= paddingByte) encoded)))
  _ -> Left ColonBase64Corrupt

-- | What upstream says of a refused spelling of the named kind (@key@ or
-- @signature@), as its logger writes it.  A byte outside base64 is not
-- shown between the quotes, whatever it is: upstream formats it with @%c@
-- (@base64::decode@ in base-n.cc at 2.36.0) as an argument its error
-- colours, that conversion keeps only the first character of the coloured
-- argument, the escape, and the logger drops an escape that starts no
-- colour, on a terminal and off one.
colonBase64Message :: Text -> ColonBase64Refusal -> Text
colonBase64Message kind refusal = case refusal of
  ColonBase64Corrupt -> kind <> " is corrupt"
  ColonBase64BadCharacter _ -> "invalid character in Base64 string: ''"

-- | A name and bytes spelled as upstream spells a key or a signature: the
-- name, a colon and the padded base64 of the bytes.
renderColonBase64 :: ByteString -> ByteString -> ByteString
renderColonBase64 name bytes = name <> BS.singleton colonByte <> TE.encodeUtf8 (B64.encode bytes)

-- | Whether upstream's base64 reader takes a byte before the padding: one
-- of the standard alphabet, or a line feed, which it skips.
readAsBase64 :: Word8 -> Bool
readAsBase64 byte =
  (byte >= 0x41 && byte <= 0x5a)
    || (byte >= 0x61 && byte <= 0x7a)
    || (byte >= 0x30 && byte <= 0x39)
    || byte `elem` [0x2b, 0x2f, 0x0a]

-- | The byte that ends a key's or a signature's name.
colonByte :: Word8
colonByte = 0x3a

-- | The byte at which base64 reading stops.
paddingByte :: Word8
paddingByte = 0x3d

-- ---------------------------------------------------------------------------
-- Secret keys
-- ---------------------------------------------------------------------------

-- | An Ed25519 secret key and its name: the seed it signs with, and the
-- public key after the seed in the 64 bytes libsodium lays a secret key
-- out in, which is the key's public key as upstream reads it and signs
-- with it ('signDetached'), whether or not it is the seed's.  Only
-- 'parseSecretKey' and 'generateSecretKey' make one.
data SecretKey = SecretKey !ByteString !Ed25519.SecretKey !Ed25519.PublicKey

-- | The bytes of an Ed25519 seed, the first of a secret key's,
-- libsodium's @crypto_sign_SEEDBYTES@.
ed25519SeedBytes :: Int
ed25519SeedBytes = 32

-- | The bytes of an Ed25519 public key, the last of a secret key's,
-- libsodium's @crypto_sign_PUBLICKEYBYTES@.
ed25519PublicKeyBytes :: Int
ed25519PublicKeyBytes = 32

-- | Why a key, secret or public, does not read.
data KeyRefusal
  = -- | It is not a name, a colon and base64.
    KeyUnreadable !ColonBase64Refusal
  | -- | Its bytes are not 64.
    SecretKeyNotValid
  | -- | A public key's bytes are not 32.
    PublicKeyNotValid
  deriving (Eq, Show)

-- | Why upstream refuses a key, in its words, without the trace it adds
-- to a key that is not a name, a colon and base64.
keyRefusalReason :: KeyRefusal -> Text
keyRefusalReason (KeyUnreadable unreadable) = colonBase64Message "key" unreadable
keyRefusalReason SecretKeyNotValid = "secret key is not valid"
keyRefusalReason PublicKeyNotValid = "public key is not valid"

-- | A refused secret key as upstream's command reports it on standard
-- error where that is not a terminal, without the final line feed: its
-- report ('refusedKeyReport') under an @error:@ lead, each line after the
-- first indented by that lead's width ('indentedUnder').
keyRefusalMessage :: KeyRefusal -> ByteString
keyRefusalMessage = indentedUnder (TE.encodeUtf8 errorPrefix) . refusedKeyReport . RefusedKey SpellingHidden

-- | What upstream's trace shows of a key it cannot decode (@Key::Key@ in
-- local-keys.cc at 2.36.0).
data KeySpelling
  = -- | Nothing: the key is a secret one.
    SpellingHidden
  | -- | The spelling of a public key, as given.
    SpellingShown !ByteString
  deriving (Eq, Show)

-- | A key that does not read: what upstream's trace shows of it, and why
-- it does not read.
data RefusedKey = RefusedKey !KeySpelling !KeyRefusal
  deriving (Eq, Show)

-- | The line of context upstream adds to a key that is not a name, a
-- colon and base64 ('decodingTrace').  A key of the wrong size has none.
refusedKeyTrace :: RefusedKey -> Maybe ByteString
refusedKeyTrace (RefusedKey spelling refusal) = case refusal of
  KeyUnreadable _ -> Just (decodingTrace spelling)
  SecretKeyNotValid -> Nothing
  PublicKeyNotValid -> Nothing

-- | The line of context upstream adds to a key it cannot decode, as it
-- decodes one: it names the key it has not yet read, so the name is
-- always empty, and then shows the key's spelling when it is a public
-- key's.
decodingTrace :: KeySpelling -> ByteString
decodingTrace spelling = "while decoding key named ''" <> shown
  where
    shown = case spelling of
      SpellingHidden -> ""
      SpellingShown spelled -> " with raw value '" <> spelled <> "'"

-- | Why upstream refuses a key, as the bytes of its error below the
-- @error:@ lead.  A key that is not a name, a colon and base64 fails with
-- its trace ('refusedKeyTrace') on a line of its own after an ellipsis,
-- then a blank line and the reason after an @error:@ of its own.  A key of
-- the wrong size fails with the reason alone.
refusedKeyReport :: RefusedKey -> ByteString
refusedKeyReport (RefusedKey spelling refusal) = case refusal of
  KeyUnreadable _ -> "\n" <> TE.encodeUtf8 traceMarker <> decodingTrace spelling <> "\n\n" <> TE.encodeUtf8 errorPrefix <> reason
  SecretKeyNotValid -> reason
  PublicKeyNotValid -> reason
  where
    reason = TE.encodeUtf8 (keyRefusalReason refusal)

-- | A secret key from its spelling, all of it as given, as upstream reads
-- one: 'parseColonBase64', then 64 bytes, a seed and a public key of 32
-- each.  Nothing around it is trimmed, but the base64 is read up to its
-- first @=@, so what follows a padded key, a line feed or a carriage
-- return, is not read, while a carriage return or a space before the
-- padding is refused and a line feed there skipped.
parseSecretKey :: ByteString -> Either KeyRefusal SecretKey
parseSecretKey spelled = do
  (name, bytes) <- first KeyUnreadable (parseColonBase64 spelled)
  -- crypton takes a seed of 32 bytes and a public key of 32, so both
  -- halves read exactly when the key is 64 bytes.
  case bimap Ed25519.secretKey Ed25519.publicKey (BS.splitAt ed25519SeedBytes bytes) of
    (CryptoPassed seed, CryptoPassed public) -> Right (SecretKey name seed public)
    _ -> Left SecretKeyNotValid

-- | A public key's name and bytes from its spelling, as upstream reads
-- one: 'parseColonBase64', then 32 bytes.
parsePublicKey :: ByteString -> Either KeyRefusal (ByteString, ByteString)
parsePublicKey spelled = do
  (name, bytes) <- first KeyUnreadable (parseColonBase64 spelled)
  if BS.length bytes == ed25519PublicKeyBytes
    then Right (name, bytes)
    else Left PublicKeyNotValid

-- | A new secret key with the given name: a seed from the system's source
-- of randomness and the public key of that seed, as libsodium's
-- @crypto_sign_keypair@ makes the key upstream generates.
generateSecretKey :: ByteString -> IO SecretKey
generateSecretKey name = do
  seed <- Ed25519.generateSecretKey
  pure (SecretKey name seed (Ed25519.toPublic seed))

-- | A secret key spelled as upstream spells one: its name, and its seed
-- and then its public key.
renderSecretKey :: SecretKey -> ByteString
renderSecretKey (SecretKey name seed public) = renderColonBase64 name (BA.convert seed <> BA.convert public)

-- | The public key of a secret key, spelled as upstream spells one: the
-- secret key's name and its last 32 bytes.
renderPublicKey :: SecretKey -> ByteString
renderPublicKey (SecretKey name _ public) = renderColonBase64 name (BA.convert public)

-- ---------------------------------------------------------------------------
-- Signatures
-- ---------------------------------------------------------------------------

-- | A signature: the name of the key that made it and its bytes, spelled
-- @name:base64@ ('renderSignature').  It is built by 'signatureFromParts',
-- by reading, and by a secret key signing ('signDetached').  One made from
-- parts or read reads back from its spelling, and so does one a key read
-- from its spelling makes, whose name is read as a signature's is.
data Signature = Signature !ByteString !ByteString
  deriving (Eq, Ord, Show)

-- | The name of the key that made a signature.
sigKeyName :: Signature -> ByteString
sigKeyName (Signature name _) = name

-- | A signature's bytes.
sigBytes :: Signature -> ByteString
sigBytes (Signature _ bytes) = bytes

-- | A signature from its key's name and its bytes: a name that is not
-- empty and has no colon, and bytes that are not empty, which is every
-- signature that reads back from its spelling.
signatureFromParts :: ByteString -> ByteString -> Maybe Signature
signatureFromParts name bytes
  | BS.null name || BS.elem colonByte name || BS.null bytes = Nothing
  | otherwise = Just (Signature name bytes)

-- | A signature from its spelling, as upstream reads one
-- ('parseColonBase64'): the name before the first colon, and the base64
-- after it, neither empty.
parseSignature :: ByteString -> Either Text Signature
parseSignature = either (Left . colonBase64Message "signature") (Right . uncurry Signature) . parseColonBase64

-- | A signature as upstream spells it, its bytes in padded base64.
renderSignature :: Signature -> ByteString
renderSignature (Signature name bytes) = renderColonBase64 name bytes

-- | A secret key's signature of the bytes given, as upstream's signer
-- makes one (@SecretKey::signDetached@ in local-keys.cc at 2.36.0), under
-- the key's name: libsodium's @crypto_sign_detached@, Ed25519 under the
-- key's seed with the public key the key carries as the one hashed with
-- the bytes.  That is crypton's @unsafeSign@: its @sign@ hashes the seed's
-- own public key, which for a key whose halves do not match is not the
-- one upstream hashes.  The hazard @sign@ guards against is libsodium's
-- too: two keys that share a seed under different public halves sign one
-- message with one nonce and two hashes, and the two signatures give the
-- seed's scalar away.
signDetached :: SecretKey -> ByteString -> Signature
signDetached (SecretKey name seed public) message = Signature name (BA.convert (Ed25519.unsafeSign seed public message))

-- | Signatures with each key's signature of the bytes given added, as
-- upstream signs a path with each of its signers, inserting each
-- signature into the set the path keeps (@ValidPathInfo::sign@ in
-- path-info.cc at 2.36.0): a key whose signature is there already adds
-- none.
addSignatures :: [SecretKey] -> ByteString -> Set.Set Signature -> Set.Set Signature
addSignatures keys message signatures = foldr (Set.insert . (`signDetached` message)) signatures keys

-- ---------------------------------------------------------------------------
-- The keys a store trusts
-- ---------------------------------------------------------------------------

-- | The keys a store trusts a path's signatures to be made with, as
-- upstream gathers them (@getDefaultPublicKeys@ in keys.cc at 2.36.0):
-- each public key spelled (upstream's @trusted-public-keys@), read as
-- 'parsePublicKey' reads one, then the public key of the secret key in
-- each file named (upstream's @secret-key-files@).  The first spelling
-- that does not read refuses them all, before any file is read.  A file
-- that cannot be read is passed over, as upstream passes one over, since
-- in a multi-user installation only the store's owner can read its key
-- files; one that does not hold a secret key refuses them all.  Of keys
-- that share a name only the first is kept, as upstream keeps one key a
-- name and checks a signature with the key its name names.  A key whose
-- name is not UTF-8 is left out ('verifyingKey').
trustedKeys :: [ByteString] -> [ByteString] -> IO (Either RefusedKey [Signing.PublicKey])
trustedKeys spelled files = case traverse publicKey spelled of
  Left refused -> pure (Left refused)
  Right given -> fmap (firstOfEachName . (catMaybes given ++) . mapMaybe (>>= verifyingKey)) . first (RefusedKey SpellingHidden) . sequence <$> traverse secretKeyFileHalf files
  where
    publicKey key = bimap (RefusedKey (SpellingShown key)) verifyingKey (parsePublicKey key)

-- | The public key of the secret key in a file named by the bytes given,
-- or nothing for a file that cannot be read.
secretKeyFileHalf :: ByteString -> IO (Either KeyRefusal (Maybe (ByteString, ByteString)))
secretKeyFileHalf spelled = either (const (Right Nothing)) (fmap (Just . publicHalf) . parseSecretKey) <$> readKeyFile spelled
  where
    publicHalf (SecretKey name _ public) = (name, BA.convert public)

-- | A key a signature is checked with, from its name and bytes: none for
-- a name that is not UTF-8, since no signature is read as one by a key so
-- named, so such a key verifies nothing.
verifyingKey :: (ByteString, ByteString) -> Maybe Signing.PublicKey
verifyingKey (name, bytes) = either (const Nothing) (Just . (`Signing.PublicKey` bytes)) (TE.decodeUtf8' name)

-- | The first key of each name, in the order given.
firstOfEachName :: [Signing.PublicKey] -> [Signing.PublicKey]
firstOfEachName = go Set.empty
  where
    go _ [] = []
    go seen (key : rest)
      | Signing.pkName key `Set.member` seen = go seen rest
      | otherwise = key : go (Set.insert (Signing.pkName key) seen) rest

-- ---------------------------------------------------------------------------
-- The keys a store signs with
-- ---------------------------------------------------------------------------

-- | The secret keys in the files named, upstream's @secret-key-files@, in
-- order, as upstream reads them to sign a path it built
-- (@Store::signPathInfo@ in store-api.cc at 2.36.0), and as its binary
-- cache store reads those its @secret-key@ and @secret-keys@ settings
-- name (@BinaryCacheStore@ in binary-cache-store.cc): each file whole, as
-- one key ('parseSecretKey').  Where 'trustedKeys' passes over a file it
-- cannot read, here the first file that cannot be read, or that holds no
-- key, refuses them all, with upstream's error as the bytes below its
-- @error:@ lead ('refusedKeyReport').  On Windows a file whose name is not
-- UTF-8 names no file, and is refused in nova-nix's own words
-- ('readKeyFile').
signingKeys :: [ByteString] -> IO (Either ByteString [SecretKey])
signingKeys = runExceptT . traverse (\spelled -> ExceptT ((>>= first (refusedKeyReport . RefusedKey SpellingHidden) . parseSecretKey) <$> readKeyFile spelled))

-- | The bytes of the file named by the bytes given, read whole, or why
-- not in upstream's words (@readFile@ in file-system.cc and
-- unix\/file-descriptor.cc at 2.36.0), the file named as it is named: the
-- failure to open it, or on Unix for a directory, which upstream opens and
-- then fails to read in the 64 KiB it reads at a time, where GHC refuses
-- to open one as of an inappropriate type.  On Windows a name that is not
-- UTF-8 has no UTF-16 form ('hostPathFromBytes'), so it names no file,
-- and its refusal is nova-nix's own, after upstream's opening words.
readKeyFile :: ByteString -> IO (Either ByteString ByteString)
readKeyFile spelled = case hostPathFromBytes spelled of
  Nothing -> pure (Left (opening <> "its name is not valid UTF-8, so it names no Windows file"))
  Just path ->
    try (OP.decodeFS path >>= BS.readFile) >>= \case
      Right bytes -> pure (Right bytes)
      Left err -> Left <$> refusal path err
  where
    opening = "opening file \"" <> spelled <> "\": "
    refusal path err = do
      directory <- if ioe_type err == InappropriateType && unixHost then OsDir.doesDirectoryExist path else pure False
      pure $
        if directory
          then "read of 65536 bytes: " <> reason (errnoToIOError "" eISDIR Nothing Nothing)
          else opening <> reason err
    reason = TE.encodeUtf8 . T.pack . ioe_description
    unixHost = System.Info.os /= "mingw32"
