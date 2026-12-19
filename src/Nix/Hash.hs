{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | Cryptographic hashing for the Nix store.
--
-- == How Nix uses hashes
--
-- Every store path is named by a hash. A store path like:
--
-- @\/nix\/store\/s66mzxpvicwk07gjbjfw9izjfa797vsw-hello-2.12.1@
--
-- That @s66mzx...@ hash encodes ALL inputs that went into building the
-- package: source code, compiler version, flags, dependencies (which are
-- themselves hashes).  Change any input and you get a different hash, a
-- different path, completely isolated from the original.
--
-- This is why Nix can have multiple versions of the same package installed
-- simultaneously without conflict. They live at different store paths
-- because their input hashes differ.
--
-- == Hash types in Nix
--
-- * __Input hash__ (derivation hash): SHA-256 of all build inputs.
--   Computed BEFORE building.  This is the hash in an input-addressed
--   output's store path; a fixed output's path hashes its declared
--   content instead ('makeFixedOutputPath').
-- * __Output hash__ (NAR hash): SHA-256 of the built output serialized
--   as a NAR archive.  Computed AFTER building.  Stored in the narinfo
--   for integrity verification.
-- * __File hash__: SHA-256 of the compressed @.nar.xz@ file.  For
--   network transfer integrity.
--
-- nova-cache already handles output hashes and file hashes.  This module
-- provides the shared hashing utilities, the @makeStorePath@ family that
-- constructs store paths exactly as C++ Nix does, and
-- the reading of a hash from each spelling upstream accepts.
module Nix.Hash
  ( -- * Shared hashing utilities
    sha256Hex,
    truncatedBase32,
    hashPlaceholder,
    byteToHex,
    hexToBytes,
    base64ToBytes,
    rawHashWithAlgo,
    IncrementalHash,
    hashInitWithAlgo,
    hashUpdateChunk,
    hashFinalizeBytes,
    ModuloHash,
    moduloHashInit,
    moduloHashUpdate,
    moduloHashFinalize,
    hashAlgoBytes,
    hexHashLen,
    nix32HashLen,
    base64HashLen,

    -- * Hash spellings
    sha256Algo,
    hashAlgoRefusal,
    parseHashAlgoOpt,
    parseHashAlgo,
    parseAnyHash,
    parseSriHash,
    parseNarHash,
    digestByLength,
    sriDigest,

    -- * Store path construction
    makeStorePath,
    makeTextPath,
    FileIngestionMethod (..),
    fileIngestionPrefix,
    makeFixedOutputPath,
    makeFixedOutputPathWithReferences,
    fixedOutputReferences,
    makeSourcePath,
    makeOutputPath,
    outputPathName,
    compressHash,
    sha256Digest,
    sha256LazyHex,
    bytesToHexText,

    -- * Re-exports from nova-cache
    hashBytes,
    formatNixHash,
    parseNixHash,
  )
where

import qualified Crypto.Hash as CH
import Data.Bifunctor (first)
import Data.Bits (shiftL, shiftR, xor, (.|.))
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (digitToInt, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, ord)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word8)
import Nix.ExperimentalFeature (blake3HashesFeature)
import Nix.Refusal (Refusal (..))
import Nix.Store.Path (BadStorePath (BadStorePath), StoreDir (..), StorePath, badStorePathText, checkStorePathName, defaultStoreDir, nix32DigitValue, storePathToText)
import Nix.Store.Path.Internal (StorePath (StorePath))
import qualified NovaCache.Base32 as Nix32
import NovaCache.Hash (formatNixHash, hashBytes, parseNixHash)
import Numeric (showHex)

-- | SHA-256 hex digest of a ByteString.
sha256Hex :: BS.ByteString -> Text
sha256Hex bs =
  let digest = CH.hash bs :: CH.Digest CH.SHA256
      bytes = BA.unpack digest
   in T.pack (concatMap byteToHex bytes)

-- | Compress a SHA-256 digest to 20 bytes via XOR-folding and Nix base-32
-- encode.  Bytes beyond the target length are XOR'd back onto the prefix
-- ('compressHash'), preserving information from the full digest rather than
-- simply truncating.
truncatedBase32 :: BS.ByteString -> Text
truncatedBase32 bs =
  let digest = CH.hash bs :: CH.Digest CH.SHA256
   in Nix32.encode (compressHash 20 (BA.convert digest))

-- | Nix's output placeholder for @builtins.placeholder@: @\/@ followed by the
-- full SHA-256 of @"nix-output:" <> name@ in Nix base-32 (no truncation, no
-- store-dir prefix).
hashPlaceholder :: Text -> Text
hashPlaceholder name =
  "/" <> Nix32.encode (sha256Digest (encodeUtf8 ("nix-output:" <> name)))

-- | XOR-fold a hash to @targetLen@ bytes: byte @i@ is XOR'd into position
-- @i mod targetLen@, which is the hash's @targetLen@-byte chunks XOR'd
-- together, a short last chunk into the prefix.  Empty for a length below
-- one, which leaves no position to fold into.
compressHash :: Int -> BS.ByteString -> BS.ByteString
compressHash targetLen digest
  | targetLen < 1 = BS.empty
  | otherwise = foldl' xorChunk (BS.replicate targetLen 0) (chunks digest)
  where
    chunks bytes
      | BS.null bytes = []
      | otherwise = let (chunk, rest) = BS.splitAt targetLen bytes in chunk : chunks rest
    xorChunk acc chunk = BS.packZipWith xor acc chunk <> BS.drop (BS.length chunk) acc

-- | Format a single byte as two lowercase hex digits.
byteToHex :: Word8 -> String
byteToHex w = replicate (2 - length digits) '0' ++ digits
  where
    digits = showHex w ""

-- ---------------------------------------------------------------------------
-- Store path construction
--
-- These build each path as upstream Nix does, so that nova-nix's computed
-- store paths are byte for byte the ones upstream computes.  All hashing is
-- done against the canonical @\/nix\/store@ directory ('defaultStoreDir') so
-- paths are host-independent: the same derivation hashes identically on
-- Windows, Linux, and macOS.
-- ---------------------------------------------------------------------------

-- | Length in bytes a store-path hash is compressed to (160 bits down to 32 base-32
-- characters).
storePathHashBytes :: Int
storePathHashBytes = 20

-- | Raw 32-byte SHA-256 digest of a ByteString (not hex-encoded).
sha256Digest :: BS.ByteString -> BS.ByteString
sha256Digest bs = BA.convert (CH.hash bs :: CH.Digest CH.SHA256)

-- | The SHA-256 of lazy bytes in lowercase base-16, hashed a chunk at a
-- time, so no more of them is held than a chunk.
sha256LazyHex :: BL.ByteString -> Text
sha256LazyHex bytes = bytesToHexText (BA.convert (CH.hashlazy bytes :: CH.Digest CH.SHA256))

-- | Lowercase base-16 of raw bytes (two hex characters per byte).
bytesToHexText :: BS.ByteString -> Text
bytesToHexText = T.pack . concatMap byteToHex . BS.unpack

-- | Decode a lowercase/uppercase base-16 string to raw bytes.  Returns
-- 'Nothing' for odd length or non-hex characters.  This is the canonical
-- form a @.drv@ stores a fixed-output hash in, so the builder reads it back
-- with this rather than re-parsing the user's original SRI/base32 string.
hexToBytes :: Text -> Maybe BS.ByteString
hexToBytes t
  | T.null t = Just BS.empty
  | odd (T.length t) = Nothing
  | T.all isHexDigit t = Just (BS.pack (pairs (T.unpack t)))
  | otherwise = Nothing
  where
    pairs [] = []
    pairs (hi : lo : rest) = fromIntegral (digitToInt hi * 16 + digitToInt lo) : pairs rest
    pairs [_] = [] -- unreachable: even length checked above

-- | Decode base64 as upstream does.  Reading stops at the first @=@,
-- so nothing after it is read; a newline is skipped; any other character
-- outside the standard alphabet, a carriage return among them, refuses the
-- input; and the bits left after the last whole byte are dropped, whatever
-- their value.
base64ToBytes :: Text -> Maybe BS.ByteString
base64ToBytes encoded =
  BS.pack . sextetsToBytes <$> traverse sextet (T.unpack (T.filter (/= '\n') (T.takeWhile (/= '=') encoded)))
  where
    sextet :: Char -> Maybe Word8
    sextet c
      | isAsciiUpper c = Just (fromIntegral (ord c - ord 'A'))
      | isAsciiLower c = Just (fromIntegral (ord c - ord 'a' + 26))
      | isDigit c = Just (fromIntegral (ord c - ord '0' + 52))
      | c == '+' = Just 62
      | c == '/' = Just 63
      | otherwise = Nothing
    -- Four sextets make three bytes, a final three make two and a final
    -- two make one; a final one is six bits, short of a byte.  'shiftL'
    -- on a 'Word8' drops the bits that belong to the previous byte.
    sextetsToBytes (a : b : c : d : rest) = joinFirst a b : joinSecond b c : joinThird c d : sextetsToBytes rest
    sextetsToBytes [a, b, c] = [joinFirst a b, joinSecond b c]
    sextetsToBytes [a, b] = [joinFirst a b]
    sextetsToBytes [_] = []
    sextetsToBytes [] = []
    joinFirst a b = shiftL a 2 .|. shiftR b 4
    joinSecond b c = shiftL b 4 .|. shiftR c 2
    joinThird c d = shiftL c 6 .|. d

-- | Raw digest of a 'BS.ByteString' under a named algorithm (@sha256@,
-- @sha512@, @sha1@, @md5@).  Returns 'Nothing' for an unknown algorithm.
-- Used to verify a fixed-output fetch against its declared @outputHashAlgo@.
rawHashWithAlgo :: Text -> BS.ByteString -> Maybe BS.ByteString
rawHashWithAlgo algo bytes = case algo of
  "sha256" -> Just (BA.convert (CH.hash bytes :: CH.Digest CH.SHA256))
  "sha512" -> Just (BA.convert (CH.hash bytes :: CH.Digest CH.SHA512))
  "sha1" -> Just (BA.convert (CH.hash bytes :: CH.Digest CH.SHA1))
  "md5" -> Just (BA.convert (CH.hash bytes :: CH.Digest CH.MD5))
  _ -> Nothing

-- | An in-progress digest under a named algorithm - the incremental
-- form of 'rawHashWithAlgo', for hashing a stream chunk by chunk
-- without materializing the whole input.
data IncrementalHash = forall a. (CH.HashAlgorithm a) => IncrementalHash !(CH.Context a)

-- | Start an incremental digest.  'Nothing' for an unknown algorithm
-- name (same names 'rawHashWithAlgo' accepts).
hashInitWithAlgo :: Text -> Maybe IncrementalHash
hashInitWithAlgo algo = case algo of
  "sha256" -> Just (IncrementalHash (CH.hashInit :: CH.Context CH.SHA256))
  "sha512" -> Just (IncrementalHash (CH.hashInit :: CH.Context CH.SHA512))
  "sha1" -> Just (IncrementalHash (CH.hashInit :: CH.Context CH.SHA1))
  "md5" -> Just (IncrementalHash (CH.hashInit :: CH.Context CH.MD5))
  _ -> Nothing

-- | Absorb one chunk.
hashUpdateChunk :: IncrementalHash -> BS.ByteString -> IncrementalHash
hashUpdateChunk (IncrementalHash ctx) chunk = IncrementalHash (CH.hashUpdate ctx chunk)

-- | Finish, yielding the same raw digest bytes 'rawHashWithAlgo'
-- produces for the concatenated chunks.
hashFinalizeBytes :: IncrementalHash -> BS.ByteString
hashFinalizeBytes (IncrementalHash ctx) = BA.convert (CH.hashFinalize ctx)

-- | An in-progress digest of a stream modulo a store path's hash part, as
-- upstream hashes a content-addressed path's contents: every occurrence
-- of the hash part, found left to right, is hashed as as many zero
-- bytes, and once the stream ends the offset of each follows as
-- @|OFFSET@, so a stream holding the hash part and one holding zeros there
-- do not collide.  A stream without the hash part hashes as it is.
data ModuloHash = ModuloHash
  { mhHash :: !IncrementalHash,
    -- | The hash part.
    mhModulus :: !BS.ByteString,
    -- | The bytes held back, too few to hold the hash part, so that one
    -- split across chunks is still found.
    mhHeld :: !BS.ByteString,
    -- | How many bytes have been hashed.
    mhHashed :: !Int,
    -- | The offset of each occurrence, the latest first.
    mhOffsets :: ![Int]
  }

-- | Start a digest modulo a hash part under a named algorithm, or
-- 'Nothing' for an unknown algorithm or an empty hash part.
moduloHashInit :: Text -> BS.ByteString -> Maybe ModuloHash
moduloHashInit algo modulus
  | BS.null modulus = Nothing
  | otherwise = (\hash -> ModuloHash hash modulus BS.empty 0 []) <$> hashInitWithAlgo algo

-- | Absorb one chunk.  What it gives the digest is the same however the
-- stream is split into chunks.
moduloHashUpdate :: ModuloHash -> BS.ByteString -> ModuloHash
moduloHashUpdate state chunk =
  state
    { mhHash = hashUpdateChunk (mhHash state) settled,
      mhHeld = held,
      mhHashed = mhHashed state + BS.length settled,
      mhOffsets = foldl' (\offsets offset -> let !absolute = offset + mhHashed state in absolute : offsets) (mhOffsets state) found
    }
  where
    (masked, found) = maskOccurrences (mhModulus state) (mhHeld state <> chunk)
    (settled, held) = BS.splitAt (BS.length masked - min (BS.length masked) (BS.length (mhModulus state) - 1)) masked

-- | Finish: the held bytes, then the offset of each occurrence, first to
-- last.
moduloHashFinalize :: ModuloHash -> BS.ByteString
moduloHashFinalize state =
  hashFinalizeBytes (foldl' hashUpdateChunk (hashUpdateChunk (mhHash state) (mhHeld state)) offsets)
  where
    offsets = [encodeUtf8 ("|" <> T.pack (show offset)) | offset <- reverse (mhOffsets state)]

-- | The bytes with every occurrence of a needle, found left to right,
-- replaced by as many zero bytes, and the offset of each.
maskOccurrences :: BS.ByteString -> BS.ByteString -> (BS.ByteString, [Int])
maskOccurrences needle = go 0 [] []
  where
    width = BS.length needle
    go !at pieces offsets rest = case BS.breakSubstring needle rest of
      (before, after)
        | BS.null after -> (BS.concat (reverse (before : pieces)), reverse offsets)
        | otherwise ->
            let offset = at + BS.length before
             in go (offset + width) (BS.replicate width 0 : before : pieces) (offset : offsets) (BS.drop width after)

-- | Raw digest size in bytes of a supported hash algorithm.  'Nothing' for
-- an unknown algorithm name.
hashAlgoBytes :: Text -> Maybe Int
hashAlgoBytes algo = case algo of
  "md5" -> Just 16
  "sha1" -> Just 20
  "sha256" -> Just 32
  "sha512" -> Just 64
  _ -> Nothing

-- The three spelling lengths of an @n@-byte digest: the characters it takes
-- in base16, nix-base32 and padded base64.  For every supported digest size
-- the three lengths are pairwise distinct, which is what makes length-keyed
-- hash-format detection sound.

-- | Character length of an @n@-byte digest spelled in base-16.
hexHashLen :: Int -> Int
hexHashLen n = 2 * n

-- | Character length of an @n@-byte digest spelled in nix-base32.
nix32HashLen :: Int -> Int
nix32HashLen n = (8 * n - 1) `div` 5 + 1

-- | Character length of an @n@-byte digest spelled in padded base64.
base64HashLen :: Int -> Int
base64HashLen n = 4 * ((n + 2) `div` 3)

-- ---------------------------------------------------------------------------
-- Hash spellings
--
-- A hash read from text, in each spelling upstream accepts.
-- ---------------------------------------------------------------------------

-- | The name of SHA-256 among the algorithms 'parseHashAlgo' reads: the
-- algorithm a NAR hash, a text's content address and a @source@ path hash
-- with, and the one a content address is taken under when a command names
-- none.
sha256Algo :: Text
sha256Algo = "sha256"

-- | The name of the algorithm upstream hashes with once its
-- @blake3-hashes@ experimental feature is on, which nova-nix does not
-- implement.
blake3Algo :: Text
blake3Algo = "blake3"

-- | Why nova-nix has no digest for an algorithm name: @blake3@ needs an
-- experimental feature, which nova-nix does not implement whether a
-- configuration enables it or not, and any other name is not one upstream
-- knows.
hashAlgoRefusal :: Text -> Refusal
hashAlgoRefusal algo
  | algo == blake3Algo = NeedsFeature blake3HashesFeature Nothing
  | otherwise = UnknownAlgo algo

-- | The digest size in bytes of an algorithm nova-nix hashes with, none
-- for a name upstream does not know, and the refusal of @blake3@, which
-- upstream knows and nova-nix does not implement.
parseHashAlgoOpt :: Text -> Either Refusal (Maybe Int)
parseHashAlgoOpt algo
  | algo == blake3Algo = Left (hashAlgoRefusal algo)
  | otherwise = Right (hashAlgoBytes algo)

-- | The digest size in bytes of an algorithm nova-nix hashes with, or why
-- there is none.
parseHashAlgo :: Text -> Either Refusal Int
parseHashAlgo algo = parseHashAlgoOpt algo >>= maybe (Left (hashAlgoRefusal algo)) Right

-- | Parse a hash as upstream parses one whose algorithm its own tag may
-- name.  The algorithm is the one the tag names, else @expected@; when
-- both are given they must be the same.  @expected@ is a name
-- 'parseHashAlgo' accepts.
parseAnyHash :: Maybe Text -> Text -> Either Refusal (Text, BS.ByteString)
parseAnyHash expected original =
  hashSpelling original >>= \case
    SriHash algo digest -> agreeing algo (sriDigest algo digest)
    PrefixedHash algo digest -> agreeing algo (digestByLength algo digest)
    UntaggedHash -> case expected of
      Just algo -> (algo,) <$> digestByLength algo original
      Nothing -> Left (Stated ("hash '" <> original <> "' does not include a type, nor is the type otherwise known from context"))
  where
    agreeing algo decoded = case expected of
      Just want | want /= algo -> Left (Stated ("hash '" <> original <> "' should have type '" <> want <> "'"))
      _ -> (algo,) <$> decoded

-- | Parse an SRI hash as upstream does: the algorithm before the first
-- @-@ and a base64 digest after it.  A hash in any other spelling is
-- refused.
parseSriHash :: Text -> Either Refusal (Text, BS.ByteString)
parseSriHash original = case T.breakOn "-" original of
  (algo, rest) | Just digest <- T.stripPrefix "-" rest -> (algo,) <$> sriDigest algo digest
  _ -> Left (Stated ("hash '" <> original <> "' is not SRI"))

-- | A declared @narHash@'s SHA-256 digest, read as upstream's fetchers
-- read it: an SRI hash, which must be SHA-256, or the empty string, which
-- is a digest whose every byte is zero.
parseNarHash :: Text -> Either Refusal BS.ByteString
parseNarHash declared
  | T.null declared = Right (BS.replicate sha256DigestSize 0)
  | otherwise =
      parseSriHash declared >>= \case
        ("sha256", digest) -> Right digest
        _ -> Left (Stated "narHash must use SHA-256")
  where
    sha256DigestSize = 32

-- | Decode a digest that is not SRI, keyed by its length as upstream keys
-- it: an algorithm's base16, nix32, and base64 spellings have pairwise
-- distinct lengths, so the input length selects the decoder and every other
-- length is an error.  Trying decoders in sequence instead mis-reads edge
-- inputs - an all-hex-digit string of nix32 length is a nix32 hash, and a
-- truncated hash must be rejected, not decoded by whichever shorter format
-- happens to accept it.  The length is counted in bytes, as upstream counts
-- it, not in characters: base64 decoding ignores what follows the padding,
-- and a character there that UTF-8 spells in more than one byte must still
-- make the length wrong.
digestByLength :: Text -> Text -> Either Refusal BS.ByteString
digestByLength algo s = parseHashAlgo algo >>= byLength
  where
    len = BS.length (encodeUtf8 s)
    byLength size
      | len == hexHashLen size = sizedDigest "base16" size s (hexToBytes s)
      | len == nix32HashLen size = sizedDigest "nix32" size s (nix32ToBytes s)
      | len == base64HashLen size = sizedDigest "Base64" size s (base64ToBytes s)
      | otherwise = Left (Stated ("hash '" <> s <> "' has wrong length for hash algorithm '" <> algo <> "'"))

-- | Decode an SRI digest, base64 of whatever length, as upstream does for
-- a hash that names its algorithm with a dash.
sriDigest :: Text -> Text -> Either Refusal BS.ByteString
sriDigest algo b64 = do
  size <- parseHashAlgo algo
  sizedDigest "SRI" size b64 (base64ToBytes b64)

-- | A decoded digest of the algorithm's size, or the refusal of the
-- spelling it was decoded from, in upstream's words: the spelling's name,
-- @base16@, @nix32@, @Base64@ or @SRI@, the digest, the length decoded and
-- the length the algorithm has.  A spelling its decoder refuses, for a
-- character outside the alphabet, has length 0: upstream drops the
-- decoder's failure and checks the length of the empty result.
sizedDigest :: Text -> Int -> Text -> Maybe BS.ByteString -> Either Refusal BS.ByteString
sizedDigest spelling size encoded decoded = case decoded of
  Just bytes | BS.length bytes == size -> Right bytes
  _ ->
    Left
      ( Stated
          ( "invalid "
              <> spelling
              <> " hash '"
              <> encoded
              <> "', length "
              <> T.pack (show (maybe 0 BS.length decoded))
              <> " != expected length "
              <> T.pack (show size)
          )
      )

-- | Decode nix32 as upstream does: the last character holds the lowest
-- five bits, and a character outside the alphabet refuses the input.  The
-- result has a byte for every eight bits the characters reach, and one
-- more where the first character holds a set bit past them.
-- "NovaCache.Base32"'s decoder refuses such a digit, where upstream's takes
-- it and the length 'sizedDigest' then reports is one more than the
-- algorithm's, so a digest is decoded here.
nix32ToBytes :: Text -> Maybe BS.ByteString
nix32ToBytes encoded = bytesOf <$> traverse digit (reverse (T.unpack encoded))
  where
    digit = fmap toInteger . nix32DigitValue
    bytesOf digits =
      let value = sum (zipWith (\position d -> d `shiftL` (nix32BitsPerChar * position)) [0 ..] digits)
          reached = if null digits then 0 else ((length digits - 1) * nix32BitsPerChar) `div` bitsPerByte + 1
          byteAt i = fromInteger ((value `shiftR` (bitsPerByte * i)) `mod` byteRange)
       in BS.pack (map byteAt [0 .. max reached (bytesIn value) - 1])
    bytesIn value = length (takeWhile (> 0) (iterate (`shiftR` bitsPerByte) value))
    nix32BitsPerChar = 5
    bitsPerByte = 8
    byteRange = 256

-- | A hash string, its algorithm tag split off.
data HashSpelling
  = -- | @algo:digest@, the digest in base16, nix32 or base64 by its length.
    PrefixedHash !Text !Text
  | -- | @algo-digest@ (SRI), the digest in base64.
    SriHash !Text !Text
  | -- | No tag: the algorithm comes from context.
    UntaggedHash

-- | Split a hash string's algorithm tag off as upstream does: at the first
-- @:@, else at the first @-@, which marks SRI.  The tag is everything
-- before the separator, and one that names no known algorithm is an
-- error.  Base64 decoding ignores what follows the padding, so this split
-- is what refuses a separator there: @sha256-...=:x@ names the algorithm
-- @sha256-...=@.
hashSpelling :: Text -> Either Refusal HashSpelling
hashSpelling s
  | Just (tag, digest) <- splitTag ":" = tagged PrefixedHash tag digest
  | Just (tag, digest) <- splitTag "-" = tagged SriHash tag digest
  | otherwise = Right UntaggedHash
  where
    splitTag sep = case T.breakOn sep s of
      (tag, rest) | not (T.null rest) -> Just (tag, T.drop 1 rest)
      _ -> Nothing
    tagged spelling tag digest = spelling tag digest <$ parseHashAlgo tag

-- | The core store-path construction primitive.  Given a @type@ string, the
-- inner content digest (raw SHA-256 bytes), and a name, produce the store
-- path, as upstream Nix builds one:
--
-- @
-- s = type ":sha256:" hex(innerDigest) ":" storeDir ":" name
-- hash = compressHash(sha256(s), 20)
-- path = storeDir "/" base32(hash) "-" name
-- @
--
-- The @type@ string varies by caller: @\"text\"@ (+ references) for @.drv@
-- and @toFile@ paths, @\"output:\<id\>\"@ for derivation outputs, @\"source\"@
-- for recursive fixed-output paths.
--
-- 'Left' when the name breaks the store-path name rules
-- ('checkStorePathName'), carrying the hash part the path would have had:
-- upstream hashes before it checks the name, and its refusal names both.
-- Construction validates like the parse boundary does, so every
-- t'StorePath' that names a path has a clean name (the masking
-- placeholder of "Nix.Store.Path.Internal" has an empty one and never
-- reaches a sink): the write sinks downstream
-- (store copies, the builder's delete-and-move) never see a path that
-- resolves outside the store root, and no sink needs its own ad hoc name
-- check.
makeStorePath :: StoreDir -> Text -> BS.ByteString -> Text -> Either BadStorePath StorePath
makeStorePath (StoreDir dir) typ innerDigest name =
  let preimage =
        typ
          <> ":sha256:"
          <> bytesToHexText innerDigest
          <> ":"
          <> T.pack dir
          <> ":"
          <> name
      hashPart = Nix32.encode (compressHash storePathHashBytes (sha256Digest (encodeUtf8 preimage)))
   in case checkStorePathName name of
        Left err -> Left (BadStorePath hashPart err)
        Right () -> Right (StorePath hashPart name)

-- | Construct a text store path (used for @.drv@ files and @builtins.toFile@).
-- The references are embedded in the @type@ string - @\"text\"@ followed by
-- each referenced store path - which is why a derivation's @.drv@ path depends
-- on the paths of all its inputs.  @contentsDigest@ is the SHA-256 of the file
-- contents (the ATerm, for a @.drv@).  'Left' on an invalid name, as
-- 'makeStorePath'.
makeTextPath :: Text -> BS.ByteString -> [StorePath] -> Either BadStorePath StorePath
makeTextPath name contentsDigest refs =
  let sortedRefs = Set.toAscList (Set.fromList refs)
      typ = "text" <> T.concat [":" <> storePathToText defaultStoreDir r | r <- sortedRefs]
   in makeStorePath defaultStoreDir typ contentsDigest name

-- | How a fixed output's contents are hashed: as the bytes of a single file
-- or as the NAR serialisation of a tree.  Hashing by Git, which needs an
-- experimental feature, is not a method here.
data FileIngestionMethod
  = -- | The bytes of a single file.
    FlatIngestion
  | -- | The NAR serialisation of a tree.
    NarIngestion
  deriving (Eq, Show)

-- | What a method puts before the algorithm in a fixed output's hash
-- fields and path: @r:@ for a NAR hash, and nothing for a flat one, which
-- predates the prefix.
fileIngestionPrefix :: FileIngestionMethod -> Text
fileIngestionPrefix FlatIngestion = ""
fileIngestionPrefix NarIngestion = "r:"

-- | Construct a fixed-output store path.  @foHashDigest@ is the raw bytes of
-- the EXPECTED output hash (e.g. a tarball's SHA-256), taken under
-- @method@.  The path is made as follows:
--
-- * @sha256@ under 'NarIngestion' yields 'makeSourcePath' with no references
-- * otherwise, @makeStorePath \"output:out\" sha256(\"fixed:out:\" prefix algo \":\" hex \":\") name@
--
-- 'Left' on an invalid name, as 'makeStorePath'.
makeFixedOutputPath :: Text -> Text -> FileIngestionMethod -> BS.ByteString -> Either BadStorePath StorePath
makeFixedOutputPath name algo method foHashDigest
  | sourceAddressed algo method = makeSourcePath name foHashDigest Set.empty
  | otherwise =
      let inner = "fixed:out:" <> fileIngestionPrefix method <> algo <> ":" <> bytesToHexText foHashDigest <> ":"
          innerDigest = sha256Digest (encodeUtf8 inner)
       in makeStorePath defaultStoreDir "output:out" innerDigest name

-- | The path of a fixed output that refers to the store paths given, as
-- upstream makes one from its hash and references (@makeFixedOutputPath@
-- of a @FixedOutputInfo@ in store-dir-config.cc, which
-- @makeFixedOutputPathFromCA@ calls for a fixed content address): under
-- a NAR's SHA-256 the @source@ path the digest and the references make
-- ('makeSourcePath'), and under any other hash the path
-- 'makeFixedOutputPath' gives, which may have no references
-- ('fixedOutputReferences').  'Left' with upstream's words for a
-- reference refused, which is refused before the name is looked at, or
-- for a name refused ('badStorePathText').
makeFixedOutputPathWithReferences :: Text -> Text -> FileIngestionMethod -> BS.ByteString -> Set.Set StorePath -> Either Text StorePath
makeFixedOutputPathWithReferences name algo method digest refs
  | sourceAddressed algo method = first badStorePathText (makeSourcePath name digest refs)
  | otherwise = do
      fixedOutputReferences name algo method refs
      first badStorePathText (makeFixedOutputPath name algo method digest)

-- | Upstream's rule for the store paths a fixed output of the name given
-- may refer to (@makeFixedOutputPath@ in store-dir-config.cc): any when
-- its hash is a NAR's SHA-256, whose path is the @source@ path that names
-- them ('makeSourcePath'), and none under any other hash, where a
-- reference is refused in upstream's words.
fixedOutputReferences :: Text -> Text -> FileIngestionMethod -> Set.Set StorePath -> Either Text ()
fixedOutputReferences name algo method refs
  | Set.null refs || sourceAddressed algo method = Right ()
  | otherwise =
      Left
        ( "fixed output derivation '"
            <> name
            <> "' is not allowed to refer to other store paths.\nYou may need to use the 'unsafeDiscardReferences' derivation attribute, see the manual for more details."
        )

-- | Whether a fixed output hashed under the algorithm and method given
-- has a @source@ path, which may name references: a NAR's SHA-256.
sourceAddressed :: Text -> FileIngestionMethod -> Bool
sourceAddressed algo method = method == NarIngestion && algo == sha256Algo

-- | The path of a tree added by the SHA-256 of its NAR, @narDigest@, with
-- the store paths it references: the path
-- 'makeFixedOutputPathWithReferences' gives under 'NarIngestion' and
-- SHA-256.  Its type is @source@ followed by each reference after a
-- colon, in path order.  A reference to the path itself would add @:self@
-- to the type, which no caller here asks for.  'Left' on an invalid name,
-- as 'makeStorePath'.
makeSourcePath :: Text -> BS.ByteString -> Set.Set StorePath -> Either BadStorePath StorePath
makeSourcePath name narDigest refs =
  makeStorePath defaultStoreDir typ narDigest name
  where
    typ = "source" <> T.concat [":" <> storePathToText defaultStoreDir r | r <- Set.toAscList refs]

-- | Construct an input-addressed output store path.  @moduloDigest@ is the raw
-- bytes of the derivation's masked modulo hash.  The path name gets an
-- @-\<output\>@ suffix for non-@out@ outputs.  The composed name is what gets
-- validated - a name and output each clean on their own can still compose
-- past the length limit, so the check belongs here, after composition.
-- 'Left' as 'makeStorePath'.
makeOutputPath :: Text -> BS.ByteString -> Text -> Either BadStorePath StorePath
makeOutputPath outName moduloDigest drvName =
  makeStorePath defaultStoreDir ("output:" <> outName) moduloDigest (outputPathName drvName outName)

-- | The name of the store path of an output of a derivation: the
-- derivation's name, and for an output other than @out@ a dash and the
-- output's name after it.
outputPathName :: Text -> Text -> Text
outputPathName drvName outName
  | outName == "out" = drvName
  | otherwise = drvName <> "-" <> outName
