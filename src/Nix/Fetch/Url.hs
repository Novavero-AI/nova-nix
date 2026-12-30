{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | URLs as upstream's fetchers read and write them: parsed into a
-- scheme, an authority, a path of decoded segments, a query and a
-- fragment, and rendered back with the percent-encoding upstream applies
-- (url.cc at 2.36.0).
--
-- Upstream parses with Boost.URL's grammar for a URI reference (RFC
-- 3986, which Boost widens: a fragment takes a @#@ and a query brackets),
-- so a string the grammar does not read to its end is not a URL, and a
-- flake reference falls back to being a path.  The grammar here is
-- Boost's rule for rule (@uriReference@), since which rule fails and
-- which stops short is the reason a refusal gives.  Upstream's lenient
-- mode, the one flake references use, first percent-encodes the spaces
-- and double quotes in a query and the spaces, double quotes and carets
-- in a fragment, which older releases let through unencoded.
--
-- A URL is bytes: a path segment may decode to any byte, so every part is
-- held as a 'ByteString', and a message spells one through
-- 'bytesToTextLossy'.  Every function here is pure; a warning a parse
-- gives is returned with its result ('Checked').
module Nix.Fetch.Url
  ( -- * Checked results
    Checked,
    runChecked,
    refuse,
    warn,

    -- * URLs
    ParsedUrl (..),
    Authority (..),
    HostType (..),
    Leniency (..),
    parseUrl,
    renderUrl,
    renderAuthority,
    urlPathSegments,
    isZipUrl,
    isZipName,
    emptyAuthority,

    -- * Schemes
    UrlScheme (..),
    parseUrlScheme,

    -- * Encoding
    percentEncode,
    encodeUrlPath,
    percentDecode,
    decodeQuery,
    encodeQuery,

    -- * Git URLs
    fixGitUrl,
    fetchGitUrl,
    gitUrlPath,

    -- * Pseudo-URLs
    resolvePseudoUrl,

    -- * Paths
    pathToUrlPath,
    urlPathToPath,
    isAbsoluteHostPath,
    isRootedHostPath,

    -- * Messages
    bytesToTextLossy,
  )
where

import Control.Applicative (Alternative (..), optional)
import Control.Monad (forM, guard, mfilter, unless, void, when)
import Control.Monad.Except (ExceptT, catchError, runExceptT, throwError)
import Control.Monad.State.Strict (StateT (..), get, gets, modify, state)
import Control.Monad.Writer.Strict (Writer, runWriter, tell)
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (digitToInt, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, toLower)
import Data.List (intercalate)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word16, Word8)
import Nix.Eval.Policy (PathRules (..))
import Nix.Fetch.FileUrl (encodedByte)
import Numeric (showHex)

-- ---------------------------------------------------------------------------
-- Checked results
-- ---------------------------------------------------------------------------

-- | A step that may refuse its input, with the warnings it gave in the
-- order it gave them.  The warnings outlive a refusal, as upstream prints
-- each one when it is given, before any later error.
type Checked = ExceptT Text (Writer [Text])

-- | The outcome of a checked step and the warnings it gave.
runChecked :: Checked a -> (Either Text a, [Text])
runChecked = runWriter . runExceptT

-- | Refuse, with upstream's message.
refuse :: Text -> Checked a
refuse = throwError

-- | Give a warning, upstream's text without its @warning:@ prefix.
warn :: Text -> Checked ()
warn message = tell [message]

-- | Bytes as text for a message, a byte with no UTF-8 reading replaced.
bytesToTextLossy :: ByteString -> Text
bytesToTextLossy = TE.decodeUtf8With lenientDecode

-- | A message's quoting of bytes.
quoted :: ByteString -> Text
quoted bytes = "'" <> bytesToTextLossy bytes <> "'"

-- ---------------------------------------------------------------------------
-- URLs
-- ---------------------------------------------------------------------------

-- | A URL as upstream's @ParsedURL@ holds it: the path as its segments,
-- each decoded, a leading empty one standing for a leading @\/@; the
-- query's parameters, each decoded, by name; and the fragment, decoded,
-- empty when there is none.
data ParsedUrl = ParsedUrl
  { urlScheme :: !ByteString,
    urlAuthority :: !(Maybe Authority),
    urlPath :: ![ByteString],
    urlQuery :: !(Map ByteString ByteString),
    urlFragment :: !ByteString
  }
  deriving (Eq, Show)

-- | A URL's authority, its parts decoded.
data Authority = Authority
  { authHostType :: !HostType,
    authHost :: !ByteString,
    authUser :: !(Maybe ByteString),
    authPassword :: !(Maybe ByteString),
    authPort :: !(Maybe Word16)
  }
  deriving (Eq, Show)

-- | What kind of host an authority names, which decides how it renders.
data HostType = HostName | HostIPv4 | HostIPv6 | HostIPvFuture
  deriving (Eq, Show)

-- | An authority with an empty host, as @file:\/\/\/@ has.
emptyAuthority :: Authority
emptyAuthority = Authority HostName BS.empty Nothing Nothing Nothing

-- | Whether a parse first encodes the characters older releases left
-- unencoded in a query and a fragment.
data Leniency = Lenient | Strict
  deriving (Eq, Show)

-- | The path's segments less the empty ones (@ParsedURL::pathSegments@
-- with @skipEmpty@).
urlPathSegments :: ParsedUrl -> [ByteString]
urlPathSegments = filter (not . BS.null) . urlPath

-- | Whether the URL's last path segment is a zip's name ('isZipName'):
-- the URLs whose download upstream's tarball fetcher reads as a file it
-- can seek in.  A path with a trailing slash ends in an empty segment.
isZipUrl :: ParsedUrl -> Bool
isZipUrl url = case reverse (urlPath url) of
  name : _ -> isZipName name
  [] -> False

-- | Whether a name, in lower case, ends in @.zip@.
isZipName :: ByteString -> Bool
isZipName name = ".zip" `BS.isSuffixOf` BC.map toLower name

-- | Parse a URL as upstream's @parseURL@ does: a URI reference that
-- must have a scheme, its authority, path, query and fragment decoded.
-- A file URL whose authority names a host is refused, and one with no
-- path has the path @\/@.
parseUrl :: Leniency -> ByteString -> Checked ParsedUrl
parseUrl leniency url = case uriReference buffer of
  Left reason -> refuse (quoted url <> " is not a valid URL: " <> reason)
  Right reference -> case refScheme reference of
    Nothing -> refuse (quoted buffer <> " doesn't have a scheme")
    Just scheme -> do
      authority <- traverse readAuthority (refAuthority reference)
      let transportIsFile = utTransport (parseUrlScheme scheme) == fileScheme
      case authority of
        Just parsed
          | not (BS.null (authHost parsed)) && transportIsFile ->
              refuse ("file:// URL " <> quoted buffer <> " has unexpected authority " <> quoted (renderAuthority parsed))
        _ -> pure ()
      let encodedPath
            | transportIsFile && BS.null (refPath reference) = BC.singleton '/'
            | otherwise = refPath reference
      -- Upstream's splitString keeps an empty string as one empty
      -- segment, where 'BC.split' gives none.
      path <- traverse percentDecode (if BS.null encodedPath then [BS.empty] else BC.split '/' encodedPath)
      query <- decodeQuery leniency (fromMaybe BS.empty (refQuery reference))
      fragment <- percentDecode (fromMaybe BS.empty (refFragment reference))
      pure (ParsedUrl scheme authority path query fragment)
  where
    buffer = case leniency of
      Lenient -> lenientFixup url
      Strict -> url

-- | An authority as upstream's @Authority::parse@ reads the one a URL
-- holds: its parts decoded, a user and a password when the user
-- information holds them, and a port only when it is a number from 1 to
-- 65535.
readAuthority :: AuthorityParts -> Checked Authority
readAuthority parts = do
  host <- percentDecode (apHost parts)
  (user, password) <- case apUserInfo parts of
    Nothing -> pure (Nothing, Nothing)
    Just (name, secret) -> (,) . Just <$> percentDecode name <*> traverse percentDecode secret
  port <- case apPort parts of
    Nothing -> pure Nothing
    Just digits
      | BS.null digits -> pure Nothing
      | Just number <- portNumber digits -> pure (Just number)
      | otherwise -> refuse ("port " <> quoted digits <> " is invalid")
  pure (Authority (apHostType parts) host user password port)
  where
    portNumber digits = case BC.readInteger digits of
      Just (n, _) | n >= 1, n <= toInteger (maxBound :: Word16) -> Just (fromInteger n)
      _ -> Nothing

-- | Upstream's lenient fixup: the query's spaces and double quotes, and
-- the fragment's spaces, double quotes and carets, percent-encoded.  The
-- query is what follows the first @?@ up to the next @#@, and the
-- fragment what follows the first @#@ after the query, or the first @#@
-- when there is no query.
lenientFixup :: ByteString -> ByteString
lenientFixup url = case BC.break (== '?') url of
  (beforeQuery, rest)
    | Just afterMark <- BC.stripPrefix "?" rest ->
        let (queryPart, fromFragment) = BC.break (== '#') afterMark
         in beforeQuery <> "?" <> encodeChars queryExtras queryPart <> fixFragment fromFragment
  _ -> fixFragment url
  where
    fixFragment view = case BC.break (== '#') view of
      (beforeFragment, rest)
        | Just fragment <- BC.stripPrefix "#" rest -> beforeFragment <> "#" <> encodeChars fragmentExtras fragment
      _ -> view
    encodeChars extras = BC.concatMap (\c -> if c `elem` extras then encodedByte (charByte c) else BC.singleton c)

-- | The characters older releases accepted unencoded in a query.
queryExtras :: String
queryExtras = " \""

-- | The characters older releases accepted unencoded in a fragment.
fragmentExtras :: String
fragmentExtras = " \"^"

-- | A file URL's transport.
fileScheme :: ByteString
fileScheme = "file"

-- | Render a URL as upstream's @ParsedURL::to_string@ does: each path
-- segment encoded keeping @:@ and @\@@, the query's names and values
-- keeping @:@, @\@@, @\/@ and @?@, and the fragment keeping only the
-- unreserved characters.
renderUrl :: ParsedUrl -> ByteString
renderUrl url =
  BS.concat
    [ urlScheme url,
      ":",
      maybe BS.empty (("//" <>) . renderAuthority) (urlAuthority url),
      encodeUrlPath (urlPath url),
      if Map.null (urlQuery url) then BS.empty else "?" <> encodeQuery (urlQuery url),
      if BS.null (urlFragment url) then BS.empty else "#" <> percentEncode BS.empty (urlFragment url)
    ]

-- | Render an authority as upstream's does: the user and password
-- encoded, a host name encoded, an IPv4 address as it is, and an IPv6
-- address in brackets.
renderAuthority :: Authority -> ByteString
renderAuthority authority =
  BS.concat
    [ case authUser authority of
        Just user -> percentEncode BS.empty user <> maybe BS.empty ((":" <>) . percentEncode BS.empty) (authPassword authority) <> "@"
        Nothing -> BS.empty,
      case authHostType authority of
        HostName -> percentEncode BS.empty (authHost authority)
        HostIPv4 -> authHost authority
        HostIPv6 -> "[" <> percentEncode ":" (authHost authority) <> "]"
        HostIPvFuture -> "[" <> percentEncode ":" (authHost authority) <> "]",
      maybe BS.empty ((":" <>) . BC.pack . show) (authPort authority)
    ]

-- | A path's segments encoded and joined with @\/@.
encodeUrlPath :: [ByteString] -> ByteString
encodeUrlPath = BS.intercalate "/" . map (percentEncode pathKeeps)

-- | What a path segment keeps unencoded beyond the unreserved characters.
pathKeeps :: ByteString
pathKeeps = ":@"

-- | What a query keeps unencoded beyond the unreserved characters.
queryKeeps :: ByteString
queryKeeps = ":@/?"

-- | A query's parameters encoded, in name order, as upstream's
-- @encodeQuery@ writes them.
encodeQuery :: Map ByteString ByteString -> ByteString
encodeQuery query =
  BS.intercalate "&" [percentEncode queryKeeps name <> "=" <> percentEncode queryKeeps value | (name, value) <- Map.toAscList query]

-- ---------------------------------------------------------------------------
-- Schemes
-- ---------------------------------------------------------------------------

-- | A scheme split as upstream's @parseUrlScheme@ splits it: an
-- application before the first @+@, and the transport after it.
data UrlScheme = UrlScheme
  { utApplication :: !(Maybe ByteString),
    utTransport :: !ByteString
  }
  deriving (Eq, Show)

-- | Split a scheme into its application and transport.
parseUrlScheme :: ByteString -> UrlScheme
parseUrlScheme scheme = case BC.break (== '+') scheme of
  (application, rest) | Just transport <- BC.stripPrefix "+" rest -> UrlScheme (Just application) transport
  _ -> UrlScheme Nothing scheme

-- ---------------------------------------------------------------------------
-- Encoding
-- ---------------------------------------------------------------------------

-- | Encode every byte but the unreserved characters and those kept as
-- @%XX@, upper-case, as Boost.URL's @encode@ does.
percentEncode :: ByteString -> ByteString -> ByteString
percentEncode keep = BC.concatMap encodeOne
  where
    encodeOne c
      | isUnreserved c || BC.elem c keep = BC.singleton c
      | otherwise = encodedByte (charByte c)

-- | A character's byte.
charByte :: Char -> Word8
charByte = fromIntegral . fromEnum

-- | Decode every @%XX@, refusing a @%@ not followed by two hex digits as
-- upstream's @percentDecode@ does.
percentDecode :: ByteString -> Checked ByteString
percentDecode encoded = either (\reason -> refuse ("invalid URI parameter " <> quoted encoded <> ": " <> reason)) pure (decodeEncoded encoded)

-- | Decode every @%XX@, or give Boost.URL's reason for a @%@ without two
-- hex digits (@make_pct_string_view@): a bad hex digit where two
-- characters follow the @%@, and an incomplete encoding where the
-- string ends first.
decodeEncoded :: ByteString -> Either Text ByteString
decodeEncoded = fmap BS.pack . go . BS.unpack
  where
    go bytes = case bytes of
      percent : hi : lo : rest
        | percent == percentByte -> case (hexValue hi, hexValue lo) of
            (Just high, Just low) -> ((high * 16 + low) :) <$> go rest
            _ -> Left "bad hexdig in pct-encoding"
      byte : rest@(_ : _ : _) -> (byte :) <$> go rest
      short
        | percentByte `elem` short -> Left "incomplete pct-encoding"
        | otherwise -> Right short
    percentByte = charByte '%'

-- | A hex digit's value.
hexValue :: Word8 -> Maybe Word8
hexValue byte
  | within '0' '9' = Just (byte - charByte '0')
  | within 'a' 'f' = Just (byte - charByte 'a' + 10)
  | within 'A' 'F' = Just (byte - charByte 'A' + 10)
  | otherwise = Nothing
  where
    within lowest highest = charByte lowest <= byte && byte <= charByte highest

-- | Decode a query as upstream's @decodeQuery@ does: leniently, its
-- spaces and double quotes encoded first; then each @&@-separated
-- parameter split at its first @=@ and decoded, the first of two with one
-- name kept, and one with no @=@ dropped with a warning.  A query the
-- grammar refuses is refused.
decodeQuery :: Leniency -> ByteString -> Checked (Map ByteString ByteString)
decodeQuery leniency query
  | isNothing (readsAll queryRule fixed) = refuse ("invalid URI query " <> quoted query <> ": " <> leftoverRefusal)
  | BS.null fixed = pure Map.empty
  | otherwise = do
      params <- forM (BC.split '&' fixed) $ \param -> case BC.break (== '=') param of
        (name, rest)
          | Just value <- BC.stripPrefix "=" rest -> Just <$> ((,) <$> percentDecode name <*> percentDecode value)
          | otherwise -> Nothing <$ warn ("dubious URI query " <> quoted name <> " is missing equal sign '=', ignoring")
      pure (Map.fromListWith (\_ earlier -> earlier) (catMaybes params))
  where
    fixed = case leniency of
      Lenient -> BC.concatMap (\c -> if c `elem` queryExtras then encodedByte (charByte c) else BC.singleton c) query
      Strict -> query

-- ---------------------------------------------------------------------------
-- The grammar
-- ---------------------------------------------------------------------------

-- | A rule of Boost.URL's grammar (1.89.0, which upstream 2.36.0 is
-- built with): it reads what it matches off the front of the input and
-- leaves the rest, or fails.  A rule that stops short of the end has
-- not failed, and what it left decides how the whole string fares
-- ('uriReference').  An alternative that fails gives its input back
-- ('<|>'), as Boost's @optional_rule@ and @variant_rule@ rewind.
type Rule = StateT ByteString Maybe

-- | A URI reference split into its parts, each still encoded.
data Reference = Reference
  { refScheme :: !(Maybe ByteString),
    refAuthority :: !(Maybe AuthorityParts),
    refPath :: !ByteString,
    refQuery :: !(Maybe ByteString),
    refFragment :: !(Maybe ByteString)
  }

-- | An authority as the grammar reads one, its parts still encoded: the
-- user and a password when user information is given, the host, a
-- literal's without its brackets, and the port's digits.
data AuthorityParts = AuthorityParts
  { apUserInfo :: !(Maybe (ByteString, Maybe ByteString)),
    apHostType :: !HostType,
    apHost :: !ByteString,
    apPort :: !(Maybe ByteString)
  }

-- | A string as Boost.URL's @parse_uri_reference@ reads one, which is
-- how upstream's @parseURL@ reads a URL: a URI, or where that rule
-- fails a relative reference, and the whole of the string.  A refusal
-- carries Boost's reason: @mismatch@ where both rules fail, and
-- @leftover@ where one matches the front of the string and stops.
uriReference :: ByteString -> Either Text Reference
uriReference input = case runStateT (uriRule <|> relativeRefRule) input of
  Nothing -> Left "mismatch"
  Just (reference, rest)
    | BS.null rest -> Right reference
    | otherwise -> Left leftoverRefusal

-- | Boost.URL's reason for input a rule matched the front of and left
-- the rest of.
leftoverRefusal :: Text
leftoverRefusal = "leftover"

-- | What a rule makes of a string it reads the whole of, as Boost.URL's
-- @parse@ of a string does, or 'Nothing'.
readsAll :: Rule a -> ByteString -> Maybe a
readsAll rule input = case runStateT rule input of
  Just (value, rest) | BS.null rest -> Just value
  _ -> Nothing

-- | The next character, left unread.
peek :: Rule (Maybe Char)
peek = gets (fmap fst . BC.uncons)

-- | Boost's @delim_rule@: the next character, which must be the one
-- given.
delim :: Char -> Rule ()
delim expected = StateT $ \input -> case BC.uncons input of
  Just (next, rest) | next == expected -> Just ((), rest)
  _ -> Nothing

-- | The characters of a class at the front, which may be none.
charsOf :: (Char -> Bool) -> Rule ByteString
charsOf = state . BC.span

-- | Boost's @token_rule@: one or more characters of a class.
token :: (Char -> Bool) -> Rule ByteString
token allowed = mfilter (not . BS.null) (charsOf allowed)

-- | The text a rule reads.
matched :: Rule a -> Rule ByteString
matched rule = do
  before <- get
  _ <- rule
  after <- get
  pure (BS.take (BS.length before - BS.length after) before)

-- | How far a run of a class's characters and @%XX@ escapes goes, and
-- whether what ends it is a @%@ without two hex digits.
escapedSpan :: (Char -> Bool) -> ByteString -> (Int, Bool)
escapedSpan allowed = go 0
  where
    go len rest = case BC.uncons rest of
      Just ('%', after) -> case BC.unpack (BS.take 2 after) of
        [hi, lo] | isHexDigit hi && isHexDigit lo -> go (len + 3) (BS.drop 2 after)
        _ -> (len, True)
      Just (c, after) | allowed c -> go (len + 1) after
      _ -> (len, False)

-- | Boost's @pct_encoded_rule@: a class's characters and @%XX@ escapes.
-- Any other character ends it, and a @%@ without two hex digits fails
-- it.
pctEncoded :: (Char -> Bool) -> Rule ByteString
pctEncoded allowed = StateT $ \input -> case escapedSpan allowed input of
  (len, False) -> Just (BS.splitAt len input)
  (_, True) -> Nothing

-- | Boost's @uri_rule@: a scheme and a colon, the hier part, and a
-- query and a fragment where they are given.
uriRule :: Rule Reference
uriRule = do
  scheme <- schemeRule <* delim ':'
  (authority, path) <- hierPartRule
  Reference (Just scheme) authority path <$> queryPartRule <*> fragmentPartRule

-- | Boost's @relative_ref_rule@: the relative part, and a query and a
-- fragment where they are given.
relativeRefRule :: Rule Reference
relativeRefRule = do
  (authority, path) <- relativePartRule
  Reference Nothing authority path <$> queryPartRule <*> fragmentPartRule

-- | Boost's @scheme_rule@: a letter, then letters, digits and @+-.@.
schemeRule :: Rule ByteString
schemeRule = (<>) <$> token isAlpha <*> charsOf isSchemeChar

-- | The authority two leading slashes introduce, in a hier part and a
-- relative part alike.  One the grammar refuses fails the part.
slashedAuthority :: Rule (Maybe AuthorityParts)
slashedAuthority = do
  slashed <- gets (BC.isPrefixOf "//")
  if slashed then Just <$> (modify (BS.drop 2) *> authorityRule) else pure Nothing

-- | Boost's @hier_part_rule@: an authority after two slashes, then the
-- path.  After an authority only a slash starts a path, so anything
-- else but a query or a fragment is left unread.
hierPartRule :: Rule (Maybe AuthorityParts, ByteString)
hierPartRule = do
  authority <- slashedAuthority
  next <- peek
  path <- case next of
    Just c | isJust authority, c `notElem` ("/?#" :: String) -> pure BS.empty
    _ -> pctEncoded isPathOrSlash
  pure (authority, path)

-- | Boost's @relative_part_rule@: an authority after two slashes, then
-- the path.  A first segment that does not start at a slash holds no
-- colon: one that a colon follows fails the rule, as it would read as a
-- scheme, and a leading colon is left unread.
relativePartRule :: Rule (Maybe AuthorityParts, ByteString)
relativePartRule = do
  authority <- slashedAuthority
  next <- peek
  path <- case next of
    Nothing -> pure BS.empty
    Just '/' -> pctEncoded isPathOrSlash
    Just _ -> do
      first <- pctEncoded (\c -> isPathChar c && c /= ':')
      if BS.null first
        then pure BS.empty
        else do
          after <- peek
          when (after == Just ':') empty
          (first <>) <$> pctEncoded isPathOrSlash
  pure (authority, path)

-- | Boost's @query_part_rule@: a @?@ and the query.  The query is the
-- characters and escapes that follow (@query_rule@), which a @%@
-- without two hex digits ends like any other character, so the rule
-- never fails.
queryPartRule :: Rule (Maybe ByteString)
queryPartRule =
  peek >>= \case
    Just '?' -> Just <$> (delim '?' *> queryRule)
    _ -> pure Nothing

-- | Boost's @query_rule@.
queryRule :: Rule ByteString
queryRule = state (\input -> BS.splitAt (fst (escapedSpan isQueryChar input)) input)

-- | Boost's @fragment_part_rule@: a @#@ and the fragment.
fragmentPartRule :: Rule (Maybe ByteString)
fragmentPartRule =
  peek >>= \case
    Just '#' -> Just <$> (delim '#' *> pctEncoded isFragmentChar)
    _ -> pure Nothing

-- | Boost's @authority_rule@: user information when an @\@@ closes it,
-- a host, and a port after a colon.
authorityRule :: Rule AuthorityParts
authorityRule = do
  userInfo <- optional (userinfoRule <* delim '@')
  (hostType, host) <- hostRule
  AuthorityParts userInfo hostType host <$> portPartRule

-- | Boost's @userinfo_rule@: a user, and after a colon a password, which
-- may hold colons.
userinfoRule :: Rule (ByteString, Maybe ByteString)
userinfoRule = do
  user <- pctEncoded isUserChar
  password <-
    peek >>= \case
      Just ':' -> Just <$> (delim ':' *> pctEncoded (\c -> isUserChar c || c == ':'))
      _ -> pure Nothing
  pure (user, password)
  where
    isUserChar c = isUnreserved c || isSubDelim c

-- | Boost's @host_rule@: a bracketed literal, an IPv4 address, or a
-- registered name, which may be empty.  An IPv4 address with more of a
-- name after it is a name.
hostRule :: Rule (HostType, ByteString)
hostRule =
  peek >>= \case
    Just '[' -> ipLiteralRule
    _ -> ipv4Host <|> ((HostName,) <$> regNameRule)
  where
    ipv4Host = do
      address <- matched ipv4AddressRule
      more <- regNameRule <|> pure BS.empty
      pure (if BS.null more then (HostIPv4, address) else (HostName, address <> more))
    regNameRule = pctEncoded (\c -> isUnreserved c || isSubDelim c)

-- | Boost's @ip_literal_rule@: in brackets an IPv6 address, one with a
-- zone, or, where a lower-case @v@ leads, an IPvFuture address.  The
-- literal is given without its brackets.
ipLiteralRule :: Rule (HostType, ByteString)
ipLiteralRule = do
  delim '['
  peek >>= \case
    Nothing -> empty
    Just 'v' -> (HostIPvFuture,) <$> matched ipvFutureRule <* delim ']'
    Just _ -> (HostIPv6,) <$> ((matched ipv6AddressRule <* delim ']') <|> (matched ipv6AddrzRule <* delim ']'))

-- | Boost's @ipvfuture_rule@: @v@, hex digits, a dot, then unreserved
-- characters, sub-delimiters and colons.
ipvFutureRule :: Rule ()
ipvFutureRule = void (delim 'v' *> token isHexDigit *> delim '.' *> token (\c -> isUnreserved c || isSubDelim c || c == ':'))

-- | Boost's @ipv6_addrz_rule@: an IPv6 address, @%25@, and a zone of
-- one or more unreserved characters and escapes (RFC 6874).
ipv6AddrzRule :: Rule ()
ipv6AddrzRule = void (ipv6AddressRule *> delim '%' *> delim '2' *> delim '5' *> mfilter (not . BS.null) (pctEncoded isUnreserved))

-- | Boost's @port_part_rule@: a colon and the port, which is every
-- digit that follows, whatever number they make.
portPartRule :: Rule (Maybe ByteString)
portPartRule =
  peek >>= \case
    Just ':' -> Just <$> (delim ':' *> charsOf isDigit)
    _ -> pure Nothing

isAlpha :: Char -> Bool
isAlpha c = isAsciiLower c || isAsciiUpper c

isSchemeChar :: Char -> Bool
isSchemeChar c = isAlpha c || isDigit c || c `elem` ("+-." :: String)

isUnreserved :: Char -> Bool
isUnreserved c = isAlpha c || isDigit c || c `elem` ("-._~" :: String)

isSubDelim :: Char -> Bool
isSubDelim c = c `elem` ("!$&'()*+,;=" :: String)

isPathChar :: Char -> Bool
isPathChar c = isUnreserved c || isSubDelim c || c == ':' || c == '@'

isPathOrSlash :: Char -> Bool
isPathOrSlash c = isPathChar c || c == '/'

-- | Boost.URL's @query_chars@, which take brackets beyond RFC 3986's.
isQueryChar :: Char -> Bool
isQueryChar c = isPathChar c || c `elem` ("/?[]" :: String)

-- | Boost.URL's @fragment_chars@, which take a @#@ beyond RFC 3986's.
isFragmentChar :: Char -> Bool
isFragmentChar c = isPathChar c || c `elem` ("/?#" :: String)

-- | Boost's @ipv4_address_rule@: four octets with dots between.
ipv4AddressRule :: Rule (Int, Int, Int, Int)
ipv4AddressRule = (,,,) <$> decOctetRule <* delim '.' <*> decOctetRule <* delim '.' <*> decOctetRule <* delim '.' <*> decOctetRule

-- | Boost's @dec_octet_rule@: the digits at the front, which fail the
-- rule when there are more than three, when a zero leads another, or
-- when they are more than 255.
decOctetRule :: Rule Int
decOctetRule = do
  digits <- token isDigit
  case BC.readInt digits of
    Just (value, _)
      | BS.length digits <= 3,
        BS.length digits == 1 || not (BC.isPrefixOf "0" digits),
        value <= 255 ->
          pure value
    _ -> empty

-- | An IPv4 address's four octets, as Boost.URL's @parse_ipv4_address@
-- reads one.
parseIPv4 :: ByteString -> Maybe (Int, Int, Int, Int)
parseIPv4 = readsAll ipv4AddressRule

-- | An IPv6 address's eight 16-bit groups, as Boost.URL's
-- @parse_ipv6_address@ reads one.
parseIPv6 :: ByteString -> Maybe [Int]
parseIPv6 = readsAll ipv6AddressRule

-- | Where Boost's @ipv6_address_rule@ stands in an address: the groups
-- it still has room for, the groups read before a @::@ once one is
-- seen and the groups read since, newest first, whether a colon must
-- come before the next group, and the input at the last group read.
data IPv6Progress = IPv6Progress
  { v6Room :: !Int,
    v6BeforeElision :: !(Maybe [Int]),
    v6Groups :: ![Int],
    v6NeedsColon :: !Bool,
    v6LastGroup :: !ByteString
  }

-- | Boost's @ipv6_address_rule@, which reads an address a group at a
-- time: groups of one to four hex digits with colons between, at most
-- one @::@ standing for one or more zero groups, and an IPv4 address in
-- place of the last two groups.  It ends where eight groups are read,
-- and after a @::@ at the first character that is no hex digit, colon
-- or dot.
ipv6AddressRule :: Rule [Int]
ipv6AddressRule = StateT (\input -> go (IPv6Progress 8 Nothing [] False input) input)
  where
    go progress input = case BC.uncons input of
      Nothing
        | isJust (v6BeforeElision progress) -> done progress input
        | otherwise -> Nothing
      Just (':', afterColon) -> case BC.uncons afterColon of
        Just (':', afterElision)
          | isNothing (v6BeforeElision progress) ->
              proceed progress {v6Room = v6Room progress - 1, v6BeforeElision = Just (v6Groups progress), v6Groups = [], v6NeedsColon = False} afterElision
        Just _ | v6NeedsColon progress -> group progress afterColon
        _ -> Nothing
      Just ('.', _)
        | isNothing (v6BeforeElision progress) && v6Room progress > 1 -> Nothing
        -- The group read before the dot is the address's first octet,
        -- when its digits could be one, and the address is read again
        -- from where that group starts.
        | octet : earlier <- v6Groups progress,
          couldBeOctet octet -> do
            ((a, b, c, d), rest) <- runStateT ipv4AddressRule (v6LastGroup progress)
            done progress {v6Room = v6Room progress - 1, v6Groups = c * 256 + d : a * 256 + b : earlier} rest
        | otherwise -> Nothing
      Just (c, _)
        | isJust (v6BeforeElision progress) && not (isHexDigit c) -> done progress input
        | not (v6NeedsColon progress) -> group progress input
        | otherwise -> Nothing
    -- A group of one to four hex digits.
    group progress input = do
      let digits = BC.takeWhile isHexDigit (BS.take 4 input)
      value <- if BS.null digits then Nothing else Just (BC.foldl' (\acc digit -> acc * 16 + digitToInt digit) 0 digits)
      proceed progress {v6Room = v6Room progress - 1, v6Groups = value : v6Groups progress, v6NeedsColon = True, v6LastGroup = input} (BS.drop (BS.length digits) input)
    proceed progress rest
      | v6Room progress == 0 = done progress rest
      | otherwise = go progress rest
    -- A @::@ stands for the groups there is still room for and one
    -- more, the one it took as it was read.
    done progress rest = Just (groups, rest)
      where
        groups = case v6BeforeElision progress of
          Nothing -> reverse (v6Groups progress)
          Just before -> reverse before ++ replicate (v6Room progress + 1) 0 ++ reverse (v6Groups progress)
    -- Whether a group's hex digits read as a decimal number up to 255
    -- (Boost's @maybe_octet@).
    couldBeOctet value = value <= 0x255 && (value `shiftR` 4) .&. 0xf <= 9 && value .&. 0xf <= 9

-- | An IPv6 address as Boost.URL prints one (@ipv6_address::print_impl@
-- at 1.89.0): each group in lower-case hex without leading zeros, and the
-- longest run of zero groups, the first of equals and a run of one group
-- too, written as @::@.  An address that maps an IPv4 one, five zero
-- groups and then @ffff@, has its last two groups in dotted decimal, and
-- its run of zeros is sought among the six before them.
renderIPv6 :: [Int] -> ByteString
renderIPv6 groups = BC.pack $ case groups of
  [0, 0, 0, 0, 0, 0xffff, high, low] -> eliding (take mappedPrefixGroups groups) ++ ":" ++ intercalate "." (map show (octets high ++ octets low))
  _ -> eliding groups
  where
    mappedPrefixGroups = 6
    octets g = [g `shiftR` 8, g .&. 0xff]
    hexGroup g = showHex g ""
    eliding shown = case longestZeroRun shown of
      Just (start, len) ->
        intercalate ":" (map hexGroup (take start shown)) ++ "::" ++ intercalate ":" (map hexGroup (drop (start + len) shown))
      Nothing -> intercalate ":" (map hexGroup shown)
    -- Each run of zero groups, as its first index and its length.
    zeroRuns entries = case dropWhile ((/= 0) . snd) entries of
      [] -> []
      zeros@((start, _) : _) ->
        let (run, rest) = span ((== 0) . snd) zeros
         in (start, length run) : zeroRuns rest
    longestZeroRun shown = foldl' pickLonger Nothing (zeroRuns (zip [0 :: Int ..] shown))
    pickLonger best run = case best of
      Just (_, bestLen) | bestLen >= snd run -> best
      _ -> Just run

-- ---------------------------------------------------------------------------
-- Pseudo-URLs
-- ---------------------------------------------------------------------------

-- | A URL as upstream's @EvalSettings::resolvePseudoUrl@ resolves one
-- (eval-settings.cc at 2.36.0): @channel:NAME@ is the tarball of that
-- channel's expressions on channels.nixos.org, and any other URL is
-- itself.
resolvePseudoUrl :: Text -> Text
resolvePseudoUrl url = case T.stripPrefix "channel:" url of
  Just channel -> "https://channels.nixos.org/" <> channel <> "/nixexprs.tar.xz"
  Nothing -> url

-- ---------------------------------------------------------------------------
-- Git URLs
-- ---------------------------------------------------------------------------

-- | A Git URL as upstream's @fixGitURL@ makes one: an absolute path
-- becomes a @file:\/\/\/@ URL, its bytes taken as they are; an SCP-style
-- @host:path@ becomes an @ssh:\/\/@ URL; anything else is parsed strictly,
-- and a @git+@ prefix dropped from its scheme.
fixGitUrl :: PathRules -> ByteString -> Checked ParsedUrl
fixGitUrl rules url
  | isAbsoluteHostPath rules url = pure (fileUrl (pathToUrlPath rules url))
  | otherwise =
      scpStyle url >>= \case
        Just parsed -> pure parsed
        Nothing -> do
          parsed <- parseUrl Strict url
          pure $ case parseUrlScheme (urlScheme parsed) of
            UrlScheme (Just "git") transport -> parsed {urlScheme = transport}
            _ -> parsed

-- | A @file@ URL of the path segments given, with an empty authority.
fileUrl :: [ByteString] -> ParsedUrl
fileUrl segments = ParsedUrl fileScheme (Just emptyAuthority) segments Map.empty BS.empty

-- | The URL @builtins.fetchGit@ reads a URL or a path it is given as: the
-- one 'fixGitUrl' makes, and on Windows also these, which upstream
-- refuses and nova-nix has handed git there: a UNC path, as a URL whose
-- path is the UNC path (RFC 8089, appendix E.3.2); a rooted path with no
-- drive, which store text is, and so is any path under a store with no
-- drive; and a @file@ URL whose authority is a drive or a UNC server
-- ('windowsFileUrl').  Such a URL that does not parse is refused as the
-- one given is.
fetchGitUrl :: PathRules -> ByteString -> Checked ParsedUrl
fetchGitUrl rules url = case rules of
  WindowsPaths
    | Just _ <- uncServer url -> pure (fileUrl (BS.empty : pathToUrlPath WindowsPaths (BS.drop 1 url)))
    | Just (lead, _) <- BC.uncons url, isSeparator WindowsPaths lead -> pure (fileUrl (pathToUrlPath WindowsPaths url))
    | Just spelled <- windowsFileUrl url -> fixGitUrl rules spelled `catchError` const (fixGitUrl rules url)
  _ -> fixGitUrl rules url

-- | The path a git input's @file@ URL names, as git is handed it: on
-- Windows a URL whose path is a UNC path names that path, read back as
-- 'fetchGitUrl' writes it; any other as 'urlPathToPath' reads it.
gitUrlPath :: PathRules -> [ByteString] -> Checked ByteString
gitUrlPath rules segments = case (rules, segments) of
  (WindowsPaths, unc : rest@(root : server : _))
    | BS.null unc, BS.null root, not (BS.null server) -> ("/" <>) <$> urlPathToPath WindowsPaths rest
  _ -> urlPathToPath rules segments

-- | A Windows UNC path's server and what follows it: two of one separator
-- and then the server's name, which together are the root name
-- libstdc++'s @std::filesystem::path@ reads in @\\\\server\\share@ or
-- @\/\/server\/share@, and not in a mix of the two separators.
uncServer :: ByteString -> Maybe (ByteString, ByteString)
uncServer path = case BC.unpack (BS.take 2 path) of
  [first, second]
    | first == second && isSeparator WindowsPaths first ->
        let (server, rest) = BC.break (isSeparator WindowsPaths) (BS.drop 2 path)
         in if BS.null server then Nothing else Just (server, rest)
  _ -> Nothing

-- | A Windows @file@ URL whose authority names where the file is, spelled
-- with an empty authority as RFC 8089 reads it (section 2 and appendix E):
-- a drive (@file:\/\/C:\/x@) names a local path, and any other host but
-- @localhost@, which upstream refuses, a UNC server, so
-- @file:\/\/server\/share@ names @\/\/server\/share@, spelled
-- @file:\/\/\/\/server\/share@ (appendix E.3.2).  'Nothing' for a URL
-- with no such authority.
windowsFileUrl :: ByteString -> Maybe ByteString
windowsFileUrl url = do
  let (scheme, afterScheme) = BS.breakSubstring "://" url
  rest <- BS.stripPrefix "://" afterScheme
  guard (utTransport (parseUrlScheme scheme) == fileScheme)
  let (authority, path) = BC.break (== '/') rest
  guard (not (BS.null authority) && BC.map toLower authority /= "localhost")
  pure $
    scheme <> case BC.unpack authority of
      [letter, ':'] | isAlpha letter -> ":///" <> authority <> path
      _ -> ":////" <> authority <> path

-- | The schemes Git reads as such, with and without @git+@: a URL with
-- one of them before its first colon is no SCP-style URL.
schemesSupportedByGit :: [ByteString]
schemesSupportedByGit = concat [[scheme, "git+" <> scheme] | scheme <- ["ssh", "http", "https", "file", "ftp", "ftps", "git"]]

-- | An SCP-style Git URL as upstream's @tryParseScpStyle@ reads one, or
-- 'Nothing' when the URL is not one: it holds no @:\/\/@, has a colon with
-- no @\/@ before it, does not start with a scheme Git knows, and a
-- bracketed host closes with @]@ right before the colon.  A relative path
-- is made absolute with a warning.
scpStyle :: ByteString -> Checked (Maybe ParsedUrl)
scpStyle url
  | "://" `BS.isInfixOf` url = pure Nothing
  | otherwise = case BC.elemIndex ':' url of
      Nothing -> pure Nothing
      Just firstColon
        | BC.elem '/' (BS.take firstColon url) -> pure Nothing
        | BS.take firstColon url `elem` schemesSupportedByGit -> pure Nothing
        | otherwise -> case bracketedHostEnd of
            BracketNotScp -> pure Nothing
            BracketHostEnds hostEnd -> Just <$> scpParts (BS.take hostEnd url) (BS.drop (hostEnd + 1) url)
            NoBracket -> Just <$> scpParts (BS.take firstColon url) (BS.drop (firstColon + 1) url)
  where
    bracketStart = case BS.breakSubstring "@[" url of
      (before, rest) | not (BS.null rest) -> Just (BS.length before + 1)
      _ -> if BC.isPrefixOf "[" url then Just 0 else Nothing
    bracketedHostEnd = case bracketStart of
      Nothing -> NoBracket
      Just start -> case BC.elemIndex ']' (BS.drop (start + 1) url) of
        Nothing -> NoBracket
        Just offset ->
          let close = start + 1 + offset
           in case BS.indexMaybe url (close + 1) of
                Just next | next == charByte ':' -> BracketHostEnds (close + 1)
                _ -> BracketNotScp
    scpParts hostWithUser pathView = do
      let (user, host) = case BC.break (== '@') hostWithUser of
            (name, rest) | Just after <- BC.stripPrefix "@" rest -> (Just name, after)
            _ -> (Nothing, hostWithUser)
      authority <- case () of
        _
          | Just (a, b, c, d) <- parseIPv4 host -> pure (Authority HostIPv4 (BC.pack (intercalate "." (map show [a, b, c, d]))) user Nothing Nothing)
          | Just inner <- BC.stripPrefix "[" host >>= BC.stripSuffix "]" -> case parseIPv6 inner of
              Just groups -> pure (Authority HostIPv6 (renderIPv6 groups) user Nothing Nothing)
              Nothing -> refuse ("Git SCP bracketed URL is not valid: " <> quoted inner <> " is not a valid IPv6 address")
          | otherwise -> pure (Authority HostName host user Nothing Nothing)
      when (BS.null pathView) $ refuse ("SCP-style Git URL " <> quoted url <> " has an empty path")
      let segments = BC.split '/' pathView
          parsed = ParsedUrl "ssh" (Just authority) segments Map.empty BS.empty
      case segments of
        first : _ | not (BS.null first) -> do
          let absolute = parsed {urlPath = BS.empty : segments}
              tilde = absolute {urlPath = BS.empty : "~" : segments}
          unless ("~" `BS.isPrefixOf` first) $
            warn
              ( "SCP-style URL "
                  <> quoted url
                  <> " has a relative path which cannot be faithfully converted to an SSH URL: we will convert it to an absolute path when making an SSH URL.\n\nUse an explicit absolute path:\n\n    "
                  <> bytesToTextLossy (host <> ":/" <> pathView)
                  <> "\n\nor with an explicit SSH URL:\n\n    "
                  <> bytesToTextLossy (renderUrl absolute)
                  <> "\n\ninstead, to explicitly use an absolute path (and silence this warning). Or, to be relative to the remote user's home directory:\n\n    "
                  <> bytesToTextLossy (host <> ":~/" <> pathView)
                  <> "\n\nor with an explicit SSH URL:\n\n    "
                  <> bytesToTextLossy (renderUrl tilde)
              )
          pure absolute
        _ -> pure parsed

-- | Where an SCP-style URL's bracketed host ends, when it has one.
data BracketedHost = NoBracket | BracketHostEnds !Int | BracketNotScp

-- ---------------------------------------------------------------------------
-- Paths
-- ---------------------------------------------------------------------------

-- | Whether a path is absolute as @std::filesystem::path@ reads one on
-- the host: rooted at @\/@ on POSIX, and with a drive and a separator
-- after it on Windows.
isAbsoluteHostPath :: PathRules -> ByteString -> Bool
isAbsoluteHostPath rules path = case rules of
  PosixPaths -> BC.isPrefixOf "/" path
  WindowsPaths -> case BC.unpack (BS.take 3 path) of
    [drive, ':', sep] -> isAlpha drive && isSeparator WindowsPaths sep
    _ -> False

-- | Whether a path starts at a root, and not at whatever directory it is read
-- from: an absolute one does, and so does one on Windows that starts with a
-- separator and names no drive.  That one is on the store's drive for nova-nix.
isRootedHostPath :: PathRules -> ByteString -> Bool
isRootedHostPath rules path = isAbsoluteHostPath rules path || maybe False (isSeparator rules . fst) (BC.uncons path)

isSeparator :: PathRules -> Char -> Bool
isSeparator rules c = c == '/' || (rules == WindowsPaths && c == '\\')

-- | A path's URL segments as upstream's @pathToUrlPath@ makes them: an
-- empty segment for a root directory, a drive as its own segment, then
-- the path's elements as @std::filesystem::path@ iterates them, separators
-- collapsed and a trailing one an empty element, and one more empty
-- segment when the path has no file name, as one ending in a separator
-- has not.
pathToUrlPath :: PathRules -> ByteString -> [ByteString]
pathToUrlPath rules path = root ++ drive ++ elements ++ [BS.empty | BS.null path || endsWithSeparator]
  where
    (driveName, afterDrive) = case (rules, BC.unpack (BS.take 2 path)) of
      (WindowsPaths, [letter, ':']) | isAlpha letter -> (Just (BS.take 2 path), BS.drop 2 path)
      _ -> (Nothing, path)
    rooted = maybe False (isSeparator rules . fst) (BC.uncons afterDrive)
    root = [BS.empty | rooted]
    drive = maybe [] pure driveName
    relative = BC.dropWhile (isSeparator rules) afterDrive
    pieces = filter (not . BS.null) (BC.splitWith (isSeparator rules) relative)
    endsWithSeparator = maybe False (isSeparator rules . snd) (BC.unsnoc path)
    elements = pieces ++ [BS.empty | not (BS.null relative) && endsWithSeparator]

-- | A path from URL segments as upstream's @urlPathToPath@ makes it: a
-- segment holding a @\/@ or a NUL is refused; a leading empty segment
-- roots it (at the drive the next segment names, on Windows); and each
-- further segment is appended as @std::filesystem::path@'s @\/=@ appends
-- it, an empty one adding a separator only after a file name.
urlPathToPath :: PathRules -> [ByteString] -> Checked ByteString
urlPathToPath rules segments = do
  mapM_ checkSegment segments
  pure $ case segments of
    [] -> BS.empty
    first : rest
      | BS.null first -> case (rules, rest) of
          (WindowsPaths, driveSegment : more) | isDrive driveSegment -> foldl' append (driveSegment <> "/") more
          _ -> foldl' append "/" rest
      | otherwise -> foldl' append BS.empty segments
  where
    checkSegment segment
      | BC.elem '/' segment = refuse ("URL path component " <> quoted segment <> " contains '/', which is not allowed in file names")
      | BC.elem '\0' segment = refuse ("URL path component " <> quoted (BC.concatMap (\c -> if c == '\0' then nulSymbol else BC.singleton c) segment) <> " contains NUL byte which is not allowed")
      | otherwise = pure ()
    isDrive segment = case BC.unpack segment of
      [letter, ':'] -> isAlpha letter
      _ -> False
    append acc segment
      | BS.null segment = if hasFileName acc then acc <> "/" else acc
      | BS.null acc = segment
      | hasFileName acc = acc <> "/" <> segment
      | otherwise = acc <> segment
    hasFileName acc = maybe False (not . isSeparator rules . snd) (BC.unsnoc acc)
    -- U+2400, SYMBOL FOR NULL, in UTF-8, as upstream spells a NUL in this
    -- message.
    nulSymbol = BS.pack [0xe2, 0x90, 0x80]
