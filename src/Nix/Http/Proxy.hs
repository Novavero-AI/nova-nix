-- | Which proxy a download or an upload goes through, read from the
-- environment as upstream's curl reads it (@proxy_detect_proxy@,
-- @proxy_check_noproxy@ and @parse_proxy@ in lib\/proxy.c and
-- @Curl_peer_from_proxy_url@ in lib\/peer.c at curl 8.23.0, which nix
-- 2.36.0 links, with the URL parser of lib\/urlapi.c).
--
-- The rules are pure: 'proxyRoute' takes the variables a transfer read
-- ('readProxyEnvironment'), the scheme of the URL and its host, and gives
-- the route, or why the proxy is refused ('ProxyRefusal').
-- "Nix.Http.Manager" makes the connections each route names.  The
-- variables are the environment's bytes, as curl reads them, so
-- credentials go on the wire as the environment held them.
module Nix.Http.Proxy
  ( -- * The environment
    ProxyEnvironment (..),
    noProxyEnvironment,
    readProxyEnvironment,

    -- * The route
    TransferScheme (..),
    ProxyRoute (..),
    ProxyEndpoint (..),
    ProxyCredentials (..),
    SocksProxy (..),
    SocksVersion (..),
    SocksPlace (..),
    ProxyRefusal (..),
    proxyRefusalMessage,
    proxyRoute,
    noProxyMatches,

    -- * A proxy's URL
    ProxyUrl (..),
    ProxyType (..),
    parseProxyUrl,
    normalizeHost,
    ipv4Normalize,
    removeDotSegments,

    -- * Addresses
    inetPton4,
    inetPton6,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (Exception)
import Control.Monad (unless, when, (>=>))
import Data.Bits (shiftL, shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAlpha, isAlphaNum, isAsciiUpper, isDigit, isHexDigit, isOctDigit, ord, toLower)
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word8)
import Nix.Environment (EnvLookup (..), lookupEnvBytes)

-- ---------------------------------------------------------------------------
-- The environment
-- ---------------------------------------------------------------------------

-- | The variables curl reads a proxy from, each the first of its names
-- that is set to something, as @curl_getenv@ reads one: an empty value
-- is no value.  On Windows the environment's names are one in any case,
-- as curl reads them there too.
data ProxyEnvironment = ProxyEnvironment
  { -- | @http_proxy@, for an @http@ URL.  curl never reads @HTTP_PROXY@,
    -- which a CGI request sets through its @Proxy:@ header.
    peHttpProxy :: !(Maybe ByteString),
    -- | @https_proxy@, else @HTTPS_PROXY@, for an @https@ URL.
    peHttpsProxy :: !(Maybe ByteString),
    -- | @all_proxy@, else @ALL_PROXY@, for a URL its own variable names
    -- none for.
    peAllProxy :: !(Maybe ByteString),
    -- | @no_proxy@, else @NO_PROXY@: the hosts no proxy is used for.
    peNoProxy :: !(Maybe ByteString)
  }
  deriving (Eq, Ord)

-- | The variables, each proxy's value without its login ('withoutLogin'),
-- so an environment can be shown and logged.
instance Show ProxyEnvironment where
  showsPrec d (ProxyEnvironment plain secure every none) =
    showParen (d > 10) $
      showString "ProxyEnvironment "
        . value plain
        . showChar ' '
        . value secure
        . showChar ' '
        . value every
        . showChar ' '
        . showsPrec 11 none
    where
      value = showsPrec 11 . fmap withoutLogin

-- | An environment that names no proxy.
noProxyEnvironment :: ProxyEnvironment
noProxyEnvironment = ProxyEnvironment Nothing Nothing Nothing Nothing

-- | The proxy variables of this process's environment, as a transfer
-- starts, which is when curl reads them.  A Windows value with no UTF-8
-- form names no proxy.
readProxyEnvironment :: IO ProxyEnvironment
readProxyEnvironment =
  ProxyEnvironment
    <$> variable ["http_proxy"]
    <*> variable ["https_proxy", "HTTPS_PROXY"]
    <*> variable ["all_proxy", "ALL_PROXY"]
    <*> variable ["no_proxy", "NO_PROXY"]
  where
    variable names = foldr (<|>) Nothing <$> traverse (fmap value . lookupEnvBytes) names
    value found = case found of
      EnvValue held | not (BS.null held) -> Just held
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- The route
-- ---------------------------------------------------------------------------

-- | The scheme of the URL a transfer requests, which picks the variable.
data TransferScheme
  = -- | @http@
    PlainScheme
  | -- | @https@
    SecureScheme
  deriving (Eq, Show)

-- | Where a transfer's connection goes.
data ProxyRoute
  = -- | Straight to the URL's host.
    DirectRoute
  | -- | Through an HTTP proxy, a request in plain text for an @http@ URL
    -- and a tunnel it opens with @CONNECT@ for an @https@ one, with the
    -- credentials it is given.
    HttpProxyRoute !ProxyEndpoint !(Maybe ProxyCredentials)
  | -- | Through a SOCKS proxy.
    SocksRoute !SocksProxy
  deriving (Eq, Show)

-- | A proxy's host, an IPv6 address without its brackets and with its
-- zone, and its port.
data ProxyEndpoint = ProxyEndpoint
  { endpointHost :: !ByteString,
    endpointPort :: !Int
  }
  deriving (Eq, Show)

-- | The user and password a proxy's URL holds, decoded to their bytes:
-- there are some whenever the URL has a login, even an empty one, and a
-- user with no password has an empty one, as curl reads them.  A SOCKS5
-- proxy is offered them however empty; an HTTP proxy is sent none when
-- both are.
data ProxyCredentials = ProxyCredentials
  { credentialsUser :: !ByteString,
    credentialsPassword :: !ByteString
  }
  deriving (Eq)

-- | The user, and the password redacted, so a route or a proxy's URL that
-- holds credentials can be shown and logged.
instance Show ProxyCredentials where
  showsPrec d (ProxyCredentials user _) =
    showParen (d > 10) (showString "ProxyCredentials " . showsPrec 11 user . showString " <redacted>")

-- | A SOCKS proxy: the protocol, where it is, and the credentials it is
-- given.
data SocksProxy = SocksProxy
  { socksVersion :: !SocksVersion,
    socksPlace :: !SocksPlace,
    socksCredentials :: !(Maybe ProxyCredentials)
  }
  deriving (Eq, Show)

-- | The SOCKS protocols curl speaks, which decide where the host a
-- connection is for is resolved.
data SocksVersion
  = -- | SOCKS4, the host resolved here to an IPv4 address.
    Socks4
  | -- | SOCKS4a, the host's name resolved by the proxy.
    Socks4a
  | -- | SOCKS5, the host resolved here.
    Socks5
  | -- | SOCKS5 with the host's name resolved by the proxy.
    Socks5h
  deriving (Eq, Show)

-- | Where a SOCKS proxy listens.
data SocksPlace
  = -- | A host and port.
    SocksAt !ProxyEndpoint
  | -- | A Unix socket, a proxy at @localhost@ whose URL has a path: the
    -- path's bytes.
    SocksUnixSocket !ByteString
  deriving (Eq, Show)

-- | Why a transfer's proxy is refused, each kind as upstream classifies
-- the curl code behind it.  A refusal that names the variable's value
-- names it without its login ('withoutLogin'), so a password the value
-- holds is in no message and no log.
data ProxyRefusal
  = -- | A value curl's URL parser refuses (@CURLE_COULDNT_RESOLVE_PROXY@),
    -- which upstream retries: @Unsupported proxy syntax@, with the value
    -- and the parser's words.
    UnparsableProxy !ByteString !String
  | -- | A scheme curl names no proxy by (@CURLE_COULDNT_CONNECT@), which
    -- upstream retries, with the value.
    UnknownProxyScheme !ByteString
  | -- | Credentials whose escapes decode to a control character
    -- (@CURLE_URL_MALFORMAT@), which upstream does not retry.
    MalformedProxyUrl
  | -- | The path of a SOCKS proxy's Unix socket, whose escapes decode to a
    -- control character: curl's @Curl_peer_from_proxy_url@ fails it as
    -- out of memory (@CURLE_OUT_OF_MEMORY@), which upstream retries.
    UndecodableSocketPath
  | -- | An HTTPS proxy, which nova-nix cannot reach where curl can, named
    -- by its scheme, host and port; no retry changes that.
    HttpsProxyUnsupported !ProxyEndpoint
  deriving (Eq, Show)

instance Exception ProxyRefusal

-- | The message a refused proxy fails a transfer with: curl's for the
-- refusals it shares, which name the variable's value as curl names it,
-- but for its login.
proxyRefusalMessage :: ProxyRefusal -> String
proxyRefusalMessage refusal = case refusal of
  UnparsableProxy value problem -> "Unsupported proxy syntax in '" <> shown value <> "': " <> problem
  UnknownProxyScheme value -> "Unsupported proxy scheme for '" <> shown value <> "'"
  MalformedProxyUrl -> "URL using bad/illegal format or missing URL"
  UndecodableSocketPath -> "the path of the SOCKS proxy's Unix socket decodes to a control character"
  HttpsProxyUnsupported (ProxyEndpoint host port) -> "nova-nix cannot reach the proxy 'https://" <> shown (bracketed host) <> ":" <> show port <> "' over HTTPS"
  where
    bracketed host = if BS8.elem ':' host then "[" <> host <> "]" else host

-- | Bytes as a message shows them: decoded as UTF-8, leniently, as
-- nova-nix shows text it only displays.  The bytes themselves are what a
-- transfer uses.
shown :: ByteString -> String
shown = T.unpack . TE.decodeUtf8Lenient

-- | A proxy variable's value as a refusal names it: its scheme and the
-- slashes after it, then what follows the last @\@@ of the rest, so no
-- part of a login is kept, even in a value curl's parser refuses.
withoutLogin :: ByteString -> ByteString
withoutLogin value = lead <> maybe rest (\at -> BS.drop (at + 1) rest) (BS8.elemIndexEnd '@' rest)
  where
    (lead, rest) = case urlScheme value of
      Just name ->
        let afterColon = BS.drop (BS.length name + 1) value
            slashes = BS8.takeWhile (== '/') afterColon
         in (name <> ":" <> slashes, BS.drop (BS.length slashes) afterColon)
      Nothing -> (BS.empty, value)

-- | The route a transfer to the host given takes, by curl's rules: none
-- when @no_proxy@ matches the host ('noProxyMatches'), else the proxy the
-- scheme's variable names, else @all_proxy@'s.  @no_proxy@ is matched
-- before the proxy's value is parsed, so a host it matches goes straight
-- there whatever the value holds.
proxyRoute :: ProxyEnvironment -> TransferScheme -> ByteString -> Either ProxyRefusal ProxyRoute
proxyRoute env scheme host
  | maybe False (noProxyMatches (normalizeHost host)) (peNoProxy env) = Right DirectRoute
  | otherwise = maybe (Right DirectRoute) (parseProxyUrl >=> routeOf) detected
  where
    detected = case scheme of
      PlainScheme -> peHttpProxy env <|> peAllProxy env
      SecureScheme -> peHttpsProxy env <|> peAllProxy env
    routeOf url = case puType url of
      -- An HTTP proxy is sent credentials only when one is not empty, as
      -- curl sends no @Proxy-Authorization@ for an empty login.
      HttpProxy -> Right (HttpProxyRoute (endpoint url) (puCredentials url >>= sent))
      HttpsProxy -> Left (HttpsProxyUnsupported (endpoint url))
      Socks4Proxy -> Right (socks Socks4 url)
      Socks4aProxy -> Right (socks Socks4a url)
      Socks5Proxy -> Right (socks Socks5 url)
      Socks5hProxy -> Right (socks Socks5h url)
    sent credentials@(ProxyCredentials user password)
      | BS.null user && BS.null password = Nothing
      | otherwise = Just credentials
    socks version url = SocksRoute (SocksProxy version (maybe (SocksAt (endpoint url)) SocksUnixSocket (puUnixSocket url)) (puCredentials url))
    endpoint url = ProxyEndpoint (puHost url) (puPort url)

-- | The host a URL names as curl holds it for @no_proxy@: an IPv6
-- address without its brackets, and an IPv4 address in any form curl
-- reads one in, such as @127.1@, as its four decimal numbers.
normalizeHost :: ByteString -> ByteString
normalizeHost host = case BS8.uncons host of
  Just ('[', rest) | Just (address, ']') <- BS8.unsnoc rest -> address
  _ -> fromMaybe host (ipv4Normalize host)

-- | Whether @no_proxy@'s value matches the host, as curl's
-- @proxy_check_noproxy@ matches it: @*@ matches every host, and
-- otherwise each entry of a list separated by commas, with blanks
-- around them, until an entry is followed by anything but a comma.  For
-- a host that is an IPv4 or IPv6 address an entry is an address, with a
-- prefix length after a slash, and for a name it is the name or any name
-- under it, in any case, a leading and a trailing dot ignored.
noProxyMatches :: ByteString -> ByteString -> Bool
noProxyMatches name noProxy
  | BS.null name || BS.null noProxy = False
  | noProxy == "*" = True
  | otherwise = any matches (patterns noProxy)
  where
    matches entry = case nameKind of
      AsIPv4 -> matchIPv4 entry name
      AsIPv6 -> matchIPv6 entry name
      AsName -> matchName entry hostName
    nameKind
      | isJust (inetPton4 name) = AsIPv4
      | isJust (inetPton6 name) = AsIPv6
      | otherwise = AsName
    hostName = fromMaybe name (BS8.stripSuffix "." name)
    patterns str =
      let (entry, rest) = BS8.break (\c -> isBlank c || c == ',') (BS8.dropWhile isBlank str)
       in [entry | not (BS.null entry)] <> case BS8.uncons (BS8.dropWhile isBlank rest) of
            Just (',', more) -> patterns (BS8.dropWhile (== ',') more)
            _ -> []
    isBlank c = c == ' ' || c == '\t'

-- | How a host is matched against @no_proxy@.
data NameKind = AsIPv4 | AsIPv6 | AsName

-- | curl's @match_host@: the entry, a trailing and then a leading dot
-- dropped, is the name or the end of it after a dot, in any case.
matchName :: ByteString -> ByteString -> Bool
matchName entry name
  | BS.length token == BS.length name = caseEqual token name
  | otherwise = case BS8.unsnoc before of
      Just (_, '.') -> caseEqual token after
      _ -> False
  where
    withoutTrailing = fromMaybe entry (BS8.stripSuffix "." entry)
    token = fromMaybe withoutTrailing (BS8.stripPrefix "." withoutTrailing)
    -- A token longer than the name leaves nothing before it.
    (before, after) = BS.splitAt (BS.length name - BS.length token) name
    caseEqual a b = BS8.map asciiLower a == BS8.map asciiLower b

-- | curl's @match_ip@ and @cidr4_match@ for an IPv4 host: the entry's
-- address, before a slash and its prefix length, is the host's, in the
-- prefix's leading bits when the length is neither 0 nor 32.
matchIPv4 :: ByteString -> ByteString -> Bool
matchIPv4 entry host = withPrefix entry $ \network bits ->
  case (inetPton4 host, inetPton4 network) of
    (Just address, Just check)
      | bits > 32 -> False
      | bits /= 0 && bits /= 32 -> (address `xor` check) .&. (0xffffffff `shiftL` (32 - bits)) == 0
      | otherwise -> address == check
    _ -> False

-- | curl's @match_ip@ and @cidr6_match@ for an IPv6 host: the prefix's
-- whole bytes, then its remaining bits, are the entry's address's, a
-- length of 0 being all 128.
matchIPv6 :: ByteString -> ByteString -> Bool
matchIPv6 entry host = withPrefix entry $ \network bits ->
  let prefix = if bits == 0 then 128 else bits
      (whole, rest) = prefix `divMod` 8
   in case (inetPton6 host, inetPton6 network) of
        (Just address, Just check)
          | whole > 16 || (whole == 16 && rest /= 0) -> False
          | otherwise -> BS.take whole address == BS.take whole check && (rest == 0 || partialByte rest (BS.indexMaybe address whole) (BS.indexMaybe check whole))
        _ -> False
  where
    -- The leading bits of the byte after the whole ones, which a prefix
    -- that is not a whole number of bytes ends in.
    partialByte bits (Just a) (Just b) = (a `xor` b) .&. (0xff `shiftL` (8 - bits)) == 0
    partialByte _ _ _ = False

-- | The address of a @no_proxy@ entry and the prefix length after its
-- slash, 0 for none, handed to the match; an entry of 128 characters or
-- more, or a length that is not a number up to 128, matches nothing.
withPrefix :: ByteString -> (ByteString -> Int -> Bool) -> Bool
withPrefix entry match
  | BS.length entry >= 128 = False
  | otherwise = case BS8.break (== '/') entry of
      (network, slashed) -> case BS8.uncons slashed of
        Just (_, digits) -> maybe False (match network . fromInteger) (numberUpTo 10 128 digits)
        Nothing -> match network 0

-- ---------------------------------------------------------------------------
-- A proxy's URL
-- ---------------------------------------------------------------------------

-- | A proxy as its variable names it.
data ProxyUrl = ProxyUrl
  { puType :: !ProxyType,
    -- | The host, an IPv4 address in decimal and an IPv6 address without
    -- its brackets.
    puHost :: !ByteString,
    -- | The port: the type's own when the URL names none, or names the
    -- default port of the scheme curl guesses for a URL without one.
    puPort :: !Int,
    -- | The user and password, decoded to their bytes.
    puCredentials :: !(Maybe ProxyCredentials),
    -- | For a SOCKS proxy at @localhost@, the Unix socket its URL's path
    -- names, decoded to its bytes.
    puUnixSocket :: !(Maybe ByteString)
  }
  deriving (Eq, Show)

-- | The kinds of proxy curl tells apart by the URL's scheme.
data ProxyType
  = -- | @http@, or no scheme.
    HttpProxy
  | -- | @https@: TLS to the proxy itself.
    HttpsProxy
  | -- | @socks4@, or @socks@.
    Socks4Proxy
  | -- | @socks4a@
    Socks4aProxy
  | -- | @socks5@
    Socks5Proxy
  | -- | @socks5h@
    Socks5hProxy
  deriving (Eq, Show)

-- | A proxy variable's value read as curl's @parse_proxy@ and
-- @Curl_peer_from_proxy_url@ read it: a URL whose scheme, when it has
-- one, picks the type, and an HTTP proxy when it has none; its user and
-- password, decoded once the URL has parsed; and its host and port, the
-- type's default port (80, 443, and 1080 for SOCKS) when it names none.
-- curl guesses a scheme for a URL without one by the host's start
-- (@ftp.@, @dict.@, @ldap.@, @imap.@, @smtp.@ and @pop3.@, else @http@)
-- and drops a port that is that scheme's default, so the type's default
-- takes its place.  A SOCKS proxy at @localhost@ with a path is a Unix
-- socket at the path, its dot segments removed and then decoded.
parseProxyUrl :: ByteString -> Either ProxyRefusal ProxyUrl
parseProxyUrl value = do
  url <- either (Left . UnparsableProxy (withoutLogin value)) Right (parseUrl value)
  proxyType <- maybe (Right HttpProxy) typeOf (uScheme url)
  -- curl reads the proxy's place, the socket's path included, before
  -- its credentials.
  unixSocket <- socketPath proxyType url
  user <- traverse decodeLogin (uUser url)
  password <- traverse decodeLogin (uPassword url)
  pure
    ProxyUrl
      { puType = proxyType,
        puHost = uHost url,
        puPort = portOf proxyType url,
        puCredentials = (\named -> ProxyCredentials named (fromMaybe BS.empty password)) <$> user,
        puUnixSocket = unixSocket
      }
  where
    typeOf scheme = case scheme of
      "https" -> Right HttpsProxy
      "socks5h" -> Right Socks5hProxy
      "socks5" -> Right Socks5Proxy
      "socks4a" -> Right Socks4aProxy
      "socks4" -> Right Socks4Proxy
      "socks" -> Right Socks4Proxy
      "http" -> Right HttpProxy
      _ -> Left (UnknownProxyScheme (withoutLogin value))
    decodeLogin = maybe (Left MalformedProxyUrl) Right . urlDecode
    portOf proxyType url = case uPort url of
      Just given
        | isNothing (uScheme url) && given == guessedDefaultPort (uHost url) -> defaultPort proxyType
        | otherwise -> given
      Nothing -> defaultPort proxyType
    defaultPort proxyType = case proxyType of
      HttpProxy -> 80
      HttpsProxy -> 443
      _ -> 1080
    socketPath proxyType url
      | proxyType `elem` [Socks4Proxy, Socks4aProxy, Socks5Proxy, Socks5hProxy] && BS8.map asciiLower (uHost url) == "localhost" =
          case urlDecode (removeDotSegments (canonicalDots (if BS.null (uPath url) then "/" else uPath url))) of
            Nothing -> Left UndecodableSocketPath
            Just "/" -> Right Nothing
            Just path -> Right (Just path)
      | otherwise = Right Nothing

-- | The default port of the scheme curl guesses for a URL without one,
-- by its host's start (@guess_scheme@ in urlapi.c).
guessedDefaultPort :: ByteString -> Int
guessedDefaultPort host = case [port | (start, port) <- guesses, start `BS.isPrefixOf` BS8.map asciiLower host] of
  port : _ -> port
  [] -> 80
  where
    guesses = [("ftp.", 21), ("dict.", 2628), ("ldap.", 389), ("imap.", 143), ("smtp.", 25), ("pop3.", 110)]

-- | A path's encoded dots, @%2e@ in either case, as dots, which curl's
-- @is_dot@ reads as dots when it removes dot segments; decoding makes the
-- rest of them dots anyway.
canonicalDots :: ByteString -> ByteString
canonicalDots = BS.concat . pieces
  where
    pieces str = case BS8.elemIndex '%' str of
      Nothing -> [str]
      Just at ->
        let (before, from) = BS.splitAt at str
         in case BS8.unpack (BS.take 3 from) of
              ['%', '2', e] | asciiLower e == 'e' -> before : "." : pieces (BS.drop 3 from)
              _ -> before : "%" : pieces (BS.drop 1 from)

-- | RFC 3986's @remove_dot_segments@ (5.2.4), as curl's @dedotdotify@
-- applies it to a URL's path.  A path it gives has no dot segment left,
-- so a second pass changes nothing.
removeDotSegments :: ByteString -> ByteString
removeDotSegments = BS.concat . reverse . go []
  where
    -- The output's segments, last first, for the input left.  A segment
    -- is a slice of the input, and so is what a dot segment leaves: the
    -- slash that starts what follows it.
    go output input
      | Just rest <- BS.stripPrefix "../" input = go output rest
      | Just rest <- BS.stripPrefix "./" input = go output rest
      | "/./" `BS.isPrefixOf` input = go output (BS.drop 2 input)
      | input == "/." = go output "/"
      | "/../" `BS.isPrefixOf` input = go (drop 1 output) (BS.drop 3 input)
      | input == "/.." = go (drop 1 output) "/"
      | input == "." || input == ".." || BS.null input = output
      | otherwise =
          let lead = if "/" `BS.isPrefixOf` input then 1 else 0
              taken = lead + BS.length (BS8.takeWhile (/= '/') (BS.drop lead input))
           in go (BS.take taken input : output) (BS.drop taken input)

-- | The parts of a URL a proxy is read from.
data Url = Url
  { uScheme :: !(Maybe ByteString),
    -- | The user, as the URL writes it.
    uUser :: !(Maybe ByteString),
    -- | The password, as the URL writes it.
    uPassword :: !(Maybe ByteString),
    uHost :: !ByteString,
    uPort :: !(Maybe Int),
    -- | The path, as the URL writes it, before any query or fragment.
    uPath :: !ByteString
  }

-- | Whether a URL wrote its scheme, or curl guesses one for it, which
-- decides what a colon with no port after it means.
data SchemeSource = WrittenScheme | GuessedScheme
  deriving (Eq)

-- | curl's @parseurl@ with @CURLU_GUESS_SCHEME@, as far as a proxy reads
-- the URL: a scheme is the characters 'urlScheme' takes before @:\/@, and
-- with one the host follows one to three slashes.  'Left' is
-- @curl_url_strerror@'s text.
parseUrl :: ByteString -> Either String Url
parseUrl url = do
  when (BS.length url > 8000000) (Left "Malformed input to a URL function")
  let scheme = urlScheme url
  hostStart <- case scheme of
    Nothing -> Right url
    Just name -> do
      let afterColon = BS.drop (BS.length name + 1) url
          slashes = BS.length (BS8.takeWhile (== '/') (BS.take 4 afterColon))
      when (slashes > 3) (Left "Unsupported number of slashes following scheme")
      Right (BS.drop slashes afterColon)
  let (authority, rest) = BS8.break (\c -> c == '/' || c == '?' || c == '#') hostStart
  when (BS.null authority) (Left "No host present")
  (user, password, hostAndPort) <- splitLogin authority
  (host, port) <- splitPort hostAndPort (maybe GuessedScheme (const WrittenScheme) scheme)
  decoded <- if BS8.elem '%' host then maybe (Left "Bad hostname") Right (urlDecode host) else Right host
  checked <-
    if "[" `BS.isPrefixOf` hostAndPort
      then ipv6Host decoded
      else maybe (hostnameCheck decoded) Right (ipv4Normalize decoded)
  path <- checkRest rest
  Right Url {uScheme = BS8.map asciiLower <$> scheme, uUser = user, uPassword = password, uHost = checked, uPort = port, uPath = path}
  where
    checkRest rest = do
      let (beforeFragment, fragment) = BS8.break (== '#') rest
          (path, query) = BS8.break (== '?') beforeFragment
      when (badOctets (BS.drop 1 fragment)) (Left "Bad fragment")
      when (badOctets query) (Left "Bad query")
      when (badOctets path) (Left "Bad path")
      Right path

-- | The scheme of a URL as curl finds it when it may guess one
-- (@Curl_is_absolute_url@): a letter, then up to 39 letters, digits,
-- @+@, @-@ and @.@, ended by a colon that a slash follows.
urlScheme :: ByteString -> Maybe ByteString
urlScheme url = case BS8.uncons url of
  Just (first, more)
    | isAscii first && isAlpha first ->
        let name = BS8.cons first (BS8.takeWhile schemeChar (BS.take 39 more))
         in if ":/" `BS.isPrefixOf` BS.drop (BS.length name) url then Just name else Nothing
  _ -> Nothing
  where
    schemeChar c = isAscii c && (isAlphaNum c || c == '+' || c == '-' || c == '.')

-- | The user and the password before the first @\@@ of the authority,
-- split at the first colon, as the URL writes them, and the rest: curl's
-- @parse_hostname_login@, a user or password holding a control character
-- or a space refused.
splitLogin :: ByteString -> Either String (Maybe ByteString, Maybe ByteString, ByteString)
splitLogin authority = case BS8.break (== '@') authority of
  (login, at) | Just (_, rest) <- BS8.uncons at -> do
    let (user, password) = case BS8.break (== ':') login of
          (named, colon) -> (named, snd <$> BS8.uncons colon)
    when (badOctets user) (Left "Bad user")
    when (maybe False badOctets password) (Left "Bad password")
    Right (Just user, password, rest)
  _ -> Right (Nothing, Nothing, authority)

-- | The host and the port, curl's @parse_port@: an IPv6 address ends at
-- its bracket, which only a colon may follow, and any other host at its
-- first colon.  A colon with nothing after it is the default port in a
-- URL that wrote its scheme and refused in one whose scheme is guessed.
-- A port is a decimal number up to 65535.  An empty host is refused
-- before the port is.
splitPort :: ByteString -> SchemeSource -> Either String (ByteString, Maybe Int)
splitPort hostAndPort source = case BS8.uncons hostAndPort of
  Just ('[', bracketedRest) -> case BS8.break (== ']') bracketedRest of
    (address, closing) -> case BS8.uncons closing of
      Nothing -> withHost "Bad IPv6 address"
      Just (_, after) ->
        let bracketed = "[" <> address <> "]"
         in case BS8.uncons after of
              Nothing -> Right (bracketed, Nothing)
              Just (':', port) -> portOf bracketed port
              Just _ -> withHost notAPort
  _ -> case BS8.break (== ':') hostAndPort of
    (host, colon) -> case BS8.uncons colon of
      Just (_, port) -> portOf host port
      Nothing -> nonEmpty host >> Right (host, Nothing)
  where
    notAPort = "Port number was not a decimal number between 0 and 65535"
    backslash = "Found a backslash where a forward slash was expected"
    withHost problem = nonEmpty (BS8.takeWhile (/= ':') hostAndPort) >> Left problem
    nonEmpty host = when (BS.null host) (Left "No host present")
    portOf host port = do
      nonEmpty host
      case BS8.uncons port of
        Nothing
          | source == WrittenScheme -> Right (host, Nothing)
          | otherwise -> Left notAPort
        Just ('\\', _) -> Left backslash
        Just _ ->
          let (digits, end) = BS8.span isDigit port
           in case numberUpTo 10 65535 digits of
                Nothing -> Left notAPort
                Just number
                  | "\\" `BS.isPrefixOf` end -> Left backslash
                  | not (BS.null end) -> Left notAPort
                  | otherwise -> Right (host, Just (fromInteger number))

-- | An IPv6 host in its brackets, as curl's @ipv6_parse@ reads it: hex
-- digits, colons and dots, then a zone after a @%@ (or its encoding
-- @%25@) of up to 15 characters, the address one @inet_pton@ reads.  The
-- host is the address without its brackets, and the zone after a @%@.
ipv6Host :: ByteString -> Either String ByteString
ipv6Host bracketed
  | BS.length bracketed < 4 = Left "Bad IPv6 address"
  | otherwise = do
      let inner = BS.drop 1 (BS.take (BS.length bracketed - 1) bracketed)
          (address, afterAddress) = BS8.span (\c -> isHexDigit c || c == ':' || c == '.') inner
      zone <- case BS8.uncons afterAddress of
        Nothing -> Right Nothing
        Just ('%', zoned) ->
          let named = case BS.stripPrefix "25" zoned of
                Just afterEscape | not (BS.null afterEscape) -> afterEscape
                _ -> zoned
           in if BS.null named || BS.length named > 15 || BS8.any invalidHostChar named
                then Left "Bad IPv6 address"
                else Right (Just named)
        Just _ -> Left "Bad IPv6 address"
      unless (isJust (inetPton6 address)) (Left "Bad IPv6 address")
      Right (address <> maybe BS.empty (BS8.cons '%') zone)

-- | curl's @hostname_check@: no character of its table, and neither two
-- trailing dots nor a lone dot.
hostnameCheck :: ByteString -> Either String ByteString
hostnameCheck host
  | BS8.any invalidHostChar host = Left "Bad hostname"
  | ".." `BS.isSuffixOf` host = Left "Bad hostname"
  | host == "." = Left "Bad hostname"
  | otherwise = Right host

-- | The characters curl's @invalid_host_char@ refuses in a host name:
-- every control character, a space, and @!\"#$%&'()*+,\/:;\<=>?\@[\\]^\`{|}@.
invalidHostChar :: Char -> Bool
invalidHostChar c = isAscii c && (ord c < 0x20 || ord c == 0x7f || c `elem` (" !\"#$%&'()*+,/:;<=>?@[\\]^`{|}" :: String))

-- | curl's @ipv4_normalize@: a host that starts with a digit and is one
-- to four numbers, decimal, octal after a @0@ or hex after @0x@, separated
-- by dots, a trailing dot swallowed, as the four decimal numbers of the
-- address they make (the last number filling the bytes left); 'Nothing'
-- for a host that is a name.  A dotted quad of decimal numbers is itself.
ipv4Normalize :: ByteString -> Maybe ByteString
ipv4Normalize host = case BS8.uncons host of
  Just (first, _) | isDigit first -> numbers [] host >>= address
  _ -> Nothing
  where
    numbers parts str = do
      (part, rest) <- number parts str
      let collected = maybe parts (\n -> parts <> [n]) part
      case BS8.uncons rest of
        Just ('.', after)
          | length collected == 4 -> if BS.null after then Just collected else Nothing
          | otherwise -> numbers collected after
        Nothing -> Just collected
        Just _ -> Nothing
    -- One number and what follows it, or none for the end after a
    -- trailing dot.
    number parts str = case BS8.unpack (BS.take 2 str) of
      ['0', x] | asciiLower x == 'x' -> case BS8.span isHexDigit (BS.drop 2 str) of
        (digits, after) -> (\n -> (Just n, after)) <$> numberUpTo 16 maxAddress digits
      '0' : _ -> case BS8.span isOctDigit str of
        (digits, after) -> (\n -> (Just n, after)) <$> numberUpTo 8 maxAddress digits
      _ -> case BS8.span isDigit str of
        (digits, after)
          | BS.null digits -> if not (null parts) && BS.null after then Just (Nothing, after) else Nothing
          | otherwise -> (\n -> (Just n, after)) <$> numberUpTo 10 maxAddress digits
    maxAddress = toInteger (maxBound :: Word32)
    address parts =
      BS8.intercalate "." . map (BS8.pack . show) <$> case parts of
        [a] -> Just [a `shiftR` 24, (a `shiftR` 16) .&. 0xff, (a `shiftR` 8) .&. 0xff, a .&. 0xff]
        [a, b] | a <= 0xff && b <= 0xffffff -> Just [a, (b `shiftR` 16) .&. 0xff, (b `shiftR` 8) .&. 0xff, b .&. 0xff]
        [a, b, c] | a <= 0xff && b <= 0xff && c <= 0xffff -> Just [a, b, (c `shiftR` 8) .&. 0xff, c .&. 0xff]
        [a, b, c, d] | all (<= 0xff) [a, b, c, d] -> Just [a, b, c, d]
        _ -> Nothing

-- | The number digits give in a base, read only while it stays within the
-- bound, as curl's @curlx_str_number@ reads a port: 'Nothing' for no
-- digits, a digit the base has no place for, or a number past the bound,
-- which is found at the digit that passes it.
numberUpTo :: Integer -> Integer -> ByteString -> Maybe Integer
numberUpTo base bound digits
  | BS.null digits = Nothing
  | otherwise = go 0 digits
  where
    go acc str = case BS.uncons str of
      Nothing -> Just acc
      Just (byte, rest)
        | Just digit <- toInteger <$> hexValue byte,
          digit < base,
          let next = acc * base + digit,
          next <= bound ->
            go next rest
        | otherwise -> Nothing

-- | Decode @%XX@ escapes as curl's @Curl_urldecode@ does, a @%@ that two
-- hex digits do not follow kept as it is, refusing a decoded control
-- character.
urlDecode :: ByteString -> Maybe ByteString
urlDecode = fmap BS.concat . pieces
  where
    pieces str = case BS8.elemIndex '%' str of
      Nothing -> Just [str]
      Just at ->
        let (before, from) = BS.splitAt at str
         in case BS.unpack (BS.take 3 from) of
              [_, high, low]
                | Just highValue <- hexValue high,
                  Just lowValue <- hexValue low ->
                    let byte = highValue * 16 + lowValue
                     in if byte < 0x20 then Nothing else (\rest -> before : BS.singleton (fromIntegral byte) : rest) <$> pieces (BS.drop 3 from)
              _ -> (\rest -> before : "%" : rest) <$> pieces (BS.drop 1 from)

-- | The value of an ASCII hex digit, given its byte.
hexValue :: Word8 -> Maybe Int
hexValue byte
  | byte >= 0x30 && byte <= 0x39 = Just (fromIntegral byte - 0x30)
  | byte >= 0x41 && byte <= 0x46 = Just (fromIntegral byte - 0x41 + 10)
  | byte >= 0x61 && byte <= 0x66 = Just (fromIntegral byte - 0x61 + 10)
  | otherwise = Nothing

-- | The byte of an ASCII character.
asciiByte :: Char -> Word8
asciiByte = fromIntegral . ord

-- | Whether text holds a byte curl's @badoctets@ refuses without
-- @CURLU_ALLOW_SPACE@: a control character, a space or DEL.
badOctets :: ByteString -> Bool
badOctets = BS.any (\b -> b <= 0x20 || b == 0x7f)

-- | Whether a character is ASCII.
isAscii :: Char -> Bool
isAscii c = ord c < 0x80

-- | An ASCII letter in lower case, any other character as it is, as
-- curl's @Curl_raw_tolower@ makes it.
asciiLower :: Char -> Char
asciiLower c = if isAsciiUpper c then toLower c else c

-- ---------------------------------------------------------------------------
-- Addresses
-- ---------------------------------------------------------------------------

-- | An IPv4 address as @inet_pton@ reads one: four decimal numbers up to
-- 255, none with a leading zero, separated by dots.
inetPton4 :: ByteString -> Maybe Word32
inetPton4 str = case BS8.split '.' str of
  parts@[_, _, _, _] -> foldl' (\acc n -> acc * 256 + n) 0 <$> traverse octet parts
  _ -> Nothing
  where
    octet part
      | BS.length part > 1 && "0" `BS.isPrefixOf` part = Nothing
      | otherwise = fromInteger <$> numberUpTo 10 255 part

-- | An IPv6 address as @inet_pton@ reads one (BIND's @inet_pton6@, as
-- glibc and macOS have it): groups of up to four hex digits separated by
-- colons, one @::@ standing for the zero groups it leaves out, no colon
-- after the last group, the last 32 bits as an IPv4 address, as its
-- sixteen bytes.
inetPton6 :: ByteString -> Maybe ByteString
inetPton6 src = do
  start <- case BS8.unpack (BS.take 2 src) of
    [':', ':'] -> Just (BS.drop 1 src)
    ':' : _ -> Nothing
    _ -> Just src
  (bytes, compressedAt) <- go start start [] Nothing 0 0
  BS.pack <$> case compressedAt of
    Nothing -> if length bytes == 16 then Just bytes else Nothing
    Just at
      | length bytes == 16 -> Nothing
      | otherwise -> Just (take at bytes <> replicate (16 - length bytes) 0 <> drop at bytes)
  where
    go :: ByteString -> ByteString -> [Word8] -> Maybe Int -> Int -> Int -> Maybe ([Word8], Maybe Int)
    go str token bytes colon value digits = case BS.uncons str of
      Nothing -> finish bytes colon value digits
      Just (byte, rest)
        | Just digit <- hexValue byte -> if digits + 1 > 4 then Nothing else go rest token bytes colon (value * 16 + digit) (digits + 1)
        | byte == asciiByte ':' ->
            if digits == 0
              then if isJust colon then Nothing else go rest rest bytes (Just (length bytes)) 0 0
              else if BS.null rest || length bytes + 2 > 16 then Nothing else go rest rest (bytes <> word value) colon 0 0
        | byte == asciiByte '.' && length bytes + 4 <= 16 -> do
            quad <- inetPton4 token
            Just (bytes <> [fromIntegral (quad `shiftR` 24), fromIntegral (quad `shiftR` 16), fromIntegral (quad `shiftR` 8), fromIntegral quad], colon)
        | otherwise -> Nothing
    finish bytes colon value digits
      | digits > 0 = if length bytes + 2 > 16 then Nothing else Just (bytes <> word value, colon)
      | otherwise = Just (bytes, colon)
    word value = [fromIntegral (value `shiftR` 8), fromIntegral value]
