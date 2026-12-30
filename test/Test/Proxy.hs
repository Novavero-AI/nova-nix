{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The proxy a transfer goes through, as upstream's curl picks it from
-- the environment ('Nix.Http.Proxy'), the routes the transfer manager
-- takes through an HTTP and a SOCKS proxy on loopback
-- ('Nix.Http.Manager'), and the socket of each route's connection, which
-- no program started during the transfer holds.
module Test.Proxy
  ( testProxyRules,
    testProxyRoutingIO,
    testInheritedSocketsIO,
    idleProgramFlag,
    idleProgram,
    withProxyVariables,
    withOnlyVariables,
  )
where

import Control.Concurrent.Async (race, waitCatch, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, tryPutMVar)
import Control.Exception (IOException, bracket, bracketOnError, toException, try)
import Control.Monad (forM, unless, void, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf, sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Data.Word (Word16, Word8)
import HttpFixture (Clients (..), FixtureRequest (..), Reply (..), httpResponse, httpResponseWith, readHeaders, serveListener, withRequestServer)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types.Header (hProxyAuthorization)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import Nix.Http (AttemptFailure (..), RetryEffects (..), TransferPolicy (..), attemptFailureMessage, defaultTransferPolicy, downloadUrlWith, exceptionFailure, noRetryHint)
import Nix.Http.Manager (routeRequest)
import Nix.Http.Proxy
  ( ProxyCredentials (..),
    ProxyEndpoint (..),
    ProxyEnvironment (..),
    ProxyRefusal (..),
    ProxyRoute (..),
    ProxyType (..),
    ProxyUrl (..),
    SocksPlace (..),
    SocksProxy (..),
    SocksVersion (..),
    TransferScheme (..),
    inetPton6,
    ipv4Normalize,
    noProxyEnvironment,
    noProxyMatches,
    parseProxyUrl,
    proxyRefusalMessage,
    proxyRoute,
    readProxyEnvironment,
    removeDotSegments,
  )
import Nix.Http.Timeout (defaultTransferTimeouts)
import Nix.Push (PushCompression (..), PushConfig (..), mkPartSize, pushPaths)
import Nix.Push.Source (localPushSource)
import qualified Nix.Realise as Realise
import Nix.Store (addToStore)
import Nix.Store.Path.Internal (StorePath (..))
import qualified Nix.Substituter as Subst
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (getExecutablePath, lookupEnv, unsetEnv)
import qualified System.Environment.Blank as Blank
import System.FilePath ((</>))
import System.IO (hClose)
import System.Info (os)
import qualified System.Process as Proc
import System.Timeout (timeout)
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, forceRemoveIfExists, runTest, runTestM, testLogger, withTempStore)
import qualified Test.QuickCheck as QC
#if !defined(mingw32_HOST_OS)
import qualified System.Posix.Env.ByteString as PosixEnv
#endif

-- ---------------------------------------------------------------------------
-- The rules
-- ---------------------------------------------------------------------------

-- | curl's rules, each expectation upstream's (lib/proxy.c, lib/peer.c and
-- lib/urlapi.c at curl 8.23.0); the messages of a value curl refuses are
-- nix 2.36.0's for the same value.
testProxyRules :: IO [Bool]
testProxyRules = do
  putStrLn "http/proxy-rules"
  sequence
    [ runTest "an http URL reads http_proxy, then all_proxy, and an https URL https_proxy, then all_proxy" $
        assertEqual
          "routes"
          [ Right (httpProxy "plain" 3128 Nothing),
            Right (httpProxy "every" 8080 Nothing),
            Right (httpProxy "secure" 3129 Nothing),
            Right (httpProxy "every" 8080 Nothing),
            Right DirectRoute
          ]
          [ proxyRoute both PlainScheme "origin.test",
            proxyRoute allOnly PlainScheme "origin.test",
            proxyRoute both SecureScheme "origin.test",
            proxyRoute plainAndAll SecureScheme "origin.test",
            proxyRoute noProxyEnvironment SecureScheme "origin.test"
          ],
      runTest "no_proxy that matches the host routes it straight there, whatever the variables name" $
        assertEqual
          "routes"
          [Right DirectRoute, Right DirectRoute, Right (httpProxy "plain" 3128 Nothing)]
          [ proxyRoute both {peNoProxy = Just "origin.test"} PlainScheme "www.origin.test",
            proxyRoute both {peNoProxy = Just "*"} SecureScheme "origin.test",
            proxyRoute both {peNoProxy = Just "other.test"} PlainScheme "origin.test"
          ],
      runTest "an origin that is an IPv4 address in a form curl reads is matched as its four numbers" $
        assertEqual "route" (Right DirectRoute) (proxyRoute both {peNoProxy = Just "127.0.0.0/8"} PlainScheme "127.1"),
      runTest "a proxy's scheme picks its protocol, an HTTP proxy with none, and an HTTPS proxy is refused" $
        assertEqual
          "routes"
          [ Right (socks Socks5h "s" 1080 Nothing),
            Right (socks Socks5 "s" 1081 Nothing),
            Right (httpProxy "p" 80 Nothing),
            Right (socks Socks4 "s" 1080 Nothing),
            Right (socks Socks4 "s" 1080 Nothing),
            Right (socks Socks4a "s" 1080 Nothing),
            Left (HttpsProxyUnsupported (ProxyEndpoint "s" 443)),
            Right (socks Socks5 "s" 1080 (Just (ProxyCredentials "u" "p")))
          ]
          (map routeOfAll ["socks5h://s", "SOCKS5://s:1081", "p", "socks4://s", "socks://s", "socks4a://s", "https://s", "socks5://u:p@s"]),
      runTest "a proxy's credentials are its login's user and password decoded to their bytes, an empty login included" $
        assertEqual
          "credentials"
          [ Just (ProxyCredentials "u" "p@w"),
            Just (ProxyCredentials "user" ""),
            Just (ProxyCredentials "" "pw"),
            Just (ProxyCredentials "" ""),
            Just (ProxyCredentials "" ""),
            Just (ProxyCredentials (BS.pack [0xc3, 0xbc]) "p"),
            Nothing
          ]
          (map (either (const Nothing) puCredentials . parseProxyUrl) ["http://u:p%40w@p:3128/", "user@p", "http://:pw@p", "http://@p", "http://:@p", "http://%C3%BC:p@p", "http://p"]),
      runTest "an HTTP proxy is sent no credentials for an empty login, and a SOCKS5 proxy is offered them" $
        assertEqual
          "routes"
          [ Right (httpProxy "p" 80 Nothing),
            Right (httpProxy "p" 80 Nothing),
            Right (httpProxy "p" 80 (Just (ProxyCredentials "" "pw"))),
            Right (socks Socks5h "s" 1080 (Just (ProxyCredentials "" "")))
          ]
          (map routeOfAll ["http://@p", "http://:@p", "http://:pw@p", "socks5h://@s"]),
      runTest "credentials or a socket path whose escapes decode to a control character are refused, after the URL parses, the path first" $
        assertEqual
          "refusals"
          [Left MalformedProxyUrl, Left (UnknownProxyScheme "ftp://p"), Left UndecodableSocketPath, Left UndecodableSocketPath]
          (map (fmap puCredentials . parseProxyUrl) ["http://u%01@p", "ftp://u%01@p", "socks5h://localhost/a%01b", "socks5h://u%01@localhost/a%01b"]),
      -- Upstream retries every curl code its classifyError does not name
      -- (filetransfer.cc at 2.36.0), and CURLE_URL_MALFORMAT is one it
      -- names; an HTTPS proxy no retry lets nova-nix reach.
      runTest "a refused proxy is retried as upstream retries the curl code behind it" $
        assertEqual
          "retried"
          [True, True, True, False, False]
          (map retried [UnparsableProxy "v" "Bad hostname", UnknownProxyScheme "ftp://p", UndecodableSocketPath, MalformedProxyUrl, HttpsProxyUnsupported (ProxyEndpoint "p" 443)]),
      runTest "a port that is the default of the scheme curl guesses for a URL without one is the type's default" $
        assertEqual
          "ports"
          [Right 80, Right 80, Right 22, Right 2628, Right 2628]
          (map (fmap puPort . parseProxyUrl) ["dict.localhost:2628", "ftp.example:21", "ftp.example:22", "http://dict.localhost:2628", "socks5://dict.localhost:2628"]),
      runTest "a SOCKS proxy at localhost with a path is a Unix socket, the path's dot segments removed and decoded" $
        assertEqual
          "sockets"
          [Right (Just "/tmp/s.sock"), Right Nothing, Right (Just "/b.sock"), Right Nothing, Right Nothing]
          (map (fmap puUnixSocket . parseProxyUrl) ["socks5h://localhost/tmp/s.sock", "socks5h://localhost/", "socks5h://LOCALHOST/a/../b%2esock", "http://localhost/tmp/x", "socks5h://other/tmp/x"]),
      runTest "no_proxy matches a name, any name under it, in any case, a leading and a trailing dot ignored, and * matches every host" $
        assertEqual
          "matches"
          [True, True, True, False, True, True, False, False]
          (map (noProxyMatches "www.example.com") ["example.com", ".example.com", "example.com.", "xample.com", "WWW.EXAMPLE.COM", "*", "", "*,example.org"]),
      runTest "no_proxy's entries are separated by commas, blanks around them, and end at an entry anything but a comma follows" $
        assertEqual
          "matches"
          [True, True, False, True]
          (map (noProxyMatches "b.test") ["a.test,b.test", " a.test , , b.test ", "a.test b.test", "a.test,\tb.test"]),
      runTest "no_proxy matches an IPv4 host by address and prefix, a prefix of 0 being the whole address" $
        assertEqual
          "matches"
          [True, True, True, False, False, False, False]
          (map (noProxyMatches "127.0.0.1") ["127.0.0.1", "127.0.0.0/8", "127.0.0.1/32", "127.0.0.0/0", "10.0.0.0/8", "127.0.0.0/33", "127.0.0.01"]),
      runTest "no_proxy matches an IPv6 host by address and prefix, a prefix of 0 being all 128 bits" $
        assertEqual
          "matches"
          [True, True, True, False, False]
          (map (noProxyMatches "::1") ["::1", "0:0:0:0:0:0:0:1", "::0/127", "::2/127", "::/0"]),
      runTest "a proxy's URL is read as curl's parser reads one that may lack a scheme" $
        assertEqual
          "proxies"
          [ Right (HttpProxy, "127.0.0.1", 80),
            Right (HttpProxy, "127.0.0.1", 18089),
            Right (HttpProxy, "h", 80),
            Right (HttpProxy, "::1", 8080),
            Right (HttpProxy, "fe80::1%en0", 1),
            Right (HttpsProxy, "p", 443),
            Right (Socks5hProxy, "localhost", 1080)
          ]
          (map (fmap (\url -> (puType url, puHost url, puPort url)) . parseProxyUrl) ["127.0.0.1", "0x7f.1:18089", "http://h:", "[::1]:8080", "[fe80::1%25en0]:1", "https://p", "socks5h://%6cocalhost"]),
      runTest "a value curl refuses gives its message" $
        assertEqual
          "refusals"
          [ "Unsupported proxy syntax in '127.0.0.1:': Port number was not a decimal number between 0 and 65535",
            "Unsupported proxy scheme for 'ftp://127.0.0.1:18089'",
            "Unsupported proxy syntax in 'http://a b:18089': Bad hostname",
            "Unsupported proxy syntax in 'http:////h': Unsupported number of slashes following scheme",
            "Unsupported proxy syntax in 'h:99999': Port number was not a decimal number between 0 and 65535",
            "Unsupported proxy syntax in 'http://:8': No host present",
            "Unsupported proxy syntax in 'http://[::1:8': Bad IPv6 address",
            "URL using bad/illegal format or missing URL"
          ]
          (map (either proxyRefusalMessage (const "parsed") . parseProxyUrl) ["127.0.0.1:", "ftp://127.0.0.1:18089", "http://a b:18089", "http:////h", "h:99999", "http://:8", "http://[::1:8", "http://u%01@p"]),
      -- Everything after the scheme up to its last @ goes, so a login the
      -- parser read wrongly, or not at all, is left out too.
      runTest "a refused proxy's message names its value without the login the value holds" $
        assertEqual
          "refusals"
          [ "Unsupported proxy syntax in 'http://proxy:3128 ': Port number was not a decimal number between 0 and 65535",
            "Unsupported proxy scheme for 'ftp://proxy'",
            "Unsupported proxy syntax in 'proxy:99999': Port number was not a decimal number between 0 and 65535",
            "Unsupported proxy syntax in 'http://proxy:x': Port number was not a decimal number between 0 and 65535"
          ]
          (map (either proxyRefusalMessage (const "parsed") . parseProxyUrl) ["http://alice:s3cret@proxy:3128 ", "ftp://alice:s3cret@proxy", "alice:s3cret@proxy:99999", "http://a:b@c@proxy:x"]),
      runTest "a refused value's UTF-8 is shown as its text, and its bytes stay as they are" $
        assertEqual
          "refusal"
          (Left (UnknownProxyScheme (TE.encodeUtf8 "ftp://pr\248xy")), "Unsupported proxy scheme for 'ftp://pr\248xy'")
          (parseProxyUrl (TE.encodeUtf8 "ftp://pr\248xy"), either proxyRefusalMessage (const "parsed") (parseProxyUrl (TE.encodeUtf8 "ftp://pr\248xy"))),
      runTest "a route and the variables are shown without the proxy's password" $
        assertEqual
          "shown"
          (False, False)
          ( "s3cret" `isInfixOf` show (routeOfAll "http://alice:s3cret@proxy:3128"),
            "s3cret" `isInfixOf` show noProxyEnvironment {peHttpProxy = Just "http://alice:s3cret@proxy:3128"}
          ),
      runTest "no_proxy is matched before the proxy's value is parsed, so a host it matches goes straight there" $
        assertEqual
          "routes"
          [Right DirectRoute, Left (UnparsableProxy "http://[::1" "Bad IPv6 address")]
          [ proxyRoute broken PlainScheme "origin.test",
            proxyRoute broken PlainScheme "other.test"
          ],
      runTestM "removing a path's dot segments a second time changes nothing" $
        property $
          QC.forAll dottedPath $ \path ->
            let once = removeDotSegments path in removeDotSegments once QC.=== once,
      runTestM "a dotted quad of decimal numbers is its own normal form" $
        property $
          QC.forAll (QC.vectorOf 4 (QC.arbitrary :: QC.Gen Word8)) $ \octets ->
            let quad = BS8.intercalate "." (map (BS8.pack . show) octets) in ipv4Normalize quad QC.=== Just quad,
      runTestM "an IPv6 address written in full, or with a run of zero groups as ::, reads back as its bytes" $
        property $
          QC.forAll (QC.vectorOf 8 group) $ \groups ->
            let bytes = Just (BS.pack (concatMap (\g -> [fromIntegral (g `div` 256), fromIntegral g]) groups))
             in inetPton6 (BS8.pack (intercalate ":" (map hex groups))) QC.=== bytes QC..&&. inetPton6 (BS8.pack (compressed groups)) QC.=== bytes
    ]
  where
    both = noProxyEnvironment {peHttpProxy = Just "plain:3128", peHttpsProxy = Just "secure:3129", peAllProxy = Just "every:8080"}
    allOnly = noProxyEnvironment {peAllProxy = Just "every:8080"}
    plainAndAll = noProxyEnvironment {peHttpProxy = Just "plain:3128", peAllProxy = Just "every:8080"}
    routeOfAll value = proxyRoute noProxyEnvironment {peAllProxy = Just value} PlainScheme "origin.test"
    broken = noProxyEnvironment {peHttpProxy = Just "http://[::1", peNoProxy = Just "origin.test"}
    -- A path of segments that are dots, names, and names that start with
    -- dots, rooted or not.
    dottedPath = do
      root <- QC.elements ["", "/"]
      segments <- QC.listOf (QC.elements ["", ".", "..", "a", "b", "..a", ".b"])
      end <- QC.elements ["", "/"]
      pure (BS8.pack (root <> intercalate "/" segments <> end))
    -- A group, zero half the time, so runs of zeros come up.
    group = QC.frequency [(1, pure 0), (1, QC.arbitrary :: QC.Gen Word16)]
    hex g = showHex g ""
    -- The groups with their longest run of zeros written as ::.
    compressed groups = case sortOn (Down . snd) [(at, run) | at <- [0 .. 7], let run = length (takeWhile (== 0) (drop at groups)), run > 0] of
      (at, run) : _ -> intercalate ":" (map hex (take at groups)) <> "::" <> intercalate ":" (map hex (drop (at + run) groups))
      [] -> intercalate ":" (map hex groups)
    httpProxy host port = HttpProxyRoute (ProxyEndpoint host port)
    retried refusal = case exceptionFailure (const "") (HTTP.HttpExceptionRequest HTTP.defaultRequest (HTTP.InternalException (toException refusal))) of
      TransientFailure _ _ -> True
      FatalFailure _ -> False
    socks version host port credentials = SocksRoute (SocksProxy version (SocksAt (ProxyEndpoint host port)) credentials)

-- ---------------------------------------------------------------------------
-- The routes
-- ---------------------------------------------------------------------------

-- | Transfers through proxies on loopback, the variables set for each
-- and cleared around it.  A host under @.invalid@ resolves nowhere, so a
-- transfer that reaches its host straight fails before it connects, and
-- one through a proxy reaches only the proxy.
testProxyRoutingIO :: IO [Bool]
testProxyRoutingIO = do
  putStrLn "http/proxy-routing"
  sequence
    [ runTestM "the variables are read as curl reads them: an empty one is none, and http_proxy is never read in capitals" $ do
        empty <- withProxyVariables [("http_proxy", ""), ("https_proxy", ""), ("HTTPS_PROXY", "secure"), ("all_proxy", "every")] readProxyEnvironment
        capitals <- withProxyVariables [("HTTP_PROXY", "plain"), ("NO_PROXY", "skipped")] readProxyEnvironment
        pure
          ( assertEqual "empty" (ProxyEnvironment Nothing (Just "secure") (Just "every") Nothing) empty
              -- Windows's environment has one name in any case.
              `andThen` assertEqual "capitals" (ProxyEnvironment (if os == "mingw32" then Just "plain" else Nothing) Nothing Nothing (Just "skipped")) capitals
          ),
      runTestM "an http URL goes through http_proxy, its credentials sent, and back with the proxy's answer" $
        withRecordingServer (Send (httpResponse "200 OK" "proxied")) $ \proxy requests -> do
          result <- withProxyVariables [("http_proxy", withCredentials proxy)] (download "http://origin.invalid/x")
          seen <- requests
          pure (assertEqual "proxied" (Right "proxied", [("GET", "http://origin.invalid/x", Just "Basic dTpwQHc=")]) (result, seen)),
      runTestM "all_proxy serves a URL its scheme's variable names nothing for, and HTTP_PROXY none" $
        withRecordingServer (Send (httpResponse "200 OK" "proxied")) $ \proxy requests -> do
          fallback <- withProxyVariables [("all_proxy", T.unpack proxy)] (download "http://origin.invalid/x")
          _ <- withProxyVariables [("HTTP_PROXY", T.unpack proxy)] (download "http://origin.invalid/y")
          seen <- requests
          pure (assertEqual "proxied" (Right "proxied", [("GET", "http://origin.invalid/x", Nothing)] <> [("GET", "http://origin.invalid/y", Nothing) | os == "mingw32"]) (fallback, seen)),
      runTestM "no_proxy sends a host straight there" $
        withRecordingServer (Send (httpResponse "200 OK" "proxied")) $ \proxy requests -> do
          result <- withProxyVariables [("http_proxy", T.unpack proxy), ("no_proxy", "example.org, origin.invalid")] (download "http://origin.invalid/x")
          seen <- requests
          pure (assertEqual "straight" (False, []) (succeeded result, seen)),
      runTestM "an https URL opens a tunnel through https_proxy with CONNECT, its credentials on it" $
        withRecordingServer (Send (httpResponse "502 Bad Gateway" "")) $ \proxy requests -> do
          result <- withProxyVariables [("https_proxy", withCredentials proxy)] (download "https://origin.invalid/x")
          seen <- requests
          pure (assertEqual "tunnel" (False, [("CONNECT", "origin.invalid:443", Just "Basic dTpwQHc=")]) (succeeded result, seen)),
      runTestM "each hop of a redirect takes its own route, and the proxy's credentials stay with the proxy" $
        withRecordingServer (Send (httpResponse "200 OK" "direct")) $ \origin originRequests ->
          withRecordingServer (Send (httpResponseWith "302 Found" [("Location", TE.encodeUtf8 (origin <> "/y"))] "")) $ \proxy proxyRequests -> do
            result <- withProxyVariables [("http_proxy", withCredentials proxy), ("no_proxy", "127.0.0.1")] (download "http://origin.invalid/x")
            throughProxy <- proxyRequests
            straight <- originRequests
            pure
              ( assertEqual
                  "hops"
                  (Right "direct", [("GET", "http://origin.invalid/x", Just "Basic dTpwQHc=")], [("GET", "/y", Nothing)])
                  (result, throughProxy, straight)
              ),
      runTestM "an HTTPS proxy fails the transfer by its name, its credentials left out, and is not retried" $ do
        result <- withProxyVariables [("http_proxy", "https://u:p@127.0.0.1:9")] (downloadUrlWith defaultTransferTimeouts "http://origin.invalid/x" (fmap (Right . BS.concat) . HTTP.brConsume))
        pure $ case result of
          Left (FatalFailure message) | "cannot reach the proxy 'https://127.0.0.1:9' over HTTPS" `T.isInfixOf` message, not ("u:p" `T.isInfixOf` message) -> Pass
          Left failure -> Fail ("expected the HTTPS proxy refused by name for good, got " <> attemptFailureMessage failure)
          Right _ -> Fail "expected the HTTPS proxy refused, got a download",
      runTestM "a redirect from an http URL to an https one moves from http_proxy to https_proxy" $
        withRecordingServer (Send (httpResponse "502 Bad Gateway" "")) $ \secure secureRequests ->
          withRecordingServer (Send (httpResponseWith "302 Found" [("Location", "https://origin.invalid/y")] "")) $ \plain plainRequests -> do
            result <- withProxyVariables [("http_proxy", T.unpack plain), ("https_proxy", T.unpack secure)] (download "http://origin.invalid/x")
            throughPlain <- plainRequests
            throughSecure <- secureRequests
            pure
              ( assertEqual
                  "hops"
                  (False, [("GET", "http://origin.invalid/x", Nothing)], [("CONNECT", "origin.invalid:443", Nothing)])
                  (succeeded result, throughPlain, throughSecure)
              ),
      runTestM "a request given a proxy's credentials redacts them when it is shown" $ do
        request <- HTTP.parseRequest "http://origin.invalid/x"
        routed <- routeRequest noProxyEnvironment {peHttpProxy = Just "http://alice:s3cret@127.0.0.1:9"} request
        let shown = T.pack (show routed)
        pure
          ( assertEqual
              "credentials"
              (Just "Basic YWxpY2U6czNjcmV0", False, True)
              (lookup hProxyAuthorization (HTTP.requestHeaders routed), "YWxpY2U6czNjcmV0" `T.isInfixOf` shown, "<REDACTED>" `T.isInfixOf` shown)
          ),
      -- curl refuses a path its socket address has no room for before it
      -- connects (Curl_unix2addr), as CURLE_COULDNT_RESOLVE_HOST, which
      -- upstream retries.
      runTestM "a SOCKS proxy's Unix socket path too long for a socket address fails the attempt as one a retry can outlive" $ do
        -- Its name ends in a letter outside ASCII, escaped as its UTF-8,
        -- which the message shows as the letter.
        let name = replicate 200 'a'
        result <- withProxyVariables [("http_proxy", "socks5h://localhost/" <> name <> "%C3%B8")] (downloadUrlWith defaultTransferTimeouts "http://origin.invalid/x" (fmap (Right . BS.concat) . HTTP.brConsume))
        pure $ case result of
          Left (TransientFailure hint message) | hint == noRetryHint, T.pack ("unable to download 'http://origin.invalid/x': the SOCKS proxy /" <> name <> "\248: Unix socket path too long") `T.isPrefixOf` message -> Pass
          Left failure -> Fail ("expected the path refused for now, got " <> attemptFailureMessage failure)
          Right _ -> Fail "expected the path refused, got a download",
      runTestM "a socks5h proxy is given the host's name, or its address when it is one, and a socks5 proxy the address it resolves to here" $
        withSocksServer (SocksStub TcpSocks 0 BoundIPv4) $ \port seen -> do
          byName <- withProxyVariables [("http_proxy", "socks5h://127.0.0.1:" <> show port)] (download "http://origin.invalid/x")
          literal <- withProxyVariables [("http_proxy", "socks5h://127.0.0.1:" <> show port)] (download "http://127.0.0.1:82/x")
          byAddress <- withProxyVariables [("http_proxy", "socks5://127.0.0.1:" <> show port)] (download "http://127.0.0.1:81/x")
          sixth <- withProxyVariables [("http_proxy", "socks5://127.0.0.1:" <> show port)] (download "http://[::1]:83/x")
          destinations <- map ssDestination <$> seen
          pure
            ( assertEqual
                "destinations"
                ([Right "socks", Right "socks", Right "socks", Right "socks"], [NamedDestination "origin.invalid" 80, IPv4Destination [127, 0, 0, 1] 82, IPv4Destination [127, 0, 0, 1] 81, IPv6Destination (replicate 15 0 <> [1]) 83])
                ([byName, literal, byAddress, sixth], destinations)
            ),
      -- 65616 is 80 in its low 16 bits.
      runTestM "a URL whose port is over 65535 is refused before a proxy is asked for another port, and no retry is made for it" $
        withSocksServer (SocksStub TcpSocks 0 BoundIPv4) $ \port seen -> do
          let whole = fmap (Right . BS.concat) . HTTP.brConsume
              url = "http://origin.invalid:65616/x"
          results <- forM ["socks5h", "socks5", "socks4a"] $ \scheme ->
            withProxyVariables [("http_proxy", scheme <> "://127.0.0.1:" <> show port)] (downloadUrlWith defaultTransferTimeouts url whole)
          destinations <- map ssDestination <$> seen
          pure
            ( assertEqual "destinations" [] destinations
                `andThen` allFailures
                  [ case result of
                      Left (FatalFailure message) -> assertEqual "refusal" "unable to download 'http://origin.invalid:65616/x': port '65616' is invalid" message
                      Left failure -> Fail ("expected a refusal no retry changes, got " <> attemptFailureMessage failure)
                      Right _ -> Fail "expected the port refused, got a download"
                  | result <- results
                  ]
            ),
      runTestM "a SOCKS5 proxy with credentials is given them, a SOCKS4 proxy the user and the address resolved here, and SOCKS4a the name" $
        withSocksServer (SocksStub TcpSocks 0 BoundIPv4) $ \port seen -> do
          five <- withProxyVariables [("http_proxy", "socks5h://us%65r:p%40ss@127.0.0.1:" <> show port)] (download "http://origin.invalid/x")
          four <- withProxyVariables [("http_proxy", "socks4://ident@127.0.0.1:" <> show port)] (download "http://127.0.0.1:84/x")
          fourA <- withProxyVariables [("http_proxy", "socks4a://127.0.0.1:" <> show port)] (download "http://origin.invalid/z")
          exchanges <- seen
          pure
            ( assertEqual
                "exchanges"
                ( [Right "socks", Right "socks", Right "socks"],
                  [ SocksSeen 5 [0, 2] (NamedDestination "origin.invalid" 80) (Just ("user", "p@ss")),
                    SocksSeen 4 [] (IPv4Destination [127, 0, 0, 1] 84) (Just ("ident", "")),
                    SocksSeen 4 [] (NamedDestination "origin.invalid" 80) (Just ("", ""))
                  ]
                )
                ([five, four, fourA], exchanges)
            ),
      runTestM "an empty login offers a SOCKS5 proxy credentials, an empty user and password, and a socks5h IPv6 literal is sent as its address" $
        withSocksServer (SocksStub TcpSocks 0 BoundIPv4) $ \port seen -> do
          empty <- withProxyVariables [("http_proxy", "socks5h://@127.0.0.1:" <> show port)] (download "http://origin.invalid/x")
          six <- withProxyVariables [("http_proxy", "socks5h://127.0.0.1:" <> show port)] (download "http://[2001:db8::1]:85/x")
          exchanges <- seen
          pure
            ( assertEqual
                "exchanges"
                ( [Right "socks", Right "socks"],
                  [ SocksSeen 5 [0, 2] (NamedDestination "origin.invalid" 80) (Just ("", "")),
                    SocksSeen 5 [0] (IPv6Destination ([0x20, 0x01, 0x0d, 0xb8] <> replicate 11 0 <> [1]) 85) Nothing
                  ]
                )
                ([empty, six], exchanges)
            ),
      runTestM "a SOCKS5 reply that binds a name or an IPv6 address is read to its end" $
        withSocksServer (SocksStub TcpSocks 0 BoundName) $ \namePort _ ->
          withSocksServer (SocksStub TcpSocks 0 BoundIPv6) $ \sixPort _ -> do
            named <- withProxyVariables [("http_proxy", "socks5h://127.0.0.1:" <> show namePort)] (download "http://origin.invalid/x")
            six <- withProxyVariables [("http_proxy", "socks5h://127.0.0.1:" <> show sixPort)] (download "http://origin.invalid/x")
            pure (assertEqual "bodies" [Right "socks", Right "socks"] [named, six]),
      runTestM "a SOCKS refusal fails a download's attempt as one a retry can outlive" $
        withSocksServer (SocksStub TcpSocks 5 BoundIPv4) $ \port _ -> do
          result <- withProxyVariables [("http_proxy", "socks5h://127.0.0.1:" <> show port)] (downloadUrlWith defaultTransferTimeouts "http://origin.invalid/x" (fmap (Right . BS.concat) . HTTP.brConsume))
          pure $ case result of
            Left (TransientFailure hint message)
              | hint == noRetryHint ->
                  assertEqual "message" ("unable to download 'http://origin.invalid/x': the SOCKS proxy 127.0.0.1:" <> T.pack (show port) <> ": cannot complete SOCKS5 connection to origin.invalid. (5)") message
            Left failure -> Fail ("expected a transient SOCKS refusal, got " <> attemptFailureMessage failure)
            Right _ -> Fail "expected a SOCKS refusal, got a download",
      runTestM "credentials reach the proxy as the environment's bytes" $
        rawProxyVariable "http_proxy" (BS.pack ([0x68, 0x74, 0x74, 0x70, 0x3a, 0x2f, 0x2f, 0xfe, 0xc3] <> map (fromIntegral . fromEnum) (":p@127.0.0.1:9" :: String))) $ \set ->
          if not set
            then skipping "POSIX only"
            else do
              env <- readProxyEnvironment
              pure (assertEqual "credentials" (Right (HttpProxyRoute (ProxyEndpoint "127.0.0.1" 9) (Just (ProxyCredentials (BS.pack [0xfe, 0xc3]) "p")))) (proxyRoute env PlainScheme "origin.invalid")),
      runTestM "an https URL's TLS goes through a socks5h proxy to the host it names" $
        withSocksServer (SocksStub TcpSocks 0 BoundIPv4) $ \port seen -> do
          result <- withProxyVariables [("https_proxy", "socks5h://127.0.0.1:" <> show port)] (download "https://origin.invalid/x")
          destinations <- map ssDestination <$> seen
          pure (assertEqual "destinations" (False, [NamedDestination "origin.invalid" 443]) (succeeded result, destinations)),
      runTestM "a SOCKS proxy on a Unix socket is reached at its path" $
        if os == "mingw32"
          then skipping "a Unix socket in a proxy URL is a path from the root, which cannot name a drive"
          else do
            path <- (</> "socks") <$> getTemporaryDirectory
            forceRemoveIfExists path
            withSocksServer (SocksStub (UnixSocks path) 0 BoundIPv4) $ \_ seen -> do
              result <- withProxyVariables [("http_proxy", "socks5h://localhost" <> path)] (download "http://origin.invalid/x")
              destinations <- map ssDestination <$> seen
              forceRemoveIfExists path
              pure (assertEqual "through the socket" (Right "socks", [NamedDestination "origin.invalid" 80]) (result, destinations)),
      -- A SOCKS proxy that refuses the connection fails the attempt as a
      -- connection that fails, so the substituter tries again, as
      -- upstream retries a refused SOCKS connection.
      runTestM "a SOCKS refusal is a failed connection the substituter retries" $
        withSocksServer (SocksStub TcpSocks 5 BoundIPv4) $ \port seen -> do
          let cache = Subst.CacheConfig "http://cache.invalid" [] [] Subst.RequireSigs
              path = StorePath (T.replicate 32 "a") "proxied"
          _ <-
            withProxyVariables [("http_proxy", "socks5h://127.0.0.1:" <> show port)] $
              Subst.runQueries Subst.OpeningsPerRun (Subst.queryReferencesWith testLogger defaultTransferPolicy {tpAttempts = 2} quiet Realise.NoFallback [cache] path)
          destinations <- map ssDestination <$> seen
          pure (assertEqual "attempts" (replicate 2 (NamedDestination "cache.invalid" 80)) destinations),
      runTestM "the substituter's requests go through the proxy" $
        withRecordingServer (Send (httpResponse "404 Not Found" "")) $ \proxy requests -> do
          let cache = Subst.CacheConfig "http://cache.invalid" [] [] Subst.RequireSigs
              path = StorePath (T.replicate 32 "a") "proxied"
          _ <-
            withProxyVariables [("http_proxy", T.unpack proxy)] $
              Subst.runQueries Subst.OpeningsPerRun (Subst.queryReferencesWith testLogger once quiet Realise.NoFallback [cache] path)
          assertEqual "first request" [("GET", "http://cache.invalid/nix-cache-info", Nothing)] . take 1 <$> requests,
      runTestM "a push's requests go through the proxy" $
        withRecordingServer (Send (httpResponse "502 Bad Gateway" "")) $ \proxy requests -> do
          tmpBase <- getTemporaryDirectory
          let source = tmpBase </> "nova-nix-test-proxy-push"
              path = StorePath (T.replicate 32 "b") "pushed"
          forceRemoveIfExists source
          createDirectoryIfMissing True source
          BS.writeFile (source </> "payload") "pushed"
          outcome <- newIORef []
          _ <- withTempStore $ \store -> do
            addToStore store source path Nothing []
            case mkPartSize (64 * 1024 * 1024) of
              Nothing -> pure [False]
              Just partSize -> do
                let config = PushConfig {pcCacheUrl = "http://cache.invalid", pcApiKey = Just "key", pcCompression = PushNone, pcPartSize = partSize, pcTransferPolicy = once}
                result <- withProxyVariables [("http_proxy", T.unpack proxy)] (pushPaths config (localPushSource store) [path])
                atomicModifyIORef' outcome (const ([succeeded result], ()))
                pure [True]
          forceRemoveIfExists source
          pushed <- readIORef outcome
          seen <- requests
          pure (assertEqual "first request through the proxy" ([False], True) (pushed, any (\(method, target, _) -> method == "GET" && "http://cache.invalid/" `BS.isPrefixOf` target) seen))
    ]
  where
    once = defaultTransferPolicy {tpAttempts = 1}
    quiet = RetryEffects {reSleepMs = const (pure ()), reDraw = pure . fst, reNow = getCurrentTime, reWarn = const (pure ())}

-- | Run an action with a proxy variable set to raw bytes and every other
-- one unset, given whether the platform let the bytes be set: Windows
-- holds its environment as UTF-16, so the test is POSIX's alone.
-- 'withProxyVariables' restores the variable with the rest.
rawProxyVariable :: String -> BS.ByteString -> (Bool -> IO a) -> IO a
#if defined(mingw32_HOST_OS)
rawProxyVariable _ _ action = withProxyVariables [] (action False)
#else
rawProxyVariable name value action = withProxyVariables [] $ do
  PosixEnv.setEnv (BS.pack (map (fromIntegral . fromEnum) name)) value True
  action True
#endif

-- | A property's QuickCheck result as a test's.
property :: (QC.Testable prop) => prop -> IO TestResult
property prop = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | A test this platform does not run, passed and reported as skipped.
skipping :: String -> IO TestResult
skipping reason = Pass <$ putStrLn ("  SKIP  " <> reason)

-- | Whether an attempt succeeded.
succeeded :: Either a b -> Bool
succeeded = either (const False) (const True)

-- | One attempt of a download, its body or its failure's message.
download :: Text -> IO (Either Text BS.ByteString)
download url = either (Left . attemptFailureMessage) Right <$> downloadUrlWith defaultTransferTimeouts url (fmap (Right . BS.concat) . HTTP.brConsume)

-- | The proxy URL given, with the user @u@ and the password @p\@w@.
withCredentials :: Text -> String
withCredentials proxy = "http://u:p%40w@" <> T.unpack (T.drop (T.length "http://") proxy)

-- | Run an action with the proxy variables given set, an empty value
-- set as empty, and every other one unset, as they were again after it.
withProxyVariables :: [(String, String)] -> IO a -> IO a
withProxyVariables = withOnlyVariables ["http_proxy", "HTTP_PROXY", "https_proxy", "HTTPS_PROXY", "all_proxy", "ALL_PROXY", "no_proxy", "NO_PROXY"]

-- | Run an action with the settings given and every other variable named
-- unset, the named ones as they were again after it.
withOnlyVariables :: [String] -> [(String, String)] -> IO a -> IO a
withOnlyVariables names settings action = bracket (traverse lookupEnv names) restore $ \_ -> do
  mapM_ unsetEnv names
  mapM_ (\(name, value) -> Blank.setEnv name value True) settings
  action
  where
    restore saved = mapM_ (\(name, value) -> maybe (unsetEnv name) (\held -> Blank.setEnv name held True) value) (zip names saved)

-- | A loopback HTTP server that answers every request with the reply
-- given and records each one's method, target and @Proxy-Authorization@:
-- a proxy, or an origin a proxy is not used for.
withRecordingServer :: Reply -> (Text -> IO [(BS.ByteString, BS.ByteString, Maybe BS.ByteString)] -> IO a) -> IO a
withRecordingServer reply action = do
  seen <- newIORef []
  withRequestServer
    (\request -> reply <$ atomicModifyIORef' seen (\earlier -> (earlier <> [(frMethod request, frTarget request, lookup "proxy-authorization" (frHeaders request))], ())))
    (\base -> action base (readIORef seen))

-- | Where a SOCKS client asked to be connected.
data Destination
  = NamedDestination !BS.ByteString !Int
  | IPv4Destination ![Int] !Int
  | IPv6Destination ![Int] !Int
  | OtherDestination
  deriving (Eq, Show)

-- | One SOCKS exchange a stub proxy saw: the version, the destination,
-- and the user and password a SOCKS5 client gave, or the user ID of a
-- SOCKS4 one, with an empty password.
data SocksSeen = SocksSeen
  { ssVersion :: !Int,
    -- | The methods a SOCKS5 client offered, none for SOCKS4.
    ssMethods :: ![Word8],
    ssDestination :: !Destination,
    ssCredentials :: !(Maybe (BS.ByteString, BS.ByteString))
  }
  deriving (Eq, Show)

-- | Where a stub SOCKS proxy listens.
data SocksListen = TcpSocks | UnixSocks !FilePath

-- | A stub SOCKS proxy: where it listens, the reply code it answers with
-- (0 to connect), and the type of the address a SOCKS5 reply binds.
data SocksStub = SocksStub !SocksListen !Word8 !BoundAddress

-- | The address a stub's SOCKS5 reply binds, which a client must read to
-- its end before the stream it opened.
data BoundAddress = BoundIPv4 | BoundName | BoundIPv6

-- | A stub SOCKS4 and SOCKS5 proxy: it takes a SOCKS5 user and password
-- when it is offered them, records each exchange, answers with the reply
-- code given (0 to connect), and then answers the client's HTTP request
-- itself with @socks@; a client that starts TLS instead is closed on.
-- The callback gets the stub's TCP port, 0 on a Unix socket.
withSocksServer :: SocksStub -> (Int -> IO [SocksSeen] -> IO a) -> IO a
withSocksServer (SocksStub listening code bound) action = do
  exchanges <- newIORef []
  withListener listening $ \listener listenerPort ->
    serveListener OneAtATime listener (serve exchanges) (action listenerPort (readIORef exchanges))
  where
    serve :: IORef [SocksSeen] -> Socket.Socket -> IO ()
    serve exchanges client = do
      version <- BS.unpack <$> receive client 1
      (seen, reply) <- case version of
        [4] -> socks4 client
        [5] -> socks5 client
        _ -> pure (SocksSeen 0 [] OtherDestination Nothing, BS.empty)
      -- Recorded before the reply, so a client that has its answer finds
      -- its exchange among those seen.
      atomicModifyIORef' exchanges (\earlier -> (earlier <> [seen], ()))
      SocketBS.sendAll client reply
      when (code == 0) $ do
        first <- receive client 4
        when (first == "GET ") $ do
          _ <- readHeaders client first
          SocketBS.sendAll client (httpResponse "200 OK" "socks")
    socks4 client = do
      header <- BS.unpack <$> receive client 7
      user <- untilZero client
      destination <- case header of
        [_, high, low, 0, 0, 0, x] | x /= 0 -> (\name -> NamedDestination name (port high low)) <$> untilZero client
        [_, high, low, a, b, c, d] -> pure (IPv4Destination (map fromIntegral [a, b, c, d]) (port high low))
        _ -> pure OtherDestination
      pure (SocksSeen 4 [] destination (Just (user, "")), BS.pack [0, if code == 0 then 90 else 91, 0, 0, 0, 0, 0, 0])
    socks5 client = do
      count <- lengthByte client
      methods <- BS.unpack <$> receive client count
      credentials <-
        if 2 `elem` methods
          then do
            SocketBS.sendAll client (BS.pack [5, 2])
            _ <- receive client 1
            user <- lengthByte client >>= receive client
            password <- lengthByte client >>= receive client
            SocketBS.sendAll client (BS.pack [1, 0])
            pure (Just (user, password))
          else Nothing <$ SocketBS.sendAll client (BS.pack [5, 0])
      header <- BS.unpack <$> receive client 4
      destination <- case header of
        [5, 1, 0, 1] -> (\bytes -> IPv4Destination (map fromIntegral (BS.unpack (BS.take 4 bytes))) (portOf (BS.drop 4 bytes))) <$> receive client 6
        [5, 1, 0, 3] -> do
          size <- lengthByte client
          bytes <- receive client (size + 2)
          pure (NamedDestination (BS.take size bytes) (portOf (BS.drop size bytes)))
        [5, 1, 0, 4] -> (\bytes -> IPv6Destination (map fromIntegral (BS.unpack (BS.take 16 bytes))) (portOf (BS.drop 16 bytes))) <$> receive client 18
        _ -> pure OtherDestination
      pure (SocksSeen 5 methods destination credentials, BS.pack ([5, code, 0] <> boundBytes <> [0x1f, 0x90]))
    boundBytes = case bound of
      BoundIPv4 -> [1, 10, 0, 0, 1]
      BoundName -> 3 : fromIntegral (BS.length "bound.invalid") : BS.unpack "bound.invalid"
      BoundIPv6 -> 4 : replicate 15 0 <> [1]
    lengthByte sock = maybe 0 (fromIntegral . fst) . BS.uncons <$> receive sock 1
    port high low = fromIntegral high * 256 + fromIntegral low
    portOf bytes = case BS.unpack bytes of
      [high, low] -> port high low
      _ -> 0
    untilZero sock = go BS.empty
      where
        go got = do
          byte <- receive sock 1
          if BS.null byte || byte == BS.singleton 0 then pure got else go (got <> byte)
    receive sock count = go BS.empty
      where
        go got
          | BS.length got >= count = pure got
          | otherwise = do
              more <- SocketBS.recv sock (count - BS.length got)
              if BS.null more then pure got else go (got <> more)

-- | A socket listening where a stub does, on a loopback port the system
-- picks or at a Unix socket's path, and its TCP port, 0 on a Unix socket.
withListener :: SocksListen -> (Socket.Socket -> Int -> IO a) -> IO a
withListener listening action = bracket listen Socket.close $ \listener -> do
  listenerPort <- case listening of
    TcpSocks -> fromIntegral <$> Socket.socketPort listener
    UnixSocks _ -> pure 0
  action listener listenerPort
  where
    listen = case listening of
      TcpSocks -> listenOn Socket.AF_INET (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
      UnixSocks path -> listenOn Socket.AF_UNIX (Socket.SockAddrUnix path)
    listenOn family address = bracketOnError (Socket.socket family Socket.Stream Socket.defaultProtocol) Socket.close $ \sock -> do
      Socket.bind sock address
      Socket.listen sock 8
      pure sock

-- ---------------------------------------------------------------------------
-- A connection's socket
-- ---------------------------------------------------------------------------

-- | No program started while a transfer's connection is open holds the
-- connection's socket, for each way the transfer manager opens one: the
-- listener the transfer connects to, an origin or a proxy, holds its
-- answer until a program has started, and must see the connection end
-- while the program still runs ('endingBesideProgram').  The answer is
-- one the transfer ends its connection at: a whole response, bytes that
-- are no TLS, a tunnel refused, and a SOCKS5 greeting refused.
testInheritedSocketsIO :: IO [Bool]
testInheritedSocketsIO = do
  putStrLn "http/inherited-sockets"
  sequence
    [ runTestM "a program started while an http URL's connection is open does not hold it" $
        beside TcpSocks (httpResponse "200 OK" "origin") (const []) (\port -> "http://127.0.0.1:" <> port <> "/x"),
      runTestM "a program started while an https URL's connection is open does not hold it" $
        beside TcpSocks (httpResponse "400 Bad Request" "") (const []) (\port -> "https://127.0.0.1:" <> port <> "/x"),
      runTestM "a program started while an https URL's tunnel through an HTTP proxy is open does not hold it" $
        beside TcpSocks (httpResponse "502 Bad Gateway" "") (\port -> [("https_proxy", "http://127.0.0.1:" <> port)]) (const "https://origin.invalid/x"),
      runTestM "a program started while a connection to a SOCKS proxy is open does not hold it" $
        beside TcpSocks noSocksMethod (\port -> [("http_proxy", "socks5h://127.0.0.1:" <> port)]) (const "http://origin.invalid/x"),
      runTestM "a program started while a connection to a SOCKS proxy's Unix socket is open does not hold it" $
        if os == "mingw32"
          then skipping "a Unix socket in a proxy URL is a path from the root, which cannot name a drive"
          else do
            path <- (</> "held") <$> getTemporaryDirectory
            forceRemoveIfExists path
            result <- beside (UnixSocks path) noSocksMethod (const [("http_proxy", "socks5h://localhost" <> path)]) (const "http://origin.invalid/x")
            forceRemoveIfExists path
            pure result
    ]
  where
    beside listening answer variables url = withListener listening $ \listener port ->
      assertEqual "the connection" EndedBesideProgram
        <$> withProxyVariables (variables (show port)) (endingBesideProgram listener answer (download (T.pack (url (show port)))))
    -- A SOCKS5 proxy's answer to a greeting none of whose methods it
    -- takes.
    noSocksMethod = BS.pack [5, 255]

-- | How the connection a transfer made ended, for a program started while
-- it was open.
data Ending
  = -- | The listener saw the connection end while the program ran.
    EndedBesideProgram
  | -- | The listener did not, for as long as 'endingWindowMicros': the
    -- program held the connection's socket too, or the transfer never
    -- closed it.
    OpenBesideProgram
  | -- | The transfer ended without a connection to the listener.
    NeverConnected
  deriving (Eq, Show)

-- | How the connection a transfer makes to a listener ends, for a program
-- started while it is open.  The listener reads the connection's first
-- bytes, a program that runs until its standard input ends is started as
-- the evaluator starts @git@, with pipes for its standard streams and
-- every other descriptor left as it is, the listener then sends the
-- answer, at which the transfer must close the connection, and reads to
-- the connection's end.  The end reaches the listener once every process
-- that holds the transfer's socket has closed it, so it comes while the
-- program runs only if the program does not hold the socket.
endingBesideProgram :: Socket.Socket -> BS.ByteString -> IO a -> IO Ending
endingBesideProgram listener answer transfer = do
  self <- getExecutablePath
  connected <- newEmptyMVar
  started <- newEmptyMVar
  ended <- newEmptyMVar
  let serve client = do
        _ <- SocketBS.recv client firstBytes
        _ <- tryPutMVar connected ()
        readMVar started
        SocketBS.sendAll client answer
        untilEnd client
        void (tryPutMVar ended ())
      -- A connection closed with bytes unread ends in a reset.
      untilEnd client = do
        received <- try (SocketBS.recv client firstBytes) :: IO (Either IOException BS.ByteString)
        case received of
          Right bytes -> unless (BS.null bytes) (untilEnd client)
          Left _ -> pure ()
      program = (Proc.proc self [idleProgramFlag]) {Proc.std_in = Proc.CreatePipe, Proc.std_out = Proc.CreatePipe, Proc.std_err = Proc.CreatePipe}
  serveListener OneAtATime listener serve $
    withAsync transfer $ \running -> do
      reached <- race (waitCatch running) (readMVar connected)
      case reached of
        Left _ -> pure NeverConnected
        Right () -> Proc.withCreateProcess program $ \stdinEnd _ _ process -> do
          putMVar started ()
          seen <- timeout endingWindowMicros (readMVar ended)
          mapM_ hClose stdinEnd
          _ <- Proc.waitForProcess process
          case seen of
            Just () -> EndedBesideProgram <$ waitCatch running
            Nothing -> pure OpenBesideProgram
  where
    firstBytes = 4096

-- | How long a connection has to end at its listener once the program
-- beside it has started, in microseconds.  The end comes at once when the
-- program does not hold the socket; when it does, the wait is this long
-- and the test fails.
endingWindowMicros :: Int
endingWindowMicros = 10 * 1000 * 1000

-- | The flag that makes the test binary a program that runs until its
-- standard input ends.
idleProgramFlag :: String
idleProgramFlag = "--idle-program"

-- | Run until standard input ends.
idleProgram :: IO ()
idleProgram = void BS.getContents
