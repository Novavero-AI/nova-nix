{-# LANGUAGE OverloadedStrings #-}

-- | The access tokens a private repository is fetched with: which one a
-- repository has, what each forge is shown of it, and where it never goes:
-- into a message, a file, a daemon's settings, or a request to another
-- server than the one it is for.
module Test.AccessToken
  ( testAccessTokens,
    testCredentialRedirects,
    testAccessTokensCLI,
  )
where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Compression.GZip as GZip
import Control.Exception (bracket_)
import DaemonLink (builtExecutable, isolatedStoreEnvironment, noCachesConfig, withEmptyHome)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char (toLower)
import Data.Default.Class (def)
import Data.Functor.Identity (Identity (..))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import HttpFixture (Clients (..), FixtureRequest (..), Reply (..), httpResponse, httpResponseWith, readHeaders, requestHead, withLoopbackServer, withRequestServer)
import qualified Network.HTTP.Client as HTTP
import qualified Network.Socket.ByteString as SocketBS
import qualified Network.TLS as TLS
import Nix.Config (ConfigAssignment (..), NixConfig (..))
import qualified Nix.Config as Config
import Nix.Fetch.AccessToken (accessTokenFor, parseAccessTokens, tokenBytes)
import Nix.Fetch.Download (DownloadSource (..), downloadBytes)
import Nix.Fetch.Forge (Forge (..), ForgeRepository (..), archiveUrl, commitFromDigest, forgeCredential)
import Nix.Host (Host (..))
import Nix.HostPath (asciiPath)
import Nix.Http (TransferPolicy (..), defaultTransferPolicy)
import Nix.Http.Credential (credentialHeader, presentedTo)
import System.Directory (canonicalizePath, doesDirectoryExist, getTemporaryDirectory, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import qualified System.Process as Proc
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, forceRemoveIfExists, quickly, runTest, runTestM, tarDir, tarFile, testLogger)
import qualified Test.QuickCheck as QC

-- | The secret the tests look for where it must not be.
secret :: BS.ByteString
secret = "s3cret"

-- | That a text does not hold the secret.
withoutSecret :: Text -> Text -> TestResult
withoutSecret what shown
  | TE.decodeUtf8 secret `T.isInfixOf` shown = Fail (what <> " shows the token: " <> shown)
  | otherwise = Pass

-- ---------------------------------------------------------------------------
-- Tests: the setting and the headers
-- ---------------------------------------------------------------------------

testAccessTokens :: IO [Bool]
testAccessTokens = do
  putStrLn "fetch/access-tokens"
  let tokenIn value (host, path) = tokenBytes <$> accessTokenFor (parseAccessTokens (BS8.words value)) host path
      onGitHub = ("github.com", ["owner", "repo"])
      configured assignments = Config.resolveConfig (map (uncurry ConfigAssignment) assignments)
      tokensOf = fmap ncAccessTokens . configured
      given = Right . parseAccessTokens . BS8.words
      -- The refusal of a source, as the user's file.
      refusal = refusalIn "nix.conf"
      refusalIn name host text = either id (T.pack . show) (Config.parseConfigLines host (asciiPath name) text)
      loaded text = runIdentity (Config.loadConfig (const (Identity (Left Config.ConfigFileMissing))) [] (Just text))
      gitHub = ForgeRepository GitHub "github.com" "owner" "repo"
      gitLab = ForgeRepository GitLab "gitlab.com" "group/below" "repo"
      sourceHut = ForgeRepository SourceHut "git.sr.ht" "~owner" "repo"
      -- The warnings of a value, and the headers a request for the
      -- repository goes out with.
      shownTo repository value = headersOf <$> forgeCredential (parseAccessTokens [value]) repository
      headersOf = foldMap (\credential -> HTTP.requestHeaders (presentedTo secureRequest credential secureRequest))
      unrecognized = ["Unrecognized access token for host 'gitlab.com'"]
  sequence
    [ runTest "a repository has the token of the longest place that is its host, its owner's or its own" $
        assertEqual
          "tokens"
          [Just "r", Just "o", Just "h", Just "h", Nothing]
          ( map
              (tokenIn "github.com=h github.com/owner/repo=r github.com/owner=o")
              [onGitHub, ("github.com", ["owner", "other"]), ("github.com", ["owners", "repo"]), ("github.com", ["own", "repo"]), ("api.github.com", ["owner", "repo"])]
          ),
      runTestM "a place names a repository where it begins its path and ends where a part of the path does, and the longest has it" . quickly $
        QC.forAll (QC.listOf genPlaced) $ \placed ->
          QC.forAll ((,) <$> genPart <*> QC.vectorOf 2 genPart) $ \(host, path) ->
            let whole = BS.intercalate "/" (host : path)
                names (place, _) = place == whole || (place <> "/") `BS.isPrefixOf` whole
                longest = snd <$> listToMaybe (sortOn (Down . BS.length . fst) (filter names placed))
             in tokenIn (BS8.unwords [place <> "=" <> token | (place, token) <- placed]) (host, path) QC.=== longest,
      runTestM "the tokens of two values are those of the one that has the words of both" . quickly $
        QC.forAll ((,) <$> QC.listOf genPlaced <*> QC.listOf genPlaced) $ \(earlier, later) ->
          let parsed placed = parseAccessTokens [place <> "=" <> token | (place, token) <- placed]
           in parsed (earlier ++ later) QC.=== parsed earlier <> parsed later,
      runTest "a word with no equals sign or nothing after it gives no token, and one with nothing before it one for no repository" $
        assertEqual
          "tokens"
          [Nothing, Nothing, Just "h", Nothing, Just "a=b"]
          (map (`tokenIn` onGitHub) ["github.com", "github.com=", "github.com/owner= github.com=h", "=t", "github.com=a=b"]),
      runTest "a slash between the groups of a GitLab owner is one however the owner and the place spell it" $
        assertEqual
          "tokens"
          (replicate 6 (Just "t"))
          [ tokenIn (place <> "=t gitlab.com=h") ("gitlab.com", [owner, "repo"])
          | place <- ["gitlab.com/group/below", "gitlab.com/group%2Fbelow", "gitlab.com/group%2fbelow/repo"],
            owner <- ["group/below", "group%2Fbelow"]
          ],
      -- A host with an escaped slash and an at sign in it would send a request
      -- to what is after them.
      runTest "a host is one name, whatever is in it, so one that begins as another does has not its tokens" $
        assertEqual
          "tokens"
          (Nothing <$ hosts)
          [tokenIn "github.com=h github.com/@evil.example=o github.com%2F@evil.example/owner%2Frepo/x=r" (host, ["owner", "repo"]) | host <- hosts],
      runTest "access-tokens is a list a later assignment replaces and extra- adds to, the token a place has already standing" $
        allFailures
          [ assertEqual "none" (given "") (tokensOf []),
            assertEqual "replaced" (given "b=2") (tokensOf [("access-tokens", "a=1"), ("access-tokens", "b=2")]),
            assertEqual "added" (given "a=1 b=2") (tokensOf [("access-tokens", "a=1"), ("extra-access-tokens", "a=3 b=2")])
          ],
      runTest "a daemon is not sent the tokens" $
        let assignments = [("access-tokens", "github.com=" <> secret), ("extra-access-tokens", "gitlab.com=" <> secret)]
         in assertEqual "sent" (Right Map.empty) (Config.storeSettingOverrides (Config.assignedSettings (map (uncurry ConfigAssignment) assignments)) <$> configured assignments),
      runTest "a configuration, a token, a download and a request do not show the token" $
        let tokens = parseAccessTokens ["github.com=" <> secret, secret <> "=github.com"]
            credential = snd (forgeCredential tokens gitHub)
         in allFailures
              [ withoutSecret "the configuration" (T.pack (show (configured [("access-tokens", "github.com=" <> secret)]))),
                withoutSecret "the tokens" (T.pack (show tokens)),
                withoutSecret "the token" (T.pack (show (accessTokenFor tokens "github.com" ["owner", "repo"]))),
                withoutSecret "the download" (T.pack (show ((`CredentialedUrl` "https://github.com") <$> credential))),
                withoutSecret "the request" (T.pack (show ((\shown -> presentedTo secureRequest shown secureRequest) <$> credentialHeader "Private-Token" secret)))
              ],
      runTest "a syntax error in a source that names access-tokens gives the line's number and not the line" $
        let utf16 = BS.concatMap (\byte -> BS.pack [byte, 0])
         in allFailures
              [ assertEqual "no equals sign" (hiddenLine 1 "nix.conf") (refusal PosixHost ("access-tokens github.com=" <> secret)),
                assertEqual "no spaces" (hiddenLine 2 "nix.conf") (refusal PosixHost ("cores = 1\nextra-access-tokens=github.com=" <> secret)),
                assertEqual "a value that goes on" (hiddenLine 3 "nix.conf") (refusal WindowsHost ("access-tokens = a=1\n\n  github.com=" <> secret <> "\n")),
                assertEqual "an include" (hiddenLine 1 "nix.conf") (refusal PosixHost ("include a b\naccess-tokens = github.com=" <> secret)),
                assertEqual "UTF-16" (hiddenLine 1 "nix.conf") (refusal WindowsHost ("\xFF\xFE" <> utf16 ("access-tokens = github.com=" <> secret))),
                assertEqual "a file named for the setting" (hiddenLine 1 "access-tokens.conf") (refusalIn "access-tokens.conf" PosixHost ("github.com=" <> secret)),
                assertEqual "another source" "nix.conf: syntax error in configuration line 'cores 1' in 'nix.conf'" (refusal PosixHost "cores 1"),
                assertEqual "the variable" (Left (hiddenLine 1 "NIX_CONFIG")) (loaded ("access-tokens github.com=" <> secret))
              ],
      runTest "a line that sets access-tokens after another setting is a syntax error, and a value that only names it is a value" $
        let folded = [name <> " = 4 " <> tokens | name <- ["cores", "sandbox", "experimental-features", "substituters", "no-such-setting"], tokens <- ["access-tokens = github.com=" <> secret, "extra-access-tokens=github.com=" <> secret]]
            whole = ["secret-key-files = /etc/nix/access-tokens/key", "access-tokens = a=1 extra-access-tokens = b=2"]
         in assertEqual "folded" (map (const (hiddenLine 1 "nix.conf")) folded) (map (refusal PosixHost) folded)
              `andThen` assertEqual "taken" [Right 1, Right 1] (map (fmap length . Config.parseConfigLines PosixHost (asciiPath "nix.conf")) whole),
      runTest "each forge is shown a token in the header it reads one from, GitLab in the one its kind of token has" $
        assertEqual
          "headers"
          [ ([], [("Authorization", "token t:u")]),
            ([], [("Authorization", "Bearer t")]),
            ([], [("Private-Token", "t:u")]),
            ([], [("Authorization", "Bearer t")]),
            (["Unrecognized GitLab token type for host 'gitlab.com'"], [("JOB-TOKEN", "t")]),
            ([], [])
          ]
          [ shownTo gitHub "github.com=t:u",
            shownTo sourceHut "git.sr.ht=t",
            shownTo gitLab "gitlab.com/group=PAT:t:u",
            shownTo gitLab "gitlab.com=OAuth2:t",
            shownTo gitLab "gitlab.com/group/below/repo=JOB-TOKEN:t",
            shownTo gitLab "gitlab.example=PAT:t"
          ],
      runTest "a token that says no kind to GitLab, or makes no header, is not shown to it, and is warned of without it" $
        assertEqual
          "headers"
          (replicate 5 (unrecognized, []))
          (map (shownTo gitLab . ("gitlab.com=" <>)) [secret, "PAT:", ":" <> secret, "a@b:" <> secret, "PAT:a\DEL" <> secret]),
      runTest "a credential is one header" $
        assertEqual
          "credentials"
          [True, False, False, False, False, False]
          (map (\(name, value) -> isJust (credentialHeader name value)) [("X-Token", "a b"), ("", "a"), ("X Token", "a"), ("X\r\nToken", "a"), ("X-Token", ""), ("X-Token", "a\r\nHost: b")]),
      runTest "GitHub itself is asked for an archive through its API where it is shown a credential, and every other forge at the page it is asked at without one" $
        let archives credential = [archiveUrl credential repository <$> commitFromDigest (BS.replicate 20 0xab) | repository <- [gitHub, gitHub {frHost = "git.example"}, gitLab, sourceHut]]
            shown = archives (credentialHeader "Authorization" "t")
         in assertEqual "GitHub" [Just ("https://api.github.com/repos/owner/repo/tarball/" <> BS.concat (replicate 20 "ab"))] (take 1 shown)
              `andThen` assertEqual "the others" (drop 1 (archives Nothing)) (drop 1 shown),
      runTest "a request that goes on to another server, to another port or without TLS, goes without the credential, whatever it took over" $
        let kept request = [HTTP.requestHeaders (presentedTo secureRequest credential request) | Just credential <- [credentialHeader "Private-Token" "t"]]
            carrying = [("private-token", "t"), ("Accept", "a")]
         in assertEqual
              "headers"
              (replicate 2 [[("Private-Token", "t"), ("Accept", "a")]] ++ replicate 3 [[("Accept", "a")]])
              ( map
                  (\request -> kept request {HTTP.requestHeaders = carrying})
                  [ secureRequest {HTTP.path = "/elsewhere"},
                    secureRequest {HTTP.host = "Forge.Example"},
                    secureRequest {HTTP.host = "archives.forge.example"},
                    secureRequest {HTTP.port = 8443},
                    secureRequest {HTTP.secure = False}
                  ]
              )
    ]
  where
    hosts = ["github.com%2F@evil.example", "github.com%2f@evil.example", "github.com/@evil.example", "github.com.evil.example"]
    -- The refusal of a line that may hold a token.
    hiddenLine :: Int -> Text -> Text
    hiddenLine number source = "nix.conf: syntax error in configuration line " <> T.pack (show number) <> " of '" <> source <> "', which is not shown since a line there may hold an access token"
    secureRequest = HTTP.defaultRequest {HTTP.host = "forge.example", HTTP.secure = True, HTTP.port = 443}
    genPart = QC.elements ["a", "b", "ab", "a.b"]
    genPlace = BS.intercalate "/" <$> (QC.chooseInt (1, 4) >>= (`QC.vectorOf` genPart))
    genPlaced = (,) <$> genPlace <*> QC.elements ["1", "2", "3", "4"]

-- ---------------------------------------------------------------------------
-- Tests: redirects
-- ---------------------------------------------------------------------------

-- | A download that shows a credential, over loopback HTTP: which requests
-- carry it as the transfer follows redirects, to its own server, to one at
-- another port, to its own port under another name of the host, and back.
testCredentialRedirects :: IO [Bool]
testCredentialRedirects = do
  putStrLn "fetch/credential-redirects"
  credential <- maybe (fail "no credential") pure (credentialHeader "Private-Token" secret)
  seen <- newIORef []
  -- Where each server is, once both are up.
  bases <- newIORef ("", "")
  let serving server request = do
        modifyIORef' seen ((server, frTarget request, lookup "private-token" (frHeaders request)) :)
        (`answered` frTarget request) <$> readIORef bases
      answered (home, elsewhere) target = case target of
        "/renamed" -> redirected "/file"
        "/away" -> redirected (elsewhere <> "/file")
        "/there-and-back" -> redirected (elsewhere <> "/back")
        "/back" -> redirected (home <> "/file")
        "/by-name" -> redirected (home <> "/file")
        "/refused" -> Send (httpResponse "401 Unauthorized" "Bad credentials")
        _ -> Send (httpResponse "200 OK" "file")
      redirected to = Send (httpResponseWith "302 Found" [("Location", TE.encodeUtf8 to)] "")
      -- What a download gives, and the requests it made.
      expecting label source wanted = runTestM label $ do
        modifyIORef' seen (const [])
        answer <- downloadBytes testLogger defaultTransferPolicy {tpAttempts = 1} "the page" source
        requests <- reverse <$> readIORef seen
        pure (assertEqual "answer and requests" wanted (answer, requests))
  withRequestServer (serving Elsewhere) $ \elsewhere ->
    withRequestServer (serving Home) $ \home -> do
      modifyIORef' bases (const (home, elsewhere))
      let showing = CredentialedUrl credential
          held = Just secret
      sequence
        [ expecting "a redirect to the same server is followed with the credential" (showing (home <> "/renamed")) (Right "file", [(Home, "/renamed", held), (Home, "/file", held)]),
          expecting "a redirect to a server at another port is followed without it" (showing (home <> "/away")) (Right "file", [(Home, "/away", held), (Elsewhere, "/file", Nothing)]),
          expecting "a redirect to another name of the host is followed without it" (showing (T.replace "127.0.0.1" "localhost" home <> "/by-name")) (Right "file", [(Home, "/by-name", held), (Home, "/file", Nothing)]),
          expecting "a redirect that comes back shows it to its own server alone" (showing (home <> "/there-and-back")) (Right "file", [(Home, "/there-and-back", held), (Elsewhere, "/back", Nothing), (Home, "/file", held)]),
          expecting "a request that shows none, by the same connections, goes without it" (RemoteUrl (home <> "/file")) (Right "file", [(Home, "/file", Nothing)]),
          expecting "a refusal names the download, says what the server said, and does not show the credential" (showing (home <> "/refused")) (Left ("unable to download '" <> home <> "/refused': HTTP error 401\n\nresponse body:\n\nBad credentials"), [(Home, "/refused", held)])
        ]

-- | Which of the two servers was asked.
data Server = Home | Elsewhere
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Tests: a private repository
-- ---------------------------------------------------------------------------

-- | A private repository of GitHub's through the binary, from a GitHub of
-- the test's own: a proxy that opens every tunnel to itself, with a
-- certificate for GitHub's hosts from a root the run is told to trust.  Like
-- GitHub it serves the repository only where it is shown the token, answers
-- anything else as not found, and hands the archive out at another host.
testAccessTokensCLI :: IO [Bool]
testAccessTokensCLI = do
  putStrLn "cli/access-tokens"
  tmpBase <- getTemporaryDirectory >>= canonicalizePath
  let root = tmpBase </> "nova-nix-test-cli-access-tokens"
  ambient <- withEmptyHome root <$> isolatedStoreEnvironment root
  exe <- builtExecutable
  trusted <- canonicalizePath ("test" </> "data" </> "tls" </> "forge-root.pem")
  seen <- newIORef []
  let commit = "e69de29bb2d1d6434b8b29ae775ad8c2e48c5391" :: BS.ByteString
      page = "/repos/owner/repo/commits/HEAD"
      archive = "/repos/owner/repo/tarball/" <> commit
      temporary = "/owner/repo/legacy.tar.gz/" <> commit
      header = "token " <> secret
      answer host request = do
        let shown = lookup "authorization" (frHeaders request)
        modifyIORef' seen ((host, frTarget request, shown) :)
        pure $ case (host, frTarget request) of
          ("api.github.com", target)
            | target == page, shown == Just header -> httpResponse "200 OK" ("{\"sha\":\"" <> commit <> "\"}")
            | target == archive, shown == Just header -> httpResponseWith "302 Found" [("Location", "https://codeload.github.com" <> temporary)] ""
          ("codeload.github.com", target) | target == temporary -> httpResponse "200 OK" tree
          _ -> httpResponse "404 Not Found" "Not Found"
      tree = BL.toStrict (GZip.compress (Tar.write [tarDir "owner-repo-e69de29", tarFile "owner-repo-e69de29/f" "private\n"]))
      set proxy name tokens =
        [ ("NIX_CONFIG", noCachesConfig <> "experimental-features = flakes\nflake-registry =\naccess-tokens = " <> tokens <> "\n"),
          ("NIX_CACHE_HOME", root </> name </> "cache"),
          ("SSL_CERT_FILE", trusted),
          ("https_proxy", T.unpack proxy)
        ]
      replaced = ["nix_config", "nix_cache_home", "ssl_cert_file", "ssl_cert_dir", "http_proxy", "https_proxy", "all_proxy", "no_proxy"]
  bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) . withTunnelServer answer $ \proxy -> do
    -- A run that evaluates what the arguments give, with its store and its
    -- cache in the directory named, and the requests it made.
    let evaluating arguments name tokens = do
          modifyIORef' seen (const [])
          (code, out, err) <-
            Proc.readCreateProcessWithExitCode
              ((Proc.proc exe (["eval", "--store", root </> name </> "store"] ++ arguments)) {Proc.env = Just (set proxy name tokens ++ filter ((`notElem` replaced) . map toLower . fst) ambient)})
              ""
          requests <- reverse <$> readIORef seen
          pure ((code, lines out, err), requests)
        -- One that reads a file of the flake.
        reading flake = evaluating ["-I", "p=flake:" <> flake, "--expr", "builtins.readFile <p/f>"]
        contents = (ExitSuccess, ["\"private\\n\""], "")
        own = reading "github:owner/repo"
        withTheToken = [("api.github.com", page, Just header), ("api.github.com", archive, Just header), ("codeload.github.com", temporary, Nothing)]
        -- A run refused for the page it asked for, which is said in full, and
        -- which holds no token.
        refused before asked wanted ((code, out, err), requests) =
          assertEqual "outcome" (ExitFailure 1, []) (code, out)
            `andThen` assertEqual "said first" before (take (length before) (lines err))
            `andThen` (if ("unable to download 'https://" <> BS8.unpack asked <> "': HTTP error 404") `isInfixOf` err then Pass else Fail ("refused as " <> T.pack err))
            `andThen` assertEqual "requests" [(BS8.takeWhile (/= '/') asked, BS8.dropWhile (/= '/') asked, wanted)] requests
            `andThen` allFailures [if text `isInfixOf` err then Fail ("the refusal shows the token: " <> T.pack err) else Pass | text <- [BS8.unpack secret, "wr0ng"]]
    withToken <- own "own" ("github.com/owner=" <> BS8.unpack secret)
    withoutToken <- own "own" ""
    let treeOf more = "builtins.readFile \"${builtins.fetchTree { type = \"github\"; owner = \"owner\"; repo = \"repo\"; " <> more <> "}}/f\""
    ofTree <- evaluating ["--expr", treeOf ""] "tree" ("github.com/owner=" <> BS8.unpack secret)
    ofOtherTree <- evaluating ["--expr", treeOf ("narHash = \"sha256-" <> replicate 43 'A' <> "=\"; ")] "other-tree" ("github.com/owner=" <> BS8.unpack secret)
    storedOtherTree <- filesHolding "private\n" (root </> "other-tree")
    another <- own "another" ""
    wrong <- own "wrong" "github.com=wr0ng"
    ofNoKind <- reading "gitlab:owner/repo?host=github.com" "kind" ("github.com=" <> BS8.unpack secret)
    otherTree <- reading ("github:owner/repo?narHash=sha256-" <> replicate 43 'A' <> "%3D") "other" ("github.com/owner=" <> BS8.unpack secret)
    storedOther <- filesHolding "private\n" (root </> "other")
    holding <- filesHolding secret root
    sequence
      [ runTest "a private repository of GitHub's is fetched with the token, through the API, and the host its archive is at is not shown it" $
          assertEqual "run" (contents, withTheToken) withToken,
        runTest "a private repository's tree that is not the one the flake names is refused before any of it is stored" $
          let ((code, out, err), requests) = otherTree
           in assertEqual "run" (ExitFailure 102, [], withTheToken) (code, out, requests)
                `andThen` (if "NAR hash mismatch in input 'github:owner/repo?narHash=" `isInfixOf` err then Pass else Fail ("refused as " <> T.pack err))
                `andThen` assertEqual "stored" [] storedOther,
        runTest "fetchTree fetches one the same way" $ assertEqual "run" (contents, withTheToken) ofTree,
        runTest "fetchTree refuses one of another hash before any of it is stored, saying it expected the hash the tree has" $
          let ((code, out, err), requests) = ofOtherTree
           in assertEqual "run" (ExitFailure 102, [], withTheToken) (code, out, requests)
                `andThen` (if ("' but got 'sha256-" <> replicate 43 'A' <> "='") `isInfixOf` err then Pass else Fail ("refused as " <> T.pack err))
                `andThen` assertEqual "stored" [] storedOtherTree,
        runTest "what the token fetched is there for a later run of the same user's without it, with no request" $
          assertEqual "run" (contents, []) withoutToken,
        runTest "a user with no token is told the repository is not there" $ refused [] ("api.github.com" <> page) Nothing another,
        runTest "a token the forge does not take is not in the refusal" $ refused [] ("api.github.com" <> page) (Just "token wr0ng") wrong,
        runTest "a token GitLab could read in no header is warned of, by its host alone, and not sent" $
          refused ["warning: Unrecognized access token for host 'github.com'"] "github.com/api/v4/projects/owner%2Frepo/repository/commits?ref_name=HEAD" Nothing ofNoKind,
        runTest "the token is in no file and in the name of none" $ assertEqual "files" [] holding
      ]

-- | A loopback proxy that is itself every host a tunnel is opened to: it
-- speaks TLS with the certificate for GitHub's hosts and answers one
-- request a tunnel, given the host and the request.  The callback gets the
-- proxy's URL.
withTunnelServer :: (BS.ByteString -> FixtureRequest -> IO BS.ByteString) -> (Text -> IO a) -> IO a
withTunnelServer respond action = do
  loaded <- TLS.credentialLoadX509 ("test" </> "data" </> "tls" </> "forge-leaf.pem") ("test" </> "data" </> "tls" </> "system-leaf-key.pem")
  certificate <- either fail pure loaded
  let params = def {TLS.serverShared = def {TLS.sharedCredentials = TLS.Credentials [certificate]}}
      tunnel client = do
        opened <- readHeaders client BS.empty
        case BS8.words (BS8.takeWhile (/= '\r') opened) of
          "CONNECT" : authority : _ -> do
            SocketBS.sendAll client "HTTP/1.1 200 OK\r\n\r\n"
            context <- TLS.contextNew client params
            TLS.handshake context
            request <- readRequest context BS.empty
            TLS.sendData context . BL.fromStrict =<< respond (BS8.takeWhile (/= ':') authority) request
            TLS.bye context
          _ -> fail "the proxy was asked for something else than a tunnel"
  withLoopbackServer EachOnItsOwnThread tunnel action
  where
    readRequest context held
      | "\r\n\r\n" `BS.isInfixOf` held = maybe (fail "unexpected fixture request") pure (requestHead held)
      | otherwise = do
          chunk <- TLS.recvData context
          if BS.null chunk then fail "incomplete fixture request" else readRequest context (held <> chunk)

-- | Every file below a directory whose path or contents hold the text.
filesHolding :: BS.ByteString -> FilePath -> IO [FilePath]
filesHolding text directory = do
  entries <- map (directory </>) <$> listDirectory directory
  concat <$> traverse below entries
  where
    below path = do
      isDirectory <- doesDirectoryExist path
      if isDirectory
        then filesHolding text path
        else do
          contents <- BS.readFile path
          pure [path | any (text `BS.isInfixOf`) [contents, BS8.pack path]]
