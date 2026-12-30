-- | Tests of fetcher inputs, their URLs and flake references, read and
-- written as upstream 2.36.0 reads and writes them, and of the
-- experimental features they need.
module Test.Fetch
  ( testFetchUrls,
    testFlakeRefs,
    testExperimentalFeatures,
    testFlakeRefBuiltins,
    testFetchTreeArguments,
    testFlakeRegistry,
  )
where

import Control.Monad (void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Functor ((<&>))
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Nix.Builtins (rootScopeNames)
import Nix.Config (ConfigAssignment (..), NixConfig (..), resolveConfig)
import Nix.Eval.CRegion (Regions (RegionsCollect))
import Nix.Eval.IO (SessionSettings (..), newEvalStateWith, withEvalSession)
import Nix.Eval.Policy (EvalPolicy (..), ForgeArchives (..), PathRules (..), unrestrictedPolicy)
import Nix.Eval.Types (NixValue (..), mkStr)
import Nix.ExperimentalFeature (addFeatures, featureEnabled, featureSetWarnings, flakesFeature, noFeatures, parseFeatures, replaceFeatures)
import Nix.Fetch.Attrs (AttrValue (..), Attrs)
import Nix.Fetch.Input (Input (..), InputContext (..), TreeRequirement (..), inputFromAttrs, inputLocked, inputRelativePath, inputToUrlString, isLegalRefName)
import Nix.Fetch.Url (Authority (..), Checked, HostType (..), Leniency (..), ParsedUrl (..), decodeQuery, fetchGitUrl, fixGitUrl, gitUrlPath, parseUrl, pathToUrlPath, percentDecode, percentEncode, renderUrl, runChecked, urlPathToPath)
import Nix.Flake.Ref (FlakeRef (..), flakeRefAttrs, flakeRefFromAttrs, flakeRefToString, inputFlakeRefFromAttrs, parseFlakeRef, parseFlakeRefWithFragment, parseInputFlakeRef)
import Nix.Flake.Registry (Registries, RegistryEntry (..), RegistryKind (..), RegistrySource (..), RegistryUse (..), globalRegistrySource, lookupInRegistries, readRegistry, registryEntry, showInput)
import Nix.HostPath (hostPathFromBytes)
import Test.Harness (andThen, assertEqual, assertEval, assertEvalError, evalNixIOIn, evalNixIOStoreDir, quickCheckPasses, runTest, runTestM, testBaseDir, testLogger, testSessionStore)
import qualified Test.QuickCheck as QC

-- | A URL parsed strictly.
strictly :: ByteString -> Either Text ParsedUrl
strictly = fst . runChecked . parseUrl Strict

-- | The refusal of a URL the grammar does not take, with Boost.URL's
-- reason.
refusedAs :: Text -> ByteString -> Either Text ParsedUrl
refusedAs reason url = Left ("'" <> T.pack (BC.unpack url) <> "' is not a valid URL: " <> reason)

-- | URLs neither rule of the grammar reads: an unclosed or malformed
-- literal, a percent sign without two hex digits in a host, a user, a
-- path or a fragment, a scheme that starts with a digit, an IPvFuture
-- literal with an upper-case V, a zone with no name, and an IPv6
-- address with too few or too many groups.
mismatched :: [ByteString]
mismatched =
  [ "http://[x",
    "http://[::1",
    "http://h/%zz",
    "http://h/a#b%zz",
    "http://h/a#%",
    "http://h%zz/",
    "http://u%zz@h",
    "1http://h/a",
    "1:2",
    "%",
    "http://[V1.x]/p",
    "http://[::1%25]/p",
    "http://[1:2:3:4:5:6:7]/p",
    "http://[::1:2:3:4:5:6:7:8]/p",
    "http://[::1.2.3.256]/p",
    "http://[1::2::3]/p"
  ]

-- | URLs a rule reads the front of: a character with no place in the
-- grammar, a port that is no number, text after a literal, a percent
-- sign without two hex digits in a query or after an IPv4 address, and
-- a colon with no scheme before it.
leftOver :: [ByteString]
leftOver =
  [ "http://a b/",
    "http://h:x/",
    "http://[::1]x/",
    "ht tp://h/",
    "http://h/a?b%zz",
    "http://1.2.3.4%zz",
    "http://u@@h/",
    "http://h/a b",
    "http://h/a#b c",
    "//h x",
    "a b:c",
    ":",
    "::"
  ]

-- | A context with flakes on, under POSIX paths.
flakesOn :: InputContext
flakesOn = InputContext (parseFeatures "flakes") PosixPaths TrustForgeArchives

-- | A context with no feature on.
featuresOff :: InputContext
featuresOff = InputContext noFeatures PosixPaths TrustForgeArchives

-- ---------------------------------------------------------------------------
-- URLs
-- ---------------------------------------------------------------------------

-- | Upstream's URL grammar, encodings, Git URLs and paths.
testFetchUrls :: IO [Bool]
testFetchUrls = do
  putStrLn "fetch/urls"
  roundTrip <- quickCheckPasses (QC.forAll genUrl (\url -> fst (runChecked (parseUrl Strict (renderUrl url))) == Right url))
  percentRoundTrip <- quickCheckPasses (QC.forAll (BS.pack <$> QC.listOf QC.arbitrary) (\bytes -> fst (runChecked (percentDecode (percentEncode "" bytes))) == Right bytes))
  sequence
    [ runTest "a rendered URL parses back to itself" roundTrip,
      runTest "a URL's parts decode" $
        assertEqual
          "parsed"
          (Right (ParsedUrl "https" (Just (Authority HostName "example.org" (Just "me") Nothing (Just 8080))) ["", "a b", "c"] (Map.fromList [("k", "v w")]) "f g"))
          (fst (runChecked (parseUrl Strict "https://me@example.org:8080/a%20b/c?k=v%20w#f%20g"))),
      runTest "a lenient parse encodes a query's spaces and quotes and a fragment's carets" $
        assertEqual
          "rendered"
          (Right "github:a/b?ref=x%20y#%22n%5E%22")
          (renderUrl <$> fst (runChecked (parseUrl Lenient "github:a/b?ref=x y#\"n^\""))),
      runTest "a strict parse refuses a space" $
        assertEqual "refused" (Left "'github:a/b?ref=x y' is not a valid URL: leftover") (fst (runChecked (parseUrl Strict "github:a/b?ref=x y"))),
      -- The reason a refused URL carries is Boost.URL's, as 2.34.9 and
      -- 2.36.0 give it: mismatch where neither a URI nor a relative
      -- reference reads the string at all, and leftover where one
      -- reads the front of it and stops.  The leftover rows are the other
      -- side of the mismatch ones: a check of the whole string against
      -- RFC 3986 refuses them in the same words.
      runTest "a URL no rule of the grammar reads is a mismatch" $
        assertEqual "refused" (map (refusedAs "mismatch") mismatched) (map strictly mismatched),
      runTest "a URL a rule reads the front of is a leftover" $
        assertEqual "refused" (map (refusedAs "leftover") leftOver) (map strictly leftOver),
      runTest "a fragment takes a hash and a query brackets, as Boost.URL's grammar does" $
        assertEqual "fragment" (Right "b#c") (urlFragment <$> strictly "http://h/a#b#c")
          `andThen` assertEqual "query" (Right (Map.fromList [("b[c]", "[d]")])) (urlQuery <$> strictly "http://h/a?b[c]=[d]")
          `andThen` assertEqual "rendered" (Right "http://h/a?b%5Bc%5D=%5Bd%5D#e%23f") (renderUrl <$> strictly "http://h/a?b[c]=[d]#e#f"),
      runTest "an IPv6 host may name a zone, which is decoded and written back encoded" $
        assertEqual "host" (Right (Just (Authority HostIPv6 "fe80::1%en0" Nothing Nothing Nothing))) (urlAuthority <$> strictly "http://[fe80::1%25en0]/p")
          `andThen` assertEqual "rendered" (Right "http://[fe80::1%25en0]/p") (renderUrl <$> strictly "http://[fe80::1%25en0]/p"),
      -- The next four tests pin the other side of the rules above, where a
      -- check of the whole string against RFC 3986 answers as the rules
      -- read one at a time do.
      runTest "an IPv6 host is read a group at a time, an IPv4 address in place of its last two" $
        assertEqual
          "hosts"
          [Right (Just "::1.2.3.4"), Right (Just "1:2:3:4:5:6:7::"), Right (Just "1:2:3:4:5:6:1.2.3.4"), Right (Just "::ffff:1.2.3.4")]
          (map (fmap (fmap authHost . urlAuthority) . strictly) ["http://[::1.2.3.4]/", "http://[1:2:3:4:5:6:7::]/", "http://[1:2:3:4:5:6:1.2.3.4]/", "http://[::ffff:1.2.3.4]/"]),
      runTest "an IPv4 address with more of a name after it is a name" $
        assertEqual
          "hosts"
          [Right (Just (HostIPv4, "1.2.3.4")), Right (Just (HostName, "1.2.3.4.5")), Right (Just (HostName, "01.2.3.4")), Right (Just (HostName, "1.2.3.256"))]
          (map (fmap (fmap (\authority -> (authHostType authority, authHost authority)) . urlAuthority) . strictly) ["http://1.2.3.4", "http://1.2.3.4.5", "http://01.2.3.4", "http://1.2.3.256"]),
      runTest "a port is every digit after the colon, and a number from 1 to 65535" $
        assertEqual
          "ports"
          [Right (Just (Just 65535)), Right (Just Nothing), Left "port '65536' is invalid", Left "port '00' is invalid"]
          (map (fmap (fmap authPort . urlAuthority) . strictly) ["http://h:065535", "http://h:", "http://h:65536", "http://h:00"]),
      runTest "a relative reference is read as one before it is refused for its scheme" $
        assertEqual
          "refused"
          [Left "'a/b' doesn't have a scheme", Left "'//h/a?b#c' doesn't have a scheme", Left "'' doesn't have a scheme"]
          (map strictly ["a/b", "//h/a?b#c", ""]),
      runTest "decoding gives Boost.URL's reason for a percent sign without two hex digits" $
        assertEqual
          "refused"
          [ Left "invalid URI parameter 'a%zzb': bad hexdig in pct-encoding",
            Left "invalid URI parameter 'a%4': incomplete pct-encoding",
            Left "invalid URI parameter '%': incomplete pct-encoding",
            Left "invalid URI parameter 'ab%': incomplete pct-encoding",
            Left "invalid URI parameter '%4z': bad hexdig in pct-encoding"
          ]
          (map (fst . runChecked . percentDecode) ["a%zzb", "a%4", "%", "ab%", "%4z"]),
      runTest "a query is refused for what its grammar leaves unread" $
        assertEqual
          "queries"
          [Right (Map.fromList [("a", "[b]")]), Left "invalid URI query 'a=b c': leftover", Left "invalid URI query 'a=%zz': leftover", Left "invalid URI query 'a=b#c': leftover"]
          (map (fst . runChecked . decodeQuery Strict) ["a=[b]", "a=b c", "a=%zz", "a=b#c"]),
      runTest "a URL needs a scheme" $
        assertEqual "refused" (Left "'/tmp/x' doesn't have a scheme") (fst (runChecked (parseUrl Lenient "/tmp/x"))),
      runTest "a file URL names no host" $
        assertEqual "refused" (Left "file:// URL 'file://host/x' has unexpected authority 'host'") (fst (runChecked (parseUrl Strict "file://host/x"))),
      runTest "a file URL with no path has the root" $
        assertEqual "path" (Right ["", ""]) (urlPath <$> fst (runChecked (parseUrl Strict "file://"))),
      runTest "a port must be from 1 to 65535" $
        assertEqual "refused" (Left "port '0' is invalid") (fst (runChecked (parseUrl Strict "http://h:0/"))),
      runTest "a parameter with no value is dropped with a warning" $
        assertEqual
          "parsed"
          (Right (Map.fromList [("b", "1")]), ["dubious URI query 'a' is missing equal sign '=', ignoring"])
          (let (result, warnings) = runChecked (parseUrl Strict "x:y?a&b=1&b=2") in (urlQuery <$> result, warnings)),
      runTest "encoding keeps the unreserved characters and those asked" $
        assertEqual "encoded" "a-._~%2B%2F:@%25" (percentEncode ":@" "a-._~+/:@%"),
      runTest "decoding reads a hex digit in either case" $
        assertEqual "decoded" (Right "++~") (fst (runChecked (percentDecode "%2b%2B%7e"))),
      runTest "decoding inverts encoding for every byte string" percentRoundTrip,
      runTest "an SCP-style Git URL becomes an SSH URL with an absolute path, and warns" $
        let (result, warnings) = runChecked (fixGitUrl PosixPaths "git@github.com:NixOS/nix")
         in assertEqual "url" (Right "ssh://git@github.com/NixOS/nix") (renderUrl <$> result)
              `andThen` assertEqual "warned" 1 (length warnings),
      runTest "an SCP-style URL's bracketed IPv6 host is written canonically" $
        assertEqual "url" (Right "ssh://u@[::1]/~/r") (renderUrl <$> fst (runChecked (fixGitUrl PosixPaths "u@[0:0::1]:~/r"))),
      runTest "an SCP-style URL's IPv6 host is printed as Boost.URL prints one: a lone zero group elided, the first of equal runs, and a mapped IPv4 address dotted" $
        assertEqual
          "urls"
          [ Right "ssh://[1::2:3:4:5:6:7]/p",
            Right "ssh://[1:2:3:4:5:6:7::]/p",
            Right "ssh://[::1:2:3:4:5:6:7]/p",
            Right "ssh://[1::2:0:3:0:4:0]/p",
            Right "ssh://[1:0:2::3:4:5]/p",
            Right "ssh://[1:0:2::3:4]/p",
            Right "ssh://[a:b:c:d:e:f::1]/p",
            Right "ssh://[::ffff:1.2.3.4]/p",
            Right "ssh://[::ffff:1.2.3.4]/p",
            Right "ssh://[::ffff:0.0.0.0]/p",
            Right "ssh://[1::ffff:102:304]/p",
            Right "ssh://[::102:304]/p",
            Right "ssh://[::]/p",
            Right "ssh://[1:2:3:4:5:6:7:8]/p"
          ]
          ( map
              (\host -> renderUrl <$> fst (runChecked (fixGitUrl PosixPaths ("[" <> host <> "]:/p"))))
              [ "1:0:2:3:4:5:6:7",
                "1:2:3:4:5:6:7:0",
                "0:1:2:3:4:5:6:7",
                "1:0:2:0:3:0:4:0",
                "1:0:2:0:0:3:4:5",
                "1:0:2:0:0:0:3:4",
                "A:B:C:D:E:F:0:1",
                "::ffff:102:304",
                "::ffff:1.2.3.4",
                "0:0:0:0:0:ffff:0:0",
                "1::ffff:1.2.3.4",
                "::1.2.3.4",
                "0:0:0:0:0:0:0:0",
                "1:2:3:4:5:6:7:8"
              ]
          ),
      runTest "an absolute path is a file URL, and a git+ scheme loses its git" $
        assertEqual
          "urls"
          [Right "file:///tmp/repo", Right "https://example.org/r"]
          (map (fmap renderUrl . fst . runChecked . fixGitUrl PosixPaths) ["/tmp/repo", "git+https://example.org/r"]),
      runTest "a path's URL segments are std::filesystem's elements" $
        assertEqual
          "segments"
          [["", "a", "b"], ["", ""], ["", "a", "", ""], [".", "x"], ["", "C:", "x"]]
          (map (uncurry pathToUrlPath) [(PosixPaths, "/a//b"), (PosixPaths, "/"), (PosixPaths, "/a/"), (PosixPaths, "./x"), (WindowsPaths, "C:/x")]),
      runTest "a path from URL segments appends as std::filesystem's /= does" $
        assertEqual
          "paths"
          [Right "/a/b", Right "/a/", Right "C:/x", Left "URL path component 'a/b' contains '/', which is not allowed in file names"]
          (map (fst . runChecked . uncurry urlPathToPath) [(PosixPaths, ["", "a", "b"]), (PosixPaths, ["", "a", "", ""]), (WindowsPaths, ["", "C:", "x"]), (PosixPaths, ["", "a/b"])]),
      -- fetchGit's own reading of a url on Windows (fetchGitUrl), and
      -- the path a git file URL names (gitUrlPath): a UNC path is
      -- written with its server after a second empty segment and read
      -- back, a mix of the two separators is no UNC root (libstdc++'s
      -- root name is two of one separator), and on POSIX a doubled
      -- leading slash is one root, as 2.36.0 renders it.
      runTest "fetchGit reads a Windows UNC path, and a git file URL names it again" $
        assertEqual "unc" (Right ("file:////server/share/repo", "//server/share/repo")) (fst (runChecked (fetchedPath WindowsPaths "//server/share/repo")))
          `andThen` assertEqual "unc-back" (Right ("file:////server/share/repo", "//server/share/repo")) (fst (runChecked (fetchedPath WindowsPaths "\\\\server\\share\\repo")))
          `andThen` assertEqual "server" (Right ("file:////server", "//server")) (fst (runChecked (fetchedPath WindowsPaths "//server")))
          `andThen` assertEqual "mixed" (Right ("file:///server/share", "/server/share")) (fst (runChecked (fetchedPath WindowsPaths "/\\server\\share")))
          `andThen` assertEqual "store" (Right ("file:///nix/store/x", "/nix/store/x")) (fst (runChecked (fetchedPath WindowsPaths "/nix/store/x")))
          `andThen` assertEqual "posix" (Right ("file:///x/y", "/x/y")) (fst (runChecked (fetchedPath PosixPaths "//x/y"))),
      -- A local git input renders as git+ and its URL, as the URI check
      -- and every message name it.
      runTest "a local git input renders as its URL" $
        assertEqual "unc" (Right "git+file:////server/share/repo?exportIgnore=1") (fst (runChecked (renderedGitInput WindowsPaths "//server/share/repo")))
          `andThen` assertEqual "drive" (Right "git+file:///C:/src/repo?exportIgnore=1") (fst (runChecked (renderedGitInput WindowsPaths "C:\\src\\repo")))
          `andThen` assertEqual "store" (Right "git+file:///nix/store/x?exportIgnore=1") (fst (runChecked (renderedGitInput WindowsPaths "/nix/store/x")))
          `andThen` assertEqual "posix" (Right "git+file:///p/my%20repo?exportIgnore=1") (fst (runChecked (renderedGitInput PosixPaths "/p/my repo")))
    ]

-- | The URL fetchGit reads a url as, rendered, and the path that URL
-- names.
fetchedPath :: PathRules -> ByteString -> Checked (ByteString, ByteString)
fetchedPath rules url = do
  fixed <- fetchGitUrl rules url
  (,) (renderUrl fixed) <$> gitUrlPath rules (urlPath fixed)

-- | The URL a git input of a URL renders as, with the exportIgnore
-- fetchGit sets.
renderedGitInput :: PathRules -> ByteString -> Checked ByteString
renderedGitInput rules url = do
  fixed <- fetchGitUrl rules url
  let ctx = InputContext noFeatures rules TrustForgeArchives
  input <- inputFromAttrs ctx (Map.fromList [("type", AttrString "git"), ("url", AttrString (renderUrl fixed)), ("exportIgnore", AttrBool True)])
  inputToUrlString ctx [] input

-- | A URL the grammar admits, its parts as a parse of its rendering
-- gives them back: a scheme that is not a file URL's, a path that starts
-- with an empty segment under an authority and never with two without
-- one, and any bytes in the segments, the query and the fragment.
genUrl :: QC.Gen ParsedUrl
genUrl = do
  scheme <- QC.elements ["https", "git+ssh", "github", "x-y.z"]
  authority <- QC.oneof [pure Nothing, Just <$> genAuthority]
  segments <- QC.listOf genBytes
  firstSegment <- genNonEmptyBytes
  path <- case authority of
    Just _ -> QC.elements [[""], "" : segments]
    Nothing -> QC.elements [[""], "" : firstSegment : segments, firstSegment : segments]
  query <- Map.fromList <$> QC.listOf ((,) <$> genBytes <*> genBytes)
  ParsedUrl scheme authority path query <$> genBytes
  where
    genAuthority = do
      host <- QC.elements ["example.org", "", "h"]
      user <- QC.oneof [pure Nothing, Just <$> genBytes]
      password <- maybe (pure Nothing) (const (QC.oneof [pure Nothing, Just <$> genBytes])) user
      port <- QC.oneof [pure Nothing, Just <$> QC.choose (1, maxBound)]
      pure (Authority HostName host user password port)
    genBytes = BS.pack <$> QC.listOf genByte
    genNonEmptyBytes = BS.pack <$> QC.listOf1 genByte
    genByte = QC.frequency [(3, QC.elements (BS.unpack "abc/?#%:@ +=&")), (1, QC.arbitrary :: QC.Gen Word8)]

-- ---------------------------------------------------------------------------
-- Flake references
-- ---------------------------------------------------------------------------

-- | A reference read with flakes on: its attributes and its string.
readRef :: ByteString -> Either Text (Attrs, ByteString)
readRef ref = fst (runChecked (parseFlakeRef flakesOn RequireTree ref >>= \flakeRef -> (,) (flakeRefAttrs flakeRef) <$> flakeRefToString flakesOn flakeRef))

-- | Attributes from strings.
strings :: [(Text, ByteString)] -> Attrs
strings = Map.fromList . map (fmap AttrString)

-- | Flake references in each of upstream's forms, and what they read as.
testFlakeRefs :: IO [Bool]
testFlakeRefs = do
  putStrLn "fetch/flake-refs"
  githubRoundTrip <- quickCheckPasses (QC.forAll genForgeAttrs (\attrs -> fmap fst (readRef . snd =<< rendered attrs) == Right attrs))
  sequence
    [ runTest "a forge reference that renders reads back to its attributes" githubRoundTrip,
      runTest "a flake ID with a ref and a revision, its empty segments skipped" $
        assertEqual
          "read"
          (Right (strings [("type", "indirect"), ("id", "nixpkgs"), ("ref", "branch"), ("rev", rev)], "flake:nixpkgs/branch/" <> rev))
          (readRef ("nixpkgs/branch///" <> rev <> "///")),
      runTest "an indirect URL's empty segments are skipped" $
        assertEqual "read" (Right (strings [("type", "indirect"), ("id", "nixpkgs"), ("ref", "branch")], "flake:nixpkgs/branch")) (readRef "flake:/nixpkgs///branch////"),
      runTest "a GitHub URL's path is decoded and its authority ignored" $
        assertEqual
          "read"
          (Right (strings [("type", "github"), ("owner", "ownerB"), ("repo", "repoA"), ("ref", "branchC")], "github:ownerB/repoA/branchC"))
          (readRef "github://////owner%42/////repo%41///branch%43////"),
      runTest "a GitLab owner keeps a percent it decodes to, encoded again" $
        assertEqual
          "read"
          (Right (strings [("type", "gitlab"), ("owner", "owner%2Fsubgroup"), ("repo", "repoA"), ("ref", "branchC")], "gitlab:owner%252Fsubgroup/repoA/branchC"))
          (readRef "gitlab:/owner%252Fsubgroup/////repo%41///branch%43////"),
      runTest "a GitHub ref of several segments is one segment, encoded" $
        assertEqual "string" (Right "github:nixos/nix/master%2Fsomething") (snd <$> readRef "github:nixos/nix//master///something/"),
      runTest "a ref with a hash sign" $
        assertEqual "strings" [Right "github:foo/bar/branch%23", Right "github:foo/bar/branch%23"] (map (fmap snd . readRef) ["github:foo/bar/branch%23", "github:foo/bar?ref=branch%23"]),
      runTest "a fragment with quotes is read leniently" $
        assertEqual
          "fragment"
          (Right "\"name.with.dot\"")
          (snd <$> fst (runChecked (parseFlakeRefWithFragment flakesOn RequireTree "github:foo/bar?ref=branch#\"name.with.dot\""))),
      runTest "a Git URL loses its git+ and keeps its ref" $
        assertEqual
          "read"
          (Right (strings [("type", "git"), ("ref", "branch"), ("url", "https://somewhere.example/repo")], "git+https://somewhere.example/repo?ref=branch"))
          (readRef "git+https://somewhere.example/repo?ref=branch"),
      runTest "a path's query becomes attributes, its counts numbers" $
        assertEqual
          "read"
          (Right (Map.fromList [("type", AttrString "path"), ("path", AttrString "/foo/bar"), ("rev", AttrString aRev), ("revCount", AttrInt 123)], "path:/foo/bar?rev=" <> aRev <> "&revCount=123"))
          (readRef ("/foo/bar?revCount=123&rev=" <> aRev)),
      runTest "a relative path is no reference, but an input a flake gives keeps one as it is" $
        assertEqual
          "read"
          [Left "flake reference '../b?dir=c' is not an absolute path", Right (strings [("type", "path"), ("path", "../b"), ("dir", "c")])]
          [fst (runChecked (flakeRefAttrs <$> parse flakesOn RequireTree "../b?dir=c")) | parse <- [parseFlakeRef, parseInputFlakeRef]],
      runTest "on Windows a flake gives an input a path on a drive, or one relative to itself, and no other" $
        assertEqual
          "read"
          [ Right (AttrString "/src/dep", False),
            Right (AttrString "/src/dep", False),
            Right (AttrString "/src/dep", False),
            Right (AttrString "C:/dep", False),
            Right (AttrString "C:/dep", False),
            Right (AttrString "./sub", True),
            Right (AttrString "sub", True),
            Left "path \"C:sub\" is relative to drive C:, and an input's path must be absolute or relative to the flake",
            Left "path \"C:sub\" is relative to drive C:, and an input's path must be absolute or relative to the flake",
            Left "\"\\\\server\\share\\x\" names a network share or a device, and a flake's path must be on a drive",
            Left "\"//server/share/x\" names a network share or a device, and a flake's path must be on a drive",
            Left "\"//server/share/x\" names a network share or a device, and a flake's path must be on a drive"
          ]
          (map (windowsInput . reading) ["/src/dep", "\\src\\dep", "path:/src/dep", "C:\\dep", "path:C:/dep", ".\\sub", "path:sub", "C:sub", "path:C:sub", "\\\\server\\share\\x", "//server/share/x", "path:////server/share/x"]),
      runTest "a path that a flake gives an input by its attributes is held to the same on Windows" $
        assertEqual
          "read"
          [ Right (AttrString "/src/dep", False),
            Right (AttrString "sub", True),
            Left "path \"C:sub\" is relative to drive C:, and an input's path must be absolute or relative to the flake",
            Left "\"\\\\server\\share\\x\" names a network share or a device, and a flake's path must be on a drive"
          ]
          (map (windowsInput . ofPath) ["/src/dep", "sub", "C:sub", "\\\\server\\share\\x"]),
      runTest "a path's subdirectory is its dir parameter" $
        assertEqual
          "read"
          (Right (strings [("type", "path"), ("path", "/foo bar/baz"), ("dir", "bla space")], "path:/foo%20bar/baz?dir=bla%20space"))
          (readRef "/foo bar/baz?dir=bla space"),
      runTest "a tarball's plus sign is encoded" $
        assertEqual "string" (Right "http://localhost:8181/test/%2B3d.tar.gz") (snd <$> readRef "http://localhost:8181/test/+3d.tar.gz"),
      runTest "the refusals are upstream's" $
        assertEqual
          "refusals"
          [ Left "URL 'github:NixOS' is invalid",
            Left "URL 'github:a/b?xyzzy=1' contains unknown parameter 'xyzzy'",
            Left "flake reference './relative' is not an absolute path",
            Left "unexpected fragment 'hello' in flake reference 'nixpkgs#hello'",
            Left "input 'foo:bar' is unsupported",
            Left "input 'file+git:///x' is unsupported; did you mean 'git+file' instead of 'file+git'?",
            Left "'1abc' is not a valid flake ID",
            Left "GitHub URL 'flake:nixpkgs/a/b/c' is invalid"
          ]
          (map (fmap snd . readRef) ["github:NixOS", "github:a/b?xyzzy=1", "./relative", "nixpkgs#hello", "foo:bar", "file+git:///x", "flake:1abc", "flake:nixpkgs/a/b/c"]),
      runTest "attributes become a reference" $
        assertEqual
          "strings"
          [Right "github:NixOS/nixpkgs/23.05?dir=lib", Right "git+file:///tmp/repo", Right ("tarball+https://x/y?narHash=sha256-" <> zeroSri), Right "path:/a?narHash=&revCount=3"]
          ( map
              fromAttrs
              [ strings [("type", "github"), ("owner", "NixOS"), ("repo", "nixpkgs"), ("ref", "23.05"), ("dir", "lib")],
                strings [("type", "git"), ("url", "/tmp/repo")],
                strings [("type", "tarball"), ("url", "tarball+https://x/y"), ("narHash", "")],
                Map.fromList [("type", AttrString "path"), ("path", AttrString "/a"), ("narHash", AttrString ""), ("revCount", AttrInt 3)]
              ]
          ),
      runTest "the attribute refusals are upstream's" $
        assertEqual
          "refusals"
          [ Left "input attribute 'foo' not supported by scheme 'github'",
            Left "'type' attribute to specify input scheme is required but not provided",
            Left "cannot show unsupported input '{\"type\":\"unknown\",\"x\":1}'",
            Left ("input {\"owner\":\"a\",\"ref\":\"x\",\"repo\":\"b\",\"rev\":\"" <> T.pack (BC.unpack aRev) <> "\",\"type\":\"github\"} contains both a commit hash ('" <> T.pack (BC.unpack aRev) <> "') and a branch/tag name ('x')")
          ]
          ( map
              fromAttrs
              [ strings [("type", "github"), ("owner", "a"), ("repo", "b"), ("foo", "c")],
                strings [("owner", "a")],
                Map.fromList [("type", AttrString "unknown"), ("x", AttrInt 1)],
                strings [("type", "github"), ("owner", "a"), ("repo", "b"), ("ref", "x"), ("rev", aRev)]
              ]
          ),
      runTest "a scheme flakes own needs the feature, and Git's needs none" $
        assertEqual
          "read"
          [Left missingFlakes, Left missingFlakes, Left missingFlakes, Right "git+https://example.org/r?ref=main"]
          (map (\ref -> fst (runChecked (parseFlakeRef featuresOff RequireTree ref >>= flakeRefToString featuresOff))) ["github:NixOS/nixpkgs", "nixpkgs", "/tmp/x", "git+https://example.org/r?ref=main"]),
      -- libgit2 refuses a name of one level that starts with a dash, and
      -- takes one deeper (2.34.9 and 2.36.0).
      runTest "Git accepts the ref names libgit2 does" $
        assertEqual
          "legal"
          [True, True, True, True, False, False, False, False, False, False, False, False, False, False, True, True]
          (map isLegalRefName ["main", "refs/heads/x", "HEAD", "v1.0", "@", "a..b", "a.lock", ".a", "a/", "a b", "a@{1}", "a.", "-x", "-", "-x/y", "x/-y"]),
      runTest "a ref of one level that starts with a dash is refused, in a Git and a forge reference" $
        assertEqual "git" (Left "invalid Git branch/tag name '-x'") (void (fst (runChecked (parseFlakeRef flakesOn RequireTree "git+https://example.invalid/r?ref=-x"))))
          `andThen` assertEqual "github" (Left "input {\"owner\":\"o\",\"ref\":\"-x\",\"repo\":\"r\",\"type\":\"github\"} contains an invalid branch/tag name") (void (fst (runChecked (parseFlakeRef flakesOn RequireTree "github:o/r/-x"))))
          `andThen` assertEqual "attrs" (Left "invalid Git branch/tag name '-x'") (fromAttrs (strings [("type", "git"), ("url", "https://example.invalid/r"), ("ref", "-x")]))
    ]
  where
    rev = "2aae6c35c94fcfb415dbe95f408b9ce91ee846ed"
    -- The path of an input that a flake gives, and whether it is relative.
    windowsInput ref = do
      input <- flakeInput <$> fst (runChecked ref)
      path <- maybe (Left "no path") Right (Map.lookup "path" (inputAttrs input))
      pure (path, isJust (inputRelativePath windows input))
    reading = parseInputFlakeRef windows RequireTree
    ofPath path = inputFlakeRefFromAttrs windows (strings [("type", "path"), ("path", path)])
    windows = flakesOn {icPathRules = WindowsPaths}
    aRev = BC.replicate 40 'a'
    zeroSri = BC.replicate 43 'A' <> "%3D"
    missingFlakes = "experimental Nix feature 'flakes' is disabled; add '--extra-experimental-features flakes' to enable it"
    fromAttrs attrs = fst (runChecked (flakeRefFromAttrs flakesOn attrs >>= flakeRefToString flakesOn))
    rendered :: Attrs -> Either Text (FlakeRef, ByteString)
    rendered attrs = fst (runChecked (flakeRefFromAttrs flakesOn attrs >>= \flakeRef -> (,) flakeRef <$> flakeRefToString flakesOn flakeRef))

-- | Forge and flake ID attributes upstream writes back as they read:
-- names of letters and digits, a legal ref or a lower-case revision.
genForgeAttrs :: QC.Gen Attrs
genForgeAttrs = do
  scheme <- QC.elements ["github", "gitlab", "sourcehut", "indirect"]
  name <- genName
  repo <- genName
  pin <- QC.oneof [pure [], (\r -> [("ref", r)]) <$> genRef, (\r -> [("rev", r)]) <$> genRev]
  subdir <- QC.oneof [pure [], (\d -> [("dir", d)]) <$> genName]
  let base
        | scheme == "indirect" = [("type", scheme), ("id", name)]
        | otherwise = [("type", scheme), ("owner", name), ("repo", repo)]
  pure (strings (base ++ pin ++ subdir))
  where
    genName = BC.pack <$> ((:) <$> QC.elements ['a' .. 'z'] <*> QC.listOf (QC.elements (['a' .. 'z'] ++ ['0' .. '9'])))
    genRef = BC.intercalate "/" <$> QC.listOf1 genName
    genRev = BC.pack <$> QC.vectorOf 40 (QC.elements "0123456789abcdef")

-- ---------------------------------------------------------------------------
-- Experimental features
-- ---------------------------------------------------------------------------

-- | The setting's values, its warnings, and its place in nix.conf.
testExperimentalFeatures :: IO [Bool]
testExperimentalFeatures = do
  putStrLn "fetch/experimental-features"
  sequence
    [ runTest "a value's names are read in byte order, an unknown one dropped with a warning" $
        assertEqual
          "warnings"
          ["unknown experimental feature 'aaa'", "experimental feature 'no-url-literals' has been stabilized and renamed; use 'lint-url-literals = fatal' setting instead", "unknown experimental feature 'zzz'"]
          (featureSetWarnings (parseFeatures "zzz flakes no-url-literals aaa flakes")),
      runTest "a value turns on the features it names" $
        assertEqual "flakes" (True, False) (featureEnabled flakesFeature (parseFeatures " nix-command\tflakes "), featureEnabled flakesFeature (parseFeatures "nix-command")),
      runTest "an assignment replaces the features and an extra one adds to them, the warnings of both kept" $
        let replaced = replaceFeatures (parseFeatures "flakes bogus") (parseFeatures "nix-command")
            added = addFeatures (parseFeatures "nix-command") (parseFeatures "flakes")
         in assertEqual "replaced" (False, ["unknown experimental feature 'bogus'"]) (featureEnabled flakesFeature replaced, featureSetWarnings replaced)
              `andThen` assertEqual "added" True (featureEnabled flakesFeature added),
      runTest "nix.conf sets the features, extra- adds to them" $
        assertEqual
          "flakes"
          [Right True, Right False, Right True]
          ( map
              (fmap (featureEnabled flakesFeature . ncExperimentalFeatures) . resolveConfig . map (uncurry ConfigAssignment))
              [ [("experimental-features", "nix-command flakes")],
                [("experimental-features", "flakes"), ("experimental-features", "nix-command")],
                [("experimental-features", "nix-command"), ("extra-experimental-features", "flakes")]
              ]
          )
    ]

-- ---------------------------------------------------------------------------
-- The builtins
-- ---------------------------------------------------------------------------

-- | The policy with flakes on.
flakesPolicy :: EvalPolicy
flakesPolicy = unrestrictedPolicy {epExperimentalFeatures = parseFeatures "flakes"}

-- | Evaluate under the IO evaluator with flakes on, as the pure one
-- evaluates under the default policy whatever its builtins were made
-- under.
evalWithFlakes :: Text -> IO (Either Text NixValue)
evalWithFlakes = evalUnder flakesPolicy

-- | Evaluate under the IO evaluator with a policy.
evalUnder :: EvalPolicy -> Text -> IO (Either Text NixValue)
evalUnder policy source = do
  storeDir <- evalNixIOStoreDir
  st <- newEvalStateWith testLogger policy [] (testSessionStore storeDir) storeDir testBaseDir
  evalNixIOIn st testBaseDir source

-- | @builtins.parseFlakeRef@ and @builtins.flakeRefToString@.
testFlakeRefBuiltins :: IO [Bool]
testFlakeRefBuiltins = do
  putStrLn "fetch/flake-ref-builtins"
  sequence
    [ runTestM "parseFlakeRef gives a reference's attributes" $
        assertEqual "attrs" (Right (mkStr "{\"dir\":\"lib\",\"owner\":\"NixOS\",\"ref\":\"23.05\",\"repo\":\"nixpkgs\",\"type\":\"github\"}"))
          <$> evalWithFlakes "builtins.toJSON (builtins.parseFlakeRef \"github:NixOS/nixpkgs/23.05?dir=lib\")",
      runTestM "parseFlakeRef gives a count as an integer" $
        assertEqual "count" (Right (VInt 123)) <$> evalWithFlakes "(builtins.parseFlakeRef \"path:/foo?revCount=123\").revCount",
      runTestM "flakeRefToString writes a reference back" $
        assertEqual "string" (Right (mkStr "github:NixOS/nixpkgs/23.05?dir=lib"))
          <$> evalWithFlakes "builtins.flakeRefToString { dir = \"lib\"; owner = \"NixOS\"; ref = \"23.05\"; repo = \"nixpkgs\"; type = \"github\"; }",
      runTestM "flakeRefToString checks the set's attributes in its order" $
        assertEqual "refusal" (Left "flake reference attribute sets may only contain integers, Booleans, and strings, but attribute 'type' is a list")
          <$> evalWithFlakes "builtins.flakeRefToString { type = [ ]; zz = throw \"later\"; }",
      runTestM "flakeRefToString refuses a negative integer" $
        assertEqual "refusal" (Left "negative value given for flake ref attr revCount: -1")
          <$> evalWithFlakes "builtins.flakeRefToString { type = \"path\"; path = \"/a\"; revCount = -1; }",
      runTest "with no feature on, a GitHub reference is refused" $
        assertEvalError "parseFlakeRef" "builtins.parseFlakeRef \"github:NixOS/nixpkgs\"" "experimental Nix feature 'flakes' is disabled; add '--extra-experimental-features flakes' to enable it",
      runTest "both are builtins whatever the features, and getFlake is not listed" $
        assertEval "listed" "builtins.toJSON [ (builtins ? parseFlakeRef) (builtins ? flakeRefToString) (builtins ? getFlake) ]" (mkStr "[true,true,false]")
    ]

-- | What @builtins.fetchTree@ makes of its argument, up to the fetch: when
-- there is one, what it refuses, and what an input names one tree for good
-- by.
testFetchTreeArguments :: IO [Bool]
testFetchTreeArguments = do
  putStrLn "fetch/fetch-tree-arguments"
  let withFeatures names = unrestrictedPolicy {epExperimentalFeatures = parseFeatures names}
      refusals policy cases =
        traverse (evalUnder policy . ("builtins.fetchTree " <>) . fst) cases <&> \outcomes ->
          assertEqual "refusals" (map (Left . snd) cases) (map void outcomes)
      revision = T.replicate 40 "1"
      repository = "type = \"git\"; url = \"https://example.invalid/r\"; "
      zeroHash = "sha256-" <> T.replicate 43 "A" <> "="
      locked = lockedUnder TrustForgeArchives
      lockedUnder archives attrs = fst (runChecked (inputFromAttrs flakesOn (Map.fromList attrs) >>= inputLocked flakesOn {icForgeArchives = archives}))
      text name value = (name, AttrString value)
      forge scheme = [text "type" scheme, text "owner" "o", text "repo" "r"]
  sequence
    [ runTestM "fetchTree is there while fetch-tree is on, which flakes turns on, under both its names" $ do
        listed <- traverse (\names -> evalUnder (withFeatures names) "builtins ? fetchTree") ["", "nix-command", "fetch-tree", "flakes"]
        pure $
          assertEqual "listed" (map (Right . VBool) [False, False, True, True]) listed
            `andThen` assertEqual "global" [False, False, True, True] (map (Set.member "fetchTree" . rootScopeNames . withFeatures) ["", "nix-command", "fetch-tree", "flakes"]),
      runTestM "the argument is refused as upstream refuses it" $
        refusals
          flakesPolicy
          [ ("{ url = \"x\"; }", "argument 'type' is missing in call to 'fetchTree'"),
            ("{ type = 1; }", "expected a string but found an integer: 1"),
            ("{ " <> repository <> "name = \"x\"; }", "argument 'name' isn\8217t supported in call to 'fetchTree'"),
            ("{ " <> repository <> "revCount = -1; }", "negative value given for 'fetchTree' argument 'revCount': -1"),
            ("{ " <> repository <> "rev = [ ]; }", "argument 'rev' to 'fetchTree' is a list while a string, Boolean or integer is expected"),
            ("{ type = \"parity\"; url = \"x\"; }", "cannot show unsupported input '{\"type\":\"parity\",\"url\":\"x\"}'"),
            ("{ type = \"path\"; path = \"/a\"; __final = true; }", "input 'path:/a' is not allowed to use the '__final' attribute"),
            ("{ type = \"path\"; path = \"a\"; }", "cannot fetch input 'path:a' because it uses a relative path"),
            ("{ type = \"hg\"; url = \"https://example.invalid/r\"; }", "nova-nix does not fetch Mercurial repositories"),
            ("[ ]", "cannot coerce a list to a string: [ ]"),
            ("\"parity\"", "'parity' doesn't have a scheme"),
            ("\"parity:x\"", "input 'parity:x' is unsupported"),
            ("\"flake:absent\"", "cannot find flake 'flake:absent' in the flake registries")
          ],
      runTestM "a string, and a scheme flakes own, need flakes, and a Git input does not" $
        refusals
          (withFeatures "fetch-tree")
          [ ("\"path:/a\"", "passing a string argument to 'fetchTree' requires the 'flakes' experimental feature"),
            ("{ type = \"path\"; path = \"/a\"; }", "experimental Nix feature 'flakes' is disabled; add '--extra-experimental-features flakes' to enable it"),
            ("{ " <> repository <> "ref = 5; }", "input attribute 'ref' is not a string {\"ref\":5,\"shallow\":true,\"type\":\"git\",\"url\":\"https://example.invalid/r\"}")
          ],
      runTestM "a Git input's set is shallow unless it says otherwise, and its string is not" $
        refusals
          flakesPolicy {epRestrictEval = True}
          [ ("{ " <> repository <> "}", "access to URI 'git+https://example.invalid/r?shallow=1' is forbidden in restricted mode"),
            ("{ " <> repository <> "shallow = false; }", "access to URI 'git+https://example.invalid/r' is forbidden in restricted mode"),
            ("\"git+https://example.invalid/r\"", "access to URI 'git+https://example.invalid/r' is forbidden in restricted mode")
          ],
      runTestM "in pure mode an input that names no tree for good is refused, a flake ID among them" $
        refusals
          flakesPolicy {epPureEval = True}
          [ ("\"" <> input <> "\"", "in pure evaluation mode, 'fetchTree' doesn't fetch unlocked input '" <> input <> "'")
          | input <- ["path:/a", "https://example.invalid/r.tar.gz", "git+https://example.invalid/r?ref=main", "github:o/r", "github:o/r/main", "flake:nixpkgs"]
          ],
      runTest "an input names a tree for good by its scheme's rule" $
        assertEqual
          "locked"
          (map Right [True, False, True, False, True, False, True, False, True, False, False])
          ( map
              locked
              [ [text "type" "git", text "url" "https://h/r", text "rev" (TE.encodeUtf8 revision)],
                [text "type" "git", text "url" "https://h/r", text "rev" (BC.replicate 40 '0'), text "narHash" (TE.encodeUtf8 zeroHash)],
                text "rev" (TE.encodeUtf8 revision) : forge "github",
                text "ref" "main" : text "narHash" (TE.encodeUtf8 zeroHash) : forge "gitlab",
                [text "type" "path", text "path" "/a", text "narHash" (TE.encodeUtf8 zeroHash)],
                [text "type" "path", text "path" "/a", text "rev" (TE.encodeUtf8 revision)],
                [text "type" "tarball", text "url" "https://h/r.tar", text "narHash" ""],
                [text "type" "file", text "url" "https://h/r", text "rev" (TE.encodeUtf8 revision)],
                [text "type" "hg", text "url" "https://h/r", text "rev" (TE.encodeUtf8 revision)],
                forge "sourcehut",
                [text "type" "indirect", text "id" "nixpkgs", text "rev" (TE.encodeUtf8 revision)]
              ]
          ),
      runTest "a forge's revision needs its NAR hash too where the forge is not trusted, and a repository's does not" $
        assertEqual
          "locked"
          (map Right [False, False, True, True])
          ( map
              (lockedUnder CheckForgeArchives)
              [ text "rev" (TE.encodeUtf8 revision) : forge "github",
                text "narHash" (TE.encodeUtf8 zeroHash) : forge "github",
                text "rev" (TE.encodeUtf8 revision) : text "narHash" (TE.encodeUtf8 zeroHash) : forge "github",
                [text "type" "git", text "url" "https://h/r", text "rev" (TE.encodeUtf8 revision)]
              ]
          ),
      runTestM "in pure mode a forge's revision is refused where the forge is not trusted" $
        refusals
          flakesPolicy {epPureEval = True, epForgeArchives = CheckForgeArchives}
          [("\"github:o/r/" <> revision <> "\"", "in pure evaluation mode, 'fetchTree' doesn't fetch unlocked input 'github:o/r/" <> revision <> "'")]
    ]

-- ---------------------------------------------------------------------------
-- Flake registries
-- ---------------------------------------------------------------------------

-- | A registry document of version 2 with the given entries.
registryJson :: [ByteString] -> ByteString
registryJson entries = "{\"version\":2,\"flakes\":[" <> BS.intercalate "," entries <> "]}"

-- | An entry mapping the flake ID to the input the JSON attributes name.
mapsId :: ByteString -> ByteString -> ByteString
mapsId flakeId to = "{\"from\":{\"type\":\"indirect\",\"id\":\"" <> flakeId <> "\"},\"to\":" <> to <> "}"

-- | A registry's entries read from a document, its warnings dropped.
entriesOf :: ByteString -> [RegistryEntry]
entriesOf = fst . readRegistry flakesOn "r"

-- | The warnings reading a document gives, and how many entries it keeps.
readingOf :: ByteString -> ([Text], Int)
readingOf bytes = let (entries, warnings) = readRegistry flakesOn "r" bytes in (warnings, length entries)

-- | The flake a reference names once the registries the lookup may use are
-- consulted, as upstream shows it.
lookedUpIn :: RegistryUse -> Registries -> ByteString -> Either Text Text
lookedUpIn use registries ref = do
  flakeRef <- referenceTo ref
  resolved <- lookupInRegistries flakesOn use registries flakeRef
  T.pack . BC.unpack <$> fst (runChecked (flakeRefToString flakesOn resolved))

-- | 'lookedUpIn' every registry, the user's and the ones after it holding
-- the entries given.
lookedUp :: [[RegistryEntry]] -> ByteString -> Either Text Text
lookedUp = lookedUpIn AllRegistries . Map.fromList . zip [UserRegistry ..]

-- | The flake a string refers to.
referenceTo :: ByteString -> Either Text FlakeRef
referenceTo = fst . runChecked . parseFlakeRef flakesOn AllowFile

-- | The entry that maps one string's flake to another's.
mapping :: ByteString -> ByteString -> Either Text RegistryEntry
mapping from to = registryEntry <$> referenceTo from <*> referenceTo to

-- | A Git revision for the tests: forty hex digits.
someRev :: ByteString
someRev = "0123456789abcdef0123456789abcdef01234567"

-- | Flake registries read and consulted as upstream 2.36.0 reads and
-- consults them, each case's text taken from 2.36.0.
testFlakeRegistry :: IO [Bool]
testFlakeRegistry = do
  putStrLn "fetch/flake-registry"
  mapsToTarget <- quickCheckPasses . QC.forAll ((,) <$> genForgeAttrs <*> QC.elements ["", "?dir=sub"]) $ \(from, dir) ->
    let looked = do
          source <- fst (runChecked (flakeRefFromAttrs flakesOn from))
          target <- referenceTo ("path:/target" <> dir)
          resolved <- lookupInRegistries flakesOn AllRegistries (Map.singleton FlagRegistry [registryEntry source target]) source
          pure (resolved, if BS.null (flakeSubdir target) then target {flakeSubdir = flakeSubdir source} else target)
     in fmap (uncurry (==)) looked == Right True
  searchPathRefusal <- traverse searchPathFlake (sequenceA [mapping "probe" "path:flags", mapping "probe" "path:user"])
  let pathTo dir = "{\"type\":\"path\",\"path\":\"" <> dir <> "\"}"
      toA = registryJson [mapsId "foo" (pathTo "/a")]
      cannotParse reason = "cannot parse flake registry 'r': " <> reason
      cannotRead reason = "cannot read flake registry 'r': error: " <> reason
      typeRequired = cannotRead "'type' attribute to specify input scheme is required but not provided"
      entryTo to = "{\"from\":{\"type\":\"indirect\",\"id\":\"foo\"},\"to\":" <> to <> "}"
      viaFoo to = lookedUp [entriesOf (registryJson [entryTo to])]
  sequence
    [ runTest "a registry maps a flake ID to an input, the first registry holding it answering" $
        assertEqual
          "looked up"
          [Right "path:/a", Right "path:/c", Left "cannot find flake 'flake:nope' in the flake registries"]
          (map (lookedUp [entriesOf toA, entriesOf (registryJson [mapsId "foo" (pathTo "/b"), mapsId "bar" (pathTo "/c")])]) ["flake:foo", "flake:bar", "flake:nope"]),
      runTest "an entry maps an input with a ref its from lacks, which the replacement takes, and an exact one does not" $
        assertEqual
          "looked up"
          [Right "github:o/r/main", Right "path:/a", Left "cannot find flake 'flake:foo/main' in the flake registries"]
          [ lookedUp [entriesOf (registryJson [mapsId "foo" "{\"type\":\"indirect\",\"id\":\"bar\"}", mapsId "bar" "{\"type\":\"github\",\"owner\":\"o\",\"repo\":\"r\"}"])] "flake:foo/main",
            lookedUp [exact] "flake:foo",
            lookedUp [exact] "flake:foo/main"
          ],
      runTest "an entry whose from has a ref maps that ref alone" $
        let fromMain = entriesOf (registryJson ["{\"from\":{\"type\":\"indirect\",\"id\":\"foo\",\"ref\":\"main\"},\"to\":" <> pathTo "/a" <> "}"])
         in assertEqual
              "looked up"
              [Right "path:/a", Left "cannot find flake 'flake:foo' in the flake registries", Left "cannot find flake 'flake:foo/dev' in the flake registries"]
              (map (lookedUp [fromMain]) ["flake:foo/main", "flake:foo", "flake:foo/dev"]),
      runTest "a chain of entries is followed, and one that comes back is a cycle refused" $
        assertEqual
          "looked up"
          [Right "path:/z", Left "cycle detected in flake registry for 'flake:foo'"]
          [ lookedUp [entriesOf (registryJson [mapsId "foo" "{\"type\":\"indirect\",\"id\":\"bar\"}", mapsId "bar" (pathTo "/z")])] "flake:foo",
            lookedUp [entriesOf (registryJson [mapsId "foo" "{\"type\":\"indirect\",\"id\":\"foo\"}"])] "flake:foo"
          ],
      runTest "a direct input is looked up too, and one no entry maps is itself" $
        let direct = entriesOf (registryJson ["{\"from\":" <> pathTo "/a" <> ",\"to\":" <> pathTo "/b" <> "}"])
         in assertEqual "looked up" [Right "path:/b", Right "path:/q"] (map (lookedUp [direct]) ["path:/a", "path:/q"]),
      runTest "every registry is consulted in order, or the flags' and the global one alone, or none, which refuses an indirect reference alone" $
        assertEqual
          "looked up"
          ( Right
              [ [Right "path:/flags", Right "path:/user", Right "path:/system", Right "path:/global"],
                [Right "path:/flags", Right "path:/global", cannotFind "system", Right "path:/global"],
                [Right "path:/direct", refusedLookup "all", refusedLookup "user", refusedLookup "system"]
              ]
          )
          ( do
              flags <- sequenceA [mapping "all" "path:/flags"]
              user <- sequenceA [mapping "all" "path:/wrong", mapping "user" "path:/user"]
              system <- sequenceA [mapping "user" "path:/wrong", mapping "system" "path:/system"]
              global <- sequenceA [mapping "user" "path:/global", mapping "global" "path:/global"]
              let registries = Map.fromList [(GlobalRegistry, global), (SystemRegistry, system), (UserRegistry, user), (FlagRegistry, flags)]
              pure
                [ map (lookedUpIn AllRegistries registries) ["all", "user", "system", "global"],
                  map (lookedUpIn FlagsAndGlobal registries) ["all", "user", "system", "global"],
                  map (lookedUpIn NoRegistries registries) ["path:/direct", "all", "user", "system"]
                ]
          ),
      runTest "a reference's directory is the last replacing entry's, and its own where that names none" $
        assertEqual
          "looked up"
          (Right [Right "github:o/r/main?dir=lib", Right "path:/b?dir=own", Right "path:/c", Right "path:/q?dir=own"])
          ( do
              entries <- sequenceA [mapping "foo" "github:o/r?dir=lib", mapping "path:/a" "path:/b", mapping "through" "flake:indirect?dir=lost", mapping "indirect" "path:/c"]
              pure (map (lookedUp [entries]) ["foo/main", "path:/a?dir=own", "through", "path:/q?dir=own"])
          ),
      runTest "the entry of two references maps the first to the second, which keeps the first's directory where it names none" mapsToTarget,
      runTest "a search path entry's flake is looked up among the flags' entries before the user's" $
        assertEqual
          "refusal"
          (Right (Left "cannot fetch input 'path:flags' because it uses a relative path"))
          searchPathRefusal,
      runTest "a document's version is read as nlohmann reads json.value(\"version\", 0) into a C int, and must be 2" $
        assertEqual
          "read"
          [ ([cannotRead "flake registry 'r' has unsupported version 3"], 0),
            ([cannotRead "flake registry 'r' has unsupported version 1"], 0),
            ([cannotRead "flake registry 'r' has unsupported version 0"], 0),
            ([], 1),
            ([cannotParse "[json.exception.type_error.302] type must be number, but is string"], 0),
            ([cannotParse "[json.exception.type_error.302] type must be number, but is null"], 0),
            ([cannotParse "[json.exception.type_error.306] cannot use value() with array"], 0),
            ([cannotParse "[json.exception.type_error.306] cannot use value() with string"], 0),
            ([], 1),
            ([], 1),
            ([cannotRead "flake registry 'r' has unsupported version -2147483646"], 0),
            ([cannotRead "flake registry 'r' has unsupported version 0"], 0)
          ]
          ( map
              readingOf
              [ "{\"version\":3}",
                "{\"version\":true}",
                "{}",
                "{\"version\":2.7,\"flakes\":[" <> mapsId "foo" (pathTo "/a") <> "]}",
                "{\"version\":\"2\"}",
                "{\"version\":null}",
                "[]",
                "\"x\"",
                "{\"version\":4294967298,\"flakes\":[" <> mapsId "foo" (pathTo "/a") <> "]}",
                "{\"version\":-4294967294,\"flakes\":[" <> mapsId "foo" (pathTo "/a") <> "]}",
                "{\"version\":2147483650}",
                "{\"version\":-0.5}"
              ]
          ),
      runTest "a document's flakes are an array's elements, an object's values, none when missing or null, and any other value one entry" $
        assertEqual
          "read"
          [([], 0), ([], 0), ([], 1), ([cannotParse "[json.exception.type_error.305] cannot use operator[] with a string argument with string"], 0)]
          (map readingOf ["{\"version\":2}", "{\"version\":2,\"flakes\":null}", "{\"version\":2,\"flakes\":{\"a\":" <> mapsId "foo" (pathTo "/a") <> "}}", "{\"version\":2,\"flakes\":\"s\"}"]),
      runTest "an entry that is refused ends the reading, and the entries before it are kept" $
        assertEqual
          "read"
          [([typeRequired], 1), ([typeRequired], 0), ([typeRequired], 0), ([cannotRead "unsupported input attribute type in lock file"], 1)]
          ( map
              readingOf
              [ registryJson [mapsId "foo" (pathTo "/a"), "null", mapsId "bar" (pathTo "/b")],
                registryJson ["{\"from\":\"foo\",\"to\":" <> pathTo "/a" <> "}"],
                registryJson ["{\"from\":[\"a\"],\"to\":" <> pathTo "/a" <> "}"],
                registryJson [mapsId "foo" (pathTo "/a"), "{\"from\":{\"type\":\"indirect\",\"id\":\"bar\",\"x\":[1]},\"to\":{}}"]
              ]
          ),
      runTest "an entry's to is read first, then from's input, then to's, then exact, which must be a Boolean" $
        assertEqual
          "read"
          [ [cannotRead "unsupported input attribute type in lock file"],
            [typeRequired],
            [cannotRead "input attribute 'type' is not a string {\"type\":5}"],
            [cannotParse "[json.exception.type_error.302] type must be boolean, but is string"],
            [cannotParse "[json.exception.type_error.302] type must be boolean, but is null"]
          ]
          ( map
              (fst . readingOf . registryJson . pure)
              [ "{\"to\":{\"x\":null},\"from\":{\"nope\":1}}",
                "{\"to\":{\"type\":5},\"from\":{\"nope\":1}}",
                "{\"to\":{\"type\":5},\"from\":{\"type\":\"indirect\",\"id\":\"foo\"}}",
                "{\"from\":{\"type\":\"indirect\",\"id\":\"foo\"},\"to\":" <> pathTo "/a" <> ",\"exact\":\"yes\"}",
                "{\"from\":{\"type\":\"indirect\",\"id\":\"foo\"},\"to\":" <> pathTo "/a" <> ",\"exact\":null}"
              ]
          ),
      runTest "a number attribute is read as an unsigned integer, a fraction truncated" $
        assertEqual
          "attributes"
          [Just (AttrInt 1), Just (AttrInt maxBound)]
          [ Map.lookup "revCount" . inputAttrs . reTo =<< listToMaybe (entriesOf (registryJson [mapsId "foo" "{\"type\":\"path\",\"path\":\"/a\",\"revCount\":1.5}"])),
            Map.lookup "revCount" . inputAttrs . reTo =<< listToMaybe (entriesOf (registryJson [mapsId "foo" "{\"type\":\"path\",\"path\":\"/a\",\"revCount\":-1}"]))
          ],
      runTest "to's dir is set aside from the input, and one that is no string fails the lookup" $
        let withDir dir = entriesOf (registryJson [mapsId "foo" ("{\"type\":\"path\",\"path\":\"/a\",\"dir\":" <> dir <> "}")])
         in assertEqual
              "dir"
              ([Map.fromList [("dir", AttrString "sub")]], Right "path:/a?dir=sub", Left "input attribute 'dir' is not a string {\"dir\":5}")
              (map reExtraAttrs (withDir "\"sub\""), lookedUp [withDir "\"sub\""] "flake:foo", lookedUp [withDir "5"] "flake:foo"),
      runTest "a ref and a rev are set on the replacement as its scheme sets them" $
        assertEqual
          "overrides"
          [ Left ("Git input 'git+file:///r?rev=" <> revText <> "' has a commit hash but no branch/tag name"),
            Right ("git+file:///r?ref=main&rev=" <> revText),
            Left ("cannot apply both a commit hash (" <> revText <> ") and a branch/tag name ('main') to input 'github:o/r'"),
            Right ("github:o/r/" <> revText),
            Right "gitlab:o/r/main",
            Right ("hg+https://example.org/r?ref=main&rev=" <> revText),
            Left "don't know how to set branch/tag name of input 'file:///t.tar.gz' to 'main'",
            Left ("don't know how to set revision of input 'file:///x.txt' to '" <> revText <> "'"),
            Left "don't know how to set branch/tag name of input 'path:/a' to 'main'"
          ]
          [ viaFoo "{\"type\":\"git\",\"url\":\"file:///r\"}" ("flake:foo/" <> someRev),
            viaFoo "{\"type\":\"git\",\"url\":\"file:///r\"}" ("flake:foo/main/" <> someRev),
            viaFoo "{\"type\":\"github\",\"owner\":\"o\",\"repo\":\"r\"}" ("flake:foo/main/" <> someRev),
            viaFoo "{\"type\":\"github\",\"owner\":\"o\",\"repo\":\"r\",\"ref\":\"x\"}" ("flake:foo/" <> someRev),
            viaFoo ("{\"type\":\"gitlab\",\"owner\":\"o\",\"repo\":\"r\",\"rev\":\"" <> someRev <> "\"}") "flake:foo/main",
            viaFoo "{\"type\":\"hg\",\"url\":\"https://example.org/r\"}" ("flake:foo/main/" <> someRev),
            viaFoo "{\"type\":\"tarball\",\"url\":\"file:///t.tar.gz\"}" "flake:foo/main",
            viaFoo "{\"type\":\"file\",\"url\":\"file:///x.txt\"}" ("flake:foo/" <> someRev),
            viaFoo (pathTo "/a") "flake:foo/main"
          ],
      runTest "an input of a scheme nova-nix does not know cannot be shown, as upstream refuses to show it" $
        assertEqual
          "shown"
          (Left "cannot show unsupported input '{\"type\":\"nosuch\"}'")
          (showInput featuresOff (Input Nothing (Map.fromList [("type", AttrString "nosuch")]))),
      runTest "the global registry is none, a file at an absolute path, or a URL, as each platform's rules root a path" $
        let file = fmap RegistryFile . hostPathFromBytes
         in assertEqual
              "sources"
              ( [Nothing, file "/r.json", Just (RegistryUrl "https://example.org/r.json"), Just (RegistryUrl "r.json"), Just (RegistryUrl "C:\\r.json")],
                [file "/r.json", file "\\r.json", file "C:\\r.json", file "C:/r.json", Just (RegistryUrl "C:r.json"), Just (RegistryUrl "https://example.org/r.json")]
              )
              ( map (globalRegistrySource PosixPaths) ["", "/r.json", "https://example.org/r.json", "r.json", "C:\\r.json"],
                map (globalRegistrySource WindowsPaths) ["/r.json", "\\r.json", "C:\\r.json", "C:/r.json", "C:r.json", "https://example.org/r.json"]
              ),
      runTest "a search path entry's file URL names a file, and a flake reference's a tarball" $
        assertEqual
          "types"
          (Right [AttrString "file", AttrString "tarball"])
          (traverse (\tree -> fst (runChecked (parseFlakeRef flakesOn tree "file:///x.txt"))) [AllowFile, RequireTree] >>= traverse (maybe (Left "no type") Right . Map.lookup "type" . inputAttrs . flakeInput))
    ]
  where
    cannotFind flakeId = Left ("cannot find flake 'flake:" <> flakeId <> "' in the flake registries")
    refusedLookup flakeId = Left ("'flake:" <> flakeId <> "' is an indirect flake reference, but registry lookups are not allowed")
    -- What a search path entry that names the flake probe is found as, or
    -- refused, the flags holding the first entry and the user's registry the
    -- rest.
    searchPathFlake entries = do
      storeDir <- evalNixIOStoreDir
      let sources = Map.fromList (zip [FlagRegistry, UserRegistry] (map (RegistryEntries . pure) entries))
      withEvalSession (SessionSettings flakesPolicy (pure []) Nothing sources storeDir testBaseDir RegionsCollect (testSessionStore storeDir) testLogger) $ \st ->
        evalNixIOIn st testBaseDir "builtins.findFile [ { path = \"flake:probe\"; } ] \"foo\""
    exact = entriesOf (registryJson ["{\"from\":{\"type\":\"indirect\",\"id\":\"foo\"},\"to\":{\"type\":\"path\",\"path\":\"/a\"},\"exact\":true}"])
    revText = T.pack (BC.unpack someRev)
