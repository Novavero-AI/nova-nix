-- | What the commands say of a flake that was fetched and locked, held to
-- what upstream printed of the same flakes.
module Test.FlakeMetadata
  ( testFlakeMetadata,
    testFlakeFingerprints,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import Data.Char (isControl)
import Data.Functor.Identity (Identity (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (TimeZone, hoursToTimeZone, utc)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Nix.Eval.Policy (ForgeArchives (..), PathRules (..))
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Fetch.Attrs (AttrValue (..), Attrs)
import Nix.Fetch.Input (FetchedInput (..), Input (..), InputContext (..), Scheme (..), TreeRequirement (..))
import Nix.Fetch.Url (Checked, runChecked)
import Nix.Fetch.WorkTree (WorkTreeChanges (..))
import Nix.Flake.Lock (DirtyLocks (..), LockedNode (..), NodeInput (..), readLockFile, unfoldLockFile)
import Nix.Flake.Metadata (Fingerprint (..), FlakeMetadata (..), flakeFingerprint, lastModifiedTime, metadataJson, metadataLines)
import Nix.Flake.Ref (FlakeRef (..), parseFlakeRef)
import Nix.Hash (bytesToHexText, parseNarHash, rawHashWithAlgo, sha256Hex)
import Nix.Json (Json (..), parseJsonBytes, renderIndentedJson, renderJson)
import Nix.Logger (EscapeFilter (..), ansiBold, ansiNormal, filterLogLine)
import qualified NovaCache.NAR as NAR
import Test.Harness (TestResult (..), andThen, assertEqual, assertRight, quickCheckPasses, runTest, runTestM)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- The flakes
-- ---------------------------------------------------------------------------

-- | A context with flakes on, under POSIX paths.
flakesOn :: InputContext
flakesOn = InputContext (parseFeatures "flakes") PosixPaths TrustForgeArchives

-- | What a step gives, where it gives no warning.
quietly :: Checked a -> Either Text a
quietly step = case runChecked step of
  (outcome, []) -> outcome
  (_, warnings) -> Left ("warned: " <> T.intercalate "; " warnings)

-- | A flake that was fetched: the description it has, the reference it was
-- given by, the attributes its fetch found out, the NAR hash and the store
-- path of its tree, and its lock file.
fetched :: Maybe ByteString -> ByteString -> [(Text, AttrValue)] -> Text -> Text -> ByteString -> Either Text FlakeMetadata
fetched description url found narHash path lock = do
  ref <- quietly (parseFlakeRef flakesOn RequireTree url)
  digest <- either (const (Left ("no NAR hash: " <> narHash))) Right (parseNarHash narHash)
  locks <- quietly (readLockFile flakesOn "flake.lock" lock)
  let tree = FetchedInput path digest (with (Map.fromList found) (flakeInput ref)) Nothing
  pure (FlakeMetadata description ref ref tree locks)

-- | An input with more attributes.
with :: Attrs -> Input -> Input
with attrs input = input {inputAttrs = Map.union attrs (inputAttrs input)}

modified :: (Text, AttrValue)
modified = ("lastModified", AttrInt 1700000000)

leafFlake, deepFlake, mixedFlake, gitFlake, changedFlake, tarballFlake, forgeFlake :: Either Text FlakeMetadata
leafFlake =
  fetched
    (Just "a leaf")
    "path:/private/tmp/flake-cases/flakes/leaf"
    [modified]
    "sha256-VbP1mHisstLlv8Pc9lIyruZXn2XJioN3K82TBa+JtDo="
    "/nix/store/amljg55r7k2il8zz0bc2wqn9r7w6jcaq-source"
    noLocks
deepFlake =
  fetched
    Nothing
    "path:/private/tmp/flake-cases/flakes/deep"
    [modified]
    "sha256-Zr/1X5fbLtB4F4pDSF588wPAv+Ydpjt3vRpcSfb/3XA="
    "/nix/store/8svvldqflqm91hm0hnzz7ckr87aihvya-source"
    deepLocks
mixedFlake =
  fetched
    Nothing
    "path:/private/tmp/flake-cases/flakes/mixed"
    [modified]
    "sha256-wc78SwHxlgzgLgcNx/y3W/Gpg3gu9KqRERTlmb6vZbk="
    "/nix/store/z7xx3x55mq0gmpk9kgbg4haij58w0z8r-source"
    mixedLocks
gitFlake =
  fetched
    Nothing
    "git+file:///private/tmp/flake-cases/git-flake"
    [modified, ("ref", AttrString "refs/heads/main"), ("rev", AttrString gitCommit), ("revCount", AttrInt 1)]
    "sha256-duOrKWti+RwVldGuNyqsePEvu86x3iiwyTpsoKkeFwI="
    "/nix/store/h31l3nc1wr5wh1n35xz51jyxmip8hlhl-source"
    overLeafLocks
changedFlake =
  fetched
    Nothing
    "git+file:///private/tmp/flake-cases/git-changed"
    [modified, ("dirtyRev", AttrString (gitCommit <> "-dirty")), ("dirtyShortRev", AttrString "32c5187-dirty")]
    "sha256-JyREQI4euzskiWutqOEClax9Ap/2dXgbG/E+lhtsnu0="
    "/nix/store/6gb1dl1yv220dfnpbd84wkahzrzfzwm4-source"
    overLeafLocks
tarballFlake =
  fetched
    Nothing
    "file:///private/tmp/flake-cases/a.tar"
    [modified]
    "sha256-duOrKWti+RwVldGuNyqsePEvu86x3iiwyTpsoKkeFwI="
    "/nix/store/h31l3nc1wr5wh1n35xz51jyxmip8hlhl-source"
    overLeafLocks
forgeFlake =
  fetched
    (Just "Externally extensible flake systems")
    "github:nix-systems/default/da67096a3b9bf56a91d16901293e51ba5b49a27e"
    [("lastModified", AttrInt 1681028828)]
    "sha256-Vy1rq5AaRuLzOxct8nz4T6wlgyUR7zLU309k9mBC768="
    "/nix/store/yj1wxm9hh8610iyzqnz75kvs6xl8j3my-source"
    noLocks

-- | A flake no fetch here gives, whose revisions its fetch has to count.
mercurialFlake :: Either Text FlakeMetadata
mercurialFlake = fetched Nothing ("hg+file:///r?rev=" <> gitCommit) [("revCount", AttrInt 7)] "sha256-duOrKWti+RwVldGuNyqsePEvu86x3iiwyTpsoKkeFwI=" "/nix/store/h31l3nc1wr5wh1n35xz51jyxmip8hlhl-source" noLocks

gitCommit :: ByteString
gitCommit = "32c5187b54e75c173e7486f1f27e460f54254ba3"

-- | What was added to the work tree of 'changedFlake'.
addedFile :: WorkTreeChanges
addedFile = WorkTreeChanges (Map.singleton ["x"] (NAR.NarRegular False "x\n")) Set.empty

-- | Lock files, as the JSON upstream printed has them.
noLocks, deepLocks, mixedLocks, overLeafLocks :: ByteString
noLocks = "{\"nodes\":{\"root\":{}},\"root\":\"root\",\"version\":7}"
deepLocks = "{\"nodes\":{\"a\":{\"inputs\":{\"leaf\":\"leaf\"}," <> aReferences <> "},\"leaf\":{" <> leafReferences <> "},\"root\":{\"inputs\":{\"a\":\"a\"}}},\"root\":\"root\",\"version\":7}"
mixedLocks = "{\"nodes\":{\"a\":{\"inputs\":{\"leaf\":[\"leaf\"]}," <> aReferences <> "},\"leaf\":{" <> leafReferences <> "},\"root\":{\"inputs\":{\"a\":\"a\",\"leaf\":\"leaf\"}}},\"root\":\"root\",\"version\":7}"
overLeafLocks = "{\"nodes\":{\"leaf\":{" <> leafReferences <> "},\"root\":{\"inputs\":{\"leaf\":\"leaf\"}}},\"root\":\"root\",\"version\":7}"

aReferences, leafReferences :: ByteString
aReferences = "\"locked\":{\"lastModified\":1700000000,\"narHash\":\"sha256-duOrKWti+RwVldGuNyqsePEvu86x3iiwyTpsoKkeFwI=\",\"path\":\"/private/tmp/flake-cases/flakes/a\",\"type\":\"path\"},\"original\":{\"path\":\"/private/tmp/flake-cases/flakes/a\",\"type\":\"path\"}"
leafReferences = "\"locked\":{\"lastModified\":1700000000,\"narHash\":\"sha256-VbP1mHisstLlv8Pc9lIyruZXn2XJioN3K82TBa+JtDo=\",\"path\":\"/private/tmp/flake-cases/flakes/leaf\",\"type\":\"path\"},\"original\":{\"path\":\"/private/tmp/flake-cases/flakes/leaf\",\"type\":\"path\"}"

-- ---------------------------------------------------------------------------
-- What is said of them
-- ---------------------------------------------------------------------------

-- | A flake's fingerprint, given what changed in its work tree.
fingerprintOf :: Maybe WorkTreeChanges -> FlakeMetadata -> Either Text (Maybe Fingerprint)
fingerprintOf changes = quietly . flakeFingerprint flakesOn RefuseDirtyLocks changes

-- | The lines of a flake in a time zone, as they are where styles are not
-- shown.
plainLines :: TimeZone -> Either Text FlakeMetadata -> Either Text [Text]
plainLines zone flake = map plain <$> (flake >>= styledLines zone)
  where
    plain = TE.decodeUtf8Lenient . filterLogLine DropEscapes . TE.encodeUtf8

styledLines :: TimeZone -> FlakeMetadata -> Either Text [Text]
styledLines zone flake = fingerprintOf Nothing flake >>= \fingerprint -> quietly (metadataLines flakesOn zone fingerprint flake)

-- | The JSON of a flake, given what changed in its work tree.
json :: Maybe WorkTreeChanges -> Either Text FlakeMetadata -> Either Text ByteString
json changes flake = do
  known <- flake
  fingerprint <- fingerprintOf changes known
  renderJson <$> quietly (metadataJson flakesOn fingerprint known)

-- | That a flake is told of as expected.
says :: (Eq a, Show a) => Either Text a -> a -> TestResult
says told expected = assertRight "told" told (assertEqual "told" expected)

-- | An object of members that are written already.
object :: [ByteString] -> ByteString
object members = "{" <> BC.intercalate "," members <> "}"

-- | What upstream printed of some of the flakes.
leafJson, gitJson, changedJson, tarballJson, forgeJson :: ByteString
leafJson =
  object
    [ "\"description\":\"a leaf\"",
      "\"fingerprint\":\"9761ecc57f5f75d95d4d19ebb5ec7e1b49a42975d57466f5ff06905aceeda095\"",
      "\"lastModified\":1700000000",
      "\"locked\":{\"__final\":true,\"lastModified\":1700000000,\"narHash\":\"sha256-VbP1mHisstLlv8Pc9lIyruZXn2XJioN3K82TBa+JtDo=\",\"path\":\"/private/tmp/flake-cases/flakes/leaf\",\"type\":\"path\"}",
      "\"locks\":" <> noLocks,
      "\"original\":{\"path\":\"/private/tmp/flake-cases/flakes/leaf\",\"type\":\"path\"}",
      "\"originalUrl\":\"path:/private/tmp/flake-cases/flakes/leaf\"",
      "\"path\":\"/nix/store/amljg55r7k2il8zz0bc2wqn9r7w6jcaq-source\"",
      "\"resolved\":{\"path\":\"/private/tmp/flake-cases/flakes/leaf\",\"type\":\"path\"}",
      "\"resolvedUrl\":\"path:/private/tmp/flake-cases/flakes/leaf\"",
      "\"url\":\"path:/private/tmp/flake-cases/flakes/leaf?lastModified=1700000000&narHash=sha256-VbP1mHisstLlv8Pc9lIyruZXn2XJioN3K82TBa%2BJtDo%3D\""
    ]
gitJson =
  object
    [ "\"fingerprint\":\"af782a69612875c661d68f6917ef4c4fd7e7c92008b660a0ede5a51654579e87\"",
      "\"lastModified\":1700000000",
      "\"locked\":{\"__final\":true,\"lastModified\":1700000000,\"narHash\":\"sha256-duOrKWti+RwVldGuNyqsePEvu86x3iiwyTpsoKkeFwI=\",\"ref\":\"refs/heads/main\",\"rev\":\"32c5187b54e75c173e7486f1f27e460f54254ba3\",\"revCount\":1,\"type\":\"git\",\"url\":\"file:///private/tmp/flake-cases/git-flake\"}",
      "\"locks\":" <> overLeafLocks,
      "\"original\":{\"type\":\"git\",\"url\":\"file:///private/tmp/flake-cases/git-flake\"}",
      "\"originalUrl\":\"git+file:///private/tmp/flake-cases/git-flake\"",
      "\"path\":\"/nix/store/h31l3nc1wr5wh1n35xz51jyxmip8hlhl-source\"",
      "\"resolved\":{\"type\":\"git\",\"url\":\"file:///private/tmp/flake-cases/git-flake\"}",
      "\"resolvedUrl\":\"git+file:///private/tmp/flake-cases/git-flake\"",
      "\"revCount\":1",
      "\"revision\":\"32c5187b54e75c173e7486f1f27e460f54254ba3\"",
      "\"url\":\"git+file:///private/tmp/flake-cases/git-flake?ref=refs/heads/main&rev=32c5187b54e75c173e7486f1f27e460f54254ba3\""
    ]
changedJson =
  object
    [ "\"dirtyRevision\":\"32c5187b54e75c173e7486f1f27e460f54254ba3-dirty\"",
      "\"fingerprint\":\"3de9d1daf23f987e4be19956868d1f871e9b59c368ff785e8dd64ded8282a9b4\"",
      "\"lastModified\":1700000000",
      "\"locked\":{\"__final\":true,\"dirtyRev\":\"32c5187b54e75c173e7486f1f27e460f54254ba3-dirty\",\"dirtyShortRev\":\"32c5187-dirty\",\"lastModified\":1700000000,\"narHash\":\"sha256-JyREQI4euzskiWutqOEClax9Ap/2dXgbG/E+lhtsnu0=\",\"type\":\"git\",\"url\":\"file:///private/tmp/flake-cases/git-changed\"}",
      "\"locks\":" <> overLeafLocks,
      "\"original\":{\"type\":\"git\",\"url\":\"file:///private/tmp/flake-cases/git-changed\"}",
      "\"originalUrl\":\"git+file:///private/tmp/flake-cases/git-changed\"",
      "\"path\":\"/nix/store/6gb1dl1yv220dfnpbd84wkahzrzfzwm4-source\"",
      "\"resolved\":{\"type\":\"git\",\"url\":\"file:///private/tmp/flake-cases/git-changed\"}",
      "\"resolvedUrl\":\"git+file:///private/tmp/flake-cases/git-changed\"",
      "\"url\":\"git+file:///private/tmp/flake-cases/git-changed\""
    ]
tarballJson =
  object
    [ "\"fingerprint\":\"853cad0fd75e792ffa772e2ba6db08f3fa67e5443abd5486c1ac7cdf28f1c85e\"",
      "\"lastModified\":1700000000",
      "\"locked\":{\"__final\":true,\"lastModified\":1700000000,\"narHash\":\"sha256-duOrKWti+RwVldGuNyqsePEvu86x3iiwyTpsoKkeFwI=\",\"type\":\"tarball\",\"url\":\"file:///private/tmp/flake-cases/a.tar\"}",
      "\"locks\":" <> overLeafLocks,
      "\"original\":{\"type\":\"tarball\",\"url\":\"file:///private/tmp/flake-cases/a.tar\"}",
      "\"originalUrl\":\"file:///private/tmp/flake-cases/a.tar\"",
      "\"path\":\"/nix/store/h31l3nc1wr5wh1n35xz51jyxmip8hlhl-source\"",
      "\"resolved\":{\"type\":\"tarball\",\"url\":\"file:///private/tmp/flake-cases/a.tar\"}",
      "\"resolvedUrl\":\"file:///private/tmp/flake-cases/a.tar\"",
      "\"url\":\"file:///private/tmp/flake-cases/a.tar?narHash=sha256-duOrKWti%2BRwVldGuNyqsePEvu86x3iiwyTpsoKkeFwI%3D\""
    ]
forgeJson =
  object
    [ "\"description\":\"Externally extensible flake systems\"",
      "\"fingerprint\":\"a0e1a9364018129cf15682025d357d0aae00edf286697ebc0a0a1098ad6dcb15\"",
      "\"lastModified\":1681028828",
      "\"locked\":{\"__final\":true,\"lastModified\":1681028828,\"narHash\":\"sha256-Vy1rq5AaRuLzOxct8nz4T6wlgyUR7zLU309k9mBC768=\",\"owner\":\"nix-systems\",\"repo\":\"default\",\"rev\":\"da67096a3b9bf56a91d16901293e51ba5b49a27e\",\"type\":\"github\"}",
      "\"locks\":" <> noLocks,
      "\"original\":{\"owner\":\"nix-systems\",\"repo\":\"default\",\"rev\":\"da67096a3b9bf56a91d16901293e51ba5b49a27e\",\"type\":\"github\"}",
      "\"originalUrl\":\"github:nix-systems/default/da67096a3b9bf56a91d16901293e51ba5b49a27e\"",
      "\"path\":\"/nix/store/yj1wxm9hh8610iyzqnz75kvs6xl8j3my-source\"",
      "\"resolved\":{\"owner\":\"nix-systems\",\"repo\":\"default\",\"rev\":\"da67096a3b9bf56a91d16901293e51ba5b49a27e\",\"type\":\"github\"}",
      "\"resolvedUrl\":\"github:nix-systems/default/da67096a3b9bf56a91d16901293e51ba5b49a27e\"",
      "\"revision\":\"da67096a3b9bf56a91d16901293e51ba5b49a27e\"",
      "\"url\":\"github:nix-systems/default/da67096a3b9bf56a91d16901293e51ba5b49a27e?narHash=sha256-Vy1rq5AaRuLzOxct8nz4T6wlgyUR7zLU309k9mBC768%3D\""
    ]

-- | The lines of the inputs of the flakes.
aLine, leafLine :: Text
aLine = "a: path:/private/tmp/flake-cases/flakes/a?lastModified=1700000000&narHash=sha256-duOrKWti%2BRwVldGuNyqsePEvu86x3iiwyTpsoKkeFwI%3D (2023-11-14 22:13:20)"
leafLine = "leaf: path:/private/tmp/flake-cases/flakes/leaf?lastModified=1700000000&narHash=sha256-VbP1mHisstLlv8Pc9lIyruZXn2XJioN3K82TBa%2BJtDo%3D (2023-11-14 22:13:20)"

-- | A lock file whose root has two inputs that lead to one node, which leads
-- to a leaf and back to itself.
sharedLocks :: ByteString
sharedLocks = "{\"nodes\":{\"x\":{\"inputs\":{\"back\":\"x\",\"leaf\":\"leaf\"}," <> aReferences <> "},\"leaf\":{" <> leafReferences <> "},\"root\":{\"inputs\":{\"a\":\"x\",\"b\":\"x\"}}},\"root\":\"root\",\"version\":7}"

-- | A lock file with one input, of the name given.
namedLocks :: Text -> ByteString
namedLocks name = "{\"nodes\":{\"n\":{" <> leafReferences <> "},\"root\":{\"inputs\":{" <> renderJson (JsonString name) <> ":\"n\"}}},\"root\":\"root\",\"version\":7}"

testFlakeMetadata :: IO [Bool]
testFlakeMetadata = do
  putStrLn "flake metadata"
  sequence
    [ runTest "the lines of a flake end in the tree of its inputs" $
        plainLines utc deepFlake
          `says` [ "Resolved URL:  path:/private/tmp/flake-cases/flakes/deep",
                   "Locked URL:    path:/private/tmp/flake-cases/flakes/deep?lastModified=1700000000&narHash=sha256-Zr/1X5fbLtB4F4pDSF588wPAv%2BYdpjt3vRpcSfb/3XA%3D",
                   "Path:          /nix/store/8svvldqflqm91hm0hnzz7ckr87aihvya-source",
                   "Last modified: 2023-11-14 22:13:20",
                   "Fingerprint:   90f7c0fbcceb6626186394180da37d3dc695683158d2ebfadba4044d9d502c99",
                   "Inputs:",
                   "\x2514\x2500\x2500\x2500" <> aLine,
                   "    \x2514\x2500\x2500\x2500" <> leafLine
                 ],
      runTest "the lines of a Git flake have its revision" $
        plainLines utc gitFlake
          `says` [ "Resolved URL:  git+file:///private/tmp/flake-cases/git-flake",
                   "Locked URL:    git+file:///private/tmp/flake-cases/git-flake?ref=refs/heads/main&rev=32c5187b54e75c173e7486f1f27e460f54254ba3",
                   "Path:          /nix/store/h31l3nc1wr5wh1n35xz51jyxmip8hlhl-source",
                   "Revision:      32c5187b54e75c173e7486f1f27e460f54254ba3",
                   "Revisions:     1",
                   "Last modified: 2023-11-14 22:13:20",
                   "Fingerprint:   af782a69612875c661d68f6917ef4c4fd7e7c92008b660a0ede5a51654579e87",
                   "Inputs:",
                   "\x2514\x2500\x2500\x2500" <> leafLine
                 ],
      runTest "an input that follows another is shown by the path it follows" $
        (drop 5 <$> plainLines utc mixedFlake)
          `says` [ "Inputs:",
                   "\x251C\x2500\x2500\x2500" <> aLine,
                   "\x2502   \x2514\x2500\x2500\x2500leaf follows input 'leaf'",
                   "\x2514\x2500\x2500\x2500" <> leafLine
                 ],
      runTest "a flake with a description and no inputs has a line for the one and none for the other" $
        plainLines utc leafFlake
          `says` [ "Resolved URL:  path:/private/tmp/flake-cases/flakes/leaf",
                   "Locked URL:    path:/private/tmp/flake-cases/flakes/leaf?lastModified=1700000000&narHash=sha256-VbP1mHisstLlv8Pc9lIyruZXn2XJioN3K82TBa%2BJtDo%3D",
                   "Description:   a leaf",
                   "Path:          /nix/store/amljg55r7k2il8zz0bc2wqn9r7w6jcaq-source",
                   "Last modified: 2023-11-14 22:13:20",
                   "Fingerprint:   9761ecc57f5f75d95d4d19ebb5ec7e1b49a42975d57466f5ff06905aceeda095"
                 ],
      runTest "a dirty work tree has the revision it is of, marked, and no locked URL" $
        (take 4 <$> plainLines utc changedFlake)
          `says` [ "Resolved URL:  git+file:///private/tmp/flake-cases/git-changed",
                   "Path:          /nix/store/6gb1dl1yv220dfnpbd84wkahzrzfzwm4-source",
                   "Revision:      32c5187b54e75c173e7486f1f27e460f54254ba3-dirty",
                   "Last modified: 2023-11-14 22:13:20"
                 ],
      runTest "a flake's own time is shown in the zone given, and its inputs' in UTC" $
        (filter (\line -> any (`T.isInfixOf` line) ["Last modified", "leaf:"]) <$> plainLines (hoursToTimeZone (-5)) gitFlake)
          `says` ["Last modified: 2023-11-14 17:13:20", "\x2514\x2500\x2500\x2500" <> leafLine],
      runTest "the time a zone is asked for is the flake's own" $
        (leafFlake >>= quietly . lastModifiedTime) `says` Just (posixSecondsToUTCTime 1700000000),
      runTest "labels and names are bold" $
        (filter ("\ESC" `T.isInfixOf`) . map (T.take 32) <$> (mixedFlake >>= styledLines utc))
          `says` [ "\ESC[1mResolved URL:\ESC[0m  path:/pri",
                   "\ESC[1mLocked URL:\ESC[0m    path:/pri",
                   "\ESC[1mPath:\ESC[0m          /nix/stor",
                   "\ESC[1mLast modified:\ESC[0m 2023-11-1",
                   "\ESC[1mFingerprint:\ESC[0m   dab8302f4",
                   "\ESC[1mInputs:\ESC[0m",
                   "\x251C\x2500\x2500\x2500\ESC[1ma\ESC[0m: path:/private/tmp",
                   "\x2502   \x2514\x2500\x2500\x2500\ESC[1mleaf\ESC[0m follows inp",
                   "\x2514\x2500\x2500\x2500\ESC[1mleaf\ESC[0m: path:/private/"
                 ],
      runTest "a control character in a description or a name is escaped" $
        (filter ("\\u" `T.isInfixOf`) . map (T.take 50) <$> plainLines utc (relocked (namedLocks "in\nput\ESC[2J") (described (TE.encodeUtf8 "one\ntwo\ESC]0;t\a\155x") leafFlake)))
          `says` [ "Description:   one\\u000atwo\\u001b]0;t\\u0007\\u009bx",
                   "\x2514\x2500\x2500\x2500in\\u000aput\\u001b[2J: path:/private/tmp/flake-"
                 ],
      runTest "so is what ends a line or turns it round with no control character" $
        (filter ("\\u" `T.isInfixOf`) . map (T.take 40) <$> plainLines utc (relocked (namedLocks "a\x2029") (described (TE.encodeUtf8 "\x202Egnp.exe\x2066\x200F\x2028") leafFlake)))
          `says` [ "Description:   \\u202egnp.exe\\u2066\\u200f",
                   "\x2514\x2500\x2500\x2500\&a\\u2029: path:/private/tmp/flake-cas"
                 ],
      runTestM "whatever a flake is described as and calls its input, it takes one line for each and controls no terminal" . quickCheckPasses $
        \description name ->
          let shown = map (T.replace ansiNormal "" . T.replace ansiBold "") <$> (relocked (namedLocks (T.pack name)) (described (TE.encodeUtf8 (T.pack description)) leafFlake) >>= styledLines utc)
           in QC.counterexample (show shown) (either (const False) (\ls -> length ls == 8 && not (any (T.any isControl) ls)) shown),
      runTest "what a node leads to is shown below the first input that leads to it alone" $
        (map (T.takeWhile (/= ':')) . drop 6 <$> plainLines utc (relocked sharedLocks leafFlake))
          `says` [ "Inputs",
                   "\x251C\x2500\x2500\x2500\&a",
                   "\x2502   \x251C\x2500\x2500\x2500\&back",
                   "\x2502   \x2514\x2500\x2500\x2500leaf",
                   "\x2514\x2500\x2500\x2500\&b"
                 ],
      runTest "the JSON of a path flake" $ json Nothing leafFlake `says` leafJson,
      runTest "the JSON of a Git flake" $ json Nothing gitFlake `says` gitJson,
      runTest "the JSON of a dirty Git flake" $ json (Just addedFile) changedFlake `says` changedJson,
      runTest "the JSON of a tarball flake" $ json Nothing tarballFlake `says` tarballJson,
      runTest "the JSON of a GitHub flake" $ json Nothing forgeFlake `says` forgeJson,
      runTest "a description that is not UTF-8 has no JSON" $
        json Nothing (described "\255" leafFlake) `isRefusedWith` "[json.exception.type_error.316] invalid UTF-8 byte at index 0: 0xFF",
      runTest "revisions that could not be counted are refused with the reason" $
        let uncounted = (\flake -> flake {mdFetched = (without "revCount" (mdFetched flake)) {fetchedUncounted = Just "shallow"}}) <$> gitFlake
         in (plainLines utc uncounted `isRefusedWith` "shallow") `andThen` (json Nothing uncounted `isRefusedWith` "shallow")
    ]

-- | A flake with another description, and with another lock file.
described :: ByteString -> Either Text FlakeMetadata -> Either Text FlakeMetadata
described description = fmap (\flake -> flake {mdDescription = Just description})

relocked :: ByteString -> Either Text FlakeMetadata -> Either Text FlakeMetadata
relocked bytes flake = (\lock known -> known {mdLock = lock}) <$> quietly (readLockFile flakesOn "flake.lock" bytes) <*> flake

-- | A fetched tree that says nothing of an attribute.
without :: Text -> FetchedInput -> FetchedInput
without name tree = tree {fetchedInput = (fetchedInput tree) {inputAttrs = Map.delete name (inputAttrs (fetchedInput tree))}}

-- | That a flake is refused in these words.
isRefusedWith :: (Show a) => Either Text a -> Text -> TestResult
isRefusedWith told expected = either (assertEqual "refusal" expected) (Fail . ("not refused: " <>) . T.pack . show) told

-- ---------------------------------------------------------------------------
-- Fingerprints
-- ---------------------------------------------------------------------------

testFlakeFingerprints :: IO [Bool]
testFlakeFingerprints = do
  putStrLn "flake fingerprints"
  sequence
    [ runTest "each flake's is the one upstream gives it" $
        traverse (>>= hexOf Nothing) [leafFlake, deepFlake, mixedFlake, gitFlake, tarballFlake, forgeFlake]
          `says` map
            Just
            [ "9761ecc57f5f75d95d4d19ebb5ec7e1b49a42975d57466f5ff06905aceeda095",
              "90f7c0fbcceb6626186394180da37d3dc695683158d2ebfadba4044d9d502c99",
              "dab8302f40bbd05825829d01c929859b1faede969efc75e1347d582beaa48b69",
              "af782a69612875c661d68f6917ef4c4fd7e7c92008b660a0ede5a51654579e87",
              "853cad0fd75e792ffa772e2ba6db08f3fa67e5443abd5486c1ac7cdf28f1c85e",
              "a0e1a9364018129cf15682025d357d0aae00edf286697ebc0a0a1098ad6dcb15"
            ],
      runTest "a dirty work tree's is of what changed in it" $
        (changedFlake >>= hexOf (Just addedFile)) `says` Just "3de9d1daf23f987e4be19956868d1f871e9b59c368ff785e8dd64ded8282a9b4",
      runTest "a dirty work tree of which no change is given has none" $
        (changedFlake >>= hexOf Nothing) `says` Nothing,
      runTest "a dirty work tree's is of its changed files in the order of their paths, then of its deleted ones" $
        (changedFlake >>= hexOf (Just twoAndOne)) `says` Just (hexOver ("git:" <> gitCommit <> ";d=" <> twoAndOneDigest) "" overLeafLocks ";lastModified=1700000000"),
      runTest "a dirty work tree of no commit is of the revision of none" $
        (over (without "dirtyRev") changedFlake >>= hexOf (Just twoAndOne)) `says` Just (hexOver ("git:" <> BC.replicate 40 '0' <> ";d=" <> twoAndOneDigest) "" overLeafLocks ";lastModified=1700000000"),
      runTest "a flake's directory is in it, and what a Git fetch was asked for" $
        (gitFlake >>= hexOf Nothing . asking) `says` Just (hexOver ("git:" <> gitCommit <> ";s;e;l") "sub" overLeafLocks ";hasRevCount;lastModified=1700000000"),
      runTest "a count of revisions is in it where it was given and not found out" $
        (gitFlake >>= hexOf Nothing . counting) `says` Just (hexOver ("git:" <> gitCommit) "" overLeafLocks ";revCount=1;lastModified=1700000000"),
      runTest "a count that could not be made is in it as one that was" $
        (over (\tree -> (without "revCount" tree) {fetchedUncounted = Just "shallow"}) gitFlake >>= hexOf Nothing)
          `says` Just "af782a69612875c661d68f6917ef4c4fd7e7c92008b660a0ede5a51654579e87",
      runTest "a count that another scheme's fetch found out is in it itself" $
        (mercurialFlake >>= hexOf Nothing) `says` Just (hexOver ("hg:" <> gitCommit) "" noLocks ";revCount=7"),
      runTest "a repository of no commit has the count of none in it" $
        (over (found [("rev", AttrString (BC.replicate 40 '0')), ("revCount", AttrInt 0)]) gitFlake >>= hexOf Nothing)
          `says` Just (hexOver ("git:" <> BC.replicate 40 '0') "" overLeafLocks ";revCount=0;lastModified=1700000000"),
      runTest "there is none where an input is not locked, unless dirty locks are taken" $
        let flake = unlockedBelow <$> leafFlake
         in ((flake >>= hexOf Nothing) `says` Nothing) `andThen` ((isJust <$> (flake >>= quietly . flakeFingerprint flakesOn AllowDirtyLocks Nothing)) `says` True)
    ]
  where
    hexOf changes = fmap (fmap fingerprintText) . fingerprintOf changes
    over change = fmap (\flake -> flake {mdFetched = change (mdFetched flake)})
    found attrs tree = tree {fetchedInput = with (Map.fromList attrs) (fetchedInput tree)}
    asking flake =
      flake
        { mdResolved = (mdResolved flake) {flakeSubdir = "sub"},
          mdFetched = found [(name, AttrBool True) | name <- ["submodules", "exportIgnore", "lfs"]] (mdFetched flake)
        }
    counting flake = flake {mdResolved = (mdResolved flake) {flakeInput = with (Map.singleton "revCount" (AttrInt 1)) (flakeInput (mdResolved flake))}}
    -- Its one input is a branch that a NAR hash checks.
    unlockedBelow flake = flake {mdLock = runIdentity (unfoldLockFile id (const (Identity branch)) (Map.singleton "dirty" (LeadsTo ())))}
    branch = LockedNode (FlakeRef (Input (Just SchemeGit) branchAttrs) "") (FlakeRef (Input (Just SchemeGit) branchAttrs) "") True Nothing Map.empty
    branchAttrs = Map.fromList [("type", AttrString "git"), ("url", AttrString "file:///r"), ("narHash", AttrString "sha256-VbP1mHisstLlv8Pc9lIyruZXn2XJioN3K82TBa+JtDo=")]

-- | The digest of what a fingerprint is of: the tree's own, the flake's
-- directory, its lock file as it is written, and the rest.
hexOver :: ByteString -> ByteString -> ByteString -> ByteString -> Text
hexOver tree directory lock rest = sha256Hex (tree <> ";" <> directory <> ";" <> either (const "") (BC.dropWhileEnd (== '\n') . renderIndentedJson) (parseJsonBytes lock) <> rest)

-- | Two files that changed, one of them in a directory whose name starts the
-- other's, and one that was deleted.
twoAndOne :: WorkTreeChanges
twoAndOne = WorkTreeChanges (Map.fromList [(["a.x"], NAR.NarSymlink "t"), (["a", "b"], NAR.NarRegular True "")]) (Set.singleton ["c"])

-- | The SHA-512 digest of those changes, as they are framed.
twoAndOneDigest :: ByteString
twoAndOneDigest = maybe "" (TE.encodeUtf8 . bytesToHexText) (rawHashWithAlgo "sha512" framed)
  where
    framed =
      BC.concat
        [ "\9\0\0\0\0\0\0\0modified:\0\0\0\0\0\0\0",
          "\4\0\0\0\0\0\0\0/a/b\0\0\0\0",
          NAR.serialise (NAR.NarRegular True ""),
          "\9\0\0\0\0\0\0\0modified:\0\0\0\0\0\0\0",
          "\4\0\0\0\0\0\0\0/a.x\0\0\0\0",
          NAR.serialise (NAR.NarSymlink "t"),
          "\8\0\0\0\0\0\0\0deleted:",
          "\2\0\0\0\0\0\0\0/c\0\0\0\0\0\0"
        ]
