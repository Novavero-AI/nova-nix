{-# LANGUAGE LambdaCase #-}

-- | Tests of @derivation show@: the JSON a derivation encodes to, byte for
-- byte, and the command line that asks for it.
module Test.DerivationShow
  ( testDerivationJson,
    testDerivationFixtureLookup,
    testDerivationGoldens,
    testDerivationFormat,
    testDerivationRefusals,
    testDerivationShowArgs,
  )
where

import Control.Exception (bracket_)
import Control.Monad (void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isDigit)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Nix.Cli.Args as Cli
import Nix.Cli.Reference (renderIndentedJson)
import Nix.Derivation (Derivation (..), DerivationOutput (..), Platform (..), fromATerm, readStoredDerivation)
import Nix.Derivation.Json (derivationsJson)
import Nix.ExperimentalFeature (noFeatures, parseFeatures)
import Nix.Hash (FileIngestionMethod (..), bytesToHexText, fileIngestionPrefix, hexToBytes, makeFixedOutputPath)
import Nix.Json (Json (..), parseJson, renderJson)
import Nix.Store.Path (defaultStoreDir, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import qualified NovaCache.Base32 as Nix32
import qualified NovaCache.Base64 as B64
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Info (os)
import Test.Harness (DerivationFixtures (..), TestResult (..), andThen, assertEqual, derivationFixtureFiles, derivationFixtures, derivationFixturesVar, fixturesIncomplete, fixturesNamed, forceRemoveIfExists, genDrvName, genFixturePath, runTest, runTestM, withDerivationFixtures)
import qualified Test.QuickCheck as QC
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | A derivation with no outputs, inputs, arguments or environment, which
-- each case adds to.
bare :: Derivation
bare =
  Derivation
    { drvOutputs = [],
      drvInputDrvs = Map.empty,
      drvInputSrcs = [],
      drvPlatform = X86_64_Linux,
      drvBuilder = "/bin/sh",
      drvArgs = [],
      drvEnv = Map.empty
    }

-- | What 'bare' encodes to when it is named @name@ and its outputs encode
-- to the JSON given.
bareJson :: ByteString -> ByteString -> ByteString
bareJson name outputs =
  BS.concat
    [ "{\"args\":[],\"builder\":\"/bin/sh\",\"env\":{},\"inputs\":{\"drvs\":{},\"srcs\":[]},\"name\":\"",
      name,
      "\",\"outputs\":",
      outputs,
      ",\"system\":\"x86_64-linux\",\"version\":4}"
    ]

-- | An output at the store path @n@, with the algorithm field and hash
-- given.
outputAt :: StorePath -> Text -> Text -> DerivationOutput
outputAt = DerivationOutput "out"

-- | SHA-256 of nothing in particular, in the three spellings an ATerm may
-- hold, and in SRI as the JSON states it.
digestHex, digestNix32, digestBase64, digestSri :: Text
digestHex = "894517c9163c896ec31a2adbd33c0681fd5f45b2c0ef08a64c92a03fb97f390f"
digestNix32 = "03rrgywkz84j9jk0ivy0n92mzzc10qyd7nra3b1nx29w2v4ific9"
digestBase64 = "iUUXyRY8iW7DGirb0zwGgf1fRbLA7wimTJKgP7l/OQ8="
digestSri = "sha256-" <> digestBase64

-- | One derivation's JSON, as 'derivationsJson' holds it under the base name
-- of a @.drv@ of the name given.
derivationJson :: Text -> Derivation -> Either Text Json
derivationJson name drv = derivationsJson [(StorePath (T.replicate 32 "a") (name <> ".drv"), drv)] >>= member
  where
    member = \case
      JsonObject top | Just (JsonObject byName) <- Map.lookup "derivations" top, [json] <- Map.elems byName -> Right json
      _ -> Left "no derivation in the document"

-- | The JSON a derivation of the name encodes to, rendered.
shown :: Text -> Derivation -> Either Text ByteString
shown name = fmap renderJson . derivationJson name

-- | The text of a derivation's refusal, and nothing for one that encodes.
refusal :: Derivation -> Maybe Text
refusal = either Just (const Nothing) . derivationJson "m"

-- | An input-addressed derivation of two outputs and two input derivations,
-- one of which gives each of its outputs twice and out of order, with two
-- sources out of order, an argument and an environment value that
-- needs escaping.
greeting :: Derivation
greeting =
  bare
    { drvOutputs =
        [ DerivationOutput "out" (StorePath "h1vh648d3p088kdimy0r8ngpfx7c3nzw" "greeting") "" "",
          DerivationOutput "dev" (StorePath "ijq6mwpa9jbnpnl33qldfqihrr38kprx" "greeting-dev") "" ""
        ],
      drvInputDrvs =
        Map.fromList
          [ (StorePath "vj2i49jm2868j2fmqvxm70vlzmzvgv14" "bar.drv", ["out"]),
            (StorePath "afc3vbjbzql750v2lp8gxgaxsajphzih" "foo.drv", ["out", "dev", "out"])
          ],
      drvInputSrcs =
        [ StorePath "p0hax2lzvjpfc2gwkk62xdglz0fcqfzn" "builder.sh",
          StorePath "c015dhfh5l0lp6wxyvdn7bmwhbbr6hr9" "patch.diff"
        ],
      drvArgs = ["-c", "echo hi > $out"],
      drvEnv =
        Map.fromList
          [ ("out", "/nix/store/h1vh648d3p088kdimy0r8ngpfx7c3nzw-greeting"),
            ("name", "greeting"),
            ("dev", "/nix/store/ijq6mwpa9jbnpnl33qldfqihrr38kprx-greeting-dev"),
            ("note", "say \"hi\"\\ done\n\ttab caf\195\169")
          ]
    }

-- | A fixed-output derivation of a flat file, as a fetcher makes one.
fetched :: Derivation
fetched =
  bare
    { drvOutputs = [outputAt (StorePath "3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y" "source.tar.gz") "sha256" digestHex],
      drvBuilder = "builtin:fetchurl",
      drvEnv =
        Map.fromList
          [ ("builder", "builtin:fetchurl"),
            ("name", "source.tar.gz"),
            ("out", "/nix/store/3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y-source.tar.gz"),
            ("outputHash", TE.encodeUtf8 digestSri),
            ("outputHashAlgo", "sha256"),
            ("outputHashMode", "flat"),
            ("url", "https://example.org/source.tar.gz")
          ]
    }

-- | The outputs of 'bare' with the output given.
withOutput :: DerivationOutput -> Derivation
withOutput output = bare {drvOutputs = [output]}

-- ---------------------------------------------------------------------------
-- Encoding
-- ---------------------------------------------------------------------------

-- | The encoder's output for each kind of derivation, and the refusals.
testDerivationJson :: IO [Bool]
testDerivationJson = do
  putStrLn "derivation-json"
  sequence
    [ runTest "an input-addressed derivation names each output's path and sorts its inputs and members" $
        assertEqual
          "input-addressed"
          ( Right
              ( BS.concat
                  [ "{\"args\":[\"-c\",\"echo hi > $out\"],\"builder\":\"/bin/sh\",",
                    "\"env\":{\"dev\":\"/nix/store/ijq6mwpa9jbnpnl33qldfqihrr38kprx-greeting-dev\",",
                    "\"name\":\"greeting\",",
                    "\"note\":\"say \\\"hi\\\"\\\\ done\\n\\ttab caf\195\169\",",
                    "\"out\":\"/nix/store/h1vh648d3p088kdimy0r8ngpfx7c3nzw-greeting\"},",
                    "\"inputs\":{\"drvs\":{",
                    "\"afc3vbjbzql750v2lp8gxgaxsajphzih-foo.drv\":{\"dynamicOutputs\":{},\"outputs\":[\"dev\",\"out\"]},",
                    "\"vj2i49jm2868j2fmqvxm70vlzmzvgv14-bar.drv\":{\"dynamicOutputs\":{},\"outputs\":[\"out\"]}},",
                    "\"srcs\":[\"c015dhfh5l0lp6wxyvdn7bmwhbbr6hr9-patch.diff\",\"p0hax2lzvjpfc2gwkk62xdglz0fcqfzn-builder.sh\"]},",
                    "\"name\":\"greeting\",",
                    "\"outputs\":{",
                    "\"dev\":{\"path\":\"ijq6mwpa9jbnpnl33qldfqihrr38kprx-greeting-dev\"},",
                    "\"out\":{\"path\":\"h1vh648d3p088kdimy0r8ngpfx7c3nzw-greeting\"}},",
                    "\"system\":\"x86_64-linux\",\"version\":4}"
                  ]
              )
          )
          (shown "greeting" greeting),
      runTest "a fixed output of a flat file gives its method and its hash in SRI, and no path" $
        assertEqual
          "fixed-flat"
          ( Right
              ( BS.concat
                  [ "{\"args\":[],\"builder\":\"builtin:fetchurl\",",
                    "\"env\":{\"builder\":\"builtin:fetchurl\",\"name\":\"source.tar.gz\",",
                    "\"out\":\"/nix/store/3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y-source.tar.gz\",",
                    "\"outputHash\":\"sha256-iUUXyRY8iW7DGirb0zwGgf1fRbLA7wimTJKgP7l/OQ8=\",",
                    "\"outputHashAlgo\":\"sha256\",\"outputHashMode\":\"flat\",",
                    "\"url\":\"https://example.org/source.tar.gz\"},",
                    "\"inputs\":{\"drvs\":{},\"srcs\":[]},\"name\":\"source.tar.gz\",",
                    "\"outputs\":{\"out\":{\"hash\":\"sha256-iUUXyRY8iW7DGirb0zwGgf1fRbLA7wimTJKgP7l/OQ8=\",\"method\":\"flat\"}},",
                    "\"system\":\"x86_64-linux\",\"version\":4}"
                  ]
              )
          )
          (shown "source.tar.gz" fetched),
      runTest "a fixed output of a tree, under the r: prefix, is the nar method" $
        assertEqual
          "fixed-nar"
          (Right (bareJson "m" "{\"out\":{\"hash\":\"sha256-iUUXyRY8iW7DGirb0zwGgf1fRbLA7wimTJKgP7l/OQ8=\",\"method\":\"nar\"}}"))
          (shown "m" (withOutput (outputAt (StorePath "3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y" "m") "r:sha256" digestHex))),
      runTest "a fixed output's hash is SRI whichever of the three spellings the derivation holds it in" $
        foldr
          (\spelling acc -> assertEqual ("spelling " <> spelling) (shown "m" (hashed digestHex)) (shown "m" (hashed spelling)) `andThen` acc)
          Pass
          [digestNix32, digestBase64]
          `andThen` assertEqual
            "sha1"
            (Right (bareJson "m" "{\"out\":{\"hash\":\"sha1-EfatjsUqKYSrqv18O1FlA3hcIHI=\",\"method\":\"flat\"}}"))
            (shown "m" (withOutput (outputAt sourcePath "sha1" "11f6ad8ec52a2984abaafd7c3b516503785c2072")))
          `andThen` assertEqual
            "md5"
            (Right (bareJson "m" "{\"out\":{\"hash\":\"md5-ndTkYSaMgDT1yFZOFVxnpg==\",\"method\":\"nar\"}}"))
            (shown "m" (withOutput (outputAt sourcePath "r:md5" "9dd4e461268c8034f5c8564e155c67a6"))),
      runTest "an __json entry is the structuredAttrs object, its members sorted, and leaves the environment" $
        assertEqual
          "structured"
          ( Right
              ( BS.concat
                  [ "{\"args\":[],\"builder\":\"/bin/sh\",\"env\":{\"out\":\"/nix/store/h1vh648d3p088kdimy0r8ngpfx7c3nzw-m\"},",
                    "\"inputs\":{\"drvs\":{},\"srcs\":[]},\"name\":\"m\",",
                    "\"outputs\":{\"out\":{\"path\":\"h1vh648d3p088kdimy0r8ngpfx7c3nzw-m\"}},",
                    "\"structuredAttrs\":{\"a\":[true,null,\"x\"],\"b\":1},",
                    "\"system\":\"x86_64-linux\",\"version\":4}"
                  ]
              )
          )
          ( shown
              "m"
              bare
                { drvOutputs = [DerivationOutput "out" (StorePath "h1vh648d3p088kdimy0r8ngpfx7c3nzw" "m") "" ""],
                  drvEnv = Map.fromList [("__json", "{\"b\": 1, \"a\": [true, null, \"x\"]}"), ("out", "/nix/store/h1vh648d3p088kdimy0r8ngpfx7c3nzw-m")]
                }
          ),
      runTest "an __json entry that is not an object, or is not JSON, is refused" $
        assertEqual
          "not an object"
          (Just "cannot process __json attribute: [json.exception.type_error.302] type must be object, but is array")
          (refusal bare {drvEnv = Map.singleton "__json" "[1]"})
          `andThen` assertEqual
            "not JSON"
            (Just "cannot process __json attribute: [json.exception.parse_error.101] parse error at line 1, column 2: syntax error while parsing object key - unexpected end of input; expected string literal")
            (refusal bare {drvEnv = Map.singleton "__json" "{"}),
      runTest "a document holds each derivation under its base name and the format's version, and leaves out a path that is not a derivation" $
        assertEqual
          "document"
          ( Right
              ( BS.concat
                  [ "{\"derivations\":{",
                    "\"",
                    BS.replicate 32 0x61,
                    "-a.drv\":",
                    bareJson "a" "{}",
                    ",\"",
                    BS.replicate 32 0x62,
                    "-b.drv\":",
                    bareJson "b" "{}",
                    "},\"version\":4}"
                  ]
              )
          )
          ( renderJson
              <$> derivationsJson
                [ (StorePath (T.replicate 32 "b") "b.drv", bare),
                  (StorePath (T.replicate 32 "c") "c-source", bare),
                  (StorePath (T.replicate 32 "a") "a.drv", bare)
                ]
          ),
      runTest "a document of no derivations is the version and an empty object" $
        assertEqual "empty" (Right "{\"derivations\":{},\"version\":4}") (renderJson <$> derivationsJson []),
      runTest "an unknown algorithm and a hash of the wrong length are refused" $
        assertEqual "unknown algorithm" (Just True) (T.isPrefixOf "unknown hash algorithm 'frobnicate'" <$> refusal (withOutput (outputAt sourcePath "frobnicate" digestHex)))
          `andThen` assertEqual "wrong length" (Just "hash 'abcd' has wrong length for hash algorithm 'sha256'") (refusal (withOutput (outputAt sourcePath "sha256" "abcd"))),
      runTest "every derivation is read before any is dumped, so a refusal of what is read comes before one of what is dumped" $
        assertEqual
          "order"
          (Left "cannot process __json attribute: [json.exception.type_error.302] type must be object, but is array")
          ( renderJson
              <$> derivationsJson
                [ (StorePath (T.replicate 32 "a") "a.drv", bare {drvBuilder = "\255"}),
                  (StorePath (T.replicate 32 "b") "b.drv", bare {drvEnv = Map.singleton "__json" "[1]"})
                ]
          ),
      runTest "a string that is not UTF-8 is refused as nlohmann refuses to dump it, naming the first byte that breaks the encoding" $
        foldr
          (\(label, bytes, message) acc -> assertEqual label (Just message) (refusal bare {drvEnv = Map.singleton "k" bytes}) `andThen` acc)
          Pass
          [ ("stray byte", "a\255", "[json.exception.type_error.316] invalid UTF-8 byte at index 1: 0xFF"),
            ("continuation first", "\128", "[json.exception.type_error.316] invalid UTF-8 byte at index 0: 0x80"),
            ("overlong", "\192\128", "[json.exception.type_error.316] invalid UTF-8 byte at index 0: 0xC0"),
            ("not a continuation", "x\195(", "[json.exception.type_error.316] invalid UTF-8 byte at index 2: 0x28"),
            ("surrogate", "\237\160\128", "[json.exception.type_error.316] invalid UTF-8 byte at index 1: 0xA0"),
            ("past the last code point", "\244\144\128\128", "[json.exception.type_error.316] invalid UTF-8 byte at index 1: 0x90"),
            ("overlong three bytes", "\224\128\128", "[json.exception.type_error.316] invalid UTF-8 byte at index 1: 0x80"),
            ("cut short", "ab\226\130", "[json.exception.type_error.316] incomplete UTF-8 string; last byte: 0x82"),
            ("cut after the first byte", "\240", "[json.exception.type_error.316] incomplete UTF-8 string; last byte: 0xF0")
          ]
          `andThen` assertEqual "builder" (Just "[json.exception.type_error.316] invalid UTF-8 byte at index 0: 0xFF") (refusal bare {drvBuilder = "\255"})
          `andThen` assertEqual "argument" (Just "[json.exception.type_error.316] invalid UTF-8 byte at index 0: 0xFE") (refusal bare {drvArgs = ["ok", "\254"]})
          `andThen` assertEqual "valid four-byte sequences and the edges of each range pass" Nothing (refusal bare {drvEnv = Map.fromList [("k", "\240\159\152\128\244\143\191\191\237\159\191\238\128\128\194\128\223\191\224\160\128")]}),
      runTestM "a string is refused exactly when it is not UTF-8, and then in nlohmann's words" $ do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} (QC.forAll genBytes agreesWithDecoder)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTestM "inputs listed in another order, or twice, encode alike, and their members ascend" $ do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} (QC.forAll genInputs inputsAreSets)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTestM "the environment encodes as the strings it holds, and the document parses back to itself" $ do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} (QC.forAll genEnvironment environmentRoundTrips)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
    ]
  where
    hashed spelling = withOutput (outputAt sourcePath "sha256" spelling)
    sourcePath = StorePath "3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y" "m"

-- | Bytes that are mostly UTF-8, or one step from it: valid text, arbitrary
-- bytes, and bytes drawn from the first, second and last bytes of each
-- range a sequence is bounded by.
genBytes :: QC.Gen ByteString
genBytes =
  QC.oneof
    [ TE.encodeUtf8 . T.pack <$> QC.listOf (QC.elements ['a', '\0', '\127', '\128', '\233', '\2047', '\2048', '\55295', '\57344', '\65535', '\65536', '\1114111']),
      BS.pack <$> QC.listOf QC.arbitrary,
      BS.pack <$> QC.listOf (QC.elements [0x41, 0x7F, 0x80, 0x8F, 0x90, 0x9F, 0xA0, 0xBF, 0xC0, 0xC1, 0xC2, 0xDF, 0xE0, 0xE1, 0xEC, 0xED, 0xEE, 0xEF, 0xF0, 0xF1, 0xF3, 0xF4, 0xF5, 0xFF])
    ]

-- | The encoder refuses a string exactly when the decoder does, and then by
-- a message that locates the fault: the byte it names is the string's byte
-- at the index it gives, or the string's last.
agreesWithDecoder :: ByteString -> QC.Property
agreesWithDecoder bytes =
  QC.counterexample
    (show refused)
    ( case (TE.decodeUtf8' bytes, refused) of
        (Right _, Nothing) -> True
        (Left _, Just message) -> locatesFault bytes message
        _ -> False
    )
  where
    refused = refusal bare {drvEnv = Map.singleton "k" bytes}

-- | Whether a refusal names the byte of the string it says is at fault.
locatesFault :: ByteString -> Text -> Bool
locatesFault bytes message
  | Just rest <- T.stripPrefix (faultPrefix <> "invalid UTF-8 byte at index ") message,
    (digits, _) <- T.span isDigit rest,
    Just index <- readMaybe (T.unpack digits),
    Just byte <- BS.indexMaybe bytes index =
      message == faultPrefix <> "invalid UTF-8 byte at index " <> digits <> ": 0x" <> hexByte byte
  | Just rest <- T.stripPrefix (faultPrefix <> "incomplete UTF-8 string; last byte: 0x") message,
    Just (_, final) <- BS.unsnoc bytes =
      rest == hexByte final
  | otherwise = False
  where
    faultPrefix = "[json.exception.type_error.316] "
    hexByte byte = T.justifyRight 2 '0' (T.toUpper (T.pack (showHex byte "")))

-- | Sources, and input derivations each with output names.
genInputs :: QC.Gen ([StorePath], [(StorePath, [Text])])
genInputs =
  (,)
    <$> QC.resize 6 (QC.listOf (genFixturePath ""))
    <*> QC.resize 4 (QC.listOf ((,) <$> genFixturePath ".drv" <*> QC.resize 4 (QC.listOf genDrvName)))

-- | A derivation's inputs given in reverse and then again encode as they
-- do given once, and the sources and each input derivation's outputs of
-- that encoding ascend without repeating.
inputsAreSets :: ([StorePath], [(StorePath, [Text])]) -> QC.Property
inputsAreSets (srcs, drvs) =
  QC.counterexample
    (show (once, twice))
    (once == twice && ascending (members "srcs") && all ascending (outputsOfEach once))
  where
    withInputs inputSrcs inputDrvs = bare {drvInputSrcs = inputSrcs, drvInputDrvs = Map.fromListWith (<>) inputDrvs}
    once = derivationJson "m" (withInputs srcs drvs)
    twice = derivationJson "m" (withInputs (reverse srcs ++ srcs) [(path, reverse names ++ names) | (path, names) <- reverse drvs ++ drvs])
    members key = either (const []) (inputMembers key) once
    inputMembers key json = case json of
      JsonObject top | Just (JsonObject inputs) <- Map.lookup "inputs" top, Just (JsonArray values) <- Map.lookup key inputs -> texts values
      _ -> []
    outputsOfEach = either (const []) $ \case
      JsonObject top
        | Just (JsonObject inputs) <- Map.lookup "inputs" top,
          Just (JsonObject byDrv) <- Map.lookup "drvs" inputs ->
            [texts values | JsonObject drv <- Map.elems byDrv, Just (JsonArray values) <- [Map.lookup "outputs" drv]]
      _ -> []
    texts values = [text | JsonString text <- values]
    ascending values = and (zipWith (<) values (drop 1 values))

-- | An environment of text, none of it the structured attributes entry.
genEnvironment :: QC.Gen (Map.Map Text Text)
genEnvironment = Map.fromList <$> QC.resize 6 (QC.listOf ((,) <$> genDrvName <*> (T.pack <$> QC.listOf (QC.elements ['"', '\\', '/', '\n', '\t', '\0', '\31', '\127', 'a', ' ', '\233', '\8364', '\128512']))))

-- | The encoded environment is the one given, and the rendered document
-- parses back to the JSON it came from.
environmentRoundTrips :: Map.Map Text Text -> QC.Property
environmentRoundTrips environment =
  QC.counterexample (show encoded) $ case encoded of
    Left _ -> QC.property False
    Right json ->
      environmentOf json QC.=== Just (JsonObject (Map.map JsonString environment))
        QC..&&. (parseJson =<< either (Left . T.pack . show) Right (TE.decodeUtf8' (renderJson json))) QC.=== Right json
  where
    encoded = derivationJson "m" bare {drvEnv = Map.map TE.encodeUtf8 environment}
    environmentOf json = case json of
      JsonObject top -> Map.lookup "env" top
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- Upstream's goldens
-- ---------------------------------------------------------------------------

-- | What the directory 'derivationFixturesVar' names gives the groups that
-- read upstream's fixtures: none where it is unset, and, where it is not a
-- directory or lacks a fixture, the fixtures it lacks, so a wrong directory
-- is one failure of its own.
testDerivationFixtureLookup :: IO [Bool]
testDerivationFixtureLookup = do
  putStrLn "derivation-fixture-lookup"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-derivation-fixture-lookup"
      whole = root </> "whole"
      short = root </> "short"
      absent = root </> "absent"
      holding dir = mapM_ (\file -> createDirectoryIfMissing True (takeDirectory (dir </> file)) >> BS.writeFile (dir </> file) BS.empty)
      lookupIs label named expected = runTestM label (assertEqual label expected <$> fixturesNamed named)
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root)
    (forceRemoveIfExists root)
    ( do
        holding whole derivationFixtureFiles
        holding short (drop 1 derivationFixtureFiles)
        sequence
          [ lookupIs "an unset variable names no fixtures" Nothing FixturesUnset,
            lookupIs "a directory holding every fixture is the fixtures" (Just whole) (FixturesAt whole),
            lookupIs "a directory that lacks a fixture names it" (Just short) (FixturesIncomplete short (take 1 derivationFixtureFiles)),
            lookupIs "a path that is no directory lacks every fixture" (Just absent) (FixturesIncomplete absent derivationFixtureFiles)
          ]
    )

-- | The derivations in upstream's fixtures ('derivationFixturesVar'), each
-- an ATerm beside the JSON that upstream's own tests pair it with, as
-- @nix derivation show@ prints it.  Reading the ATerm and encoding it
-- reproduces the JSON byte for byte, in the layout @--pretty@ gives.
testDerivationGoldens :: IO [Bool]
testDerivationGoldens = do
  putStrLn "derivation-goldens"
  withDerivationFixtures $ \fixtures ->
    mapM
      (golden fixtures)
      [ "simple-derivation",
        "ia" </> "advanced-attributes",
        "ia" </> "advanced-attributes-defaults",
        "ia" </> "advanced-attributes-structured-attrs",
        "ia" </> "advanced-attributes-structured-attrs-defaults"
      ]
  where
    golden fixtures path = runTestM ("the golden " <> T.pack path <> " is reproduced byte for byte") $ do
      aterm <- BS.readFile (fixtures </> (path <> ".drv"))
      expected <- BS.readFile (fixtures </> (path <> ".json"))
      pure $ case fromATerm aterm >>= derivationJson (T.pack (takeFileName path)) of
        Left err -> Fail err
        Right json -> assertEqual (T.pack path) expected (renderIndentedJson json)

-- ---------------------------------------------------------------------------
-- The format a file is held to
-- ---------------------------------------------------------------------------

-- | The sections of a derivation's ATerm, each as written.
data Sections = Sections
  { outputsSection :: ByteString,
    inputDrvsSection :: ByteString,
    inputSrcsSection :: ByteString,
    platformField :: ByteString,
    builderField :: ByteString,
    argsSection :: ByteString,
    envSection :: ByteString
  }

-- | A derivation with one input-addressed output and an empty environment
-- entry, whose every section is in the form the format asks for.
plain :: Sections
plain =
  Sections
    { outputsSection = "[(\"out\",\"" <> pathA <> "\",\"\",\"\")]",
      inputDrvsSection = "[]",
      inputSrcsSection = "[]",
      platformField = "\"my-system\"",
      builderField = "\"/bin/bash\"",
      argsSection = "[]",
      envSection = "[(\"out\",\"\")]"
    }

-- | The ATerm of the sections.
atermOf :: Sections -> ByteString
atermOf sections = "Derive(" <> BS.intercalate "," (map ($ sections) [outputsSection, inputDrvsSection, inputSrcsSection, platformField, builderField, argsSection, envSection]) <> ")"

-- | Store paths for the sections to name, in the order their letters give.
pathA, pathB, drvA, drvB :: ByteString
pathA = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-a"
pathB = "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-b"
drvA = pathA <> ".drv"
drvB = pathB <> ".drv"

-- | The refusal of reading the sections, and nothing when they are read.
refusedRead :: Sections -> Either Text ()
refusedRead = void . fromATerm . atermOf

-- | A reader holds a file to the form upstream's reader does: a string
-- holds an escape or its character and no other, the fields of a restricted
-- alphabet hold no escape, the entries of a map and the items of a set
-- ascend, each input derivation is a derivation that takes an output, and
-- a structured attributes entry is a JSON object.
testDerivationFormat :: IO [Bool]
testDerivationFormat = do
  putStrLn "derivation-format"
  sequence
    [ runTest "a string holds the escapes the writer makes, and each character they stand for is read" $
        assertEqual "read" (Right (Map.singleton "out" "\n\r\t\\\"")) (drvEnv <$> fromATerm (atermOf plain {envSection = "[(\"out\",\"\\n\\r\\t\\\\\\\"\")]"})),
      runTest "an escape that is not one of them is refused, and so is a character that must be escaped" $
        assertEqual "unknown" (Left "unknown escape '\\q'") (refusedRead plain {builderField = "\"a\\qb\""})
          `andThen` assertEqual "line feed" (Left "invalid character in string") (refusedRead plain {builderField = "\"a\nb\""})
          `andThen` assertEqual "carriage return" (Left "invalid character in string") (refusedRead plain {argsSection = "[\"a\rb\"]"})
          `andThen` assertEqual "tab" (Left "invalid character in string") (refusedRead plain {envSection = "[(\"out\",\"a\tb\")]"}),
      runTest "a string that does not end is refused, whether it stops at its last character or at a backslash" $
        assertEqual "quoted" (Left "unterminated string in derivation") (void (fromATerm "Derive([],[],[],\"p\",\"abc"))
          `andThen` assertEqual "quoted escape" (Left "unterminated string in derivation") (void (fromATerm "Derive([],[],[],\"p\",\"abc\\"))
          `andThen` assertEqual "unquoted" (Left "unterminated string in derivation") (void (fromATerm "Derive([],[],[],\"abc")),
      runTest "a name, a platform and an input derivation's output name hold no escape" $
        assertEqual "output name" (Left "unexpected escape sequence in unquoted string") (refusedRead plain {outputsSection = "[(\"o\\ut\",\"" <> pathA <> "\",\"\",\"\")]"})
          `andThen` assertEqual "platform" (Left "unexpected escape sequence in unquoted string") (refusedRead plain {platformField = "\"my\\system\""})
          `andThen` assertEqual "input derivation's output" (Left "unexpected escape sequence in unquoted string") (refusedRead plain {inputDrvsSection = "[(\"" <> drvA <> "\",[\"o\\ut\"])]"}),
      runTest "a store path holds no escape, except where the store directory is written with backslashes" $
        if os == "mingw32"
          then
            assertEqual "escaped source" (Right ()) (refusedRead plain {inputSrcsSection = "[\"C:\\\\nix\\\\store\\\\3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y-x\"]"})
              `andThen` assertEqual "platform" (Left "unexpected escape sequence in unquoted string") (refusedRead plain {platformField = "\"my\\system\""})
          else
            assertEqual "output" (Left "unexpected escape sequence in unquoted string") (refusedRead plain {outputsSection = "[(\"out\",\"/nix/store/a\\b\",\"\",\"\")]"})
              `andThen` assertEqual "input derivation" (Left "unexpected escape sequence in unquoted string") (refusedRead plain {inputDrvsSection = "[(\"/nix/store/a\\b.drv\",[\"out\"])]"})
              `andThen` assertEqual "source" (Left "unexpected escape sequence in unquoted string") (refusedRead plain {inputSrcsSection = "[\"/nix/store/a\\b\"]"}),
      runTest "outputs, input derivations, an input derivation's outputs, sources and the environment ascend, and none is repeated" $
        assertEqual "outputs out of order" (Left "output name 'dev' does not appear in a sorted order") (refusedRead plain {outputsSection = "[(\"out\",\"" <> pathA <> "\",\"\",\"\"),(\"dev\",\"" <> pathB <> "\",\"\",\"\")]"})
          `andThen` assertEqual "output twice" (Left "duplicate output name 'out'") (refusedRead plain {outputsSection = "[(\"out\",\"" <> pathA <> "\",\"\",\"\"),(\"out\",\"" <> pathB <> "\",\"\",\"\")]"})
          `andThen` assertEqual "input derivations out of order" (Left ("input derivation '" <> TE.decodeUtf8 drvA <> "' does not appear in a sorted order")) (refusedRead plain {inputDrvsSection = "[(\"" <> drvB <> "\",[\"out\"]),(\"" <> drvA <> "\",[\"out\"])]"})
          `andThen` assertEqual "input derivation twice" (Left ("duplicate input derivation '" <> TE.decodeUtf8 drvA <> "'")) (refusedRead plain {inputDrvsSection = "[(\"" <> drvA <> "\",[\"out\"]),(\"" <> drvA <> "\",[\"dev\"])]"})
          `andThen` assertEqual "outputs taken out of order" (Left "set item 'dev' does not appear in a sorted order") (refusedRead plain {inputDrvsSection = "[(\"" <> drvA <> "\",[\"out\",\"dev\"])]"})
          `andThen` assertEqual "output taken twice" (Left "duplicate set item 'out'") (refusedRead plain {inputDrvsSection = "[(\"" <> drvA <> "\",[\"out\",\"out\"])]"})
          `andThen` assertEqual "sources out of order" (Left ("store path '" <> TE.decodeUtf8 pathA <> "' does not appear in a sorted order")) (refusedRead plain {inputSrcsSection = "[\"" <> pathB <> "\",\"" <> pathA <> "\"]"})
          `andThen` assertEqual "source twice" (Left ("duplicate store path '" <> TE.decodeUtf8 pathA <> "'")) (refusedRead plain {inputSrcsSection = "[\"" <> pathA <> "\",\"" <> pathA <> "\"]"})
          `andThen` assertEqual "environment out of order" (Left "environment variable 'a' does not appear in a sorted order") (refusedRead plain {envSection = "[(\"b\",\"\"),(\"a\",\"\")]"})
          `andThen` assertEqual "environment variable twice" (Left "duplicate environment variable 'a'") (refusedRead plain {envSection = "[(\"a\",\"1\"),(\"a\",\"2\")]"})
          `andThen` assertEqual "in order" (Right ()) (refusedRead plain {inputDrvsSection = "[(\"" <> drvA <> "\",[\"dev\",\"out\"]),(\"" <> drvB <> "\",[\"out\"])]", inputSrcsSection = "[\"" <> pathA <> "\",\"" <> pathB <> "\"]"}),
      runTest "an entry is checked after its value is read, so a value that is malformed is refused first" $
        assertEqual "environment" (Left "unknown escape '\\q'") (refusedRead plain {envSection = "[(\"b\",\"\"),(\"a\",\"\\q\")]"})
          `andThen` assertEqual "input derivation" (Left ("inputDrvs entry for '" <> TE.decodeUtf8 drvA <> "' specifies no outputs")) (refusedRead plain {inputDrvsSection = "[(\"" <> drvA <> "\",[\"out\"]),(\"" <> drvA <> "\",[])]"}),
      runTest "an input derivation is a derivation that takes an output" $
        assertEqual "not a derivation" (Left ("store path '" <> TE.decodeUtf8 (BS.drop (BS.length "/nix/store/") pathA) <> "' is not a valid derivation path")) (refusedRead plain {inputDrvsSection = "[(\"" <> pathA <> "\",[\"out\"])]"})
          `andThen` assertEqual "no outputs" (Left ("inputDrvs entry for '" <> TE.decodeUtf8 drvA <> "' specifies no outputs")) (refusedRead plain {inputDrvsSection = "[(\"" <> drvA <> "\",[])]"}),
      runTest "an input path is refused in the words an output's path is, whichever it is the path of" $
        assertEqual "input derivation outside" (Left "path '/elsewhere/a.drv' is not in the Nix store") (refusedRead plain {inputDrvsSection = "[(\"/elsewhere/a.drv\",[\"out\"])]"})
          `andThen` assertEqual "input derivation short" (Left "'x' is too short to be a valid store path basename") (refusedRead plain {inputDrvsSection = "[(\"/nix/store/x\",[\"out\"])]"})
          `andThen` assertEqual "source outside" (Left "path '/elsewhere/a' is not in the Nix store") (refusedRead plain {inputSrcsSection = "[\"/elsewhere/a\"]"})
          `andThen` assertEqual "source short" (Left "'x' is too short to be a valid store path basename") (refusedRead plain {inputSrcsSection = "[\"/nix/store/x\"]"}),
      runTest "a structured attributes entry is an object, and is refused in the JSON library's words when it is not, with no path before them" $
        assertEqual "object" (Right ()) (refusedRead plain {envSection = "[(\"__json\",\"{\\\"a\\\":1}\"),(\"out\",\"\")]"})
          `andThen` assertEqual "array" (Left arrayRefusal) (refusedRead plain {envSection = "[(\"__json\",\"[1]\"),(\"out\",\"\")]"})
          `andThen` assertEqual "null" (Left "cannot process __json attribute: [json.exception.type_error.302] type must be object, but is null") (refusedRead plain {envSection = "[(\"__json\",\"null\")]"})
          `andThen` assertEqual "syntax" (Left syntaxRefusal) (refusedRead plain {envSection = "[(\"__json\",\"{\")]"})
          `andThen` assertEqual "stored" (Left arrayRefusal) (readStoredDerivation noFeatures storedPath (atermOf plain {envSection = "[(\"__json\",\"[1]\"),(\"out\",\"\")]"}))
          `andThen` assertEqual "after the order of the environment" (Left "environment variable '__json' does not appear in a sorted order") (refusedRead plain {envSection = "[(\"out\",\"\"),(\"__json\",\"[1]\")]"})
    ]
  where
    arrayRefusal = "cannot process __json attribute: [json.exception.type_error.302] type must be object, but is array"
    syntaxRefusal = "cannot process __json attribute: [json.exception.parse_error.101] parse error at line 1, column 2: syntax error while parsing object key - unexpected end of input; expected string literal"
    storedPath = StorePath "3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y" "m.drv"

-- ---------------------------------------------------------------------------
-- Outputs the reader refuses
-- ---------------------------------------------------------------------------

-- | A fixed output as a derivation file states it: the algorithm of its
-- hash, the method, a digest of the algorithm's size, and the name of the
-- derivation.
data FixedFile = FixedFile !Text !FileIngestionMethod !ByteString !Text
  deriving (Show)

-- | A 'FixedFile' of each algorithm the reader takes and each method, with
-- any digest and any name a store accepts.
genFixedFile :: QC.Gen FixedFile
genFixedFile = do
  (algo, size) <- QC.elements [("md5", 16), ("sha1", 20), ("sha256", 32), ("sha512", 64)]
  FixedFile algo <$> QC.elements [FlatIngestion, NarIngestion] <*> (BS.pack <$> QC.vectorOf size QC.arbitrary) <*> genDrvName

-- | What reading a @.drv@ refuses of an output, in upstream's words and
-- order: an output addressed by its content with no fixed hash (the ca
-- goldens), an impure one, one hashed as text or by Git, a name that is no
-- algorithm, and a hash with no algorithm.  Each experimental feature is
-- off unless a case turns it on: nova-nix implements none, so a feature
-- that is on is refused as one it does not implement.
testDerivationRefusals :: IO [Bool]
testDerivationRefusals = do
  putStrLn "derivation-refusals"
  fixtures <- derivationFixtures
  case fixtures of
    FixturesUnset -> do
      putStrLn ("  SKIP  the content-addressed goldens need " ++ derivationFixturesVar)
      refusalsAgainst []
    FixturesIncomplete dir lacking -> (:) <$> fixturesIncomplete dir lacking <*> refusalsAgainst []
    FixturesAt dir -> mapM (BS.readFile . (dir </>)) ["ca" </> "advanced-attributes.drv", "ca" </> "advanced-attributes-defaults.drv"] >>= refusalsAgainst

-- | The checks of 'testDerivationRefusals', with the content-addressed
-- goldens of upstream's fixtures, none where they are not available.
refusalsAgainst :: [ByteString] -> IO [Bool]
refusalsAgainst goldens = do
  let goldenRefused = assertEqual "golden" (Left (featureOff "ca-derivations" "")) . fromATerm
      -- The first golden alone, which is the one the case that turns the
      -- feature on reads.
      firstGolden check = foldr (andThen . check) Pass (take 1 goldens)
  sequence
    [ runTest "an output addressed by its content with no fixed hash needs ca-derivations" $
        foldr (andThen . goldenRefused) Pass goldens
          `andThen` assertEqual "flat" (Left (featureOff "ca-derivations" "")) (outputRead "\"\",\"sha512\",\"\""),
      runTest "an impure output needs impure-derivations, whether or not it has a path" $
        assertEqual "no path" (Left (featureOff "impure-derivations" "")) (outputRead "\"\",\"r:sha256\",\"impure\"")
          `andThen` assertEqual "path" (Left (featureOff "impure-derivations" "")) (outputRead (quoted fixedPath <> ",\"r:sha256\",\"impure\"")),
      runTest "an output hashed as text needs dynamic-derivations, and one hashed by Git needs git-hashing" $
        assertEqual "text" (Left (featureOff "dynamic-derivations" " (text-hashed derivation output)")) (outputRead ("\"\",\"text:sha256\",\"" <> digestHex <> "\""))
          `andThen` assertEqual "floating text" (Left (featureOff "dynamic-derivations" " (text-hashed derivation output)")) (outputRead "\"\",\"text:sha256\",\"\"")
          `andThen` assertEqual "git" (Left (featureOff "git-hashing" "")) (outputRead ("\"\",\"git:sha1\",\"" <> digestHex <> "\"")),
      runTest "a method's feature is asked for before the algorithm is read, and the algorithm before the hash" $
        assertEqual "text" (Left (featureOff "dynamic-derivations" " (text-hashed derivation output)")) (outputRead "\"\",\"text:frobnicate\",\"impure\"")
          `andThen` assertEqual "algorithm" (Just True) (either (Just . T.isPrefixOf "unknown hash algorithm 'frobnicate'") (const Nothing) (outputRead "\"\",\"r:frobnicate\",\"impure\"")),
      runTest "blake3 is refused for its experimental feature, and a name upstream does not know is not one of its algorithms" $
        assertEqual "blake3" (Left (featureOff "blake3-hashes" "")) (outputRead (quoted fixedPath <> ",\"r:blake3\",\"" <> digestHex <> "\""))
          `andThen` assertEqual "flat blake3" (Left (featureOff "blake3-hashes" "")) (outputRead (quoted fixedPath <> ",\"blake3\",\"\""))
          `andThen` assertEqual
            "unknown"
            (Left "unknown hash algorithm 'sha3', expect 'blake3', 'md5', 'sha1', 'sha256', or 'sha512'")
            (outputRead (quoted fixedPath <> ",\"r:sha3\",\"" <> digestHex <> "\"")),
      runTest "a feature that is on is refused as one nova-nix does not implement, and only the one that is on" $
        assertEqual "ca" (Left (unimplemented "ca-derivations")) (outputReadWith "ca-derivations" "\"\",\"sha512\",\"\"")
          `andThen` firstGolden (assertEqual "ca golden" (Left (unimplemented "ca-derivations")) . readStoredDerivation (parseFeatures "ca-derivations") storedPath)
          `andThen` assertEqual "impure" (Left (unimplemented "impure-derivations")) (outputReadWith "impure-derivations" "\"\",\"r:sha256\",\"impure\"")
          `andThen` assertEqual "text" (Left (unimplemented "dynamic-derivations")) (outputReadWith "dynamic-derivations" ("\"\",\"text:sha256\",\"" <> digestHex <> "\""))
          `andThen` assertEqual "git" (Left (unimplemented "git-hashing")) (outputReadWith "git-hashing" ("\"\",\"git:sha1\",\"" <> digestHex <> "\""))
          `andThen` assertEqual "blake3" (Left (unimplemented "blake3-hashes")) (outputReadWith "blake3-hashes" (quoted fixedPath <> ",\"r:blake3\",\"" <> digestHex <> "\""))
          `andThen` assertEqual "another feature on" (Left (featureOff "ca-derivations" "")) (outputReadWith "impure-derivations dynamic-derivations" "\"\",\"sha512\",\"\"")
          `andThen` assertEqual "text off, another on" (Left (featureOff "dynamic-derivations" " (text-hashed derivation output)")) (outputReadWith "git-hashing" ("\"\",\"text:sha256\",\"" <> digestHex <> "\"")),
      runTest "a hash with no algorithm is refused, and an output with no path and no hash is not read" $
        assertEqual "hash" (Left "hash specified without hash algorithm") (outputRead (quoted fixedPath <> ",\"\",\"" <> digestHex <> "\""))
          `andThen` assertEqual "deferred" (Left "output 'out' is deferred, which is to say it has no path until it is built, and nova-nix does not read a derivation with one") (outputRead "\"\",\"\",\"\""),
      runTest "a fixed output's path must be a store path and its hash a digest of its algorithm's size, refused in the words that say which" $
        assertEqual "path" (Left "'x' is too short to be a valid store path basename") (outputRead ("\"/nix/store/x\",\"r:sha256\",\"" <> digestHex <> "\""))
          `andThen` assertEqual "length" (Left "hash 'abc' has wrong length for hash algorithm 'sha256'") (outputRead (quoted fixedPath <> ",\"r:sha256\",\"abc\""))
          `andThen` assertEqual "alphabet" (Left ("invalid base16 hash '" <> T.replicate 64 "g" <> "', length 0 != expected length 32")) (outputRead (quoted fixedPath <> ",\"sha256\",\"" <> T.replicate 64 "g" <> "\""))
          `andThen` assertEqual "path first" (Left "'x' is too short to be a valid store path basename") (outputRead "\"/nix/store/x\",\"r:sha256\",\"abc\""),
      runTest "an output's path that is no store path is refused in the words of the way it fails, fixed or input-addressed" $
        assertEqual "outside" (Left "path '/elsewhere/x' is not in the Nix store") (pathRead "/elsewhere/x")
          `andThen` assertEqual "the directory" (Left "path '/nix/store' is not in the Nix store") (pathRead "/nix/store")
          `andThen` assertEqual "no separator" (Left "path '/nix/storefront-x' is not in the Nix store") (pathRead "/nix/storefront-x")
          `andThen` assertEqual "empty" (Left "path '' is not in the Nix store") (pathRead "")
          `andThen` assertEqual "short" (Left "'x' is too short to be a valid store path basename") (pathRead "/nix/store/x")
          `andThen` assertEqual "alphabet" (Left "store path basename 'eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-m' contains illegal base-32 character 'e'") (pathRead "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-m")
          `andThen` assertEqual "dash" (Left "'3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y_m' can't name a store path because the hash part is not followed by a '-'") (pathRead "/nix/store/3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y_m")
          `andThen` assertEqual "name" (Left "path '3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y-m!' is not a valid store path: name 'm!' contains illegal character '!'") (pathRead "/nix/store/3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y-m!")
          `andThen` assertEqual "input-addressed" (Left "'x' is too short to be a valid store path basename") (outputRead "\"/nix/store/x\",\"\",\"\""),
      runTest "a file that names a version of the format needs dynamic-derivations, naming the derivation when it is read from a store path, and a version that is not known is a failure of the format" $
        assertEqual "stored" (Left (featureOff "dynamic-derivations" " (derivation 'm', ATerm format version 'xp-dyn-drv')")) (storedRead versioned)
          `andThen` assertEqual "unnamed" (Left (featureOff "dynamic-derivations" " (ATerm format version 'xp-dyn-drv')")) (fromATerm versioned)
          `andThen` assertEqual "on" (Left (unimplemented "dynamic-derivations")) (readStoredDerivation (parseFeatures "dynamic-derivations") storedPath versioned)
          `andThen` assertEqual "unknown" (Left (atPath "unknown derivation ATerm format version 'v2'")) (storedRead "DrvWithVersion(\"v2\",[])")
          `andThen` assertEqual "escaped" (Left (atPath "unknown derivation ATerm format version 'a\"b'")) (storedRead "DrvWithVersion(\"a\\\"b\",[])"),
      runTest "a D followed by neither an e nor an r is no derivation, refused with no path before the words, and any other start is a failure of the format" $
        assertEqual "stored" (Left noDerivation) (storedRead "Dx")
          `andThen` assertEqual "bare" (Left noDerivation) (storedRead "D")
          `andThen` assertEqual "unnamed" (Left noDerivation) (fromATerm "Dx")
          `andThen` assertEqual "a word begun" (Left (atPath "ATerm parse error: expected \"erive(\" at: erive")) (storedRead "Derive")
          `andThen` assertEqual "a version begun" (Left (atPath "ATerm parse error: expected \"rvWithVersion(\" at: r")) (storedRead "Dr")
          `andThen` assertEqual "not a D" (Left (atPath "ATerm parse error: expected 'D' but got '{'")) (storedRead "{}"),
      runTest "a derivation read from a store path has the path put before a failure of its format and before nothing else" $
        assertEqual "format" (Left (atPath "hash specified without hash algorithm")) (storedRead (derivation (quoted fixedPath <> ",\"\",\"" <> digestHex <> "\"")))
          `andThen` assertEqual "malformed" (Left (atPath "ATerm parse error: expected '(' but got end of input")) (storedRead "Derive([")
          `andThen` assertEqual "empty" (Left (atPath "file is empty (possible filesystem corruption)")) (storedRead "")
          `andThen` assertEqual "refusal" (Left (featureOff "ca-derivations" "")) (storedRead (derivation "\"\",\"sha512\",\"\""))
          `andThen` assertEqual "bad hash" (Left "hash 'abc' has wrong length for hash algorithm 'sha256'") (storedRead (derivation (quoted fixedPath <> ",\"r:sha256\",\"abc\"")))
          `andThen` assertEqual "none" (Right ()) (void (storedRead (derivation (quoted fixedPath <> ",\"\",\"\"")))),
      runTest "a fixed output, and an input-addressed one, are read" $
        assertEqual "fixed" (Right [DerivationOutput "out" fixedStorePath "r:sha256" digestHex]) (drvOutputs <$> fromATerm (derivation (quoted fixedPath <> ",\"r:sha256\",\"" <> digestHex <> "\"")))
          `andThen` assertEqual "input-addressed" (Right [DerivationOutput "out" fixedStorePath "" ""]) (drvOutputs <$> fromATerm (derivation (quoted fixedPath <> ",\"\",\"\"")))
          `andThen` assertEqual "spellings" [Right [DerivationOutput "out" fixedStorePath "r:sha256" digestHex] | _ <- spellings] [drvOutputs <$> fromATerm (derivation (quoted fixedPath <> ",\"r:sha256\",\"" <> spelling <> "\"")) | spelling <- spellings],
      -- The reader holds a fixed output to the path its content address
      -- makes for the derivation's name, when the name is known.
      runTest "a fixed output read from a store path is at the path its content address makes for the derivation's name, and is refused anywhere else" $
        case (madePath NarIngestion, madePath FlatIngestion) of
          (Right recursivePath, Right flatPath) ->
            let readAt method path hash = storedRead (derivation (quoted (pathText path) <> ",\"" <> method <> "\",\"" <> hash <> "\""))
                misplaced path = Left (atPath ("derivation output 'out' has path '" <> pathText path <> "', which does not match its content address"))
             in assertEqual "recursive" (Right [DerivationOutput "out" recursivePath "r:sha256" digestHex]) (drvOutputs <$> readAt "r:sha256" recursivePath digestHex)
                  `andThen` assertEqual "flat" (Right [DerivationOutput "out" flatPath "sha256" digestHex]) (drvOutputs <$> readAt "sha256" flatPath digestHex)
                  `andThen` assertEqual "the other method's" (misplaced flatPath) (void (readAt "r:sha256" flatPath digestHex))
                  `andThen` assertEqual "another name's" (misplaced fixedStorePath) (void (readAt "r:sha256" fixedStorePath digestHex))
                  `andThen` assertEqual "another hash's" (misplaced recursivePath) (void (readAt "r:sha256" recursivePath (T.replicate 64 "0")))
                  `andThen` assertEqual "unnamed" (Right ()) (void (fromATerm (derivation (quoted (pathText fixedStorePath) <> ",\"r:sha256\",\"" <> digestHex <> "\""))))
          (Left err, _) -> Fail err
          (_, Left err) -> Fail err,
      -- Upstream reads a hash without a prefix by its length, and hashes
      -- and writes it in base 16.
      runTestM "a fixed output's hash reads as the same output in base 16, nix32 and base64, whatever its algorithm and method" $ do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} (QC.forAll genFixedFile readsInAnySpelling)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      -- The path is made from the digest, in whatever spelling it is read.
      runTest "a fixed output's hash is read in each spelling a hash takes and held in base 16, and the path is checked against it" $
        case madePath FlatIngestion of
          Right flatPath ->
            foldr
              (\spelling rest -> assertEqual ("spelling " <> spelling) (Right [DerivationOutput "out" flatPath "sha256" digestHex]) (drvOutputs <$> storedRead (derivation (quoted (pathText flatPath) <> ",\"sha256\",\"" <> spelling <> "\""))) `andThen` rest)
              Pass
              spellings
          Left err -> Fail err
    ]
  where
    outputRead fields = fromATerm (derivation fields)
    pathRead path = outputRead (quoted path <> ",\"r:sha256\",\"" <> digestHex <> "\"")
    storedRead = readStoredDerivation noFeatures storedPath
    spellings = [digestHex, digestNix32, digestBase64]
    -- A fixed output at the path its content address makes reads as the
    -- same output holding the digest in base 16, whichever spelling of the
    -- digest the file uses, whether or not the read knows the derivation's
    -- name to hold the path to.
    readsInAnySpelling (FixedFile algo method digest name) = case makeFixedOutputPath name algo method digest of
      Left err -> QC.counterexample (show err) False
      Right path ->
        let field = fileIngestionPrefix method <> algo
            expected = Right [DerivationOutput "out" path field (bytesToHexText digest)]
            file spelling = derivation (quoted (pathText path) <> ",\"" <> field <> "\",\"" <> spelling <> "\"")
            stored = StorePath (T.replicate 32 "0") (name <> ".drv")
            readUnder spelling =
              QC.counterexample (T.unpack spelling) $
                (drvOutputs <$> readStoredDerivation noFeatures stored (file spelling)) QC.=== expected
                  QC..&&. (drvOutputs <$> fromATerm (file spelling)) QC.=== expected
         in QC.conjoin (map readUnder [bytesToHexText digest, Nix32.encode digest, B64.encode digest])
    pathText = storePathToText defaultStoreDir
    -- The path a fixed output of the derivation named m, fixed to
    -- 'digestHex' by the method given, is at.
    madePath method = do
      digest <- maybe (Left "the digest is not base 16") Right (hexToBytes digestHex)
      either (Left . T.pack . show) Right (makeFixedOutputPath "m" "sha256" method digest)
    storedPath = StorePath "3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y" "m.drv"
    versioned = "DrvWithVersion(\"xp-dyn-drv\"," <> BS.drop (BS.length "Derive(") (derivation (quoted fixedPath <> ",\"\",\"\""))
    atPath err = "error parsing derivation '/nix/store/3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y-m.drv': " <> err
    noDerivation = "derivation does not start with 'Derive' or 'DrvWithVersion'"
    outputReadWith features fields = readStoredDerivation (parseFeatures features) storedPath (derivation fields)
    derivation fields = "Derive([(\"out\"," <> TE.encodeUtf8 fields <> ")],[],[],\"my-system\",\"/bin/bash\",[],[(\"out\",\"\")])"
    quoted path = "\"" <> path <> "\""
    fixedPath = "/nix/store/3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y-m"
    fixedStorePath = StorePath "3zjkafzyrkj5v2ipdaryfpsmsrgp5s1y" "m"
    unimplemented feature = "experimental Nix feature '" <> feature <> "' is enabled, but nova-nix does not implement it"
    featureOff feature reason = "experimental Nix feature '" <> feature <> "' is disabled" <> reason <> "; add '--extra-experimental-features " <> feature <> "' to enable it"

-- ---------------------------------------------------------------------------
-- The command line
-- ---------------------------------------------------------------------------

-- | What @derivation show@ takes on the command line.
testDerivationShowArgs :: IO [Bool]
testDerivationShowArgs = do
  putStrLn "derivation-show-args"
  sequence
    [ runTest "derivation show takes a target, -A, and --recursive under both spellings" $
        assertEqual "path" (Right (Cli.CmdDerivationShow (Cli.TargetFile "f.nix") Nothing Cli.TargetDerivation Cli.IndentedOnTerminal)) (parsed ["derivation", "show", "f.nix"])
          `andThen` assertEqual "expr" (Right (Cli.CmdDerivationShow (Cli.TargetExpr "1") (Just "a") Cli.DerivationClosure Cli.IndentedOnTerminal)) (parsed ["derivation", "show", "-r", "--expr", "1", "-A", "a"])
          `andThen` assertEqual "long" (parsed ["derivation", "show", "-r", "f.nix"]) (parsed ["derivation", "show", "f.nix", "--recursive"]),
      runTest "the later of --pretty and --no-pretty sets the layout" $
        assertEqual "pretty last" (Right Cli.Indented) (layoutOf ["derivation", "show", "--no-pretty", "--pretty", "--expr", "1"])
          `andThen` assertEqual "no-pretty last" (Right Cli.Compact) (layoutOf ["derivation", "show", "--pretty", "--no-pretty", "--expr", "1"]),
      runTest "--impure is derivation show's alone, and the later of it and --pure-eval stands" $
        assertEqual "neither" (Right Cli.PurityNotFlagged) (purityOf ["derivation", "show", "--expr", "1"])
          `andThen` assertEqual "impure last" (Right Cli.FlaggedImpure) (purityOf ["derivation", "show", "--pure-eval", "--impure", "--expr", "1"])
          `andThen` assertEqual "pure last" (Right Cli.FlaggedPure) (purityOf ["derivation", "show", "--impure", "--pure-eval", "--expr", "1"])
          `andThen` assertEqual "eval" (Left "unknown eval flag: --impure") (parsed ["eval", "--impure", "--expr", "1"])
          `andThen` assertEqual "build" (Left "unknown build flag: --impure") (parsed ["build", "--impure", "--expr", "1"]),
      runTest "derivation show of an expression evaluates purely by default, and of a file or a search path entry, as --file does, impurely" $
        assertEqual "expr" (Right True) (purelyByDefault ["derivation", "show", "--expr", "1"])
          `andThen` assertEqual "file" (Right False) (purelyByDefault ["derivation", "show", "f.nix"])
          `andThen` assertEqual "search path" (Right False) (purelyByDefault ["derivation", "show", "<nixpkgs>", "-A", "hello"])
          `andThen` assertEqual "eval" (Right False) (purelyByDefault ["eval", "--expr", "1"])
          `andThen` assertEqual "build" (Right False) (purelyByDefault ["build", "--expr", "1"]),
      runTest "derivation show takes no --json, and no other command takes --recursive" $
        assertEqual "json" (Left "unknown derivation show flag: --json") (parsed ["derivation", "show", "--json", "--expr", "1"])
          `andThen` assertEqual "trust" (Left "unknown trust flag: -r") (parsed ["trust", "-r", "--expr", "1"])
          `andThen` assertEqual "print-dev-env" (Left "unknown print-dev-env flag: --recursive") (parsed ["print-dev-env", "--recursive", "--expr", "1"]),
      runTest "derivation names its subcommand, and answers --help" $
        assertEqual "none" (Left "derivation: expected a subcommand (show)") (parsed ["derivation"])
          `andThen` assertEqual "unknown" (Left "unknown derivation subcommand: list (expected: show)") (parsed ["derivation", "list"])
          `andThen` assertEqual "target" (Left "derivation show requires a PATH, <NAME>, - or --expr EXPR") (parsed ["derivation", "show"])
          `andThen` assertEqual "help" (Right Cli.CmdHelp) (parsed ["derivation", "--help"])
    ]
  where
    parsed args = Cli.optCommand <$> Cli.parseArgs args
    purityOf args = Cli.optPurity <$> Cli.parseArgs args
    purelyByDefault args = Cli.evaluatesPurelyByDefault <$> parsed args
    layoutOf args =
      parsed args >>= \case
        Cli.CmdDerivationShow _ _ _ layout -> Right layout
        _ -> Left "not derivation show"
