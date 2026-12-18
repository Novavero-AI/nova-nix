{-# LANGUAGE LambdaCase #-}

-- | Tests of derivations, their ATerm and structured attributes, and the
-- build environments develop captures from them.
module Test.Derivation
  ( testDerivation,
    testBatchG,
    testDerivationWrapper,
    testFetchurl,
    testStructuredAttrs,
    testFromATerm,
    testInputAddressed,
    testDerivationType,
    testDevelopCapture,
    testDevelopEnvironment,
    testDevelopShell,
  )
where

import Control.Monad ((>=>))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (toLower)
import Data.Either (isLeft, isRight)
import Data.List (find, sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Builder (BuilderSpawn (..))
import qualified Nix.Cli.Args as Cli
import Nix.Derivation (Derivation (..), DerivationOutput (..), DerivationType (..), DrvFile, Machine (..), Platform (..), X86_64Level (..), currentPlatform, derivationType, drvFileATerm, drvFileDerivation, drvFilePath, extraPlatforms, fixedOutput, fixedOutputModulo, fromATerm, inputAddressed, plainMachine, platformToText, textToPlatform, toATerm, toATermForHash)
import Nix.Derivation.StructuredAttrs (StructuredAttrs (..), decodeStructuredAttrs, encodeStructuredAttrs, renderAttrsShell, stringsAttr, withOutputPlaceholders)
import Nix.Develop.Capture (CaptureFailure (..), OutputObject (..), captureDerivation, captureFailureMessage, environmentOutput, getEnvScriptPath, noEnvironmentMessage)
import Nix.Develop.Environment (AttrsFiles (..), BuildEnvironment (..), EnvironmentScript (..), Prompt (..), RcfileRemoval (..), ScriptDirectories (..), ScriptFile (..), Shell (..), ShellMode (..), Variable (..), buildEnvironmentJson, environmentScript, environmentSystem, escapeShellArgAlways, ignoreVars, parseBuildEnvironment, renderRcfile)
import Nix.Develop.Shell (EnvironmentBase (..), EnvironmentChanges (..), NameMatching (..), ProcessEnvironment (..), UnreadableVariable (..), bashProgram, nameMatchingFor, rcfileRemovalFor, sameVariable, shellArguments, shellEnvironment, shellModeFor, shellProgramFor, windowsStart)
import Nix.Eval (MonadEval (..), NixValue (..), evalParsed, mkStr, typeName)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.IO (evalBaseEnv, runEvalIO)
import Nix.Hash (hashPlaceholder, makeTextPath, sha256Digest)
import qualified Nix.Hash as Hash
import Nix.Host (Host (..), currentHost)
import Nix.Json (IntegerRange (..), Json (..), JsonBuilder (..), JsonRefusal (..), parseJson, parseJsonBytesInto, parseJsonInto, renderJson)
import Nix.Parser (Parse (..), parseNix)
import Nix.Store (Store (..), closeStore, isValid, openStore, readRecordedDerivations, writeDrv, writeDrvClosure, writeEvalClosure)
import Nix.Store.DB (PathRegistration (..), RegistrationTime (..), Ultimate (..), queryReferences, registerPath)
import Nix.Store.Path (StoreDir (..), StorePath, StoreWriteMode (..), defaultStoreDir, storePathToFilePath, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import qualified System.Info as SI
import qualified System.Process as Proc
import Test.Harness (TestResult (..), andThen, assertEqual, assertEval, assertEvalError, assertEvalFail, assertLeft, assertRight, bytesText, evalDerivationIO, evalNixIO, evalNixIOStoreDir, forceRemoveIfExists, genDrvName, genFixturePath, genJson, genTextOf, runTest, runTestIO, runTestM, simpleTestDrv, spelledDrvPath, testBaseDir, testEvalState, testLogger, testOrigin)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Test harness
-- ---------------------------------------------------------------------------

-- | The bytes of a string value, and nothing for any other value.
stringBytes :: NixValue -> BS.ByteString
stringBytes (VStr bytes _) = bytes
stringBytes _ = BS.empty

-- | Whether a property holds for the cases QuickCheck generates, with
-- QuickCheck's report of the case it fails for.
quickCheckPasses :: (QC.Testable prop) => prop -> IO TestResult
quickCheckPasses property = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} property
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- ---------------------------------------------------------------------------
-- Tests: Derivation (existing)
-- ---------------------------------------------------------------------------

testDerivation :: IO [Bool]
testDerivation = do
  putStrLn "derivation"
  sequence
    [ runTest "current platform is known" $
        case currentPlatform of
          OtherPlatform _ -> Fail "currentPlatform returned OtherPlatform"
          _ -> Pass
    ]

-- ---------------------------------------------------------------------------
-- Tests: Batch G - ATerm serialization
-- ---------------------------------------------------------------------------

testBatchG :: IO [Bool]
testBatchG = do
  putStrLn "derivation/aterm"
  let minimalDrv =
        Derivation
          { drvOutputs = [],
            drvInputDrvs = Map.empty,
            drvInputSrcs = [],
            drvPlatform = X86_64_Linux,
            drvBuilder = "/bin/sh",
            drvArgs = [],
            drvEnv = Map.empty
          }
  let drvWithOutput =
        minimalDrv
          { drvOutputs =
              [ DerivationOutput
                  { doName = "out",
                    doPath = StorePath "abc" "hello",
                    doHashAlgo = "",
                    doHash = ""
                  }
              ]
          }
  let drvWithEnv =
        minimalDrv
          { drvEnv = Map.fromList [("name", "hello"), ("system", "x86_64-linux")]
          }
  sequence
    [ runTest "ATerm minimal" $
        let aterm = toATerm minimalDrv
         in if BS.isPrefixOf "Derive(" aterm && BS.isSuffixOf ")" aterm
              then Pass
              else Fail ("bad ATerm: " <> bytesText aterm),
      runTest "ATerm has output" $
        let aterm = toATerm drvWithOutput
         in if "\"out\"" `BS.isInfixOf` aterm
              then Pass
              else Fail ("missing output in ATerm: " <> bytesText aterm),
      runTest "ATerm env sorted" $
        let aterm = toATerm drvWithEnv
         in -- "name" should come before "system" in sorted order
            case (BS.breakSubstring "\"name\"" aterm, BS.breakSubstring "\"system\"" aterm) of
              ((before1, _), (before2, _)) ->
                if BS.length before1 < BS.length before2
                  then Pass
                  else Fail ("env not sorted in ATerm: " <> bytesText aterm),
      runTest "ATerm string escaping" $
        let drv = minimalDrv {drvEnv = Map.fromList [("msg", "hello\nworld")]}
            aterm = toATerm drv
         in if "\\n" `BS.isInfixOf` aterm
              then Pass
              else Fail ("missing escaped newline: " <> bytesText aterm),
      runTest "ATerm deterministic" $
        assertEqual "deterministic" (toATerm minimalDrv) (toATerm minimalDrv),
      -- platformToText
      runTest "platformToText linux" $
        assertEqual "linux" "x86_64-linux" (platformToText X86_64_Linux),
      runTest "platformToText darwin" $
        assertEqual "darwin" "x86_64-darwin" (platformToText X86_64_Darwin),
      runTest "platformToText aarch64-darwin" $
        assertEqual "aarch64" "aarch64-darwin" (platformToText Aarch64_Darwin),
      runTest "platformToText windows" $
        assertEqual "windows" "x86_64-windows" (platformToText X86_64_Windows),
      runTest "platformToText aarch64-linux" $
        assertEqual "aarch64-linux" "aarch64-linux" (platformToText Aarch64_Linux),
      runTest "platformToText i686" $
        assertEqual "i686" ["i686-linux", "i686-windows"] (map platformToText [I686_Linux, I686_Windows]),
      runTest "platformToText other" $
        assertEqual "other" "riscv64-freebsd" (platformToText (OtherPlatform "riscv64-freebsd")),
      -- The i686 spellings parse to their own constructors, not to
      -- OtherPlatform, or extraPlatforms could never name them.
      runTest "textToPlatform round-trips every named platform" $
        assertEqual
          "round-trip"
          namedPlatforms
          (map (textToPlatform . platformToText) namedPlatforms),
      -- Upstream's default extra-platforms, and nothing more: the x86_64
      -- hosts run their i686 counterpart, every other host runs only itself,
      -- and a machine that runs the program under emulation runs its own
      -- system too.
      runTest "extraPlatforms is the i686 counterpart on x86_64 hosts, and the machine's own system where it emulates the program" $
        assertEqual
          "extra"
          [[I686_Linux], [I686_Windows], [], [], [], [], [], []]
          (map (\platform -> extraPlatforms platform (plainMachine platform)) [X86_64_Linux, X86_64_Windows, X86_64_Darwin, Aarch64_Darwin, Aarch64_Linux, I686_Linux, I686_Windows, Aarch64_Windows])
          `andThen` assertEqual "emulated" [I686_Windows, Aarch64_Windows] (extraPlatforms X86_64_Windows (plainMachine Aarch64_Windows)),
      -- What upstream reads of the machine: WSL1 runs no i686 program, an
      -- x86_64 Linux processor adds each level it reaches, and Rosetta adds
      -- x86_64-darwin on Apple silicon.  Each is read only for the system
      -- upstream reads it on.
      runTest "extraPlatforms leaves i686-linux out under WSL1, adds each x86-64 level on Linux, and x86_64-darwin under Rosetta" $
        let machine = plainMachine X86_64_Linux
            levels = map (\level -> OtherPlatform ("x86_64-v" <> T.pack (show level) <> "-linux")) [1 :: Int .. 3]
         in assertEqual "WSL1" [] (extraPlatforms X86_64_Linux machine {machineWsl1 = True})
              `andThen` assertEqual "levels" (I686_Linux : levels) (extraPlatforms X86_64_Linux machine {machineX86_64Level = X86_64V3})
              `andThen` assertEqual "Rosetta" [X86_64_Darwin] (extraPlatforms Aarch64_Darwin (plainMachine Aarch64_Darwin) {machineRosetta = True})
              `andThen` assertEqual "elsewhere" [] (extraPlatforms Aarch64_Linux (plainMachine Aarch64_Linux) {machineRosetta = True, machineX86_64Level = X86_64V3})
    ]
  where
    namedPlatforms = [X86_64_Linux, X86_64_Darwin, Aarch64_Darwin, X86_64_Windows, Aarch64_Linux, I686_Linux, I686_Windows, Aarch64_Windows]

-- ---------------------------------------------------------------------------
-- Tests: what a program can observe of the derivation wrapper
-- ---------------------------------------------------------------------------

-- | What a program can observe of @derivation@ beyond the attributes
-- 'testBatchH' reads, each expected value written out: the name the
-- pattern binds, which builtin forces @outputs@ and in what order, how the
-- layers of the result replace each other, and the arguments' own values
-- in the result.  The parity job probes the same things against upstream's
-- nix-instantiate (test/data/derivation-probes.txt).
testDerivationWrapper :: IO [Bool]
testDerivationWrapper = do
  putStrLn "derivation/wrapper"
  tmpBase <- getTemporaryDirectory
  let required = "name = \"w\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; "
      drv fields = "derivation { " <> required <> fields <> " }"
      atWhnf fields = "builtins.seq (" <> drv fields <> ") null"
      throwing = drv "outputs = [ \"out\" \"dev\" ]; x = throw \"forced\";"
  sequence
    [ runTest "toXML shows the name the pattern binds" $
        assertEval
          "xml"
          "builtins.toXML derivation"
          (mkStr "<?xml version='1.0' encoding='utf-8'?>\n<expr>\n  <function>\n    <attrspat ellipsis=\"1\" name=\"drvAttrs\">\n      <attr name=\"outputs\" />\n    </attrspat>\n  </function>\n</expr>\n"),
      -- map's error rather than head's: map forces outputs first.
      runTest "map forces outputs before head does" $
        assertEvalError "map" (atWhnf "outputs = \"out\";") "expected a list but found a string: \"out\"",
      runTest "listToAttrs forces the output names first to last" $
        assertEvalError "first" (atWhnf "outputs = [ (throw \"the first\") \"out\" (throw \"the last\") ];") "the first",
      runTest "every output name is forced with the derivation" $
        assertEvalError "last" (atWhnf "outputs = [ \"out\" (throw \"the last\") ];") "the last",
      runTest "an argument that throws stays unforced through the result's attributes" $
        assertEval
          "spine"
          ("let d = " <> throwing <> "; in builtins.toJSON [ (builtins.attrNames d) (map (o: o.outputName) d.all) d.dev.type (builtins.attrNames d.drvAttrs) ]")
          (mkStr "[[\"all\",\"builder\",\"dev\",\"drvAttrs\",\"drvPath\",\"name\",\"out\",\"outPath\",\"outputName\",\"outputs\",\"system\",\"type\",\"x\"],[\"out\",\"dev\"],\"derivation\",[\"builder\",\"name\",\"outputs\",\"system\",\"x\"]]"),
      -- A closure to walk needs the store to say its .drv files are valid,
      -- which pure evaluation has none to ask.
      runTest "a derivation that takes a .drv's closure is refused by pure evaluation, in words that say what it lacks" $
        assertEvalError
          "pure-closure"
          ("(" <> drv "dep = builtins.appendContext \"y\" { \"/nix/store/00000000000000000000000000000000-a.drv\" = { allOutputs = true; }; };" <> ").drvPath")
          "derivation: cannot check /nix/store/00000000000000000000000000000000-a.drv - pure evaluation has no store to say whether it is valid (all-outputs references need the IO evaluator)",
      -- == forces both sides, then takes one value as equal to itself, so a
      -- function is equal only to itself.  Under the IO evaluator, which
      -- keeps a forced binding's value as upstream's does, where the pure
      -- one evaluates args again at each use.
      runTestIO
        "the arguments' values reach the result unchanged"
        tmpBase
        ("let args = { " <> required <> "f = y: y; }; d = derivation args; in builtins.intersectAttrs { f = null; } d == builtins.intersectAttrs { f = null; } args")
        (VBool True),
      runTest "the result's own attributes replace the outputs' and the arguments'" $
        assertEval
          "layers"
          ("let d = " <> drv "outputs = [ \"out\" \"all\" ]; type = \"t\"; all = 1; out = 6;" <> "; in builtins.toJSON [ d.type (builtins.isList d.all) d.out.outputName d.drvAttrs.type d.drvAttrs.all ]")
          (mkStr "[\"derivation\",true,\"out\",\"t\",1]")
    ]

-- ---------------------------------------------------------------------------
-- Tests: <nix/fetchurl.nix>
-- ---------------------------------------------------------------------------

-- | The bundled @<nix/fetchurl.nix>@, whose arguments are fixed by
-- nixpkgs' bootstrap and whose derivation is named by a store path every
-- Nix computes alike: the arguments it takes, the order it takes the hash
-- arguments in, the attributes it hands to @derivation@ for each way of
-- calling it, and the .drv paths those make.  The file's text is inlined
-- in each expression, so the pure evaluator, whose store directory is the
-- one a .drv path is pinned at, evaluates it.
testFetchurl :: IO [Bool]
testFetchurl = do
  putStrLn "derivation/fetchurl"
  file <- TE.decodeUtf8 <$> BS.readFile ("data" </> "nix" </> "fetchurl.nix")
  let url = "https://example.org/dir/file.tar.gz"
      call args = "(" <> file <> ") { url = \"" <> url <> "\"; " <> args <> " }"
      withoutContext expr = "builtins.unsafeDiscardStringContext " <> expr
      drvPathIs label args expected =
        runTest label (assertEval label (withoutContext ("(" <> call args <> ").drvPath")) (mkStr expected))
      attrsAre label args expected =
        runTest label (assertEval label ("builtins.toJSON (" <> call args <> ").drvAttrs") (mkStr expected))
      hashIs label args expected =
        runTest label (assertEval label ("let d = (" <> call args <> ").drvAttrs; in builtins.toJSON [ d.outputHash d.outputHashAlgo ]") (mkStr expected))
      -- The attributes in the order toJSON writes them: the mode, whether
      -- the file is executable and whether it is unpacked, the name, and
      -- the hash with its algorithm.
      fetched mode executable unpack name hash algo =
        "{\"builder\":\"builtin:fetchurl\",\"executable\":"
          <> executable
          <> ",\"impureEnvVars\":[\"http_proxy\",\"https_proxy\",\"ftp_proxy\",\"all_proxy\",\"no_proxy\"],\"name\":\""
          <> name
          <> "\",\"outputHash\":\""
          <> hash
          <> "\",\"outputHashAlgo\":\""
          <> algo
          <> "\",\"outputHashMode\":\""
          <> mode
          <> "\",\"preferLocalBuild\":true,\"system\":\"builtin\",\"unpack\":"
          <> unpack
          <> ",\"url\":\""
          <> url
          <> "\",\"urls\":[\""
          <> url
          <> "\"]}"
      -- sha256, sha512, sha1 and md5 are the digests of no bytes under each
      -- algorithm, and sri is another sha256 digest in SRI form, so a result
      -- names the argument it came from.
      sri = "sha256-47DEQpj8HBSKTXA6xJbgU1CNMmz7W08F06XOTYP1hmM="
      sha256 = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
      sha512 = "cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e"
      sha1 = "da39a3ee5e6b4b0d3255bfef95601890afd80709"
      md5 = "d41d8cd98f00b204e9800998ecf8427e"
      every = "hash = \"" <> sri <> "\"; sha512 = \"" <> sha512 <> "\"; sha1 = \"" <> sha1 <> "\"; md5 = \"" <> md5 <> "\"; sha256 = \"" <> sha256 <> "\";"
      pair hash algo = "[\"" <> hash <> "\",\"" <> algo <> "\"]"
  sequence
    [ runTest "the arguments are the ones nixpkgs passes, and url is the one required" $
        assertEval
          "formals"
          ("builtins.toJSON (builtins.functionArgs (" <> file <> "))")
          (mkStr "{\"executable\":true,\"hash\":true,\"impure\":true,\"md5\":true,\"name\":true,\"outputHash\":true,\"outputHashAlgo\":true,\"sha1\":true,\"sha256\":true,\"sha512\":true,\"system\":true,\"unpack\":true,\"url\":false}"),
      attrsAre
        "a sha256 digest is a flat fetch of the file"
        ("sha256 = \"" <> sha256 <> "\";")
        (fetched "flat" "false" "false" "file.tar.gz" sha256 "sha256"),
      attrsAre
        "unpack makes the hash a NAR's"
        ("unpack = true; sha256 = \"" <> sha256 <> "\";")
        (fetched "recursive" "false" "true" "file.tar.gz" sha256 "sha256"),
      attrsAre
        "executable makes the hash a NAR's"
        ("executable = true; sha256 = \"" <> sha256 <> "\";")
        (fetched "recursive" "true" "false" "file.tar.gz" sha256 "sha256"),
      attrsAre
        "a name replaces the one the url gives"
        ("name = \"renamed\"; sha256 = \"" <> sha256 <> "\";")
        (fetched "flat" "false" "false" "renamed" sha256 "sha256"),
      attrsAre
        "an SRI hash names its algorithm itself"
        ("hash = \"" <> sri <> "\";")
        (fetched "flat" "false" "false" "file.tar.gz" sri ""),
      attrsAre
        "no hash is the empty sha256 one"
        ""
        (fetched "flat" "false" "false" "file.tar.gz" "" "sha256"),
      hashIs "hash is chosen over every other argument" every (pair sri ""),
      hashIs "sha512 is chosen over sha1, md5 and sha256" ("sha512 = \"" <> sha512 <> "\"; sha1 = \"" <> sha1 <> "\"; md5 = \"" <> md5 <> "\"; sha256 = \"" <> sha256 <> "\";") (pair sha512 "sha512"),
      hashIs "sha1 is chosen over md5 and sha256" ("sha1 = \"" <> sha1 <> "\"; md5 = \"" <> md5 <> "\"; sha256 = \"" <> sha256 <> "\";") (pair sha1 "sha1"),
      hashIs "md5 is chosen over sha256" ("md5 = \"" <> md5 <> "\"; sha256 = \"" <> sha256 <> "\";") (pair md5 "md5"),
      hashIs "an outputHash and an outputHashAlgo replace the choice" (every <> " outputHash = \"" <> sha1 <> "\"; outputHashAlgo = \"sha1\";") (pair sha1 "sha1"),
      hashIs "an outputHash alone keeps the algorithm the other arguments choose" ("outputHash = \"" <> sha1 <> "\"; sha512 = \"" <> sha512 <> "\";") (pair sha1 "sha512"),
      -- Each argument is looked at only when the stronger ones are empty,
      -- as an impure fetch, which reads none of them, relies on.
      hashIs
        "a hash leaves the other digest arguments unforced"
        ("hash = \"" <> sri <> "\"; sha512 = throw \"forced\"; sha1 = throw \"forced\"; md5 = throw \"forced\"; sha256 = throw \"forced\";")
        (pair sri ""),
      attrsAre
        "an impure fetch has no hash and reads none of the hash arguments"
        "impure = true; sha256 = throw \"forced\";"
        ("{\"__impure\":true,\"builder\":\"builtin:fetchurl\",\"executable\":false,\"impureEnvVars\":[\"http_proxy\",\"https_proxy\",\"ftp_proxy\",\"all_proxy\",\"no_proxy\"],\"name\":\"file.tar.gz\",\"outputHashMode\":\"flat\",\"preferLocalBuild\":true,\"system\":\"builtin\",\"unpack\":false,\"url\":\"" <> url <> "\",\"urls\":[\"" <> url <> "\"]}"),
      runTest "the system argument does not change the derivation" $
        assertEval
          "system"
          (withoutContext ("(" <> call ("system = \"x86_64-linux\"; sha256 = \"" <> sha256 <> "\";") <> ").drvPath") <> " == " <> withoutContext ("(" <> call ("sha256 = \"" <> sha256 <> "\";") <> ").drvPath"))
          (VBool True),
      drvPathIs "the .drv of a sha256 flat fetch" ("sha256 = \"" <> sha256 <> "\";") "/nix/store/ibhb5l5phsl2jjs4kkvpax40rqaiigg8-file.tar.gz.drv",
      drvPathIs "the .drv of an unpacked fetch" ("unpack = true; sha256 = \"" <> sha256 <> "\";") "/nix/store/vvqmadrfnkgqkifbd65sb799c83b11pc-file.tar.gz.drv",
      drvPathIs "the .drv of an executable fetch" ("executable = true; sha256 = \"" <> sha256 <> "\";") "/nix/store/awvkapb2jzsjv7h6vvmz8pc11zwbbfpi-file.tar.gz.drv",
      drvPathIs "the .drv of a named fetch" ("name = \"renamed\"; sha256 = \"" <> sha256 <> "\";") "/nix/store/ajnaxly25ygyghji1r60q4n8bhmgaxvc-renamed.drv",
      drvPathIs "the .drv of a fetch held to an SRI hash" ("hash = \"" <> sri <> "\";") "/nix/store/mr906p64mxs5nzr64h02127f96gpjg3s-file.tar.gz.drv",
      drvPathIs "the .drv of a fetch held to an md5 digest" ("md5 = \"" <> md5 <> "\";") "/nix/store/wid656b0fdqpdakq3m9gwzww3jf387mn-file.tar.gz.drv",
      drvPathIs "the .drv of a fetch held to a sha1 digest" ("sha1 = \"" <> sha1 <> "\";") "/nix/store/67khjlrvijfnqhvr41m029kqynp2pfbi-file.tar.gz.drv",
      drvPathIs "the .drv of a fetch held to a sha512 digest" ("sha512 = \"" <> sha512 <> "\";") "/nix/store/n7miw343knqrj0qzxg24dvwyf4m6jl71-file.tar.gz.drv"
    ]

-- ---------------------------------------------------------------------------
-- Tests: structured attributes and the JSON they travel as
-- ---------------------------------------------------------------------------

-- | @__structuredAttrs@ end to end on the evaluation side, and the JSON
-- rules the evaluator and builder share.  Every drvPath, rendering and
-- @.attrs.sh@ expected here was read off Nix 2.33.2 (nix-instantiate and
-- a build on aarch64-darwin), whose code for each is 2.24.9's.
testStructuredAttrs :: IO [Bool]
testStructuredAttrs = do
  putStrLn "derivation/structured-attrs"
  tmpBase <- getTemporaryDirectory
  let base = "name = \"sa\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; __structuredAttrs = true; "
      structured attrs = "(derivation { " <> base <> attrs <> " })"
      withoutContext expr = "builtins.unsafeDiscardStringContext " <> expr
      drvPathIs label attrs expected =
        runTest label (assertEval label (withoutContext (structured attrs <> ".drvPath")) (mkStr expected))
      dependency = "let d = derivation { name = \"d\"; system = \"x\"; builder = \"b\"; }; in "
  envResult <- evalDerivationIO tmpBase (structured "outputs = [ \"out\" \"dev\" \"lib\" ];")
  -- A file for the outPath that is a path, copied to the store as upstream
  -- copies it: "hello\n" named x is m5zd3qj7...-x there.
  let jsonDir = tmpBase </> "nova-nix-test-json-outpath"
  createDirectoryIfMissing True jsonDir
  BS.writeFile (jsonDir </> "x") "hello\n"
  copiedOutPath <- evalNixIO jsonDir "builtins.unsafeDiscardStringContext (builtins.toJSON { outPath = ./x; })"
  lengthOfPath <- evalNixIO jsonDir "builtins.stringLength ./x"
  substringOfPath <- evalNixIO jsonDir "builtins.substring 11 32 ./x"
  substringContext <- evalNixIO jsonDir "builtins.hasContext (builtins.substring 11 32 ./x)"
  discardedPath <- evalNixIO jsonDir "builtins.unsafeDiscardStringContext ./x"
  discardedContext <- evalNixIO jsonDir "builtins.hasContext (builtins.unsafeDiscardStringContext ./x)"
  copiedContext <- evalNixIO jsonDir "builtins.attrNames (builtins.getContext (builtins.toJSON { outPath = ./x; })) == [ \"/nix/store/m5zd3qj7c4bs4g5d8hqvs5pc5xicclfg-x\" ]"
  -- The IO evaluator, because it is the one with a store to copy into.
  uncopiedPath <- evalNixIO jsonDir "builtins.toJSON { __toString = s: ./x; }"
  uncopiedNested <- evalNixIO jsonDir "builtins.toJSON { __toString = s: { outPath = ./x; }; }"
  removeDirectoryRecursive jsonDir
  let jsonDirPath = mkStr ("\"" <> canonPathValue (T.pack (jsonDir </> "x")) <> "\"")
  sequence
    [ drvPathIs
        "a nested set and a mixed list are one JSON object"
        "nested = { a = 1; b = { c = [ \"x\" \"y\" ]; }; \"with space\" = true; }; list = [ \"a\" \"b c\" 1 2.5 null true false ];"
        "/nix/store/rkxyljjwm2miccr3ffbkvgm7fzmjqddg-sa.drv",
      drvPathIs
        "scalars render as nlohmann renders them"
        "i = 42; neg = -7; f = 1.0; f2 = 0.1; big = 1.0e20; small = 1.0e-7; b = true; n = null; s = \"str\\n\\t\\\"q\\\"\\\\\";"
        "/nix/store/hgzhpjmp6cpjj0r768xp982an303rh2q-sa.drv",
      drvPathIs
        "member names order by their bytes"
        "\"\233\" = 1; \"Z\" = 2; \"a\" = 3; \"_\" = 4; \"1x\" = 5;"
        "/nix/store/s2aaxxxqvmdh95wqq3sa75fqal0nv2vf-sa.drv",
      drvPathIs "a kept null is a JSON null" "n = null;" "/nix/store/r3880xygjwsqk8a4xiq8zrbhpanlf9a3-sa.drv",
      drvPathIs
        "__ignoreNulls leaves a null out of the object"
        "n = null; __ignoreNulls = true;"
        "/nix/store/cms7b67rf9bn7b376f64i05v1cw2chrh-sa.drv",
      drvPathIs
        "a placeholder stays a placeholder in the object"
        "here = builtins.placeholder \"out\";"
        "/nix/store/2iqn1i3rl4x9ll8a6j46k1rkk9c3fkd5-sa.drv",
      drvPathIs
        "a fixed-output derivation keeps its hash fields in the object"
        "outputHash = \"sha256-47DEQpj8HBSKTXA6xJbgU1CNMmz7W08F06XOTYP1hmM=\"; outputHashMode = \"flat\"; outputHashAlgo = \"sha256\";"
        "/nix/store/dp6sib5psffrm1krca5l9wn9nshspn7f-sa.drv",
      drvPathIs
        "a set under outputChecks is passed as it is"
        "outputChecks.out = { allowedReferences = [ ]; maxSize = 100; };"
        "/nix/store/xzkk2dxqm69akjjshlvk45s8yd6y1dbn-sa.drv",
      runTest "__structuredAttrs = false keeps one variable per attribute" $
        assertEval
          "sa-false"
          (withoutContext "(derivation { name = \"sa\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; __structuredAttrs = false; x = [ \"a\" \"b\" ]; }).drvPath")
          (mkStr "/nix/store/i9rm0fa7pbzrbrsaakninfa4232wmj7c-sa.drv"),
      runTest "every output of a structured derivation gets upstream's path" $
        assertEval
          "sa-outputs"
          (withoutContext (structured "outputs = [ \"out\" \"dev\" \"lib\" ];" <> ".dev.outPath"))
          (mkStr "/nix/store/jfnikb9k7953srg5mlp3mccmqaijvxyy-sa-dev"),
      runTest "the environment holds __json and the outputs, nothing else" $
        assertRight "sa-env" envResult $ \drv ->
          assertEqual
            "sa-env"
            [ ("__json", "{\"builder\":\"/bin/sh\",\"name\":\"sa\",\"outputs\":[\"out\",\"dev\",\"lib\"],\"system\":\"x86_64-linux\"}"),
              ("dev", "/nix/store/jfnikb9k7953srg5mlp3mccmqaijvxyy-sa-dev"),
              ("lib", "/nix/store/zpjd7d2l5jqzynv3377a36nk6rzb5il4-sa-lib"),
              ("out", "/nix/store/bs6ppbphi38qlbjfz67pfk86sx7l4vks-sa")
            ]
            (Map.toList (drvEnv drv)),
      -- toJSON's rules for a set, which the object above shares.
      runTest "toJSON of a set with outPath converts the outPath value, not its string" $
        assertEval "json-outpath-int" "builtins.toJSON { outPath = 1; }" (mkStr "1")
          `andThen` assertEval "json-outpath-set" "builtins.toJSON { outPath = { a = 1; }; }" (mkStr "{\"a\":1}")
          `andThen` assertEval "json-outpath-list" "builtins.toJSON { outPath = [ 1 { outPath = 2; } ]; }" (mkStr "[1,2]")
          `andThen` assertEval "json-outpath-null" "builtins.toJSON { outPath = null; }" (mkStr "null"),
      runTest "toJSON of a set whose outPath is a path copies it to the store, with context" $
        assertRight "json-outpath-path" copiedOutPath (assertEqual "json-outpath-path" (mkStr "\"/nix/store/m5zd3qj7c4bs4g5d8hqvs5pc5xicclfg-x\""))
          `andThen` assertRight "json-outpath-path-context" copiedContext (assertEqual "json-outpath-path-context" (VBool True)),
      runTest "a builtin taking a string copies a path to the store first" $
        assertRight "strlen-path" lengthOfPath (assertEqual "strlen-path" (VInt 45))
          `andThen` assertRight "substring-path" substringOfPath (assertEqual "substring-path-text" "m5zd3qj7c4bs4g5d8hqvs5pc5xicclfg" . stringBytes)
          `andThen` assertRight "substring-path-context" substringContext (assertEqual "substring-path-context" (VBool True))
          `andThen` assertRight "discard-path" discardedPath (assertEqual "discard-path" (mkStr "/nix/store/m5zd3qj7c4bs4g5d8hqvs5pc5xicclfg-x"))
          `andThen` assertRight "discard-path-context" discardedContext (assertEqual "discard-path-context" (VBool False)),
      runTest "toJSON of a __toString set returning a path keeps the path's own text, uncopied" $
        assertRight "json-tostring-path" uncopiedPath (assertEqual "json-tostring-path" jsonDirPath)
          `andThen` assertRight "json-tostring-nested" uncopiedNested (assertEqual "json-tostring-nested" jsonDirPath),
      runTest "toJSON of a __toString set returning a string keeps its context" $
        let json = "(builtins.toJSON { __toString = s: \"${d}\"; })"
         in assertEval "json-tostring-string" (dependency <> withoutContext json) (mkStr "\"/nix/store/74ii7m3ms7x609g9mcy8j52jfvpdizcp-d\"")
              `andThen` assertEval
                "json-tostring-context"
                (dependency <> "builtins.getContext " <> json <> " == { \"/nix/store/nzvhjdd45mdh8mkqm4vz4hdqsjrvkm8j-d.drv\" = { outputs = [ \"out\" ]; }; }")
                (VBool True),
      runTest "toJSON of a __toString set returning an integer is an error, not a coercion" $
        assertEvalFail "json-tostring-int" "builtins.toJSON { __toString = s: 1; }",
      drvPathIs
        "a structured attribute's outPath and __toString follow toJSON's rules"
        "o = { outPath = { inner = 1; }; }; i = { outPath = 1; }; t = { __toString = s: \"str\"; };"
        "/nix/store/rz7pfawzsr1a5ig11s1xssbsc2mxys9b-sa.drv",
      runTest "toJSON escapes backspace and form feed by name" $
        assertEval
          "json-bf"
          "builtins.toJSON (builtins.fromJSON \"\\\"\\\\u0008\\\\u000c\\\\u0001\\\"\")"
          (mkStr "\"\\b\\f\\u0001\""),
      runTest "__structuredAttrs must be a boolean" $
        assertEvalFail "sa-flag" "(derivation { name = \"sa\"; system = \"x\"; builder = \"b\"; __structuredAttrs = \"yes\"; }).drvPath",
      runTest "a structured system may not refer to a store path" $
        assertEvalError
          "sa-system-ctx"
          (dependency <> "(derivation { name = \"sa\"; builder = \"/bin/sh\"; __structuredAttrs = true; system = \"${d}\"; }).drvPath")
          "the string '/nix/store/74ii7m3ms7x609g9mcy8j52jfvpdizcp-d' is not allowed to refer to a store path (such as '/nix/store/nzvhjdd45mdh8mkqm4vz4hdqsjrvkm8j-d.drv^out')",
      runTest "a structured output name may not refer to a store path" $
        assertEvalError
          "sa-output-ctx"
          (dependency <> structured "outputs = [ \"out\" \"${d}\" ];" <> ".drvPath")
          "the string '/nix/store/74ii7m3ms7x609g9mcy8j52jfvpdizcp-d' is not allowed to refer to a store path (such as '/nix/store/nzvhjdd45mdh8mkqm4vz4hdqsjrvkm8j-d.drv^out')",
      runTest "a structured builder must be a string, not a value coerced to one" $
        assertEvalError
          "sa-builder"
          "(derivation { name = \"sa\"; system = \"x\"; __structuredAttrs = true; builder = 1; }).drvPath"
          "expected a string but found an integer: 1",
      runTest "a structured outputHash must be a string" $
        assertEvalError "sa-outputhash" (structured "outputHash = 1;" <> ".drvPath") "expected a string but found an integer: 1",
      runTest "a function cannot become JSON" $
        assertEvalFail "sa-function" (structured "f = x: x;" <> ".drvPath"),
      -- The JSON both halves share.
      runTest "JSON escapes control characters as nlohmann does" $
        assertEqual
          "json-escape"
          (TE.encodeUtf8 "\"a\\b\\f\\n\\r\\t\\u0001\\u001f\127/\\\"\\\\\233\"")
          (renderJson (JsonString "a\b\f\n\r\t\1\31\127/\"\\\233")),
      runTest "JSON numbers render as nlohmann renders them" $
        assertEqual
          "json-numbers"
          "[1.0,1e+20,1e-07,0.1,null,null,-7,18446744073709551615]"
          (renderJson (JsonArray [JsonFloat 1, JsonFloat 1e20, JsonFloat 1e-7, JsonFloat 0.1, JsonFloat (1 / 0), JsonFloat (0 / 0), JsonInt (-7), JsonInt 18446744073709551615])),
      runTest "upstream's .attrs.json reads back and renders to the same bytes" $
        assertRight "json-upstream" (decodeStructuredAttrs upstreamAttrsJson) $ \attrs ->
          assertEqual "json-upstream" (TE.encodeUtf8 upstreamAttrsJson) (encodeStructuredAttrs attrs),
      runTest "the .attrs.sh renderer writes what upstream writes" $
        assertRight "attrs-sh" (decodeStructuredAttrs upstreamAttrsJson) $ \attrs ->
          assertEqual "attrs-sh" upstreamAttrsShell (renderAttrsShell attrs),
      runTest "outputs become an object of placeholders" $
        assertEqual
          "outputs-object"
          (StructuredAttrs (Map.fromList [("outputs", JsonObject (Map.fromList [("dev", JsonString (hashPlaceholder "dev")), ("out", JsonString (hashPlaceholder "out"))]))]))
          (withOutputPlaceholders ["out", "dev"] (StructuredAttrs (Map.fromList [("outputs", JsonArray [JsonString "out", JsonString "dev"])]))),
      runTest "a null __json is an empty object, another non-object an error" $
        assertEqual "decode-shape" (Right (StructuredAttrs Map.empty)) (decodeStructuredAttrs "null")
          `andThen` assertLeft "decode-array" (decodeStructuredAttrs "[1]"),
      runTest "a list-of-strings attribute is read strictly" $
        let attrs = StructuredAttrs (Map.fromList [("good", JsonArray [JsonString "a", JsonString "b"]), ("mixed", JsonArray [JsonString "a", JsonInt 1]), ("scalar", JsonString "a b")])
         in assertEqual "strings-good" (Right (Just ["a", "b"])) (stringsAttr "good" attrs)
              `andThen` assertEqual "strings-absent" (Right Nothing) (stringsAttr "absent" attrs)
              `andThen` assertLeft "strings-mixed" (stringsAttr "mixed" attrs)
              `andThen` assertLeft "strings-scalar" (stringsAttr "scalar" attrs),
      runTest "JSON parsing decodes every escape, surrogate pairs included" $
        assertEqual
          "parse-escapes"
          (Right (JsonString "\"\\/\b\f\n\r\t\233\128512"))
          (parseJson "\"\\\"\\\\\\/\\b\\f\\n\\r\\t\\u00E9\\ud83d\\ude00\""),
      runTest "JSON parsing keeps integers apart from floats, as nlohmann's lexer does" $
        assertEqual
          "parse-numbers"
          (Right (JsonArray [JsonInt 18446744073709551615, JsonFloat 18446744073709551616, JsonInt (-9223372036854775808), JsonFloat (-9223372036854775809), JsonInt 0, JsonFloat 1, JsonFloat 100]))
          (parseJson "[18446744073709551615,18446744073709551616,-9223372036854775808,-9223372036854775809,-0,1.0,1E2]"),
      runTest "JSON parsing takes the last of a repeated name, whitespace and a byte order mark around" $
        assertEqual
          "parse-object"
          (Right (JsonObject (Map.fromList [("a", JsonArray [JsonInt 2, JsonNull])])))
          (parseJson "\65279 \n{ \"a\" : 1 , \"a\":[ 2 ,null ] }\r\n"),
      runTest "JSON parsing hands a builder each object's members in document order, a repeated name each time" $
        let memberNames =
              JsonBuilder
                { buildNull = [],
                  buildBool = const [],
                  buildInt = const [],
                  buildFloat = const [],
                  buildString = const [],
                  buildArray = concat,
                  buildObject = concatMap (uncurry (:))
                }
         in assertEqual
              "parse-member-order"
              (Right ["zb", "zc", "za", "zd", "zb"])
              (parseJsonInto NixRange memberNames "{\"zb\":{\"zc\":1},\"za\":[{\"zd\":null}],\"zb\":2}"),
      runTest "JSON parsing refuses a string that is not UTF-8 in nlohmann's words, as it reads bytes" $
        assertEqual
          "parse-bytes"
          (Left (MalformedJson "[json.exception.parse_error.101] parse error at line 1, column 4: syntax error while parsing value - invalid string: ill-formed UTF-8 byte; last read: '\"ab\65533'"))
          (parseJsonBytesInto NixRange (JsonBuilder () (const ()) (const ()) (const ()) (const ()) (const ()) (const ())) "\"ab\255\""),
      runTest "JSON parsing refuses what nlohmann refuses" $
        foldr
          (\bad acc -> assertLeft ("parse-refuses " <> bad) (parseJson bad) `andThen` acc)
          Pass
          ["\"a\tb\"", "01", "[1,]", "1e400", "{\"a\" 1}", "tru", "1 2", "\"\\ud800\"", "\"\\udc00\"", "\"\\x\"", "1.", "-", "\"unterminated", ""],
      runTestM "rendered JSON parses back to the value it came from" $
        quickCheckPasses $
          QC.forAll (genJson 3) $ \json ->
            (parseJson =<< either (Left . T.pack . show) Right (TE.decodeUtf8' (renderJson json))) QC.=== Right json
    ]

-- | A subset of the @.attrs.json@ a Nix 2.33.2 build handed its builder
-- (the members holding no store path), byte for byte.
upstreamAttrsJson :: Text
upstreamAttrsJson =
  "{\"1x\":\"skipped\",\"badList\":[\"a\",[\"nested\"]],\"badObj\":{\"k\":{\"nested\":1}},\"big\":1099511627776,\"ctl\":\"a\\b\\f\\u0001\\u001f\127/\\\"\\\\z\",\"emptyList\":[],\"emptyObj\":{},\"f\":1.5,\"fbig\":1e+20,\"fi\":3.0,\"fl\":false,\"fltList\":[1.5],\"fltObj\":{\"a\":1,\"b\":2.5},\"fneg\":-1e+20,\"fneg2\":-2.5,\"fsmall\":0.1,\"ftrunc\":16777217.5,\"huge\":9223372036854775807,\"int\":42,\"list\":[\"a\",\"b c\",1,2.0,true,false,null],\"n\":null,\"neg\":-7,\"obj\":{\"b\":false,\"k\":\"v\",\"key with space\":1,\"q\":\"'\"},\"str\":\"it's a \\\"test\\\"\\n\",\"t\":true,\"uni\":\"\233\8364\128512\",\"with space\":\"skipped\"}"

-- | The lines of that build's @.attrs.sh@ for the members of
-- 'upstreamAttrsJson'.  Missing ones (a non-integral number, a nested
-- array or object, a name bash cannot hold) are upstream's omissions;
-- @fbig@ and @fneg@ are aarch64's saturating float conversion.
upstreamAttrsShell :: Text
upstreamAttrsShell =
  "declare big=0\ndeclare ctl='a\8\12\1\31\127/\"\\z'\ndeclare -a emptyList=()\ndeclare -A emptyObj=()\ndeclare fbig=2147483647\ndeclare fi=3\ndeclare fl=\ndeclare fneg=-2147483648\ndeclare ftrunc=16777217\ndeclare huge=-1\ndeclare int=42\ndeclare -a list=('a' 'b c' 1 2 1  '' )\ndeclare n=''\ndeclare neg=-7\ndeclare -A obj=(['b']= ['k']='v' ['key with space']=1 ['q']=''\\''' )\ndeclare str='it'\\''s a \"test\"\n'\ndeclare t=1\ndeclare uni='\233\8364\128512'\n"

-- ---------------------------------------------------------------------------
-- Tests: fromATerm + Derivation Output Population (Phase 2, Batch 3)
-- ---------------------------------------------------------------------------

-- | A complex test derivation with multiple outputs, input drvs, and input srcs.
complexTestDrv :: Derivation
complexTestDrv =
  Derivation
    { drvOutputs =
        [ DerivationOutput "dev" (StorePath "dddddddddddddddddddddddddddddddd" "pkg-2.0-dev") "" "",
          DerivationOutput "out" (StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "pkg-2.0") "" ""
        ],
      drvInputDrvs =
        Map.fromList
          -- Hash fixtures stay inside the nix-base32 alphabet (no e o u t):
          -- fromATerm parses these through parseStorePath, which
          -- charset-checks the hash component.
          [ (StorePath "cccccccccccccccccccccccccccccccc" "dep1.drv", ["out"]),
            (StorePath "ffffffffffffffffffffffffffffffff" "dep2.drv", ["lib", "out"])
          ],
      drvInputSrcs = [StorePath "gggggggggggggggggggggggggggggggg" "source.tar.gz"],
      drvPlatform = Aarch64_Darwin,
      drvBuilder = "/nix/store/hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhh-bash/bin/bash",
      drvArgs = ["-e", "build.sh"],
      drvEnv =
        Map.fromList
          [ ("buildInputs", "/nix/store/cccccccccccccccccccccccccccccccc-dep1"),
            ("name", "pkg-2.0"),
            ("out", "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-pkg-2.0"),
            ("system", "aarch64-darwin")
          ]
    }

testFromATerm :: IO [Bool]
testFromATerm = do
  putStrLn "derivation/fromATerm"
  sequence
    [ -- Round-trip: simple derivation
      runTest "fromATerm round-trip simple" $
        assertEqual "simple round-trip" (Right simpleTestDrv) (fromATerm (toATerm simpleTestDrv)),
      -- Round-trip: complex derivation
      runTest "fromATerm round-trip complex" $
        assertEqual "complex round-trip" (Right complexTestDrv) (fromATerm (toATerm complexTestDrv)),
      -- A .drv read from disk is input: an output name that violates the
      -- store-name rules (here a traversal shape that would later join
      -- the build dir) must refuse at parse.
      runTest "fromATerm rejects a traversal-shaped output name" $
        let evil =
              simpleTestDrv
                { drvOutputs =
                    [DerivationOutput "../evil" (StorePath (T.replicate 32 "a") "pkg") "" ""]
                }
         in case fromATerm (toATerm evil) of
              Left _ -> Pass
              Right _ -> Fail "parsed a drv with a traversal output name",
      -- drv4: the modulo-substitution section merges input-drv entries that
      -- share a modulo-hash key, unioning their output-name sets, so it is
      -- byte-identical to the already-merged form.  (Just subs replaces the
      -- whole input-drv section, so simpleTestDrv's own inputs are irrelevant.)
      runTest "inputDrvsSubst merges equal modulo keys" $
        assertEqual
          "subst-merge"
          (toATermForHash False (Just [("00000000", ["dev", "out"])]) simpleTestDrv)
          (toATermForHash False (Just [("00000000", ["out"]), ("00000000", ["dev"])]) simpleTestDrv),
      runTest "inputDrvsSubst unions and dedups merged out-names" $
        assertEqual
          "subst-union"
          (toATermForHash False (Just [("aabbccdd", ["dev", "out"])]) simpleTestDrv)
          (toATermForHash False (Just [("aabbccdd", ["out"]), ("aabbccdd", ["out", "dev"])]) simpleTestDrv),
      -- Distinct keys are untouched: still one entry each, ascending by key.
      runTest "inputDrvsSubst preserves distinct keys in order" $
        assertEqual
          "subst-distinct"
          (toATermForHash False (Just [("00000000", ["out"]), ("11111111", ["out"])]) simpleTestDrv)
          (toATermForHash False (Just [("11111111", ["out"]), ("00000000", ["out"])]) simpleTestDrv),
      -- Round-trip: empty derivation (no outputs, no inputs, no args, no env)
      runTest "fromATerm round-trip empty" $
        let emptyDrv =
              Derivation
                { drvOutputs = [],
                  drvInputDrvs = Map.empty,
                  drvInputSrcs = [],
                  drvPlatform = X86_64_Linux,
                  drvBuilder = "/bin/true",
                  drvArgs = [],
                  drvEnv = Map.empty
                }
         in assertEqual "empty round-trip" (Right emptyDrv) (fromATerm (toATerm emptyDrv)),
      -- Reject empty string
      runTest "fromATerm rejects empty" $
        assertLeft "empty" (fromATerm ""),
      -- Reject malformed
      runTest "fromATerm rejects malformed" $
        assertLeft "malformed" (fromATerm "NotADerivation"),
      -- Reject truncated
      runTest "fromATerm rejects truncated" $
        assertLeft "truncated" (fromATerm "Derive(["),
      -- Escaping round-trip: strings with special chars
      runTest "fromATerm escaping round-trip" $
        let escapeDrv =
              Derivation
                { drvOutputs =
                    [ DerivationOutput
                        { doName = "out",
                          doPath = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "esc-test",
                          doHashAlgo = "",
                          doHash = ""
                        }
                    ],
                  drvInputDrvs = Map.empty,
                  drvInputSrcs = [],
                  drvPlatform = X86_64_Linux,
                  drvBuilder = "/bin/bash",
                  drvArgs = ["-c", "echo \"hello\nworld\""],
                  drvEnv = Map.fromList [("msg", "line1\nline2\ttab\\slash")]
                }
         in assertEqual "escape round-trip" (Right escapeDrv) (fromATerm (toATerm escapeDrv)),
      -- The fields of a restricted alphabet are written as they are, as
      -- upstream writes them: a line break, a carriage return or a tab in
      -- one is no escape, and the file reads back as it was written, except
      -- for an output's own name, which the rules for a store path's name
      -- refuse a tab in.
      runTest "toATerm writes a platform, an input derivation's output name and an output name as they are, and reads the first two back" $
        let platformDrv = complexTestDrv {drvPlatform = OtherPlatform "x\ny\tz\r"}
            inputDrv = StorePath "cccccccccccccccccccccccccccccccc" "dep1.drv"
            inputOutputDrv = complexTestDrv {drvInputDrvs = Map.singleton inputDrv ["o\nt"]}
            namedOutputDrv = complexTestDrv {drvOutputs = [DerivationOutput "o\tt" (StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "pkg") "" ""]}
         in assertEqual "platform" True ("\"x\ny\tz\r\"" `BS.isInfixOf` toATerm platformDrv)
              `andThen` assertEqual "platform read back" (Right platformDrv) (fromATerm (toATerm platformDrv))
              `andThen` assertEqual "input derivation's output" True ("[\"o\nt\"]" `BS.isInfixOf` toATerm inputOutputDrv)
              `andThen` assertEqual "input derivation's output read back" (Right inputOutputDrv) (fromATerm (toATerm inputOutputDrv))
              `andThen` assertEqual "output name" True ("(\"o\tt\"," `BS.isInfixOf` toATerm namedOutputDrv)
              `andThen` assertEqual "output name refused" (Left "ATerm parse error: invalid output name: invalid store path name 'o\tt': contains the illegal character '\\t'") (fromATerm (toATerm namedOutputDrv)),
      -- A quote or a backslash in one of those fields is written as it is
      -- too, and no reader takes the file back: the quote ends the string
      -- and the backslash is refused.
      runTestM "a derivation whose platform holds a quote does not read back, and a recorded one fails with the reader's words, naming its path" $ do
        tmpBase <- getTemporaryDirectory
        recorded <- evalDerivationIO tmpBase "derivation { name = \"quoted\"; system = \"a\\\"b\"; builder = \"/bin/sh\"; }"
        let named = either (\failure -> ("error parsing derivation '/nix/store/" `T.isPrefixOf` failure) && ("-quoted.drv': ATerm parse error: expected ',' but got 'b'" `T.isSuffixOf` failure)) (const False) recorded
        pure $
          assertEqual "backslash" (Left "unexpected escape sequence in unquoted string") (fromATerm (toATerm complexTestDrv {drvPlatform = OtherPlatform "a\\b"}))
            `andThen` assertEqual "quote" (Left "ATerm parse error: expected ',' but got 'b'") (fromATerm (toATerm complexTestDrv {drvPlatform = OtherPlatform "a\"b"}))
            `andThen` assertEqual "recorded" True named,
      runTestM "a derivation whose platform and names hold any character but a quote and a backslash reads back as it was written" $
        quickCheckPasses (QC.forAll genWrittenDerivation (\drv -> fromATerm (toATerm drv) QC.=== Right drv)),
      -- An escape the format does not define is refused, as upstream's
      -- .drv string parser refuses it.
      runTest "fromATerm refuses an escape the format does not define" $
        let aterm = "Derive([(\"out\",\"/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-x\",\"\",\"\")],[],[],\"x86_64-linux\",\"/bin/sh\",[],[(\"k\",\"a\\xb\")])"
         in assertEqual "unknown escape" (Left "unknown escape '\\x'") (fromATerm aterm),
      -- writeDrv writes correct ATerm
      runTestM "writeDrv writes correct ATerm" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-writeDrv"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let sp = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "test.drv"
            destFile = storePathToFilePath (stDir store) sp
        writeDrv store simpleTestDrv sp
        contents <- BS.readFile destFile
        closeStore store
        forceRemoveIfExists tmpStore
        pure (assertEqual "writeDrv content" (toATerm simpleTestDrv) contents),
      -- The .drv closure registers as store objects: a row for every
      -- recipe plus edges to its input sources and input .drvs, so an
      -- output reference scan that names an input .drv resolves instead
      -- of failing the registration batch.
      runTestM "writeDrvClosure registers recipes with their references" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-drv-closure"
            sd = StoreDir tmpStore
        forceRemoveIfExists tmpStore
        store <- openStore testLogger sd
        let srcSp = StorePath "gggggggggggggggggggggggggggggggg" "source.tar.gz"
            drvASp = StorePath "cccccccccccccccccccccccccccccccc" "dep1.drv"
            drvBSp = StorePath "dddddddddddddddddddddddddddddddd" "top.drv"
            drvB =
              simpleTestDrv
                { drvInputDrvs = Map.fromList [(drvASp, ["out"])],
                  drvInputSrcs = [srcSp]
                }
        -- The source row registers first, as in the build driver, where
        -- materializeEvalSources precedes the closure write.
        registerPath (stDB store) (PathRegistration srcSp "sha256:0" 0 Nothing [] NotUltimate Set.empty Nothing RegisteredNow)
        derivations <-
          either (ioError . userError . T.unpack) pure . readRecordedDerivations $
            Map.fromList
              [ (storePathToText defaultStoreDir drvASp, toATerm simpleTestDrv),
                (storePathToText defaultStoreDir drvBSp, toATerm drvB)
              ]
        writeDrvClosure store derivations
        validA <- isValid store drvASp
        validB <- isValid store drvBSp
        refsB <- queryReferences (stDB store) drvBSp
        closeStore store
        forceRemoveIfExists tmpStore
        let expectedRefs =
              sort
                [ T.pack (storePathToFilePath sd drvASp),
                  T.pack (storePathToFilePath sd srcSp)
                ]
        pure $
          if not validA
            then Fail "input .drv not registered"
            else
              if not validB
                then Fail "root .drv not registered"
                else assertEqual "drv references" expectedRefs (sort refsB),
      -- A text evaluation wrote that names a recipe, as a drvPath whose
      -- output dependency was discarded does, and a recipe that takes the
      -- text as a source: neither registers before the other, so both go
      -- in one batch.
      runTestM "writeEvalClosure registers a written text naming a recipe with that recipe and with one that takes the text" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-eval-closure"
            sd = StoreDir tmpStore
            depSp = StorePath "cccccccccccccccccccccccccccccccc" "dep.drv"
            topSp = StorePath "dddddddddddddddddddddddddddddddd" "top.drv"
            noteBytes = TE.encodeUtf8 (storePathToText defaultStoreDir depSp)
        forceRemoveIfExists tmpStore
        case makeTextPath "note" (sha256Digest noteBytes) [depSp] of
          Left err -> pure (Fail ("the note's path: " <> T.pack (show err)))
          Right noteSp -> do
            store <- openStore testLogger sd
            BS.writeFile (storePathToFilePath sd noteSp) noteBytes
            derivations <-
              either (ioError . userError . T.unpack) pure . readRecordedDerivations $
                Map.fromList
                  [ (storePathToText defaultStoreDir depSp, toATerm simpleTestDrv),
                    (storePathToText defaultStoreDir topSp, toATerm simpleTestDrv {drvInputSrcs = [noteSp]})
                  ]
            writeEvalClosure store (Map.singleton (storePathToText defaultStoreDir noteSp) ([depSp], WriteText)) derivations
            valid <- traverse (isValid store) [depSp, noteSp, topSp]
            noteRefs <- queryReferences (stDB store) noteSp
            topRefs <- queryReferences (stDB store) topSp
            closeStore store
            forceRemoveIfExists tmpStore
            pure $
              assertEqual "valid" [True, True, True] valid
                `andThen` assertEqual "the text's references" [T.pack (storePathToFilePath sd depSp)] noteRefs
                `andThen` assertEqual "the recipe's references" [T.pack (storePathToFilePath sd noteSp)] topRefs,
      -- The recorded derivation populates drvOutputs.  These three read the
      -- Derivation the session records, which only the IO evaluator keeps.
      runTestM "derivationStrict populates drvOutputs" $ do
        tmpBase <- getTemporaryDirectory
        result <- evalDerivationIO tmpBase "derivation { name = \"test\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }"
        pure $ assertRight "drvOutputs" result $ \drv ->
          case drvOutputs drv of
            [] -> Fail "drvOutputs is empty"
            (firstOut : _) ->
              if doName firstOut == "out"
                then Pass
                else Fail ("first output name: " <> doName firstOut),
      -- The .drv lists outputs sorted by name, as upstream writes them; the
      -- declared order lives in the value's outputs and all.
      runTestM "derivationStrict multi-output" $ do
        tmpBase <- getTemporaryDirectory
        result <- evalDerivationIO tmpBase "derivation { name = \"multi\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; outputs = [\"out\" \"dev\"]; }"
        pure $ assertRight "multi-output" result $ \drv ->
          let names = map doName (drvOutputs drv)
           in if names == ["dev", "out"]
                then Pass
                else Fail ("output names: " <> T.pack (show names)),
      -- The .drv env carries the output paths ($out, ...) and the build
      -- attributes, and no "drvPath" key - matching C++ Nix, which never
      -- writes one.
      runTestM "derivationStrict populates drvEnv" $ do
        tmpBase <- getTemporaryDirectory
        result <- evalDerivationIO tmpBase "derivation { name = \"test\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }"
        pure $ assertRight "drvEnv" result $ \drv ->
          case (Map.lookup "out" (drvEnv drv), Map.lookup "name" (drvEnv drv)) of
            (Just op, Just "test")
              | "/nix/store/" `BS.isPrefixOf` op -> Pass
            _ -> Fail ("drvEnv keys: " <> T.pack (show (Map.toList (drvEnv drv))))
    ]

-- ---------------------------------------------------------------------------
-- Tests: input-addressed derivations
-- ---------------------------------------------------------------------------

-- | 'inputAddressed' over derivations whose paths upstream computed, as the
-- evaluator tests pin them: @a@ and the @b@ chains are nix-instantiate
-- 2.24.9's ('selfHoldingPrintedStrict', 'testDeepContextClosureIO'), @sa@
-- is 2.33.2's ('testStructuredAttrs').  Then its laws over generated
-- derivations, and what derivationStrict records held to them.
testInputAddressed :: IO [Bool]
testInputAddressed = do
  putStrLn "derivation/input-addressed"
  storeDir <- evalNixIOStoreDir
  sequence
    [ runTest "a derivation gets upstream's drvPath and output path"
        $ assertRight "a" aFile
        $ assertEqual "a" ("/nix/store/l9ldjc53ry43x24hvq73jx7dx0489mhj-a.drv", [("out", "/nix/store/0pd4llb3k36fnppfxwp6nlwsxwlv0y2c-a")]) . drvFilePathTexts,
      runTest "every output gets upstream's path, and the variable of its name holds it" $
        assertRight "sa" (inputAddressed "sa" [] structured) $ \file ->
          assertEqual "sa-outputs" saOutputs (snd (drvFilePathTexts file))
            `andThen` assertEqual "sa-env" (Map.fromList (("__json", saJson) : [(output, TE.encodeUtf8 path) | (output, path) <- saOutputs])) (drvEnv (drvFileDerivation file)),
      runTest "an input derivation's modulo hash stands in for its path" $
        assertRight "a" aFile $ \a ->
          assertRight "b" (inputAddressed "b" [(moduloHex [] a, ["out"])] (overDrvPath "b" a [a])) $
            assertEqual "b" "/nix/store/r3pz4ykyxg5s9f08fafcksw6bxfds40r-b.drv" . fst . drvFilePathTexts,
      runTest "each input of a chain stands in by its own modulo hash" $
        assertRight "a" aFile $ \a ->
          let aHash = (moduloHex [] a, ["out"])
              m = (plainDerivation "m" [("dep", outPathBytes a)]) {drvInputDrvs = Map.singleton (drvFilePath a) ["out"]}
           in assertRight "m" (inputAddressed "m" [aHash] m) $ \mFile ->
                assertRight "b" (inputAddressed "b" [aHash, (moduloHex [aHash] mFile, ["out"])] (overDrvPath "b" mFile [a, mFile])) $
                  assertEqual "b" "/nix/store/00pfjcd57v5dd5j4w4zmsp3s8lcpv6wg-b.drv" . fst . drvFilePathTexts,
      runTestM "only the outputs and their variables change, each variable holding its output's path" $
        quickCheckPasses $
          QC.forAll genFillCase $ \(FillCase name inputHashes drv) ->
            case inputAddressed name inputHashes drv of
              Left err -> QC.counterexample (show err) False
              Right file ->
                let filled = drvFileDerivation file
                    withoutOutputs d = d {drvOutputs = [], drvEnv = foldr (Map.delete . doName) (drvEnv d) (drvOutputs drv)}
                 in ( withoutOutputs filled,
                      map doName (drvOutputs filled),
                      [(Map.lookup (doName output) (drvEnv filled), doHashAlgo output, doHash output) | output <- drvOutputs filled],
                      drvFileATerm file,
                      spName (drvFilePath file)
                    )
                      QC.=== ( withoutOutputs drv,
                               sort (map doName (drvOutputs drv)),
                               [(Just (TE.encodeUtf8 (storePathToText defaultStoreDir (doPath output))), "", "") | output <- drvOutputs filled],
                               toATerm filled,
                               name <> ".drv"
                             ),
      runTestM "the file does not depend on what the outputs and their variables held" $
        quickCheckPasses $
          QC.forAll genFillCase $ \(FillCase name inputHashes drv) ->
            QC.forAll (genHolding drv) $ \holding ->
              let file = inputAddressed name inputHashes drv
               in (inputAddressed name inputHashes holding, inputAddressed name inputHashes . drvFileDerivation =<< file) QC.=== (file, file),
      runTestM "what derivationStrict records is filled in already, at the paths it returns" $
        quickCheckPasses (QC.forAll genStrictCase (QC.ioProperty . strictCaseAgrees storeDir))
    ]
  where
    aFile = inputAddressed "a" [] (plainDerivation "a" [])
    -- The modulo hash a dependent substitutes for a filled-in derivation:
    -- upstream's hashDerivationModulo, unmasked, over its own inputs' hashes.
    moduloHex inputHashes file = Hash.bytesToHexText (sha256Digest (toATermForHash False (Just inputHashes) (drvFileDerivation file)))
    -- @x = "${dep.drvPath}";@: the .drv closure in inputSrcs, and each .drv
    -- in it among the inputs with every output, here @out@ alone.
    overDrvPath name dep closure =
      (plainDerivation name [("x", TE.encodeUtf8 (fst (drvFilePathTexts dep)))])
        { drvInputDrvs = Map.fromList [(drvFilePath file, ["out"]) | file <- closure],
          drvInputSrcs = map drvFilePath closure
        }
    structured =
      Derivation
        { drvOutputs = map pendingOutput ["out", "dev", "lib"],
          drvInputDrvs = Map.empty,
          drvInputSrcs = [],
          drvPlatform = X86_64_Linux,
          drvBuilder = "/bin/sh",
          drvArgs = [],
          drvEnv = Map.singleton "__json" saJson
        }
    saJson = "{\"builder\":\"/bin/sh\",\"name\":\"sa\",\"outputs\":[\"out\",\"dev\",\"lib\"],\"system\":\"x86_64-linux\"}"
    saOutputs =
      [ ("dev", "/nix/store/jfnikb9k7953srg5mlp3mccmqaijvxyy-sa-dev"),
        ("lib", "/nix/store/zpjd7d2l5jqzynv3377a36nk6rzb5il4-sa-lib"),
        ("out", "/nix/store/bs6ppbphi38qlbjfz67pfk86sx7l4vks-sa")
      ]

-- | A file's drvPath, and each output's name and path, as text.
drvFilePathTexts :: DrvFile -> (Text, [(Text, Text)])
drvFilePathTexts file =
  ( storePathToText defaultStoreDir (drvFilePath file),
    [(doName output, storePathToText defaultStoreDir (doPath output)) | output <- drvOutputs (drvFileDerivation file)]
  )

-- | The path of a file's @out@, as an environment value holds it.
outPathBytes :: DrvFile -> BS.ByteString
outPathBytes file = TE.encodeUtf8 (fromMaybe "" (lookup "out" (snd (drvFilePathTexts file))))

-- | An output carrying only its name, as derivationStrict hands one to
-- 'inputAddressed'.
pendingOutput :: Text -> DerivationOutput
pendingOutput name = DerivationOutput name (StorePath "" "") "" ""

-- | @derivation { name = \<name\>; system = "x"; builder = "\/bin\/sh"; }@
-- with more variables, as derivationStrict hands it to 'inputAddressed':
-- no inputs, and its @out@ pending.
plainDerivation :: Text -> [(Text, BS.ByteString)] -> Derivation
plainDerivation name variables =
  Derivation
    { drvOutputs = [pendingOutput "out"],
      drvInputDrvs = Map.empty,
      drvInputSrcs = [],
      drvPlatform = OtherPlatform "x",
      drvBuilder = "/bin/sh",
      drvArgs = [],
      drvEnv = Map.fromList ([("builder", "/bin/sh"), ("name", TE.encodeUtf8 name), ("system", "x")] <> variables)
    }

-- | A derivation for 'inputAddressed''s laws with the name and input hashes
-- it is filled in with: outputs and their variables holding anything,
-- inputs the hashes need not match, and any bytes in its fields.
data FillCase = FillCase !Text ![(Text, [Text])] !Derivation
  deriving (Show)

genFillCase :: QC.Gen FillCase
genFillCase = do
  name <- genDrvName
  outputs <- genOutputNames >>= traverse genHeldOutput
  inputDrvs <- Map.fromList <$> QC.resize 3 (QC.listOf ((,) <$> genFixturePath ".drv" <*> genOutputNames))
  inputSrcs <- QC.resize 3 (QC.listOf (genFixturePath ""))
  platform <- QC.elements [X86_64_Linux, Aarch64_Darwin, OtherPlatform "x"]
  builder <- genFieldBytes
  args <- QC.resize 3 (QC.listOf genFieldBytes)
  env <- Map.fromList <$> QC.resize 6 (QC.listOf ((,) <$> QC.elements (["name", "system", "builder", "src", "__json"] <> outputPool) <*> genFieldBytes))
  inputHashes <- QC.resize 3 (QC.listOf ((,) <$> genTextOf 64 "0123456789abcdef" <*> genOutputNames))
  pure
    ( FillCase
        name
        inputHashes
        Derivation
          { drvOutputs = outputs,
            drvInputDrvs = inputDrvs,
            drvInputSrcs = inputSrcs,
            drvPlatform = platform,
            drvBuilder = builder,
            drvArgs = args,
            drvEnv = env
          }
    )

-- | A derivation the writer writes and the reader reads back as it was:
-- every field in the order the reader holds it to, outputs that name store
-- paths and hashes that are digests.  A platform and the names of an input
-- derivation's outputs hold any character but a quote and a backslash,
-- which the format writes as they are, and which neither upstream's reader
-- nor nova-nix's reads back, so no law holds of a derivation with one.
genWrittenDerivation :: QC.Gen Derivation
genWrittenDerivation = do
  outputNames <- Set.toAscList . Set.fromList <$> QC.resize 3 (QC.listOf1 genDrvName)
  outputs <- traverse genWrittenOutput outputNames
  inputDrvs <- Map.fromList <$> QC.resize 3 (QC.listOf ((,) <$> genFixturePath ".drv" <*> (Set.toAscList . Set.fromList <$> QC.resize 3 (QC.listOf1 genUnescapedText))))
  inputSrcs <- Set.toAscList . Set.fromList <$> QC.resize 3 (QC.listOf (genFixturePath ""))
  platform <- textToPlatform <$> QC.resize 6 (QC.oneof [genUnescapedText, pure ""])
  builder <- genFieldBytes
  args <- QC.resize 3 (QC.listOf genFieldBytes)
  env <- Map.fromList <$> QC.resize 4 (QC.listOf ((,) <$> genDrvName <*> genFieldBytes))
  pure
    Derivation
      { drvOutputs = outputs,
        drvInputDrvs = inputDrvs,
        drvInputSrcs = inputSrcs,
        drvPlatform = platform,
        drvBuilder = builder,
        drvArgs = args,
        drvEnv = env
      }

-- | An output the reader reads: input-addressed, or fixed with an algorithm
-- and a digest of its size.
genWrittenOutput :: Text -> QC.Gen DerivationOutput
genWrittenOutput name = do
  path <- genFixturePath ""
  (algo, hash) <- QC.oneof [pure ("", ""), (,) <$> QC.elements ["sha256", "r:sha256"] <*> genTextOf 64 "0123456789abcdef"]
  pure (DerivationOutput name path algo hash)

-- | Text of at least one character, none of them a quote or a backslash.
genUnescapedText :: QC.Gen Text
genUnescapedText = T.pack <$> QC.listOf1 (QC.arbitrary `QC.suchThat` (`notElem` ("\"\\" :: String)))

-- | A derivation with each output, and the variable of its name, holding
-- something else.
genHolding :: Derivation -> QC.Gen Derivation
genHolding drv = do
  outputs <- traverse (genHeldOutput . doName) (drvOutputs drv)
  held <- traverse (const genFieldBytes) outputs
  pure drv {drvOutputs = outputs, drvEnv = foldr (uncurry Map.insert) (drvEnv drv) (zip (map doName outputs) held)}

-- | An output holding a path and hash fields of any kind.
genHeldOutput :: Text -> QC.Gen DerivationOutput
genHeldOutput name =
  DerivationOutput name
    <$> genFixturePath ""
    <*> QC.elements ["", "sha256", "r:sha256"]
    <*> QC.elements ["", "0123456789abcdef", "impure"]

-- | Output names, at least one and none twice, in any order.
genOutputNames :: QC.Gen [Text]
genOutputNames = QC.sublistOf outputPool `QC.suchThat` (not . null) >>= QC.shuffle

-- | The output names the generators draw on.
outputPool :: [Text]
outputPool = ["out", "dev", "lib", "bin", "doc", "man"]

-- | Bytes for a builder, an argument or a variable: any bytes, the ATerm
-- specials among them.
genFieldBytes :: QC.Gen BS.ByteString
genFieldBytes = BS.pack <$> QC.resize 12 (QC.listOf QC.arbitrary)

-- | A derivationStrict call as Nix source, with the name it gives: its
-- outputs in any order, structured or not, some attributes, and perhaps
-- one that depends on another derivation, through an output, through its
-- drvPath, or through a fixed output.
data StrictCase = StrictCase !Text !Text
  deriving (Show)

genStrictCase :: QC.Gen StrictCase
genStrictCase = do
  name <- genDrvName
  system <- QC.elements ["x", "x86_64-linux"]
  builder <- QC.elements ["/bin/sh", "b"]
  outputs <- genOutputNames
  structured <- QC.elements ["true", "false"]
  attributes <- QC.sublistOf ["s = \"line\\n\\\"quoted\\\" \\\\ \\${x}\";", "i = 42;", "l = [ \"a\" \"b c\" ];", "n = null;", "t = true;"]
  dependency <- QC.elements ["", "dep = d;", "dep = d.dev;", "dep = \"${d.drvPath}\";", "dep = f;"]
  pure . StrictCase name . T.unwords $
    [ "let d = derivation { name = \"d\"; system = \"x\"; builder = \"b\"; outputs = [ \"out\" \"dev\" ]; };",
      "f = derivation { name = \"f\"; system = \"x\"; builder = \"b\"; outputHash = \"sha256-47DEQpj8HBSKTXA6xJbgU1CNMmz7W08F06XOTYP1hmM=\"; };",
      "r = derivationStrict { name = \"" <> name <> "\"; system = \"" <> system <> "\"; builder = \"" <> builder <> "\";",
      "outputs = [ " <> T.unwords ["\"" <> output <> "\"" | output <- outputs] <> " ]; __structuredAttrs = " <> structured <> ";"
    ]
      <> attributes
      <> [ dependency,
           "}; in builtins.concatStringsSep \"\\n\" (map (n: n + \"=\" + builtins.unsafeDiscardStringContext r.${n}) (builtins.attrNames r))"
         ]

-- | Whether what derivationStrict records for a case is filled in already:
-- 'inputAddressed', given the case's name and the modulo hashes the session
-- cached for the recorded inputs, gives back the recorded derivation, at
-- the drvPath and output paths derivationStrict returned.
strictCaseAgrees :: StoreDir -> StrictCase -> IO QC.Property
strictCaseAgrees storeDir (StrictCase name source) = case parseResult (parseNix PosixHost testBaseDir testOrigin (TE.encodeUtf8 source)) of
  Left err -> pure (QC.counterexample (show err) False)
  Right parsed -> do
    st <- testEvalState storeDir testBaseDir
    outcome <- runEvalIO st $ do
      returned <-
        evalParsed (pure (evalBaseEnv st)) parsed >>= \case
          VStr bytes _ -> pure [T.drop 1 <$> T.breakOn "=" line | line <- T.lines (bytesText bytes)]
          other -> throwEvalError ("expected a string, got " <> typeName other)
      recorded <- maybe (pure Nothing) (spelledDrvPath >=> lookupSessionDrv) (lookup "drvPath" returned)
      drv <- maybe (throwEvalError "no .drv was recorded") (either throwEvalError pure) recorded
      inputHashes <- traverse cachedHash (Map.toList (drvInputDrvs drv))
      pure (returned, drv, inputHashes)
    pure $ case outcome of
      Left err -> QC.counterexample (T.unpack err) False
      Right (returned, drv, inputHashes) -> case inputAddressed name inputHashes drv of
        Left err -> QC.counterexample (show err) False
        Right file ->
          let (drvPath, outputs) = drvFilePathTexts file
           in (drvFileDerivation file, sort returned) QC.=== (drv, sort (("drvPath", drvPath) : outputs))
  where
    cachedHash (input, outputs) = do
      let inputText = storePathToText defaultStoreDir input
      lookupDrvHash inputText >>= maybe (throwEvalError ("no modulo hash was cached for " <> inputText)) (\hash -> pure (hash, outputs))

-- ---------------------------------------------------------------------------
-- Tests: the kind of derivation
-- ---------------------------------------------------------------------------

-- | The kind of derivation a derivation's outputs make, and upstream's
-- refusals of outputs that make none, in 2.36.0's order
-- (@derivation::type@ in derivations.cc), which the oracles confirm.
testDerivationType :: IO [Bool]
testDerivationType = do
  putStrLn "derivation/type"
  sequence
    [ runTest "outputs of one kind make a derivation of that kind, and one fixed output named out a fixed-output one of it" $
        assertEqual
          "kinds"
          (map Right [InputAddressed, FloatingContentAddressed, Impure, FixedOutput (fixed "out")])
          (map derivationType ([withOutputs [kindOutput kind "dev", kindOutput kind "out"] | kind <- [AddressedKind, FloatingKind, ImpureKind]] <> [withOutputs [fixed "out"]]))
          `andThen` assertEqual
            "floating outputs hashing with one algorithm by two methods"
            (Right FloatingContentAddressed)
            (derivationType (withOutputs [floating "r:sha256" "dev", floating "sha256" "out"])),
      runTest "outputs that make no kind are refused at the first output in name order that breaks a rule" $
        assertEqual
          "refusals"
          [(label, Left expected) | (label, _, expected) <- refusals]
          [(label, derivationType (withOutputs outputs)) | (label, outputs, _) <- refusals],
      -- The kind of a set of outputs is a fact of the set, so each of its
      -- orders agrees on it, and on the refusal where it has none.
      runTestM "the kind is the same however the outputs are listed" $
        quickCheckPasses $
          QC.forAll genKindedDerivation $ \drv ->
            QC.forAll (QC.shuffle (drvOutputs drv)) $ \listed ->
              derivationType drv QC.=== derivationType drv {drvOutputs = listed},
      runTest "an input-addressed derivation alone has no hash before it is built, a fixed-output one has its own, and the rest are refused" $
        assertEqual "input-addressed" (Right Nothing) (fixedOutputModulo (withOutputs [addressed "dev", addressed "out"]))
          `andThen` assertEqual "fixed-output" (Right (Just "a63402752770e8fa82940885390e19a126c128e79027faeacd4da8c23747cfcc")) (fmap (fmap Hash.bytesToHexText) (fixedOutputModulo (withOutputs [fixed "out"])))
          `andThen` assertEqual "untyped" (Left mixed) (fixedOutputModulo (withOutputs [addressed "dev", fixed "out"]))
          `andThen` assertEqual "no output" (Left "must have at least one output") (fixedOutputModulo (withOutputs []))
          `andThen` assertEqual "floating" (Right FloatingContentAddressed, True) (derivationType (withOutputs [floatingOut]), isLeft (fixedOutputModulo (withOutputs [floatingOut])))
          `andThen` assertEqual "impure" (Right Impure, True) (derivationType (withOutputs [impureOut]), isLeft (fixedOutputModulo (withOutputs [impureOut]))),
      -- 'fixedOutputModulo' answers for the kind 'derivationType' gives,
      -- and refuses where that refuses, in its words.
      runTestM "the hash before a build is the kind's: refused with the kind's refusal, or for a kind that has none until it is built" $
        quickCheckPasses $
          QC.forAll genKindedDerivation $ \drv ->
            let hashed = fixedOutputModulo drv
             in case derivationType drv of
                  Left refusal -> hashed QC.=== Left refusal
                  Right InputAddressed -> hashed QC.=== Right Nothing
                  Right (FixedOutput out) -> hashed QC.=== Right (Just (fixedModuloOf out))
                  Right FloatingContentAddressed -> QC.counterexample "a floating output has a hash" (isLeft hashed)
                  Right Impure -> QC.counterexample "an impure output has a hash" (isLeft hashed),
      runTestM "a derivation has a fixed output exactly when its one output is a fixed one named out" $
        quickCheckPasses $
          QC.forAll genKindedDerivation $ \drv ->
            fixedOutput drv QC.=== case drvOutputs drv of
              [out] | doName out == "out", not (T.null (doHashAlgo out)), not (T.null (doHash out)), doHash out /= "impure" -> Just out
              _ -> Nothing
    ]
  where
    withOutputs outputs = (plainDerivation "x" []) {drvOutputs = outputs}
    fixed = kindOutput FixedKind
    addressed = kindOutput AddressedKind
    mixed = "can't mix derivation output types"
    onlyOne = "only one fixed output is allowed for now"
    namedOut = "single fixed output must be named \"out\""
    floating algo name = (kindOutput FloatingKind name) {doHashAlgo = algo}
    floatingOut = kindOutput FloatingKind "out"
    impureOut = kindOutput ImpureKind "out"
    -- What upstream hashes of a fixed output in place of the derivation:
    -- its method and algorithm, its hash in base 16 and its path.
    fixedModuloOf out = sha256Digest (TE.encodeUtf8 ("fixed:out:" <> doHashAlgo out <> ":" <> doHash out <> ":" <> storePathToText defaultStoreDir (doPath out)))
    refusals :: [(Text, [DerivationOutput], Text)]
    refusals =
      [ ("no output", [], "must have at least one output"),
        ("a fixed output after out", [fixed "out", fixed "z"], onlyOne),
        -- 2.24.9 refuses this as onlyOne, counting the fixed outputs first.
        ("a fixed output before out", [fixed "a", fixed "out"], namedOut),
        ("one fixed output named otherwise", [fixed "dev"], namedOut),
        ("a fixed output after an input-addressed one", [addressed "dev", fixed "out"], mixed),
        -- 2.24.9 refuses this as mixed, taking the mix last.
        ("an input-addressed output after a fixed one not named out", [fixed "a", addressed "out"], namedOut),
        ("an input-addressed output after a fixed one", [fixed "out", addressed "z"], mixed),
        ("a floating output beside an input-addressed one", [addressed "out", kindOutput FloatingKind "z"], mixed),
        ("an impure output beside a floating one", [kindOutput ImpureKind "dev", kindOutput FloatingKind "out"], mixed),
        ("floating outputs hashing with two algorithms", [floating "sha1" "dev", floating "r:sha256" "out"], "all floating outputs must use the same hash algorithm"),
        -- 2.24.9 refuses this for the algorithms, reading every output's
        -- before it looks at the kinds.
        ("an input-addressed output between floating ones", [floating "sha1" "a", addressed "b", floating "sha256" "c"], mixed),
        -- The order of the list is not the order of the names.
        ("outputs listed out of name order", [fixed "z", fixed "out"], onlyOne)
      ]

-- | The kinds of output there are.
data OutputKind = AddressedKind | FixedKind | FloatingKind | ImpureKind
  deriving (Eq, Show, Enum, Bounded)

-- | An output of a kind, named so, with the fields that kind has.
kindOutput :: OutputKind -> Text -> DerivationOutput
kindOutput kind name = case kind of
  AddressedKind -> DerivationOutput name path "" ""
  FixedKind -> DerivationOutput name path "sha256" (T.replicate 64 "0")
  FloatingKind -> DerivationOutput name path "sha256" ""
  ImpureKind -> DerivationOutput name path "sha256" "impure"
  where
    path = StorePath (T.replicate 32 "0") ("x-" <> name)

-- | A derivation whose outputs are of any kinds, under any of the names
-- 'outputPool' holds, none of them perhaps, in any order.
genKindedDerivation :: QC.Gen Derivation
genKindedDerivation = do
  names <- QC.sublistOf outputPool >>= QC.shuffle
  outputs <- traverse (\name -> (`kindOutput` name) <$> QC.elements [minBound .. maxBound]) names
  pure (plainDerivation "x" []) {drvOutputs = outputs}

-- ---------------------------------------------------------------------------
-- Tests: develop's capture
-- ---------------------------------------------------------------------------

-- | The derivation develop builds to capture a target's environment
-- ("Nix.Develop.Capture"), over fixtures and over generated derivations.
-- The script is data/develop/get-env.sh, and its store path is the one
-- upstream 2.36.0 adds it at, the file's own bytes under that path.
testDevelopCapture :: IO [Bool]
testDevelopCapture = do
  putStrLn "develop/capture"
  scriptPath <- getEnvScriptPath <$> BS.readFile ("data" </> "develop" </> "get-env.sh")
  let capture name target check = assertRight "script" scriptPath $ \script -> assertRight "capture" (captureDerivation PosixHost script name [] target) (check script)
      takenOn host target = assertRight "script" scriptPath $ \script -> assertRight "capture" (captureDerivation host script "hello" [] target) (const Pass)
      taken = takenOn PosixHost
      refusedOn host target failure = assertRight "script" scriptPath $ \script -> assertEqual "refusal" (Left failure) (drvFilePath <$> captureDerivation host script "hello" [] target)
      refused = refusedOn PosixHost
      -- A fixture's capture, over input derivations with these modulo hashes.
      captureOver hashes name target check = assertRight "script" scriptPath $ \script -> assertRight "capture" (captureDerivation PosixHost script name hashes target) check
  sequence
    [ runTest "get-env.sh is at the store path upstream adds it at"
        $ assertRight "script" scriptPath
        $ assertEqual "path" "/nix/store/kwl2469wkl5cc59zfmyapqx8qss0006n-get-env.sh" . storePathToText defaultStoreDir,
      runTest "the script is the builder's one argument and an input source, and the capture is named NAME-env" $
        capture "hello" plain $ \script file ->
          let result = drvFileDerivation file
           in assertEqual "args" [pathBytes script] (drvArgs result)
                `andThen` assertEqual "inputSrcs" [source, script] (drvInputSrcs result)
                `andThen` assertEqual "name" (Just "hello-env") (Map.lookup "name" (drvEnv result))
                `andThen` assertEqual "file" "hello-env.drv" (spName (drvFilePath file)),
      -- The three tests below pin each capture to what upstream's steps
      -- give its target.  Every expected path and byte was worked out apart
      -- from nova-nix, by a separate model of upstream's hashing, which
      -- reproduces each upstream path testInputAddressed pins.
      runTest "a capture is upstream's derivation byte for byte: the script is the builder's one argument and an input source, the input derivation is kept, and the outputs are filled in under NAME-env" $
        captureOver [(dependencyHash, ["out"])] "hello" pinnedPlain $ \file ->
          assertEqual
            "ATerm"
            ( mconcat
                [ "Derive([(\"dev\",\"/nix/store/1j1rdgqrl057il91033x9a42m3dpv8jn-hello-env-dev\",\"\",\"\"),(\"out\",\"/nix/store/p88kda00yhj1266njjxjv85wc9gmyy50-hello-env\",\"\",\"\")],",
                  "[(\"/nix/store/33333333333333333333333333333333-dep.drv\",[\"out\"])],",
                  "[\"/nix/store/11111111111111111111111111111111-builder.sh\",\"/nix/store/kwl2469wkl5cc59zfmyapqx8qss0006n-get-env.sh\"],",
                  "\"x86_64-linux\",\"/nix/store/00000000000000000000000000000000-bash/bin/bash\",[\"/nix/store/kwl2469wkl5cc59zfmyapqx8qss0006n-get-env.sh\"],",
                  "[(\"awkward\",\"a\\\"b\\\\c\\nd\"),(\"builder\",\"/nix/store/00000000000000000000000000000000-bash/bin/bash\"),(\"dev\",\"/nix/store/1j1rdgqrl057il91033x9a42m3dpv8jn-hello-env-dev\"),(\"name\",\"hello-env\"),(\"out\",\"/nix/store/p88kda00yhj1266njjxjv85wc9gmyy50-hello-env\"),(\"outputs\",\"out dev\"),(\"stdenv\",\"/nix/store/66666666666666666666666666666666-stdenv\"),(\"system\",\"x86_64-linux\")])"
                ]
            )
            (drvFileATerm file)
            `andThen` assertEqual
              "paths"
              ( "/nix/store/yvas3gsdnwyjnx5kyynr61xw44g7zxg5-hello-env.drv",
                [("dev", "/nix/store/1j1rdgqrl057il91033x9a42m3dpv8jn-hello-env-dev"), ("out", "/nix/store/p88kda00yhj1266njjxjv85wc9gmyy50-hello-env")]
              )
              (drvFilePathTexts file),
      runTest "a structured target's capture is upstream's derivation: outputChecks gone, __json written again sorted, and name a variable" $
        captureOver [] "s" pinnedStructured $ \file ->
          assertEqual
            "paths"
            ( "/nix/store/afjmwc0jwaxg4vj83iahriiyv07an7wg-s-env.drv",
              [("lib", "/nix/store/4909gh3a4djv9kzqz9p2flajjpn16rw1-s-env-lib"), ("out", "/nix/store/92mbv40aavv2i3jcrykcjli26497ad5a-s-env")]
            )
            (drvFilePathTexts file)
            `andThen` assertEqual "__json" (Just "{\"a\":[1,\"x\"],\"name\":\"s\",\"outputs\":[\"out\",\"lib\"],\"z\":1}") (Map.lookup "__json" (drvEnv (drvFileDerivation file))),
      runTest "a fixed-output target's capture is upstream's derivation: its hash variables kept, its output input-addressed under NAME-env" $
        captureOver [] "f" pinnedFixed $ \file ->
          assertEqual
            "paths"
            ("/nix/store/sxi0cf2k4nk5nvvrs56wwpmy9imh1960-f-env.drv", [("out", "/nix/store/jr6119nmh8s1dj5z1063b22bsrimf0jf-f-env")])
            (drvFilePathTexts file),
      runTest "a script already among the input sources is there once" $
        assertRight "script" scriptPath $ \script ->
          let target = plain {drvInputSrcs = [script, source]}
           in assertRight "capture" (captureDerivation PosixHost script "hello" [] target) $
                assertEqual "inputSrcs" [script, source] . drvInputSrcs . drvFileDerivation,
      runTest "the four checks on references are removed and every other variable kept" $
        capture "hello" plain $ \_ file ->
          let result = drvFileDerivation file
           in assertEqual "env" (Map.fromList [("builder", "/bin/sh"), ("kept", "k"), ("name", "hello-env"), ("out", outputBytes result "out"), ("system", "x")]) (drvEnv result),
      runTest "under structured attributes outputChecks is removed, __json written as nlohmann's dump() writes it, and name is a variable" $
        capture "s" structured $ \_ file ->
          let result = drvFileDerivation file
           in assertEqual
                "env"
                (Map.fromList [("__json", "{\"a\":[1,2.5,\"x\"],\"name\":\"s\",\"z\":1}"), ("allowedReferences", "kept"), ("name", "s-env"), ("out", outputBytes result "out")])
                (drvEnv result),
      runTest "a fixed-output target's capture is input-addressed, its hash variables kept" $
        capture "f" fixed $ \_ file ->
          let result = drvFileDerivation file
           in assertEqual "outputs" [("out", "", "")] [(doName output, doHashAlgo output, doHash output) | output <- drvOutputs result]
                `andThen` assertEqual "outputHash" (Just (TE.encodeUtf8 fixedHash)) (Map.lookup "outputHash" (drvEnv result))
                `andThen` assertEqual "out" (outputBytes result "out") (fromMaybe "" (Map.lookup "out" (drvEnv result))),
      runTest "a builder whose base name is bash is taken, trailing slashes dropped" $
        foldr (andThen . (\builder -> taken plain {drvBuilder = builder})) Pass ["bash", "/bin/bash", "/nix/store/x-bash/bin/bash/", "/bin/bash//"],
      runTest "a builder of another base name is refused in upstream's words" $
        foldr (andThen . (\builder -> refused plain {drvBuilder = builder} NotBashBuilder)) Pass ["/bin/sh", "/bin/bash5", "", "/", "///", "bash.exe", "/bin/bash/x", "C:\\Program Files\\Git\\bin\\bash"]
          `andThen` assertEqual "message" "'nix develop' only works on derivations that use 'bash' as their builder" (captureFailureMessage NotBashBuilder),
      runTest "on Windows a builder named bash or bash.exe in any case is taken, after either slash" $
        foldr
          (andThen . (\builder -> takenOn WindowsHost plain {drvBuilder = builder}))
          Pass
          ["bash", "bash.exe", "BASH.EXE", "Bash", "/bin/bash", "C:\\Program Files\\Git\\bin\\bash.exe", "C:/Program Files/Git/bin/bash.exe", "/nix/store/x-bash/bin/bash.exe", "C:\\nix\\store\\x-bash\\bin\\bash.exe\\", "bash.exe//"],
      runTest "on Windows a builder of another base name is refused" $
        foldr
          (andThen . (\builder -> refusedOn WindowsHost plain {drvBuilder = builder} NotBashBuilder))
          Pass
          ["C:\\Windows\\System32\\cmd.exe", "/bin/sh", "bash5.exe", "xbash.exe", "bash.exee", "bash.exe.bat", "C:\\bin\\bash\\x.exe", "C:\\", "", "\\"],
      runTest "a floating content-addressed or impure output is refused" $
        refused plain {drvOutputs = [DerivationOutput "out" (StorePath "" "") "r:sha256" ""]} UncapturableOutputs
          `andThen` refused plain {drvOutputs = [DerivationOutput "out" (StorePath "" "") "r:sha256" "impure"]} UncapturableOutputs,
      -- Upstream defers every input-addressed and fixed output before
      -- anything reads the outputs together, so a fixed output beside
      -- others, or under another name than out, is captured.
      runTest "a fixed output beside another, or named other than out, is captured input-addressed" $
        let fixedOut = drvOutputs fixed
            renamed = [output {doName = "bin"} | output <- fixedOut]
            addressing file = [(doName output, doHashAlgo output, doHash output) | output <- drvOutputs (drvFileDerivation file)]
         in capture "f" fixed {drvOutputs = fixedOut <> [pendingOutput "dev"]} (\_ file -> assertEqual "beside" [("dev", "", ""), ("out", "", "")] (addressing file))
              `andThen` capture "f" fixed {drvOutputs = renamed} (\_ file -> assertEqual "renamed" [("bin", "", "")] (addressing file)),
      runTest "structured attributes that are not an object are refused" $
        foldr
          (andThen . (\json -> assertRight "script" scriptPath $ \script -> assertLeft json (drvFilePath <$> captureDerivation PosixHost script "s" [] structured {drvEnv = Map.insert "__json" (TE.encodeUtf8 json) (drvEnv structured)})))
          Pass
          ["null", "[1]", "{", "\"x\""],
      runTestM "the capture keeps the builder, input derivations, platform and every variable but the checks, name and the outputs" $
        either (pure . Fail . T.pack . show) (quickCheckPasses . QC.forAll genCaptureCase . capturedKeeps) scriptPath,
      runTest "the environment is read from the first output in name order that is a regular file of at least one byte" $
        assertEqual "out" (Just "out") (environmentOutput (Map.fromList [("dev", RegularFile 0), ("lib", NotRegularFile), ("out", RegularFile 10)]))
          `andThen` assertEqual "a" (Just "a") (environmentOutput (Map.fromList [("a", RegularFile 5), ("b", RegularFile 9)])),
      runTest "no output holding such a file is upstream's missing environment" $
        assertEqual "none" Nothing (environmentOutput (Map.fromList [("dev", RegularFile 0), ("out", NotRegularFile)]))
          `andThen` assertEqual "message" "get-env.sh failed to produce an environment" noEnvironmentMessage
    ]
  where
    bash = "/nix/store/00000000000000000000000000000000-bash/bin/bash"
    source = StorePath "11111111111111111111111111111111" "builder.sh"
    pathBytes = TE.encodeUtf8 . storePathToText defaultStoreDir
    outputBytes drv name = maybe "" (pathBytes . doPath) (find ((== name) . doName) (drvOutputs drv))
    plain =
      (plainDerivation "hello" [("allowedReferences", "a"), ("allowedRequisites", "b"), ("disallowedReferences", "c"), ("disallowedRequisites", "d"), ("kept", "k")])
        { drvBuilder = bash,
          drvInputSrcs = [source]
        }
    -- The targets the pinned captures are made of, as upstream reads them
    -- from the store: filled in, with the checks and the structured
    -- attributes' outputChecks still there.
    dependencyHash = "8ce3e71ef8635d2bf27913bb680d7f88ad0238ea42c779c4b30f4e587d07da8e" :: Text
    pinnedPlain =
      Derivation
        { drvOutputs = [DerivationOutput "dev" (StorePath "44444444444444444444444444444444" "hello-dev") "" "", DerivationOutput "out" (StorePath "55555555555555555555555555555555" "hello") "" ""],
          drvInputDrvs = Map.singleton (StorePath "33333333333333333333333333333333" "dep.drv") ["out"],
          drvInputSrcs = [source],
          drvPlatform = X86_64_Linux,
          drvBuilder = bash,
          drvArgs = ["-e", pathBytes source],
          drvEnv =
            Map.fromList
              [ ("allowedReferences", "x"),
                ("allowedRequisites", "y"),
                ("awkward", "a\"b\\c\nd"),
                ("builder", bash),
                ("dev", "/nix/store/44444444444444444444444444444444-hello-dev"),
                ("disallowedReferences", "z"),
                ("disallowedRequisites", "w"),
                ("name", "hello"),
                ("out", "/nix/store/55555555555555555555555555555555-hello"),
                ("outputs", "out dev"),
                ("stdenv", "/nix/store/66666666666666666666666666666666-stdenv"),
                ("system", "x86_64-linux")
              ]
        }
    pinnedStructured =
      Derivation
        { drvOutputs = [DerivationOutput "lib" (StorePath "44444444444444444444444444444444" "s-lib") "" "", DerivationOutput "out" (StorePath "55555555555555555555555555555555" "s") "" ""],
          drvInputDrvs = Map.empty,
          drvInputSrcs = [],
          drvPlatform = X86_64_Linux,
          drvBuilder = bash,
          drvArgs = ["-e", pathBytes source],
          drvEnv =
            Map.fromList
              [ ("__json", "{ \"z\": 1, \"outputChecks\": { \"out\": { \"allowedReferences\": [] } }, \"a\": [1, \"x\"], \"name\": \"s\", \"outputs\": [\"out\", \"lib\"] }"),
                ("allowedReferences", "kept"),
                ("lib", "/nix/store/44444444444444444444444444444444-s-lib"),
                ("name", "s"),
                ("out", "/nix/store/55555555555555555555555555555555-s")
              ]
        }
    pinnedFixed =
      Derivation
        { drvOutputs = [DerivationOutput "out" (StorePath "77777777777777777777777777777777" "f") "r:sha256" fixedHash],
          drvInputDrvs = Map.empty,
          drvInputSrcs = [],
          drvPlatform = X86_64_Linux,
          drvBuilder = bash,
          drvArgs = [],
          drvEnv =
            Map.fromList
              [ ("builder", bash),
                ("name", "f"),
                ("out", "/nix/store/77777777777777777777777777777777-f"),
                ("outputHash", TE.encodeUtf8 fixedHash),
                ("outputHashAlgo", "sha256"),
                ("outputHashMode", "recursive"),
                ("system", "x86_64-linux")
              ]
        }
    -- Upstream reads a structured derivation's name from __json; the
    -- variable it adds is the capture's alone.
    structured =
      (plainDerivation "s" [])
        { drvBuilder = bash,
          drvEnv =
            Map.fromList
              [ ("__json", "{ \"z\": 1, \"outputChecks\": { \"out\": { \"allowedReferences\": [] } }, \"a\": [1, 2.5, \"x\"], \"name\": \"s\" }"),
                ("allowedReferences", "kept"),
                ("out", "")
              ]
        }
    fixedHash = "0000000000000000000000000000000000000000000000000000000000000000" :: Text
    fixed =
      (plainDerivation "f" [("outputHash", TE.encodeUtf8 fixedHash), ("outputHashAlgo", "sha256"), ("outputHashMode", "recursive")])
        { drvBuilder = bash,
          drvOutputs = [DerivationOutput "out" (StorePath "22222222222222222222222222222222" "f") "r:sha256" fixedHash]
        }

-- | A derivation the capture takes, from 'genFillCase''s: a builder that
-- is bash, its outputs input-addressed, no structured attributes, and
-- some of the checks on references set.
genCaptureCase :: QC.Gen FillCase
genCaptureCase = do
  FillCase name inputHashes drv <- genFillCase
  directory <- genFieldBytes
  checks <- QC.sublistOf ["allowedReferences", "allowedRequisites", "disallowedReferences", "disallowedRequisites"]
  values <- traverse (const genFieldBytes) checks
  pure
    ( FillCase
        name
        inputHashes
        drv
          { drvBuilder = BS8.filter (/= '/') directory <> "/bash",
            drvOutputs = [output {doHashAlgo = "", doHash = ""} | output <- drvOutputs drv],
            drvEnv = Map.union (Map.fromList (zip checks values)) (Map.delete "__json" (drvEnv drv))
          }
    )

-- | What a capture of a generated derivation keeps: everything but the
-- checks on references, @name@ and the outputs and their variables, with
-- the script its one argument and among its input sources once.
capturedKeeps :: StorePath -> FillCase -> QC.Property
capturedKeeps script (FillCase name inputHashes drv) =
  case captureDerivation PosixHost script name inputHashes drv of
    Left failure -> QC.counterexample (show failure) False
    Right file ->
      let result = drvFileDerivation file
          outputNames = map doName (drvOutputs drv)
          rest d = foldr Map.delete (drvEnv d) ("name" : outputNames <> ["allowedReferences", "allowedRequisites", "disallowedReferences", "disallowedRequisites"])
       in ( drvBuilder result,
            drvInputDrvs result,
            drvPlatform result,
            sort (map doName (drvOutputs result)),
            rest result,
            drvArgs result,
            Set.fromList (drvInputSrcs result),
            length (filter (== script) (drvInputSrcs result)),
            Map.lookup "name" (drvEnv result)
          )
            QC.=== ( drvBuilder drv,
                     drvInputDrvs drv,
                     drvPlatform drv,
                     sort outputNames,
                     rest drv,
                     [TE.encodeUtf8 (storePathToText defaultStoreDir script)],
                     Set.insert script (Set.fromList (drvInputSrcs drv)),
                     1,
                     Just (TE.encodeUtf8 (name <> "-env"))
                   )

-- ---------------------------------------------------------------------------
-- Tests: develop's captured environment and rcfile
-- ---------------------------------------------------------------------------

-- | The captured environment and the scripts made from it.  Three of the
-- fixtures in test/data/develop are what upstream's get-env.sh (2.35.4)
-- writes when bash 5.3 runs it over a stand-in stdenv setup: one output,
-- three, and structured attributes with two.  Two more are small
-- documents for the rewriting rules.  Each golden is what upstream's own
-- code makes of a fixture: develop.cc's BuildEnvironment, makeRcScript and
-- the rcfile lines of CmdDevelop::run, with util.cc's escapeShellArgAlways
-- and rewriteStrings, built against nlohmann_json 3.11.3 with the store
-- taken out.
testDevelopEnvironment :: IO [Bool]
testDevelopEnvironment = do
  putStrLn "develop/environment"
  tmpBase <- getTemporaryDirectory
  sequence $
    map dumpGolden developFixtures
      <> [rcfileGolden fixture mode | fixture <- developFixtures, mode <- developModes]
      <> [rcfileRemoval fixture mode | fixture <- developFixtures, mode <- developModes]
      <> map (rcfileGolden "one-output") promptModes
      <> [ scriptGolden "rewrites" (ScriptDirectories "/w" "/t") [],
           scriptGolden "paths" (ScriptDirectories "/" "/t/") [ScriptFile "/t/.attrs.sh" "declare x=1", ScriptFile "/t/.attrs.json" "{\"x\":1}"],
           runTestM "the structured attributes' files are written to the temporary directory" $
             withDevelopFixture "structured" $ \env ->
               pure . assertRight "script" (environmentScript goldenDirectories env) $ \script ->
                 assertEqual
                   "files"
                   [ScriptFile (goldenTemporary <> "/.attrs.sh") (attrsFileBytes attrsSh env), ScriptFile (goldenTemporary <> "/.attrs.json") (attrsFileBytes attrsJson env)]
                   (scriptFiles script),
           runTestM "a script without structured attributes names no files" $
             withDevelopFixture "several-outputs" $ \env ->
               pure (assertRight "script" (environmentScript goldenDirectories env) (assertEqual "files" [] . scriptFiles)),
           runTestM "a variable of a kind get-env.sh writes as unknown is dropped" $
             withDevelopFixture "one-output" $ \env ->
               pure (assertEqual "dropped" [Nothing, Nothing, Just "impure"] [kept <$> Map.lookup name (beVariables env) | name <- ["BASHOPTS", "NIX_FIXTURE_COUNT", "IN_NIX_SHELL"]]),
           runTest "a variable of any kind but the four is dropped" $
             assertEqual
               "dropped"
               (Right (BuildEnvironment Map.empty Map.empty Nothing))
               (parseBuildEnvironment "{\"bashFunctions\":{},\"variables\":{\"i\":{\"type\":\"integer\",\"value\":3},\"r\":{\"type\":\"unknown\"}}}"),
           runTest "a document of another shape is refused" $
             assertEqual "accepted" [] [document | document <- malformedEnvironments, isRight (parseBuildEnvironment document)],
           runTest "a shell's system is the environment's, or nova-nix's own where it names none" $
             let systemOf variables = environmentSystem (BuildEnvironment (Map.fromList variables) Map.empty Nothing)
              in assertEqual "named" (Right I686_Linux) (systemOf [("system", ExportedString "i686-linux")])
                   `andThen` assertEqual "none" (Right currentPlatform) (systemOf [])
                   `andThen` assertEqual "not a string" (Left "bash variable is not a string") (systemOf [("system", IndexedArray ["i686-linux"])]),
           runTest "ignoreVars is upstream's" $
             assertEqual "ignoreVars" (Set.fromList upstreamIgnoreVars) ignoreVars,
           runTest "a variable in ignoreVars is left as the shell has it"
             $ assertRight "script" (developScript (("KEPT", ExportedString "k") : ("outputs", ShellString "") : [(name, ExportedString "x") | name <- upstreamIgnoreVars]))
             $ assertEqual "assigned" ["KEPT", "outputs"] . assignedNames,
           runTest "an outputs string splits on carriage returns too"
             $ assertRight "script" (developScript [("a", ShellString "/s/a"), ("b", ShellString "/s/b"), ("outputs", ShellString "a\rb"), ("v", ShellString "/s/a /s/b")])
             $ assertEqual "v" True . BS.isInfixOf "\nv='/w/outputs/a /w/outputs/b'\n" . scriptText,
           runTest "an outputs array names the outputs, the first of two with one path taking it"
             $ assertRight "script" (developScript [("a", ShellString "/s/same"), ("b", ShellString "/s/same"), ("outputs", IndexedArray ["b", "a"]), ("v", ShellString "/s/same")])
             $ assertEqual "v" True . BS.isInfixOf "\nv='/w/outputs/b'\n" . scriptText,
           runTest "an outputs associative array names the outputs by its keys"
             $ assertRight "script" (developScript [("a", ShellString "/s/a"), ("b", ShellString "/s/b"), ("outputs", AssociativeArray (Map.fromList [("a", "/s/x"), ("b", "/s/y")])), ("v", ShellString "/s/a /s/b /s/x")])
             $ assertEqual "v" True . BS.isInfixOf "\nv='/w/outputs/a /w/outputs/b /s/x'\n" . scriptText,
           runTest "an environment with no outputs is refused in upstream's words" $
             assertEqual "refused" (Left "derivation does not have an 'outputs' attribute") (scriptText <$> developScript [("out", ShellString "/s/o")]),
           runTest "an output's variable that is not a string is refused in upstream's words" $
             assertEqual "refused" (Left "bash variable is not a string") (scriptText <$> developScript [("outputs", ShellString "out"), ("out", IndexedArray ["/s/o"])]),
           runTest "structured attributes' outputs that are not an associative array are refused in upstream's words" $
             assertEqual "refused" (Left "bash variable is not an associative array") (scriptText <$> structuredScript [("outputs", ShellString "out"), ("out", ShellString "/s/o")]),
           runTest "an output with no variable is refused" $
             assertEqual "refused" (Left "the build environment has no variable 'out'") (scriptText <$> developScript [("outputs", ShellString "out")]),
           runTest "structured attributes with no file variable are refused" $
             assertEqual "refused" (Left "the build environment has no variable 'NIX_ATTRS_SH_FILE'") (scriptText <$> structuredScript [("outputs", AssociativeArray (Map.singleton "out" "/s/o"))]),
           runTest "a file variable that is not a string is refused in upstream's words" $
             assertEqual "refused" (Left "bash variable is not a string") (scriptText <$> structuredScript [("NIX_ATTRS_SH_FILE", IndexedArray []), ("outputs", AssociativeArray (Map.singleton "out" "/s/o"))]),
           runTest "a replacement holding what it replaces is refused where upstream's replacing never ends" $
             assertEqual "accepted" [] [path | path <- ["/w", "", "/w/outputs"], isRight (developScript [("outputs", ShellString "out"), ("out", ShellString path)])],
           runTest "a replacement holding what it replaces is harmless where the script does not hold it" $
             assertEqual "refused" [] [path | path <- ["/w", "/w/", "/w/outputs"], isLeft (developScript [("outputs", ShellString "HOME"), ("HOME", ShellString path)])],
           runTest "a path that is its own replacement is left as it is"
             $ assertRight "script" (developScript [("outputs", ShellString "out"), ("out", ShellString "/w/outputs/out")])
             $ assertEqual "out" True . BS.isInfixOf "\nout='/w/outputs/out'\n" . scriptText,
           runTestM "reading what is written gives the environment back" $
             quickCheckPasses (QC.forAll genBuildEnvironment (\env -> parseBuildEnvironment (renderJson (buildEnvironmentJson env)) QC.=== Right env)),
           shellWordLaw (tmpBase </> "nova-nix-test-shell-word")
         ]
  where
    dumpGolden fixture =
      runTestM (fixture <> ": written back as upstream's toJSON writes it") $
        withDevelopFixture fixture $ \env -> do
          expected <- BS.readFile (developData (fixture <> ".dump.json"))
          pure (assertEqual "dump" expected (renderJson (buildEnvironmentJson env)))
    rcfileGolden fixture (modeName, mode) =
      runTestM (fixture <> ": the " <> modeName <> " rcfile is upstream's") $
        withDevelopFixture fixture $ \env -> do
          expected <- BS.readFile (developData (fixture <> "." <> modeName <> ".rcfile"))
          pure . assertRight "script" (environmentScript goldenDirectories env) $
            assertEqual "rcfile" expected . renderRcfile (Shell goldenRcfile mode "bash" RemovedByRcfile)
    rcfileRemoval fixture (modeName, mode) =
      runTestM (fixture <> ": the " <> modeName <> " rcfile its caller removes is the same without the line that removes it") $
        withDevelopFixture fixture $ \env ->
          pure . assertRight "script" (environmentScript goldenDirectories env) $ \script ->
            let rcfile = renderRcfile . Shell goldenRcfile mode "bash"
                removal = "command rm -f '" <> goldenRcfile <> "'"
                withoutRemoval = BS8.unlines . filter (/= removal) . BS8.lines
             in assertEqual "one removal line" 1 (length (filter (== removal) (BS8.lines (rcfile RemovedByRcfile script))))
                  `andThen` assertEqual "none" 0 (length (filter (== removal) (BS8.lines (rcfile RemovedByCaller script))))
                  `andThen` assertEqual "otherwise the same" (withoutRemoval (rcfile RemovedByRcfile script)) (rcfile RemovedByCaller script)
    scriptGolden fixture directories files =
      runTestM (fixture <> ": the script is upstream's") $
        withDevelopFixture fixture $ \env -> do
          expected <- BS.readFile (developData (fixture <> ".script"))
          pure . assertRight "script" (environmentScript directories env) $ \script ->
            assertEqual "script" expected (scriptText script) `andThen` assertEqual "files" files (scriptFiles script)
    goldenRcfile = "/tmp/nix-shell.Xc9Tq2"
    goldenDirectories = ScriptDirectories "/home/user/project" goldenTemporary
    goldenTemporary = "/tmp/nix-develop-4242-0"
    developModes =
      [ ("interactive", Interactive (Prompt "" "" "")),
        ("prompts", Interactive goldenPrompt),
        ("command", RunCommand ("make" :| ["CFLAGS=-O2 -g", "it's"])),
        ("phase", RunPhase "build")
      ]
    promptModes =
      [ ("prompt", Interactive (Prompt (bashPrompt goldenPrompt) "" "")),
        ("prompt-prefix", Interactive (Prompt "" (bashPromptPrefix goldenPrompt) "")),
        ("prompt-suffix", Interactive (Prompt "" "" (bashPromptSuffix goldenPrompt)))
      ]
    goldenPrompt = Prompt "\\[\\e[1;32m\\]dev\\$ " "(nix) " " it's"
    attrsFileBytes field env = maybe "" (TE.encodeUtf8 . field) (beAttrsFiles env)
    kept variable = case variable of
      ExportedString s -> s
      ShellString s -> s
      _ -> ""
    developScript variables = environmentScript (ScriptDirectories "/w" "/t") (BuildEnvironment (Map.fromList variables) Map.empty Nothing)
    structuredScript variables = environmentScript (ScriptDirectories "/w" "/t") (BuildEnvironment (Map.fromList variables) Map.empty (Just (AttrsFiles "" "")))
    -- The names a script assigns a quoted string to.
    assignedNames script = [name | line <- BS8.lines (scriptText script), (name, rest) <- [BS8.break (== '=') line], "='" `BS.isPrefixOf` rest]

-- | The fixtures get-env.sh wrote, each with goldens in every mode.
developFixtures :: [Text]
developFixtures = ["one-output", "several-outputs", "structured"]

-- | A file of test/data/develop.
developData :: Text -> FilePath
developData name = "test" </> "data" </> "develop" </> T.unpack name

-- | Run a check over a fixture's environment as 'parseBuildEnvironment'
-- reads it.
withDevelopFixture :: Text -> (BuildEnvironment -> IO TestResult) -> IO TestResult
withDevelopFixture fixture check = do
  document <- BS.readFile (developData (fixture <> ".json"))
  either (pure . Fail . ("fixture: " <>)) check (parseBuildEnvironment document)

-- | Upstream's @ignoreVars@ (develop.cc).
upstreamIgnoreVars :: [Text]
upstreamIgnoreVars = ["BASHOPTS", "HOME", "NIX_BUILD_TOP", "NIX_ENFORCE_PURITY", "NIX_LOG_FD", "NIX_REMOTE", "PPID", "SHELLOPTS", "SSL_CERT_FILE", "TEMP", "TEMPDIR", "TERM", "TMP", "TMPDIR", "TZ", "UID"]

-- | Documents upstream's reader has no defined answer for, each refused.
malformedEnvironments :: [BS.ByteString]
malformedEnvironments =
  [ "{\"bashFunctions\":{},\"variables\":{\"v\":{\"type\":\"var\",\"value\":\"\xff\"}}}",
    "[]",
    "{\"bashFunctions\":{}}",
    "{\"variables\":{}}",
    "{\"bashFunctions\":[],\"variables\":{}}",
    "{\"bashFunctions\":{\"f\":1},\"variables\":{}}",
    "{\"bashFunctions\":{},\"variables\":{\"v\":\"x\"}}",
    "{\"bashFunctions\":{},\"variables\":{\"v\":{\"value\":\"x\"}}}",
    "{\"bashFunctions\":{},\"variables\":{\"v\":{\"type\":1,\"value\":\"x\"}}}",
    "{\"bashFunctions\":{},\"variables\":{\"v\":{\"type\":\"exported\"}}}",
    "{\"bashFunctions\":{},\"variables\":{\"v\":{\"type\":\"var\",\"value\":1}}}",
    "{\"bashFunctions\":{},\"variables\":{\"v\":{\"type\":\"array\",\"value\":[\"a\",1]}}}",
    "{\"bashFunctions\":{},\"variables\":{\"v\":{\"type\":\"array\",\"value\":{}}}}",
    "{\"bashFunctions\":{},\"variables\":{\"v\":{\"type\":\"associative\",\"value\":[]}}}",
    "{\"bashFunctions\":{},\"variables\":{\"v\":{\"type\":\"associative\",\"value\":{\"k\":null}}}}",
    "{\"bashFunctions\":{},\"variables\":{},\"structuredAttrs\":null}",
    "{\"bashFunctions\":{},\"variables\":{},\"structuredAttrs\":{\".attrs.sh\":\"\"}}",
    "{\"bashFunctions\":{},\"variables\":{},\"structuredAttrs\":{\".attrs.sh\":\"\",\".attrs.json\":{}}}"
  ]

-- | Environments of every shape: any text, control characters and quotes
-- among it, in names, values, function bodies and the files.
genBuildEnvironment :: QC.Gen BuildEnvironment
genBuildEnvironment =
  BuildEnvironment
    <$> genEntries genVariable
    <*> genEntries genAnyText
    <*> QC.oneof [pure Nothing, Just <$> (AttrsFiles <$> genAnyText <*> genAnyText)]
  where
    genEntries genValue = Map.fromList <$> QC.resize 6 (QC.listOf ((,) <$> genAnyText <*> genValue))
    genVariable =
      QC.oneof
        [ ShellString <$> genAnyText,
          ExportedString <$> genAnyText,
          IndexedArray <$> QC.resize 4 (QC.listOf genAnyText),
          AssociativeArray <$> genEntries genAnyText
        ]
    genAnyText = T.pack <$> QC.resize 12 (QC.listOf (QC.frequency [(4, QC.arbitrary), (1, QC.elements "'\"\\\n\t\0{}[]")]))

-- | A POSIX sh reads a word 'escapeShellArgAlways' quotes back as the same
-- bytes, whatever they are but NUL, which no shell word holds.
shellWordLaw :: FilePath -> IO Bool
shellWordLaw scriptPath
  | SI.os == "mingw32" = True <$ putStrLn "  SKIP  a POSIX sh reads an escapeShellArgAlways word back: POSIX only"
  | otherwise =
      runTestM "a POSIX sh reads an escapeShellArgAlways word back as the same bytes" $
        quickCheckPasses (QC.forAll genWord (QC.ioProperty . readBack))
  where
    genWord = BS.pack <$> QC.resize 16 (QC.listOf (QC.frequency [(1, pure 0x27), (1, QC.elements [0x5c, 0x22, 0x24, 0x60, 0x0a]), (4, QC.choose (1, 255))]))
    readBack word = do
      BS.writeFile scriptPath ("printf '%s' " <> escapeShellArgAlways word)
      printed <-
        Proc.withCreateProcess (Proc.proc "/bin/sh" [scriptPath]) {Proc.std_out = Proc.CreatePipe, Proc.env = Just [("LC_ALL", "C")]} $ \_ out _ process -> do
          bytes <- maybe (pure BS.empty) BS.hGetContents out
          code <- Proc.waitForProcess process
          pure (code, bytes)
      pure (printed QC.=== (ExitSuccess, word))

-- ---------------------------------------------------------------------------
-- Tests: develop's shell and its command line
-- ---------------------------------------------------------------------------

-- | What @develop@'s shell runs and the environment it starts with, and
-- how the command line gives them, each refusal in upstream's words.
testDevelopShell :: IO [Bool]
testDevelopShell = do
  putStrLn "develop/shell"
  sequence
    [ runTest "a phase, a command, or else an interactive shell with the prompt" $
        assertEqual "phase" (Right (RunPhase "build")) (shellModeFor Nothing (Just "build") prompt)
          `andThen` assertEqual "command" (Right (RunCommand ("sh" :| ["-c", "true"]))) (shellModeFor (Just ("sh" :| ["-c", "true"])) Nothing prompt)
          `andThen` assertEqual "interactive" (Right (Interactive prompt)) (shellModeFor Nothing Nothing prompt),
      runTest "a command beside a phase is refused in upstream's words" $
        assertEqual "both" (Left "you cannot use both '--command' and '--phase'") (shellModeFor (Just ("true" :| [])) (Just "build") prompt),
      runTest "an interactive shell reads the rcfile through --rcfile, a command or a phase runs it as a script" $
        assertEqual "interactive" ["--rcfile", "/t/rc"] (shellArguments (Interactive prompt) "/t/rc")
          `andThen` assertEqual "command" ["/t/rc"] (shellArguments (RunCommand ("true" :| [])) "/t/rc")
          `andThen` assertEqual "phase" ["/t/rc"] (shellArguments (RunPhase "build") "/t/rc")
          `andThen` assertEqual "program" "bash" bashProgram,
      runTest "the caller's environment, set variables replacing its own and unset ones removed, then NIX_GCROOT and SHELL" $
        assertEqual
          "environment"
          (Right (Map.fromList [("A", "set"), ("C", "c"), ("NIX_GCROOT", gcroot), ("SHELL", "bash")]))
          (shellEnvironment MatchExactly "bash" (changes CallerEnvironment [] ["B", "NIX_GCROOT"] [("A", "set"), ("SHELL", "zsh")]) gcroot caller),
      runTest "SHELL names the program the shell is started as, whatever the flags set it to" $
        assertEqual
          "program"
          (Right (Just "C:\\Program Files\\Git\\bin\\bash.exe"))
          (Map.lookup "SHELL" <$> shellEnvironment MatchExactly "C:\\Program Files\\Git\\bin\\bash.exe" (changes CallerEnvironment [] [] [("SHELL", "zsh")]) gcroot (readable (Map.insert "SHELL" "sh" callerVariables))),
      runTest "a POSIX host starts bash, and a Windows host the builder in the store's spelling" $
        assertEqual "posix" (Right "bash") (shellProgramFor PosixHost SpawnNative windowsStore "/nix/store/abc-bash/bin/bash")
          `andThen` assertEqual "windows, in the store" (Right "C:\\nix\\store/abc-bash/bin/bash.exe") (shellProgramFor WindowsHost SpawnNative windowsStore "/nix/store/abc-bash/bin/bash.exe")
          `andThen` assertEqual "windows, off the store" (Right "C:\\Program Files\\Git\\bin\\bash.exe") (shellProgramFor WindowsHost SpawnNative windowsStore "C:\\Program Files\\Git\\bin\\bash.exe")
          `andThen` assertEqual "windows, a store of the canonical spelling" (Right "/nix/store/abc-bash/bin/bash.exe") (shellProgramFor WindowsHost SpawnNative defaultStoreDir "/nix/store/abc-bash/bin/bash.exe")
          `andThen` assertEqual "windows, a builder is cut at its first NUL as a build cuts it" (Right "C:\\nix\\store/abc-bash/bin/bash.exe") (shellProgramFor WindowsHost SpawnNative windowsStore "/nix/store/abc-bash/bin/bash.exe\0junk")
          `andThen` assertEqual "windows, a builder that names no program" (Left "the derivation's builder is not valid UTF-8, so it names no Windows program") (shellProgramFor WindowsHost SpawnNative windowsStore "C:\\bash\\\xff.exe")
          `andThen` assertEqual "posix, whatever the builder" (Right "bash") (shellProgramFor PosixHost SpawnNative windowsStore "C:\\bash\\\xff.exe"),
      runTest "a Windows host does not start a builder the build would start through a launcher or not at all" $
        assertEqual
          "launcher"
          (Left "the derivation's builder runs through the launcher /w/qemu in a build, and a shell on Windows starts it without one")
          (shellProgramFor WindowsHost (SpawnThrough "/w/qemu") windowsStore "/nix/store/abc-bash/bin/bash.exe")
          `andThen` assertEqual
            "unsupported"
            (Left "no way to run a aarch64-linux builder on this machine, so there is no shell to start")
            (shellProgramFor WindowsHost (SpawnUnsupported "aarch64-linux") windowsStore "/nix/store/abc-bash/bin/bash.exe")
          `andThen` assertEqual "a POSIX host starts bash whichever way the build spawns" (Right ["bash", "bash"]) (traverse (\spawn -> shellProgramFor PosixHost spawn windowsStore "/nix/store/abc-bash/bin/bash") [SpawnThrough "/w/qemu", SpawnUnsupported "aarch64-linux"]),
      runTest "the rcfile removes itself where nova-nix is replaced by the shell, and its caller removes it where nova-nix waits" $
        assertEqual "posix" RemovedByRcfile (rcfileRemovalFor PosixHost)
          `andThen` assertEqual "windows" RemovedByCaller (rcfileRemovalFor WindowsHost),
      runTest "a Windows process is started with the text of the program, the arguments and each variable" $
        assertEqual
          "start"
          (Right ("C:\\bash.exe", ["--rcfile", "C:\\t\\rc"], [("A", "a"), ("B", "caf\233"), ("NIX_GCROOT", "/s/g")]))
          (windowsStart "C:\\bash.exe" ["--rcfile", "C:\\t\\rc"] (Map.fromList [("A", "a"), ("B", "caf\195\169"), ("NIX_GCROOT", "/s/g")])),
      runTest "a Windows process is not started with bytes that have no UTF-16 form, and the refusal names which" $
        assertEqual "program" (Left "the shell's path is not valid UTF-8, so it has no UTF-16 form") (windowsStart "\xff" [] Map.empty)
          `andThen` assertEqual "argument" (Left "an argument of the shell is not valid UTF-8, so it has no UTF-16 form") (windowsStart "bash" ["ok", "\xc3"] Map.empty)
          `andThen` assertEqual "value" (Left "the value of the environment variable 'B' is not valid UTF-8, so it has no UTF-16 form") (windowsStart "bash" [] (Map.fromList [("A", "a"), ("B", "\xff")]))
          `andThen` assertEqual "name" (Left "the name of the environment variable 'X\65533' is not valid UTF-8, so it has no UTF-16 form") (windowsStart "bash" [] (Map.fromList [("X\xff", "v")])),
      runTest "--ignore-env keeps only the variables --keep-env-var names, with those --set-env-var sets" $
        assertEqual
          "environment"
          (Right (Map.fromList [("B", "b"), ("D", "d"), ("NIX_GCROOT", gcroot), ("SHELL", "bash")]))
          (shellEnvironment MatchExactly "bash" (changes EmptyEnvironment ["B", "missing"] [] [("D", "d")]) gcroot caller),
      runTest "--unset-env-var under --ignore-env, and --keep-env-var without it, are refused in upstream's words" $
        assertEqual "unset" (Left "--unset-env-var does not make sense with --ignore-env") (shellEnvironment MatchExactly "bash" (changes EmptyEnvironment [] ["A"] []) gcroot caller)
          `andThen` assertEqual "keep" (Left "--keep-env-var does not make sense without --ignore-env") (shellEnvironment MatchExactly "bash" (changes CallerEnvironment ["A"] [] []) gcroot caller),
      runTest "a name setenv refuses is left out, as upstream's replaceEnv goes on without it" $
        assertEqual
          "names"
          (Right ["A", "B", "C", "NIX_GCROOT", "SHELL", "x"])
          (Map.keys <$> shellEnvironment MatchExactly "bash" (changes CallerEnvironment [] [] [("", "empty"), ("A=B", "eq"), ("x", "y")]) gcroot caller),
      runTest "POSIX matches names by their bytes and Windows ignoring the case of ASCII letters" $
        assertEqual "posix" MatchExactly (nameMatchingFor PosixHost)
          `andThen` assertEqual "windows" MatchIgnoringAsciiCase (nameMatchingFor WindowsHost),
      runTest "--ignore-env --keep-env-var keeps a variable the caller holds in another case, as the caller spells it" $
        assertEqual
          "windows"
          (Right (Map.fromList [("Path", "C:\\bin"), ("NIX_GCROOT", gcroot), ("SHELL", "bash")]))
          (shellEnvironment MatchIgnoringAsciiCase "bash" (changes EmptyEnvironment ["PATH"] [] []) gcroot (readable (Map.fromList [("Path", "C:\\bin"), ("Other", "o")])))
          `andThen` assertEqual
            "posix"
            (Right (Map.fromList [("NIX_GCROOT", gcroot), ("SHELL", "bash")]))
            (shellEnvironment MatchExactly "bash" (changes EmptyEnvironment ["PATH"] [] []) gcroot (readable (Map.fromList [("Path", "C:\\bin"), ("Other", "o")]))),
      runTest "--unset-env-var removes a variable the caller holds in another case" $
        assertEqual
          "windows"
          (Right (Map.fromList [("Other", "o"), ("NIX_GCROOT", gcroot), ("SHELL", "bash")]))
          (shellEnvironment MatchIgnoringAsciiCase "bash" (changes CallerEnvironment [] ["PATH"] []) gcroot (readable (Map.fromList [("Path", "C:\\bin"), ("Other", "o")])))
          `andThen` assertEqual
            "posix"
            (Right (Map.fromList [("Path", "C:\\bin"), ("Other", "o"), ("NIX_GCROOT", gcroot), ("SHELL", "bash")]))
            (shellEnvironment MatchExactly "bash" (changes CallerEnvironment [] ["PATH"] []) gcroot (readable (Map.fromList [("Path", "C:\\bin"), ("Other", "o")]))),
      runTest "--set-env-var replaces the caller's variable of any case, leaving one, spelled as the flag spells it" $
        assertEqual
          "windows"
          (Right (Map.fromList [("PATH", "x"), ("Other", "o"), ("NIX_GCROOT", gcroot), ("SHELL", "bash")]))
          (shellEnvironment MatchIgnoringAsciiCase "bash" (changes CallerEnvironment [] [] [("PATH", "x")]) gcroot (readable (Map.fromList [("Path", "C:\\bin"), ("Other", "o")])))
          `andThen` assertEqual
            "posix"
            (Right (Map.fromList [("PATH", "x"), ("Path", "C:\\bin"), ("Other", "o"), ("NIX_GCROOT", gcroot), ("SHELL", "bash")]))
            (shellEnvironment MatchExactly "bash" (changes CallerEnvironment [] [] [("PATH", "x")]) gcroot (readable (Map.fromList [("Path", "C:\\bin"), ("Other", "o")]))),
      runTest "NIX_GCROOT and SHELL replace the caller's of any case, and only ASCII letters are matched" $
        assertEqual
          "windows"
          (Right (Map.fromList [("NIX_GCROOT", gcroot), ("SHELL", "bash"), ("\xe0", "e")]))
          (shellEnvironment MatchIgnoringAsciiCase "bash" (changes CallerEnvironment [] ["\xc0"] []) gcroot (readable (Map.fromList [("Shell", "sh"), ("nix_gcroot", "g"), ("\xe0", "e")]))),
      runTest "a variable with no byte reading is refused only when it reaches the shell, and the refusal names it" $
        assertEqual "kept in the caller's environment" (Left refusal) (shellEnvironment MatchExactly "bash" (changes CallerEnvironment [] [] []) gcroot unreadable)
          `andThen` assertEqual "its name has none" (Left "the name of 'N'") (shellEnvironment MatchExactly "bash" (changes CallerEnvironment [] [] []) gcroot (ProcessEnvironment Map.empty [UnreadableVariable Nothing "the name of 'N'"]))
          `andThen` assertEqual "left out by --ignore-env" (Right (Map.fromList [("NIX_GCROOT", gcroot), ("SHELL", "bash")])) (shellEnvironment MatchExactly "bash" (changes EmptyEnvironment [] [] []) gcroot unreadable)
          `andThen` assertEqual "left out by --ignore-env, its name has none" (Right (Map.fromList [("NIX_GCROOT", gcroot), ("SHELL", "bash")])) (shellEnvironment MatchExactly "bash" (changes EmptyEnvironment ["N"] [] []) gcroot (ProcessEnvironment Map.empty [UnreadableVariable Nothing "the name of 'N'"]))
          `andThen` assertEqual "kept by --keep-env-var" (Left refusal) (shellEnvironment MatchExactly "bash" (changes EmptyEnvironment ["BAD"] [] []) gcroot unreadable)
          `andThen` assertEqual "removed by --unset-env-var" (Right (Map.fromList [("NIX_GCROOT", gcroot), ("SHELL", "bash")])) (shellEnvironment MatchExactly "bash" (changes CallerEnvironment [] ["BAD"] []) gcroot unreadable)
          `andThen` assertEqual "replaced by --set-env-var" (Right (Map.fromList [("BAD", "ok"), ("NIX_GCROOT", gcroot), ("SHELL", "bash")])) (shellEnvironment MatchExactly "bash" (changes CallerEnvironment [] [] [("BAD", "ok")]) gcroot unreadable)
          `andThen` assertEqual "removed by --unset-env-var in another case" (Right (Map.fromList [("NIX_GCROOT", gcroot), ("SHELL", "bash")])) (shellEnvironment MatchIgnoringAsciiCase "bash" (changes CallerEnvironment [] ["bad"] []) gcroot unreadable)
          `andThen` assertEqual "not removed by --unset-env-var in another case on POSIX" (Left refusal) (shellEnvironment MatchExactly "bash" (changes CallerEnvironment [] ["bad"] []) gcroot unreadable)
          `andThen` assertEqual "replaced when it is SHELL" (Right (Map.fromList [("NIX_GCROOT", gcroot), ("SHELL", "bash")])) (shellEnvironment MatchExactly "bash" (changes CallerEnvironment [] [] []) gcroot (ProcessEnvironment Map.empty [UnreadableVariable (Just "SHELL") refusal]))
          `andThen` assertEqual "a name setenv refuses is no refusal" (Right (Map.fromList [("NIX_GCROOT", gcroot), ("SHELL", "bash")])) (shellEnvironment MatchExactly "bash" (changes CallerEnvironment [] [] []) gcroot (ProcessEnvironment Map.empty [UnreadableVariable (Just "") refusal])),
      runTestM "under --ignore-env the environment depends on the caller's only through the variables kept" $
        quickCheckPasses . QC.forAll ((,,) <$> genChanges <*> genCaller <*> genCaller) $ \(given, first, second) ->
          let kept = ecKeep given
              agreeing = Map.union (Map.restrictKeys first kept) (Map.withoutKeys second kept)
           in shellEnvironment MatchExactly "bash" given gcroot (readable first) QC.=== shellEnvironment MatchExactly "bash" given gcroot (readable agreeing),
      runTestM "on Windows no variable is held twice under two ASCII cases, whatever the caller and the flags" $
        quickCheckPasses . QC.forAll ((,) <$> genMixedChanges <*> genMixedCaller) $ \(given, held) ->
          let folded = either (const []) (map (BS8.map toLower) . Map.keys) (shellEnvironment MatchIgnoringAsciiCase "bash" given gcroot (readable held))
           in length folded QC.=== Set.size (Set.fromList folded),
      runTest "develop takes a target and build's target and store flags" $
        assertEqual
          "parsed"
          (Right (Cli.CmdDevelop (Cli.TargetExpr "1") (Just "a.b") developDefaults))
          (Cli.optCommand <$> Cli.parseArgs ["develop", "--expr", "1", "-A", "a.b", "--store", "/s", "--no-sandbox", "--substituter", "u", "--arg", "x", "1"])
          `andThen` assertEqual "requires a target" (Left "develop requires a PATH, <NAME>, - or --expr EXPR") (Cli.optCommand <$> Cli.parseArgs ["develop"])
          `andThen` assertEqual "exec-wrapper" (Left "unknown develop flag: --exec-wrapper") (Cli.optCommand <$> Cli.parseArgs ["develop", "--exec-wrapper", "s=p", "--expr", "1"])
          `andThen` assertEqual "out-link" (Left "unknown develop flag: --no-out-link") (Cli.optCommand <$> Cli.parseArgs ["develop", "--no-out-link", "--expr", "1"]),
      runTest "--command takes every argument after it, flags and --help included, and needs one" $
        assertEqual
          "command"
          (Right (Just ("sh" :| ["-c", "exit 7", "--phase", "x", "--help"])))
          (developed ["develop", "--expr", "1", "-c", "sh", "-c", "exit 7", "--phase", "x", "--help"] Cli.daCommand)
          `andThen` assertEqual "long" (Right (Just ("true" :| []))) (developed ["develop", "--expr", "1", "--command", "true"] Cli.daCommand)
          `andThen` assertEqual "none" (Left "error: --command requires at least one argument") (Cli.optCommand <$> Cli.parseArgs ["develop", "--expr", "1", "-c"])
          `andThen` assertEqual "none, short" (Left "error: --command requires at least one argument") (Cli.optCommand <$> Cli.parseArgs ["develop", "--expr", "1", "--command"]),
      runTest "the last phase flag wins, installcheck naming installCheck, and --check is develop's phase there" $
        assertEqual "last" (Right (Just "install")) (developed ["develop", "--phase", "build", "--install", "--expr", "1"] Cli.daPhase)
          `andThen` assertEqual "installcheck" (Right (Just "installCheck")) (developed ["develop", "--unpack", "--installcheck", "--expr", "1"] Cli.daPhase)
          `andThen` assertEqual "check" (Right (Just "check")) (developed ["develop", "--check", "--expr", "1"] Cli.daPhase)
          `andThen` assertEqual "phase" (Right (Just "fixup")) (developed ["develop", "--configure", "--phase", "fixup", "--expr", "1"] Cli.daPhase)
          `andThen` assertEqual "build's check" (Right True) (Cli.optCheck <$> Cli.parseArgs ["build", "--check", "--expr", "1"])
          `andThen` assertEqual "a command beside a phase parses" (Right (Just ("true" :| []), Just "build")) (developed ["develop", "--build", "--expr", "1", "-c", "true"] (\args -> (Cli.daCommand args, Cli.daPhase args))),
      runTest "the environment flags, under each spelling, gather what they name" $
        assertEqual
          "gathered"
          (Right (EmptyEnvironment, Set.fromList ["K", "L"], Set.fromList ["U", "V"], Map.fromList [("S", "s"), ("T", "t")]))
          ( developed
              ["develop", "-i", "-k", "K", "--keep-env-var", "L", "-u", "U", "--unset", "V", "-s", "S", "s", "--set-env-var", "T", "t", "--expr", "1"]
              (\args -> (Cli.daEnvironmentBase args, Cli.daKeep args, Cli.daUnset args, Cli.daSet args))
          )
          `andThen` assertEqual "ignore-environment" (Right EmptyEnvironment) (developed ["develop", "--ignore-environment", "--expr", "1"] Cli.daEnvironmentBase)
          `andThen` assertEqual "keep" (Right (Set.singleton "K")) (developed ["develop", "--keep", "K", "--expr", "1"] Cli.daKeep),
      runTest "a variable both set and unset, or set twice, is refused as it is read, in upstream's words" $
        assertEqual "unset after set" (Left "error: Cannot unset environment variable 'X' that is set with '--set-env-var'") (Cli.optCommand <$> Cli.parseArgs ["develop", "-s", "X", "1", "-u", "X", "--expr", "1"])
          `andThen` assertEqual "set after unset" (Left "error: Cannot set environment variable 'X' that is unset with '--unset-env-var'") (Cli.optCommand <$> Cli.parseArgs ["develop", "--unset", "X", "--set-env-var", "X", "1", "--expr", "1"])
          `andThen` assertEqual "set twice" (Left "error: Duplicate definition of environment variable 'X' with '--set-env-var' is ambiguous") (Cli.optCommand <$> Cli.parseArgs ["develop", "-s", "X", "1", "-s", "X", "2", "--expr", "1"])
          `andThen` assertEqual "one value" (Left "-s requires a name and a value") (Cli.optCommand <$> Cli.parseArgs ["develop", "--expr", "1", "-s", "X"]),
      runTest "on Windows a variable named in two cases is refused as one named twice, and on POSIX the cases are two variables" $
        assertEqual "windows, unset after set" (Left "error: Cannot unset environment variable 'path' that is set with '--set-env-var'") (developedWith MatchIgnoringAsciiCase ["develop", "-s", "PATH", "x", "-u", "path", "--expr", "1"] Cli.daUnset)
          `andThen` assertEqual "windows, set after unset" (Left "error: Cannot set environment variable 'PATH' that is unset with '--unset-env-var'") (developedWith MatchIgnoringAsciiCase ["develop", "-u", "path", "-s", "PATH", "x", "--expr", "1"] Cli.daSet)
          `andThen` assertEqual "windows, set twice" (Left "error: Duplicate definition of environment variable 'path' with '--set-env-var' is ambiguous") (developedWith MatchIgnoringAsciiCase ["develop", "-s", "PATH", "a", "-s", "path", "b", "--expr", "1"] Cli.daSet)
          `andThen` assertEqual "posix, unset after set" (Right (Set.singleton "path", Map.singleton "PATH" "x")) (developedWith MatchExactly ["develop", "-s", "PATH", "x", "-u", "path", "--expr", "1"] (\args -> (Cli.daUnset args, Cli.daSet args)))
          `andThen` assertEqual "posix, set after unset" (Right (Set.singleton "path", Map.singleton "PATH" "x")) (developedWith MatchExactly ["develop", "-u", "path", "-s", "PATH", "x", "--expr", "1"] (\args -> (Cli.daUnset args, Cli.daSet args)))
          `andThen` assertEqual "posix, set twice" (Right (Map.fromList [("PATH", "a"), ("path", "b")])) (developedWith MatchExactly ["develop", "-s", "PATH", "a", "-s", "path", "b", "--expr", "1"] Cli.daSet)
          `andThen` assertEqual "windows, the same case is still refused" (Left "error: Duplicate definition of environment variable 'PATH' with '--set-env-var' is ambiguous") (developedWith MatchIgnoringAsciiCase ["develop", "-s", "PATH", "a", "-s", "PATH", "b", "--expr", "1"] Cli.daSet),
      runTestM "the parser and the shell's environment agree on which names are one variable" $
        quickCheckPasses . QC.forAll ((,,) <$> QC.elements [MatchExactly, MatchIgnoringAsciiCase] <*> genFlagName <*> genFlagName) $ \(matching, first, second) ->
          let given = changes CallerEnvironment [] [] [(BS8.pack first, "1"), (BS8.pack second, "2")]
              held = either (const 0) Map.size (shellEnvironment matching "bash" given gcroot (readable Map.empty))
           in QC.property ((held == 3) == sameVariable matching first second),
      runTest "print-dev-env prints the script, or with --json the environment, and takes no develop flag" $
        assertEqual "script" (Right (Cli.CmdPrintDevEnv (Cli.TargetFile "f.nix") Nothing Cli.DevEnvScript Cli.IndentedOnTerminal)) (Cli.optCommand <$> Cli.parseArgs ["print-dev-env", "f.nix"])
          `andThen` assertEqual "json" (Right (Cli.CmdPrintDevEnv (Cli.TargetExpr "1") (Just "a") Cli.DevEnvJson Cli.IndentedOnTerminal)) (Cli.optCommand <$> Cli.parseArgs ["print-dev-env", "--json", "--expr", "1", "-A", "a"])
          `andThen` assertEqual "pretty" (Right (Cli.CmdPrintDevEnv (Cli.TargetExpr "1") Nothing Cli.DevEnvJson Cli.Indented)) (Cli.optCommand <$> Cli.parseArgs ["print-dev-env", "--no-pretty", "--json", "--pretty", "--expr", "1"])
          `andThen` assertEqual "no-pretty" (Right (Cli.CmdPrintDevEnv (Cli.TargetExpr "1") Nothing Cli.DevEnvScript Cli.Compact)) (Cli.optCommand <$> Cli.parseArgs ["print-dev-env", "--expr", "1", "--pretty", "--no-pretty"])
          `andThen` assertEqual "develop's pretty" (Left "unknown develop flag: --pretty") (Cli.optCommand <$> Cli.parseArgs ["develop", "--pretty", "--expr", "1"])
          `andThen` assertEqual "command" (Left "unknown print-dev-env flag: --command") (Cli.optCommand <$> Cli.parseArgs ["print-dev-env", "--command", "true", "--expr", "1"])
          `andThen` assertEqual "develop's json" (Left "unknown develop flag: --json") (Cli.optCommand <$> Cli.parseArgs ["develop", "--json", "--expr", "1"])
    ]
  where
    prompt = Prompt "p" "" ""
    gcroot = "/s/hash-x-env"
    windowsStore = StoreDir "C:\\nix\\store"
    callerVariables = Map.fromList [("A", "a"), ("B", "b"), ("C", "c")]
    caller = readable callerVariables
    readable variables = ProcessEnvironment variables []
    refusal = "the value of 'BAD'"
    unreadable = ProcessEnvironment Map.empty [UnreadableVariable (Just "BAD") refusal]
    changes base keep unset set = EnvironmentChanges base (Set.fromList keep) (Set.fromList unset) (Map.fromList set)
    developDefaults = Cli.DevelopArgs Nothing Nothing CallerEnvironment Set.empty Set.empty Map.empty
    developed = developedWith (nameMatchingFor currentHost)
    developedWith matching args field = case Cli.optCommand <$> Cli.parseArgsMatching matching args of
      Right (Cli.CmdDevelop _ _ given) -> Right (field given)
      Right other -> Left (T.pack (show other))
      Left err -> Left (T.pack err)
    genFlagName = QC.listOf1 (QC.elements ['a', 'A', 'b', 'B', '\xe0', '\xc0'])
    genName = QC.elements ["A", "B", "C", "D", "NIX_GCROOT", "SHELL", "", "E=F"]
    genNames = Set.fromList <$> QC.listOf genName
    genCaller = Map.fromList <$> QC.listOf ((,) <$> genName <*> QC.elements ["1", "2", ""])
    genMixedName = QC.elements ["PATH", "Path", "path", "A", "a", "NIX_GCROOT", "Nix_Gcroot", "SHELL", "Shell", "", "E=F"]
    genMixedNames = Set.fromList <$> QC.listOf genMixedName
    genMixedSet = Map.fromList <$> QC.listOf ((,) <$> genMixedName <*> QC.elements ["s", ""])
    genMixedChanges =
      QC.oneof
        [ EnvironmentChanges EmptyEnvironment <$> genMixedNames <*> pure Set.empty <*> genMixedSet,
          EnvironmentChanges CallerEnvironment Set.empty <$> genMixedNames <*> genMixedSet
        ]
    genMixedCaller = Map.fromList <$> QC.listOf ((,) <$> genMixedName <*> QC.elements ["1", "2", ""])
    genChanges = EnvironmentChanges EmptyEnvironment <$> genNames <*> pure Set.empty <*> (Map.fromList <$> QC.listOf ((,) <$> genName <*> QC.elements ["s", ""]))
