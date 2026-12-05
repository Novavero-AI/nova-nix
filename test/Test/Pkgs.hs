{-# LANGUAGE ScopedTypeVariables #-}

-- | Tests of the package set, that the CI workflows spell each value they
-- share one way, and that CI's gate judges every job that is required.
module Test.Pkgs
  ( testPkgsFetchurl,
    testPkgsFetchzip,
    testStage0Pe32Chain,
    testMesWindows,
    testTinyccWindows,
    testGnumakeWindows,
    testBusyboxWindows,
    testChecksForbidSubstitutes,
    testSeedStdenvWindows,
    testBinutilsWindows,
    testGccCoreWindows,
    testGcc46Windows,
    testGcc46CxxWindows,
    testGcc10Windows,
    testMingwW64LatestWindows,
    testGccLatestWindows,
    testBinutilsX8664Windows,
    testGccCoreX8664Windows,
    testMingwW64CrtX8664Windows,
    testGccX8664Windows,
    testBinutilsNativeX8664Windows,
    testGccNativeX8664Windows,
    testStdenvWindows,
    testBashWindows,
    testRustWindows,
    testImportCargoLock,
    testRustLadderStep,
    testWindowsSources,
    testUnusedPrebuilt,
    testWindowsRungs,
    testWorkflowSpellings,
    testCiGate,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (IOException, displayException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Functor ((<&>))
import Data.IORef (readIORef)
import Data.List (findIndex, mapAccumL, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Builder.Unpack (builtinUnpackBuilder, envOmit, envSrcs)
import Nix.Builtins (parseNixPath)
import Nix.Derivation (Derivation (..), DerivationOutput (..), Platform (..))
import Nix.Eval (MonadEval (..), NixValue (..), evalParsed, mkStr, typeName, unrestrictedPolicy)
import Nix.Eval.IO (EvalState (..), evalBaseEnv, newEvalStateWith, runEvalIO)
import Nix.Hash (FileIngestionMethod (..), bytesToHexText, hashPlaceholder, makeFixedOutputPath, sha256Digest)
import qualified Nix.Hash as Hash
import Nix.Json (Json (..), parseJson)
import Nix.Parser (parseNix)
import Nix.Store.Path (StoreWriteMode (..), defaultStoreDir, defaultStoreDirText, parseStorePath, storePathToFilePath, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import qualified NovaCache.NAR as NAR
import qualified System.Directory as Dir
import System.FilePath ((</>))
import Test.Harness (TestResult (..), assertEqual, bytesText, evalNixIO, evalNixIOIn, evalNixIOStoreDir, nixQuotedPath, runTest, runTestIO, runTestM, sessionClosure, testLogger, testOrigin, testSessionStore)
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- Tests: NAR and hash known-answer vectors
-- ---------------------------------------------------------------------------

-- | Whether a derivation is one of the package set's fetches: what
-- @builtin:fetchurl@ downloads, or @builtin:fetchzip@ downloads and
-- unpacks.
isFetch :: Derivation -> Bool
isFetch drv = drvBuilder drv `elem` ["builtin:fetchurl", "builtin:fetchzip"]

-- | @pkgs/windows/fetchurl.nix@ evaluated from the checkout.  The
-- @mirror://@ expansion is what a source derivation records, so a
-- mirrors.nix refresh or a regex edit moves every drvPath built on it;
-- these pin the list against nixpkgs' order and the eval-time errors.
testPkgsFetchurl :: IO [Bool]
testPkgsFetchurl = do
  putStrLn "pkgs/fetchurl"
  cwd <- Dir.getCurrentDirectory
  let fetchurl = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows" </> "fetchurl.nix") <> ")"
      urlsOf source = "builtins.concatStringsSep \"\\n\" (" <> fetchurl <> " { " <> source <> " sha256 = \"" <> hash <> "\"; }).urls"
      failsWith expected result = case result of
        Left err
          | expected `T.isInfixOf` err -> Pass
          | otherwise -> Fail ("expected an error naming " <> expected <> ", got: " <> err)
        Right val -> Fail ("expected an eval error, got: " <> T.pack (show val))
  sequence
    [ runTestIO
        "mirror://gnu expands to the https hosts of mirrors.nix, in nixpkgs' order"
        cwd
        (urlsOf "url = \"mirror://gnu/hello/hello-2.12.3.tar.gz\";")
        (mkStr (T.intercalate "\n" (map (<> "hello/hello-2.12.3.tar.gz") gnuHosts))),
      runTestIO
        "a plain URL in urls passes through beside an expanded one"
        cwd
        (urlsOf "urls = [ \"https://example.invalid/sed-4.10.tar.xz\" \"mirror://gnu/sed/sed-4.10.tar.xz\" ];")
        (mkStr (T.intercalate "\n" ("https://example.invalid/sed-4.10.tar.xz" : map (<> "sed/sed-4.10.tar.xz") gnuHosts))),
      runTestM "an unknown mirror site is an eval error naming the recipe's URL" $
        failsWith "fetchurl: unknown mirror site 'nope' in 'mirror://nope/x'" <$> evalNixIO cwd (urlsOf "url = \"mirror://nope/x\";"),
      runTestM "a mirror URL with no path is an eval error" $
        failsWith "fetchurl: malformed mirror URL 'mirror://gnu'" <$> evalNixIO cwd (urlsOf "url = \"mirror://gnu\";")
    ]
  where
    hash :: Text
    hash = "0d5f60154382fee10b114a1c34e785d8b1f492073ae2d3a6f7b147687b366aa0"

-- | The gnu set of pkgs/windows/mirrors.nix without its ftp:// host, in
-- nixpkgs' order.
gnuHosts :: [Text]
gnuHosts =
  [ "https://ftpmirror.gnu.org/",
    "https://ftp.nluug.nl/pub/gnu/",
    "https://mirrors.kernel.org/gnu/",
    "https://mirror.ibcp.fr/pub/gnu/",
    "https://mirror.dogado.de/gnu/",
    "https://mirror.tochlab.net/pub/gnu/",
    "https://ftp.gnu.org/pub/gnu/"
  ]

-- | @pkgs/windows/fetchzip.nix@ evaluated from the checkout: the derivation
-- it makes for @builtin:fetchzip@, the output path nixpkgs' @fetchzip@
-- gives the same tree, and what it refuses at evaluation.
testPkgsFetchzip :: IO [Bool]
testPkgsFetchzip = do
  putStrLn "pkgs/fetchzip"
  cwd <- Dir.getCurrentDirectory
  let fetchzip = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows" </> "fetchzip.nix") <> ")"
      call args = "(" <> fetchzip <> " { " <> args <> " })"
      url = "url = \"https://example.invalid/pkg.zip\"; "
      pin = "sha256 = \"" <> hash <> "\"; "
      attributes args =
        "let d = "
          <> call args
          <> "; in builtins.concatStringsSep \"|\" [ d.builder d.system d.outputHashMode d.outputHashAlgo d.outputHash (toString d.stripRoot) d.name (builtins.concatStringsSep \" \" d.urls) ]"
      failsWith expected result = case result of
        Left err
          | expected `T.isInfixOf` err -> Pass
          | otherwise -> Fail ("expected an error naming " <> expected <> ", got: " <> err)
        Right val -> Fail ("expected an eval error, got: " <> T.pack (show val))
      refused title args expected =
        runTestM ("fetchzip refuses " <> title) (failsWith expected <$> evalNixIO cwd (call args <> ".name"))
  treePath <- either (fail . show) pure (makeFixedOutputPath "source" "sha256" NarIngestion (sha256Digest "any tree"))
  sequence
    [ runTestIO
        "a URL and a hash make the derivation builtin:fetchzip runs, a recursive sha256 of the tree, named source, its root stripped"
        cwd
        (attributes (url <> pin))
        (mkStr ("builtin:fetchzip|builtin|recursive|sha256|" <> hash <> "|1|source|https://example.invalid/pkg.zip")),
      runTestIO
        "stripRoot false, a name and an ordered list of URLs are carried"
        cwd
        (attributes ("urls = [ \"https://a.invalid/x.zip\" \"https://b.invalid/x.zip\" ]; name = \"x-1.0\"; stripRoot = false; " <> pin))
        (mkStr ("builtin:fetchzip|builtin|recursive|sha256|" <> hash <> "||x-1.0|https://a.invalid/x.zip https://b.invalid/x.zip")),
      runTestIO
        "an SRI hash is the output hash as it is, with no algorithm beside it"
        cwd
        (attributes (url <> "hash = \"sha256-" <> sri <> "\"; "))
        (mkStr ("builtin:fetchzip|builtin|recursive||sha256-" <> sri <> "|1|source|https://example.invalid/pkg.zip")),
      runTestIO
        "the output path is the one nixpkgs' fetchzip gives a tree of that hash, whatever the URL"
        cwd
        ("builtins.unsafeDiscardStringContext (" <> call (url <> "sha256 = \"" <> treeHash <> "\"; ") <> ").outPath")
        (mkStr (storePathToText defaultStoreDir treePath)),
      runTestIO
        "an extension, which nixpkgs passes to its unpack hooks, changes nothing"
        cwd
        ("(" <> call (url <> pin <> "extension = \"zip\"; ") <> ").drvPath == " <> call (url <> pin) <> ".drvPath")
        (VBool True),
      refused "a URL and a list of URLs together" (url <> "urls = [ \"https://b.invalid/x.zip\" ]; " <> pin) "fetchzip: provide exactly one of url or urls",
      refused "no URL" pin "fetchzip: provide exactly one of url or urls",
      runTestIO
        "a mirror URL expands as fetchurl expands it, to the https hosts in nixpkgs' order"
        cwd
        (attributes ("url = \"mirror://gnu/hello/hello.zip\"; " <> pin))
        (mkStr ("builtin:fetchzip|builtin|recursive|sha256|" <> hash <> "|1|source|" <> T.unwords (map (<> "hello/hello.zip") gnuHosts))),
      refused "an unknown mirror site, naming the URL" ("url = \"mirror://nope/x\"; " <> pin) "fetchzip: unknown mirror site 'nope' in 'mirror://nope/x'",
      refused "a mirror URL with no path" ("url = \"mirror://gnu\"; " <> pin) "fetchzip: malformed mirror URL 'mirror://gnu'",
      refused "an ftp URL, which the HTTP client behind it cannot read" ("url = \"ftp://example.invalid/pkg.zip\"; " <> pin) "fetchzip: url must be an http or https URL without ASCII whitespace",
      refused "a URL with whitespace in it" ("url = \"https://example.invalid/a b.zip\"; " <> pin) "fetchzip: url must be an http or https URL without ASCII whitespace",
      refused "a stripRoot that is no boolean, as nixpkgs' conditional on it does" (url <> pin <> "stripRoot = \"true\"; ") "fetchzip: stripRoot must be a boolean",
      refused "both a sha256 and a hash" (url <> pin <> "hash = \"sha256-" <> sri <> "\"; ") "fetchzip: provide exactly one of sha256 or hash",
      refused "neither a sha256 nor a hash" url "fetchzip: provide exactly one of sha256 or hash"
    ]
  where
    hash :: Text
    hash = "0d5f60154382fee10b114a1c34e785d8b1f492073ae2d3a6f7b147687b366aa0"
    -- The same digest as an SRI hash.
    sri = "DV9gFUOC/uELEUocNOeF2LH0kgc64tOm97FHaHs2aqA="
    treeHash = bytesToHexText (sha256Digest "any tree")

-- | @pkgs/windows@'s stage0-pe32 chain, read back as the build driver reads
-- it: every derivation reachable from the seed, the ten links and
-- mescc-tools-extra's thirteen programs.  The chain is full-source only if
-- nothing reaches it but the seed and the sources, so the graph's leaves are
-- exactly those six fetches, no derivation takes a plain input source, and
-- each of the thirty commands of stage0-pe32's @x86\/mescc-tools-mini.cmd@,
-- and each of the five steps of every mescc-tools-extra program, is a step run
-- by a program the graph builds.  Every program built from C, hex2-new and kaem
-- included, is those five steps with the arguments the .cmd gives kaem.  hex0
-- carries the seed's hash as its own, so the build itself checks that the
-- seed reproduces itself.
--
-- The bin directories and @test\/data\/run-command.nix@'s writeText and
-- runCommand builds add derivations kaem builds and no leaf, and read nothing
-- but the scripts evaluation writes.  Each bin directory's script copies the
-- programs its variables name to @bin\/\<name\>.exe@, runCommand runs its
-- script from those directories on a PATH joined with @;@, and a store path
-- in that script is spelled from @NIX_STORE@.
testStage0Pe32Chain :: IO [Bool]
testStage0Pe32Chain = do
  putStrLn "pkgs/stage0-pe32"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  -- The package set's fetchurl hands a single URL to <nix/fetchurl.nix>,
  -- which resolves against the checkout's data directory as the installed
  -- binary resolves it against its own.
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let chain = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ").stage0-pe32"
      runCommandTests = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "run-command.nix")
      quoted name = "\"" <> name <> "\""
      source =
        T.concat
          [ "let chain = ",
            chain,
            "; runs = ",
            runCommandTests,
            "; in builtins.concatStringsSep \" \" (map (name: chain.${name}.drvPath) [ ",
            T.unwords (map quoted ("seed" : links ++ bins)),
            " ] ++ map (name: chain.mescc-tools-extra.${name}.drvPath) [ ",
            T.unwords (map quoted extras),
            " ] ++ map (name: runs.${name}.drvPath) [ ",
            T.unwords (map quoted runs),
            " ])"
          ]
      chainAttrs = ("seed" : links) ++ map extraAttr extras
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip (("seed" : links ++ bins) ++ map extraAttr extras ++ map runAttr runs) (T.words (bytesText bytes)))
          graph <- sessionClosure (mapMaybe (`Map.lookup` rootOf) chainAttrs)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, graph, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, graph, full) -> do
      let derivations = Map.elems graph
          fetches = filter ((== fetchurlBuilder) . drvBuilder) derivations
          unpacks = filter ((== builtinUnpackBuilder) . drvBuilder) derivations
          steps = filter (\drv -> drvBuilder drv `notElem` [fetchurlBuilder, builtinUnpackBuilder]) derivations
          leaves = filter (Map.null . drvInputDrvs) derivations
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          outOf drv = [TE.encodeUtf8 (storePathToText defaultStoreDir (doPath o)) | o <- drvOutputs drv, doName o == "out"]
          inputsOf drv = mapMaybe ((`Map.lookup` full) . storePathToText defaultStoreDir) (Map.keys (drvInputDrvs drv))
          builtBy attr = Map.lookup attr rootOf >>= (`Map.lookup` full)
          builderNamesOf drv = [nameOf input | input <- inputsOf drv, drvBuilder drv `elem` outOf input]
          fixedHashOf drv = [(doHashAlgo o, doHash o) | o <- drvOutputs drv, doName o == "out"]
          isStep drv = drvBuilder drv `notElem` [fetchurlBuilder, builtinUnpackBuilder]
          -- A program's steps, last first: each step after the compile has
          -- one input that is a step and not the program it runs.
          stepsBack drv = drv : maybe [] stepsBack (listToMaybe [input | input <- inputsOf drv, isStep input, drvBuilder drv `notElem` outOf input])
          -- An argument as the .cmd spells it: the step's own output, which
          -- the .drv holds as its placeholder until the build, as $out,
          -- another step's output by that step's name, and a file in an
          -- unpacked repository as <repo>/<path>.
          spell drv arg
            | bytesText arg == hashPlaceholder "out" = "$out"
            | otherwise =
                fromMaybe (bytesText arg) $
                  listToMaybe ([nameOf input | input <- inputsOf drv, arg `elem` outOf input] ++ mapMaybe (inRepository arg) unpacks)
          inRepository arg unpack = do
            root <- listToMaybe (outOf unpack)
            rest <- BS.stripPrefix (root <> "/") arg
            let repo = T.dropEnd 1 (fst (T.breakOnEnd "-" (nameOf unpack)))
            pure (repo <> "/" <> bytesText (BS.drop 1 (BS8.dropWhile (/= '/') rest)))
          command drv = (nameOf drv, builderNamesOf drv, map (spell drv) (drvArgs drv))
          -- What the bin directories and run-command.nix add to the chain.
          added = Map.elems (Map.difference full graph)
          fullLeaves = filter (Map.null . drvInputDrvs) (Map.elems full)
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          outText attr = maybe "" bytesText (builtBy attr >>= listToMaybe . outOf)
          -- Each variable of a bin directory that names a program, with the
          -- name of the program's derivation.
          installs drv = sort [(var, nameOf input) | (var, value) <- Map.toList (drvEnv drv), var /= "builder", input <- inputsOf drv, value `elem` outOf input]
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          runsWith drv = (bytesText (drvBuilder drv), map (spell drv) (drvArgs drv), variableOf "PATH" drv)
          scriptOf drv = listToMaybe [input | input <- inputsOf drv, nameOf input == nameOf drv <> "-builder"]
          textFile drv = (bytesText (drvBuilder drv), variableOf "PATH" drv, variableOf "passAsFile" drv, variableOf "text" drv, sort (map nameOf (inputsOf drv)))
          kaemExe = outText "kaem" <> "/bin/kaem.exe"
          extraPath = outText "mescc-tools-extra" <> "/bin"
          hello = "${NIX_STORE}/" <> T.drop (T.length defaultStoreDirText + 1) (outText (runAttr "hello"))
      sequence
        [ runTest instantiates $
            assertEqual "steps, unpacks, fetches" (95, 5, 6) (length steps, length unpacks, length fetches),
          runTest "no derivation of the chain takes a plain input source" $
            case [nameOf drv | drv <- derivations, not (null (drvInputSrcs drv))] of
              [] -> Pass
              named -> Fail ("input sources in: " <> T.intercalate ", " named),
          runTest "the chain's leaves are the seed and the five source archives, all fixed-output" $
            assertEqual
              "leaves"
              (fetchNames, True)
              ( sort (map nameOf leaves),
                all (\drv -> drvBuilder drv == fetchurlBuilder && isFixedOutput drv) leaves
              ),
          runTest "each source archive is unpacked from its fetch alone" $
            assertEqual "unpack inputs" (replicate 5 [fetchurlBuilder]) [map drvBuilder (inputsOf drv) | drv <- unpacks],
          runTest "every step is an i686-windows derivation" $
            case [nameOf drv | drv <- steps, drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "each step is run by an input, the program its command runs" $
            assertEqual
              "file written, program run"
              (sort ([(written, [program]) | (written, program) <- commands] ++ [(written, program) | (_, built) <- extraPrograms, (written, program, _) <- built]))
              (sort [(nameOf drv, builderNamesOf drv) | drv <- steps]),
          runTest "each program built from C is the five steps that build kaem, with their arguments" $
            assertEqual
              "file written, program run, arguments"
              (cmdPrograms ++ extraPrograms)
              [(attr, maybe [] (map command . reverse . stepsBack) (builtBy attr)) | (attr, _) <- cmdPrograms ++ extraPrograms],
          runTest "hex0 is fixed-output to the seed's own hash" $
            case (fixedHashOf <$> builtBy "seed", fixedHashOf <$> builtBy "hex0") of
              (Just seedHash@[(_, digest)], Just hex0Hash)
                | not (T.null digest) -> assertEqual "hex0's output hash" seedHash hex0Hash
              other -> Fail ("expected the seed's fixed-output hash on hex0: " <> T.pack (show other)),
          runTest "the bin directories and run-command.nix add ten derivations" $
            assertEqual
              "derivations added"
              (sort ["kaem", "mescc-tools", "mescc-tools-extra", "hello.txt", "run-command-copies", "run-command-copies-builder", "run-command-fails", "run-command-fails-builder", "run-command-marks", "run-command-marks-builder"])
              (sort (map nameOf added)),
          runTest "with them the leaves are still the seed and the five source archives" $
            assertEqual "leaves" fetchNames (sort (map nameOf fullLeaves)),
          runTest "they read no input source but the scripts evaluation writes as text" $
            assertEqual
              "derivation and its sources, all written as text"
              ( [ ("hello.txt", ["write-text.kaem"]),
                  ("kaem", ["kaem-bin.kaem"]),
                  ("mescc-tools", ["mescc-tools-bin.kaem"]),
                  ("mescc-tools-extra", ["mescc-tools-extra-bin.kaem"]),
                  ("run-command-copies-builder", ["write-text.kaem"]),
                  ("run-command-fails-builder", ["write-text.kaem"]),
                  ("run-command-marks-builder", ["write-text.kaem"])
                ],
                True
              )
              ( sort [(nameOf drv, sort (map spName (drvInputSrcs drv))) | drv <- added, not (null (drvInputSrcs drv))],
                all (all wroteAsText . drvInputSrcs) added
              ),
          runTest "every derivation they add is i686-windows" $
            case [nameOf drv | drv <- added, drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "kaem lays out each bin directory from the programs its variables name" $
            assertEqual
              "bin directory, program run, variable and program"
              [ ("kaem", ["kaem.exe"], sort [("chmod", "chmod.exe"), ("cp", "cp.exe"), ("kaem", "kaem.exe"), ("mkdir", "mkdir.exe")]),
                ("mescc-tools", ["kaem.exe"], sort [("M1", "M1.exe"), ("M2-Planet", "M2.exe"), ("chmod", "chmod.exe"), ("cp", "cp.exe"), ("hex2", "hex2-new.exe"), ("mkdir", "mkdir.exe")]),
                ("mescc-tools-extra", ["kaem.exe"], sort [(name, name <> ".exe") | name <- extras])
              ]
              [(attr, maybe [] builderNamesOf (builtBy attr), maybe [] installs (builtBy attr)) | attr <- bins],
          runTestM "each bin directory's script copies its programs to bin/<name>.exe and chmods each 555, and writeText's copies the text" $ do
            let scriptsOf drv = map (storePathToFilePath storeDir) (drvInputSrcs drv)
            scripts <- traverse (traverse BS.readFile . maybe [] scriptsOf . builtBy) (bins ++ [runAttr "hello"])
            pure $
              assertEqual
                "scripts"
                [[installScript ["kaem"]], [installScript ["M1", "M2-Planet", "hex2"]], [installScript extras], ["cp ${textPath} ${out}\n"]]
                (map (map bytesText) scripts),
          runTest "runCommand runs its script with kaem from the bin directories, on PATH joined with ';'" $
            assertEqual
              "builder, arguments, PATH"
              [ (kaemExe, ["--verbose", "--strict", "--file", name <> "-builder"], T.intercalate ";" [outText attr <> "/bin" | attr <- bins])
              | name <- ["run-command-copies", "run-command-fails", "run-command-marks"]
              ]
              (mapMaybe (fmap runsWith . builtBy . runAttr) ["copies", "fails", "marks"]),
          runTest "marks is fixed-output to the NAR hash of its tree with bin/hello executable" $
            assertEqual
              "output hash"
              (Just [("r:sha256", "d7b2412a32f4ff4be9340e6bbd33e316c64fdf38623ba4e76ed8af570dfaee9a")])
              (fixedHashOf <$> builtBy (runAttr "marks")),
          runTest "writeText passes its text as a file, and runCommand's script spells a store path from NIX_STORE" $
            assertEqual
              "builder, PATH, passAsFile, text and inputs"
              [ (kaemExe, extraPath, "text", "stage0-pe32 runs a kaem script\n", ["kaem", "mescc-tools-extra"]),
                ( kaemExe,
                  extraPath,
                  "text",
                  T.unlines ["mkdir -p ${out}/a/b", "cp " <> hello <> " ${out}/a/b/hello.txt", "catm ${out}/twice.txt " <> hello <> " " <> hello],
                  ["hello.txt", "kaem", "mescc-tools-extra"]
                )
              ]
              (map textFile (catMaybes [builtBy (runAttr "hello"), builtBy (runAttr "copies") >>= scriptOf]))
        ]
  where
    instantiates :: Text
    instantiates = "the chain instantiates: ninety-five steps, five unpacks and six fetches"
    fetchurlBuilder :: BS.ByteString
    fetchurlBuilder = "builtin:fetchurl"
    links :: [Text]
    links = ["hex0", "hex1", "hex2", "catm", "M0", "cc_x86", "M2", "M1", "hex2-new", "kaem-unwrapped"]
    extras :: [Text]
    extras = ["sha256sum", "match", "mkdir", "untar", "ungz", "unbz2", "unxz", "catm", "cp", "chmod", "rm", "replace", "wrap"]
    extraAttr :: Text -> Text
    extraAttr = ("mescc-tools-extra." <>)
    bins :: [Text]
    bins = ["kaem", "mescc-tools", "mescc-tools-extra"]
    runs :: [Text]
    runs = ["hello", "copies", "fails", "marks"]
    runAttr :: Text -> Text
    runAttr = ("run-command." <>)
    -- The script kaem runs to lay out a bin directory of the programs named.
    installScript :: [Text] -> Text
    installScript names =
      T.unlines
        ( "${mkdir} -p ${out}/bin"
            : concat
              [ ["${cp} ${" <> name <> "} ${out}/bin/" <> name <> ".exe", "${chmod} 555 ${out}/bin/" <> name <> ".exe"]
              | name <- sort names
              ]
        )
    fetchNames :: [Text]
    fetchNames = sort ["M2-Planet-ee0bf91.tar.gz", "M2libc-ef9dfc2.tar.gz", "hex0-seed.exe", "mescc-tools-578ac99.tar.gz", "mescc-tools-extra-d1d8146.tar.gz", "stage0-pe32-a81c837.tar.gz"]
    -- The steps that build a C program on M2libc's POSIX layer, named for
    -- stem: the file each writes, the program it runs and its arguments.
    cProgram :: Text -> Text -> [Text] -> [(Text, [Text], [Text])]
    cProgram executable stem files =
      [ (stem <> ".M1", ["M2.exe"], ["--architecture", "x86", "-D", "__windows__=1"] ++ concatMap (\file -> ["-f", file]) files ++ ["-o", "$out"]),
        (stem <> "-0.M1", ["catm.exe"], ["$out", "M2libc/x86/x86_defs.M1", "M2libc/x86/windows/libc-core.M1", "M2libc/x86/windows/libc-full.M1", stem <> ".M1", "M2libc/x86/windows/pe-end-shim.M1"]),
        (stem <> ".hex2", ["M0.exe"], [stem <> "-0.M1", "$out"]),
        (stem <> "-0.hex2", ["catm.exe"], ["$out", "M2libc/x86/windows/PE32-i386.hex2", "M2libc/x86/windows/ntdll-i386.hex2", stem <> ".hex2"]),
        (executable, ["hex2.exe"], [stem <> "-0.hex2", "$out"])
      ]
    -- Phase-7's M2libc files, which are what <stdio.h> reaches on the
    -- x86/windows target and bootstrappable.c, and Phase-8's, which add the
    -- string.c that <string.h> reaches.  catm is the one program here that
    -- does not include <string.h>.
    libcPosix :: [Text]
    libcPosix = map ("M2libc/" <>) (libcBelowString ++ libcAboveString)
    libcString :: [Text]
    libcString = map ("M2libc/" <>) (libcBelowString ++ ["string.c"] ++ libcAboveString)
    libcBelowString :: [Text]
    libcBelowString = ["sys/types.h", "stddef.h", "sys/utsname.h", "x86/windows/ntdll.c", "x86/windows/unistd.c", "x86/windows/process.c", "x86/windows/fcntl.c", "fcntl.c", "x86/windows/sys/stat.c", "ctype.c", "stdlib.c"]
    libcAboveString :: [Text]
    libcAboveString = ["stdarg.h", "stdio.h", "stdio.c", "bootstrappable.c"]
    -- The .cmd's two programs built from C and mescc-tools-extra's, by
    -- attribute, with the steps that build each.
    cmdPrograms :: [(Text, [(Text, [Text], [Text])])]
    cmdPrograms =
      [ ("hex2-new", cProgram "hex2-new.exe" "hex2_linker" (libcPosix ++ map ("mescc-tools/" <>) ["hex2.h", "hex2_linker.c", "hex2_word.c", "hex2.c"])),
        ("kaem-unwrapped", cProgram "kaem.exe" "kaem" (libcString ++ map ("mescc-tools/Kaem/" <>) ["kaem.h", "variable.c", "kaem_globals.c", "kaem.c"]))
      ]
    extraPrograms :: [(Text, [(Text, [Text], [Text])])]
    extraPrograms =
      [ (extraAttr name, cProgram (name <> ".exe") name ((if name == "catm" then libcPosix else libcString) ++ ["mescc-tools-extra/" <> name <> ".c"]))
      | name <- extras
      ]
    -- Each command of the .cmd: the file it writes and the program it runs.
    commands :: [(Text, Text)]
    commands =
      [ ("hex0.exe", "hex0-seed.exe"),
        ("hex1.exe", "hex0.exe"),
        ("hex2.exe", "hex1.exe"),
        ("catm.exe", "hex2.exe"),
        ("M0.hex2", "catm.exe"),
        ("M0.exe", "hex2.exe"),
        ("cc_x86-0.hex2", "M0.exe"),
        ("cc_x86.hex2", "catm.exe"),
        ("cc_x86.exe", "hex2.exe"),
        ("M2-0.c", "catm.exe"),
        ("M2-0.M1", "cc_x86.exe"),
        ("M2-0-0.M1", "catm.exe"),
        ("M2-0.hex2", "M0.exe"),
        ("M2-0-0.hex2", "catm.exe"),
        ("M2.exe", "hex2.exe"),
        ("M1-macro.M1", "M2.exe"),
        ("M1-macro-0.M1", "catm.exe"),
        ("M1-macro.hex2", "M0.exe"),
        ("M1-macro-0.hex2", "catm.exe"),
        ("M1.exe", "hex2.exe"),
        ("hex2_linker.M1", "M2.exe"),
        ("hex2_linker-0.M1", "catm.exe"),
        ("hex2_linker.hex2", "M0.exe"),
        ("hex2_linker-0.hex2", "catm.exe"),
        ("hex2-new.exe", "hex2.exe"),
        ("kaem.M1", "M2.exe"),
        ("kaem-0.M1", "catm.exe"),
        ("kaem.hex2", "M0.exe"),
        ("kaem-0.hex2", "catm.exe"),
        ("kaem.exe", "hex2.exe")
      ]

-- | @pkgs/windows@'s Mes, read back as the build driver reads it: what its
-- source tree, libraries, compiler and C library sources, and
-- @test\/data\/mes.nix@'s checks, add to the closure of the stage0 tools
-- they run on.  The rung is full-source only if the leaves it adds are the
-- Mes and NYACC archives and it reads no input source but the scripts
-- evaluation writes.  The builder spells a store path with a backslash,
-- which starts an escape in a C or Scheme string, so no script writes a path
-- into Mes's source with replace, and every script that runs Mes sets the
-- paths and sizes it reads in its environment instead.  exec-bit is
-- fixed-output to the NAR hash of the files its program makes, with the
-- execute bits their modes set.
testMesWindows :: IO [Bool]
testMesWindows = do
  putStrLn "pkgs/mes"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "mes.nix")
      quoted name = "\"" <> name <> "\""
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" ([ pkgs.mes.srcPrefix ] ++ map (name: pkgs.stage0-pe32.${name}.drvPath) [ ",
            T.unwords (map quoted tools),
            " ] ++ map (name: pkgs.mes.${name}.drvPath) [ ",
            T.unwords (map quoted mesAttrs),
            " ] ++ map (name: checks.${name}.drvPath) [ ",
            T.unwords (map quoted checkAttrs),
            " ])"
          ]
      roots = tools ++ map ("mes." <>) mesAttrs ++ map ("checks." <>) checkAttrs
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> case T.words (bytesText bytes) of
          prefix : paths -> do
            let rootOf = Map.fromList (zip roots paths)
            toolGraph <- sessionClosure (mapMaybe (`Map.lookup` rootOf) tools)
            full <- sessionClosure (Map.elems rootOf)
            pure (prefix, rootOf, toolGraph, full)
          [] -> throwEvalError "expected srcPrefix and the drvPaths"
        other -> throwEvalError ("expected srcPrefix and the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (prefix, rootOf, toolGraph, full) -> do
      let added = Map.elems (Map.difference full toolGraph)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          outOf drv = [storePathToText defaultStoreDir (doPath o) | o <- drvOutputs drv, doName o == "out"]
          builtBy attr = Map.lookup attr rootOf >>= (`Map.lookup` full)
          outText attr = T.concat (maybe [] outOf (builtBy attr))
          fixedHashOf drv = [(doHashAlgo o, doHash o) | o <- drvOutputs drv, doName o == "out"]
          inputsOf drv = mapMaybe ((`Map.lookup` full) . storePathToText defaultStoreDir) (Map.keys (drvInputDrvs drv))
          scriptOf drv = listToMaybe [variableOf "text" input | input <- inputsOf drv, nameOf input == nameOf drv <> "-builder"]
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          runsMes script = any (`T.isInfixOf` script) ["/bin/mes-m2.exe ", "/bin/mes.exe "]
          runners = [drv | drv <- added, Just script <- [scriptOf drv], runsMes script]
          quote dir = "\"" <> dir <> "\""
          mesEnv =
            [ ("MES_ARENA", "20000000"),
              ("MES_STACK", "60000"),
              ("MES_PREFIX", prefix),
              ("GUILE_LOAD_PATH", T.intercalate ":" (map quote [prefix <> "/mes/module", prefix <> "/module", outText "mes.nyacc" <> "/share/nyacc-1.09.1/module"])),
              ("M1", outText "mescc-tools" <> "/bin/M1.exe"),
              ("HEX2", outText "mescc-tools" <> "/bin/hex2.exe")
            ]
          -- What each replace line of a script writes into the file it edits.
          replacements script = [snd (T.breakOn "--replace-with" line) | line <- T.lines script, "replace " `T.isPrefixOf` T.stripStart line]
          written = concatMap replacements (mapMaybe scriptOf added)
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the two fetches is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "the leaves it adds are the Mes and NYACC archives, both fetched fixed-output" $
            assertEqual
              "leaves added"
              (sort ["mes-77ff40b.tar.gz", "nyacc-1.09.1.tar.gz"], True)
              (sort (map nameOf addedLeaves), all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "it reads no input source but what evaluation writes as text" $
            assertEqual "input sources not written as text" [] [nameOf drv | drv <- added, not (all wroteAsText (drvInputSrcs drv))],
          runTest "every script that runs Mes sets its arena, MES_PREFIX, GUILE_LOAD_PATH, M1 and HEX2" $
            assertEqual
              "derivation and its environment"
              [(name, mesEnv) | name <- sort mesRunners]
              (sort [(nameOf drv, [(var, variableOf var drv) | (var, _) <- mesEnv]) | drv <- runners]),
          runTest "no script writes a path into Mes's source with replace" $
            assertEqual
              "replacements, and those that name a path"
              (3, [])
              (length written, filter (\with -> "/" `T.isInfixOf` with || "${" `T.isInfixOf` with) written),
          runTest "exec-bit is fixed-output to the NAR hash of the files its program makes, open-0755 and chmod-0755 executable" $
            assertEqual
              "output hash"
              [("r:sha256", Hash.bytesToHexText (sha256Digest (NAR.serialise execBitTree)))]
              (maybe [] fixedHashOf (builtBy "checks.exec-bit"))
        ]
  where
    instantiates :: Text
    instantiates = "the Mes derivations instantiate, adding thirty-two to the stage0 tools'"
    tools :: [Text]
    tools = ["kaem", "mescc-tools", "mescc-tools-extra"]
    mesAttrs :: [Text]
    mesAttrs = ["nyacc", "srcPost", "libs", "compiler", "libc"]
    checkAttrs :: [Text]
    checkAttrs = ["mes-m2", "mes", "hello", "exec-bit"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder; mes-libc-0.28 is both the libc MesCC compiles and
    -- the sources for TinyCC, as in nixpkgs.
    addedNames :: [Text]
    addedNames =
      ["mes-77ff40b.tar.gz", "nyacc-1.09.1.tar.gz", "hello.c", "exec-bit.c"]
        ++ concat [[name, name <> "-builder"] | name <- mesRunners ++ ["nyacc-1.09.1", "mes-src-0.28", "mes-m2-libs-0.28", "mes-libc-0.28"]]
    mesRunners :: [Text]
    mesRunners =
      [ "mes-crt1-0.28",
        "mes-libc-mini-0.28",
        "mes-libmescc-0.28",
        "mes-libc-0.28",
        "mes-libc+tcc-0.28",
        "mes-0.28",
        "mes-m2-get-version",
        "mes-get-version",
        "mes-hello",
        "mes-exec-bit"
      ]
    -- What test/data/mes.nix's exec-bit program makes: three files holding
    -- one line, the one open creates with mode 0755 and the one chmod
    -- gives 0755 executable, the one open creates with 0644 not.
    execBitTree :: NAR.NarEntry
    execBitTree =
      NAR.NarDirectory
        [ ("open-0755", NAR.NarRegular True execBitContents),
          ("open-0644", NAR.NarRegular False execBitContents),
          ("chmod-0755", NAR.NarRegular True execBitContents)
        ]
    execBitContents :: BS.ByteString
    execBitContents = "written by Mes libc\n"

-- | @pkgs/windows@'s TinyCC, read back as the build driver reads it: what
-- the rounds from tinycc-boot-mes to tinycc-native and
-- @test\/data\/tinycc.nix@'s checks add to the closure of the Mes rung they
-- run on.  The rung is full-source only if the leaves it adds are the two
-- TinyCC archives and it reads no input source but the scripts evaluation
-- writes.  The builder spells a store path with a backslash, which starts
-- an escape in a C string, so no script puts a store path between the
-- escaped quotes a @-D@ or a @replace@ turns into a C string literal, and
-- every script that runs tcc names the headers it compiles against in
-- @C_INCLUDE_PATH@ instead, then Mes's when the tcc it runs is on Mes libc.
testTinyccWindows :: IO [Bool]
testTinyccWindows = do
  putStrLn "pkgs/tinycc"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "tinycc.nix")
      quoted name = "\"" <> name <> "\""
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" ([ pkgs.mes.srcPrefix ] ++ map (name: pkgs.stage0-pe32.${name}.drvPath) [ ",
            T.unwords (map quoted tools),
            " ] ++ map (name: pkgs.mes.${name}.drvPath) [ ",
            T.unwords (map quoted mesAttrs),
            " ] ++ [ ",
            T.unwords ["pkgs." <> path <> ".drvPath" | path <- tinyccPaths],
            " ] ++ map (name: checks.${name}.drvPath) [ ",
            T.unwords (map quoted checkAttrs),
            " ])"
          ]
      mesRoots = tools ++ map ("mes." <>) mesAttrs
      roots = mesRoots ++ tinyccPaths ++ map ("checks." <>) checkAttrs
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> case T.words (bytesText bytes) of
          prefix : paths -> do
            let rootOf = Map.fromList (zip roots paths)
            mesGraph <- sessionClosure (mapMaybe (`Map.lookup` rootOf) mesRoots)
            full <- sessionClosure (Map.elems rootOf)
            pure (prefix, rootOf, mesGraph, full)
          [] -> throwEvalError "expected srcPrefix and the drvPaths"
        other -> throwEvalError ("expected srcPrefix and the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (prefix, rootOf, mesGraph, full) -> do
      let added = Map.elems (Map.difference full mesGraph)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          outOf drv = [storePathToText defaultStoreDir (doPath o) | o <- drvOutputs drv, doName o == "out"]
          builtBy attr = Map.lookup attr rootOf >>= (`Map.lookup` full)
          outText attr = T.concat (maybe [] outOf (builtBy attr))
          byOut = Map.fromList [(path, drv) | drv <- Map.elems full, path <- outOf drv]
          -- A kaem.runCommand's last argument is its script, which writeText
          -- writes.
          scriptOf drv = do
            path <- listToMaybe (reverse (drvArgs drv))
            writer <- Map.lookup (bytesText path) byOut
            pure (variableOf "text" writer)
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          -- What a script runs: the first word of each of its lines, which
          -- for a line continuing a command is an argument.
          commandsOf script = mapMaybe (listToMaybe . T.words) (T.lines script)
          runners program = [drv | drv <- added, Just script <- [scriptOf drv], any (\command -> any (`T.isSuffixOf` command) program) (commandsOf script)]
          mesProgram = ["/bin/mes-m2.exe", "/bin/mes.exe"]
          quote dir = "\"" <> dir <> "\""
          mesEnv =
            [ ("MES_ARENA", "20000000"),
              ("MES_STACK", "60000"),
              ("MES_PREFIX", prefix),
              ("GUILE_LOAD_PATH", T.intercalate ":" (map quote [prefix <> "/mes/module", prefix <> "/module", outText "mes.nyacc" <> "/share/nyacc-1.09.1/module"])),
              ("M1", outText "mescc-tools" <> "/bin/M1.exe"),
              ("HEX2", outText "mescc-tools" <> "/bin/hex2.exe")
            ]
          -- A TinyCC source tree, and its include directory, then Mes's.
          treeOf name tree = T.concat [path | drv <- added, nameOf drv == name, path <- outOf drv] <> "/" <> tree
          mesInclude = prefix <> "/include"
          jannekeInclude = treeOf ("tinycc-bootstrappable-" <> version <> "-source") ("tinycc-" <> rev) <> "/include;" <> mesInclude
          upstreamTree = treeOf ("tinycc-" <> upstreamVersion <> "-source") ("tinycc-" <> upstreamRev)
          upstreamInclude = upstreamTree <> "/include;" <> mesInclude
          -- TinyCC's own headers, the C library's and the Windows API's.
          win32Include = T.intercalate ";" [upstreamTree <> "/include", upstreamTree <> "/win32/include", upstreamTree <> "/win32/include/winapi"]
          -- The text between each pair of kaem's escaped quotes, which a -D
          -- hands MesCC or tcc, or a replace writes into a source, as a C
          -- string literal.
          cStrings script = [text | (i, text) <- zip [0 :: Int ..] (T.splitOn "\\\"" script), odd i]
          strings = concatMap cStrings (Set.toList (Set.fromList (mapMaybe scriptOf added)))
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetch is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "the two leaves it adds are the TinyCC archives, fetched fixed-output" $
            assertEqual
              "leaves added"
              (sort ["tinycc-" <> rev <> ".tar.gz", "tinycc-" <> upstreamRev <> ".tar.gz"], True)
              (sort (map nameOf addedLeaves), all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "it reads no input source but what evaluation writes as text" $
            assertEqual "input sources not written as text" [] [nameOf drv | drv <- added, not (all wroteAsText (drvInputSrcs drv))],
          runTest "every script that runs Mes sets its arena, MES_PREFIX, GUILE_LOAD_PATH, M1 and HEX2" $
            assertEqual
              "derivation and its environment"
              [(name, mesEnv) | name <- sort mesRunners]
              (sort [(nameOf drv, [(var, variableOf var drv) | (var, _) <- mesEnv]) | drv <- runners mesProgram]),
          runTest "every script that runs tcc names the headers it compiles against in C_INCLUDE_PATH, then Mes's for a tcc on Mes libc" $
            assertEqual
              "derivation and its C_INCLUDE_PATH"
              ( sort
                  ( [(name, jannekeInclude) | name <- jannekeRunners]
                      ++ [(name, upstreamInclude) | name <- upstreamRunners]
                      ++ [(name, win32Include <> ";" <> mesInclude) | name <- mesWin32Runners]
                      ++ [(name, win32Include) | name <- nativeRunners]
                  )
              )
              (sort [(nameOf drv, variableOf "C_INCLUDE_PATH" drv) | drv <- runners ["/bin/tcc.exe"]]),
          -- Nine per Mes round's compile, five per native round's, and three
          -- in the edits TinyCC's own source gets: the format of nixpkgs'
          -- i386-asm.c replacement, and the two PATHSEP values.
          runTest "no C string literal a script passes in a -D or writes with replace names a store path" $
            assertEqual
              "string literals, and those that name a store path"
              (9 * (length rounds + length mesRounds) + 5 * length nativeRounds + 3, [])
              (length strings, filter ("${NIX_STORE}" `T.isInfixOf`) strings)
        ]
  where
    instantiates :: Text
    instantiates = "the TinyCC derivations instantiate, adding a hundred and fifty-four to Mes's"
    version :: Text
    version = "unstable-2024-07-07"
    rev :: Text
    rev = "ea3900f6d5e71776c5cfabcabee317652e3a19ee"
    upstreamVersion :: Text
    upstreamVersion = "unstable-2025-12-03"
    upstreamRev :: Text
    upstreamRev = "cb41cbfe717e4c00d7bb70035cda5ee5f0ff9341"
    tools :: [Text]
    tools = ["kaem", "mescc-tools", "mescc-tools-extra"]
    mesAttrs :: [Text]
    mesAttrs = ["nyacc", "srcPost", "libs", "compiler", "libc"]
    -- The first round of janneke's source and the last, which is built from
    -- all the others, both rounds of TinyCC's own on Mes libc, and both
    -- native rounds.
    tinyccPaths :: [Text]
    tinyccPaths =
      [ "tinycc.boot-mes.compiler",
        "tinycc.boot-mes.libs",
        "tinycc.bootstrappable.compiler",
        "tinycc.bootstrappable.libs",
        "tinycc-mes.prev.compiler",
        "tinycc-mes.prev.libs",
        "tinycc-mes.compiler",
        "tinycc-mes.libs",
        "tinycc-native.prev.compiler",
        "tinycc-native.prev.libs",
        "tinycc-native.compiler",
        "tinycc-native.libs"
      ]
    checkAttrs :: [Text]
    checkAttrs =
      [ "boot-mes",
        "hello",
        "bootstrappable",
        "bootstrappable-hello",
        "bootstrappable-float",
        "mes",
        "mes-hello",
        "mes-float",
        "mes-printf-float",
        "native",
        "native-search-dirs",
        "native-mingw32",
        "native-hello",
        "native-float",
        "native-printf-float",
        "native-winsock",
        "native-math"
      ]
    -- Each round of janneke's source, in the order each compiles the next,
    -- and then each round of TinyCC's own.
    rounds :: [Text]
    rounds = ["tinycc-boot-mes", "tinycc-boot0", "tinycc-boot1", "tinycc-boot2", "tinycc-boot3", "tinycc-bootstrappable"]
    mesRounds :: [Text]
    mesRounds = ["tinycc-mes-boot", "tinycc-mes"]
    -- The native rounds, the first compiled by tinycc-mes.
    nativeRounds :: [Text]
    nativeRounds = ["tinycc-native-boot", "tinycc-native"]
    -- What a round's library is compiled in, each by that round's tcc.
    libraryParts :: [Text]
    libraryParts = ["crt", "libtcc1.a", "libc.a", "libgetopt.a"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      ["tinycc-" <> rev <> ".tar.gz", "tinycc-" <> upstreamRev <> ".tar.gz", "hello.c", "float.c", "printf-float.c", "mingw32.c", "winsock.c", "math.c"]
        ++ concat
          [ [name, name <> "-builder"]
          | name <-
              ("tinycc-bootstrappable-" <> version <> "-source")
                : concat [[pname <> "-" <> version, pname <> "-libs-" <> version] ++ libraryParts | pname <- rounds]
                ++ tccRunnerChecks
                ++ ("tinycc-" <> upstreamVersion <> "-source")
                : ("tccdefs-" <> upstreamVersion)
                : concat [[pname <> "-" <> upstreamVersion, pname <> "-libs-" <> upstreamVersion] ++ libraryParts | pname <- mesRounds]
                ++ mesRunnerChecks
                ++ ("tinycc-mes-win32-libs-" <> upstreamVersion)
                : concat [[pname <> "-" <> upstreamVersion, pname <> "-libs-" <> upstreamVersion] | pname <- nativeRounds]
                ++ nativeRunnerChecks
          ]
    mesRunners :: [Text]
    mesRunners = ["tinycc-boot-mes-" <> version]
    tccRunnerChecks :: [Text]
    tccRunnerChecks =
      [ "tinycc-boot-mes-get-version",
        "tinycc-boot-mes-hello",
        "tinycc-bootstrappable-get-version",
        "tinycc-bootstrappable-hello",
        "tinycc-bootstrappable-float"
      ]
    mesRunnerChecks :: [Text]
    mesRunnerChecks =
      [ "tinycc-mes-get-version",
        "tinycc-mes-hello",
        "tinycc-mes-float",
        "tinycc-mes-printf-float"
      ]
    -- The scripts a tcc of janneke's source runs in: every library part of
    -- its rounds, every round's tcc but the first, which MesCC compiles, the
    -- checks, and what tinycc-bootstrappable compiles of TinyCC's own
    -- source, c2str and tinycc-mes-boot's tcc.
    jannekeRunners :: [Text]
    jannekeRunners =
      concatMap (const libraryParts) rounds
        ++ [pname <> "-" <> version | pname <- drop 1 rounds]
        ++ tccRunnerChecks
        ++ ["tccdefs-" <> upstreamVersion, "tinycc-mes-boot-" <> upstreamVersion]
    nativeRunnerChecks :: [Text]
    nativeRunnerChecks =
      [ "tinycc-native-get-version",
        "tinycc-native-search-dirs",
        "tinycc-native-mingw32",
        "tinycc-native-hello",
        "tinycc-native-float",
        "tinycc-native-printf-float",
        "tinycc-native-winsock",
        "tinycc-native-math"
      ]
    -- The scripts a tcc of TinyCC's own source on Mes libc runs in to
    -- compile against Mes libc: its rounds' library parts, tinycc-mes's tcc
    -- and the checks.
    upstreamRunners :: [Text]
    upstreamRunners = concatMap (const libraryParts) mesRounds ++ ["tinycc-mes-" <> upstreamVersion] ++ mesRunnerChecks
    -- The scripts tinycc-mes runs in to compile against the Windows
    -- headers: the runtime the first native tcc links with, and that tcc.
    mesWin32Runners :: [Text]
    mesWin32Runners = ["tinycc-mes-win32-libs-" <> upstreamVersion, "tinycc-native-boot-" <> upstreamVersion]
    -- The scripts a native tcc runs in: each round's runtime, the second
    -- round's tcc and the checks.
    nativeRunners :: [Text]
    nativeRunners = [pname <> "-libs-" <> upstreamVersion | pname <- nativeRounds] ++ ["tinycc-native-" <> upstreamVersion] ++ nativeRunnerChecks

-- | @pkgs/windows@'s GNU make, read back as the build driver reads it:
-- what make and @test\/data\/gnumake.nix@'s checks add to the closure of
-- tinycc-native, which compiles it.  The rung is full-source only if the
-- one leaf it adds is make's archive and it reads no input source but the
-- scripts and the import library evaluation writes.  make's script runs
-- tinycc-native, so it names the headers that compiler reads in
-- @C_INCLUDE_PATH@, as tinycc-native's own library script does, and no C
-- string literal its edits write names a store path.
testGnumakeWindows :: IO [Bool]
testGnumakeWindows = do
  putStrLn "pkgs/gnumake"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "gnumake.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          tinyccGraph <- sessionClosure (mapMaybe (`Map.lookup` rootOf) tinyccRoots)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, tinyccGraph, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, tinyccGraph, full) -> do
      let added = Map.elems (Map.difference full tinyccGraph)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          builtBy attr = Map.lookup attr rootOf >>= (`Map.lookup` full)
          inputsOf drv = mapMaybe ((`Map.lookup` full) . storePathToText defaultStoreDir) (Map.keys (drvInputDrvs drv))
          scriptOf drv = listToMaybe [variableOf "text" input | input <- inputsOf drv, nameOf input == nameOf drv <> "-builder"]
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          runsTcc script = "/bin/tcc.exe " `T.isInfixOf` script
          -- The text between each pair of kaem's escaped quotes, which a
          -- replace writes into a source as a C string literal.
          cStrings script = [text | (i, text) <- zip [0 :: Int ..] (T.splitOn "\\\"" script), odd i]
          strings = concatMap cStrings (mapMaybe scriptOf added)
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetch is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "the one leaf it adds is make's archive, fetched fixed-output" $
            assertEqual
              "leaves added"
              (["make-" <> version <> ".tar.gz"], True)
              (map nameOf addedLeaves, all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "it reads no input source but what evaluation writes as text" $
            assertEqual "input sources not written as text" [] [nameOf drv | drv <- added, not (all wroteAsText (drvInputSrcs drv))],
          runTest "make's script runs tinycc-native with the headers its library script names" $
            assertEqual
              "derivations that run tcc, and their C_INCLUDE_PATH"
              [("gnumake-" <> version, variableOf "C_INCLUDE_PATH" <$> builtBy "pkgs.tinycc-native.libs")]
              [(nameOf drv, Just (variableOf "C_INCLUDE_PATH" drv)) | drv <- added, Just script <- [scriptOf drv], runsTcc script],
          -- One per include or library directory the edits remove.
          runTest "no C string literal make's edits write names a store path" $
            assertEqual
              "string literals, and those that name a store path"
              (5, [])
              (length strings, filter ("${NIX_STORE}" `T.isInfixOf`) strings)
        ]
  where
    instantiates :: Text
    instantiates = "the make derivations instantiate, adding ten to tinycc-native's"
    version :: Text
    version = "4.4.1"
    tinyccRoots :: [Text]
    tinyccRoots = ["pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs"]
    roots :: [Text]
    roots = tinyccRoots ++ ["pkgs.gnumake", "checks.version", "checks.pattern-rule"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      ["make-" <> version <> ".tar.gz", "pattern-rule.mk", "greeting.in"]
        ++ concat [[name, name <> "-builder"] | name <- ["gnumake-" <> version, "gnumake-get-version", "gnumake-pattern-rule"]]

-- | @pkgs/windows@'s busybox-w32, read back as the build driver reads it:
-- what busybox-w32 and @test\/data\/busybox.nix@'s checks add to the
-- closure of tinycc-native, which compiles it.  The rung is full-source
-- only if the leaves it adds are busybox-w32's release archive and the
-- mingw-w64-crt sources it links, and it reads no input source but what
-- evaluation writes as text and the package's own compatibility headers
-- and generators.  Its script runs tinycc-native, so it names the headers
-- that compiler reads in @C_INCLUDE_PATH@, and no C string literal it
-- passes names a store path.  replace writes a file unchanged when its
-- match is missing, so every file an edit writes has a sum the script
-- checks after the last edit.
testBusyboxWindows :: IO [Bool]
testBusyboxWindows = do
  putStrLn "pkgs/busybox-w32"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "busybox.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          tinyccGraph <- sessionClosure (mapMaybe (`Map.lookup` rootOf) tinyccRoots)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, tinyccGraph, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, tinyccGraph, full) -> do
      let added = Map.elems (Map.difference full tinyccGraph)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          builtBy attr = Map.lookup attr rootOf >>= (`Map.lookup` full)
          inputsOf drv = mapMaybe ((`Map.lookup` full) . storePathToText defaultStoreDir) (Map.keys (drvInputDrvs drv))
          scriptOf drv = listToMaybe [variableOf "text" input | input <- inputsOf drv, nameOf input == nameOf drv <> "-builder"]
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          runsTcc script = "/bin/tcc.exe " `T.isInfixOf` script
          -- The text between each pair of kaem's escaped quotes, which a
          -- -D hands tcc as a C string literal.
          cStrings script = [text | (i, text) <- zip [0 :: Int ..] (T.splitOn "\\\"" script), odd i]
          strings = concatMap cStrings (mapMaybe scriptOf added)
          busyboxScript = fromMaybe "" (builtBy "pkgs.busybox-w32" >>= scriptOf)
          edited = Set.fromList [TE.encodeUtf8 file | line <- T.lines busyboxScript, "replace" : "--file" : file : _ <- [T.words line]]
          -- The sums reach the build through its script, whose writeText
          -- derivation reads them as an input source.
          sumsPath = listToMaybe [path | drv <- added, path <- drvInputSrcs drv, spName path == "busybox-w32-edits.sha256"]
          numbered = zip [0 :: Int ..] (T.lines busyboxScript)
          checkedAfterEdits = case [i | (i, line) <- numbered, "sha256sum --check " `T.isPrefixOf` line] of
            [check] -> all (< check) [i | (i, line) <- numbered, "replace " `T.isPrefixOf` line]
            _ -> False
      sums <- traverse (BS.readFile . storePathToFilePath storeDir) sumsPath
      let summed = Set.fromList [file | bytes <- maybeToList sums, line <- BS8.lines bytes, [_, file] <- [BS8.words line]]
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetches is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "the leaves it adds are busybox-w32's archive and the mingw-w64-crt sources, fetched fixed-output" $
            assertEqual
              "leaves added"
              (sort (("busybox-w32-" <> version <> ".tgz") : crtSources), True)
              (sort (map nameOf addedLeaves), all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "it reads no input source but what evaluation writes as text and the package's own sources" $
            assertEqual
              "input sources not written as text"
              ["compat", "gen_build_files.c", "usage_compressed.c"]
              (sort [spName path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]),
          runTest "busybox-w32's script runs tinycc-native with the headers its library script names" $
            assertEqual
              "derivations that run tcc, and their C_INCLUDE_PATH"
              [("busybox-w32-" <> version, variableOf "C_INCLUDE_PATH" <$> builtBy "pkgs.tinycc-native.libs")]
              [(nameOf drv, Just (variableOf "C_INCLUDE_PATH" drv)) | drv <- added, Just text <- [scriptOf drv], runsTcc text],
          -- One per busybox-w32 source, the empty MINGW_VER Makefile.flags
          -- defines.
          runTest "no C string literal busybox-w32's script passes names a store path" $
            assertEqual
              "string literals, and those that name a store path"
              (sourceCount, [])
              (length strings, filter ("${NIX_STORE}" `T.isInfixOf`) strings),
          runTest "every file busybox-w32's edits write is checked against its sum, once they are all made" $
            assertEqual
              "files edited, and files summed, and the one check after the last edit"
              (edited, True, True)
              (summed, not (Set.null edited), checkedAfterEdits)
        ]
  where
    instantiates :: Text
    instantiates = "the busybox-w32 derivations instantiate, adding thirteen to tinycc-native's"
    version :: Text
    version = "FRP-6354-g5f09fb446"
    sourceCount :: Int
    sourceCount = 336
    crtSources :: [Text]
    crtSources = ["getopt.c", "mempcpy.c", "mingw_usleep.c", "strtok_r.c", "msvcr80plus_ftruncate64.c"]
    tinyccRoots :: [Text]
    tinyccRoots = ["pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs"]
    roots :: [Text]
    roots = tinyccRoots ++ ["pkgs.busybox-w32", "checks.version", "checks.configure-tools"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      ("busybox-w32-" <> version <> ".tgz")
        : "configure-tools.sh"
        : crtSources
        ++ concat [[name, name <> "-builder"] | name <- ["busybox-w32-" <> version, "busybox-w32-get-version", "busybox-w32-configure-tools"]]

-- | The checks under @test\/data@ that the ladder's CI jobs build, each of
-- which has to forbid substitutes: CI publishes what it builds on main, and
-- a check whose output a cache held would be downloaded where it is meant
-- to run, and would test nothing while its job stayed green.  The one
-- attribute that may be substituted is @run-command.nix@'s hello, a file
-- @writeText@ writes, which takes no attributes.
testChecksForbidSubstitutes :: IO [Bool]
testChecksForbidSubstitutes = do
  putStrLn "pkgs/checks"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let fileOf name = nixQuotedPath (cwd </> "test" </> "data" </> T.unpack name)
      source =
        T.concat
          [ "let substitutable = file: set: map (name: \"${file}:${name}\") (builtins.filter (name: (set.${name}.allowSubstitutes or true) != false) (builtins.attrNames set)); in builtins.concatStringsSep \" \" (",
            T.intercalate " ++ " ["substitutable \"" <> name <> "\" (import " <> fileOf name <> ")" | name <- checkFiles],
            ")"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> pure (T.words (bytesText bytes))
        other -> throwEvalError ("expected the attributes as one string, got " <> typeName other)
  sequence
    [ runTest "every check forbids substitutes but the file writeText writes" $
        either Fail (assertEqual "checks that may be substituted" ["run-command.nix:hello"]) outcome
    ]
  where
    checkFiles :: [Text]
    checkFiles = ["bash.nix", "binutils.nix", "binutils-native-x86_64.nix", "binutils-x86_64.nix", "busybox.nix", "gcc-core.nix", "gcc-core-x86_64.nix", "gcc-latest.nix", "gcc-native-x86_64.nix", "gcc-x86_64.nix", "gcc10.nix", "gcc46.nix", "gcc46-cxx.nix", "gnumake.nix", "mes.nix", "mingw-w64-latest.nix", "mingw-w64-x86_64.nix", "run-command.nix", "rust.nix", "seed-stdenv.nix", "stdenv.nix", "tinycc.nix"]

-- | @pkgs/windows@'s seed stdenv, read back as the build driver reads it:
-- what the stdenv and GNU Hello built with it, @test\/data\/seed-stdenv.nix@'s
-- hello, add to the closure of the tools it is made of, busybox-w32, GNU
-- make and tinycc-native.  The one leaf it adds is hello's archive, and it
-- reads no input source but the stdenv's own files and what evaluation
-- writes as text.  The leaves of hello's whole closure are the seed and
-- the sources the ladder fetches; MinGW-w64's files there are the five
-- mingw-w64-crt sources busybox-w32 compiles and the declarations its
-- compat headers and the stdenv's sdkddkver.h transcribe.
testSeedStdenvWindows :: IO [Bool]
testSeedStdenvWindows = do
  putStrLn "pkgs/seed-stdenv"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "seed-stdenv.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
              closureOf attrs = sessionClosure (mapMaybe (`Map.lookup` rootOf) attrs)
          tools <- closureOf toolRoots
          seed <- closureOf [seedHello]
          pure (tools, seed)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (tools, seed) -> do
      let added = Map.elems (Map.difference seed tools)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          leavesOf = filter (Map.null . drvInputDrvs)
          addedLeaves = leavesOf added
          seedLeaves = leavesOf (Map.elems seed)
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetch is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "the one leaf it adds is hello's archive, fetched fixed-output" $
            assertEqual
              "leaves added"
              ([helloArchive], True)
              (map nameOf addedLeaves, all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "it reads no input source but what evaluation writes as text and the stdenv's own files" $
            assertEqual
              "input sources not written as text"
              ["applet.c", "config.site", "include", "setup.sh"]
              (sort [spName path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]),
          runTest "the leaves of hello's closure are the seed and the ladder's sources, all fetched fixed-output" $
            assertEqual
              "leaves"
              (sort closureLeaves, True)
              (sort (map nameOf seedLeaves), all (\drv -> isFetch drv && isFixedOutput drv) seedLeaves)
        ]
  where
    instantiates :: Text
    instantiates = "the seed stdenv and its hello instantiate, adding three to the closure of their tools"
    toolRoots :: [Text]
    toolRoots = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs"]
    seedHello :: Text
    seedHello = "checks.hello"
    roots :: [Text]
    roots = toolRoots ++ [seedHello]
    helloArchive :: Text
    helloArchive = "hello-2.12.3.tar.gz"
    addedNames :: [Text]
    addedNames = [helloArchive, "busybox-w32-FRP-6354-g5f09fb446-applets", "hello"]
    -- stage0-pe32's seed and sources, Mes and NYACC, janneke's TinyCC and
    -- TinyCC's own, GNU make, busybox-w32 and the mingw-w64-crt sources it
    -- compiles, and hello.
    closureLeaves :: [Text]
    closureLeaves =
      [ "hex0-seed.exe",
        "stage0-pe32-a81c837.tar.gz",
        "M2-Planet-ee0bf91.tar.gz",
        "M2libc-ef9dfc2.tar.gz",
        "mescc-tools-578ac99.tar.gz",
        "mescc-tools-extra-d1d8146.tar.gz",
        "mes-77ff40b.tar.gz",
        "nyacc-1.09.1.tar.gz",
        "tinycc-ea3900f6d5e71776c5cfabcabee317652e3a19ee.tar.gz",
        "tinycc-cb41cbfe717e4c00d7bb70035cda5ee5f0ff9341.tar.gz",
        "make-4.4.1.tar.gz",
        "busybox-w32-FRP-6354-g5f09fb446.tgz",
        "getopt.c",
        "mempcpy.c",
        "mingw_usleep.c",
        "strtok_r.c",
        "msvcr80plus_ftruncate64.c",
        helloArchive
      ]

-- | @pkgs/windows@'s binutils, read back as the build driver reads it: what
-- binutils and @test\/data\/binutils.nix@'s checks add to the closure of
-- the seed stdenv's tools and applets, which build it.  The rung is
-- full-source only if the one leaf it adds is binutils' archive, and it
-- reads no input source but the stdenv's own files, the package's patches
-- and compatibility headers, and what evaluation writes as text.  The
-- stdenv's @setup.sh@ applies the patches and searches the headers only if
-- the derivation names them in the variables it reads, @patches@ and
-- @buildInputs@.  The target is the triple GCC is configured for on the
-- next rung, which finds these tools by its name.
testBinutilsWindows :: IO [Bool]
testBinutilsWindows = do
  putStrLn "pkgs/binutils"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "binutils.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          stdenvGraph <- sessionClosure (mapMaybe (`Map.lookup` rootOf) stdenvRoots)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, stdenvGraph, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, stdenvGraph, full) -> do
      let added = Map.elems (Map.difference full stdenvGraph)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          binutils = Map.lookup binutilsRoot rootOf >>= (`Map.lookup` full)
          -- The input sources of binutils' derivation under a name, as its
          -- environment spells a store path.
          sourcesNamed name = [storePathToText defaultStoreDir path | drv <- maybeToList binutils, path <- drvInputSrcs drv, spName path == name]
          wordsOf name = maybe [] (T.words . variableOf name) binutils
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetch is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "the one leaf it adds is binutils' archive, fetched fixed-output" $
            assertEqual
              "leaves added"
              ([archive], True)
              (map nameOf addedLeaves, all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "it reads no input source but what evaluation writes as text, the stdenv's files and the package's patches and headers" $
            assertEqual
              "input sources not written as text"
              (sort (["compat", "config.site", "include", "setup.sh"] ++ patches))
              (sort [spName path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]),
          runTest "binutils names its patches and its headers where setup.sh reads them" $
            assertEqual
              "patches and buildInputs"
              (concatMap sourcesNamed patches, sourcesNamed "compat", True)
              (wordsOf "patches", wordsOf "buildInputs", isJust binutils),
          runTest "binutils is configured for the target GCC is" $
            assertEqual "target flags" ["--target=" <> target] (filter ("--target=" `T.isPrefixOf`) (wordsOf "configureFlags"))
        ]
  where
    instantiates :: Text
    instantiates = "the binutils derivations instantiate, adding seven to the closure of the seed stdenv's tools"
    version :: Text
    version = "2.41"
    archive :: Text
    archive = "binutils-" <> version <> ".tar.xz"
    patches :: [Text]
    patches = ["fix-tinycc-attribute.patch", "temp-file-binary.patch"]
    target :: Text
    target = "i686-w64-mingw32"
    binutilsRoot :: Text
    binutilsRoot = "pkgs.binutils"
    stdenvRoots :: [Text]
    stdenvRoots = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets"]
    roots :: [Text]
    roots = stdenvRoots ++ [binutilsRoot, "checks.version", "checks.answer"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      [archive, "binutils-" <> version, "answer.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["binutils-get-version", "binutils-answer"]]

-- | @pkgs/windows@'s GCC rung, read back as the build driver reads it: what
-- mingw-w64-headers, mingw-w64-dirent, gcc-core and
-- @test\/data\/gcc-core.nix@'s checks add to the closure of the seed
-- stdenv's tools and binutils, which build them.  The rung is full-source
-- only if the leaves it adds are the six sources it names, and it reads no
-- input source but the stdenv's own files, gcc-core's patch, the header
-- mingw-w64-dirent compiles its source against, and what evaluation writes
-- as text.  The stdenv's @setup.sh@ applies the patch only if the
-- derivation names it in @patches@, and gcc-core's @preConfigure@ unpacks
-- gmp, mpfr and mpc from the variables that name their archives.  GCC's
-- configure is told where the headers, the assembler, the linker and the
-- dirent library are by flags, so each has to name the output of the
-- derivation that builds it.  The headers are named with @--with-headers@
-- and never with @--with-sysroot@: GCC's top level hands its options to
-- mpc's configure, whose libtool has a @--with-sysroot@ of its own and
-- stops at a path that begins with a drive letter, as every store path on
-- Windows does.  @--with-headers@ names the @include@ directory of
-- mingw-w64-headers' output, where its configure installs them unless a
-- flag moves them.  libgcc is built and installed by the same make,
-- without debugging information, which reaches it through the target
-- libraries' CFLAGS and through a make variable of GCC's own.
testGccCoreWindows :: IO [Bool]
testGccCoreWindows = do
  putStrLn "pkgs/gcc-core"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "gcc-core.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          before <- sessionClosure (mapMaybe (`Map.lookup` rootOf) builtBefore)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, before, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  gmpPatchLines <- BS8.lines <$> BS.readFile (cwd </> "pkgs" </> "windows" </> "by-name" </> "gc" </> "gcc-core" </> T.unpack gmpPatch)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, before, full) -> do
      let added = Map.elems (Map.difference full before)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          gccCore = derivationAt gccCoreRoot
          headers = derivationAt headersRoot
          -- The output of a root's derivation, as a flag spells a store
          -- path, or a word no flag holds where the root is missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          outputNamed name = [storePathToText defaultStoreDir (doPath out) | drv <- added, nameOf drv == name, out <- drvOutputs drv]
          sourcesNamed name = [storePathToText defaultStoreDir path | drv <- maybeToList gccCore, path <- drvInputSrcs drv, spName path == name]
          wordsOf name = maybe [] (T.words . variableOf name)
          flagsWith prefixes drv = [flag | flag <- wordsOf "configureFlags" drv, any (`T.isPrefixOf` flag) prefixes]
          -- gmp's patch: the file it changes, the lines it removes, and the
          -- digit strings among the lines it adds, each a quoted value to
          -- sixteen places.
          gmpPatchFiles = [rest | line <- gmpPatchLines, Just rest <- [BS.stripPrefix "+++ " line]]
          gmpPatchRemoved = [rest | line <- gmpPatchLines, Just rest <- [BS.stripPrefix "-" line], not ("-- " `BS.isPrefixOf` rest)]
          gmpPatchAdded = [rest | line <- gmpPatchLines, Just rest <- [BS.stripPrefix "+" line], not ("++ " `BS.isPrefixOf` rest)]
          quoted line = [part | (index, part) <- zip [0 :: Int ..] (BS8.split '"' line), odd index]
          isDigits text = case BS8.uncons text of
            Just (leading, rest) -> leading `elem` ("01" :: String) && BS.length rest == 17 && "." `BS.isPrefixOf` rest && BS8.all isDigit (BS.drop 1 rest)
            Nothing -> False
          gmpDigits = concatMap (filter isDigits . quoted) gmpPatchAdded
          -- Whether a base's digits, read as a number, are log 2 / log base
          -- as this host's double precision computes it, to within
          -- digitsTolerance.
          nearValue :: Int -> BS.ByteString -> Bool
          nearValue base text = maybe False (\value -> abs (value - logBase (fromIntegral base) 2) < digitsTolerance) (readMaybe (BS8.unpack text))
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetches is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "the leaves it adds are its six sources, fetched fixed-output" $
            assertEqual
              "leaves added"
              (sort archives, True)
              (sort (map nameOf addedLeaves), all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "it reads no input source but what evaluation writes as text, the stdenv's files, its two patches and the dirent header" $
            assertEqual
              "input sources not written as text"
              ["config.site", "config.site", patch, gmpPatch, "include", "include", "include", "setup.sh", "setup.sh"]
              (sort [spName path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]),
          runTest "gcc-core names its patch, its build inputs and its three libraries' archives where setup.sh and preConfigure read them" $
            assertEqual
              "patches, buildInputs and the archives"
              (sourcesNamed patch, [outputOf direntRoot, outputOf binutilsRoot], map (outputNamed . snd) mathArchives, True)
              (wordsOf "patches" gccCore, wordsOf "buildInputs" gccCore, [wordsOf variable gccCore | (variable, _) <- mathArchives], isJust gccCore),
          runTest "gcc-core names gmp's patch and applies it once preConfigure has unpacked gmp" $
            assertEqual
              "gmpPatch and the preConfigure lines from gmp's unpacking"
              ( sourcesNamed gmpPatch,
                ["tar xf \"$gmpSrc\"", "mv gmp-4.3.2 gmp", "(cd gmp && patch -p1 -i \"$gmpPatch\")"]
              )
              ( wordsOf "gmpPatch" gccCore,
                take 3 (dropWhile (/= "tar xf \"$gmpSrc\"") (maybe [] (map T.strip . T.lines . variableOf "preConfigure") gccCore))
              ),
          runTest "gmp's patch has gmp's base table written from fixed digits, log 2 / log base for each base from 2 to 256, in place of gmp's log, and changes nothing else" $
            assertEqual
              "the file it changes, the lines it removes, how many digit strings it adds, and whether each base's are its value"
              (["b/gen-bases.c"], removedByGmpPatch, length tableBases, [(base, True) | base <- tableBases])
              ( gmpPatchFiles,
                gmpPatchRemoved,
                length gmpDigits,
                [(base, nearValue base text) | (base, text) <- zip tableBases gmpDigits]
              ),
          runTest "gcc-core's flags name the target binutils is configured for and the outputs of the headers, binutils and the dirent library, and no sysroot" $
            assertEqual
              "flags"
              [ "--target=" <> target,
                "--with-headers=" <> outputOf headersRoot <> "/include",
                "--with-as=" <> outputOf binutilsRoot <> "/bin/" <> target <> "-as.exe",
                "--with-ld=" <> outputOf binutilsRoot <> "/bin/" <> target <> "-ld.exe",
                "--with-stage1-libs=" <> outputOf direntRoot <> "/lib/libdirent.a"
              ]
              (flagsWith ["--target=", "--with-headers", "--with-sysroot", "--with-build-sysroot", "--with-as=", "--with-ld=", "--with-stage1-libs="] gccCore),
          runTest "gcc-core builds and installs the compiler and libgcc, make running NIX_BUILD_CORES jobs with its makeFlags" $
            assertEqual
              "phases and parallelism"
              ( "make ${enableParallelBuilding:+-j$NIX_BUILD_CORES} $makeFlags all-gcc all-target-libgcc",
                "make ${enableParallelInstalling:+-j$NIX_BUILD_CORES} $makeFlags install-gcc install-target-libgcc",
                "1",
                "1"
              )
              ( maybe "" (variableOf "buildPhase") gccCore,
                maybe "" (variableOf "installPhase") gccCore,
                maybe "" (variableOf "enableParallelBuilding") gccCore,
                maybe "" (variableOf "enableParallelInstalling") gccCore
              ),
          runTestIO
            "the seed stdenv installs in parallel where a package builds in parallel and does not turn installing off"
            cwd
            ( "let mk = "
                <> windows
                <> ".seedStdenv.mkDerivation; installing = d: if d.drvAttrs ? enableParallelInstalling then (if d.drvAttrs.enableParallelInstalling then \"on\" else \"off\") else \"unset\"; in "
                <> "builtins.concatStringsSep \" \" (map installing [ (mk { name = \"a\"; enableParallelBuilding = true; }) (mk { name = \"b\"; enableParallelBuilding = true; enableParallelInstalling = false; }) (mk { name = \"c\"; }) ])"
            )
            (mkStr "on off unset"),
          runTest "gcc-core passes configure CFLAGS_FOR_TARGET=-O2 and make LIBGCC2_DEBUG_CFLAGS=-g0, the two settings that keep -g from libgcc" $
            assertEqual
              "the target's CFLAGS and makeFlags"
              (["CFLAGS_FOR_TARGET=-O2"], ["LIBGCC2_DEBUG_CFLAGS=-g0"])
              (flagsWith ["CFLAGS_FOR_TARGET="] gccCore, wordsOf "makeFlags" gccCore),
          runTest "mingw-w64-headers is configured in its own directory, for msvcrt, with no flag that moves the include directory gcc-core names" $
            assertEqual
              "preConfigure and flags"
              ("cd mingw-w64-headers", ["--with-default-msvcrt=msvcrt"])
              (maybe "" (variableOf "preConfigure") headers, wordsOf "configureFlags" headers)
        ]
  where
    instantiates :: Text
    instantiates = "the GCC rung's derivations instantiate, adding fifteen to the closure of the seed stdenv's tools and binutils"
    version :: Text
    version = "4.6.4"
    mingwVersion :: Text
    mingwVersion = "8.0.3"
    patch :: Text
    patch = "fix-tinycc-attribute.patch"
    gmpPatch :: Text
    gmpPatch = "gmp-bases-digits.patch"
    -- The lines gmp's patch takes out of its table generator: the math
    -- header, the double that holds each base's value, the value's
    -- computation with the build machine's log, and the two formats that
    -- print the double.
    removedByGmpPatch :: [BS.ByteString]
    removedByGmpPatch =
      [ "#include <math.h>",
        "",
        "double chars_per_bit_exactly;",
        "  chars_per_bit_exactly = 0.69314718055994530942 / log ((double) base);",
        "          printf (\"%u, %.16f, 0x%x },\\n\",",
        "          printf (\"%u, %.16f, CNST_LIMB(0x\","
      ]
    -- The bases gmp's table holds a value for, each with its digits.
    tableBases :: [Int]
    tableBases = [2 .. 256]
    -- How far a base's digits may be from the value this host computes:
    -- far outside their rounding to sixteen places and any host log's
    -- error, and far inside the gap between two bases' values.
    digitsTolerance :: Double
    digitsTolerance = 1.0e-15
    target :: Text
    target = "i686-w64-mingw32"
    -- The variable gcc-core's preConfigure unpacks each library from, and
    -- the archive it names.
    mathArchives :: [(Text, Text)]
    mathArchives = [("gmpSrc", "gmp-4.3.2.tar.gz"), ("mpfrSrc", "mpfr-2.4.2.tar.gz"), ("mpcSrc", "mpc-1.0.3.tar.gz")]
    archives :: [Text]
    archives = ["gcc-core-" <> version <> ".tar.gz", "mingw-w64-v" <> mingwVersion <> ".tar.bz2", "dirent.c"] ++ map snd mathArchives
    gccCoreRoot :: Text
    gccCoreRoot = "pkgs.gcc-core"
    headersRoot :: Text
    headersRoot = "pkgs.mingw-w64-headers"
    direntRoot :: Text
    direntRoot = "pkgs.mingw-w64-dirent"
    binutilsRoot :: Text
    binutilsRoot = "pkgs.binutils"
    builtBefore :: [Text]
    builtBefore = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets", binutilsRoot]
    roots :: [Text]
    roots = builtBefore ++ [headersRoot, direntRoot, gccCoreRoot, "checks.version", "checks.answer"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      archives
        ++ ["mingw-w64-headers-" <> mingwVersion, "gcc-core-" <> version, "answer.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["mingw-w64-dirent-" <> mingwVersion, "gcc-core-get-version", "gcc-core-answer"]]

-- | @pkgs/windows@'s rung after GCC's core, read back as the build driver
-- reads it: what mingw-w64-crt, gcc46 and @test\/data\/gcc46.nix@'s checks
-- add to the closure of the GCC rung, which builds them.  The rung fetches
-- nothing: the runtime is compiled from mingw-w64-headers' archive, so it
-- adds no leaf, and it reads no input source but the stdenv's own files.
-- The runtime's configure takes the compiler and archiver the environment
-- names, and the stdenv's are tcc's, so its @preConfigure@ unsets them,
-- and @C_INCLUDE_PATH@, which GCC reads as well; its flags name the target
-- as the host and the headers' output as the sysroot, and its CFLAGS leave
-- out the @-g@ configure would add.  gcc46 compiles nothing: busybox's sh
-- copies gcc-core's output and the runtime's into one prefix, where the
-- driver, run from there, finds the start files and libraries every link
-- names.
testGcc46Windows :: IO [Bool]
testGcc46Windows = do
  putStrLn "pkgs/gcc46"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "gcc46.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          before <- sessionClosure (mapMaybe (`Map.lookup` rootOf) builtBefore)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, before, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, before, full) -> do
      let added = Map.elems (Map.difference full before)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          crt = derivationAt crtRoot
          gcc46 = derivationAt gcc46Root
          headers = derivationAt headersRoot
          -- The output of a root's derivation, as a flag spells a store
          -- path, or a word no flag holds where the root is missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          wordsOf name = maybe [] (T.words . variableOf name)
          -- What preConfigure runs before it moves to the build directory.
          firstLine = maybe "" (T.takeWhile (/= '\n') . variableOf "preConfigure")
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds is i686-windows" $
            case [nameOf drv | drv <- added, drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "it adds no leaf: every source it builds from is the GCC rung's" $
            assertEqual "leaves added" [] (map nameOf addedLeaves),
          runTest "it reads no input source but what evaluation writes as text and the stdenv's files" $
            assertEqual
              "input sources not written as text"
              ["config.site", "include", "setup.sh"]
              (sort [spName path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]),
          runTest "mingw-w64-crt is built from mingw-w64-headers' archive by gcc-core and binutils, with tcc's variables unset" $
            assertEqual
              "src, buildInputs and preConfigure's first line"
              (wordsOf "src" headers, [outputOf gccCoreRoot, outputOf binutilsRoot], "unset CC AR C_INCLUDE_PATH", isJust headers)
              (wordsOf "src" crt, wordsOf "buildInputs" crt, firstLine crt, isJust crt),
          runTest "mingw-w64-crt's flags name the target as the host, mingw-w64-headers' output as the sysroot, msvcrt and the 32-bit runtime alone, and CFLAGS with no -g" $
            assertEqual
              "flags"
              [ "--host=" <> target,
                "--with-sysroot=" <> outputOf headersRoot,
                "--with-default-msvcrt=msvcrt",
                "--enable-lib32",
                "--disable-lib64",
                "--disable-dependency-tracking",
                "CFLAGS=-O2"
              ]
              (wordsOf "configureFlags" crt),
          runTest "mingw-w64-crt builds with NIX_BUILD_CORES jobs and installs with one" $
            assertEqual
              "parallelism"
              ("1", "")
              (maybe "" (variableOf "enableParallelBuilding") crt, maybe "" (variableOf "enableParallelInstalling") crt),
          runTest "gcc46 compiles nothing: busybox's sh runs its script over gcc-core's output, mingw-w64-crt's and the target's name" $
            assertEqual
              "builder, input derivations and the variables its script reads"
              ( outputOf busyboxRoot <> "/bin/busybox.exe",
                sort (mapMaybe (`Map.lookup` rootOf) [busyboxRoot, gccCoreRoot, crtRoot]),
                [outputOf gccCoreRoot, outputOf crtRoot, target]
              )
              ( maybe "" (bytesText . drvBuilder) gcc46,
                maybe [] (sort . map (storePathToText defaultStoreDir) . Map.keys . drvInputDrvs) gcc46,
                [maybe "" (variableOf name) gcc46 | name <- ["gccCore", "crt", "target"]]
              )
        ]
  where
    instantiates :: Text
    instantiates = "the rung's derivations instantiate, adding eight to the closure of the GCC rung"
    target :: Text
    target = "i686-w64-mingw32"
    crtRoot :: Text
    crtRoot = "pkgs.mingw-w64-crt"
    gcc46Root :: Text
    gcc46Root = "pkgs.gcc46"
    gccCoreRoot :: Text
    gccCoreRoot = "pkgs.gcc-core"
    headersRoot :: Text
    headersRoot = "pkgs.mingw-w64-headers"
    binutilsRoot :: Text
    binutilsRoot = "pkgs.binutils"
    busyboxRoot :: Text
    busyboxRoot = "pkgs.busybox-w32"
    builtBefore :: [Text]
    builtBefore = [busyboxRoot, "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets", binutilsRoot, headersRoot, "pkgs.mingw-w64-dirent", gccCoreRoot]
    roots :: [Text]
    roots = builtBefore ++ [crtRoot, gcc46Root, "checks.crt", "checks.hello"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      ["mingw-w64-crt-8.0.3", "gcc-4.6.4", "crt.sh", "hello.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["mingw-w64-crt-contents", "gcc46-hello"]]

-- | @pkgs\/windows@'s C++ rung, read back as the build driver reads it: what
-- gcc46-cxx and @test\/data\/gcc46-cxx.nix@'s checks add to the closure of
-- the rung before it, gcc46, which builds it.  The rung is full-source only
-- if the one leaf it adds is GCC's g++ archive and it reads no input source
-- but the stdenv's own files and what evaluation writes as text; the rest
-- of GCC's tree is gcc-core's four archives, which the stdenv's
-- @setup.sh@ (@src@) and its @preConfigure@ (the other three) unpack from
-- the variables that name them.  Its configure is told by
-- flags where MinGW-w64's headers and runtime, the assembler and the
-- linker are, and which compiler, archiver and linker the build runs, and
-- its install which strip, so each has to name the output of the
-- derivation that builds it, or the target's name binutils and gcc46
-- install their programs under.  Every flag that sets a compiler's options
-- leaves out the @-g@ whose debugging information would name the build
-- directory, and every link and strip is told to write no time stamp.
testGcc46CxxWindows :: IO [Bool]
testGcc46CxxWindows = do
  putStrLn "pkgs/gcc46-cxx"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "gcc46-cxx.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          before <- sessionClosure (mapMaybe (`Map.lookup` rootOf) builtBefore)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, before, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, before, full) -> do
      let added = Map.elems (Map.difference full before)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          gccCxx = derivationAt gccCxxRoot
          gccCore = derivationAt gccCoreRoot
          -- The output of a root's derivation, as a flag spells a store
          -- path, or a word no flag holds where the root is missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          outputNamed name = [storePathToText defaultStoreDir (doPath out) | drv <- added, nameOf drv == name, out <- drvOutputs drv]
          wordsOf name = maybe [] (T.words . variableOf name)
          flagsWith prefixes drv = [flag | flag <- wordsOf "configureFlags" drv, any (`T.isPrefixOf` flag) prefixes]
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetch is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "the one leaf it adds is GCC's g++ archive, fetched fixed-output" $
            assertEqual
              "leaves added"
              ([cxxArchive], True)
              (map nameOf addedLeaves, all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "it reads no input source but what evaluation writes as text, the stdenv's files and gmp's patch" $
            assertEqual
              "input sources not written as text"
              ["config.site", gmpPatch, "include", "setup.sh"]
              (sort [spName path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]),
          runTest "gcc46-cxx names gcc-core's four archives, gcc-core's patch of gmp and the g++ archive where setup.sh and preConfigure read them, with gcc46 and binutils as its build inputs and no patch of GCC's own" $
            assertEqual
              "the archives, gmp's patch, buildInputs and patches"
              ( [wordsOf variable gccCore | variable <- coreArchives] ++ [outputNamed cxxArchive],
                [outputOf gcc46Root, outputOf binutilsRoot],
                [],
                isJust gccCore
              )
              ( [wordsOf variable gccCxx | variable <- coreArchives ++ ["cxxSrc"]],
                wordsOf "buildInputs" gccCxx,
                wordsOf "patches" gccCxx,
                isJust gccCxx
              ),
          runTest "gcc46-cxx's flags name the target, the outputs of the headers, the runtime and binutils, and no sysroot" $
            assertEqual
              "flags"
              [ "--target=" <> target,
                "--with-headers=" <> outputOf headersRoot <> "/include",
                "--with-libs=" <> outputOf crtRoot <> "/lib",
                "--with-as=" <> outputOf binutilsRoot <> "/bin/" <> target <> "-as.exe",
                "--with-ld=" <> outputOf binutilsRoot <> "/bin/" <> target <> "-ld.exe"
              ]
              (flagsWith ["--target=", "--with-headers", "--with-libs", "--with-sysroot", "--with-build-sysroot", "--with-as=", "--with-ld="] gccCxx),
          runTest "gcc46-cxx builds with gcc46's driver and binutils' archiver and linker, by the target's names" $
            assertEqual
              "tools"
              ["CC=" <> target <> "-gcc", "AR=" <> target <> "-ar", "LD=" <> target <> "-ld"]
              (flagsWith ["CC=", "AR=", "LD=", "STRIP=", "CXX=", "RANLIB="] gccCxx),
          runTest "gcc46-cxx gives every link it makes --no-insert-timestamp, and LDFLAGS nothing else" $
            assertEqual
              "LDFLAGS"
              ["LDFLAGS=-Wl,--no-insert-timestamp"]
              (flagsWith ["LDFLAGS=", "LDFLAGS_FOR_BUILD="] gccCxx),
          runTest "gcc46-cxx's compiler options carry no -g, and libgcc's debugging flags are -g0" $
            assertEqual
              "the options and makeFlags"
              (["CFLAGS=-O1", "CXXFLAGS=-O1", "CFLAGS_FOR_TARGET=-O0", "CXXFLAGS_FOR_TARGET=-O0"], ["LIBGCC2_DEBUG_CFLAGS=-g0"])
              (flagsWith ["CFLAGS=", "CXXFLAGS=", "CFLAGS_FOR_TARGET=", "CXXFLAGS_FOR_TARGET="] gccCxx, wordsOf "makeFlags" gccCxx),
          runTest "gcc46-cxx builds C and C++, static, with no registry lookup" $
            assertEqual
              "languages, libraries and registry"
              ["--enable-languages=c,c++", "--disable-shared", "--disable-win32-registry"]
              (flagsWith ["--enable-languages=", "--enable-shared", "--disable-shared", "--enable-win32-registry", "--disable-win32-registry"] gccCxx),
          runTest "gcc46-cxx patches gmp's source with gmp's patch once preConfigure has unpacked it" $
            assertEqual
              "the preConfigure lines from gmp's unpacking"
              ["tar xf \"$gmpSrc\"", "mv gmp-4.3.2 gmp", "(cd gmp && patch -p1 -i \"$gmpPatch\")"]
              (take 3 (dropWhile (/= "tar xf \"$gmpSrc\"") (maybe [] (map T.strip . T.lines . variableOf "preConfigure") gccCxx))),
          runTest "gcc46-cxx unsets the stdenv's C_INCLUDE_PATH, and nothing else, before configure" $
            assertEqual
              "preConfigure's unset lines"
              ["unset C_INCLUDE_PATH"]
              (filter ("unset " `T.isPrefixOf`) (maybe [] (map T.strip . T.lines . variableOf "preConfigure") gccCxx)),
          runTest "gcc46-cxx builds all with NIX_BUILD_CORES jobs and installs with install-strip, whose strip keeps the zero time stamp ld writes" $
            assertEqual
              "phases and parallelism"
              ( "",
                "make ${enableParallelInstalling:+-j$NIX_BUILD_CORES} $makeFlags 'STRIP=" <> target <> "-strip -p' install-strip",
                "1",
                "1"
              )
              ( maybe "" (variableOf "buildPhase") gccCxx,
                maybe "" (variableOf "installPhase") gccCxx,
                maybe "" (variableOf "enableParallelBuilding") gccCxx,
                maybe "" (variableOf "enableParallelInstalling") gccCxx
              )
        ]
  where
    instantiates :: Text
    instantiates = "the C++ rung's derivations instantiate, adding eight to the closure of gcc46's rung"
    target :: Text
    target = "i686-w64-mingw32"
    cxxArchive :: Text
    cxxArchive = "gcc-g++-4.6.4.tar.gz"
    -- The variables gcc-core names its archives and gmp's patch in, which
    -- gcc46-cxx takes.
    coreArchives :: [Text]
    coreArchives = ["src", "gmpSrc", "gmpPatch", "mpfrSrc", "mpcSrc"]
    gmpPatch :: Text
    gmpPatch = "gmp-bases-digits.patch"
    gccCxxRoot :: Text
    gccCxxRoot = "pkgs.gcc46-cxx"
    gccCoreRoot :: Text
    gccCoreRoot = "pkgs.gcc-core"
    gcc46Root :: Text
    gcc46Root = "pkgs.gcc46"
    crtRoot :: Text
    crtRoot = "pkgs.mingw-w64-crt"
    headersRoot :: Text
    headersRoot = "pkgs.mingw-w64-headers"
    binutilsRoot :: Text
    binutilsRoot = "pkgs.binutils"
    builtBefore :: [Text]
    builtBefore = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets", binutilsRoot, headersRoot, "pkgs.mingw-w64-dirent", gccCoreRoot, crtRoot, gcc46Root]
    roots :: [Text]
    roots = builtBefore ++ [gccCxxRoot, "checks.hello", "checks.stamps"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      [cxxArchive, "gcc-cxx-4.6.4", "hello.sh", "stamps.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["gcc46-cxx-hello", "gcc46-cxx-stamps"]]

-- | @pkgs\/windows@'s GCC 10 rung, read back as the build driver reads it:
-- what gcc10 and @test\/data\/gcc10.nix@'s checks add to the closure of the
-- rung before it, gcc46-cxx, which builds it.  The rung is full-source only
-- if the four leaves it adds are the archives of GCC, GMP, MPFR and MPC and
-- it reads no input source but the stdenv's own files, its patch and what
-- evaluation writes as text; the stdenv's @setup.sh@ unpacks GCC's (@src@) and
-- @preConfigure@ the other three, into the directories of GCC's tree its
-- configure builds them from.  Its configure is told by flags where
-- MinGW-w64's headers and runtime, the assembler and the linker are, and
-- which compilers, archiver and linker the build runs, and its install
-- which strip, so each has to name the output of the derivation that
-- builds it, or the target's name binutils and gcc46-cxx install their
-- programs under.  Every flag that sets a compiler's options leaves out
-- the @-g@ whose debugging information would name the build directory,
-- libgcc's own @-g@ is stripped after the install, and every link and
-- strip is told to write no time stamp.
testGcc10Windows :: IO [Bool]
testGcc10Windows = do
  putStrLn "pkgs/gcc10"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "gcc10.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          before <- sessionClosure (mapMaybe (`Map.lookup` rootOf) builtBefore)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, before, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, before, full) -> do
      let added = Map.elems (Map.difference full before)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          gcc10 = derivationAt gcc10Root
          -- The output of a root's derivation, as a flag spells a store
          -- path, or a word no flag holds where the root is missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          outputNamed name = [storePathToText defaultStoreDir (doPath out) | drv <- added, nameOf drv == name, out <- drvOutputs drv]
          sourcesNamed name = [storePathToText defaultStoreDir path | drv <- maybeToList gcc10, path <- drvInputSrcs drv, spName path == name]
          wordsOf name = maybe [] (T.words . variableOf name)
          linesOf name = maybe [] (map T.strip . T.lines . variableOf name)
          flagsWith prefixes drv = [flag | flag <- wordsOf "configureFlags" drv, any (`T.isPrefixOf` flag) prefixes]
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetches is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "the four leaves it adds are the archives of GCC, GMP, MPFR and MPC, fetched fixed-output" $
            assertEqual
              "leaves added"
              (sort (map snd archives), True)
              (sort (map nameOf addedLeaves), all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "it reads no input source but what evaluation writes as text, the stdenv's files and its patch" $
            assertEqual
              "input sources not written as text"
              (sort ["config.site", "include", "setup.sh", patch])
              (sort [spName path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]),
          runTest "gcc10 names its patch and its four archives where setup.sh and preConfigure read them, with gcc46-cxx and binutils as its build inputs" $
            assertEqual
              "the archives, buildInputs and patches"
              ( [outputNamed archive | (_, archive) <- archives],
                [outputOf gccCxxRoot, outputOf binutilsRoot],
                sourcesNamed patch
              )
              ( [wordsOf variable gcc10 | (variable, _) <- archives],
                wordsOf "buildInputs" gcc10,
                wordsOf "patches" gcc10
              ),
          runTest "gcc10's preConfigure moves GMP, MPFR and MPC to the directories GCC's configure builds them from" $
            assertEqual
              "preConfigure's mv lines"
              ["mv " <> library <> "-" <> libraryVersion <> " " <> library | (library, libraryVersion) <- libraries]
              (filter ("mv " `T.isPrefixOf`) (linesOf "preConfigure" gcc10)),
          runTest "gcc10's flags name the target, the outputs of the headers, the runtime and binutils, and no sysroot" $
            assertEqual
              "flags"
              [ "--target=" <> target,
                "--with-headers=" <> outputOf headersRoot <> "/include",
                "--with-libs=" <> outputOf crtRoot <> "/lib",
                "--with-as=" <> outputOf binutilsRoot <> "/bin/" <> target <> "-as.exe",
                "--with-ld=" <> outputOf binutilsRoot <> "/bin/" <> target <> "-ld.exe"
              ]
              (flagsWith ["--target=", "--with-headers", "--with-libs", "--with-sysroot", "--with-build-sysroot", "--with-native-system-header-dir", "--with-as=", "--with-ld="] gcc10),
          runTest "gcc10 builds with gcc46-cxx's drivers and binutils' archiver and linker, by the target's names" $
            assertEqual
              "tools"
              ["CC=" <> target <> "-gcc", "CXX=" <> target <> "-g++", "AR=" <> target <> "-ar", "LD=" <> target <> "-ld"]
              (flagsWith ["CC=", "CXX=", "AR=", "LD=", "STRIP=", "RANLIB="] gcc10),
          runTest "gcc10 gives every link it makes --no-insert-timestamp, and LDFLAGS nothing else" $
            assertEqual
              "LDFLAGS"
              ["LDFLAGS=-Wl,--no-insert-timestamp"]
              (flagsWith ["LDFLAGS=", "LDFLAGS_FOR_BUILD="] gcc10),
          runTest "gcc10's compiler options carry no -g, and it gives make no flags" $
            assertEqual
              "the options and makeFlags"
              (["CFLAGS=-O1", "CXXFLAGS=-O1", "CFLAGS_FOR_TARGET=-O2", "CXXFLAGS_FOR_TARGET=-O0"], [])
              (flagsWith ["CFLAGS=", "CXXFLAGS=", "CFLAGS_FOR_TARGET=", "CXXFLAGS_FOR_TARGET="] gcc10, wordsOf "makeFlags" gcc10),
          runTest "gcc10 builds C and C++, static, with no registry lookup" $
            assertEqual
              "languages, libraries and registry"
              ["--enable-languages=c,c++", "--disable-shared", "--disable-win32-registry"]
              (flagsWith ["--enable-languages=", "--enable-shared", "--disable-shared", "--enable-win32-registry", "--disable-win32-registry"] gcc10),
          runTest "gcc10 unsets the stdenv's C_INCLUDE_PATH, and nothing else, before configure" $
            assertEqual
              "preConfigure's unset lines"
              ["unset C_INCLUDE_PATH"]
              (filter ("unset " `T.isPrefixOf`) (linesOf "preConfigure" gcc10)),
          runTest "gcc10 builds all with NIX_BUILD_CORES jobs, installs with install-strip, whose strip keeps the zero time stamp ld writes, and strips libgcc's debugging information" $
            assertEqual
              "phases and parallelism"
              ( "",
                [ "make ${enableParallelInstalling:+-j$NIX_BUILD_CORES} 'STRIP=" <> target <> "-strip -p' install-strip",
                  "libgccDir=$out/lib/gcc/" <> target <> "/" <> version,
                  target <> "-strip -p --strip-debug \"$libgccDir/libgcc.a\" \"$libgccDir/libgcov.a\" \"$libgccDir/crtfastmath.o\""
                ],
                "1",
                "1"
              )
              ( maybe "" (variableOf "buildPhase") gcc10,
                linesOf "installPhase" gcc10,
                maybe "" (variableOf "enableParallelBuilding") gcc10,
                maybe "" (variableOf "enableParallelInstalling") gcc10
              )
        ]
  where
    instantiates :: Text
    instantiates = "the GCC 10 rung's derivations instantiate, adding fourteen to the closure of gcc46-cxx's rung"
    target :: Text
    target = "i686-w64-mingw32"
    version :: Text
    version = "10.4.0"
    -- GMP, MPFR and MPC, each with the release of it the rung builds in
    -- GCC's tree.
    libraries :: [(Text, Text)]
    libraries = [("gmp", "6.2.1"), ("mpfr", "4.2.2"), ("mpc", "1.4.1")]
    -- The variable the rung names each archive in, with the archive's
    -- name.
    archives :: [(Text, Text)]
    archives =
      ("src", "gcc-" <> version <> ".tar.xz")
        : [(library <> "Src", library <> "-" <> libraryVersion <> ".tar.xz") | (library, libraryVersion) <- libraries]
    -- GCC's commit that has libcpp's configure look the archiver up.
    patch :: Text
    patch = "libcpp-configure-ar.patch"
    gcc10Root :: Text
    gcc10Root = "pkgs.gcc10"
    gccCxxRoot :: Text
    gccCxxRoot = "pkgs.gcc46-cxx"
    crtRoot :: Text
    crtRoot = "pkgs.mingw-w64-crt"
    headersRoot :: Text
    headersRoot = "pkgs.mingw-w64-headers"
    binutilsRoot :: Text
    binutilsRoot = "pkgs.binutils"
    builtBefore :: [Text]
    builtBefore = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets", binutilsRoot, headersRoot, "pkgs.mingw-w64-dirent", "pkgs.gcc-core", crtRoot, "pkgs.gcc46", gccCxxRoot]
    roots :: [Text]
    roots = builtBefore ++ [gcc10Root, "checks.hello-c", "checks.hello-cxx", "checks.stamps"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      map snd archives
        ++ ["gcc-" <> version, "hello-c.sh", "hello-cxx.sh", "stamps.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["gcc10-hello-c", "gcc10-hello-cxx", "gcc10-stamps"]]

-- | @pkgs\/windows@'s current MinGW-w64, read back as the build driver
-- reads it: what mingw-w64-headers-latest, mingw-w64-crt-latest and
-- @test\/data\/mingw-w64-latest.nix@'s checks add to the closure of gcc10,
-- which compiles the runtime.  The rung is full-source only if the one
-- leaf it adds is the release's archive and it reads no input source but
-- the stdenv's own files and what evaluation writes as text.  The headers
-- install from the archive's own directory, for msvcrt.dll.  The runtime
-- is compiled from the headers' archive, against the headers' output,
-- which its flags name as the sysroot; its configure takes the compiler
-- and archiver the environment names, and the stdenv's are tcc's, so its
-- @preConfigure@ unsets them, and @C_INCLUDE_PATH@, which GCC reads as
-- well; and its CFLAGS leave out the @-g@ configure would add.
testMingwW64LatestWindows :: IO [Bool]
testMingwW64LatestWindows = do
  putStrLn "pkgs/mingw-w64-latest"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "mingw-w64-latest.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          before <- sessionClosure (mapMaybe (`Map.lookup` rootOf) builtBefore)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, before, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, before, full) -> do
      let added = Map.elems (Map.difference full before)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          headers = derivationAt headersRoot
          crt = derivationAt crtRoot
          -- The output of a root's derivation, as a flag spells a store
          -- path, or a word no flag holds where the root is missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          wordsOf name = maybe [] (T.words . variableOf name)
          -- What preConfigure runs before it moves to the build directory.
          firstLine = maybe "" (T.takeWhile (/= '\n') . variableOf "preConfigure")
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetch is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "the one leaf it adds is MinGW-w64's release archive, fetched fixed-output" $
            assertEqual
              "leaves added"
              ([archive], True)
              (map nameOf addedLeaves, all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "it reads no input source but what evaluation writes as text and the stdenv's files" $
            assertEqual
              "input sources not written as text"
              ["config.site", "include", "setup.sh"]
              (sort (map spName (nub [path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]))),
          runTest "mingw-w64-headers-latest is configured in its own directory, for msvcrt, from the archive" $
            assertEqual
              "preConfigure, flags and src"
              ("cd mingw-w64-headers", ["--with-default-msvcrt=msvcrt"], [archive])
              ( maybe "" (variableOf "preConfigure") headers,
                wordsOf "configureFlags" headers,
                [nameOf drv | drv <- addedLeaves, any ((`elem` wordsOf "src" headers) . storePathToText defaultStoreDir . doPath) (drvOutputs drv)]
              ),
          runTest "mingw-w64-crt-latest is built from mingw-w64-headers-latest's archive by gcc10 and binutils, with tcc's variables unset" $
            assertEqual
              "src, buildInputs and preConfigure's first line"
              (wordsOf "src" headers, [outputOf gcc10Root, outputOf binutilsRoot], "unset CC AR C_INCLUDE_PATH", isJust headers)
              (wordsOf "src" crt, wordsOf "buildInputs" crt, firstLine crt, isJust crt),
          runTest "mingw-w64-crt-latest's flags name the target as the host, mingw-w64-headers-latest's output as the sysroot, msvcrt and the 32-bit runtime alone, and CFLAGS with no -g" $
            assertEqual
              "flags"
              [ "--host=" <> target,
                "--with-sysroot=" <> outputOf headersRoot,
                "--with-default-msvcrt=msvcrt",
                "--enable-lib32",
                "--disable-lib64",
                "--disable-dependency-tracking",
                "CFLAGS=-O2"
              ]
              (wordsOf "configureFlags" crt),
          runTest "mingw-w64-crt-latest builds and installs with NIX_BUILD_CORES jobs" $
            assertEqual
              "parallelism"
              ("1", "1")
              (maybe "" (variableOf "enableParallelBuilding") crt, maybe "" (variableOf "enableParallelInstalling") crt)
        ]
  where
    instantiates :: Text
    instantiates = "the current MinGW-w64's derivations instantiate, adding nine to the closure of gcc10"
    target :: Text
    target = "i686-w64-mingw32"
    version :: Text
    version = "14.0.0"
    archive :: Text
    archive = "mingw-w64-v" <> version <> ".tar.bz2"
    headersRoot :: Text
    headersRoot = "pkgs.mingw-w64-headers-latest"
    crtRoot :: Text
    crtRoot = "pkgs.mingw-w64-crt-latest"
    gcc10Root :: Text
    gcc10Root = "pkgs.gcc10"
    binutilsRoot :: Text
    binutilsRoot = "pkgs.binutils"
    builtBefore :: [Text]
    builtBefore = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets", binutilsRoot, gcc10Root]
    roots :: [Text]
    roots = builtBefore ++ [headersRoot, crtRoot, "checks.crt", "checks.hello"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      [archive, "mingw-w64-headers-" <> version, "mingw-w64-crt-" <> version, "crt.sh", "hello.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["mingw-w64-latest-crt", "mingw-w64-latest-hello"]]

-- | @pkgs\/windows@'s GCC 16 rung, read back as the build driver reads it:
-- what gcc-latest and @test\/data\/gcc-latest.nix@'s checks add to the
-- closure of the rungs before it, gcc10, which builds it, and the current
-- MinGW-w64, its target's headers and runtime.  The rung is full-source
-- only if the three leaves it adds are the archives of GCC, GMP and MPC,
-- MPFR's being gcc10's, and it reads no input source but the stdenv's own
-- files and what evaluation writes as text; the stdenv's @setup.sh@
-- unpacks GCC's (@src@) and @preConfigure@ the other three, into the
-- directories of GCC's tree its configure builds them from.  Its
-- configure is told by flags where MinGW-w64's headers and runtime, the
-- assembler and the linker are, and which compilers, archiver and linker
-- the build runs, and its install which strip, so each has to name the
-- output of the derivation that builds it, or the target's name binutils
-- and gcc10 install their programs under.  Every flag that sets a
-- compiler's options leaves out the @-g@ whose debugging information
-- would name the build directory, libgcc's own @-g@ is stripped after
-- the install, every link and strip is told to write no time stamp, and
-- the build leaves the configure arguments, which name store paths, out
-- of the compiler.
testGccLatestWindows :: IO [Bool]
testGccLatestWindows = do
  putStrLn "pkgs/gcc-latest"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "gcc-latest.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          before <- sessionClosure (mapMaybe (`Map.lookup` rootOf) builtBefore)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, before, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, before, full) -> do
      let added = Map.elems (Map.difference full before)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          gccLatest = derivationAt gccLatestRoot
          -- The output of a root's derivation, as a flag spells a store
          -- path, or a word no flag holds where the root is missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          outputNamed name = [storePathToText defaultStoreDir (doPath out) | drv <- Map.elems full, nameOf drv == name, out <- drvOutputs drv]
          wordsOf name = maybe [] (T.words . variableOf name)
          linesOf name = maybe [] (map T.strip . T.lines . variableOf name)
          flagsWith prefixes drv = [flag | flag <- wordsOf "configureFlags" drv, any (`T.isPrefixOf` flag) prefixes]
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetches is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "the three leaves it adds are the archives of GCC, GMP and MPC, fetched fixed-output" $
            assertEqual
              "leaves added"
              (sort [archive | (variable, archive) <- archives, variable /= "mpfrSrc"], True)
              (sort (map nameOf addedLeaves), all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "it reads no input source but what evaluation writes as text and the stdenv's files" $
            assertEqual
              "input sources not written as text"
              ["config.site", "include", "setup.sh"]
              (sort (map spName (nub [path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]))),
          runTest "gcc-latest names its four archives where setup.sh and preConfigure read them, with gcc10 and binutils as its build inputs and no patch" $
            assertEqual
              "the archives, buildInputs and patches"
              ( [outputNamed archive | (_, archive) <- archives],
                [outputOf gcc10Root, outputOf binutilsRoot],
                []
              )
              ( [wordsOf variable gccLatest | (variable, _) <- archives],
                wordsOf "buildInputs" gccLatest,
                wordsOf "patches" gccLatest
              ),
          runTest "gcc-latest's preConfigure moves GMP, MPFR and MPC to the directories GCC's configure builds them from" $
            assertEqual
              "preConfigure's mv lines"
              ["mv " <> library <> "-" <> libraryVersion <> " " <> library | (library, libraryVersion, _) <- libraries]
              (filter ("mv " `T.isPrefixOf`) (linesOf "preConfigure" gccLatest)),
          runTest "gcc-latest's flags name the target, the outputs of the current MinGW-w64's headers and runtime and of binutils, and no sysroot" $
            assertEqual
              "flags"
              [ "--target=" <> target,
                "--with-headers=" <> outputOf headersRoot <> "/include",
                "--with-libs=" <> outputOf crtRoot <> "/lib",
                "--with-as=" <> outputOf binutilsRoot <> "/bin/" <> target <> "-as.exe",
                "--with-ld=" <> outputOf binutilsRoot <> "/bin/" <> target <> "-ld.exe"
              ]
              (flagsWith ["--target=", "--with-headers", "--with-libs", "--with-sysroot", "--with-build-sysroot", "--with-native-system-header-dir", "--with-as=", "--with-ld="] gccLatest),
          runTest "gcc-latest builds with gcc10's drivers and binutils' archiver, linker and resource compiler, by the target's names, the resource compiler named in the environment and run with --use-temp-file" $
            assertEqual
              "tools, and WINDRES"
              (["CC=" <> target <> "-gcc", "CXX=" <> target <> "-g++", "AR=" <> target <> "-ar", "LD=" <> target <> "-ld"], target <> "-windres --use-temp-file")
              (flagsWith ["CC=", "CXX=", "AR=", "LD=", "STRIP=", "RANLIB=", "WINDRES="] gccLatest, maybe "" (variableOf "WINDRES") gccLatest),
          runTest "gcc-latest gives every link it makes --no-insert-timestamp, and LDFLAGS nothing else" $
            assertEqual
              "LDFLAGS"
              ["LDFLAGS=-Wl,--no-insert-timestamp"]
              (flagsWith ["LDFLAGS=", "LDFLAGS_FOR_BUILD="] gccLatest),
          runTest "gcc-latest's compiler options carry no -g, and it gives make no flags" $
            assertEqual
              "the options and makeFlags"
              (["CFLAGS=-O1", "CXXFLAGS=-O1", "CFLAGS_FOR_TARGET=-O2", "CXXFLAGS_FOR_TARGET=-O0"], [])
              (flagsWith ["CFLAGS=", "CXXFLAGS=", "CFLAGS_FOR_TARGET=", "CXXFLAGS_FOR_TARGET="] gccLatest, wordsOf "makeFlags" gccLatest),
          runTest "gcc-latest builds C and C++, static, with a build ID on every link, no default PIE and no registry lookup" $
            assertEqual
              "languages, libraries, links and registry"
              ["--enable-languages=c,c++", "--enable-linker-build-id", "--disable-shared", "--disable-win32-registry"]
              (flagsWith ["--enable-languages=", "--enable-linker-build-id", "--enable-default-pie", "--enable-shared", "--disable-shared", "--enable-win32-registry", "--disable-win32-registry"] gccLatest),
          runTest "gcc-latest unsets the stdenv's C_INCLUDE_PATH, and nothing else, before configure" $
            assertEqual
              "preConfigure's unset lines"
              ["unset C_INCLUDE_PATH"]
              (filter ("unset " `T.isPrefixOf`) (linesOf "preConfigure" gccLatest)),
          runTest "gcc-latest drops the configure arguments from the top-level Makefile, builds with NIX_BUILD_CORES jobs, installs with install-strip, whose strip keeps the zero time stamp ld writes, strips libgcc's debugging information, removes what ng.nix removes and libstdc++'s gdb script, and removes the directories that leaves empty" $
            assertEqual
              "phases and parallelism"
              ( [ "sed -e '/TOPLEVEL_CONFIGURE_ARGUMENTS=/d' -i Makefile",
                  "make ${enableParallelBuilding:+-j$NIX_BUILD_CORES}"
                ],
                [ "make ${enableParallelInstalling:+-j$NIX_BUILD_CORES} 'STRIP=" <> target <> "-strip -p' install-strip",
                  "libgccDir=$out/lib/gcc/" <> target <> "/" <> version,
                  target <> "-strip -p --strip-debug \"$libgccDir\"/*.a \"$libgccDir\"/*.o",
                  "rm -r \"$out/libexec/gcc/" <> target <> "/" <> version <> "/install-tools\" \"$libgccDir/install-tools\"",
                  "rm -rf \"$out/share/gcc-" <> version <> "/python\" \"$out/share/man\" \"$out/share/info\"",
                  "rm \"$out/" <> target <> "/lib/libstdc++.a-gdb.py\"",
                  "rmdir \"$out/share/gcc-" <> version <> "\" \"$out/share\""
                ],
                "1",
                "1"
              )
              ( linesOf "buildPhase" gccLatest,
                linesOf "installPhase" gccLatest,
                maybe "" (variableOf "enableParallelBuilding") gccLatest,
                maybe "" (variableOf "enableParallelInstalling") gccLatest
              )
        ]
  where
    instantiates :: Text
    instantiates = "the GCC 16 rung's derivations instantiate, adding thirteen to the closure of gcc10 and the current MinGW-w64"
    target :: Text
    target = "i686-w64-mingw32"
    version :: Text
    version = "16.2.0"
    -- GMP, MPFR and MPC, each with the release of it the rung builds in
    -- GCC's tree and the compression of its archive.
    libraries :: [(Text, Text, Text)]
    libraries = [("gmp", "6.3.0", "xz"), ("mpfr", "4.2.2", "xz"), ("mpc", "1.3.1", "gz")]
    -- The variable the rung names each archive in, with the archive's
    -- name.
    archives :: [(Text, Text)]
    archives =
      ("src", "gcc-" <> version <> ".tar.xz")
        : [(library <> "Src", library <> "-" <> libraryVersion <> ".tar." <> compression) | (library, libraryVersion, compression) <- libraries]
    gccLatestRoot :: Text
    gccLatestRoot = "pkgs.gcc-latest"
    gcc10Root :: Text
    gcc10Root = "pkgs.gcc10"
    crtRoot :: Text
    crtRoot = "pkgs.mingw-w64-crt-latest"
    headersRoot :: Text
    headersRoot = "pkgs.mingw-w64-headers-latest"
    binutilsRoot :: Text
    binutilsRoot = "pkgs.binutils"
    builtBefore :: [Text]
    builtBefore = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets", binutilsRoot, gcc10Root, headersRoot, crtRoot]
    roots :: [Text]
    roots = builtBefore ++ [gccLatestRoot, "checks.hello-c", "checks.hello-cxx", "checks.stamps"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      [archive | (variable, archive) <- archives, variable /= "mpfrSrc"]
        ++ ["gcc-" <> version, "hello-c.sh", "hello-cxx.sh", "stamps.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["gcc-latest-hello-c", "gcc-latest-hello-cxx", "gcc-latest-stamps"]]

-- | @pkgs\/windows@'s x86_64 binutils, read back as the build driver reads
-- it: what binutils-x86_64 and @test\/data\/binutils-x86_64.nix@'s checks
-- add to the closure of gcc-latest and binutils, which build it.  The
-- rung is full-source only if the one leaf it adds is the archive nixpkgs
-- fetches and it reads no input source but the stdenv's own files and
-- what evaluation writes as text.  Its configure is told the target the
-- x86_64 compilers are built for, so the tools install under the name
-- they look them up by; the build runs gcc-latest's compiler and
-- binutils' archiver and linker by the name of their target, since the
-- stdenv's CC, AR and LD are tcc's; its CFLAGS leave out the @-g@
-- configure would add, and every link is told to write no time stamp.
testBinutilsX8664Windows :: IO [Bool]
testBinutilsX8664Windows = do
  putStrLn "pkgs/binutils-x86_64"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "binutils-x86_64.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          before <- sessionClosure (mapMaybe (`Map.lookup` rootOf) builtBefore)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, before, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, before, full) -> do
      let added = Map.elems (Map.difference full before)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          binutils = derivationAt binutilsX8664Root
          -- The output of a root's derivation, as a flag spells a store
          -- path, or a word no flag holds where the root is missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          outputNamed name = [storePathToText defaultStoreDir (doPath out) | drv <- added, nameOf drv == name, out <- drvOutputs drv]
          wordsOf name = maybe [] (T.words . variableOf name)
          linesOf name = maybe [] (map T.strip . T.lines . variableOf name)
          flagsWith prefixes drv = [flag | flag <- wordsOf "configureFlags" drv, any (`T.isPrefixOf` flag) prefixes]
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetch is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "the one leaf it adds is nixpkgs' binutils archive, fetched fixed-output" $
            assertEqual
              "leaves added"
              ([archive], True)
              (map nameOf addedLeaves, all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "it reads no input source but what evaluation writes as text and the stdenv's files" $
            assertEqual
              "input sources not written as text"
              ["config.site", "include", "setup.sh"]
              (sort (map spName (nub [path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]))),
          runTest "binutils-x86_64 names its archive where setup.sh reads it, with gcc-latest and binutils as its build inputs and no patch" $
            assertEqual
              "src, buildInputs and patches"
              (outputNamed archive, [outputOf gccLatestRoot, outputOf binutilsRoot], [])
              (wordsOf "src" binutils, wordsOf "buildInputs" binutils, wordsOf "patches" binutils),
          runTest "binutils-x86_64 is configured for x86_64-w64-mingw32 with no sysroot, and builds with gcc-latest's driver and binutils' archiver and linker, by their target's name" $
            assertEqual
              "target and tools"
              ["--target=" <> target, "CC=" <> host <> "-gcc", "AR=" <> host <> "-ar", "LD=" <> host <> "-ld"]
              (flagsWith ["--target=", "--host=", "--with-sysroot", "CC=", "CXX=", "AR=", "LD=", "RANLIB=", "STRIP="] binutils),
          runTest "binutils-x86_64's CFLAGS carry no -g, and LDFLAGS gives every link --no-insert-timestamp and nothing else" $
            assertEqual
              "CFLAGS and LDFLAGS"
              ["CFLAGS=-O2", "LDFLAGS=-Wl,--no-insert-timestamp"]
              (flagsWith ["CFLAGS=", "CXXFLAGS=", "LDFLAGS="] binutils),
          runTest "binutils-x86_64 unsets the stdenv's C_INCLUDE_PATH, configures from a build directory beside the source, and builds with NIX_BUILD_CORES jobs and nixpkgs' MAKEINFO" $
            assertEqual
              "preConfigure, makeFlags and parallelism"
              ( [ "unset C_INCLUDE_PATH",
                  "mkdir ../build",
                  "cd ../build",
                  "configureScript=../binutils-with-gold-" <> version <> "/configure"
                ],
                ["MAKEINFO=true"],
                "1"
              )
              (linesOf "preConfigure" binutils, wordsOf "makeFlags" binutils, maybe "" (variableOf "enableParallelBuilding") binutils)
        ]
  where
    instantiates :: Text
    instantiates = "the x86_64 binutils derivations instantiate, adding eight to the closure of gcc-latest and binutils"
    version :: Text
    version = "2.46"
    archive :: Text
    archive = "binutils-with-gold-" <> version <> ".tar.bz2"
    target :: Text
    target = "x86_64-w64-mingw32"
    -- The target of the compiler and tools the build runs.
    host :: Text
    host = "i686-w64-mingw32"
    binutilsX8664Root :: Text
    binutilsX8664Root = "pkgs.binutils-x86_64"
    gccLatestRoot :: Text
    gccLatestRoot = "pkgs.gcc-latest"
    binutilsRoot :: Text
    binutilsRoot = "pkgs.binutils"
    builtBefore :: [Text]
    builtBefore = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets", binutilsRoot, gccLatestRoot]
    roots :: [Text]
    roots = builtBefore ++ [binutilsX8664Root, "checks.link", "checks.stamps"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      [archive, target <> "-binutils-" <> version, "link.sh", "stamps.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["binutils-x86_64-link", "binutils-x86_64-stamps"]]

-- | @pkgs\/windows@'s x86_64 GCC core, read back as the build driver reads
-- it: what gcc-core-x86_64 and @test\/data\/gcc-core-x86_64.nix@'s checks
-- add to the closure of gcc-latest, binutils-x86_64 and the current
-- MinGW-w64's headers, which build it.  It fetches nothing: its four
-- archives are gcc-latest's, which @setup.sh@ and @preConfigure@ unpack
-- from the variables that name them, so it adds no leaf, and it reads no
-- input source but the stdenv's own files and what evaluation writes as
-- text.  Its configure is told by flags where the headers, the assembler
-- and the linker are, and which compilers, archiver, linker and resource
-- compiler the build runs, so each has to name the output of the
-- derivation that builds it, or the target's name binutils and gcc-latest
-- install their programs under.  The compiler is C alone, with a static,
-- single-threaded libgcc, which is what compiling the runtime needs; no
-- compiler option carries @-g@, every link and strip is told to write no
-- time stamp, and the build leaves the configure arguments, which name
-- store paths, out of the compiler.
testGccCoreX8664Windows :: IO [Bool]
testGccCoreX8664Windows = do
  putStrLn "pkgs/gcc-core-x86_64"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "gcc-core-x86_64.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          before <- sessionClosure (mapMaybe (`Map.lookup` rootOf) builtBefore)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, before, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, before, full) -> do
      let added = Map.elems (Map.difference full before)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          gccCore = derivationAt gccCoreRoot
          gccLatest = derivationAt gccLatestRoot
          -- The output of a root's derivation, as a flag spells a store
          -- path, or a word no flag holds where the root is missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          wordsOf name = maybe [] (T.words . variableOf name)
          linesOf name = maybe [] (map T.strip . T.lines . variableOf name)
          flagsWith prefixes drv = [flag | flag <- wordsOf "configureFlags" drv, any (`T.isPrefixOf` flag) prefixes]
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetches is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "it adds no leaf, fetching nothing gcc-latest does not" $
            assertEqual "leaves added" [] (map nameOf addedLeaves),
          runTest "it reads no input source but what evaluation writes as text and the stdenv's files" $
            assertEqual
              "input sources not written as text"
              ["config.site", "include", "setup.sh"]
              (sort (map spName (nub [path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]))),
          runTest "gcc-core-x86_64 names gcc-latest's four archives where setup.sh and preConfigure read them, with gcc-latest, binutils and binutils-x86_64 as its build inputs and no patch" $
            assertEqual
              "the archives, buildInputs and patches"
              ( [wordsOf variable gccLatest | variable <- archiveVariables],
                [outputOf gccLatestRoot, outputOf binutilsRoot, outputOf binutilsX8664Root],
                [],
                True
              )
              ( [wordsOf variable gccCore | variable <- archiveVariables],
                wordsOf "buildInputs" gccCore,
                wordsOf "patches" gccCore,
                isJust gccLatest
              ),
          runTest "gcc-core-x86_64's preConfigure moves GMP, MPFR and MPC to the directories GCC's configure builds them from, and unsets the stdenv's C_INCLUDE_PATH" $
            assertEqual
              "preConfigure's mv and unset lines"
              (["mv gmp-6.3.0 gmp", "mv mpfr-4.2.2 mpfr", "mv mpc-1.3.1 mpc"], ["unset C_INCLUDE_PATH"])
              (filter ("mv " `T.isPrefixOf`) (linesOf "preConfigure" gccCore), filter ("unset " `T.isPrefixOf`) (linesOf "preConfigure" gccCore)),
          runTest "gcc-core-x86_64's flags name the target, the outputs of the current MinGW-w64's headers and of binutils-x86_64, and no sysroot" $
            assertEqual
              "flags"
              [ "--target=" <> target,
                "--with-headers=" <> outputOf headersRoot <> "/include",
                "--with-as=" <> outputOf binutilsX8664Root <> "/bin/" <> target <> "-as.exe",
                "--with-ld=" <> outputOf binutilsX8664Root <> "/bin/" <> target <> "-ld.exe"
              ]
              (flagsWith ["--target=", "--with-headers", "--with-libs", "--with-sysroot", "--with-build-sysroot", "--with-native-system-header-dir", "--with-as=", "--with-ld="] gccCore),
          runTest "gcc-core-x86_64 builds with gcc-latest's drivers and binutils' archiver, linker and resource compiler, by their target's names, the resource compiler named in the environment and run with --use-temp-file" $
            assertEqual
              "tools, and WINDRES"
              (["CC=" <> host <> "-gcc", "CXX=" <> host <> "-g++", "AR=" <> host <> "-ar", "LD=" <> host <> "-ld"], host <> "-windres --use-temp-file")
              (flagsWith ["CC=", "CXX=", "AR=", "LD=", "STRIP=", "RANLIB=", "WINDRES="] gccCore, maybe "" (variableOf "WINDRES") gccCore),
          runTest "gcc-core-x86_64 gives every link it makes --no-insert-timestamp, and LDFLAGS nothing else" $
            assertEqual
              "LDFLAGS"
              ["LDFLAGS=-Wl,--no-insert-timestamp"]
              (flagsWith ["LDFLAGS=", "LDFLAGS_FOR_BUILD=", "LDFLAGS_FOR_TARGET="] gccCore),
          runTest "gcc-core-x86_64's compiler options carry no -g, and it gives make no flags" $
            assertEqual
              "the options and makeFlags"
              (["CFLAGS=-O2", "CXXFLAGS=-O2", "CFLAGS_FOR_TARGET=-O2"], [])
              (flagsWith ["CFLAGS=", "CXXFLAGS=", "CFLAGS_FOR_TARGET=", "CXXFLAGS_FOR_TARGET="] gccCore, wordsOf "makeFlags" gccCore),
          runTest "gcc-core-x86_64 builds C alone, static and single-threaded, with no registry lookup" $
            assertEqual
              "languages, libraries, threads and registry"
              ["--enable-languages=c", "--disable-shared", "--disable-threads", "--disable-win32-registry"]
              (flagsWith ["--enable-languages=", "--enable-shared", "--disable-shared", "--enable-threads", "--disable-threads", "--enable-win32-registry", "--disable-win32-registry"] gccCore),
          runTest "gcc-core-x86_64 drops the configure arguments from the top-level Makefile, builds the compiler and libgcc with NIX_BUILD_CORES jobs, installs them stripped of debugging information and time stamps, and removes what gcc-latest's install removes and the directory that leaves empty" $
            assertEqual
              "phases and parallelism"
              ( [ "sed -e '/TOPLEVEL_CONFIGURE_ARGUMENTS=/d' -i Makefile",
                  "make ${enableParallelBuilding:+-j$NIX_BUILD_CORES} all-gcc all-target-libgcc"
                ],
                [ "make ${enableParallelInstalling:+-j$NIX_BUILD_CORES} 'STRIP=" <> host <> "-strip -p' install-strip-gcc install-strip-target-libgcc",
                  "libgccDir=$out/lib/gcc/" <> target <> "/" <> version,
                  target <> "-strip -p --strip-debug \"$libgccDir\"/*.a \"$libgccDir\"/*.o",
                  "rm -r \"$out/libexec/gcc/" <> target <> "/" <> version <> "/install-tools\" \"$libgccDir/install-tools\"",
                  "rm -r \"$out/share/man\" \"$out/share/info\"",
                  "rmdir \"$out/share\""
                ],
                "1",
                "1"
              )
              ( linesOf "buildPhase" gccCore,
                linesOf "installPhase" gccCore,
                maybe "" (variableOf "enableParallelBuilding") gccCore,
                maybe "" (variableOf "enableParallelInstalling") gccCore
              )
        ]
  where
    instantiates :: Text
    instantiates = "the x86_64 GCC core's derivations instantiate, adding seven to the closure of gcc-latest, binutils-x86_64 and the current MinGW-w64's headers"
    target :: Text
    target = "x86_64-w64-mingw32"
    -- The target of the compiler and tools the build runs.
    host :: Text
    host = "i686-w64-mingw32"
    version :: Text
    version = "16.2.0"
    -- The variables that name GCC's archive and the three it builds in its
    -- tree.
    archiveVariables :: [Text]
    archiveVariables = ["src", "gmpSrc", "mpfrSrc", "mpcSrc"]
    gccCoreRoot :: Text
    gccCoreRoot = "pkgs.gcc-core-x86_64"
    gccLatestRoot :: Text
    gccLatestRoot = "pkgs.gcc-latest"
    headersRoot :: Text
    headersRoot = "pkgs.mingw-w64-headers-latest"
    binutilsRoot :: Text
    binutilsRoot = "pkgs.binutils"
    binutilsX8664Root :: Text
    binutilsX8664Root = "pkgs.binutils-x86_64"
    builtBefore :: [Text]
    builtBefore = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets", binutilsRoot, gccLatestRoot, headersRoot, binutilsX8664Root]
    roots :: [Text]
    roots = builtBefore ++ [gccCoreRoot, "checks.link", "checks.stamps"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      [target <> "-gcc-core-" <> version, "link.sh", "stamps.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["gcc-core-x86_64-link", "gcc-core-x86_64-stamps"]]

-- | @pkgs\/windows@'s x86_64 MinGW-w64 runtime, read back as the build
-- driver reads it: what mingw-w64-crt-x86_64 and
-- @test\/data\/mingw-w64-x86_64.nix@'s checks add to the closure of
-- gcc-core-x86_64, which compiles it.  It fetches nothing: the runtime is
-- compiled from mingw-w64-headers-latest's archive, so it adds no leaf,
-- and it reads no input source but the stdenv's own files and what
-- evaluation writes as text.  Its configure takes the compiler and
-- archiver the environment names, and the stdenv's are tcc's, so its
-- @preConfigure@ unsets them, and @C_INCLUDE_PATH@, which GCC reads as
-- well; its flags name x86_64 as the host, the headers' output as the
-- sysroot, msvcrt and the 64-bit runtime alone, and CFLAGS with no @-g@.
testMingwW64CrtX8664Windows :: IO [Bool]
testMingwW64CrtX8664Windows = do
  putStrLn "pkgs/mingw-w64-crt-x86_64"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "mingw-w64-x86_64.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          before <- sessionClosure (mapMaybe (`Map.lookup` rootOf) builtBefore)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, before, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, before, full) -> do
      let added = Map.elems (Map.difference full before)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          headers = derivationAt headersRoot
          crt = derivationAt crtRoot
          -- The output of a root's derivation, as a flag spells a store
          -- path, or a word no flag holds where the root is missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          wordsOf name = maybe [] (T.words . variableOf name)
          -- What preConfigure runs before it moves to the build directory.
          firstLine = maybe "" (T.takeWhile (/= '\n') . variableOf "preConfigure")
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetches is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "it adds no leaf, fetching nothing mingw-w64-headers-latest does not" $
            assertEqual "leaves added" [] (map nameOf addedLeaves),
          runTest "it reads no input source but what evaluation writes as text and the stdenv's files" $
            assertEqual
              "input sources not written as text"
              ["config.site", "include", "setup.sh"]
              (sort (map spName (nub [path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]))),
          runTest "mingw-w64-crt-x86_64 is built from mingw-w64-headers-latest's archive by gcc-core-x86_64 and binutils-x86_64, with tcc's variables unset" $
            assertEqual
              "src, buildInputs and preConfigure's first line"
              (wordsOf "src" headers, [outputOf gccCoreRoot, outputOf binutilsX8664Root], "unset CC AR C_INCLUDE_PATH", isJust headers)
              (wordsOf "src" crt, wordsOf "buildInputs" crt, firstLine crt, isJust crt),
          runTest "mingw-w64-crt-x86_64's flags name x86_64 as the host, mingw-w64-headers-latest's output as the sysroot, msvcrt and the 64-bit runtime alone, and CFLAGS with no -g" $
            assertEqual
              "flags"
              [ "--host=" <> target,
                "--with-sysroot=" <> outputOf headersRoot,
                "--with-default-msvcrt=msvcrt",
                "--disable-lib32",
                "--enable-lib64",
                "--disable-dependency-tracking",
                "CFLAGS=-O2"
              ]
              (wordsOf "configureFlags" crt),
          runTest "mingw-w64-crt-x86_64 builds and installs with NIX_BUILD_CORES jobs" $
            assertEqual
              "parallelism"
              ("1", "1")
              (maybe "" (variableOf "enableParallelBuilding") crt, maybe "" (variableOf "enableParallelInstalling") crt)
        ]
  where
    instantiates :: Text
    instantiates = "the x86_64 runtime's derivations instantiate, adding seven to the closure of gcc-core-x86_64"
    target :: Text
    target = "x86_64-w64-mingw32"
    version :: Text
    version = "14.0.0"
    headersRoot :: Text
    headersRoot = "pkgs.mingw-w64-headers-latest"
    crtRoot :: Text
    crtRoot = "pkgs.mingw-w64-crt-x86_64"
    gccCoreRoot :: Text
    gccCoreRoot = "pkgs.gcc-core-x86_64"
    binutilsX8664Root :: Text
    binutilsX8664Root = "pkgs.binutils-x86_64"
    builtBefore :: [Text]
    builtBefore = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets", headersRoot, binutilsX8664Root, gccCoreRoot]
    roots :: [Text]
    roots = builtBefore ++ [crtRoot, "checks.crt", "checks.hello"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      ["mingw-w64-crt-" <> target <> "-" <> version, "crt.sh", "hello.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["mingw-w64-x86_64-crt", "mingw-w64-x86_64-hello"]]

-- | @pkgs\/windows@'s x86_64 GCC, read back as the build driver reads it:
-- what gcc-x86_64 and @test\/data\/gcc-x86_64.nix@'s checks add to the
-- closure of gcc-latest, binutils-x86_64 and the x86_64 MinGW-w64
-- runtime, which build it.  It fetches nothing: its four archives are
-- gcc-latest's, so it adds no leaf, and it reads no input source but the
-- stdenv's own files and what evaluation writes as text.  Its configure
-- is told by flags where its target's headers and runtime, the assembler
-- and the linker are, and which compilers, archiver, linker and resource
-- compiler the build runs, so each has to name the output of the
-- derivation that builds it, or the target's name binutils and gcc-latest
-- install their programs under.  It builds C and C++ with static
-- libraries and the win32 thread model; no compiler option carries @-g@,
-- libgcc's own @-g@ is stripped after the install, every link and strip
-- is told to write no time stamp, and the build leaves the configure
-- arguments, which name store paths, out of the compiler.
testGccX8664Windows :: IO [Bool]
testGccX8664Windows = do
  putStrLn "pkgs/gcc-x86_64"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "gcc-x86_64.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          before <- sessionClosure (mapMaybe (`Map.lookup` rootOf) builtBefore)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, before, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, before, full) -> do
      let added = Map.elems (Map.difference full before)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          gcc = derivationAt gccRoot
          gccLatest = derivationAt gccLatestRoot
          -- The output of a root's derivation, as a flag spells a store
          -- path, or a word no flag holds where the root is missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          wordsOf name = maybe [] (T.words . variableOf name)
          linesOf name = maybe [] (map T.strip . T.lines . variableOf name)
          flagsWith prefixes drv = [flag | flag <- wordsOf "configureFlags" drv, any (`T.isPrefixOf` flag) prefixes]
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetches is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "it adds no leaf, fetching nothing gcc-latest does not" $
            assertEqual "leaves added" [] (map nameOf addedLeaves),
          runTest "it reads no input source but what evaluation writes as text and the stdenv's files" $
            assertEqual
              "input sources not written as text"
              ["config.site", "include", "setup.sh"]
              (sort (map spName (nub [path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]))),
          runTest "gcc-x86_64 names gcc-latest's four archives where setup.sh and preConfigure read them, with gcc-latest, binutils and binutils-x86_64 as its build inputs and no patch" $
            assertEqual
              "the archives, buildInputs and patches"
              ( [wordsOf variable gccLatest | variable <- archiveVariables],
                [outputOf gccLatestRoot, outputOf binutilsRoot, outputOf binutilsX8664Root],
                [],
                True
              )
              ( [wordsOf variable gcc | variable <- archiveVariables],
                wordsOf "buildInputs" gcc,
                wordsOf "patches" gcc,
                isJust gccLatest
              ),
          runTest "gcc-x86_64's preConfigure moves GMP, MPFR and MPC to the directories GCC's configure builds them from, and unsets the stdenv's C_INCLUDE_PATH" $
            assertEqual
              "preConfigure's mv and unset lines"
              (["mv gmp-6.3.0 gmp", "mv mpfr-4.2.2 mpfr", "mv mpc-1.3.1 mpc"], ["unset C_INCLUDE_PATH"])
              (filter ("mv " `T.isPrefixOf`) (linesOf "preConfigure" gcc), filter ("unset " `T.isPrefixOf`) (linesOf "preConfigure" gcc)),
          runTest "gcc-x86_64's flags name the target, the outputs of the current MinGW-w64's headers, of the x86_64 runtime and of binutils-x86_64, and no sysroot" $
            assertEqual
              "flags"
              [ "--target=" <> target,
                "--with-headers=" <> outputOf headersRoot <> "/include",
                "--with-libs=" <> outputOf crtRoot <> "/lib",
                "--with-as=" <> outputOf binutilsX8664Root <> "/bin/" <> target <> "-as.exe",
                "--with-ld=" <> outputOf binutilsX8664Root <> "/bin/" <> target <> "-ld.exe"
              ]
              (flagsWith ["--target=", "--with-headers", "--with-libs", "--with-sysroot", "--with-build-sysroot", "--with-native-system-header-dir", "--with-as=", "--with-ld="] gcc),
          runTest "gcc-x86_64 builds with gcc-latest's drivers and binutils' archiver, linker and resource compiler, by their target's names, the resource compiler named in the environment and run with --use-temp-file" $
            assertEqual
              "tools, and WINDRES"
              (["CC=" <> host <> "-gcc", "CXX=" <> host <> "-g++", "AR=" <> host <> "-ar", "LD=" <> host <> "-ld"], host <> "-windres --use-temp-file")
              (flagsWith ["CC=", "CXX=", "AR=", "LD=", "STRIP=", "RANLIB=", "WINDRES="] gcc, maybe "" (variableOf "WINDRES") gcc),
          runTest "gcc-x86_64 gives every link it makes --no-insert-timestamp, and LDFLAGS nothing else" $
            assertEqual
              "LDFLAGS"
              ["LDFLAGS=-Wl,--no-insert-timestamp"]
              (flagsWith ["LDFLAGS=", "LDFLAGS_FOR_BUILD=", "LDFLAGS_FOR_TARGET="] gcc),
          runTest "gcc-x86_64's compiler options carry no -g, and it gives make no flags" $
            assertEqual
              "the options and makeFlags"
              (["CFLAGS=-O2", "CXXFLAGS=-O2", "CFLAGS_FOR_TARGET=-O2", "CXXFLAGS_FOR_TARGET=-O2"], [])
              (flagsWith ["CFLAGS=", "CXXFLAGS=", "CFLAGS_FOR_TARGET=", "CXXFLAGS_FOR_TARGET="] gcc, wordsOf "makeFlags" gcc),
          runTest "gcc-x86_64 builds C and C++, static, with the win32 thread model, no LTO and no registry lookup" $
            assertEqual
              "languages, libraries, threads, LTO and registry"
              ["--enable-languages=c,c++", "--enable-threads=win32", "--disable-lto", "--disable-shared", "--disable-win32-registry"]
              (flagsWith ["--enable-languages=", "--enable-shared", "--disable-shared", "--enable-threads", "--disable-threads", "--enable-lto", "--disable-lto", "--enable-win32-registry", "--disable-win32-registry"] gcc),
          runTest "gcc-x86_64 drops the configure arguments from the top-level Makefile, builds with NIX_BUILD_CORES jobs, installs with install-strip, whose strip keeps the zero time stamp ld writes, strips libgcc's debugging information with the target's strip, and removes what gcc-latest's install removes" $
            assertEqual
              "phases and parallelism"
              ( [ "sed -e '/TOPLEVEL_CONFIGURE_ARGUMENTS=/d' -i Makefile",
                  "make ${enableParallelBuilding:+-j$NIX_BUILD_CORES}"
                ],
                [ "make ${enableParallelInstalling:+-j$NIX_BUILD_CORES} 'STRIP=" <> host <> "-strip -p' install-strip",
                  "libgccDir=$out/lib/gcc/" <> target <> "/" <> version,
                  target <> "-strip -p --strip-debug \"$libgccDir\"/*.a \"$libgccDir\"/*.o",
                  "rm -r \"$out/libexec/gcc/" <> target <> "/" <> version <> "/install-tools\" \"$libgccDir/install-tools\"",
                  "rm -rf \"$out/share/gcc-" <> version <> "/python\" \"$out/share/man\" \"$out/share/info\"",
                  "rm \"$out/" <> target <> "/lib/libstdc++.a-gdb.py\"",
                  "rmdir \"$out/share/gcc-" <> version <> "\" \"$out/share\""
                ],
                "1",
                "1"
              )
              ( linesOf "buildPhase" gcc,
                linesOf "installPhase" gcc,
                maybe "" (variableOf "enableParallelBuilding") gcc,
                maybe "" (variableOf "enableParallelInstalling") gcc
              )
        ]
  where
    instantiates :: Text
    instantiates = "the x86_64 GCC's derivations instantiate, adding ten to the closure of gcc-latest, binutils-x86_64 and the x86_64 runtime"
    target :: Text
    target = "x86_64-w64-mingw32"
    -- The target of the compiler and tools the build runs.
    host :: Text
    host = "i686-w64-mingw32"
    version :: Text
    version = "16.2.0"
    -- The variables that name GCC's archive and the three it builds in its
    -- tree.
    archiveVariables :: [Text]
    archiveVariables = ["src", "gmpSrc", "mpfrSrc", "mpcSrc"]
    gccRoot :: Text
    gccRoot = "pkgs.gcc-x86_64"
    gccLatestRoot :: Text
    gccLatestRoot = "pkgs.gcc-latest"
    headersRoot :: Text
    headersRoot = "pkgs.mingw-w64-headers-latest"
    crtRoot :: Text
    crtRoot = "pkgs.mingw-w64-crt-x86_64"
    binutilsRoot :: Text
    binutilsRoot = "pkgs.binutils"
    binutilsX8664Root :: Text
    binutilsX8664Root = "pkgs.binutils-x86_64"
    builtBefore :: [Text]
    builtBefore = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets", binutilsRoot, gccLatestRoot, headersRoot, binutilsX8664Root, crtRoot]
    roots :: [Text]
    roots = builtBefore ++ [gccRoot, "checks.hello-c", "checks.hello-cxx", "checks.stamps"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      [target <> "-gcc-" <> version, "hello-c.sh", "hello-cxx.sh", "stamps.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["gcc-x86_64-hello-c", "gcc-x86_64-hello-cxx", "gcc-x86_64-stamps"]]

-- | @pkgs\/windows@'s native x86_64 binutils, read back as the build driver
-- reads it: what binutils-native-x86_64 and
-- @test\/data\/binutils-native-x86_64.nix@'s checks add to the closure of
-- gcc-latest, gcc-x86_64 and binutils-x86_64, which build it.  It fetches
-- nothing: its archive is binutils-x86_64's, so it adds no leaf, and it
-- reads no input source but the stdenv's own files and what evaluation
-- writes as text.  Its configure is told x86_64-w64-mingw32 as the host and
-- the target, so the tools install under their own names; the build runs
-- gcc-x86_64's compiler and binutils-x86_64's archiver and linker by the
-- name of their target, since the stdenv's CC, AR and LD are tcc's, and
-- gcc-latest's compiler for the build machine; and its other flags are
-- binutils-x86_64's, so its CFLAGS leave out @-g@ and every link is told to
-- write no time stamp.
testBinutilsNativeX8664Windows :: IO [Bool]
testBinutilsNativeX8664Windows = do
  putStrLn "pkgs/binutils-native-x86_64"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "binutils-native-x86_64.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          before <- sessionClosure (mapMaybe (`Map.lookup` rootOf) builtBefore)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, before, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, before, full) -> do
      let added = Map.elems (Map.difference full before)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          binutilsNative = derivationAt binutilsNativeRoot
          binutilsCross = derivationAt binutilsX8664Root
          -- The output of a root's derivation, as a flag spells a store
          -- path, or a word no flag holds where the root is missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          wordsOf name = maybe [] (T.words . variableOf name)
          linesOf name = maybe [] (map T.strip . T.lines . variableOf name)
          flagsWith prefixes drv = [flag | flag <- wordsOf "configureFlags" drv, any (`T.isPrefixOf` flag) prefixes]
          sharedFlags drv = [flag | flag <- wordsOf "configureFlags" drv, not (any (`T.isPrefixOf` flag) hostAndToolPrefixes)]
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetches is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "it adds no leaf, fetching nothing binutils-x86_64 does not" $
            assertEqual "leaves added" [] (map nameOf addedLeaves),
          runTest "it reads no input source but what evaluation writes as text and the stdenv's files" $
            assertEqual
              "input sources not written as text"
              ["config.site", "include", "setup.sh"]
              (sort (map spName (nub [path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]))),
          runTest "binutils-native-x86_64 builds binutils-x86_64's archive, with gcc-latest, gcc-x86_64 and binutils-x86_64 as its build inputs and no patch" $
            assertEqual
              "src, buildInputs and patches"
              (wordsOf "src" binutilsCross, [outputOf gccLatestRoot, outputOf gccX8664Root, outputOf binutilsX8664Root], [], True)
              (wordsOf "src" binutilsNative, wordsOf "buildInputs" binutilsNative, wordsOf "patches" binutilsNative, isJust binutilsCross),
          runTest "binutils-native-x86_64 is configured for x86_64-w64-mingw32 as its host and target with no sysroot, and builds with gcc-x86_64's driver and binutils-x86_64's archiver and linker by their target's name, and gcc-latest's driver for the build machine" $
            assertEqual
              "host, target and tools"
              [ "--host=" <> target,
                "--target=" <> target,
                "CC=" <> target <> "-gcc",
                "AR=" <> target <> "-ar",
                "LD=" <> target <> "-ld",
                "CC_FOR_BUILD=" <> buildTarget <> "-gcc"
              ]
              (flagsWith ["--target=", "--host=", "--with-sysroot", "--with-build-sysroot", "CC=", "CXX=", "AR=", "LD=", "RANLIB=", "STRIP=", "CC_FOR_BUILD=", "CXX_FOR_BUILD=", "AR_FOR_BUILD=", "RANLIB_FOR_BUILD="] binutilsNative),
          runTest "binutils-native-x86_64's other flags are binutils-x86_64's, so its CFLAGS carry no -g and LDFLAGS gives every link --no-insert-timestamp and nothing else" $
            assertEqual
              "the other flags, CFLAGS and LDFLAGS"
              (sharedFlags binutilsCross, ["CFLAGS=-O2", "LDFLAGS=-Wl,--no-insert-timestamp"])
              (sharedFlags binutilsNative, flagsWith ["CFLAGS=", "CXXFLAGS=", "LDFLAGS="] binutilsNative),
          runTest "binutils-native-x86_64 unsets the stdenv's C_INCLUDE_PATH, configures from a build directory beside the source, and builds with NIX_BUILD_CORES jobs and nixpkgs' MAKEINFO" $
            assertEqual
              "preConfigure, makeFlags and parallelism"
              ( [ "unset C_INCLUDE_PATH",
                  "mkdir ../build",
                  "cd ../build",
                  "configureScript=../binutils-with-gold-" <> version <> "/configure"
                ],
                ["MAKEINFO=true"],
                "1"
              )
              (linesOf "preConfigure" binutilsNative, wordsOf "makeFlags" binutilsNative, maybe "" (variableOf "enableParallelBuilding") binutilsNative)
        ]
  where
    instantiates :: Text
    instantiates = "the native x86_64 binutils derivations instantiate, adding seven to the closure of gcc-latest, gcc-x86_64 and binutils-x86_64"
    version :: Text
    version = "2.46"
    target :: Text
    target = "x86_64-w64-mingw32"
    -- The target of gcc-latest, the build machine's compiler.
    buildTarget :: Text
    buildTarget = "i686-w64-mingw32"
    -- What starts the flags that name the host or a tool the build runs,
    -- the flags in which the native and the cross binutils differ.
    hostAndToolPrefixes :: [Text]
    hostAndToolPrefixes = ["--host=", "CC=", "AR=", "LD=", "CC_FOR_BUILD="]
    binutilsNativeRoot :: Text
    binutilsNativeRoot = "pkgs.binutils-native-x86_64"
    binutilsX8664Root :: Text
    binutilsX8664Root = "pkgs.binutils-x86_64"
    gccLatestRoot :: Text
    gccLatestRoot = "pkgs.gcc-latest"
    gccX8664Root :: Text
    gccX8664Root = "pkgs.gcc-x86_64"
    builtBefore :: [Text]
    builtBefore = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets", gccLatestRoot, binutilsX8664Root, gccX8664Root]
    roots :: [Text]
    roots = builtBefore ++ [binutilsNativeRoot, "checks.link", "checks.stamps"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      ["binutils-" <> version, "link.sh", "stamps.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["binutils-native-x86_64-link", "binutils-native-x86_64-stamps"]]

-- | @pkgs\/windows@'s native x86_64 GCC, read back as the build driver
-- reads it: what gcc-native-x86_64 and @test\/data\/gcc-native-x86_64.nix@'s
-- checks add to the closure of gcc-x86_64 and binutils-native-x86_64, which
-- build it and assemble and link for it.  It fetches nothing: its four
-- archives are gcc-latest's, so it adds no leaf, and it reads no input
-- source but the stdenv's own files, what evaluation writes as text, and
-- its patch, which takes @\/usr\/local\/include@ out of its search.
-- Its configure is told x86_64-w64-mingw32 as the host and the target,
-- where its target's headers are at build time, since a compiler whose
-- host is its target takes no @--with-headers@ or @--with-libs@, and which
-- assembler and linker it runs, so each has to name the output of the
-- derivation that builds it; the build runs gcc-x86_64's compilers and
-- binutils-x86_64's tools for the host by the name of their target, and
-- gcc-latest's and binutils' for the build machine by theirs.  It builds C
-- and C++ with static libraries and the win32 thread model, its other
-- flags are gcc-x86_64's, and its install copies the target's headers and
-- runtime where the installed driver finds them.
testGccNativeX8664Windows :: IO [Bool]
testGccNativeX8664Windows = do
  putStrLn "pkgs/gcc-native-x86_64"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checks = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> "gcc-native-x86_64.nix")
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checks,
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          before <- sessionClosure (mapMaybe (`Map.lookup` rootOf) builtBefore)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, before, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  patchLines <- BS8.lines <$> BS.readFile (cwd </> "pkgs" </> "windows" </> "by-name" </> "gc" </> "gcc-native-x86_64" </> T.unpack patch)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, before, full) -> do
      let added = Map.elems (Map.difference full before)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          -- A unified diff's new file names, and the lines it adds and
          -- removes.
          patchFiles = [rest | line <- patchLines, Just rest <- [BS.stripPrefix "+++ " line]]
          patchAdded = [rest | line <- patchLines, Just rest <- [BS.stripPrefix "+" line], not ("++ " `BS.isPrefixOf` rest)]
          patchRemoved = [rest | line <- patchLines, Just rest <- [BS.stripPrefix "-" line], not ("-- " `BS.isPrefixOf` rest)]
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          gccNative = derivationAt gccNativeRoot
          gccCross = derivationAt gccX8664Root
          gccLatest = derivationAt gccLatestRoot
          -- The output of a root's derivation, as a flag spells a store
          -- path, or a word no flag holds where the root is missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          wordsOf name = maybe [] (T.words . variableOf name)
          linesOf name = maybe [] (map T.strip . T.lines . variableOf name)
          flagsWith prefixes drv = [flag | flag <- wordsOf "configureFlags" drv, any (`T.isPrefixOf` flag) prefixes]
          sharedFlags drv = [flag | flag <- wordsOf "configureFlags" drv, not (any (`T.isPrefixOf` flag) hostAndToolPrefixes)]
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetches is i686-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= I686_Windows] of
              [] -> Pass
              named -> Fail ("not i686-windows: " <> T.intercalate ", " named),
          runTest "it adds no leaf, fetching nothing gcc-latest does not" $
            assertEqual "leaves added" [] (map nameOf addedLeaves),
          runTest "it reads no input source but what evaluation writes as text, the stdenv's files and its patch" $
            assertEqual
              "input sources not written as text"
              (sort ["config.site", "include", "setup.sh", patch])
              (sort (map spName (nub [path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]))),
          runTest "gcc-native-x86_64 names gcc-latest's four archives where setup.sh and preConfigure read them, with gcc-latest, binutils, gcc-x86_64 and binutils-x86_64 as its build inputs and its patch" $
            assertEqual
              "the archives, buildInputs and patches"
              ( [wordsOf variable gccLatest | variable <- archiveVariables],
                [outputOf gccLatestRoot, outputOf binutilsRoot, outputOf gccX8664Root, outputOf binutilsX8664Root],
                [storePathToText defaultStoreDir path | drv <- maybeToList gccNative, path <- drvInputSrcs drv, spName path == patch],
                True
              )
              ( [wordsOf variable gccNative | variable <- archiveVariables],
                wordsOf "buildInputs" gccNative,
                wordsOf "patches" gccNative,
                isJust gccLatest
              ),
          runTest "gcc-native-x86_64's preConfigure moves GMP, MPFR and MPC to the directories GCC's configure builds them from, and unsets the stdenv's C_INCLUDE_PATH" $
            assertEqual
              "preConfigure's mv and unset lines"
              (["mv gmp-6.3.0 gmp", "mv mpfr-4.2.2 mpfr", "mv mpc-1.3.1 mpc"], ["unset C_INCLUDE_PATH"])
              (filter ("mv " `T.isPrefixOf`) (linesOf "preConfigure" gccNative), filter ("unset " `T.isPrefixOf`) (linesOf "preConfigure" gccNative)),
          runTest "gcc-native-x86_64's flags name x86_64-w64-mingw32 as its host and target, the current MinGW-w64's headers' output as the build sysroot with /include as their directory, binutils-native-x86_64's assembler and linker, and no sysroot and no headers or runtime to copy" $
            assertEqual
              "flags"
              [ "--host=" <> target,
                "--target=" <> target,
                "--with-build-sysroot=" <> outputOf headersRoot,
                "--with-native-system-header-dir=/include",
                "--with-as=" <> outputOf binutilsNativeRoot <> "/bin/as.exe",
                "--with-ld=" <> outputOf binutilsNativeRoot <> "/bin/ld.exe"
              ]
              (flagsWith ["--host=", "--target=", "--with-headers", "--with-libs", "--with-sysroot", "--with-build-sysroot", "--with-native-system-header-dir", "--with-gxx-include-dir", "--with-as=", "--with-ld="] gccNative),
          runTest "gcc-native-x86_64 builds the host's programs with gcc-x86_64's drivers and binutils-x86_64's archiver, linker and resource compiler, and the build machine's with gcc-latest's drivers and binutils' archiver and ranlib, each by its target's name, the resource compiler named in the environment and run with --use-temp-file" $
            assertEqual
              "tools, and WINDRES"
              ( [ "CC=" <> target <> "-gcc",
                  "CXX=" <> target <> "-g++",
                  "AR=" <> target <> "-ar",
                  "LD=" <> target <> "-ld",
                  "CC_FOR_BUILD=" <> buildTarget <> "-gcc",
                  "CXX_FOR_BUILD=" <> buildTarget <> "-g++",
                  "AR_FOR_BUILD=" <> buildTarget <> "-ar",
                  "RANLIB_FOR_BUILD=" <> buildTarget <> "-ranlib"
                ],
                target <> "-windres --use-temp-file"
              )
              ( flagsWith ["CC=", "CXX=", "AR=", "LD=", "STRIP=", "RANLIB=", "WINDRES=", "CC_FOR_BUILD=", "CXX_FOR_BUILD=", "AR_FOR_BUILD=", "RANLIB_FOR_BUILD=", "LD_FOR_BUILD=", "NM_FOR_BUILD="] gccNative,
                maybe "" (variableOf "WINDRES") gccNative
              ),
          runTest "gcc-native-x86_64 gives every link it makes --no-insert-timestamp, and LDFLAGS nothing else" $
            assertEqual
              "LDFLAGS"
              ["LDFLAGS=-Wl,--no-insert-timestamp"]
              (flagsWith ["LDFLAGS=", "LDFLAGS_FOR_BUILD=", "LDFLAGS_FOR_TARGET="] gccNative),
          runTest "gcc-native-x86_64's compiler options carry no -g, and it gives make no flags" $
            assertEqual
              "the options and makeFlags"
              (["CFLAGS=-O2", "CXXFLAGS=-O2", "CFLAGS_FOR_TARGET=-O2", "CXXFLAGS_FOR_TARGET=-O2"], [])
              (flagsWith ["CFLAGS=", "CXXFLAGS=", "CFLAGS_FOR_TARGET=", "CXXFLAGS_FOR_TARGET=", "CFLAGS_FOR_BUILD=", "CXXFLAGS_FOR_BUILD="] gccNative, wordsOf "makeFlags" gccNative),
          runTest "gcc-native-x86_64 builds C and C++, static, with the win32 thread model, no LTO and no registry lookup" $
            assertEqual
              "languages, libraries, threads, LTO and registry"
              ["--enable-languages=c,c++", "--enable-threads=win32", "--disable-lto", "--disable-shared", "--disable-win32-registry"]
              (flagsWith ["--enable-languages=", "--enable-shared", "--disable-shared", "--enable-threads", "--disable-threads", "--enable-lto", "--disable-lto", "--enable-win32-registry", "--disable-win32-registry"] gccNative),
          runTest "gcc-native-x86_64's other flags are gcc-x86_64's" $
            assertEqual "the other flags" (sharedFlags gccCross, True) (sharedFlags gccNative, isJust gccCross),
          runTest "gcc-native-x86_64 hands configure, through the environment, the host's strip with -p, which install-strip runs on each program and which keeps the zero time stamp ld writes" $
            assertEqual "STRIP" (target <> "-strip -p") (maybe "" (variableOf "STRIP") gccNative),
          runTest "gcc-native-x86_64 drops the configure arguments from the top-level Makefile, builds with NIX_BUILD_CORES jobs, installs with install-strip, strips libgcc's debugging information, removes what gcc-x86_64's install removes, and copies the current MinGW-w64's headers and the x86_64 runtime into its tool directory" $
            assertEqual
              "phases and parallelism"
              ( [ "sed -e '/TOPLEVEL_CONFIGURE_ARGUMENTS=/d' -i Makefile",
                  "make ${enableParallelBuilding:+-j$NIX_BUILD_CORES}"
                ],
                [ "make ${enableParallelInstalling:+-j$NIX_BUILD_CORES} install-strip",
                  "libgccDir=$out/lib/gcc/" <> target <> "/" <> version,
                  target <> "-strip -p --strip-debug \"$libgccDir\"/*.a \"$libgccDir\"/*.o",
                  "rm -r \"$out/libexec/gcc/" <> target <> "/" <> version <> "/install-tools\" \"$libgccDir/install-tools\"",
                  "rm -rf \"$out/share/gcc-" <> version <> "/python\" \"$out/share/man\" \"$out/share/info\"",
                  "rm \"$out/lib/libstdc++.a-gdb.py\"",
                  "rmdir \"$out/share/gcc-" <> version <> "\" \"$out/share\"",
                  "mkdir -p \"$out/" <> target <> "/include\" \"$out/" <> target <> "/lib\"",
                  "cp -r \"" <> outputOf headersRoot <> "/include/.\" \"$out/" <> target <> "/include\"",
                  "cp -r \"" <> outputOf crtRoot <> "/lib/.\" \"$out/" <> target <> "/lib\""
                ],
                "1",
                "1"
              )
              ( linesOf "buildPhase" gccNative,
                linesOf "installPhase" gccNative,
                maybe "" (variableOf "enableParallelBuilding") gccNative,
                maybe "" (variableOf "enableParallelInstalling") gccNative
              ),
          runTest "no-local-include-dir.patch undefines LOCAL_INCLUDE_DIR in gcc/cppdefault.cc, and changes nothing else" $
            assertEqual
              "the files it changes, and the lines it adds and removes"
              (["b/gcc/cppdefault.cc"], ["#undef LOCAL_INCLUDE_DIR", ""], [])
              (patchFiles, patchAdded, patchRemoved)
        ]
  where
    patch :: Text
    patch = "no-local-include-dir.patch"
    instantiates :: Text
    instantiates = "the native x86_64 GCC's derivations instantiate, adding ten to the closure of gcc-x86_64 and binutils-native-x86_64"
    target :: Text
    target = "x86_64-w64-mingw32"
    -- The target of gcc-latest and binutils, the build machine's compilers
    -- and tools.
    buildTarget :: Text
    buildTarget = "i686-w64-mingw32"
    version :: Text
    version = "16.2.0"
    -- The variables that name GCC's archive and the three it builds in its
    -- tree.
    archiveVariables :: [Text]
    archiveVariables = ["src", "gmpSrc", "mpfrSrc", "mpcSrc"]
    -- What starts the flags that name the host, where the target's headers
    -- and runtime come from, the assembler and linker, or a tool the build
    -- runs, the flags in which the native and the cross GCC differ.
    hostAndToolPrefixes :: [Text]
    hostAndToolPrefixes =
      [ "--host=",
        "--with-headers=",
        "--with-libs=",
        "--with-build-sysroot=",
        "--with-native-system-header-dir=",
        "--with-as=",
        "--with-ld=",
        "CC=",
        "CXX=",
        "AR=",
        "LD=",
        "CC_FOR_BUILD=",
        "CXX_FOR_BUILD=",
        "AR_FOR_BUILD=",
        "RANLIB_FOR_BUILD="
      ]
    gccNativeRoot :: Text
    gccNativeRoot = "pkgs.gcc-native-x86_64"
    gccX8664Root :: Text
    gccX8664Root = "pkgs.gcc-x86_64"
    gccLatestRoot :: Text
    gccLatestRoot = "pkgs.gcc-latest"
    headersRoot :: Text
    headersRoot = "pkgs.mingw-w64-headers-latest"
    crtRoot :: Text
    crtRoot = "pkgs.mingw-w64-crt-x86_64"
    binutilsRoot :: Text
    binutilsRoot = "pkgs.binutils"
    binutilsX8664Root :: Text
    binutilsX8664Root = "pkgs.binutils-x86_64"
    binutilsNativeRoot :: Text
    binutilsNativeRoot = "pkgs.binutils-native-x86_64"
    builtBefore :: [Text]
    builtBefore = ["pkgs.busybox-w32", "pkgs.gnumake", "pkgs.tinycc-native.compiler", "pkgs.tinycc-native.libs", "pkgs.seedStdenv.applets", binutilsRoot, gccLatestRoot, headersRoot, binutilsX8664Root, crtRoot, gccX8664Root, binutilsNativeRoot]
    roots :: [Text]
    roots = builtBefore ++ [gccNativeRoot, "checks.hello-c", "checks.hello-cxx", "checks.stamps"]
    -- Each kaem.runCommand adds its script, written by writeText as
    -- <name>-builder.
    addedNames :: [Text]
    addedNames =
      ["gcc-" <> version, "hello-c.sh", "hello-cxx.sh", "stamps.sh"]
        ++ concat [[name, name <> "-builder"] | name <- ["gcc-native-x86_64-hello-c", "gcc-native-x86_64-hello-cxx", "gcc-native-x86_64-stamps"]]

-- | @pkgs\/windows@'s stdenv, read back as the build driver reads it:
-- what its wrappers and @test\/data\/stdenv.nix@'s checks, GNU Hello, the
-- set's other five packages built with it, flags and prng, add to the
-- closure of the tools it is made of, busybox-w32, GNU make, the seed
-- stdenv's applets and the native x86_64 binutils and GCC.
-- The leaves it adds are the archives of Hello, sed and zlib, every
-- derivation but those fetches is x86_64-windows, and it reads no input
-- source but the stdenv's own files, the packages' source directories,
-- the flags and prng checks' sources and what evaluation writes as text.  Its
-- builds run its own @setup.sh@, which runs the seed stdenv's and then
-- the fixup phase, with the applets, GNU make and the wrappers on @PATH@ and
-- neither toolchain's bin directory, whose programs GNU make would run
-- before a wrapper of the same name; @CC@, @CXX@ and @LD@ name the
-- wrappers, @AR@ binutils' archiver, and nothing sets the
-- @C_INCLUDE_PATH@ the seed stdenv sets for TinyCC; @OBJDUMP@ and
-- @STRIP@ name binutils' programs, @WINDRES@ the windres wrapper, and the
-- fixup looks for a DLL in GCC's bin directory first.  The wrappers are
-- written from gcc-native-x86_64's drivers and binutils-native-x86_64's
-- linker.
testStdenvWindows :: IO [Bool]
testStdenvWindows = do
  putStrLn "pkgs/stdenv"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      checksOf name = "import " <> nixQuotedPath (cwd </> "test" </> "data" </> name)
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = ",
            checksOf "stdenv.nix",
            "; seedChecks = ",
            checksOf "seed-stdenv.nix",
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
              closureOf attrs = sessionClosure (mapMaybe (`Map.lookup` rootOf) attrs)
          tools <- closureOf toolRoots
          built <- closureOf ([wrappersRoot, helloRoot, flagsRoot, prngRoot] ++ packageRoots)
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, tools, built, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, tools, built, full) -> do
      let added = Map.elems (Map.difference built tools)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          -- The output of a root's derivation, as a variable spells a
          -- store path, or a word no variable holds where the root is
          -- missing.
          outputOf root = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (derivationAt root >>= listToMaybe . drvOutputs)
          hello = derivationAt helloRoot
          seedHello = derivationAt seedHelloRoot
          wrappers = derivationAt wrappersRoot
          wordsOf name = maybe [] (T.words . variableOf name)
          storePathIn = parseStorePath defaultStoreDir
          -- The script a derivation's builder runs: the second argument,
          -- after busybox's applet name, sh.
          scriptOf drv = case drvArgs drv of
            [_, script] -> storePathIn (bytesText script)
            _ -> Nothing
          configSiteOf drv = storePathIn (variableOf "CONFIG_SITE" drv)
          binutilsProgram program = outputOf binutilsNativeRoot <> "/bin/" <> program <> ".exe"
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetch is x86_64-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= X86_64_Windows] of
              [] -> Pass
              named -> Fail ("not x86_64-windows: " <> T.intercalate ", " named),
          runTest "the leaves it adds are the archives of hello, sed and zlib, each fetched fixed-output" $
            assertEqual
              "leaves added"
              (sort archives, True)
              (sort (map nameOf addedLeaves), all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          -- Two scripts named setup.sh, the stdenv's and the seed
          -- stdenv's it runs, and the source directories of libgreet,
          -- zdemo and greeter.
          runTest "it reads no input source but what evaluation writes as text, the stdenv's own files, the packages' source directories and the flags and prng checks' sources" $
            assertEqual
              "input sources not written as text"
              (sort ["cc-wrapper.sh", "config.site", "ld-wrapper.sh", "link.specs", "setup.sh", "setup.sh", "src", "src", "src", "stdenv-flags", "stdenv-prng", "windres-wrapper.sh", "wrap.sh"])
              (sort (map spName (nub [path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]))),
          runTest "hello built with it runs its own setup.sh under busybox's sh, which runs the seed stdenv's, with a config.site that is not the seed stdenv's" $
            assertEqual
              "the builder, the script and whether it is the seed stdenv's, whether seedSetup is the seed stdenv's script, and CONFIG_SITE and whether it is the seed stdenv's"
              (outputOf busyboxRoot <> "/bin/busybox.exe", Just "setup.sh", False, True, Just "config.site", False)
              ( maybe "" (bytesText . drvBuilder) hello,
                spName <$> (scriptOf =<< hello),
                (scriptOf =<< hello) == (scriptOf =<< seedHello),
                (storePathIn . variableOf "seedSetup" =<< hello) == (scriptOf =<< seedHello),
                spName <$> (configSiteOf =<< hello),
                (configSiteOf =<< hello) == (configSiteOf =<< seedHello)
              ),
          runTest "OBJDUMP and STRIP name binutils-native-x86_64's programs, WINDRES the windres wrapper, and the fixup looks in gcc-native-x86_64's bin directory first" $
            assertEqual
              "OBJDUMP, STRIP, WINDRES and dllSearchPath"
              (Just (binutilsProgram "objdump", binutilsProgram "strip", "windres", outputOf gccNativeRoot <> "/bin"))
              ( hello <&> \drv ->
                  (variableOf "OBJDUMP" drv, variableOf "STRIP" drv, variableOf "WINDRES" drv, variableOf "dllSearchPath" drv)
              ),
          runTest "its builds' PATH is the seed stdenv's applets, GNU make and the wrappers, with neither toolchain's bin directory on it" $
            assertEqual
              "initialPath and buildInputs"
              ([outputOf appletsRoot, outputOf gnumakeRoot, outputOf wrappersRoot], [])
              (wordsOf "initialPath" hello, wordsOf "buildInputs" hello),
          runTest "CC, CXX and LD name the wrappers, AR binutils-native-x86_64's archiver, configure's build is x86_64-w64-mingw32, and nothing sets C_INCLUDE_PATH" $
            assertEqual
              "CC, CXX, LD, AR, buildTriple, and whether C_INCLUDE_PATH is set"
              (Just ("gcc", "g++", "ld", outputOf binutilsNativeRoot <> "/bin/ar.exe", target, False))
              ( hello <&> \drv ->
                  ( variableOf "CC" drv,
                    variableOf "CXX" drv,
                    variableOf "LD" drv,
                    variableOf "AR" drv,
                    variableOf "buildTriple" drv,
                    Map.member "C_INCLUDE_PATH" (drvEnv drv)
                  )
              ),
          runTest "the wrappers are written from gcc-native-x86_64's drivers and binutils-native-x86_64's linker and resource compiler" $
            assertEqual
              "compilers, linker and windres"
              (Just (outputOf gccNativeRoot <> "/bin", outputOf binutilsNativeRoot <> "/bin/ld.exe", binutilsProgram "windres"))
              (wrappers <&> \drv -> (variableOf "compilers" drv, variableOf "linker" drv, variableOf "windres" drv))
        ]
  where
    instantiates :: Text
    instantiates = "the stdenv and its checks instantiate, adding twelve to the closure of their tools"
    target :: Text
    target = "x86_64-w64-mingw32"
    busyboxRoot :: Text
    busyboxRoot = "pkgs.busybox-w32"
    gnumakeRoot :: Text
    gnumakeRoot = "pkgs.gnumake"
    appletsRoot :: Text
    appletsRoot = "pkgs.seedStdenv.applets"
    binutilsNativeRoot :: Text
    binutilsNativeRoot = "pkgs.binutils-native-x86_64"
    gccNativeRoot :: Text
    gccNativeRoot = "pkgs.gcc-native-x86_64"
    toolRoots :: [Text]
    toolRoots = [busyboxRoot, gnumakeRoot, appletsRoot, binutilsNativeRoot, gccNativeRoot]
    wrappersRoot :: Text
    wrappersRoot = "pkgs.stdenv.cc"
    helloRoot :: Text
    helloRoot = "checks.hello"
    flagsRoot :: Text
    flagsRoot = "checks.flags"
    prngRoot :: Text
    prngRoot = "checks.prng"
    seedHelloRoot :: Text
    seedHelloRoot = "seedChecks.hello"
    roots :: [Text]
    roots = toolRoots ++ [wrappersRoot, helloRoot, flagsRoot, prngRoot, seedHelloRoot] ++ packageRoots
    -- The set's other five packages, built with the stdenv.
    packageRoots :: [Text]
    packageRoots = ["checks.sed", "checks.zlib", "checks.libgreet", "checks.zdemo", "checks.greeter"]
    archives :: [Text]
    archives = ["hello-2.12.3.tar.gz", "sed-4.10.tar.xz", "zlib-1.3.2.tar.gz"]
    addedNames :: [Text]
    addedNames = archives ++ ["gcc-wrapper-16.2.0", "hello", "stdenv-flags", "stdenv-prng", "sed", "zlib", "libgreet", "zdemo", "greeter"]

-- | @pkgs\/windows@' bash, read back as the build driver reads it: what
-- it and @test\/data\/bash.nix@'s checks add to the closure of the
-- package set's stdenv.  The leaves it adds are bash's tarball and GNU's
-- twenty official patches, each fetched fixed-output.  A derivation runs
-- busybox's awk over the patches with @context-to-unified.awk@, and bash
-- applies its output, one patch for each in order, then @win32.patch@.
-- bash is configured without job control, line editing, history,
-- translations or network redirections, with its own malloc and the
-- cache answers the port gives configure.  The checks run bash itself as
-- the builder, with probe, which the stdenv builds, and a #! script whose
-- interpreter is bash.
testBashWindows :: IO [Bool]
testBashWindows = do
  putStrLn "pkgs/bash"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let source =
        T.concat
          [ "let pkgs = import ",
            nixQuotedPath (cwd </> "pkgs" </> "windows"),
            "; checks = import ",
            nixQuotedPath (cwd </> "test" </> "data" </> "bash.nix"),
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
          stdenv <- sessionClosure (maybeToList (Map.lookup stdenvRoot rootOf))
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, stdenv, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, stdenv, full) -> do
      let added = Map.elems (Map.difference full stdenv)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          wordsOf name = maybe [] (T.words . variableOf name)
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          named name = listToMaybe [drv | drv <- added, nameOf drv == name]
          outputOf drv = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (listToMaybe (drvOutputs drv))
          bash = derivationAt bashRoot
          unified = named "bash-5.3-patches"
          checks = derivationAt checksRoot
          scripts = derivationAt scriptsRoot
          fetchedPatches = [drv | n <- patchNumbers, drv <- maybeToList (named ("bash53-" <> n))]
          inputSourceNames drv = map spName (drvInputSrcs drv)
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "the leaves it adds are bash's tarball and GNU's official patches, each fetched fixed-output" $
            assertEqual
              "leaves added"
              (sort ("bash-5.3.tar.gz" : map ("bash53-" <>) patchNumbers), True)
              (sort (map nameOf addedLeaves), all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves),
          runTest "busybox's awk writes each official patch, in order, as a unified diff" $
            assertEqual
              "the patches it reads and the converter"
              (Just (map outputOf fetchedPatches, ["context-to-unified.awk"]))
              (unified <&> \drv -> (wordsOf "patches" (Just drv), filter (== "context-to-unified.awk") (inputSourceNames drv))),
          runTest "bash applies the unified official patches in order, then win32.patch" $
            assertEqual
              "patches"
              ([outputOf u <> "/bash53-" <> n <> ".patch" | u <- maybeToList unified, n <- patchNumbers], Just "win32.patch")
              ( take (length patchNumbers) (wordsOf "patches" bash),
                listToMaybe (drop (length patchNumbers) (wordsOf "patches" bash)) >>= fmap spName . parseStorePath defaultStoreDir
              ),
          runTest "bash is configured as a builder's shell, with the port's cache answers" $
            assertEqual "configureFlags" configureFlags (wordsOf "configureFlags" bash),
          runTest "the checks run bash itself as the builder, with probe and the #! scripts, whose interpreters are bash and probe" $
            assertEqual
              "the builder, the script, probe's and scripts' outputs, and the interpreters"
              ( Just (maybe "" outputOf bash <> "/bin/bash.exe"),
                ["checks.sh"],
                fmap outputOf (named "bash-probe"),
                fmap outputOf scripts,
                Just (maybe "" outputOf bash <> "/bin/bash"),
                fmap ((<> "/bin/probe") . outputOf) (named "bash-probe")
              )
              ( bytesText . drvBuilder <$> checks,
                [name | drv <- maybeToList checks, path <- drvArgs drv, Just sp <- [parseStorePath defaultStoreDir (bytesText path)], let name = spName sp, name == "checks.sh"],
                variableOf "probe" <$> checks,
                variableOf "scripts" <$> checks,
                variableOf "interpreter" <$> scripts,
                variableOf "relayInterpreter" <$> scripts
              )
        ]
  where
    instantiates :: Text
    instantiates = "bash and its checks instantiate, adding twenty-six to the stdenv's closure"
    stdenvRoot :: Text
    stdenvRoot = "pkgs.stdenv.cc"
    bashRoot :: Text
    bashRoot = "pkgs.bash"
    checksRoot :: Text
    checksRoot = "checks.checks"
    scriptsRoot :: Text
    scriptsRoot = "checks.scripts"
    roots :: [Text]
    roots = [stdenvRoot, bashRoot, checksRoot, scriptsRoot]
    patchNumbers :: [Text]
    patchNumbers = [T.justifyRight 3 '0' (T.pack (show n)) | n <- [1 :: Int .. 20]]
    addedNames :: [Text]
    addedNames =
      ["bash-5.3p20", "bash-5.3-patches", "bash-5.3.tar.gz", "bash-probe", "bash-scripts", "bash-checks"]
        ++ map ("bash53-" <>) patchNumbers
    configureFlags :: [Text]
    configureFlags =
      [ "--disable-job-control",
        "--disable-readline",
        "--disable-history",
        "--disable-nls",
        "--disable-net-redirections",
        "--without-curses",
        "--with-bash-malloc",
        "bash_cv_dev_fd=standard",
        "bash_cv_dev_stdin=present",
        "bash_cv_getcwd_malloc=yes",
        "bash_cv_getenv_redef=no",
        "ac_cv_func_strdup=no",
        "ac_cv_func_wcsdup=no",
        "ac_cv_sys_interpreter=no"
      ]

-- | @pkgs\/windows@' Rust toolchain, read back as the build driver reads
-- it: what rustc, cargo, libgcc_eh.a, winpthreads, the vendored crates and
-- @test\/data\/rust.nix@'s checks add to the closure of the tools the
-- stdenv is made of.  The leaves it adds are the archives of rustc,
-- rust-std and cargo and the one crate the checks' lock names, each
-- fetched fixed-output at the hash its upstream publishes, and it reads no
-- input source but the stdenv's own files, the vendor script, the checks'
-- workspace and their lock, and what evaluation writes as text.  The checks
-- are built by cargo with the ladder's GCC as the linker and with flags
-- that name the ladder's dlltool, libgcc_eh.a and libpthread.a, in no
-- variable that Windows folds into @RUSTFLAGS@.
testRustWindows :: IO [Bool]
testRustWindows = do
  putStrLn "pkgs/rust"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = "(import " <> nixQuotedPath (cwd </> "pkgs" </> "windows") <> ")"
      source =
        T.concat
          [ "let pkgs = ",
            windows,
            "; checks = import ",
            nixQuotedPath (cwd </> "test" </> "data" </> "rust.nix"),
            "; in builtins.concatStringsSep \" \" [ ",
            T.unwords [path <> ".drvPath" | path <- roots],
            " ]"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let rootOf = Map.fromList (zip roots (T.words (bytesText bytes)))
              closureOf attrs = sessionClosure (mapMaybe (`Map.lookup` rootOf) attrs)
          tools <- closureOf toolRoots
          built <- closureOf [checksRoot]
          full <- sessionClosure (Map.elems rootOf)
          pure (rootOf, tools, built, full)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  writes <- readIORef (esStoreWriteCache st)
  case outcome of
    Left err -> sequence [runTest instantiates (Fail err)]
    Right (rootOf, tools, built, full) -> do
      let added = Map.elems (Map.difference built tools)
          nameOf drv = maybe "" bytesText (Map.lookup "name" (drvEnv drv))
          variableOf name drv = maybe "" bytesText (Map.lookup name (drvEnv drv))
          isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          addedLeaves = filter (Map.null . drvInputDrvs) added
          wroteAsText path = fmap snd (Map.lookup (storePathToText defaultStoreDir path) writes) == Just WriteText
          derivationAt root = Map.lookup root rootOf >>= (`Map.lookup` full)
          named name = listToMaybe [drv | drv <- added, nameOf drv == name]
          -- The output of a derivation, as a variable spells a store path,
          -- or a word no variable holds where the derivation is missing.
          outputOfDrv drv = maybe "<no output>" (storePathToText defaultStoreDir . doPath) (drv >>= listToMaybe . drvOutputs)
          outputOf root = outputOfDrv (derivationAt root)
          outputNamed name = outputOfDrv (named name)
          builderOf = bytesText . drvBuilder
          storePathIn = parseStorePath defaultStoreDir
          -- The script a derivation's builder runs: the second argument,
          -- after busybox's applet name, sh.
          scriptOf drv = case drvArgs drv of
            [_, script] -> storePathIn (bytesText script)
            _ -> Nothing
          gcc = outputOf gccNativeRoot
          binutils = outputOf binutilsNativeRoot
          busybox = outputOf busyboxRoot <> "/bin/busybox.exe"
          checks = named checksName
      sequence
        [ runTest instantiates $
            assertEqual "derivations added" (sort addedNames) (sort (map nameOf added)),
          runTest "every derivation it adds but the fetches is x86_64-windows" $
            case [nameOf drv | drv <- added, not (isFetch drv), drvPlatform drv /= X86_64_Windows] of
              [] -> Pass
              names -> Fail ("not x86_64-windows: " <> T.intercalate ", " names),
          runTest "the leaves it adds are the archives of rustc, rust-std and cargo and the crate the lock names, each fetched fixed-output from upstream at its published hash" $
            assertEqual
              "leaves added, with their URLs and hashes, and whether each is a fixed-output fetch"
              (sort archives, True)
              ( sort [(nameOf drv, variableOf "url" drv, variableOf "outputHash" drv) | drv <- addedLeaves],
                all (\drv -> isFetch drv && isFixedOutput drv) addedLeaves
              ),
          -- Two scripts named setup.sh, the stdenv's and the seed
          -- stdenv's it runs, the vendor script, the script that looks for
          -- a cargo configuration above the build's directory, the
          -- checks' workspace and the lock the vendored crates are those
          -- of.
          runTest "it reads no input source but what evaluation writes as text, the stdenv's own files, the vendor script, the checks' workspace and their lock" $
            assertEqual
              "input sources not written as text"
              (sort ["Cargo.lock", "ancestor-cargo-config.sh", "config.site", "rust-checks", "setup.sh", "setup.sh", "vendor.sh"])
              (sort (map spName (nub [path | drv <- added, path <- drvInputSrcs drv, not (wroteAsText path)]))),
          runTest "rustc unpacks its archive and takes rust-std's as the standard library, and cargo unpacks its archive" $
            assertEqual
              "src and standardLibrary of rustc, and src of cargo"
              (Just (outputNamed rustcArchive, outputNamed standardArchive, outputNamed cargoArchive))
              ( (,,)
                  <$> (named rustcName <&> variableOf "src")
                  <*> (named rustcName <&> variableOf "standardLibrary")
                  <*> (named cargoName <&> variableOf "src")
              ),
          runTest "libgcc_eh.a is four members of gcc-native-x86_64's libgcc.a, archived by binutils-native-x86_64's ar under busybox's sh, with no stdenv" $
            assertEqual
              "members, libgcc, ar, builder and platform"
              (Just (T.words "unwind-seh.o unwind-sjlj.o unwind-c.o gthr-win32-thread.o", gcc <> "/lib/gcc/" <> target <> "/16.2.0/libgcc.a", binutils <> "/bin/ar.exe", busybox, X86_64_Windows))
              ( named libgccEhName <&> \drv ->
                  (T.words (variableOf "members" drv), variableOf "libgcc" drv, variableOf "ar" drv, builderOf drv, drvPlatform drv)
              ),
          runTest "winpthreads is built static, from the archive mingw-w64-headers-latest fetches, in that archive's winpthreads directory" $
            assertEqual
              "configureFlags, preConfigure and src"
              (Just (T.words "--disable-shared --enable-static --disable-dependency-tracking", "cd mingw-w64-libraries/winpthreads", variableOf "src" <$> derivationAt headersRoot))
              ( named pthreadsName <&> \drv ->
                  (T.words (variableOf "configureFlags" drv), variableOf "preConfigure" drv, Just (variableOf "src" drv))
              ),
          runTest "the vendor derivation of the checks' lock has the one crate's archive, directory and checksum as a list, passed as a file, and runs vendor.sh under busybox's sh" $
            assertEqual
              "whether crates is set, its value, passAsFile, builder and script"
              (Just (True, T.unwords [outputNamed crateArchive, crateDirectory, crateChecksum] <> "\n", "crates", busybox, Just "vendor.sh"))
              ( named vendorName <&> \drv ->
                  (Map.member "crates" (drvEnv drv), variableOf "crates" drv, variableOf "passAsFile" drv, builderOf drv, spName <$> scriptOf drv)
              ),
          runTest "the checks build with rustc and cargo, take their crates from cargo-vendor and link with gcc-native-x86_64's gcc.exe" $
            assertEqual
              "buildInputs, cargoDeps and the linker"
              (Just (T.unwords [outputNamed rustcName, outputNamed cargoName], outputNamed vendorName, gcc <> "/bin/gcc.exe"))
              ( checks <&> \drv ->
                  (variableOf "buildInputs" drv, variableOf "cargoDeps" drv, variableOf "CARGO_TARGET_X86_64_PC_WINDOWS_GNU_LINKER" drv)
              ),
          runTest "their flags use the ladder's C runtime and not Rust's, name binutils-native-x86_64's dlltool, write no time stamp and search the directories of libgcc_eh.a and libpthread.a" $
            assertEqual
              "linkFlags"
              ( Just
                  ( T.unwords
                      [ "-C link-self-contained=no",
                        "-C dlltool=" <> binutils <> "/bin/dlltool.exe",
                        "-C link-arg=-Wl,--no-insert-timestamp",
                        "-L native=" <> outputNamed libgccEhName <> "/lib",
                        "-L native=" <> outputNamed pthreadsName <> "/lib"
                      ]
                  )
              )
              (checks <&> variableOf "linkFlags"),
          runTest "no variable of the checks is RUSTFLAGS in any case, which Windows folds into one name and cargo reads before the target's flags" $
            assertEqual
              "variables spelled RUSTFLAGS"
              (Just [])
              (checks <&> \drv -> [name | name <- Map.keys (drvEnv drv), T.toUpper name == "RUSTFLAGS"]),
          runTest "the checks refuse a build with a cargo configuration file above its directory, by running ancestor-cargo-config.sh on the build directory first of all" $
            assertEqual
              "the check's script and the build phase's first line"
              (Just (Just "ancestor-cargo-config.sh", Just "sh \"$ancestorCheck\" \"$NIX_BUILD_TOP\" || exit 1"))
              ( checks <&> \drv ->
                  (spName <$> storePathIn (variableOf "ancestorCheck" drv), listToMaybe (map T.strip (T.lines (variableOf "buildPhase" drv))))
              ),
          runTest "the checks build frozen to their lock in the release profile, with the build directory remapped to /build, and install their programs with the debugging information stripped" $
            assertEqual
              "the cargo and flags lines of the build phase, and the install phase"
              ( Just
                  ( [ "export CARGO_TARGET_X86_64_PC_WINDOWS_GNU_RUSTFLAGS=\"$linkFlags --remap-path-prefix=$NIX_BUILD_TOP=/build\"",
                      "cargo build --frozen --release --jobs \"$NIX_BUILD_CORES\""
                    ],
                    [ "mkdir -p \"$prefix/bin\"",
                      "cp target/release/*.exe \"$prefix/bin\"",
                      "\"$STRIP\" -p --strip-debug \"$prefix\"/bin/*.exe"
                    ]
                  )
              )
              ( checks <&> \drv ->
                  ( filter (\line -> "cargo build" `T.isPrefixOf` line || "export CARGO_TARGET" `T.isPrefixOf` line) (map T.strip (T.lines (variableOf "buildPhase" drv))),
                    map T.strip (T.lines (variableOf "installPhase" drv))
                  )
              )
        ]
  where
    instantiates :: Text
    instantiates = "the Rust toolchain and its checks instantiate, adding ten to the closure of the stdenv's tools"
    target :: Text
    target = "x86_64-w64-mingw32"
    rustcName, cargoName, libgccEhName, pthreadsName, vendorName, checksName :: Text
    rustcName = "rustc-bin-1.100.1"
    cargoName = "cargo-bin-1.100.1"
    libgccEhName = "libgcc-eh-16.2.0"
    pthreadsName = "mingw-w64-pthreads-14.0.0"
    vendorName = "cargo-vendor"
    checksName = "rust-checks-0.0.0"
    rustcArchive, standardArchive, cargoArchive, crateArchive, crateDirectory, crateChecksum :: Text
    rustcArchive = "rustc-1.100.1-x86_64-pc-windows-gnu.tar.gz"
    standardArchive = "rust-std-1.100.1-x86_64-pc-windows-gnu.tar.gz"
    cargoArchive = "cargo-1.100.1-x86_64-pc-windows-gnu.tar.gz"
    crateArchive = "crate-" <> crateDirectory <> ".tar.gz"
    crateDirectory = "itoa-1.0.19"
    -- The SHA-256 of the crate's archive that the lock records, which
    -- crates.io's index states as the crate's cksum.
    crateChecksum = "3bd1574e617a9a6c1f8f8181bd7e841e1f20e4277607ef28945765188d6284d4"
    -- Each archive with the URL it is fetched from and the hash its
    -- derivation fixes: for each toolchain archive the SRI form of the
    -- SHA-256 that upstream's manifest publishes, and for the crate the hex
    -- SHA-256 its lock entry records.
    archives :: [(Text, Text, Text)]
    archives =
      [ (rustcArchive, distribution <> rustcArchive, "sha256-PoSwQbW3aHXUMziiy5lc8+H99vMEuSS07nURzsKd9/0="),
        (standardArchive, distribution <> standardArchive, "sha256-SZI8PzJLKuxj5b/A2if3yEgbB+oIgU6was5GjlrVWRU="),
        (cargoArchive, distribution <> cargoArchive, "sha256-HHt1HtQMdENYvszAnNA3ZjzMJaNRwD7Rq0wZ3v1P7PY="),
        (crateArchive, "https://static.crates.io/crates/itoa/1.0.19/download", crateChecksum)
      ]
    distribution :: Text
    distribution = "https://static.rust-lang.org/dist/2026-11-27/"
    busyboxRoot, gnumakeRoot, appletsRoot, binutilsNativeRoot, gccNativeRoot, wrappersRoot, headersRoot, checksRoot :: Text
    busyboxRoot = "pkgs.busybox-w32"
    gnumakeRoot = "pkgs.gnumake"
    appletsRoot = "pkgs.seedStdenv.applets"
    binutilsNativeRoot = "pkgs.binutils-native-x86_64"
    gccNativeRoot = "pkgs.gcc-native-x86_64"
    wrappersRoot = "pkgs.stdenv.cc"
    headersRoot = "pkgs.mingw-w64-headers-latest"
    checksRoot = "checks.checks"
    toolRoots :: [Text]
    toolRoots = [busyboxRoot, gnumakeRoot, appletsRoot, binutilsNativeRoot, gccNativeRoot, wrappersRoot, headersRoot]
    roots :: [Text]
    roots = toolRoots ++ [checksRoot]
    addedNames :: [Text]
    addedNames = [name | (name, _, _) <- archives] ++ [rustcName, cargoName, libgccEhName, pthreadsName, vendorName, checksName]

-- | @pkgs\/windows\/rust\/import-cargo-lock.nix@ over the locks of
-- @test\/data\/cargo-locks@: it fetches each crates.io crate the lock
-- names, from the host cargo downloads it from and at the checksum the lock
-- records, and none for the workspace's own packages; it hands the vendor
-- script each crate's archive, directory and checksum in the lock's order;
-- and a crate from a git repository, or one with no checksum, is refused by
-- name.
testImportCargoLock :: IO [Bool]
testImportCargoLock = do
  putStrLn "pkgs/import-cargo-lock"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let evaluate lock field = do
        outcome <-
          evalNixIOIn st cwd . T.concat $
            [ "let vendored = (import ",
              nixQuotedPath (cwd </> "pkgs" </> "windows"),
              ").rustPlatform.importCargoLock { lockFile = ",
              nixQuotedPath (cwd </> "test" </> "data" </> "cargo-locks" </> lock),
              "; }; in ",
              field
            ]
        pure $ case outcome of
          Right (VStr bytes _) -> Right (bytesText bytes)
          Right other -> Left ("expected a string, got " <> typeName other)
          Left err -> Left err
      fetchesOf lock = evaluate lock "builtins.concatStringsSep \"\\n\" (map (crate: \"${crate.name} ${crate.url} ${crate.outputHashAlgo} ${crate.outputHash}\") vendored.srcs)"
      cratesOf lock = evaluate lock "vendored.crates"
      -- Each line of the crates the vendor script reads: whether its
      -- archive is that crate's fetch, its directory and its checksum.
      listed text =
        [ case T.words line of
            [archive, directory, checksum] -> (("-crate-" <> directory <> ".tar.gz") `T.isSuffixOf` archive, directory, checksum)
            other -> (False, T.unwords other, "")
        | line <- T.lines text
        ]
      refusedWith expected = either (\err -> if expected `T.isInfixOf` err then Pass else Fail ("expected an error naming " <> expected <> ", got: " <> err)) (\value -> Fail ("expected an eval error, got: " <> value))
  sequence
    [ runTestM "each crates.io crate is fetched from the host cargo downloads from, at the SHA-256 its lock entry records, and the workspace's own package is not fetched" $
        either Fail (assertEqual "fetches" (T.intercalate "\n" (map (\(name, version, checksum) -> T.unwords ["crate-" <> name <> "-" <> version <> ".tar.gz", "https://static.crates.io/crates/" <> name <> "/" <> version <> "/download", "sha256", checksum]) crates))) <$> fetchesOf "mixed.lock",
      runTestM "the vendor script is handed each crate's archive, directory and checksum, in the lock's order" $
        either Fail (assertEqual "crates" [(True, name <> "-" <> version, checksum) | (name, version, checksum) <- crates] . listed) <$> cratesOf "mixed.lock",
      runTestM "a lock of the workspace's own packages fetches and lists nothing" $ do
        fetched <- fetchesOf "local.lock"
        listing <- cratesOf "local.lock"
        pure (either Fail (assertEqual "fetches and crates" ("", "")) ((,) <$> fetched <*> listing)),
      runTestM "a crate from a git repository is refused, naming it and its source" $
        refusedWith "importCargoLock: bstr-1.14.0 comes from git+https://github.com/BurntSushi/bstr?rev=0123456789abcdef0123456789abcdef01234567#0123456789abcdef0123456789abcdef01234567, and only crates.io is supported" <$> cratesOf "git.lock",
      runTestM "a registry crate with no checksum is refused, naming it" $
        refusedWith "importCargoLock: itoa-1.0.19 has no checksum in the lock" <$> cratesOf "unchecked.lock"
    ]
  where
    -- The registry packages of mixed.lock: name, version and checksum.
    crates :: [(Text, Text, Text)]
    crates =
      [ ("itoa", "1.0.19", "3bd1574e617a9a6c1f8f8181bd7e841e1f20e4277607ef28945765188d6284d4"),
        ("memchr", "2.8.3", "cf8baf1c55e62ffcace7a9f06f4bd9cd3f0c4beb022d3b367256b91b87513d98")
      ]

-- | @pkgs\/windows\/sources.nix@ against the package set whose sources it
-- lists: the fetches in the closure of every derivation in the set are the
-- list's, each fixed-output and listed once.  A package that fetches a
-- source and leaves it out of its @srcs@ fails here.  CI publishes the list
-- to the public cache, so a source missing from it is one every run fetches
-- from its upstream host.  A package's derivations are its value and the
-- attributes at most two sets below it, as @tinycc.boot0.libs@ is.
-- @ladder-sources.nix@ is that list less what only Rust builds fetch, the
-- archives of rustc, rust-std and cargo.
testWindowsSources :: IO [Bool]
testWindowsSources = do
  putStrLn "pkgs/sources"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = cwd </> "pkgs" </> "windows"
      source =
        T.concat
          [ "let pkgs = import ",
            nixQuotedPath windows,
            "; sources = import ",
            nixQuotedPath (windows </> "sources.nix"),
            "; ladderSources = import ",
            nixQuotedPath (windows </> "ladder-sources.nix"),
            "; derivationsIn = depth: value:",
            " if !(builtins.isAttrs value) then [ ]",
            " else if (value.type or null) == \"derivation\" then [ value.drvPath ]",
            " else if depth == 0 then [ ]",
            " else builtins.concatMap (name: derivationsIn (depth - 1) value.${name}) (builtins.attrNames value);",
            " in builtins.concatStringsSep \" \" (map (source: source.drvPath) sources ++ [ \"",
            listEnd,
            "\" ] ++ map (source: source.drvPath) ladderSources ++ [ \"",
            listEnd,
            "\" ] ++ derivationsIn ",
            T.pack (show packageDepth),
            " pkgs)"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> do
          let (listed, rest) = break (== listEnd) (T.words (bytesText bytes))
              (ladder, roots) = break (== listEnd) (drop 1 rest)
          closure <- sessionClosure (listed ++ drop 1 roots)
          pure (listed, ladder, closure)
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  case outcome of
    Left err -> sequence [runTest lists (Fail err)]
    Right (listed, ladder, closure) -> do
      let isFixedOutput drv = not (all (T.null . doHash) (drvOutputs drv))
          fetches = Map.filter isFetch closure
          nameOf path = maybe path (maybe path bytesText . Map.lookup "name" . drvEnv) (Map.lookup path closure)
      sequence
        [ runTest lists $
            assertEqual "sources" (sort (map nameOf (Map.keys fetches))) (sort (map nameOf listed)),
          runTest "it lists the same derivations, not only the same names" $
            assertEqual "derivations" (Map.keys fetches) (sort listed),
          runTest "every source is fixed-output" $
            assertEqual "not fixed-output" [] [nameOf path | (path, drv) <- Map.toList fetches, not (isFixedOutput drv)],
          runTest "the set fetches the seed, the ladder's sources and its packages' sources" $
            assertEqual "sources missing" [] [name | name <- knownSources, name `notElem` map nameOf listed],
          runTest "ladder-sources.nix is the list without the archives of rustc, rust-std and cargo" $
            assertEqual "sources the ladder's list leaves out" (sort rustArchives) (sort [nameOf path | path <- listed, path `notElem` ladder])
        ]
  where
    lists :: Text
    lists = "sources.nix lists every source the package set fetches, and no other"
    -- What ends the list's drvPaths in the string the expression returns: no
    -- store path is spelled so.
    listEnd :: Text
    listEnd = "|"
    packageDepth :: Int
    packageDepth = 3
    -- One source of each kind, so that an empty closure does not pass as an
    -- empty list: the seed, a rung's archive and a package's archive.
    knownSources :: [Text]
    knownSources = ["hex0-seed.exe", "busybox-w32-FRP-6354-g5f09fb446.tgz", "hello-2.12.3.tar.gz"]
    rustArchives :: [Text]
    rustArchives = ["rustc-1.100.1-x86_64-pc-windows-gnu.tar.gz", "rust-std-1.100.1-x86_64-pc-windows-gnu.tar.gz", "cargo-1.100.1-x86_64-pc-windows-gnu.tar.gz"]

-- | A group of @pkgs\/windows\/unused-prebuilt.json@: prebuilt files in
-- one source archive, unused for one reason.
data UnusedGroup = UnusedGroup
  { ugArchive :: !Text,
    ugWhy :: !Text,
    ugPaths :: ![Text]
  }

-- | The list's groups, each an object of exactly an @archive@, a @why@ and
-- its @paths@, none of them empty.
unusedGroups :: Json -> Either Text [UnusedGroup]
unusedGroups document = case document of
  JsonArray items -> traverse group items
  _ -> Left "the list is not an array"
  where
    group item = case item of
      JsonObject members
        | Map.keys members == ["archive", "paths", "why"],
          Just (JsonString archive) <- Map.lookup "archive" members,
          Just (JsonString why) <- Map.lookup "why" members,
          Just (JsonArray paths) <- Map.lookup "paths" members,
          Just texts <- traverse string paths,
          not (T.null archive || T.null why || null texts) ->
            Right (UnusedGroup archive why texts)
      _ -> Left ("a group is not an archive, why its files are unused and their paths: " <> T.pack (show item))
    string value = case value of
      JsonString text -> Just text
      _ -> Nothing

-- | Why a path the list names is not one an archive could name and both
-- unpackers read the same way, or 'Nothing': a file under the archive's
-- top-level directory, by a relative path of ASCII with no whitespace,
-- which the seed stdenv's setup.sh splits the list at, and no empty,
-- @.@ or @..@ component.
unusedPathFault :: Text -> Maybe Text
unusedPathFault path
  | T.any (\c -> c > '~' || c <= ' ') path = Just "is not printable ASCII without whitespace"
  | "/" `T.isPrefixOf` path = Just "is absolute"
  | any (`elem` ["", ".", ".."]) components = Just "has an empty, . or .. component"
  | length components < 2 = Just "is not under a top-level directory"
  | otherwise = Nothing
  where
    components = T.splitOn "/" path

-- | @pkgs\/windows\/unused-prebuilt.json@, the prebuilt files in the
-- source archives that no build uses, against the package set.  The list
-- is pinned by its shape and by its archives with how many files each, so
-- that a change to it shows here as well as in the list.  Each build in
-- the set that unpacks a listed archive removes exactly the archive's
-- files: the seed stdenv's unpack phase, for the stdenv and the seed
-- stdenv alike, those in @unusedPrebuilt@, and @builtin:unpack@ those in
-- @omit@.  CI's trust check holds the list to the prebuilt files trust
-- finds; this holds the builds to the list.
testUnusedPrebuilt :: IO [Bool]
testUnusedPrebuilt = do
  putStrLn "pkgs/unused-prebuilt"
  cwd <- Dir.getCurrentDirectory
  let windows = cwd </> "pkgs" </> "windows"
  contents <- try (BS.readFile (windows </> "unused-prebuilt.json"))
  let parsed = case contents of
        Left (err :: IOException) -> Left (T.pack (displayException err))
        Right bytes -> either (Left . T.pack . show) Right (TE.decodeUtf8' bytes) >>= parseJson >>= unusedGroups
  storeDir <- evalNixIOStoreDir
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let source =
        T.concat
          [ "let pkgs = import ",
            nixQuotedPath windows,
            "; derivationsIn = depth: value:",
            " if !(builtins.isAttrs value) then [ ]",
            " else if (value.type or null) == \"derivation\" then [ value.drvPath ]",
            " else if depth == 0 then [ ]",
            " else builtins.concatMap (name: derivationsIn (depth - 1) value.${name}) (builtins.attrNames value);",
            " in builtins.concatStringsSep \" \" (derivationsIn ",
            T.pack (show packageDepth),
            " pkgs)"
          ]
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right expression -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) expression
      case value of
        VStr bytes _ -> sessionClosure (T.words (bytesText bytes))
        other -> throwEvalError ("expected the drvPaths as one string, got " <> typeName other)
  case (parsed, outcome) of
    (Left err, _) -> sequence [runTest shaped (Fail err)]
    (_, Left err) -> sequence [runTest removes (Fail err)]
    (Right groups, Right closure) -> do
      let pathsOf archive = concat [ugPaths group | group <- groups, ugArchive group == archive]
          archives = nub (map ugArchive groups)
          allPaths = concatMap ugPaths groups
          -- Each fetch's output, as a derivation names it in src or srcs,
          -- with the fetch's name, the archive's name.
          fetched =
            Map.fromList
              [ (storePathToText defaultStoreDir (doPath output), bytesText name)
              | drv <- Map.elems closure,
                drvBuilder drv == "builtin:fetchurl",
                Just name <- [Map.lookup "name" (drvEnv drv)],
                output <- drvOutputs drv
              ]
          variable name drv = bytesText <$> Map.lookup name (drvEnv drv)
          -- Each build that unpacks a fetched archive: the archive's name,
          -- the derivation's name, and the files the build removes, or
          -- Nothing where it removes none by either variable.
          unpacks =
            [ (archive, bytesText (fromMaybe "" (Map.lookup "name" (drvEnv drv))), T.words <$> removed)
            | drv <- Map.elems closure,
              let (sourcesKey, removedKey) = unpackKeys drv
                  removed = variable removedKey drv,
              srcs <- maybeToList (variable sourcesKey drv),
              archive <- mapMaybe (`Map.lookup` fetched) (T.words srcs)
            ]
          -- builtin:unpack names its archives in srcs and what it leaves
          -- out in omit; a stdenv build its archive in src and what its
          -- unpack phase removes in unusedPrebuilt.
          unpackKeys drv
            | drvBuilder drv == builtinUnpackBuilder = (envSrcs, envOmit)
            | otherwise = ("src", "unusedPrebuilt")
      sequence
        [ runTest shaped Pass,
          runTest "it lists these archives, with these many files in each" $
            assertEqual "archives" pinnedArchives [(archive, length (pathsOf archive)) | archive <- sort archives],
          runTest "each path is a file under its archive's top-level directory, by a path both unpackers read" $
            assertEqual "paths" [] [(path, fault) | path <- allPaths, Just fault <- [unusedPathFault path]],
          runTest "no file is listed twice" $
            assertEqual "listed twice" [] [path | (path, count) <- Map.toList (Map.fromListWith (+) [(path, 1 :: Int) | path <- allPaths]), count > 1],
          runTest "each group says why its files are unused, once" $
            assertEqual "groups with a reason given twice for one archive" [] [archive | archive <- archives, let whys = [ugWhy group | group <- groups, ugArchive group == archive], length whys /= length (nub whys)],
          runTest removes $
            assertEqual "builds that unpack a listed archive and do not remove its files" [] [(archive, name, files) | (archive, name, files) <- unpacks, archive `elem` archives, files /= Just (pathsOf archive)],
          runTest "a build that unpacks an archive the list does not name removes nothing" $
            assertEqual "builds that remove files of an unlisted archive" [] [(archive, name, files) | (archive, name, files) <- unpacks, archive `notElem` archives, maybe False (not . null) files],
          runTest "a build in the set unpacks each listed archive" $
            assertEqual "listed archives no build unpacks" [] [archive | archive <- archives, archive `notElem` [unpacked | (unpacked, _, _) <- unpacks]]
        ]
  where
    shaped :: Text
    shaped = "the list is groups of an archive, why its files are unused and their paths"
    removes :: Text
    removes = "each build that unpacks a listed archive removes exactly its files"
    packageDepth :: Int
    packageDepth = 3
    pinnedArchives :: [(Text, Int)]
    pinnedArchives =
      [ ("binutils-2.41.tar.xz", 7),
        ("binutils-with-gold-2.46.tar.bz2", 7),
        ("gcc-10.4.0.tar.xz", 53),
        ("gcc-16.2.0.tar.xz", 57),
        ("gcc-core-4.6.4.tar.gz", 4),
        ("stage0-pe32-a81c837.tar.gz", 1)
      ]

-- | The workflow whose jobs build one leg of the seed ladder, a job for each
-- stage, from the repository root.
ladderWorkflowPath :: FilePath
ladderWorkflowPath = ".github" </> "workflows" </> "ladder.yml"

-- | The package set's file as a workflow step names it.
packageSetFile :: Text
packageSetFile = "pkgs/windows/default.nix"

-- | What precedes the attribute path where a step builds from the set.
packageSetBuild :: Text
packageSetBuild = "build " <> packageSetFile <> " -A "

-- | The lines of a job of the workflow, after its key and up to the next
-- job's, or 'Nothing' where the workflow has no such job.
jobLines :: Text -> [Text] -> Maybe [Text]
jobLines jobId workflow = case dropWhile (/= jobKey) workflow of
  [] -> Nothing
  _ : rest -> Just (takeWhile (not . isJobKey) rest)
  where
    jobKey = "  " <> jobId <> ":"
    -- Under @jobs:@ a line indented by exactly two spaces is a job's key or
    -- a comment.
    isJobKey line = case T.unpack (T.take 3 line) of
      [' ', ' ', next] -> next /= ' ' && next /= '#'
      _ -> False

-- | The attribute paths a job's steps build from the package set, in the
-- order the steps first name them, read from the workflow's lines.  A step
-- names one outright, or through its loop's variable, alone or inside a
-- path, the loop being one @for NAME in WORD ...; do@ line.  A line that
-- runs @nova-nix eval@ reads the set and builds nothing.  A build spelled
-- any other way is an error and not a build passed over, so the test fails
-- on a step it cannot read where it would otherwise miss a rung.
jobPackageSetBuilds :: Text -> [Text] -> Either Text [Text]
jobPackageSetBuilds jobId workflow = case jobLines jobId workflow of
  Nothing -> Left ("the workflow has no job " <> jobId)
  Just job -> nub . concat <$> sequence (snd (mapAccumL buildsOn Nothing job))
  where
    -- Each line's builds, with the loop the line is in: the last for line
    -- at or above it.
    buildsOn loop line =
      let current = forLoop line <|> loop
       in (current, lineBuilds current line)
    forLoop line = case T.words line of
      "for" : name : "in" : items
        | (leading, [final, "do"]) <- break (";" `T.isSuffixOf`) items -> Just (name, leading ++ [T.dropEnd 1 final])
      _ -> Nothing
    lineBuilds loop line
      | "#" `T.isPrefixOf` T.stripStart line = Right []
      | (_, found) <- T.breakOn packageSetBuild line,
        not (T.null found) =
          maybe (unread line) Right (expand loop (T.filter (/= '"') (T.takeWhile isArgumentChar (T.drop (T.length packageSetBuild) found))))
      | evaluation `T.isInfixOf` line = Right []
      | packageSetFile `T.isInfixOf` line = unread line
      | otherwise = Right []
    isArgumentChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("._-$\"" :: String)
    -- The executable's path, which a step quotes, then the command.
    evaluation = "nova-nix.exe\" eval "
    -- The paths an argument names, or nothing where it is not a path and
    -- not the loop's variable in one.
    expand loop argument
      | T.null argument = Nothing
      | not ("$" `T.isInfixOf` argument) = Just [argument]
      | Just (name, items) <- loop,
        let variable = "$" <> name,
        variable `T.isInfixOf` argument,
        not ("$" `T.isInfixOf` T.replace variable "" argument) =
          Just [T.replace variable item argument | item <- items]
      | otherwise = Nothing
    unread line = Left ("a step of " <> jobId <> " builds from " <> packageSetFile <> " in a way this test does not read: " <> T.strip line)

-- | @pkgs\/windows\/rungs.nix@ against the CI jobs whose rungs it lists: each
-- stage's list is the attributes its job's steps build from the package
-- set, in the order the steps first name them, and each names a
-- derivation.  CI realises a stage's list before those steps from the
-- public cache in substitute mode, and in the next stage's job from the
-- stage's handoff, and fails on a listed rung that was built though the
-- cache holds it, so a rung a step builds and the list lacks is one those
-- checks never see.
testWindowsRungs :: IO [Bool]
testWindowsRungs = do
  putStrLn "pkgs/rungs"
  cwd <- Dir.getCurrentDirectory
  storeDir <- evalNixIOStoreDir
  workflow <- try (BS.readFile ladderWorkflowPath)
  searchPaths <- parseNixPath (TE.encodeUtf8 (T.pack (cwd </> "data")))
  st <- newEvalStateWith testLogger unrestrictedPolicy searchPaths (testSessionStore storeDir) storeDir cwd
  let windows = cwd </> "pkgs" </> "windows"
      source =
        T.concat
          [ "let pkgs = import ",
            nixQuotedPath windows,
            "; rungs = import ",
            nixQuotedPath (windows </> "rungs.nix"),
            "; stages = builtins.attrNames rungs;",
            " select = path: builtins.foldl' (set: name: set.${name}) pkgs (builtins.filter builtins.isString (builtins.split \"[.]\" path));",
            " isDerivation = path: let value = select path; in builtins.isAttrs value && (value.type or null) == \"derivation\";",
            " in builtins.concatStringsSep \" \" (builtins.concatMap (stage: [ stage ] ++ rungs.${stage} ++ [ \"",
            stageEnd,
            "\" ]) stages ++ builtins.filter (path: !(isDerivation path)) (builtins.concatMap (stage: rungs.${stage}) stages))"
          ]
      built jobId = case workflow of
        Left (err :: IOException) -> Left (T.pack (ladderWorkflowPath <> ": " <> displayException err))
        Right bytes -> jobPackageSetBuilds jobId (T.lines (bytesText bytes))
  outcome <- case parseNix cwd testOrigin (TE.encodeUtf8 source) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st $ do
      value <- evalParsed (pure (evalBaseEnv st)) parsed
      case value of
        VStr bytes _ -> pure (stageLists (T.words (bytesText bytes)))
        other -> throwEvalError ("expected the stages as one string, got " <> typeName other)
  case outcome of
    Left err -> sequence [runTest lists (Fail err)]
    Right (stages, notDerivations) -> do
      let rungsOf stage = fromMaybe [] (lookup stage stages)
      sequence $
        [ runTest lists $
            assertEqual "stages" (sort (map fst stageJobs)) (map fst stages),
          runTest "every rung is a derivation of the package set" $
            assertEqual "not derivations" [] (nub notDerivations),
          runTest "each stage's list reaches its last rung" $
            assertEqual "rungs missing" [] [rung | (stage, rung) <- knownRungs, rung `notElem` rungsOf stage]
        ]
          ++ [ runTest ("the " <> stage <> " stage's rungs are what " <> jobId <> " builds from the package set, in order") $
                 either Fail (\named -> assertEqual "rungs" named (rungsOf stage)) (built jobId)
             | (stage, jobId) <- stageJobs
             ]
  where
    lists :: Text
    lists = "rungs.nix lists the ladder's stages"
    -- Each stage of rungs.nix with the job that builds its rungs.
    stageJobs :: [(Text, Text)]
    stageJobs =
      [ ("mes", "mes-windows"),
        ("tinycc", "tinycc-windows"),
        ("gcc46", "gcc46-windows"),
        ("gcc46-cxx", "gcc46-cxx-windows"),
        ("gcc10", "gcc10-windows"),
        ("gcc-latest", "gcc-latest-windows"),
        ("x86_64", "x86_64-windows"),
        ("gcc-x86_64", "gcc-x86_64-windows"),
        ("native-x86_64", "native-x86_64-windows"),
        ("stdenv", "stdenv-windows"),
        ("bash", "bash-windows")
      ]
    -- The rung each stage ends on, so that a workflow read as building
    -- nothing does not pass against an empty list.
    knownRungs :: [(Text, Text)]
    knownRungs = [("mes", "mes.libc"), ("tinycc", "seedStdenv.applets"), ("gcc46", "gcc46"), ("gcc46-cxx", "gcc46-cxx"), ("gcc10", "mingw-w64-crt-latest"), ("gcc-latest", "gcc-latest"), ("x86_64", "mingw-w64-crt-x86_64"), ("gcc-x86_64", "gcc-x86_64"), ("native-x86_64", "gcc-native-x86_64"), ("stdenv", "stdenv.cc"), ("bash", "bash")]
    -- What ends a stage's rungs in the string the expression returns: no
    -- attribute path is spelled so.
    stageEnd :: Text
    stageEnd = "|"
    -- The stages with their rungs, then the words after the last stage.
    stageLists :: [Text] -> ([(Text, [Text])], [Text])
    stageLists listed = case break (== stageEnd) listed of
      (stage : rungs, _ : rest) -> let (stages, others) = stageLists rest in ((stage, rungs) : stages, others)
      (others, _) -> ([], others)

-- | @ladder.yml@'s Stdenv job against the Rust program it builds, so that a
-- change to a rung under the native toolchain is shown to still link Rust,
-- where the toolchain is built.  The job builds @test\/data\/rust.nix@'s
-- checks after it hands its store to the Bash stage, so that stage's
-- handoff does not carry the Rust toolchain, and before the check of its
-- audit of the processes it started, which then covers the build; it
-- compares what the program prints with @rust-checks-answer.txt@; and it
-- holds the program to naming neither the store directory nor its build
-- directory, as it holds GNU Hello.
testRustLadderStep :: IO [Bool]
testRustLadderStep = do
  putStrLn "pkgs/rust-ladder"
  workflow <- try (BS.readFile ladderWorkflowPath)
  let outcome = case workflow of
        Left (err :: IOException) -> Left (T.pack (ladderWorkflowPath <> ": " <> displayException err))
        Right bytes -> maybe (Left ("the workflow has no job " <> stdenvJob)) Right (jobLines stdenvJob (T.lines (bytesText bytes)))
      -- Each line the job runs, without its comments.
      commands = filter (not . T.isPrefixOf "#" . T.stripStart)
      position needle job = findIndex (needle `T.isInfixOf`) (commands job)
      check job = case [needle | needle <- steps, isNothing (position needle job)] of
        [] -> assertEqual "the order of the handoff's push, the Rust build, the check of its names and the audit's check" True (inOrder (mapMaybe (`position` job) steps))
        missing -> Fail ("the job has no line with " <> T.intercalate ", " missing)
  sequence
    [ runTest "the Stdenv job builds the Rust checks, and checks that the program names no store or build directory, between its push to the Bash stage's handoff and its audit's check" $
        either Fail check outcome,
      runTest "it compares what the program prints with rust-checks-answer.txt" $
        either Fail (assertEqual "lines naming the answer" True . any (answerFile `T.isInfixOf`) . commands) outcome
    ]
  where
    stdenvJob :: Text
    stdenvJob = "stdenv-windows"
    answerFile :: Text
    answerFile = "test/data/rust-checks-answer.txt"
    -- The lines that bound the build, and the build and the check of the
    -- names in its program, in the order they run.
    steps :: [Text]
    steps = ["--compression zstd --all", "build test/data/rust.nix -A checks", "no-build-path.sh checks", "process-audit.sh check"]
    inOrder :: [Int] -> Bool
    inOrder positions = and (zipWith (<) positions (drop 1 positions))

-- | The workflows' directory, from the repository root.
workflowsDir :: FilePath
workflowsDir = ".github" </> "workflows"

-- | The values the lines of a workflow give a key as literals: @KEY: VALUE@,
-- the value bare or quoted.  An expression or an empty value is none.
literalValues :: Text -> [Text] -> [Text]
literalValues key = mapMaybe value
  where
    prefix = key <> ":"
    value line = T.stripPrefix prefix (T.stripStart line) >>= literal . T.dropAround (`elem` ("\"'" :: String)) . T.strip
    literal text
      | T.null text || "${{" `T.isPrefixOf` text = Nothing
      | otherwise = Just text

-- | The versions a line names as an @ormolu-VERSION@ package id: the digits
-- and dots after each @ormolu-@ that a digit follows.
ormoluVersions :: Text -> [Text]
ormoluVersions line =
  [ version
  | (_, after) <- T.breakOnAll ormoluPrefix line,
    let version = T.takeWhile (\c -> isDigit c || c == '.') (T.drop (T.length ormoluPrefix) after),
    maybe False (isDigit . fst) (T.uncons version)
  ]
  where
    ormoluPrefix = "ormolu-"

-- | The values that workflows spell in more than one place, and that have
-- to agree.  GHC's version is in every haskell-actions/setup step, and
-- ormolu's in CI's Ormolu job and in caches.yml: caches.yml saves the
-- caches the other workflows restore under keys that name these versions,
-- so a bump that missed it would leave every one of them unsaved.  The
-- public cache's address and signing key are the CACHE_URL and
-- CACHE_PUBLIC_KEY of CI, Seed ladder and Public cache, whose jobs take
-- from the cache or publish to it, and a cache move or a key rotation
-- that missed one would leave that workflow's jobs asking the old address
-- or trusting the old key.  Each value has one spelling, and the
-- workflows known to name it are among those found naming it, so a
-- reading that finds nothing fails.
testWorkflowSpellings :: IO [Bool]
testWorkflowSpellings = do
  putStrLn "ci/spellings"
  outcome <- try $ do
    names <- Dir.listDirectory workflowsDir
    let workflows = sort [name | name <- names, ".yml" `T.isSuffixOf` T.pack name]
    traverse (\name -> (,) name . T.lines . bytesText <$> BS.readFile (workflowsDir </> name)) workflows
  case outcome of
    Left (err :: IOException) -> sequence [runTest "the workflows read" (Fail (T.pack (workflowsDir <> ": " <> displayException err)))]
    Right workflows ->
      let code = [(name, line) | (name, ls) <- workflows, line <- ls, not ("#" `T.isPrefixOf` T.stripStart line)]
          ghc = [(name, version) | (name, line) <- code, version <- literalValues "ghc-version" [line]]
          ormolu =
            [(name, version) | (name, line) <- code, version <- ormoluVersions line]
              ++ [(name, version) | (name, line) <- code, version <- literalValues "ORMOLU_VERSION" [line]]
          cacheUrl = [(name, url) | (name, line) <- code, url <- literalValues "CACHE_URL" [line]]
          cacheKey = [(name, key) | (name, line) <- code, key <- literalValues "CACHE_PUBLIC_KEY" [line]]
       in sequence
            [ runTest "every workflow names one GHC version, ci.yml and caches.yml among them" $
                oneSpelling "GHC's version" ["caches.yml", "ci.yml"] ghc,
              runTest "every workflow names one ormolu version, ci.yml and caches.yml among them" $
                oneSpelling "ormolu's version" ["caches.yml", "ci.yml"] ormolu,
              runTest "every workflow names one public cache address, ci.yml, public-cache.yml and seed-ladder.yml among them" $
                oneSpelling "the public cache's address" cacheWorkflows cacheUrl,
              runTest "every workflow names one public cache key, ci.yml, public-cache.yml and seed-ladder.yml among them" $
                oneSpelling "the public cache's key" cacheWorkflows cacheKey
            ]
  where
    cacheWorkflows :: [FilePath]
    cacheWorkflows = ["ci.yml", "public-cache.yml", "seed-ladder.yml"]
    oneSpelling :: Text -> [FilePath] -> [(FilePath, Text)] -> TestResult
    oneSpelling value known found = case ([name | name <- known, name `notElem` map fst found], nub (map snd found)) of
      ([], [_]) -> Pass
      ([], _) -> Fail (value <> " is spelled more than one way: " <> T.pack (show found))
      (missing, _) -> Fail (value <> " is named in none of " <> T.pack (show missing))

-- | The workflow whose jobs the gate judges.
ciWorkflowPath :: FilePath
ciWorkflowPath = workflowsDir </> "ci.yml"

-- | The script that gives the gate's verdict and names the jobs a light pull
-- request may skip.
gateScriptPath :: FilePath
gateScriptPath = ".github" </> "tier" </> "gate.sh"

-- | The id of the job in @ci.yml@ that the gate is, the one check branch
-- protection requires of the workflow.
gateJob :: Text
gateJob = "ci-passed"

-- | The id of the job in @ci.yml@ that classifies a pull request as light or
-- full, and that the jobs it gates read to skip themselves on a light one.
tierJob :: Text
tierJob = "tier"

-- | The jobs of @ci.yml@ that the gate does not need, because no check
-- requires them: the sandboxed builds, the Rust jobs, the merge queue's
-- verdict, and the gate itself.
notRequiredJobs :: [Text]
notRequiredJobs = ["sandboxed-build", "rust-windows", "merge-queue-verdict", gateJob]

-- | The status functions that let a job's own condition replace GitHub's
-- default one, which skips a job when any job before it in its chain was
-- skipped or failed.
statusFunctions :: [Text]
statusFunctions = ["always()", "!cancelled()"]

-- | What the condition of a job that the tier job gates holds, so that a
-- light pull request skips it.
skipsOnLight :: Text
skipsOnLight = "needs." <> tierJob <> ".outputs.tier != 'light'"

-- | What a workflow reads to tell a draft pull request: the gate's job
-- condition must not name it, and a step that fails the job on a draft
-- must.
draftCondition :: Text
draftCondition = "github.event.pull_request.draft"

-- | The start of the line of @gate.sh@ that lists the jobs a light pull
-- request skips, and the end of it.
lightSkipsOpen, lightSkipsClose :: Text
lightSkipsOpen = "readonly LIGHT_SKIPS=\""
lightSkipsClose = "\""

-- | A line of a workflow at the indent of a job's key: two spaces, then
-- something other than a space or a comment.
atJobIndent :: Text -> Bool
atJobIndent line = case T.uncons <$> T.stripPrefix "  " line of
  Just (Just (c, _)) -> c /= ' ' && c /= '#'
  _ -> False

-- | The job a line of a workflow opens: a key two spaces in, with nothing
-- after its colon.
jobIdOf :: Text -> Maybe Text
jobIdOf line = do
  rest <- T.stripPrefix "  " line
  name <- T.stripSuffix ":" rest
  if not (T.null name) && T.all isJobIdChar name then Just name else Nothing
  where
    isJobIdChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '-' || c == '_'

-- | The jobs of a workflow, each with the lines under its key, in the order
-- the workflow has them.  A line at a job key's indent that is not a plain
-- key fails the reading, so a job whose key carries a comment cannot fold its
-- lines into the job before it.
workflowJobs :: [Text] -> Either Text [(Text, [Text])]
workflowJobs = go . drop 1 . dropWhile (/= "jobs:")
  where
    go [] = Right []
    go (line : rest)
      | not (atJobIndent line) = go rest
      | otherwise = case jobIdOf line of
          Nothing -> Left (T.pack ciWorkflowPath <> " has a line where a job's key goes that is no plain name and colon, so this test cannot tell which job follows: " <> line)
          Just name -> let (body, others) = break atJobIndent rest in ((name, body) :) <$> go others

-- | The jobs a job's @needs@ names: none when it has no @needs@, and a
-- failure naming the job when they are not a list on one line.
jobNeeds :: Text -> [Text] -> Either Text [Text]
jobNeeds name body = case [line | line <- body, "    needs:" `T.isPrefixOf` line] of
  [] -> Right []
  [line] -> case T.stripPrefix "    needs: [" line >>= T.stripSuffix "]" of
    Just inner -> Right (filter (not . T.null) (map T.strip (T.splitOn "," inner)))
    Nothing -> Left (unreadable line)
  line : _ -> Left (unreadable line)
  where
    unreadable line = T.pack ciWorkflowPath <> " gives the needs of job " <> name <> " in a form this test cannot read, so write them as a list on one line: " <> T.strip line

-- | A job's own condition, when its @if@ is on one line.
jobCondition :: [Text] -> Maybe Text
jobCondition body = listToMaybe [rest | line <- body, Just rest <- [T.stripPrefix "    if: " line]]

-- | The jobs that need a job, directly or through the jobs that need it,
-- given each job's direct needs.
transitiveDependents :: [(Text, [Text])] -> Text -> Set.Set Text
transitiveDependents needsOf root = grow Set.empty
  where
    grow found
      | next == found = found
      | otherwise = grow next
      where
        next = Set.fromList [job | (job, needs) <- needsOf, any (\need -> need == root || need `Set.member` found) needs]

-- | The jobs @gate.sh@ lists as the ones a light pull request skips.
lightSkips :: [Text] -> Maybe [Text]
lightSkips gateLines =
  listToMaybe
    [ T.words inner
    | line <- gateLines,
      Just rest <- [T.stripPrefix lightSkipsOpen line],
      Just inner <- [T.stripSuffix lightSkipsClose rest]
    ]

-- | What @ci.yml@ must hold of the gate, against what @gate.sh@ lists, each
-- check with its name.  The gate reads the result of each job it needs, and
-- only of those, so a job that it leaves out can fail and merge.  The tier
-- job is skipped on every event but a pull request, and GitHub skips a job
-- whose ancestor was skipped, so every job after it must state a status
-- function of its own, and the gate must list each of those it needs as one
-- a light pull request skips, or it fails a light pull request that skipped
-- one.  A job that names the tier job in its needs must skip itself on a
-- light tier: the gate accepts the skip of every job after the tier job, so
-- a job that needs it only to read it would have a skip accepted that
-- nothing intends.  The gate fails on a draft rather than skipping, since
-- a skipped required check counts as passed.
ciGateChecks :: [Text] -> [Text] -> Either Text [(Text, TestResult)]
ciGateChecks ciLines gateLines = do
  jobs <- workflowJobs ciLines
  needsOf <- traverse (\(name, body) -> (,) name <$> jobNeeds name body) jobs
  let ids = map fst jobs
      gateNeeds = fromMaybe [] (lookup gateJob needsOf)
      following = transitiveDependents needsOf tierJob
      conditionHolds holds job = maybe False holds (lookup job jobs >>= jobCondition)
      stated = conditionHolds (\condition -> any (`T.isInfixOf` condition) statusFunctions)
      ciFile = T.pack ciWorkflowPath
      gateFile = T.pack gateScriptPath
  pure
    [ ( "ci.yml has the gate and the tier job",
        namesNone ("jobs " <> ciFile <> " lacks") [job | job <- [gateJob, tierJob], job `notElem` ids]
      ),
      ( "every job of ci.yml is a need of the gate or is named as not required",
        namesNone ("jobs of " <> ciFile <> " that the gate does not need and nothing exempts") [job | job <- ids, job `notElem` gateNeeds, job `notElem` notRequiredJobs]
      ),
      ( "the gate's needs and the jobs named as not required are jobs of ci.yml",
        namesNone ("names that are no job of " <> ciFile) [name | name <- gateNeeds ++ notRequiredJobs, name `notElem` ids]
      ),
      ( "the gate runs whatever the jobs it needs did",
        if conditionHolds (T.isInfixOf "always()") gateJob
          then Pass
          else Fail ("the " <> gateJob <> " job of " <> ciFile <> " has no always() in its if, so GitHub skips it, and a skipped gate counts as passed, whenever a job it needs failed or was skipped")
      ),
      ( "every job after the tier job states a status function of its own",
        namesNone ("jobs of " <> ciFile <> " that need the tier job, directly or through another job, and have no always() or !cancelled() in an if on one line, so GitHub skips them whenever the tier job is skipped") [job | job <- ids, job `Set.member` following, not (stated job)]
      ),
      ( "every job that needs the tier job skips on a light tier",
        namesNone ("jobs of " <> ciFile <> " that need the tier job and have no " <> skipsOnLight <> " in an if on one line, so the gate, which accepts the skip of every job after the tier job on a light pull request, would accept a skip of them that nothing intends") [job | (job, needs) <- needsOf, job /= gateJob, tierJob `elem` needs, not (conditionHolds (T.isInfixOf skipsOnLight) job)]
      ),
      ( "the gate fails on a draft rather than skipping",
        case lookup gateJob jobs of
          Nothing -> Fail ("the " <> gateJob <> " job of " <> ciFile <> " is missing")
          Just body
            | conditionHolds (T.isInfixOf draftCondition) gateJob ->
                Fail ("the " <> gateJob <> " job of " <> ciFile <> " skips a draft in its if, and a skipped gate counts as passed, so a draft marked ready for review could be queued before its new run reports")
            | not (any (T.isInfixOf ("if: ${{ " <> draftCondition <> " }}")) body) ->
                Fail ("the " <> gateJob <> " job of " <> ciFile <> " has no step that fails it on a draft")
            | otherwise -> Pass
      ),
      ( "the gate lists as skipped on a light pull request the jobs it needs that follow the tier job",
        case lightSkips gateLines of
          Nothing -> Fail (gateFile <> " has no line " <> lightSkipsOpen <> "JOB JOB ..." <> lightSkipsClose <> " listing the jobs a light pull request skips")
          Just listed ->
            let expected = Set.intersection following (Set.fromList gateNeeds)
                found = Set.fromList listed
             in if expected == found
                  then Pass
                  else
                    Fail
                      ( gateFile
                          <> " lists the jobs a light pull request skips differently from the jobs that follow the tier job in "
                          <> ciFile
                          <> " and that the gate needs"
                          <> "; missing: "
                          <> renderNames (Set.toList (Set.difference expected found))
                          <> "; no such job after the tier job: "
                          <> renderNames (Set.toList (Set.difference found expected))
                      )
      )
    ]
  where
    namesNone :: Text -> [Text] -> TestResult
    namesNone what found = if null found then Pass else Fail (what <> ": " <> T.intercalate ", " found)
    renderNames :: [Text] -> Text
    renderNames names = if null names then "none" else T.intercalate ", " names

-- | The lines of a file, or what is wrong with reading it.
readLinesOf :: FilePath -> IO (Either Text [Text])
readLinesOf path = do
  outcome <- try (BS.readFile path)
  pure $ case outcome of
    Left (err :: IOException) -> Left (T.pack path <> " cannot be read: " <> T.pack (displayException err))
    Right bytes -> Right (T.lines (bytesText bytes))

-- | The workflow holds the gate to account for every job, and the script
-- agrees with it on which jobs a light pull request skips.
testCiGate :: IO [Bool]
testCiGate = do
  putStrLn "ci/gate"
  ci <- readLinesOf ciWorkflowPath
  gate <- readLinesOf gateScriptPath
  case (,) <$> ci <*> gate >>= uncurry ciGateChecks of
    Left err -> sequence [runTest "ci.yml and gate.sh can be read for the gate's checks" (Fail err)]
    Right checks -> traverse (uncurry runTest) checks
