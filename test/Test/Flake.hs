{-# LANGUAGE LambdaCase #-}

-- | Flakes: what a @flake.nix@ says, and the value of a flake over its lock
-- file.
module Test.Flake
  ( testFlakeFiles,
    testCallFlake,
    testGetFlake,
    testFlakeTree,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (for_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isSuffixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Builtins (parseNixPath)
import Nix.Eval (Env, EvalPolicy (..), MonadEval (..), NixValue (..), deferApply, evalParsed, evaluated, fetchInput, force, inputStep, resultAsJson, sessionNames, unrestrictedPolicy)
import Nix.Eval.CRegion (Regions (..))
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.IO (EvalIO, SessionSettings (..), evalBaseEnv, newEvalStateWith, runEvalIO, withEvalSession)
import Nix.Eval.Policy (ForgeArchives (..), PathRules (..), hostPathRules)
import Nix.Eval.Print (Forcing (..))
import Nix.Eval.TreeFile (pathOfTree)
import Nix.Eval.TreePath (SourceTree (..), treeDirectory, treeRoot)
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Expr.Resolve (staticGlobalNames)
import Nix.Fetch.Attrs (AttrValue (..), Attrs, attrsJson)
import Nix.Fetch.Input (FetchedInput (..), InputContext (..), TreeRequirement (..), narHashText)
import Nix.Fetch.Url (runChecked)
import Nix.Flake.Call (FlakePlace (..), FlakeTree (..), callFlake)
import Nix.Flake.File (ConfigSetting (..), FlakeFile (..), FlakeInput (..), FlakeSetting (..), FlakeSource (..), InputSource (..), readFlakeFile)
import Nix.Flake.Lock (InputPath (..), LockFile, inputPathText, lockNodes, nodeKeyText, parseInputPath, readLockFile)
import Nix.Flake.Open (FlakeLocation (..), OpenFlake (..), TreeOrigin (..), fetchFlake, flakeSettings)
import Nix.Flake.Ref (FlakeRef (..), flakeRefAttrs, flakeRefFromAttrs, parseFlakeRef)
import Nix.Flake.Registry (RegistryKind (..), globalRegistrySource)
import Nix.Hash (bytesToHexText, sha256Digest)
import Nix.Host (Host (..))
import Nix.Json (Json (..), renderJson)
import Nix.Parser (Parse (..), SourceOrigin (..), parseNix, parseNixWithScope)
import Nix.Pc.AnyCase (namesNoWindowsFile)
import Nix.Store.Path (StoreDir (..))
import System.Directory (createDirectoryIfMissing, createDirectoryLink, createFileLink, doesFileExist, getTemporaryDirectory)
import qualified System.Directory as Dir
import System.FilePath (dropDrive, takeDirectory, (</>))
import Test.Harness (TestResult (..), andThen, assertEqual, assertRight, evalNixIOStoreDir, fileUrlOf, fixtureGit, forceRemoveIfExists, makeGitFixture, parseErrorTag, purePolicy, quickCheckPassesOver, runTest, runTestM, symlinksAvailable, testBaseDir, testLogger, testOrigin, testSessionStore, textLogger, urlPathOf)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Reading a flake.nix
-- ---------------------------------------------------------------------------

-- | What a @flake.nix@ of this text says, in the directory given of a tree
-- that messages call @\<tree\>@.
readFlakeIn :: Text -> Text -> IO (Either Text FlakeFile)
readFlakeIn features = readFlakeAt features "/tree"

readFlakeAt :: Text -> Text -> Text -> IO (Either Text FlakeFile)
readFlakeAt features directory source = do
  storeDir <- evalNixIOStoreDir
  st <- newEvalStateWith testLogger unrestrictedPolicy {epExperimentalFeatures = parseFeatures (TE.encodeUtf8 features)} [] (testSessionStore storeDir) storeDir testBaseDir
  case parseResult (parseNix PosixHost (T.unpack directory) (SourceFile (directory <> "/flake.nix")) (TE.encodeUtf8 source)) of
    Left err -> pure (Left (parseErrorTag <> T.pack (show err)))
    Right parsed ->
      runEvalIO st $
        evalParsed (pure (evalBaseEnv st)) parsed >>= \case
          VAttrs set -> do
            inTree <- pathOfTree tree (treeDirectory hostPathRules) (fromMaybe directory (T.stripPrefix (stRoot tree) directory))
            readFlakeFile (FlakeSource "path:/given" tree inTree) set
          other -> throwEvalError ("no set: " <> T.pack (show other))
  where
    tree = SourceTree "/tree" "<tree>"

-- | What a @flake.nix@ says with flakes on.
readFlake :: Text -> IO (Either Text FlakeFile)
readFlake = readFlakeIn "flakes"

-- | A @flake.nix@ with these attributes beside outputs that take nothing.
flakeOf :: Text -> Text
flakeOf attributes = "{ " <> attributes <> " outputs = _: { }; }"

-- | An input from what its attributes read as, a flake with no overrides.
inputFrom :: Attrs -> (Maybe Attrs, Bool)
inputFrom attrs = (Just attrs, True)

-- | Attributes of strings.
strings :: [(Text, ByteString)] -> Attrs
strings = Map.fromList . map (fmap AttrString)

-- | The attributes an input's reference reads as, when it has one, and
-- whether the input is a flake.
summary :: FlakeInput -> (Maybe Attrs, Bool)
summary input = (attrs, fiIsFlake input)
  where
    attrs = case fiSource input of
      Just (FromReference ref) -> Just (flakeRefAttrs ref)
      _ -> Nothing

-- | A @flake.nix@ read, and what it is refused for.
testFlakeFiles :: IO [Bool]
testFlakeFiles = do
  putStrLn "flake/file"
  pathRoundTrip <- quickCheckPassesOver 200 $ QC.forAll genInputPath $ \path -> parseInputPath (TE.encodeUtf8 (inputPathText path)) == Right path
  relativePaths <- quickCheckPassesOver 200 $ QC.forAll genPlace $ \(directory, written) -> QC.ioProperty $ do
    let place = canonPathValue (directory <> "/" <> written)
        inTree = place == "/tree" || "/tree/" `T.isPrefixOf` place
    result <- readFlakeAt "flakes" directory (flakeOf ("inputs.a.url = " <> written <> ";"))
    pure $ case result of
      Right flake
        | Just (AttrString relative) <- Map.lookup "a" (ffInputs flake) >>= fst . summary >>= Map.lookup "path" -> inTree && canonPathValue (directory <> "/" <> TE.decodeUtf8 relative) == place
      Left message -> not inTree && "must be in the same source tree" `T.isInfixOf` message
      _ -> False
  let inputsOf expected source = (\result -> assertEqual "inputs" (Right (Map.fromList expected)) (Map.map summary . ffInputs <$> result)) <$> readFlake source
      refused message source = assertEqual "refusal" (Left message) . fmap ffInputs <$> readFlake source
      github = strings [("type", "github"), ("owner", "o"), ("repo", "r")]
      indirect name = strings [("type", "indirect"), ("id", name)]
  sequence
    [ runTestM "a flake's description, inputs and settings are read" $ do
        result <- readFlake "{ description = \"d\"; inputs.a.url = \"github:o/r\"; outputs = { self, a }: throw \"called\"; nixConfig = { s = \"x\"; n = 3; b = true; l = [ \"p\" \"q\" ]; e = [ ]; }; }"
        pure . assertRight "flake" result $ \flake ->
          assertEqual "description" (Just "d") (ffDescription flake)
            `andThen` assertEqual "inputs" (Map.fromList [("a", inputFrom github)]) (Map.map summary (ffInputs flake))
            `andThen` assertEqual "config" (Map.map SettingValue (Map.fromList [("s", ConfigString "x"), ("n", ConfigInt 3), ("b", ConfigBool True), ("l", ConfigStrings ["p", "q"]), ("e", ConfigStrings [])])) (ffConfig flake),
      runTestM "an argument of the outputs function is an input the registries know by its name, unless the inputs have it" $
        inputsOf [("a", inputFrom github), ("nixpkgs", inputFrom (indirect "nixpkgs"))] "{ inputs.a.url = \"github:o/r\"; outputs = args@{ self, a, nixpkgs ? null, ... }: { }; }",
      runTestM "an input nothing is said of has no reference, and one that is no flake may name a file" $
        inputsOf
          [("a", (Nothing, True)), ("b", (Just (strings [("type", "file"), ("url", "https://example.org/x.txt")]), False)), ("c", inputFrom (strings [("type", "tarball"), ("url", "https://example.org/x.txt")]))]
          (flakeOf "inputs = { a = { }; b = { flake = false; url = \"https://example.org/x.txt\"; }; c.url = \"https://example.org/x.txt\"; };"),
      runTestM "an input may be given by the attributes of its reference" $
        inputsOf
          [("a", inputFrom (Map.union (strings [("type", "git"), ("url", "https://example.org/r"), ("dir", "d")]) (Map.fromList [("shallow", AttrBool True), ("revCount", AttrInt 7)])))]
          (flakeOf "inputs.a = { type = \"git\"; url = \"https://example.org/r\"; dir = \"d\"; shallow = true; revCount = 7; };"),
      runTestM "an input given the path of a network share by its attributes is refused on Windows alone" $ do
        let source = flakeOf "inputs.a = { type = \"path\"; path = \"\\\\\\\\server\\\\share\"; };"
        if hostPathRules == WindowsPaths
          then either (\message -> if "names a network share or a device" `T.isInfixOf` message then Pass else Fail message) (const (Fail "read")) <$> readFlake source
          else inputsOf [("a", inputFrom (strings [("type", "path"), ("path", "\\\\server\\share")]))] source,
      runTestM "a relative path input keeps its path, as a string or as a path value" $
        inputsOf
          [("a", inputFrom (strings [("type", "path"), ("path", "./x")])), ("b", inputFrom (strings [("type", "path"), ("path", "./x"), ("dir", "y")])), ("c", inputFrom (strings [("type", "path"), ("path", "x/y")])), ("d", inputFrom (strings [("type", "path"), ("path", ".")]))]
          (flakeOf "inputs = { a.url = \"path:./x\"; b.url = \"./x?dir=y\"; c.url = ./x/y; d.url = ./.; };"),
      runTestM "an input follows another, and overrides the inputs of its own, however deep" $ do
        result <- readFlake (flakeOf "inputs = { a.follows = \"b/c\"; b.inputs = { c.url = \"github:o/r\"; d.inputs.e.follows = \"\"; }; };")
        let input origin overrides = FlakeInput origin True (Map.fromList overrides)
        pure . assertRight "flake" result $ \flake ->
          assertEqual
            "follows"
            (Map.fromList [("a", Just (FromInput (InputPath ["b", "c"]))), ("b", Nothing)])
            (Map.map fiSource (ffInputs flake))
            `andThen` assertEqual "override" (Just (inputFrom github)) (fmap summary (Map.lookup "c" . fiOverrides =<< Map.lookup "b" (ffInputs flake)))
            `andThen` assertEqual "deeper" (Just (input Nothing [("e", input (Just (FromInput (InputPath []))) [])])) (Map.lookup "d" . fiOverrides =<< Map.lookup "b" (ffInputs flake)),
      runTestM "a flake says how its own tree is fetched as its self input" $ do
        result <- readFlake (flakeOf "inputs.self = { submodules = true; lfs = false; };")
        pure . assertRight "flake" result $ \flake ->
          assertEqual "self" (Map.fromList [("submodules", AttrBool True), ("lfs", AttrBool False)]) (ffSelfAttrs flake)
            `andThen` assertEqual "inputs" Map.empty (Map.map summary (ffInputs flake)),
      runTestM "public keys may be a list, held as its JSON, with verified-fetches on" $ do
        let source = flakeOf "inputs.a = { type = \"git\"; url = \"https://example.org/r\"; publicKeys = [ { type = \"ssh-rsa\"; key = \"k\"; } ]; };"
        on <- readFlakeIn "flakes verified-fetches" source
        off <- readFlake source
        let keys flake = Map.lookup "a" (ffInputs flake) >>= fst . summary >>= Map.lookup "publicKeys"
        pure $
          assertEqual "on" (Right (Just (AttrString "[{\"key\":\"k\",\"type\":\"ssh-rsa\"}]"))) (keys <$> on)
            `andThen` assertEqual "off" (Left "experimental Nix feature 'verified-fetches' is disabled; add '--extra-experimental-features verified-fetches' to enable it") (ffDescription <$> off),
      runTestM "a value that takes a computation is refused where it is" $
        refused "expected a string but got a thunk at <tree>/flake.nix:1:3" (flakeOf "description = \"a\" + \"b\";"),
      runTestM "a string that interpolates is no string" $
        refused "expected a string or a path but got a thunk at <tree>/flake.nix:1:3" (flakeOf "inputs.a.url = \"github:${\"o\"}/r\";"),
      runTestM "a set with a dynamic name is no set" $
        refused "expected a set but got a thunk at <tree>/flake.nix:1:3" (flakeOf "inputs = { ${\"a\" + \"b\"}.url = \"github:o/r\"; };"),
      runTestM "the names of the file's own set and the overrides of a recursive set are worked out, as those of any set are" $ do
        named <- inputsOf [("a", inputFrom github)] "{ ${\"in\" + \"puts\"}.a.url = \"github:o/r\"; ${\"out\" + \"puts\"} = _: { }; }"
        overridden <- inputsOf [("__overrides", (Nothing, True)), ("a", inputFrom github)] (flakeOf "inputs = rec { a = { }; __overrides = { a.url = \"github:o/r\"; __overrides = { }; }; };")
        ran <- readFlake (flakeOf "nixConfig = rec { __overrides = throw \"ran\"; };")
        pure (named `andThen` overridden `andThen` (if either ("ran" `T.isInfixOf`) (const False) ran then Pass else Fail (T.pack (show ran)))),
      runTestM "a variable stands for the value it names, and for nothing where that takes a computation" $ do
        -- A variable stands for a name whose symbol is older than its own, and
        -- the tests share one table of symbols, so no other test has these.
        shared <- inputsOf [("lender", inputFrom github), ("borrower", inputFrom github)] (flakeOf "inputs = rec { lender.url = \"github:o/r\"; borrower = lender; };")
        applied <- refused "expected a set but got a thunk at <tree>/flake.nix:1:18" (flakeOf "inputs = rec { a = (x: x) { }; };")
        pure (shared `andThen` applied),
      runTestM "a value of the wrong type is refused in its attribute's words" $ do
        results <-
          sequence
            [ refused "expected a string but got an integer at <tree>/flake.nix:1:3" (flakeOf "description = 1;"),
              refused "expected a set but got a list at <tree>/flake.nix:1:3" (flakeOf "inputs = [ ];"),
              refused "expected a set but got a string at <tree>/flake.nix:1:3" (flakeOf "inputs.a = \"github:o/r\";"),
              refused "expected a Boolean but got a string at <tree>/flake.nix:1:3" (flakeOf "inputs.a.flake = \"no\";"),
              refused "expected a string but got a path at <tree>/flake.nix:1:3" (flakeOf "inputs.a.follows = ./b;"),
              refused "expected a function but got a set at <tree>/flake.nix:1:3" "{ outputs = { }; }",
              refused "expected a function but got a thunk at <tree>/flake.nix:1:3" "{ outputs = import ./outputs.nix; }",
              refused "expected a set but got a function at <tree>/flake.nix:1:3" (flakeOf "nixConfig = map;")
            ]
        pure (foldr andThen Pass results),
      runTestM "outputs that are a builtin take no input" $
        inputsOf [] "{ outputs = map; }",
      runTestM "an attribute no reference has is refused" $
        refused "unexpected flake input attribute 'ref', at <tree>/flake.nix:1:3" (flakeOf "inputs.a = { url = \"github:o/r\"; ref = \"main\"; };"),
      runTestM "an attribute of a reference is a string, a Boolean or an integer" $
        refused "flake input attribute 'ref' is a list while a string, Boolean, or integer is expected" (flakeOf "inputs.a = { type = \"git\"; url = \"https://example.org/r\"; ref = [ ]; };"),
      runTestM "an input that follows another has no reference of its own" $
        refused "flake input has both a flake reference and a follows attribute, at <tree>/flake.nix:1:3" (flakeOf "inputs.a = { url = \"github:o/r\"; follows = \"b\"; };"),
      runTestM "a followed path is made of input names" $
        refused "invalid flake input attribute path element '1b'" (flakeOf "inputs.a.follows = \"c/1b\";"),
      runTestM "an input has no self input to say anything of" $
        refused "'self' input attribute not allowed at <tree>/flake.nix:1:3" (flakeOf "inputs.a.inputs.self.submodules = true;"),
      runTestM "a flake has outputs" $
        refused "flake 'path:/given' lacks attribute 'outputs'" "{ description = \"d\"; }",
      runTestM "a flake has no attribute but its own" $
        refused "flake 'path:/given' has an unsupported attribute 'output', at <tree>/flake.nix:1:3" (flakeOf "output = 1;"),
      runTestM "a control character in a name is escaped in a refusal" $
        refused "flake 'path:/given' has an unsupported attribute 'a\\u001b[2Kb', at <tree>/flake.nix:1:3" (flakeOf "\"a\ESC[2Kb\" = 1;"),
      runTestM "a setting is a string, a path, an integer, a Boolean or a list of strings" $ do
        element <- refused "list element in flake configuration setting 's' is a list while a string is expected" (flakeOf "nixConfig.s = [ 1 ];")
        value <- refused "flake configuration setting 's' is a set" (flakeOf "nixConfig.s = { };")
        pure (element `andThen` value),
      runTestM "an input that is a member of itself is refused, and not read forever" $
        refused "stack overflow; max-call-depth exceeded" (flakeOf "inputs = rec { a = { inputs = rec { b = a; }; }; };"),
      runTest "the path an input follows reads back as it is written" pathRoundTrip,
      runTest "a path value names the input at its place in the tree, and one outside the tree names none" relativePaths
    ]

-- | A path of input names.
genInputPath :: QC.Gen InputPath
genInputPath = InputPath <$> QC.listOf genName

genName :: QC.Gen Text
genName = T.pack <$> ((:) <$> QC.elements ['a' .. 'z'] <*> QC.listOf (QC.elements (['a' .. 'z'] ++ ['0' .. '9'] ++ "_-")))

-- | A directory in a tree, and a relative path written there.  Each name is
-- one that a file can have on Windows too, as @prn@ is not.
genPlace :: QC.Gen (Text, Text)
genPlace = (,) <$> directory <*> written
  where
    directory = T.intercalate "/" . ("/tree" :) <$> QC.resize 3 (QC.listOf fileName)
    written = T.intercalate "/" . ("." :) <$> QC.resize 6 (QC.listOf1 (QC.frequency [(1, pure ".."), (1, fileName)]))
    fileName = genName `QC.suchThat` (not . namesNoWindowsFile)

-- ---------------------------------------------------------------------------
-- Calling a flake
-- ---------------------------------------------------------------------------

-- | A directory of flakes, and the store they are called in.
data Fixture = Fixture
  { fxRoot :: !FilePath,
    fxStore :: !StoreDir
  }

-- | Run tests over a fixture of their own, by its name, with the flakes in it
-- that the tests' own take.
withFixture :: FilePath -> (Fixture -> IO a) -> IO a
withFixture name test = do
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> name
      fixture = Fixture (root </> "flakes") (StoreDir (root </> "store"))
  forceRemoveIfExists root
  createDirectoryIfMissing True (unStoreDir (fxStore fixture))
  writeFlake fixture "leaf" [("flake.nix", "{ outputs = { self }: builtins.trace \"leaf called\" { value = \"leaf\"; }; }")]
  writeFlake fixture "other" [("flake.nix", "{ outputs = { self }: { value = \"other\"; }; }")]
  for_ ["a", "b"] $ \over ->
    writeFlake fixture over [("flake.nix", TE.encodeUtf8 ("{ inputs.leaf.url = \"" <> flakeUrl fixture "leaf" <> "\"; outputs = { self, leaf }: { value = \"" <> T.pack over <> " over ${leaf.value}\"; leafPath = leaf.outPath; }; }"))]
  test fixture <* forceRemoveIfExists root

-- | Write a flake's files, by their paths in its directory.
writeFlake :: Fixture -> FilePath -> [(FilePath, ByteString)] -> IO ()
writeFlake fixture name files = for_ files $ \(path, contents) -> do
  let file = fxRoot fixture </> name </> path
  createDirectoryIfMissing True (takeDirectory file)
  BS.writeFile file contents

-- | The directory of a flake of the fixture, as a path value.
flakeDirectory :: Fixture -> FilePath -> Text
flakeDirectory fixture name = canonPathValue (T.pack (fxRoot fixture </> name))

-- | The reference of a flake of the fixture, as a URL.
flakeUrl :: Fixture -> FilePath -> Text
flakeUrl fixture name = "path:" <> urlPathOf (fxRoot fixture </> name)

-- | The reference of a flake of the fixture with its NAR hash, which locks it.
hashedUrl :: Fixture -> FilePath -> IO Text
hashedUrl fixture name = (\hash -> flakeUrl fixture name <> "?narHash=" <> T.replace "+" "%2B" (T.replace "/" "%2F" (T.replace "=" "%3D" (TE.decodeUtf8 hash)))) <$> directoryHash fixture name

-- | An evaluation in the fixture's store under a policy, with flakes on and
-- no flake registry, given the base environment, and what it warned of or
-- traced.
evaluating :: Fixture -> EvalPolicy -> (Env -> EvalIO a) -> IO (Either Text a, [Text])
evaluating fixture policy = evaluatingWith fixture id policy {epExperimentalFeatures = parseFeatures "flakes"}

-- | 'evaluating' in a session of other settings, with the features of the
-- policy.
evaluatingWith :: Fixture -> (SessionSettings -> SessionSettings) -> EvalPolicy -> (Env -> EvalIO a) -> IO (Either Text a, [Text])
evaluatingWith fixture changed policy action = do
  messages <- newIORef []
  let logger = textLogger (\_ message -> modifyIORef' messages (message :)) (const (pure ()))
      settings =
        SessionSettings
          { sessionPolicy = policy,
            sessionSearchPath = pure [],
            sessionCorepkgs = Nothing,
            sessionFlakeRegistries = Map.empty,
            sessionStoreDir = fxStore fixture,
            sessionBaseDir = fxRoot fixture,
            sessionRegions = RegionsCollect,
            sessionStore = testSessionStore (fxStore fixture),
            sessionLogger = logger
          }
  result <- withEvalSession (changed settings) (\st -> runEvalIO st (action (evalBaseEnv st)))
  (,) result . reverse <$> readIORef messages

-- | The value of an expression, its relative paths read from the fixture.
expressionValue :: Fixture -> Env -> Text -> EvalIO NixValue
expressionValue fixture env source = do
  interned <- sessionNames
  case parseResult (parseNixWithScope PosixHost interned staticGlobalNames (fxRoot fixture) testOrigin (TE.encodeUtf8 source)) of
    Left err -> throwEvalError (parseErrorTag <> T.pack (show err))
    Right parsed -> evalParsed (pure env) parsed

-- | A value as JSON, whole.
asJson :: NixValue -> EvalIO Text
asJson = fmap (T.strip . TE.decodeUtf8) . resultAsJson ForceValues

-- | The NAR hash of a directory of the fixture as it is now, as a lock file
-- has it.
directoryHash :: Fixture -> FilePath -> IO ByteString
directoryHash fixture name = do
  (digest, _) <- evaluating fixture unrestrictedPolicy (const (narHashOfPath (flakeDirectory fixture name)))
  either (fail . T.unpack) (pure . narHashText) digest

-- | A node locked to a directory of the fixture as it is now, by its key,
-- the directory and its inputs.
pathNode :: Fixture -> ByteString -> FilePath -> ByteString -> IO ByteString
pathNode fixture key name inputs = (\hash -> pathNodeAt fixture key name hash inputs) <$> directoryHash fixture name

-- | 'pathNode', given the NAR hash.
pathNodeAt :: Fixture -> ByteString -> FilePath -> ByteString -> ByteString -> ByteString
pathNodeAt fixture key name hash inputs =
  "\"" <> key <> "\":{\"inputs\":{" <> inputs <> "},\"locked\":{\"type\":\"path\",\"path\":" <> path <> ",\"lastModified\":7,\"narHash\":\"" <> hash <> "\"},\"original\":{\"type\":\"path\",\"path\":" <> path <> "}}"
  where
    path = renderJson (JsonString (flakeDirectory fixture name))

-- | A node that is a relative path, by its key, the path, and the path of the
-- input it starts from.
relativeNode :: ByteString -> ByteString -> ByteString -> ByteString
relativeNode key path parent =
  "\"" <> key <> "\":{\"locked\":{\"type\":\"path\",\"path\":\"" <> path <> "\"},\"original\":{\"type\":\"path\",\"path\":\"" <> path <> "\"},\"parent\":" <> parent <> "}"

-- | A lock file's bytes from the inputs of its root and its nodes.
lockJson :: ByteString -> [ByteString] -> ByteString
lockJson rootInputs nodes =
  "{\"version\":7,\"root\":\"root\",\"nodes\":{" <> BS.intercalate "," (("\"root\":{\"inputs\":{" <> rootInputs <> "}}") : nodes) <> "}}"

-- | A lock file read with flakes on.
readLock :: ByteString -> Either Text LockFile
readLock = fst . runChecked . readLockFile flakesOn "flake.lock"

flakesOn :: InputContext
flakesOn = InputContext (parseFeatures "flakes") hostPathRules TrustForgeArchives

-- | That an evaluation gave a value, as JSON.
gives :: Text -> (Either Text Text, [Text]) -> TestResult
gives expected = assertEqual "value" (Right expected) . fst

-- | That an evaluation failed with a message that has the text given.
refusedWith :: Text -> (Either Text Text, [Text]) -> TestResult
refusedWith expected (result, _) = case result of
  Left message | expected `T.isInfixOf` message -> Pass
  other -> Fail (T.pack (show other))

-- | How often the flake that says so was called.
leafCalls :: (Either Text Text, [Text]) -> Int
leafCalls = length . filter ("leaf called" `T.isInfixOf`) . snd

-- | The value of a flake over the nodes of a lock file, which says all there
-- is to say of where its inputs are.
testCallFlake :: IO [Bool]
testCallFlake = do
  putStrLn "flake/call-flake"
  withFixture "nova-nix-test-call-flake" $ \fixture -> do
    let node = pathNode fixture
        -- What a function gives, as JSON, of the flake whose outputs are
        -- these over its inputs and whose lock file has these inputs and
        -- nodes, given the directories that nodes are known to be in.
        calledWith places rootInputs nodes outputs function = do
          writeFlake fixture "top" [("flake.nix", TE.encodeUtf8 ("{ outputs = inputs: with inputs; { " <> outputs <> " }; }"))]
          evaluating fixture unrestrictedPolicy $ \env -> do
            lock <- either throwEvalError pure (readLock (lockJson rootInputs nodes))
            let place name = do
                  ref <- inputStep (\ctx -> parseFlakeRef ctx RequireTree (TE.encodeUtf8 (flakeUrl fixture name)))
                  (`FlakePlace` treeRoot) . FetchedTree <$> fetchInput (flakeInput ref)
            top <- place "top"
            known <- Map.fromList <$> sequence [(,) key <$> place name | key <- Map.keys (lockNodes lock), Just name <- [lookup (nodeKeyText key) places]]
            flake <- callFlake top known lock >>= evaluated
            expressionValue fixture env ("flake: " <> function) >>= (`deferApply` flake) >>= force >>= asJson
        called = calledWith []
        zeros = narHashText (BS.replicate 32 0)
    leaf <- node "leaf" "leaf" ""
    a <- node "a" "a" "\"leaf\":\"leaf\""
    sequence
      [ runTestM "a flake is its outputs, with what is known of its tree over them" $ do
          let plain = called "" [] "_type = 1; outPath = 2; value = self.outputs.outPath;"
          names <- plain "builtins.attrNames flake"
          own <- plain "[ flake._type flake.value flake.inputs (flake.outPath == flake.sourceInfo.outPath) (flake.outPath == toString flake) ]"
          pure (gives "[\"_type\",\"inputs\",\"lastModified\",\"lastModifiedDate\",\"narHash\",\"outPath\",\"outputs\",\"sourceInfo\",\"value\"]" names `andThen` gives "[\"flake\",2,{},true,true]" own),
        runTestM "an input is fetched and called once, however many flakes take it" $ do
          b <- node "b" "b" "\"leaf\":[\"a\",\"leaf\"]"
          result <- called "\"a\":\"a\",\"b\":\"b\"" [a, b, leaf] "value = [ a.value b.value (a.leafPath == b.leafPath) ];" "flake.value"
          pure (gives "[\"a over leaf\",\"b over leaf\",true]" result `andThen` assertEqual "calls" 1 (leafCalls result)),
        runTestM "an input an input follows takes the place of its own" $ do
          other <- node "leaf" "other" ""
          following <- node "a" "a" "\"leaf\":[\"leaf\"]"
          gives "\"a over other\"" <$> called "\"a\":\"a\",\"leaf\":\"leaf\"" [following, other] "value = a.value;" "flake.value",
        runTestM "an input's input may follow the flake itself" $ do
          around <- node "a" "a" "\"leaf\":[]"
          gives "\"a over the root\"" <$> called "\"a\":\"a\"" [around] "value = \"the root\"; under = a.value;" "flake.under",
        runTestM "an input nothing uses is not fetched" $ do
          let withGone = called "\"a\":\"a\",\"gone\":\"gone\"" [a, leaf, pathNodeAt fixture "gone" "gone" zeros ""] "value = a.value; names = builtins.attrNames self.inputs; used = gone.value;"
          value <- withGone "[ flake.value flake.names ]"
          used <- withGone "flake.used"
          pure (gives "[\"a over leaf\",[\"a\",\"gone\"]]" value `andThen` refusedWith ("opening file \"" <> flakeDirectory fixture "gone" <> "\": ") used),
        runTestM "an input is held to the NAR hash its entry gives" $
          refusedWith "NAR hash mismatch in input" <$> called "\"leaf\":\"leaf\"" [pathNodeAt fixture "leaf" "leaf" zeros ""] "value = leaf.value;" "flake.value",
        runTestM "an input that is no flake is what is known of its tree" $ do
          result <- called "\"leaf\":\"leaf\"" [BS.dropEnd 1 leaf <> ",\"flake\":false}"] "value = [ (builtins.attrNames leaf) (leaf.outPath == leaf.sourceInfo.outPath) ];" "flake.value"
          pure (gives "[[\"lastModified\",\"lastModifiedDate\",\"narHash\",\"outPath\",\"sourceInfo\"],true]" result `andThen` assertEqual "calls" 0 (leafCalls result)),
        runTestM "a relative input is in the tree of the flake that takes it, at the path as it is written" $ do
          writeFlake fixture "top" [("sub/flake.nix", "{ outputs = { self }: { value = \"sub\"; }; }")]
          gives "[\"sub\",true,true]" <$> calledWith [("sub", "other")] "\"sub\":\"sub\"" [relativeNode "sub" "./sub" "[]"] "value = [ sub.value (sub.outPath == self.outPath + \"/./sub\") (sub.sourceInfo.outPath == self.outPath) ];" "flake.value",
        runTestM "a relative input that is relative to itself is refused" $
          refusedWith "the lock file's entry 'sub' is relative to itself" <$> called "\"sub\":\"sub\"" [relativeNode "sub" "./sub" "[\"sub\"]"] "" "flake",
        runTestM "an input whose outputs are no function fails an assertion" $ do
          writeFlake fixture "set" [("flake.nix", "{ outputs = { }; }")]
          set <- node "set" "set" ""
          gives "false" <$> called "\"set\":\"set\"" [set] "value = (builtins.tryEval set).success;" "flake.value",
        runTestM "a flake whose outputs need themselves to be made is an infinite recursion" $ do
          writeFlake fixture "recursive" [("flake.nix", "{ outputs = { self }: if self ? value then { } else { value = 1; }; }")]
          recursive <- node "recursive" "recursive" ""
          refusedWith "infinite recursion encountered" <$> called "\"recursive\":\"recursive\"" [recursive] "value = recursive.value;" "flake.value",
        runTestM "a node whose place is known is not fetched" $
          gives "\"a over leaf\"" <$> calledWith [("gone", "a")] "\"gone\":\"gone\"" [pathNodeAt fixture "gone" "gone" zeros "\"leaf\":\"leaf\"", leaf] "value = gone.value;" "flake.value"
      ]

-- | @builtins.getFlake@ over flakes in directories, each with the lock file
-- that locks its inputs.
testGetFlake :: IO [Bool]
testGetFlake = do
  putStrLn "flake/get-flake"
  withFixture "nova-nix-test-get-flake" $ \fixture -> do
    let url = flakeUrl fixture
        evaluatedAs policy source = evaluating fixture policy (\env -> expressionValue fixture env source >>= asJson)
        -- What an expression over the flake a reference names, @flake@,
        -- comes to.
        asked = askedUnder unrestrictedPolicy
        askedUnder policy ref expression = evaluatedAs policy ("let flake = builtins.getFlake \"" <> ref <> "\"; in " <> expression)
        -- A flake that takes the one that says when it is called.
        overLeaf name = writeFlake fixture name . (("flake.nix", TE.encodeUtf8 ("{ inputs.leaf.url = \"" <> url "leaf" <> "\"; outputs = { self, leaf }: { value = \"over ${leaf.value}\"; }; }")) :)
        -- What an expression comes to under a registry with the entry given.
        withRegistry entry policy source = do
          let file = fxRoot fixture </> "registry.json"
          BS.writeFile file ("{\"version\":2,\"flakes\":[" <> entry <> "]}")
          evaluatingWith fixture (\settings -> settings {sessionFlakeRegistries = foldMap (Map.singleton GlobalRegistry) (globalRegistrySource hostPathRules (TE.encodeUtf8 (canonPathValue (T.pack file))))}) policy {epExperimentalFeatures = parseFeatures "flakes"} (\env -> expressionValue fixture env source >>= asJson)
        entryTo to = "{\"from\":{\"type\":\"indirect\",\"id\":\"known\"},\"to\":{\"type\":\"path\",\"path\":" <> renderJson (JsonString (flakeDirectory fixture to)) <> "}}"
    leaf <- pathNode fixture "leaf" "leaf" ""
    other <- pathNode fixture "leaf" "other" ""
    sequence
      [ runTestM "a flake is called with the inputs its lock file has" $ do
          overLeaf "locked" [("flake.lock", lockJson "\"leaf\":\"leaf\"" [leaf])]
          result <- asked (url "locked") "flake.value"
          pure (gives "\"over leaf\"" result `andThen` assertEqual "calls" 1 (leafCalls result)),
        runTestM "a flake in a directory of its tree has its own path, and its relative inputs are in that tree" $ do
          writeFlake
            fixture
            "holder"
            [ ("sub/flake.nix", "{ inputs.up.url = \"path:../up\"; outputs = { self, up }: { value = \"sub over ${up.value}\"; }; }"),
              ("sub/flake.lock", lockJson "\"up\":\"up\"" [relativeNode "up" "../up" "[]"]),
              ("up/flake.nix", "{ outputs = { self }: { value = \"up\"; }; }")
            ]
          gives "[\"sub over up\",true,true]"
            <$> asked (url "holder" <> "?dir=sub") "let tree = flake.sourceInfo.outPath; in [ flake.value (flake.outPath == tree + \"/sub\") (flake.inputs.up.outPath == tree + \"/sub/../up\") ]",
        runTestM "an entry left over in the lock file is warned of, and the flake is of no revision" $ do
          writeFlake fixture "surplus" [("flake.nix", "{ outputs = { self }: { value = builtins.attrNames self.inputs; }; }"), ("flake.lock", lockJson "\"leaf\":\"leaf\"" [leaf])]
          surplus <- asked (url "surplus" <> "?rev=" <> T.replicate 40 "a" <> "&revCount=3") "[ flake.value (flake ? rev) (flake ? revCount) ]"
          kept <- asked (url "leaf" <> "?rev=" <> T.replicate 40 "a") "flake.shortRev"
          pure $
            gives "[[],false,false]" surplus
              `andThen` (if any ("not writing modified lock file of flake" `T.isInfixOf`) (snd surplus) then Pass else Fail (T.pack (show (snd surplus))))
              `andThen` gives "\"aaaaaaa\"" kept,
        runTestM "an input the lock file does not lock is locked for the evaluation alone, and refused in pure evaluation" $ do
          overLeaf "unlocked" []
          impure <- asked (url "unlocked") "[ flake.value flake.inputs.leaf.narHash ]"
          written <- doesFileExist (fxRoot fixture </> "unlocked" </> "flake.lock")
          leafHash <- TE.decodeUtf8 <$> directoryHash fixture "leaf"
          inPure <- hashedUrl fixture "unlocked" >>= \locked -> askedUnder purePolicy locked "flake.value"
          pure $
            gives ("[\"over leaf\",\"" <> leafHash <> "\"]") impure
              `andThen` (if any ("Added input 'leaf'" `T.isInfixOf`) (snd impure) then Pass else Fail (T.pack (show (snd impure))))
              `andThen` assertEqual "written" False written
              `andThen` refusedWith "cannot update unlocked flake input 'leaf' in pure mode" inPure,
        runTestM "an entry made from another reference is locked again" $ do
          overLeaf "moved" [("flake.lock", lockJson "\"leaf\":\"leaf\"" [other])]
          gives "\"over leaf\"" <$> asked (url "moved") "flake.value",
        runTestM "an input's input that was given a relative path is what the input takes again, once it is given none" $ do
          overLeaf "between" []
          between <- pathNode fixture "a" "between" "\"leaf\":\"leaf\""
          writeFlake
            fixture
            "near"
            [ ("flake.nix", TE.encodeUtf8 ("{ inputs.a.url = \"" <> url "between" <> "\"; outputs = { self, a }: { value = a.value; }; }")),
              ("flake.lock", lockJson "\"a\":\"a\"" [between, relativeNode "leaf" "./near" "[]"]),
              ("near/flake.nix", "{ outputs = { self }: { value = \"near\"; }; }")
            ]
          gives "\"over leaf\"" <$> asked (url "near") "flake.value",
        runTestM "a relative input that an input's lock file has is that of the flake below the input" $ do
          writeFlake
            fixture
            "host"
            [ ("flake.nix", "{ inputs.sub.url = \"path:./sub\"; outputs = { self, sub }: { value = \"host over ${sub.value}\"; }; }"),
              ("sub/flake.nix", "{ outputs = { self }: { value = \"sub\"; }; }")
            ]
          host <- pathNode fixture "host" "host" "\"sub\":\"sub\""
          writeFlake
            fixture
            "over-host"
            [ ("flake.nix", TE.encodeUtf8 ("{ inputs.host.url = \"" <> url "host" <> "\"; outputs = { self, host }: { value = \"between over ${host.value}\"; }; }")),
              ("flake.lock", lockJson "\"host\":\"host\"" [host, relativeNode "sub" "./sub" "[\"host\"]"])
            ]
          writeFlake fixture "above-host" [("flake.nix", TE.encodeUtf8 ("{ inputs.between.url = \"" <> url "over-host" <> "\"; outputs = { self, between }: { value = between.value; }; }"))]
          gives "\"between over host over sub\"" <$> asked (url "above-host") "flake.value",
        runTestM "a flake may ask for its own submodules, and a mistake in one that is a work tree is shown where it is" $ do
          let repository = fxRoot fixture </> "repository"
              gitUrl = "git+" <> fileUrlOf repository
          _ <- makeGitFixture repository [("flake.nix", "{ inputs.self.submodules = true; outputs = { self }: { value = self.submodules; }; }")]
          submodules <- asked gitUrl "[ flake.value (flake ? rev) ]"
          BS.writeFile (repository </> "flake.nix") "{ description = 1; outputs = { self }: { }; }"
          mistaken <- asked gitUrl "flake"
          pure (gives "[true,true]" submodules `andThen` refusedWith ("expected a string but got an integer at " <> canonPathValue (T.pack repository) <> "/flake.nix:1:3") mistaken),
        runTestM "a flake in a repository with changes that asks for its submodules is that of the last commit, and is known as it" $ do
          let edited = fxRoot fixture </> "edited"
              staged = fxRoot fixture </> "staged"
              asking value = "{ inputs.self.submodules = true; outputs = { self }: { value = " <> value <> "; }; }"
              known = "[ flake.value (flake ? rev) (flake ? dirtyRev) flake.submodules (builtins.readFile (flake + \"/data\")) ]"
              leftOut = length . filter ("without the changes that are not committed" `T.isInfixOf`) . snd
          _ <- makeGitFixture edited [("data", "committed"), ("flake.nix", asking "1")]
          unchanged <- asked ("git+" <> fileUrlOf edited <> "?submodules=1") known
          BS.writeFile (edited </> "flake.nix") (TE.encodeUtf8 (asking "2"))
          BS.writeFile (edited </> "data") "edited"
          changed <- asked ("git+" <> fileUrlOf edited) known
          _ <- makeGitFixture staged [("data", "committed")]
          BS.writeFile (staged </> "flake.nix") (TE.encodeUtf8 (asking "1"))
          _ <- fixtureGit staged ["add", "flake.nix"]
          notThere <- traverse (\query -> asked ("git+" <> fileUrlOf staged <> query) "flake") ["", "?submodules=1"]
          pure $
            gives "[1,true,false,true,\"committed\"]" changed
              `andThen` gives "[1,true,false,true,\"committed\"]" unchanged
              `andThen` assertEqual "warned of" [0, 1, 1, 1] (map leftOut (unchanged : changed : notThere))
              `andThen` foldr (andThen . refusedWith "/flake.nix' does not exist") Pass notThere
              `andThen` (if any (T.isInfixOf "git add" . T.pack . show) notThere then Fail (T.pack (show notThere)) else Pass),
        runTestM "a flake that is no Git repository may ask for its submodules, and has none" $ do
          writeFlake fixture "no-repository" [("flake.nix", "{ inputs.self.submodules = true; outputs = { self }: { value = self ? submodules; }; }")]
          known <- asked (url "no-repository") "flake.value"
          pure (gives "false" known `andThen` assertEqual "said" [] (snd known)),
        runTestM "under restrict-eval an input is fetched where the lock file does not lock it, or where it is allowed" $ do
          overLeaf "restricted-unlocked" []
          overLeaf "restricted-locked" [("flake.lock", lockJson "\"leaf\":\"leaf\"" [leaf])]
          let under uris name = askedUnder unrestrictedPolicy {epRestrictEval = True, epAllowedUris = uris} (url name) "flake.value"
          unlocked <- under [] "restricted-unlocked"
          refused <- under [] "restricted-locked"
          -- An allowed prefix ends where a part of a URL does.
          allowed <- under [T.dropEnd (T.length "leaf") (url "leaf")] "restricted-locked"
          pure (gives "\"over leaf\"" unlocked `andThen` refusedWith ("access to URI '" <> url "leaf") refused `andThen` gives "\"over leaf\"" allowed),
        runTestM "pure evaluation takes a locked reference alone" $
          refusedWith ("cannot call 'getFlake' on unlocked flake reference '" <> url "leaf" <> "'") <$> askedUnder purePolicy (url "leaf") "flake.value",
        runTestM "pure evaluation fetches the locked input of a locked flake" $ do
          overLeaf "locked-whole" [("flake.lock", lockJson "\"leaf\":\"leaf\"" [leaf])]
          locked <- hashedUrl fixture "locked-whole"
          gives "\"over leaf\"" <$> askedUnder purePolicy locked "flake.value",
        runTestM "getFlake takes the flakes feature" $
          refusedWith "experimental Nix feature 'flakes' is disabled" <$> evaluatingWith fixture id unrestrictedPolicy (\env -> expressionValue fixture env ("(builtins.getFlake \"" <> url "leaf" <> "\").value") >>= asJson),
        runTestM "a flake ID is looked up in the registries, for the flake and its inputs, unless use-registries is off" $ do
          writeFlake fixture "by-id" [("flake.nix", "{ outputs = { self, known }: { value = \"by ID ${known.value}\"; }; }")]
          let knowing = withRegistry (entryTo "leaf")
          itself <- knowing unrestrictedPolicy "(builtins.getFlake \"known\").value"
          input <- knowing unrestrictedPolicy ("(builtins.getFlake \"" <> url "by-id" <> "\").value")
          off <- knowing unrestrictedPolicy {epUseRegistries = False} "(builtins.getFlake \"known\").value"
          pure (gives "\"leaf\"" itself `andThen` gives "\"by ID leaf\"" input `andThen` refusedWith "registry lookups are not allowed" off),
        runTestM "a registry's directory is that of a flake, and not of an input that is none" $ do
          writeFlake fixture "in-directory" [("sub/flake.nix", "{ outputs = { self }: { value = \"sub\"; }; }")]
          writeFlake fixture "takes-both" [("flake.nix", "{ inputs = { flake.url = \"known\"; tree = { url = \"known\"; flake = false; }; }; outputs = { self, flake, tree }: { value = [ flake.value (tree.outPath == flake.sourceInfo.outPath) ]; }; }")]
          gives "[\"sub\",true]" <$> withRegistry (BS.dropEnd 2 (entryTo "in-directory") <> ",\"dir\":\"sub\"}}") unrestrictedPolicy ("(builtins.getFlake \"" <> url "takes-both" <> "\").value"),
        runTestM "a path among a flake's settings is kept as a path, and reading it copies nothing" $ do
          writeFlake fixture "configured" [("flake.nix", "{ nixConfig = { file = ./f; n = 1; }; outputs = { self }: { }; }"), ("f", "contents")]
          let stored = length . filter ("-source" `isSuffixOf`) <$> Dir.listDirectory (unStoreDir (fxStore fixture))
          before <- stored
          (opened, _) <- evaluating fixture unrestrictedPolicy (const (ffConfig . ofFile <$> (inputStep (\ctx -> parseFlakeRef ctx RequireTree (TE.encodeUtf8 (url "configured"))) >>= fetchFlake)))
          after <- stored
          pure $
            assertEqual "stored" (before + 1) after
              `andThen` assertRight
                "read"
                opened
                ( \settings -> case Map.toList settings of
                    [("file", SettingPath path), ("n", SettingValue (ConfigInt 1))] | "/f" `T.isSuffixOf` path -> Pass
                    found -> Fail (T.pack (show found))
                ),
        runTestM "a path among a flake's settings is copied to the store for whoever uses them, from the flake's tree alone" $ do
          writeFlake fixture "using" [("flake.nix", "{ nixConfig = { file = ./f; n = 1; }; outputs = { self }: { }; }"), ("f", "contents")]
          writeFlake fixture "using-up" [("flake.nix", "{ nixConfig = { file = ./../f; n = 1; }; outputs = { self }: { }; }")]
          let used name taken = fst <$> evaluating fixture unrestrictedPolicy (const (inputStep (\ctx -> parseFlakeRef ctx RequireTree (TE.encodeUtf8 (url name))) >>= fetchFlake >>= \flake -> flakeSettings flake (taken (ffConfig (ofFile flake)))))
          settings <- used "using" id
          climbing <- used "using-up" id
          declined <- used "using-up" (Map.delete "file")
          pure $
            assertRight
              "used"
              settings
              ( \found -> case Map.toList found of
                  [("file", ConfigString path), ("n", ConfigInt 1)] | "/nix/store/" `BS.isPrefixOf` path && "-source" `BS.isSuffixOf` path -> Pass
                  unexpected -> Fail (T.pack (show unexpected))
              )
              `andThen` (if either ("leads out of the source tree" `T.isInfixOf`) (const False) climbing then Pass else Fail (T.pack (show climbing)))
              `andThen` assertEqual "without the path" (Right (Map.fromList [("n", ConfigInt 1)])) declined,
        runTestM "a work tree with changes and a lock file that is out of date is of the commit it has changes to" $ do
          let repository = fxRoot fixture </> "dirty"
          _ <- makeGitFixture repository [("flake.nix", "{ outputs = { self }: { value = 1; }; }")]
          BS.writeFile (repository </> "flake.nix") (TE.encodeUtf8 ("{ inputs.leaf.url = \"" <> url "leaf" <> "\"; outputs = { self, leaf }: { inherit (leaf) value; }; }"))
          gives "[\"leaf\",false,true]" <$> asked ("git+" <> fileUrlOf repository) "[ flake.value (flake ? rev) (flake ? dirtyRev) ]",
        runTestM "an input that is no flake has the directory its reference gives in its path, whether its entry is new or in the lock file" $ do
          writeFlake fixture "tree" [("inner/f", "contents")]
          hash <- directoryHash fixture "tree"
          let source = TE.encodeUtf8 ("{ inputs.t = { url = \"" <> url "tree" <> "?dir=inner\"; flake = false; }; outputs = { self, t }: { value = t.outPath == t.sourceInfo.outPath + \"/inner\"; }; }")
              path = renderJson (JsonString (flakeDirectory fixture "tree"))
              entry = "\"t\":{\"flake\":false,\"locked\":{\"type\":\"path\",\"dir\":\"inner\",\"path\":" <> path <> ",\"narHash\":\"" <> hash <> "\"},\"original\":{\"type\":\"path\",\"dir\":\"inner\",\"path\":" <> path <> "}}"
          writeFlake fixture "directory-new" [("flake.nix", source)]
          writeFlake fixture "directory-held" [("flake.nix", source), ("flake.lock", lockJson "\"t\":\"t\"" [entry])]
          new <- asked (url "directory-new") "flake.value"
          held <- asked (url "directory-held") "flake.value"
          pure (gives "true" new `andThen` gives "true" held),
        runTestM "a flake that asks for its large files is refused" $ do
          let repository = fxRoot fixture </> "large-files"
          _ <- makeGitFixture repository [("flake.nix", "{ inputs.self.lfs = true; outputs = { self }: { }; }")]
          refusedWith "lfs" <$> asked ("git+" <> fileUrlOf repository) "flake",
        runTestM "a flake that Git does not track is told of with the command that has it tracked" $ do
          let repository = fxRoot fixture </> "untracked"
              gitUrl = "git+" <> fileUrlOf repository
          _ <- makeGitFixture repository [("other", "")]
          missing <- asked gitUrl "flake"
          BS.writeFile (repository </> "flake.nix") "{ outputs = { self }: { value = 1 }; }"
          untracked <- asked gitUrl "flake"
          _ <- fixtureGit repository ["add", "-N", "flake.nix"]
          unparsed <- asked gitUrl "flake"
          -- A shell would run what this name holds.
          createDirectoryIfMissing True (repository </> "a$(b)")
          BS.writeFile (repository </> "a$(b)" </> "flake.nix") "{ }"
          unsafe <- asked (gitUrl <> "?dir=a%24(b)") "flake"
          pure $
            refusedWith "Path 'flake.nix' does not exist in Git repository" missing
              `andThen` refusedWith "\" add -N \"flake.nix\"" untracked
              `andThen` refusedWith (canonPathValue (T.pack repository) <> "/flake.nix:1:") unparsed
              `andThen` refusedWith "is not tracked by Git." unsafe
              `andThen` (if either ("add -N" `T.isInfixOf`) (const True) (fst unsafe) then Fail (T.pack (show unsafe)) else Pass),
        runTestM "a locked Git input has the count of revisions its entry has, whatever its history, which another fetch counts all the same" $ do
          let counted = fxRoot fixture </> "counted"
              cut = fxRoot fixture </> "counted-cut"
          _ <- makeGitFixture counted [("a", "1"), ("b", "2"), ("c", "3")]
          _ <- fixtureGit (fxRoot fixture) ["clone", "--quiet", "--depth", "2", T.unpack (fileUrlOf counted), cut]
          rev <- TE.encodeUtf8 <$> fixtureGit counted ["rev-parse", "HEAD"]
          let attrs repository = Map.fromList [("type", AttrString "git"), ("url", AttrString (TE.encodeUtf8 (fileUrlOf repository))), ("rev", AttrString rev)]
              gitSet = "{ url = \"" <> fileUrlOf counted <> "\"; rev = \"" <> TE.decodeUtf8 rev <> "\"; }"
          (hash, _) <- evaluatedAs unrestrictedPolicy ("(builtins.fetchGit " <> gitSet <> ").narHash")
          narHash <- either (fail . T.unpack) (pure . TE.encodeUtf8 . T.dropAround (== '"')) hash
          -- In a store of its own, so that the tree is fetched for the entry.
          let countOf name repository more = do
                let entry = "\"r\":{\"flake\":false,\"locked\":" <> renderJson (attrsJson (Map.union (Map.fromList (("narHash", AttrString narHash) : more)) (attrs repository))) <> ",\"original\":{\"type\":\"git\",\"url\":" <> renderJson (JsonString (fileUrlOf repository)) <> "}}"
                    store = StoreDir (takeDirectory (unStoreDir (fxStore fixture)) </> name)
                createDirectoryIfMissing True (unStoreDir store)
                writeFlake fixture name [("flake.nix", TE.encodeUtf8 ("{ inputs.r = { url = \"git+" <> fileUrlOf repository <> "\"; flake = false; }; outputs = { self, r }: { value = [ (r.revCount or null) (builtins.fetchGit " <> gitSet <> ").revCount ]; }; }")), ("flake.lock", lockJson "\"r\":\"r\"" [entry])]
                evaluating fixture {fxStore = store} unrestrictedPolicy (\env -> expressionValue fixture env ("(builtins.getFlake \"" <> url name <> "\").value") >>= asJson)
              full = ("shallow", AttrBool False)
          uncounted <- countOf "count-none" counted []
          whole <- countOf "count-whole" counted [full]
          given <- countOf "count-given" counted [("revCount", AttrInt 7)]
          shallow <- countOf "count-shallow" cut [full]
          pure (gives "[null,3]" uncounted `andThen` gives "[null,3]" whole `andThen` gives "[7,3]" given `andThen` gives "[null,3]" shallow),
        runTestM "a flake that asks for its submodules is held with them to the NAR hash its reference gives" $ do
          let inner = fxRoot fixture </> "module"
              outer = fxRoot fixture </> "with-module"
          _ <- makeGitFixture inner [("in-module", "")]
          _ <- makeGitFixture outer [("flake.nix", "{ inputs.self.submodules = true; outputs = { self }: { value = builtins.readDir ./module; }; }")]
          _ <- fixtureGit outer ["-c", "protocol.file.allow=always", "submodule", "add", "--quiet", "--", T.unpack (fileUrlOf inner), "module"]
          _ <- fixtureGit outer ["commit", "--quiet", "-m", "module"]
          rev <- TE.encodeUtf8 <$> fixtureGit outer ["rev-parse", "HEAD"]
          let hashOf submodules = do
                (hash, _) <- evaluatedAs unrestrictedPolicy ("(builtins.fetchGit { url = \"" <> fileUrlOf outer <> "\"; rev = \"" <> TE.decodeUtf8 rev <> "\"; submodules = " <> submodules <> "; }).narHash")
                either (fail . T.unpack) (pure . TE.encodeUtf8 . T.dropAround (== '"')) hash
              attrs hash = Map.fromList [("type", AttrString "git"), ("url", AttrString (TE.encodeUtf8 (fileUrlOf outer))), ("rev", AttrString rev), ("narHash", AttrString hash)]
              opened hash = fst <$> evaluating fixture unrestrictedPolicy (const (inputStep (`flakeRefFromAttrs` attrs hash) >>= fetchFlake >>= \flake -> pure (fetchedNarHash . snd <$> fetchedFor flake)))
              fetchedFor flake = case flOrigin (ofLocation flake) of
                FetchedFor ref fetched -> Just (ref, fetched)
                FoundInStore _ -> Nothing
              -- A flake that locks this one with its submodules, in a store
              -- that holds no tree yet: one it holds under the hash of an
              -- entry is taken for that entry.
              locking name hash = do
                writeFlake fixture name [("flake.nix", TE.encodeUtf8 ("{ inputs.outer.url = \"git+" <> fileUrlOf outer <> "\"; outputs = { self, outer }: { inherit (outer) value; }; }")), ("flake.lock", lockJson "\"outer\":\"outer\"" [entry hash])]
                let store = StoreDir (takeDirectory (unStoreDir (fxStore fixture)) </> name)
                createDirectoryIfMissing True (unStoreDir store)
                evaluating fixture {fxStore = store} unrestrictedPolicy (\env -> expressionValue fixture env ("(builtins.getFlake \"" <> url name <> "\").value") >>= asJson)
              entry hash = "\"outer\":{\"locked\":" <> renderJson (attrsJson (Map.insert "submodules" (AttrBool True) (attrs hash))) <> ",\"original\":{\"type\":\"git\",\"url\":" <> renderJson (JsonString (fileUrlOf outer)) <> "}}"
          whole <- hashOf "true"
          bare <- hashOf "false"
          held <- opened whole
          refused <- opened bare
          locked <- locking "locks-whole" whole
          mislocked <- locking "locks-bare" bare
          pure $
            assertEqual "held" (Right (Just whole)) (fmap narHashText <$> held)
              `andThen` (if either ("NAR hash mismatch in input" `T.isInfixOf`) (const False) refused then Pass else Fail (T.pack (show refused)))
              `andThen` gives "{\"in-module\":\"regular\"}" locked
              `andThen` refusedWith "&shallow=1&submodules=1', expected" mislocked,
        runTestM "a path names a flake in the source of another, as a path value or in a string" $ do
          writeFlake
            fixture
            "within"
            [ ("flake.nix", "{ outputs = { self }: { value = map (path: let flake = builtins.getFlake path; in [ flake.value (builtins.attrNames flake) ]) [ ./sub \"path:${builtins.unsafeDiscardStringContext self.outPath}/sub\" ]; }; }"),
              ("sub/flake.nix", "{ outputs = { self }: { value = \"within\"; }; }")
            ]
          let inner = "[\"within\",[\"_type\",\"inputs\",\"outPath\",\"outputs\",\"sourceInfo\",\"value\"]]"
          gives ("[" <> inner <> "," <> inner <> "]") <$> asked (url "within") "flake.value",
        runTestM "a path value that is not in the store names no flake" $
          refusedWith "is not in the Nix store" <$> evaluatedAs unrestrictedPolicy "(builtins.getFlake ./leaf).value",
        runTestM "a flake asks for no attribute of its own tree but those that are known" $ do
          writeFlake fixture "asking" [("flake.nix", "{ inputs.self.shallow = true; outputs = { self }: { }; }")]
          refusedWith "flake 'self' attribute 'shallow' is not supported" <$> asked (url "asking") "flake",
        runTestM "a flake.nix that computes its set is refused, and not evaluated" $ do
          writeFlake fixture "computed" [("flake.nix", "throw \"evaluated\"")]
          refusedWith "flake.nix' must be an attribute set" <$> asked (url "computed") "flake"
      ]

-- | That a flake is read from its own tree, whatever leads out of it.
testFlakeTree :: IO [Bool]
testFlakeTree = do
  putStrLn "flake/tree"
  canLink <- symlinksAvailable
  if not canLink
    then [] <$ putStrLn "  skipped: this account cannot create symlinks"
    else withFixture "nova-nix-test-flake-tree" $ \fixture -> do
      let url = flakeUrl fixture
          -- With a search path entry that has to be fetched.
          asked ref = evaluatingWith fixture (\settings -> settings {sessionSearchPath = parseNixPath (TE.encodeUtf8 ("p=flake:" <> url "leaf"))}) unrestrictedPolicy {epExperimentalFeatures = parseFeatures "flakes"} (\env -> expressionValue fixture env ("(builtins.getFlake \"" <> ref <> "\").value") >>= asJson)
          linked name link target = do
            createDirectoryIfMissing True (takeDirectory (fxRoot fixture </> name </> link))
            createFileLink target (fxRoot fixture </> name </> link)
          leafFile = fxRoot fixture </> "leaf" </> "flake.nix"
          -- The names that lead to a file of the host from the root of its
          -- drive: a drive is no name that a path can have further on.
          namesTo = T.unpack . canonPathValue . T.pack . dropDrive
          -- The way up from a tree in the store and down to a file of the
          -- host, by path values.
          climbing file = concat (replicate 3 "../") ++ namesTo file
          outOf name = "leads out of the source tree '/nix/store/" `T.isInfixOf` name
          -- Refused, and the flake outside neither read nor called.
          keptIn outcome@(result, _) = case result of
            Left message | leafCalls outcome == 0 && (outOf message || "does not exist" `T.isInfixOf` message) -> Pass
            _ -> Fail (T.pack (show outcome))
          -- The value of a flake by a reference with its NAR hash.
          under policy name = do
            ref <- hashedUrl fixture name
            evaluating fixture policy (\env -> expressionValue fixture env ("(builtins.getFlake \"" <> ref <> "\").value") >>= asJson)
          takingLeaf = TE.encodeUtf8 ("{ inputs.leaf.url = \"" <> url "leaf" <> "\"; outputs = { self, leaf }: { inherit (leaf) value; }; }")
      leaf <- pathNode fixture "leaf" "leaf" ""
      leafSource <- BS.readFile leafFile
      -- Something beside the trees in the store.
      let beside = unStoreDir (fxStore fixture) </> "outside"
      createDirectoryIfMissing True beside
      BS.writeFile (beside </> "flake.nix") "{ outputs = { self }: builtins.trace \"leaf called\" { value = \"outside\"; }; }"
      sequence
        [ runTestM "a flake.nix may link to a file of its tree" $ do
            writeFlake fixture "within" [("files/real.nix", "{ outputs = { self }: { value = \"within\"; }; }")]
            linked "within" "flake.nix" ("files" </> "real.nix")
            gives "\"within\"" <$> asked (url "within"),
          runTestM "a link leads from the root of the tree as from that of a file system" $ do
            for_ [("from-root", "/real.nix"), ("from-above", "../real.nix")] $ \(name, target) -> do
              writeFlake fixture name [("real.nix", "{ outputs = { self }: { value = \"real\"; }; }")]
              linked name "flake.nix" target
            root <- asked (url "from-root")
            above <- asked (url "from-above")
            pure (gives "\"real\"" root `andThen` gives "\"real\"" above),
          runTestM "a flake.nix that links out of its tree is not read" $ do
            linked "absolute" "flake.nix" leafFile
            linked "relative" "flake.nix" (climbing leafFile)
            absolute <- asked (url "absolute")
            relative <- asked (url "relative")
            pure (keptIn absolute `andThen` keptIn relative),
          runTestM "a Git tree is held to the same, with its submodules and without" $ do
            let inner = fxRoot fixture </> "git-module"
                outer = fxRoot fixture </> "git-outer"
                gitAsked query = asked ("git+" <> fileUrlOf outer <> query)
                linkIn repository link target = do
                  createDirectoryIfMissing True (takeDirectory (repository </> link))
                  createFileLink target (repository </> link)
                committed repository = fixtureGit repository ["add", "-A"] >> fixtureGit repository ["commit", "--quiet", "-m", "links"]
                flakeSaying value = "{ inputs.self.submodules = true; outputs = { self }: { value = \"" <> value <> "\"; }; }"
            _ <- makeGitFixture inner [("real.nix", flakeSaying "module")]
            linkIn inner "out.nix" leafFile
            linkIn inner "up.nix" (climbing leafFile)
            linkIn inner ("door" </> "flake.nix") (climbing leafFile)
            _ <- committed inner
            _ <- makeGitFixture outer [("real.nix", flakeSaying "outer")]
            _ <- fixtureGit outer ["-c", "protocol.file.allow=always", "submodule", "add", "--quiet", "--", T.unpack (fileUrlOf inner), "module"]
            for_ [("a", leafFile), ("b", climbing leafFile), ("c", "../real.nix"), ("d", "../module/out.nix"), ("e", "../module/up.nix"), ("f", "../module/real.nix")] $ \(name, target) ->
              linkIn outer (name </> "flake.nix") target
            _ <- committed outer
            rev <- fixtureGit outer ["rev-parse", "HEAD"]
            let withModule = ["?submodules=1", "?submodules=1&rev=" <> rev]
                without = ["", "?rev=" <> rev]
                askedIn name query = gitAsked (query <> (if T.null query then "?" else "&") <> "dir=" <> name)
            out <- sequence [askedIn name query | name <- ["a", "b"], query <- without ++ withModule]
            throughModule <- sequence [askedIn name query | name <- ["d", "e", "module/door"], query <- withModule]
            own <- sequence [askedIn "c" query | query <- without ++ withModule]
            inModule <- traverse (askedIn "f") withModule
            pure $
              foldr (andThen . keptIn) Pass (out ++ throughModule)
                `andThen` foldr (andThen . gives "\"outer\"") Pass own
                `andThen` foldr (andThen . gives "\"module\"") Pass inModule,
          runTestM "a flake.nix that is a directory is the default.nix in it, which may link to a file of its tree alone" $ do
            writeFlake fixture "directory-within" [("real.nix", "{ outputs = { self }: { value = \"within\"; }; }")]
            linked "directory-within" ("flake.nix" </> "default.nix") (".." </> "real.nix")
            linked "directory-out" ("flake.nix" </> "default.nix") leafFile
            within <- asked (url "directory-within")
            out <- asked (url "directory-out")
            pure (gives "\"within\"" within `andThen` keptIn out),
          runTestM "a flake.nix that is a link in a directory that is a link is read where the tree has it" $ do
            -- Up from where the directory is, the link leads into the tree.  Up
            -- from the directory's name it would lead to the leaf.
            let below = namesTo leafFile
            writeFlake fixture "deep" [(below, "{ outputs = { self }: { value = \"in the tree\"; }; }")]
            createDirectoryIfMissing True (fxRoot fixture </> "deep" </> "a" </> "b" </> "c" </> "d" </> "e" </> "f")
            linked "deep" ("a" </> "b" </> "c" </> "d" </> "e" </> "f" </> "flake.nix") (concat (replicate 6 "../") ++ below)
            linked "deep" "door" ("a" </> "b" </> "c" </> "d" </> "e" </> "f")
            hash <- directoryHash fixture "deep"
            let entry = "\"deep\":{\"locked\":{\"type\":\"path\",\"dir\":\"door\",\"path\":" <> path <> ",\"narHash\":\"" <> hash <> "\"},\"original\":{\"type\":\"path\",\"dir\":\"door\",\"path\":" <> path <> "}}"
                path = renderJson (JsonString (flakeDirectory fixture "deep"))
            writeFlake fixture "takes-deep" [("flake.nix", TE.encodeUtf8 ("{ inputs.deep.url = \"" <> url "deep" <> "?dir=door\"; outputs = { self, deep }: { inherit (deep) value; }; }")), ("flake.lock", lockJson "\"deep\":\"deep\"" [entry])]
            gives "\"in the tree\"" <$> asked (url "takes-deep"),
          runTestM "a flake.nix found through a linked directory starts its paths at that directory by the link's name" $ do
            writeFlake
              fixture
              "versioned"
              [ ("versions/3/flake.nix", "{ inputs.data = { url = ./data; flake = false; }; outputs = { self, data }: { value = [ (import ../common.nix) (baseNameOf (toString ./.)) (builtins.readFile (data + \"/x\")) ]; }; }"),
                ("versions/3/data/x", "contents"),
                ("versions/common.nix", "\"beside the versions\""),
                ("common.nix", "\"beside the link\""),
                -- As the lock file is written where a link is on the way.
                ("flake.lock", lockJson "\"data\":\"data\"" [BS.dropEnd 1 (relativeNode "data" "current/data" "[]") <> ",\"flake\":false}"])
              ]
            createDirectoryLink ("versions" </> "3") (fxRoot fixture </> "versioned" </> "current")
            linked "versioned" "flake.nix" ("current" </> "flake.nix")
            result <- asked (url "versioned")
            pure (gives "[\"beside the link\",\"current\",\"contents\"]" result `andThen` assertEqual "said" [] (snd result)),
          runTestM "a directory that is a link out of the tree holds no flake" $ do
            writeFlake fixture "door" [("other", "")]
            linked "door" "out" (takeDirectory leafFile)
            keptIn <$> asked (url "door" <> "?dir=out"),
          runTestM "a flake's directory stops at the root of its tree" $ do
            writeFlake fixture "rooted" [("sub/flake.nix", "{ outputs = { self }: { value = \"sub\"; }; }")]
            below <- asked (url "rooted" <> "?dir=../../sub")
            above <- asked (url "rooted" <> "?dir=" <> T.pack (climbing (takeDirectory leafFile)))
            pure (gives "\"sub\"" below `andThen` keptIn above),
          runTestM "a relative input that leaves the tree is not read, whether its entry is new or in the lock file" $ do
            let source = "{ inputs.outside.url = \"path:../outside\"; outputs = { self, outside }: { inherit (outside) value; }; }"
            writeFlake fixture "leaving" [("flake.nix", source)]
            writeFlake fixture "left" [("flake.nix", source), ("flake.lock", lockJson "\"outside\":\"outside\"" [relativeNode "outside" "../outside" "[]"])]
            new <- asked (url "leaving")
            held <- asked (url "left")
            pure (keptIn new `andThen` keptIn held `andThen` refusedWith "'../outside' leads out of the source tree" new),
          runTestM "a relative input that is no flake does not leave the tree either" $ do
            let source value = TE.encodeUtf8 ("{ inputs.outside = { url = \"path:../outside\"; flake = false; }; outputs = { self, outside }: { value = " <> value <> "; }; }")
                entry = BS.dropEnd 1 (relativeNode "outside" "../outside" "[]") <> ",\"flake\":false}"
            writeFlake fixture "leaving-tree" [("flake.nix", source "outside.outPath")]
            writeFlake fixture "left-tree" [("flake.nix", source "outside.outPath"), ("flake.lock", lockJson "\"outside\":\"outside\"" [entry])]
            writeFlake fixture "left-unused" [("flake.nix", source "1"), ("flake.lock", lockJson "\"outside\":\"outside\"" [entry])]
            new <- asked (url "leaving-tree")
            held <- asked (url "left-tree")
            unused <- asked (url "left-unused")
            writeFlake fixture "leaving-unused" [("flake.nix", source "1")]
            newUnused <- asked (url "leaving-unused")
            pure (keptIn new `andThen` keptIn held `andThen` gives "1" unused `andThen` keptIn newUnused),
          runTestM "what a flake.nix computes to be read is computed from its own source and what is fetched by a hash" $ do
            let outside = "(/. + \"" <> canonPathValue (T.pack leafFile) <> "\")"
                naming value = "{ ${builtins.seq (" <> value <> ") \"outputs\"} = { self }: { value = builtins.pathExists " <> outside <> "; }; }"
                fetching pin = "builtins.readFile (builtins.fetchurl { url = \"" <> fileUrlOf (fxRoot fixture </> "leaf" </> "flake.nix") <> "\"; " <> pin <> " })"
                reading name source = writeFlake fixture name [("flake.nix", TE.encodeUtf8 source), ("f", "contents")] >> asked (url name)
                pinned = "sha256 = \"" <> bytesToHexText (sha256Digest leafSource) <> "\";"
                overriding value = "rec { __overrides = builtins.seq (" <> value <> ") { }; }"
                besides name value = "{ " <> name <> " = " <> value <> "; outputs = { self }: { value = true; }; }"
                found entry = "builtins.findFile [ { prefix = \"p\"; path = \"" <> entry <> "\"; } ] \"p\""
                unheld = "would be fetched with no hash to hold it to"
                refusals =
                  [ ("names-flake", naming (found ("flake:" <> url "leaf")), unheld),
                    ("names-url", naming (found (fileUrlOf (fxRoot fixture </> "leaf.tar"))), unheld),
                    ("names-lookup", naming "<p>", unheld),
                    ("names-other", naming ("builtins.readFile " <> outside), "is forbidden in pure evaluation mode"),
                    ("names-fetched", naming (fetching ""), "requires a 'sha256' argument"),
                    ("names-built", naming "builtins.readFile (derivation { name = \"n\"; system = builtins.currentSystem; builder = \"/bin/sh\"; args = [ \"-c\" \"echo > $out\" ]; })", "allow-import-from-derivation"),
                    ("inputs-other", besides "inputs" (overriding ("builtins.readFile " <> outside)), "is forbidden in pure evaluation mode"),
                    ("config-other", besides "nixConfig" (overriding ("builtins.readFile " <> outside)), "is forbidden in pure evaluation mode")
                  ]
            own <- reading "names-own" (naming "builtins.readFile ./f")
            hashed <- reading "names-hashed" (naming (fetching pinned))
            copied <- reading "names-copied" (naming "builtins.readFile \"${./f}\" + builtins.readFile (builtins.toFile \"t\" \"t\")")
            refused <- traverse (\(name, source, message) -> refusedWith message <$> reading name source) refusals
            -- The same entries are looked up for the outputs, in pure
            -- evaluation too, as upstream looks them up.
            looked <- reading "looks-up" ("{ outputs = { self }: { value = builtins.pathExists (" <> found ("flake:" <> url "leaf") <> " + \"/flake.nix\"); }; }")
            pure (gives "true" own `andThen` gives "true" hashed `andThen` gives "true" copied `andThen` foldr andThen Pass refused `andThen` gives "true" looked),
          runTestM "a file that a flake.nix imports to be read is imported afresh for its outputs" $ do
            let source = "{ ${builtins.seq (import ./shared.nix).read \"outputs\"} = { self }: { value = [ (import ./shared.nix).seen (builtins.pathExists (import ./shared.nix).copy) ]; }; }"
            writeFlake fixture "imports-twice" [("flake.nix", source), ("f", "contents"), ("shared.nix", "let made = { read = builtins.seq seen (builtins.readFile ./f); copy = \"${./f}\"; inherit seen; }; seen = builtins.getEnv \"PATH\" != \"\" && __currentSystem == builtins.currentSystem; in builtins.deepSeq made made")]
            writeFlake fixture "copies-twice" [("flake.nix", "{ ${builtins.seq (import ./copied.nix) \"outputs\"} = { self }: { value = builtins.readFile (import ./copied.nix); }; }"), ("copied.nix", "\"${./f}\""), ("f", "contents")]
            imported <- asked (url "imports-twice")
            copied <- under purePolicy "copies-twice"
            pure (gives "[true,true]" imported `andThen` gives "\"contents\"" copied),
          runTestM "a pure and a restricted evaluation hold a flake to its tree as well" $ do
            linked "linked-out" "flake.nix" leafFile
            linked "linked-in" "flake.nix" "/real.nix"
            writeFlake fixture "linked-in" [("real.nix", "{ outputs = { self }: { value = \"real\"; }; }")]
            let restricted = unrestrictedPolicy {epRestrictEval = True, epAllowedUris = ["path:"]}
            out <- traverse (`under` "linked-out") [purePolicy, restricted]
            within <- traverse (`under` "linked-in") [purePolicy, restricted]
            pure (foldr (andThen . keptIn) Pass out `andThen` foldr (andThen . gives "\"real\"") Pass within),
          runTestM "a tarball's tree is held to the same" $ do
            let repository = fxRoot fixture </> "in-tarball"
                archive = fxRoot fixture </> "in-tarball.tar"
            _ <- makeGitFixture repository [("real.nix", "{ outputs = { self }: { value = \"real\"; }; }")]
            linked "in-tarball" "flake.nix" leafFile
            linked "in-tarball" ("inner" </> "flake.nix") "../real.nix"
            _ <- fixtureGit repository ["add", "-A"]
            _ <- fixtureGit repository ["commit", "--quiet", "-m", "links"]
            _ <- fixtureGit repository ["archive", "--format=tar", "--prefix=t/", "-o", archive, "HEAD"]
            out <- asked ("tarball+" <> fileUrlOf archive)
            within <- asked ("tarball+" <> fileUrlOf archive <> "?dir=inner")
            pure (keptIn out `andThen` gives "\"real\"" within),
          runTestM "an input whose flake.nix links out of its tree is not read, though the lock file has it" $ do
            linked "linking" "flake.nix" leafFile
            node <- pathNode fixture "leaf" "linking" ""
            writeFlake fixture "takes-linking" [("flake.nix", TE.encodeUtf8 ("{ inputs.leaf.url = \"" <> url "linking" <> "\"; outputs = { self, leaf }: { inherit (leaf) value; }; }")), ("flake.lock", lockJson "\"leaf\":\"leaf\"" [node])]
            keptIn <$> asked (url "takes-linking"),
          runTestM "a flake.lock is no link, nor is a directory on the way to it" $ do
            let lock = lockJson "\"leaf\":\"leaf\"" [leaf]
            writeFlake fixture "lock-within" [("flake.nix", takingLeaf), ("other.lock", lock)]
            linked "lock-within" "flake.lock" "other.lock"
            writeFlake fixture "lock-out" [("flake.nix", takingLeaf)]
            linked "lock-out" "flake.lock" (fxRoot fixture </> "lock-within" </> "other.lock")
            writeFlake fixture "lock-door" [("real/flake.nix", takingLeaf), ("real/flake.lock", lock)]
            linked "lock-door" "door" "real"
            within <- asked (url "lock-within")
            out <- asked (url "lock-out")
            door <- asked (url "lock-door" <> "?dir=door")
            pure (refusedWith "/flake.lock' is a symlink" within `andThen` refusedWith "/flake.lock' is a symlink" out `andThen` refusedWith "/door' (or its ancestor) is a symlink" door)
        ]
