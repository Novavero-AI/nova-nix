{-# LANGUAGE LambdaCase #-}

-- | Flakes: what a @flake.nix@ says, and the value of a flake over its lock
-- file.
module Test.Flake
  ( testFlakeFiles,
    testCallFlake,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (for_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Eval (Env, EvalPolicy (..), MonadEval (..), NixValue (..), deferApply, evalParsed, evaluated, fetchInput, force, inputStep, resultAsJson, sessionNames, unrestrictedPolicy)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.IO (EvalIO, evalBaseEnv, newEvalStateWith, runEvalIO)
import Nix.Eval.Policy (ForgeArchives (..), PathRules (..), hostPathRules)
import Nix.Eval.Print (Forcing (..))
import Nix.Eval.TreeFile (pathOfTree)
import Nix.Eval.TreePath (SourceTree (..), treeDirectory, treeRoot)
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Expr.Resolve (staticGlobalNames)
import Nix.Fetch.Attrs (AttrValue (..), Attrs)
import Nix.Fetch.Input (InputContext (..), TreeRequirement (..), narHashText)
import Nix.Fetch.Url (runChecked)
import Nix.Flake.Call (FlakePlace (..), FlakeTree (..), callFlake)
import Nix.Flake.File (ConfigSetting (..), FlakeFile (..), FlakeInput (..), FlakeSetting (..), FlakeSource (..), InputSource (..), parseInputPath, readFlakeFile)
import Nix.Flake.Lock (InputPath (..), LockFile, inputPathText, lockNodes, nodeKeyText, readLockFile)
import Nix.Flake.Ref (FlakeRef (..), flakeRefAttrs, parseFlakeRef)
import Nix.Host (Host (..))
import Nix.Json (Json (..), renderJson)
import Nix.Parser (Parse (..), SourceOrigin (..), parseNix, parseNixWithScope)
import Nix.Pc.AnyCase (namesNoWindowsFile)
import Nix.Store.Path (StoreDir (..))
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath (takeDirectory, (</>))
import Test.Harness (TestResult (..), andThen, assertEqual, assertRight, evalNixIOStoreDir, forceRemoveIfExists, parseErrorTag, quickCheckPassesOver, runTest, runTestM, testBaseDir, testLogger, testOrigin, testSessionStore, textLogger, urlPathOf)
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

-- | An evaluation in the fixture's store under a policy, given the base
-- environment, and what it warned of or traced.
evaluating :: Fixture -> EvalPolicy -> (Env -> EvalIO a) -> IO (Either Text a, [Text])
evaluating fixture policy action = do
  messages <- newIORef []
  let logger = textLogger (\_ message -> modifyIORef' messages (message :)) (const (pure ()))
  st <- newEvalStateWith logger policy {epExperimentalFeatures = parseFeatures "flakes"} [] (testSessionStore (fxStore fixture)) (fxStore fixture) (fxRoot fixture)
  result <- runEvalIO st (action (evalBaseEnv st))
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
