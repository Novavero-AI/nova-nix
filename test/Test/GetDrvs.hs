{-# LANGUAGE LambdaCase #-}

-- | What a target's value holds as derivations, found as upstream's
-- derivation search finds them ("Nix.Eval.GetDrvs"): the order, the
-- attributes searched, the sets that are one, and what each is asked for.
module Test.GetDrvs
  ( testGetDrvs,
    testGetDrvsIO,
    testDerivedTargets,
    testDerivedTargetsIO,
  )
where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Builtins (builtinEnv)
import Nix.Eval (MonadEval (..), PureEval, evalParsed, evaluated, mkStr, runPureEval, unrestrictedPolicy)
import Nix.Eval.DerivedPath (DerivedTarget (..), singleDerivedTarget)
import Nix.Eval.GetDrvs (PackageInfo, getDerivations, queryDrvPath, queryOutputName, requireDrvPath)
import Nix.Eval.IO (EvalFailure (..), evalBaseEnv, runEvalIOTraced, untracedFailure)
import Nix.Host (Host (..))
import Nix.Parser (Parse (..), parseNix)
import Nix.Store.Path (StorePath (..), defaultStoreDir, parseStorePath, storePathBasename)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath ((</>))
import Test.Harness (TestResult (..), andThen, assertEqual, evalNixIOStoreDir, forceRemoveIfExists, runTest, runTestM, testBaseDir, testEvalState, testOrigin)

-- ---------------------------------------------------------------------------
-- Evaluating
-- ---------------------------------------------------------------------------

-- | A function from a name to a set that is a derivation, whose @.drv@ is
-- named for it, and the source that follows.
withDerivations :: Text -> Text
withDerivations body =
  "let d = n: { type = \"derivation\"; name = n; drvPath = \"/nix/store/00000000000000000000000000000000-${n}.drv\"; }; in " <> body

-- | A derivation's @.drv@ base name as the name 'withDerivations' gave it.
nameOf :: Text -> Text
nameOf = T.dropEnd (T.length ".drv") . T.drop (T.length "00000000000000000000000000000000-")

-- | What an action over the derivations a source's value holds gives, the
-- function arguments given by name as strings.
overFound :: [(Text, Text)] -> Text -> ([PackageInfo] -> PureEval a) -> Either Text a
overFound args source act = case parseResult (parseNix PosixHost testBaseDir testOrigin (TE.encodeUtf8 (withDerivations source))) of
  Left err -> Left (T.pack (show err))
  Right parsed -> runPureEval $ do
    root <- evalParsed (builtinEnv unrestrictedPolicy 0 []) parsed
    cells <- traverse (\(name, value) -> (,) name <$> evaluated (mkStr value)) args
    getDerivations (Map.fromList cells) root >>= act

-- | The names of the derivations a source's value holds, in the order they
-- are found.
foundIn :: Text -> Either Text [Text]
foundIn = foundWith []

-- | 'foundIn' with arguments for the functions the search meets.
foundWith :: [(Text, Text)] -> Text -> Either Text [Text]
foundWith args source = overFound args source (fmap (map (nameOf . storePathBasename)) . traverse requireDrvPath)

-- | What an action asks the first derivation a source's value holds.
askedOfFirst :: Text -> (PackageInfo -> PureEval a) -> Either Text a
askedOfFirst source ask = overFound [] source $ \case
  package : _ -> ask package
  [] -> throwEvalError "no derivation found"

-- ---------------------------------------------------------------------------
-- Tests
-- ---------------------------------------------------------------------------

-- | The search, in the pure evaluator.
testGetDrvs :: IO [Bool]
testGetDrvs = do
  putStrLn "get-drvs"
  let found label source expected = runTest label (assertEqual label (Right expected) (foundIn source))
      refused label source expected = runTest label (assertEqual label (Left expected) (foundIn source))
      notFound = "expression does not evaluate to a derivation (or a set or list of those)"
  sequence
    [ found "a derivation is the one found" "d \"a\"" ["a"],
      found "a set gives its derivations in name order" "{ b = d \"b\"; a = d \"a\"; c = d \"c\"; }" ["a", "b", "c"],
      found "an empty set and a set of other values give none" "[ { } { x = 1; y = \"s\"; z = null; } ]" [],
      found "a set inside a set is searched only when it says so" "{ plain = { y = d \"plain\"; }; yes = { recurseForDerivations = true; y = d \"yes\"; }; no = { recurseForDerivations = false; y = d \"no\"; }; }" ["yes"],
      found "recurseForDerivations is searched at every level" "{ a = { recurseForDerivations = true; b = { recurseForDerivations = true; c = d \"c\"; }; skipped = { c = d \"skipped\"; }; }; }" ["c"],
      found "only an attribute whose name is an identifier is searched" "{ \"1a\" = d \"digit\"; \"a b\" = d \"space\"; \"a'\" = d \"prime\"; a-b = d \"dash\"; _c = d \"underscore\"; \"d1+\" = d \"plus\"; }" ["underscore", "dash", "plus"],
      found "two sets that are equal are two" "{ a = d \"x\"; b = d \"x\"; }" ["x", "x"],
      found "a list gives its elements in order, whatever they hold" "[ (d \"a\") [ (d \"b\") ] { c = d \"c\"; z = { y = d \"hidden\"; }; } ]" ["a", "b", "c"],
      found "a set in a list is searched without asking" "[ { a = d \"a\"; } ]" ["a"],
      found "a derivation is not searched inside" "(d \"a\") // { b = d \"b\"; }" ["a"],
      found "a set whose type is not derivation is no derivation" "{ type = \"other\"; name = \"n\"; x = d \"x\"; }" ["x"],
      refused "a string holds none" "\"s\"" notFound,
      refused "an integer holds none" "1" notFound,
      refused "a list of an integer holds none" "[ (d \"a\") 1 ]" notFound,
      refused "a function that is not called is no derivation" "x: x" notFound,
      refused "a name is read when a derivation is found" "{ type = \"derivation\"; drvPath = \"/nix/store/00000000000000000000000000000000-n.drv\"; }" "derivation name missing",
      refused "a name must be a string" "{ type = \"derivation\"; name = 1; }" "expected a string but found an integer: 1",
      refused "a name must have no context" "{ type = \"derivation\"; name = builtins.appendContext \"x\" { \"/nix/store/00000000000000000000000000000000-a\" = { path = true; }; }; }" "the string 'x' is not allowed to refer to a store path (such as '/nix/store/00000000000000000000000000000000-a')",
      refused "an attribute that fails fails the search" "{ a = throw \"boom\"; }" "boom",
      refused "the first failing attribute by name is the failure" "{ b = throw \"b\"; a = throw \"a\"; }" "a",
      refused "a failing recurseForDerivations fails the search" "{ a = { recurseForDerivations = throw \"flag\"; }; }" "flag",
      refused "recurseForDerivations must be a Boolean" "{ a = { recurseForDerivations = 1; }; }" "expected a Boolean but found an integer: 1",
      refused "a set that holds itself is refused as too deep" "let x = { recurseForDerivations = true; y = x; }; in x" "stack overflow; max-call-depth exceeded",
      runTest "a function the search meets is called with the arguments" $
        assertEqual "x" (Right ["foo"]) (foundWith [("x", "foo")] "{ x }: d x")
          `andThen` assertEqual "list" (Right ["foo", "foo"]) (foundWith [("x", "foo")] "[ ({ x }: d x) ({ x, ... }: d x) ]"),
      runTest "a function with a formal no argument fills is refused" $
        assertEqual "missing" (Just True) (either (Just . T.isPrefixOf "cannot evaluate a function that has an argument without a value ('x')") (const Nothing) (foundIn "{ x }: d x")),
      runTest "an attribute that is a function is not called, but under _combineChannels each is searched" $
        assertEqual "plain" (Right []) (foundWith [("x", "foo")] "{ a = { x }: d x; }")
          `andThen` assertEqual "combine" (Right ["foo"]) (foundWith [("x", "foo")] "{ _combineChannels = [ ]; a = { x }: d x; }")
          `andThen` assertEqual "combine, a set" (Right ["a", "b"]) (foundWith [] "{ _combineChannels = [ ]; one = { a = d \"a\"; }; two = [ (d \"b\") ]; }"),
      runTest "the .drv path is that of a store derivation, and absent when there is none" $
        assertEqual "present" (Right (Just "a")) (askedOfFirst "d \"a\"" (fmap (fmap (nameOf . storePathBasename)) . queryDrvPath))
          `andThen` assertEqual "absent" (Right Nothing) (askedOfFirst "{ type = \"derivation\"; name = \"n\"; }" (fmap (fmap storePathBasename) . queryDrvPath))
          `andThen` assertEqual "required" (Left "derivation does not contain a 'drvPath' attribute") (askedOfFirst "{ type = \"derivation\"; name = \"n\"; }" (fmap storePathBasename . requireDrvPath))
          `andThen` assertEqual "not a store path" (Left "path '/tmp/x.drv' is not in the Nix store") (askedOfFirst "{ type = \"derivation\"; name = \"n\"; drvPath = \"/tmp/x.drv\"; }" (fmap storePathBasename . requireDrvPath))
          `andThen` assertEqual "not a derivation" (Left "store path '00000000000000000000000000000000-n' is not a valid derivation path") (askedOfFirst "{ type = \"derivation\"; name = \"n\"; drvPath = \"/nix/store/00000000000000000000000000000000-n\"; }" (fmap storePathBasename . requireDrvPath))
          `andThen` assertEqual "not UTF-8" (Left "a store path: invalid UTF-8 in string") (askedOfFirst "{ type = \"derivation\"; name = \"n\"; drvPath = builtins.substring 0 1 \"\233\"; }" (fmap storePathBasename . requireDrvPath))
          `andThen` assertEqual "a path value" (Left "path '/nova-nix-test/x.drv' is not in the Nix store") (askedOfFirst "{ type = \"derivation\"; name = \"n\"; drvPath = /nova-nix-test/x.drv; }" (fmap storePathBasename . requireDrvPath)),
      runTest "the output name is empty when there is none, and a string otherwise" $
        assertEqual "none" (Right "") (askedOfFirst "d \"a\"" queryOutputName)
          `andThen` assertEqual "named" (Right "dev") (askedOfFirst "(d \"a\") // { outputName = \"dev\"; }" queryOutputName)
          `andThen` assertEqual "not a string" (Left "expected a string but found an integer: 1") (askedOfFirst "(d \"a\") // { outputName = 1; }" queryOutputName)
    ]

-- | What a failing attribute is told, in the IO evaluator, which keeps
-- the lines a failure is given, and which sets the search finds once: a
-- set is one when it is one C set, which the pure evaluator, that does not
-- keep what a thunk is forced to, does not give two names that reach it.
testGetDrvsIO :: IO [Bool]
testGetDrvsIO = do
  putStrLn "get-drvs-io"
  storeDir <- evalNixIOStoreDir
  let tracedBy (EvalFailure trace message _) = (trace, message)
      searched act source = case parseResult (parseNix PosixHost testBaseDir testOrigin (TE.encodeUtf8 (withDerivations source))) of
        Left err -> pure (Left (untracedFailure (T.pack (show err))))
        Right parsed -> do
          st <- testEvalState storeDir testBaseDir
          runEvalIOTraced st (evalParsed (pure (evalBaseEnv st)) parsed >>= getDerivations mempty >>= act)
      failureOf source = either (Left . tracedBy) Right <$> searched (traverse requireDrvPath) source
      countOf source = either (const Nothing) (Just . length) <$> searched pure source
  sequence
    [ runTestM "an attribute that fails is named in the failure, and an attribute inside it too" $ do
        outer <- failureOf "{ a = { recurseForDerivations = true; b = throw \"inner\"; }; }"
        flat <- failureOf "{ a = throw \"flat\"; }"
        pure
          ( assertEqual "nested" (Left (["while evaluating the attribute 'a'", "while evaluating the attribute 'b'"], "inner")) outer
              `andThen` assertEqual "flat" (Left (["while evaluating the attribute 'a'"], "flat")) flat
          ),
      runTestM "a derivation's name is told what it is while it is read" $ do
        named <- failureOf "{ type = \"derivation\"; name = 1; }"
        pure (assertEqual "name" (Left (["while evaluating the 'name' attribute of a derivation"], "expected a string but found an integer: 1")) named),
      runTestM "a set that two names reach is found once" $ do
        twice <- countOf "let x = d \"x\"; in { a = x; b = x; }"
        inList <- countOf "let x = d \"x\"; in [ x x { y = x; } ]"
        apart <- countOf "{ a = d \"x\"; b = d \"x\"; }"
        pure
          ( assertEqual "two names" (Just 1) twice
              `andThen` assertEqual "a list and a set" (Just 1) inList
              `andThen` assertEqual "two sets that are equal" (Just 2) apart
          )
    ]

-- ---------------------------------------------------------------------------
-- What a path or a string names
-- ---------------------------------------------------------------------------

-- | A store path of a name, under the default store directory.
pathNamed :: Text -> Maybe StorePath
pathNamed name = parseStorePath defaultStoreDir ("/nix/store/00000000000000000000000000000000-" <> name)

-- | A string spelling a store path that holds it as its one context
-- element, as the source of 'pathNamed'.
spelled :: Text -> Text
spelled name = "builtins.appendContext \"" <> spellingOf name <> "\" { \"" <> spellingOf name <> "\" = { path = true; }; }"

-- | The spelling of a path 'pathNamed' makes.
spellingOf :: Text -> Text
spellingOf name = "/nix/store/00000000000000000000000000000000-" <> name

-- | What a source's value names as a target in the pure evaluator.
targetOf :: Text -> Either Text (Maybe DerivedTarget)
targetOf source = case parseResult (parseNix PosixHost testBaseDir testOrigin (TE.encodeUtf8 source)) of
  Left err -> Left (T.pack (show err))
  Right parsed -> runPureEval (evalParsed (builtinEnv unrestrictedPolicy 0 []) parsed >>= singleDerivedTarget "")

-- | What a path or a string names as a target, as upstream's installables
-- read it, in the pure evaluator.
testDerivedTargets :: IO [Bool]
testDerivedTargets = do
  putStrLn "derived-targets"
  let names label source expected = runTest label (assertEqual label (Right expected) (targetOf source))
      refuses label source expected = runTest label (assertEqual label (Left expected) (targetOf source))
  sequence
    [ names "a string of a store path whose context is that path names it" (spelled "a") (OpaqueTarget <$> pathNamed "a"),
      names "a number names nothing, and is searched for derivations instead" "1" Nothing,
      names "a list names nothing" "[ ]" Nothing,
      names "a set names nothing" "{ }" Nothing,
      refuses "a string with no context is refused for its count" "\"plain\"" "string 'plain' has 0 entries in its context. It should only have exactly one entry",
      refuses
        "a string with two context elements is refused for its count"
        ("builtins.appendContext \"x\" { \"" <> spellingOf "a" <> "\" = { path = true; }; \"" <> spellingOf "b" <> "\" = { path = true; }; }")
        "string 'x' has 2 entries in its context. It should only have exactly one entry",
      refuses
        "a string whose context is a derivation's whole closure is refused"
        ("builtins.appendContext \"x\" { \"" <> spellingOf "a.drv" <> "\" = { allOutputs = true; }; }")
        "string 'x' has a context which refers to a complete source and binary closure. This is not supported at this time",
      refuses
        "a string that is not the path its context holds is refused, naming the path"
        ("builtins.appendContext \"x\" { \"" <> spellingOf "a" <> "\" = { path = true; }; }")
        ("path string 'x' has context with the different path '" <> spellingOf "a" <> "'"),
      refuses
        "a string with no context that is not UTF-8 is refused for its count, with its byte written out and none replaced"
        "builtins.substring 0 1 \"\233\""
        "string '\\xc3' has 0 entries in its context. It should only have exactly one entry"
    ]

-- | What a string with the context of an output of a derivation names, in
-- the IO evaluator, which keeps the derivation's recipe and the lines a
-- failure is given.
testDerivedTargetsIO :: IO [Bool]
testDerivedTargetsIO = do
  putStrLn "derived-targets-io"
  storeDir <- evalNixIOStoreDir
  let derivation = "let d = derivation { name = \"a\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; outputs = [ \"out\" \"dev\" ]; }; in "
      targetIn = targetFrom testBaseDir
      targetFrom baseDir attrPath source = case parseResult (parseNix PosixHost baseDir testOrigin (TE.encodeUtf8 (derivation <> source))) of
        Left err -> pure (Left (untracedFailure (T.pack (show err))))
        Right parsed -> do
          st <- testEvalState storeDir baseDir
          runEvalIOTraced st (evalParsed (pure (evalBaseEnv st)) parsed >>= singleDerivedTarget (namedLine attrPath))
      discarded = "builtins.unsafeDiscardStringContext d.drvPath"
      namedLine attrPath = "while evaluating the attribute '" <> fromMaybe "" attrPath <> "'"
      namedBy attrPath = [namedLine attrPath]
      refusedWith label attrPath expectedTrace source expected = runTestM label $ do
        found <- targetIn attrPath source
        pure $ case found of
          Left (EvalFailure trace message _) -> assertEqual "trace" expectedTrace trace `andThen` expected message
          Right target -> Fail ("expected a refusal, got " <> T.pack (show target))
      contains piece message = if piece `T.isInfixOf` message then Pass else Fail ("expected " <> piece <> " in " <> message)
  sequence
    [ runTestM "an output of a derivation named by its path string names the output, and the derivation it is of" $ do
        out <- targetIn Nothing "d.outPath"
        dev <- targetIn Nothing "d.dev.outPath"
        pure $ case (out, dev) of
          (Right (Just (BuiltTarget drvPath "out")), Right (Just (BuiltTarget devDrvPath "dev"))) ->
            assertEqual "a derivation's path" True (".drv" `T.isSuffixOf` spName drvPath)
              `andThen` assertEqual "the same derivation" drvPath devDrvPath
          _ -> Fail ("out: " <> T.pack (show out) <> "; dev: " <> T.pack (show dev)),
      refusedWith
        "a string that is not the path of the output its context names is refused, naming the path it should be"
        Nothing
        (namedBy Nothing)
        ("builtins.appendContext \"wrong\" { ${" <> discarded <> "} = { outputs = [ \"out\" ]; }; }")
        (contains "string 'wrong' has context with the output 'out' from derivation '"),
      refusedWith
        "the refusal ends with the path the string should be"
        Nothing
        (namedBy Nothing)
        ("builtins.appendContext \"wrong\" { ${" <> discarded <> "} = { outputs = [ \"out\" ]; }; }")
        (contains "', but the string is not the right placeholder for this derivation output. It should be '/"),
      refusedWith
        "an output the derivation does not have is refused, naming it, with no line naming the target"
        Nothing
        []
        ("builtins.appendContext \"x\" { ${" <> discarded <> "} = { outputs = [ \"none\" ]; }; }")
        (contains "' does not have output 'none'"),
      refusedWith "a refusal is given the line naming the target" (Just "pkgs.hello") (namedBy (Just "pkgs.hello")) "\"plain\"" (contains "has 0 entries in its context"),
      refusedWith
        "a string with no context that is not UTF-8 is refused for its count, inside the line naming the target"
        Nothing
        (namedBy Nothing)
        "builtins.substring 0 1 \"\233\""
        (assertEqual "message" "string '\\xc3' has 0 entries in its context. It should only have exactly one entry"),
      runTestM "a path value names the copy under the name source, where its coercion to a string names it by the path's own" $ do
        tmpBase <- getTemporaryDirectory
        let dir = tmpBase </> "nova-nix-test-derived-source"
            payload = "payload.txt"
            -- A relative literal, resolved against the directory the
            -- evaluation is based in: an absolute Windows path (C:/...)
            -- matches the URI rule and lexes as a string, never a path.
            literal = "./" <> payload
        forceRemoveIfExists dir
        createDirectoryIfMissing True dir
        BS.writeFile (dir </> T.unpack payload) "a source\n"
        viaPath <- targetFrom dir Nothing literal
        viaString <- targetFrom dir Nothing ("\"${" <> literal <> "}\"")
        forceRemoveIfExists dir
        pure $ case (viaPath, viaString) of
          (Right (Just (OpaqueTarget copied)), Right (Just (OpaqueTarget coerced))) ->
            assertEqual "path value" "source" (spName copied)
              `andThen` assertEqual "coercion" payload (spName coerced)
              `andThen` assertEqual "the name is part of the path" False (spHash copied == spHash coerced)
          _ -> Fail ("path: " <> T.pack (show viaPath) <> "; string: " <> T.pack (show viaString))
    ]
