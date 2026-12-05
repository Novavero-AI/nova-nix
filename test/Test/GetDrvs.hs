{-# LANGUAGE LambdaCase #-}

-- | What a target's value holds as derivations, found as upstream's
-- derivation search finds them ("Nix.Eval.GetDrvs"): the order, the
-- attributes searched, the sets that are one, and what each is asked for.
module Test.GetDrvs
  ( testGetDrvs,
    testGetDrvsIO,
  )
where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Builtins (builtinEnv)
import Nix.Eval (MonadEval (..), PureEval, evalParsed, evaluated, mkStr, runPureEval, unrestrictedPolicy)
import Nix.Eval.GetDrvs (PackageInfo, getDerivations, queryDrvPath, queryOutputName, requireDrvPath)
import Nix.Eval.IO (EvalFailure (..), evalBaseEnv, runEvalIOTraced, untracedFailure)
import Nix.Parser (parseNix)
import Nix.Store.Path (storePathBasename)
import Test.Harness (andThen, assertEqual, evalNixIOStoreDir, runTest, runTestM, testBaseDir, testEvalState, testOrigin)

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
overFound args source act = case parseNix testBaseDir testOrigin (TE.encodeUtf8 (withDerivations source)) of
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
      found "only an attribute whose name is an identifier is searched" "{ \"1a\" = d \"digit\"; \"a b\" = d \"space\"; \"a'\" = d \"prime\"; a-b = d \"dash\"; _c = d \"underscore\"; \"d1+\" = d \"plus\"; }" ["dash", "underscore", "plus"],
      found "a set that two names reach is found once" "let x = d \"x\"; in { a = x; b = x; }" ["x"],
      found "two sets that are equal are two" "{ a = d \"x\"; b = d \"x\"; }" ["x", "x"],
      found "a list gives its elements in order, whatever they hold" "[ (d \"a\") [ (d \"b\") ] { c = d \"c\"; z = { y = d \"hidden\"; }; } ]" ["a", "b", "c"],
      found "a set in a list is searched without asking" "[ { a = d \"a\"; } ]" ["a"],
      found "a derivation is not searched inside" "(d \"a\") // { b = d \"b\"; }" ["a"],
      found "a set whose type is not derivation is no derivation" "{ type = \"other\"; name = \"n\"; x = d \"x\"; }" ["x"],
      found "a function with a set pattern is called with the arguments" "{ x }: d x" ["x"],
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
-- the lines a failure is given.
testGetDrvsIO :: IO [Bool]
testGetDrvsIO = do
  putStrLn "get-drvs-io"
  storeDir <- evalNixIOStoreDir
  let tracedBy (EvalFailure trace message _) = (trace, message)
      failureOf source = fmap (either (Left . tracedBy) Right) $ case parseNix testBaseDir testOrigin (TE.encodeUtf8 (withDerivations source)) of
        Left err -> pure (Left (untracedFailure (T.pack (show err))))
        Right parsed -> do
          st <- testEvalState storeDir testBaseDir
          runEvalIOTraced st (evalParsed (pure (evalBaseEnv st)) parsed >>= getDerivations mempty >>= traverse requireDrvPath)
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
        pure (assertEqual "name" (Left (["while evaluating the 'name' attribute of a derivation"], "expected a string but found an integer: 1")) named)
    ]
