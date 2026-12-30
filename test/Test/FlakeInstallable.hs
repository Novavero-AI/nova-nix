{-# LANGUAGE LambdaCase #-}

-- | Tests of what an attribute of a flake is to a command, how one is looked
-- up, and the derivation with its outputs or the path it names.
module Test.FlakeInstallable
  ( testFlakeInstallables,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Builtins (builtinEnv)
import Nix.Daemon.Protocol (OutputName (..), OutputsSpec (AllOutputs), someOutputs)
import Nix.Derivation (Derivation (..), DerivationOutput (..), textToPlatform)
import Nix.Eval (evalParsed, evaluated, runPureEval, unrestrictedPolicy)
import Nix.Eval.AttrPath (parseAttrPath)
import Nix.Eval.DerivedPath (DerivedTarget (..))
import Nix.Flake.Attribute (Lookup (..))
import Nix.Flake.Installable (Installable (..), Package (..), flakeInstallable, lookUpOutput, spelledAttributePath, wantedOutputs)
import Nix.Host (Host (..))
import Nix.Parser (Parse (..), parseNix)
import Nix.Store.Path (StorePath, defaultStoreDir, parseStorePath)
import Test.Harness (TestResult (..), andThen, assertEqual, quickly, runTest, testBaseDir, testOrigin)
import qualified Test.QuickCheck as QC

-- | The path of a store object with this name, and one more text for a name
-- no path has.
pathText :: Text -> Text
pathText name = "/nix/store/00000000000000000000000000000000-" <> name

pathNamed :: Text -> Maybe StorePath
pathNamed = parseStorePath defaultStoreDir . pathText

-- | What an attribute of the outputs this source evaluates to names, looked
-- up at a path, or the first name that is not there with those beside it.
installableAt :: Maybe OutputsSpec -> [Text] -> Text -> Either Text (Either (Text, [Text]) Installable)
installableAt asked path source = case parseResult (parseNix PosixHost testBaseDir testOrigin (TE.encodeUtf8 source)) of
  Left err -> Left (T.pack (show err))
  Right parsed -> runPureEval $ do
    outputs <- evalParsed (builtinEnv unrestrictedPolicy 0 []) parsed >>= evaluated
    lookUpOutput outputs path >>= \case
      Missing name there -> pure (Left (name, there))
      Provided cell -> Right <$> flakeInstallable asked path cell

-- | A derivation in source, with more attributes.
package :: Text -> Text
package more = "{ type = \"derivation\"; drvPath = \"" <> pathText "p.drv" <> "\"; " <> more <> " }"

outputsNamed :: NonEmpty Text -> OutputsSpec
outputsNamed = someOutputs . fmap OutputName

testFlakeInstallables :: IO [Bool]
testFlakeInstallables = do
  putStrLn "flake-installables"
  readsBack <- quickly (QC.forAll (QC.listOf1 genName) (\names -> parseAttrPath (spelledAttributePath names) QC.=== Right names))
  let found asked source = installableAt asked ["p"] ("{ p = " <> source <> "; }")
      isPackage outputs priority = \case
        Right (Right (NamedPackage given)) -> assertEqual "package" (Just (pkDerivation given), outputs, priority) (pathNamed "p.drv", pkOutputs given, pkPriority given)
        other -> Fail (T.pack (show other))
      refused message = assertEqual "refused" (Left message)
  sequence
    [ runTest "a name that is not there is told with those beside it" $
        assertEqual "missing" (Right (Left ("c", ["b", "d"]))) (installableAt Nothing ["a", "c", "x"] "{ a = { d = 1; b = 2; }; }"),
      runTest "a value on the way that is no set has no names" $
        assertEqual "missing" (replicate 3 (Right (Left ("b", [])))) (map (installableAt Nothing ["a", "b"]) ["{ a = 1; }", "{ a = [ 1 ]; }", "{ a = _: { b = 1; }; }"]),
      runTest "a failure on the way fails the lookup" $
        refused "gone" (installableAt Nothing ["a", "b"] "{ a = throw \"gone\"; }"),
      runTest "a derivation stands for its out, with no priority" $
        isPackage (outputsNamed ("out" :| [])) Nothing (found Nothing (package "")),
      runTest "the outputs asked for are wanted, whatever the derivation says" $
        isPackage (outputsNamed ("dev" :| [])) (Just 3) (found (Just (outputsNamed ("dev" :| []))) (package "meta = { priority = 3; outputsToInstall = throw \"unread\"; };"))
          `andThen` isPackage AllOutputs Nothing (found (Just AllOutputs) (package "outputSpecified = throw \"unread\";")),
      runTest "the outputs to install are wanted where none are asked for" $
        isPackage (outputsNamed ("bin" :| ["man"])) (Just 5) (found Nothing (package "meta = { outputsToInstall = [ \"man\" \"bin\" ]; priority = 5; };"))
          `andThen` isPackage (outputsNamed ("out" :| [])) Nothing (found Nothing (package "meta.outputsToInstall = [ ];")),
      runTest "a derivation that says it stands for an output is that output, and its meta is not read" $
        isPackage (outputsNamed ("dev" :| [])) Nothing (found Nothing (package "outputSpecified = true; outputName = \"dev\"; meta = throw \"unread\";"))
          `andThen` isPackage (outputsNamed ("out" :| [])) Nothing (found Nothing (package "outputSpecified = false; outputName = \"dev\"; meta = throw \"unread\";")),
      runTest "a string of a store path names it" $
        assertEqual "path" (Right (Right . NamedPath . OpaqueTarget <$> pathNamed "a")) (Just <$> found Nothing ("builtins.appendContext \"" <> pathText "a" <> "\" { \"" <> pathText "a" <> "\" = { path = true; }; }")),
      runTest "a set of derivations is not searched, and what is neither is refused by its type" $
        refused "expected flake output attribute 'p' to be a derivation or path but found a set: { x = \x00ABthunk\x00BB; }" (found Nothing ("{ x = " <> package "" <> "; }"))
          `andThen` refused "expected flake output attribute 'p' to be a derivation or path but found an integer: 42" (found Nothing "42"),
      runTest "an attribute of another type than a derivation's is refused by its path" $
        refused "'p.type' is not a string but an integer" (found Nothing "{ type = 1; }")
          `andThen` refused "attribute 'p.drvPath' does not exist" (found Nothing "{ type = \"derivation\"; }")
          `andThen` refused "'p.meta.priority' is not an integer" (found Nothing (package "meta.priority = \"5\";"))
          `andThen` refused "'p.meta.outputsToInstall' is not a list" (found Nothing (package "meta.outputsToInstall = \"out\";"))
          `andThen` refused "'p.outputSpecified' is not a Boolean" (found Nothing (package "outputSpecified = 1;")),
      runTest "a drvPath that is no derivation's is refused" $
        refused "store path '00000000000000000000000000000000-p' is not a valid derivation path" (found Nothing ("{ type = \"derivation\"; drvPath = \"" <> pathText "p" <> "\"; }")),
      runTest "the outputs wanted of a derivation are given in the order of their names" $
        assertEqual "all" (Right ["dev", "lib", "out"]) (map doName <$> wanted AllOutputs)
          `andThen` assertEqual "some" (Right ["dev", "out"]) (map doName <$> wanted (outputsNamed ("out" :| ["dev"]))),
      runTest "an output a derivation has not is refused" $
        assertEqual "refused" (Left ("derivation '" <> pathText "p.drv" <> "' does not have wanted outputs 'absent'")) (map doName <$> wanted (outputsNamed ("out" :| ["absent"]))),
      runTest "an attribute path is spelled so that it reads back" readsBack
    ]
  where
    wanted spec = maybe (Left "no path") (\path -> wantedOutputs path three spec) (pathNamed "p.drv")
    three = Derivation [DerivationOutput name path "" "" | name <- ["out", "dev", "lib"], Just path <- [pathNamed ("p-" <> name)]] Map.empty mempty (textToPlatform "x86_64-linux") "/bin/sh" [] Map.empty

-- | A name an attribute path can hold: one that is not empty and has no quote.
genName :: QC.Gen Text
genName = T.pack <$> QC.listOf1 (QC.elements "ab-_'9. ")
