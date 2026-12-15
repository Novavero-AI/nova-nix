{-# LANGUAGE LambdaCase #-}

-- | Tests of the writers behind @eval --json@, @--xml@ and @--raw@: the
-- bytes each makes of a value, what it forces and what it refuses, the
-- document @--xml@ leaves when evaluating what it writes fails, and that
-- @--json --strict@ writes what @builtins.toJSON@ does.
module Test.EvalOutput
  ( testEvalOutput,
  )
where

import Control.Exception (bracket_)
import Control.Monad ((>=>))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Void (absurd)
import Nix.Eval (MonadEval (..), NixValue (..), XmlOutput (..), evalParsed, force, resultAsJson, resultAsString, resultAsXml)
import Nix.Eval.IO (EvalFailure (..), EvalIO, evalBaseEnv, runEvalIOTraced)
import Nix.Eval.Print (Forcing (..), XmlLocations (..), printAmbiguous)
import Nix.Eval.StringInterp (Coercion (..), coerceToStringIn)
import Nix.Host (Host (..))
import Nix.Parser (Parse (..), SourceOrigin (..), parseNix)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath ((</>))
import Test.Harness (TestResult (..), andThen, assertEqual, evalNixIO, evalNixIOStoreDir, forceRemoveIfExists, positionsFile, runTestM, testEvalState, testOrigin)
import qualified Test.QuickCheck as QC

-- | What a writer makes of the value a source evaluates to, as the @eval@
-- command gives it the value: evaluated to its first constructor.
writtenBy :: FilePath -> (NixValue -> EvalIO a) -> Text -> IO (Either EvalFailure a)
writtenBy = writtenFrom testOrigin

-- | 'writtenBy' for source parsed as the given origin: a file, which is
-- what gives a position something to name.
writtenFrom :: SourceOrigin -> FilePath -> (NixValue -> EvalIO a) -> Text -> IO (Either EvalFailure a)
writtenFrom origin baseDir write source = case parseResult (parseNix PosixHost baseDir origin (TE.encodeUtf8 source)) of
  Left err -> pure (Left (EvalFailure [] (T.pack (show err)) 1))
  Right parsed -> do
    storeDir <- evalNixIOStoreDir
    st <- testEvalState storeDir baseDir
    runEvalIOTraced st (evalParsed (pure (evalBaseEnv st)) parsed >>= write)

-- | The most newlines or spaces the generated sources start with.
maxPadding :: Int
maxPadding = 20

-- | The characters of the hash a store path's name starts with.
storeHashLength :: Int
storeHashLength = 32

-- | Whether bytes are a store path of @data.txt@: a directory, then the
-- hash and the name.
isStorePathOfData :: BS.ByteString -> Bool
isStorePathOfData path =
  BS8.length base == storeHashLength + BS.length name && BS.isSuffixOf name base
  where
    base = BS8.takeWhileEnd (/= '/') path
    name = "-data.txt"

-- | The document an XML writer writes around its elements, which sit one
-- level inside @expr@.
document :: BS.ByteString -> BS.ByteString
document body = "<?xml version='1.0' encoding='utf-8'?>\n<expr>\n" <> body <> "</expr>\n"

testEvalOutput :: IO [Bool]
testEvalOutput = do
  putStrLn "eval/output-modes"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-eval-output"
      json forcing = writtenBy root (resultAsJson forcing)
      -- The document of a value whose writing nothing stops.
      xmlBy written forcing locations =
        written $
          resultAsXml forcing locations >=> \case
            XmlComplete bytes -> pure bytes
            XmlStopped bytes raise -> bytes <$ raise
      xml = xmlBy (writtenBy root)
      -- The same, for source that is a file, so that a position names it.
      inFile = writtenFrom (SourceFile positionsFile) root
      jsonInFile forcing = inFile (resultAsJson forcing)
      printedInFile = inFile (fmap (BL.toStrict . BB.toLazyByteString) . printAmbiguous)
      xmlInFile = xmlBy inFile
      raw = writtenBy root resultAsString
      -- What the XML writer left of a document it failed to finish, and
      -- what raising its failure then does.
      stopped forcing =
        writtenBy root $
          resultAsXml forcing XmlWithoutLocations >=> \case
            XmlStopped bytes _ -> pure (Just bytes)
            XmlComplete _ -> pure Nothing
      raising forcing =
        writtenBy root $
          resultAsXml forcing XmlWithoutLocations >=> \case
            XmlStopped _ raise -> absurd <$> raise
            XmlComplete _ -> pure ()
      -- A list coerced as builtins.toString coerces one, under a context
      -- line of the caller's.  Nothing it is given holds a set or a path,
      -- so it calls nothing and copies nothing.
      coercedList = writtenBy root $ \value ->
        coerceToStringIn (Just "outer") CoerceMore force (\_ _ -> throwEvalError "a list of strings calls nothing") (\_ -> throwEvalError "a list of strings holds no path") (pure value)
      failureOf = either (Just . failureMessage) (const Nothing)
      traceOf = either (Just . failureTrace) (const Nothing)
      expecting expected = either (Fail . T.pack . show) (assertEqual "bytes" expected)
      refusing message = assertEqual "refusal" (Just message) . failureOf
      -- A call, which is a thunk until something forces it.
      call = "builtins.add 1 1"
      -- The position of the attribute @a@, which this source puts on its
      -- second line, in its third column.
      attributePosition = "builtins.unsafeGetAttrPos \"a\" {\n  a = 1;\n}"
      -- The same call on one line: the attribute's column is the length
      -- of what precedes it, and its line is the one the source starts on.
      attributePrefix = "builtins.unsafeGetAttrPos \"a\" { "
      attributePositionText = attributePrefix <> "a = 1; }"
      -- What @--json --strict@ writes for a position, given its column and
      -- its line.
      positionWritten column line =
        "{\"column\":" <> BS8.pack (show (column :: Int)) <> ",\"file\":\"" <> TE.encodeUtf8 positionsFile <> "\",\"line\":" <> BS8.pack (show (line :: Int)) <> "}\n"
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root >> BS.writeFile (root </> "data.txt") "file contents\n" >> BS.writeFile (root </> "latin1.bin") (BS.pack [0x61, 0xFC, 0x62]))
    (forceRemoveIfExists root)
    $ sequence
      [ runTestM "--json writes a set as builtins.toJSON does, then a newline" $
          expecting "{\"a\":1,\"b\":\"x\"}\n" <$> json ReadForced "{ a = 1; b = \"x\"; }",
        runTestM "--json refuses what nothing has forced, in a set and in a list, and --strict writes it" $ do
          refused <- sequence [json ReadForced ("{ a = " <> call <> "; }"), json ReadForced ("[ (" <> call <> ") ]")]
          forced <- sequence [json ForceValues ("{ a = " <> call <> "; }"), json ForceValues ("[ (" <> call <> ") ]")]
          pure $
            assertEqual "refusals" (replicate 2 (Just "cannot convert a thunk to JSON")) (map failureOf refused)
              `andThen` assertEqual "forced" [Right "{\"a\":2}\n", Right "[2]\n"] (map (either (Left . failureMessage) Right) forced),
        -- Upstream names a part by its state, and an element of a map's
        -- result is the application of the function to an element.
        runTestM "--json names a part nothing has evaluated as upstream does, a function application where it is one, and --strict writes it" $ do
          applied <- json ReadForced "builtins.map (x: x) [ 1 ]"
          forced <- json ForceValues "builtins.map (x: x) [ 1 ]"
          pure $
            refusing "cannot convert a function application to JSON" applied
              `andThen` expecting "[1]\n" forced,
        -- From 2.34.0 a value whose force failed is a failed value, which
        -- the JSON writer names an error (showType in eval.cc) and the
        -- printer and the XML writer write as a thunk.
        runTestM "--json names a part whose force failed an error, and the printer and --xml write it unevaluated" $ do
          let failedPart = "let s = { a = throw \"x\"; }; in builtins.seq (builtins.tryEval s.a).success s"
          refused <- json ReadForced failedPart
          printed <- printedInFile failedPart
          written <- xml ReadForced XmlWithoutLocations failedPart
          pure $
            refusing "cannot convert an error to JSON" refused
              `andThen` expecting "{ a = <CODE>; }" printed
              `andThen` expecting (document "  <attrs>\n    <attr name=\"a\">\n      <unevaluated />\n    </attr>\n  </attrs>\n") written,
        -- Upstream defers a position's line and column as applications of
        -- primops that no name reaches, so a writer that forces nothing
        -- meets an application, and one that forces writes the integers.
        runTestM "--json names the line and column of a position as function applications, and --strict writes them" $ do
          lazy <- jsonInFile ReadForced attributePosition
          forced <- jsonInFile ForceValues attributePosition
          pure $
            refusing "cannot convert a function application to JSON" lazy
              `andThen` expecting (positionWritten 3 2) forced,
        runTestM "--xml writes the line and column of a position as unevaluated, and --strict writes them" $ do
          lazy <- xmlInFile ReadForced XmlWithoutLocations attributePosition
          forced <- xmlInFile ForceValues XmlWithoutLocations attributePosition
          let positionAround column line =
                document
                  ( "  <attrs>\n    <attr name=\"column\">\n      "
                      <> column
                      <> "\n    </attr>\n    <attr name=\"file\">\n      <string value=\""
                      <> TE.encodeUtf8 positionsFile
                      <> "\" />\n    </attr>\n    <attr name=\"line\">\n      "
                      <> line
                      <> "\n    </attr>\n  </attrs>\n"
                  )
          pure $
            expecting (positionAround "<unevaluated />" "<unevaluated />") lazy
              `andThen` expecting (positionAround "<int value=\"3\" />" "<int value=\"2\" />") forced,
        -- Forcing one of the two is kept in its cell and leaves the other as
        -- it was, which the print of the set shows.
        runTestM "forcing the line of a position leaves its column unevaluated, and the line is its integer afterwards" $
          expecting ("{ column = <CODE>; file = \"" <> TE.encodeUtf8 positionsFile <> "\"; line = 1; }")
            <$> printedInFile "let p = builtins.unsafeGetAttrPos \"a\" { a = 1; }; in builtins.seq p.line p",
        runTestM "the position __curPos gives has its line and column deferred, as the position of an attribute does" $ do
          lazy <- jsonInFile ReadForced "\n  __curPos"
          forced <- jsonInFile ForceValues "\n  __curPos"
          pure $
            refusing "cannot convert a function application to JSON" lazy
              `andThen` expecting (positionWritten 3 2) forced,
        runTestM "the line and column of a position are those its source puts it at, wherever that is" . quickCheckPasses $
          QC.forAll ((,) <$> QC.chooseInt (0, maxPadding) <*> QC.chooseInt (0, maxPadding)) $ \(newlines, indent) -> QC.ioProperty $ do
            let source = T.replicate newlines "\n" <> T.replicate indent " " <> attributePositionText
                column = indent + T.length attributePrefix + 1
            written <- jsonInFile ForceValues source
            pure $ case written of
              Right bytes -> QC.counterexample (T.unpack source) (bytes QC.=== positionWritten column (newlines + 1))
              Left failure -> QC.counterexample (show failure) False,
        runTestM "--json writes what evaluation has forced already, without --strict" $
          expecting "{\"a\":2}\n" <$> json ReadForced ("let a = " <> call <> "; in builtins.seq a { inherit a; }"),
        runTestM "--json refuses a function, at the top and, with --strict, in a set" $ do
          top <- json ReadForced "x: x"
          nested <- json ForceValues "{ a = x: x; }"
          pure (refusing "cannot convert a function to JSON" top `andThen` refusing "cannot convert a function to JSON" nested),
        runTestM "--json names where in the value a failure is, the element or the attribute, outermost first, whether the part is refused as forced or as left unforced" $ do
          viaMember <- json ForceValues "{ a = x: x; }"
          viaElement <- json ForceValues "[ 1 (x: x) ]"
          nested <- json ForceValues "{ a = [ 1 { b = x: x; } ]; }"
          viaOutPath <- json ForceValues "{ a = { outPath = x: x; }; }"
          unforcedMember <- json ReadForced ("{ a = " <> call <> "; }")
          unforcedElement <- json ReadForced ("[ 1 (" <> call <> ") ]")
          topLevel <- json ReadForced "x: x"
          pure $
            assertEqual "a member" (Just ["while evaluating attribute 'a'"]) (traceOf viaMember)
              `andThen` assertEqual "an element" (Just ["while evaluating list element at index 1"]) (traceOf viaElement)
              `andThen` assertEqual "nested" (Just ["while evaluating attribute 'a'", "while evaluating list element at index 1", "while evaluating attribute 'b'"]) (traceOf nested)
              `andThen` assertEqual "an outPath" (Just ["while evaluating attribute 'a'", "while using the `outPath` attribute"]) (traceOf viaOutPath)
              `andThen` assertEqual "a member not forced" (Just ["while evaluating attribute 'a'"]) (traceOf unforcedMember)
              `andThen` assertEqual "an element not forced" (Just ["while evaluating list element at index 1"]) (traceOf unforcedElement)
              `andThen` assertEqual "the value itself, under no line" (Just []) (traceOf topLevel),
        runTestM "--json copies a path to the store, and writes what an outPath and a __toString give" $ do
          written <- json ForceValues "[ ./data.txt { outPath = \"/o\"; } { __toString = self: \"s\"; } ]"
          pure $
            assertEqual
              "a store path of the file, then the string of each set"
              (Right (Just True))
              (fmap ((BS.stripPrefix "[\"" >=> BS.stripSuffix "\",\"/o\",\"s\"]\n") >=> Just . isStorePathOfData) written),
        runTestM "--xml --no-location writes the document upstream writes for a set" $
          expecting
            ( document
                "  <attrs>\n\
                \    <attr name=\"a\">\n\
                \      <int value=\"1\" />\n\
                \    </attr>\n\
                \    <attr name=\"b\">\n\
                \      <string value=\"x&lt;\" />\n\
                \    </attr>\n\
                \  </attrs>\n"
            )
            <$> xml ReadForced XmlWithoutLocations "{ a = 1; b = \"x<\"; }",
        runTestM "without --strict, --json evaluates the outPath and __toString of a set to write it, and --xml its type" $ do
          viaOutPath <- json ReadForced "{ outPath = builtins.substring 0 1 \"tx\"; }"
          viaToString <- json ReadForced "{ __toString = self: builtins.substring 0 1 \"tx\"; }"
          typed <- xml ReadForced XmlWithoutLocations ("{ a = " <> call <> "; type = builtins.substring 0 1 \"tx\"; }")
          pure $
            expecting "\"t\"\n" viaOutPath
              `andThen` expecting "\"t\"\n" viaToString
              `andThen` expecting
                ( document
                    "  <attrs>\n\
                    \    <attr name=\"a\">\n\
                    \      <unevaluated />\n\
                    \    </attr>\n\
                    \    <attr name=\"type\">\n\
                    \      <string value=\"t\" />\n\
                    \    </attr>\n\
                    \  </attrs>\n"
                )
                typed,
        runTestM "--xml gives each attribute its line and column, sorted among its other attributes" $
          expecting
            ( document
                "  <attrs>\n\
                \    <attr column=\"3\" line=\"1\" name=\"a\">\n\
                \      <int value=\"1\" />\n\
                \    </attr>\n\
                \    <attr column=\"10\" line=\"1\" name=\"b\">\n\
                \      <int value=\"2\" />\n\
                \    </attr>\n\
                \  </attrs>\n"
            )
            <$> xml ReadForced XmlWithLocations "{ a = 1; b = 2; }",
        runTestM "--xml writes what nothing has forced as unevaluated, and --strict forces it" $ do
          lazy <- xml ReadForced XmlWithoutLocations ("{ a = " <> call <> "; }")
          strict <- xml ForceValues XmlWithoutLocations ("{ a = " <> call <> "; }")
          let attrAround inner = document ("  <attrs>\n    <attr name=\"a\">\n      " <> inner <> "\n    </attr>\n  </attrs>\n")
          pure (expecting (attrAround "<unevaluated />") lazy `andThen` expecting (attrAround "<int value=\"2\" />") strict),
        runTestM "--xml gives a function its line and column, and none under --no-location" $ do
          located <- xml ReadForced XmlWithLocations "x: x"
          bare <- xml ReadForced XmlWithoutLocations "x: x"
          pure $
            expecting (document "  <function column=\"1\" line=\"1\">\n    <varpat name=\"x\" />\n  </function>\n") located
              `andThen` expecting (document "  <function>\n    <varpat name=\"x\" />\n  </function>\n") bare,
        runTestM "--xml gives a pattern's function the position of its first token" $
          expecting (document "  <function column=\"1\" line=\"1\">\n    <attrspat ellipsis=\"1\" name=\"args\">\n      <attr name=\"a\" />\n    </attrspat>\n  </function>\n")
            <$> xml ReadForced XmlWithLocations "args@{ a, ... }: a",
        -- The derivation function is the wrapper's lambda, which sits at
        -- the line and column its text puts it, in the file it is named for.
        runTestM "--xml gives the derivation function the position of the wrapper's lambda" $
          expecting (document "  <function column=\"1\" line=\"29\" path=\"/derivation-internal.nix\">\n    <attrspat ellipsis=\"1\" name=\"drvAttrs\">\n      <attr name=\"outputs\" />\n    </attrspat>\n  </function>\n")
            <$> xml ForceValues XmlWithLocations "derivation",
        runTestM "--xml writes a primop as unevaluated, and an attribute no source gave no position" $ do
          primop <- xml ForceValues XmlWithLocations "builtins.map"
          listed <- xml ForceValues XmlWithLocations "builtins.fromJSON \"{\\\"a\\\":1}\""
          pure $
            expecting (document "  <unevaluated />\n") primop
              `andThen` expecting (document "  <attrs>\n    <attr name=\"a\">\n      <int value=\"1\" />\n    </attr>\n  </attrs>\n") listed,
        runTestM "--xml --strict writes a document up to a failure, its open elements closed, and the failure still stands" $ do
          inSet <- stopped ForceValues "{ a = 1; b = throw \"x\"; }"
          inList <- stopped ForceValues "[ 1 (throw \"y\") ]"
          raisedFromSet <- raising ForceValues "{ a = 1; b = throw \"x\"; }"
          pure $
            expecting
              (Just (document "  <attrs>\n    <attr name=\"a\">\n      <int value=\"1\" />\n    </attr>\n    <attr name=\"b\">\n    </attr>\n  </attrs>\n"))
              inSet
              `andThen` expecting (Just (document "  <list>\n    <int value=\"1\" />\n  </list>\n")) inList
              `andThen` assertEqual "failure" (Just "x") (failureOf raisedFromSet),
        runTestM "--xml without --strict writes a failing part as unevaluated, with no failure" $ do
          lazy <- stopped ReadForced "{ a = throw \"x\"; }"
          pure (expecting Nothing lazy),
        -- The type of a set is what the writer forces whatever the flags, so
        -- its failure stops the document where the strict walk's does.
        runTestM "--xml without --strict writes a document up to the failure of the type it forces" $ do
          partial <- stopped ReadForced "let s = { type = throw \"x\"; }; in builtins.seq s { inherit s; }"
          raised <- raising ReadForced "let s = { type = throw \"x\"; }; in builtins.seq s { inherit s; }"
          pure $
            expecting (Just (document "  <attrs>\n    <attr name=\"s\">\n    </attr>\n  </attrs>\n")) partial
              `andThen` assertEqual "failure" (Just "x") (failureOf raised),
        runTestM "--raw writes a string with no newline, and the bytes of one that is not UTF-8" $ do
          plain <- raw "\"a\\nb\""
          latin <- raw "builtins.readFile ./latin1.bin"
          pure (expecting "a\nb" plain `andThen` expecting (BS.pack [0x61, 0xFC, 0x62]) latin),
        runTestM "--raw copies a path to the store as interpolation does, with no newline" $ do
          copied <- raw "./data.txt"
          interpolated <- raw "\"${./data.txt}\""
          pure $
            assertEqual "a store path of the file" (Right True) (fmap isStorePathOfData copied)
              `andThen` assertEqual "as interpolation" interpolated copied,
        runTestM "--raw writes the string a set with an outPath or a __toString gives" $ do
          viaOutPath <- raw "{ outPath = \"/o\"; }"
          viaToString <- raw "{ __toString = self: \"s\"; }"
          pure (expecting "/o" viaOutPath `andThen` expecting "s" viaToString),
        runTestM "--raw refuses what no string interpolation takes, naming what it was generating" $ do
          refused <- sequence [raw "1", raw "[ \"a\" ]", raw "{ a = 1; }"]
          pure $
            assertEqual "messages" [Just "cannot coerce an integer to a string: 1", Just "cannot coerce a list to a string: [ \"a\" ]", Just "cannot coerce a set to a string: { a = 1; }"] (map failureOf refused)
              `andThen` assertEqual "context" (replicate 3 (Just ["while generating the nix-instantiate output"])) (map traceOf refused),
        runTestM "--raw names the attribute whose value it refuses, outside what it was generating" $ do
          viaOutPath <- raw "{ outPath = 1; }"
          viaToString <- raw "{ __toString = self: 1; }"
          pure $
            assertEqual "messages" (replicate 2 (Just "cannot coerce an integer to a string: 1")) (map failureOf [viaOutPath, viaToString])
              `andThen` assertEqual "an outPath" (Just ["while using the `outPath` attribute", "while generating the nix-instantiate output"]) (traceOf viaOutPath)
              `andThen` assertEqual "a __toString" (Just ["while using the result of the `__toString` attribute", "while generating the nix-instantiate output"]) (traceOf viaToString),
        runTestM "a list coerced under a caller's context line adds it to the failure of an element, whether a refusal, which has the element's own, or an evaluation" $ do
          joined <- coercedList "[ \"a\" 1 ]"
          refused <- coercedList "[ \"a\" { a = 1; } ]"
          failed <- coercedList "[ (throw \"x\") ]"
          pure $
            assertEqual "joined" (Right "a 1") (fmap fst joined)
              `andThen` assertEqual "refusal" (Just "cannot coerce a set to a string: { a = 1; }", Just ["outer", "while evaluating one element of the list"]) (failureOf refused, traceOf refused)
              `andThen` assertEqual "evaluation" (Just "x", Just ["outer"]) (failureOf failed, traceOf failed),
        runTestM "--json --strict writes what builtins.toJSON does, then a newline, for any value with no function in it" . quickCheckPasses $
          QC.forAll (genSource 3) $ \source -> QC.ioProperty $ do
            flagged <- json ForceValues source
            builtin <- evalNixIO root ("builtins.toJSON (" <> source <> ")")
            pure $ case (flagged, builtin) of
              (Right bytes, Right (VStr text _)) -> QC.counterexample (T.unpack source) (bytes QC.=== text <> "\n")
              other -> QC.counterexample (T.unpack source <> ": " <> show other) False
      ]
  where
    quickCheckPasses property = do
      result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False, QC.maxSuccess = 50} property
      pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | Nix source for a value of data alone, of at most the depth given:
-- integers, floats, strings, Booleans, null, lists and sets.
genSource :: Int -> QC.Gen Text
genSource depth =
  QC.oneof $
    [ intSource <$> QC.chooseInt (-1000, 1000),
      QC.elements ["0.5", "1.5", "(-2.25)", "3.0"],
      stringSource <$> QC.listOf (QC.elements stringChars),
      QC.elements ["true", "false", "null"]
    ]
      <> [nested | depth > 0]
  where
    nested = QC.oneof [listSource, setSource]
    listSource = (\items -> "[ " <> T.unwords items <> " ]") <$> QC.listOf (genSource (depth - 1))
    setSource = do
      names <- nub <$> QC.listOf (QC.elements ["a", "b", "c", "d", "e"])
      bindings <- traverse (\name -> (\value -> name <> " = " <> value <> ";") <$> genSource (depth - 1)) names
      pure ("{ " <> T.unwords bindings <> " }")
    intSource n
      | n < 0 = "(" <> T.pack (show n) <> ")"
      | otherwise = T.pack (show n)
    -- Characters JSON escapes and a few it does not, and the ones a Nix
    -- string needs escaped.
    stringChars = "abc XYZ09\233\"\\\n\t\r$" :: String
    stringSource chars = "\"" <> T.concatMap escaped (T.pack chars) <> "\""
    escaped = \case
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\t' -> "\\t"
      '\r' -> "\\r"
      '$' -> "\\$"
      other -> T.singleton other
