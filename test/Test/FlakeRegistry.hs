{-# LANGUAGE ScopedTypeVariables #-}

-- | Tests of a flake registry's entries changed, of the bytes a registry
-- file is written as, and of a registry file changed on disk.
module Test.FlakeRegistry
  ( testRegistryEdit,
    testRegistryFile,
  )
where

import Control.Exception (IOException, bracket_, try)
import Control.Monad.Except (runExceptT)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Either (fromRight, isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.HostLink (ParentSteps (..), resolveHostPath)
import Nix.Eval.Policy (ForgeArchives (..), PathRules (..))
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Fetch.Input (InputContext (..), TreeRequirement (..))
import Nix.Fetch.Url (runChecked)
import Nix.Flake.Ref (FlakeRef, parseFlakeRef)
import Nix.Flake.Registry (RegistryEntry (..), readRegistry, registryEntry)
import Nix.Flake.Registry.Edit (addEntry, removeEntry, renderRegistry)
import Nix.Flake.Registry.File (editRegistryFile)
import Nix.HostPath (hostPathText)
import qualified System.Directory as Dir
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (AppendMode), withBinaryFile)
import qualified System.Info as SI
import qualified System.OsPath as OP
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, quickCheckPasses, runTest, runTestM, symlinksAvailable)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | A context with flakes on, under POSIX paths.
flakesOn :: InputContext
flakesOn = InputContext (parseFeatures "flakes") PosixPaths TrustForgeArchives

-- | The flake a string refers to.
referenceTo :: ByteString -> Either Text FlakeRef
referenceTo = fst . runChecked . parseFlakeRef flakesOn RequireTree

-- | The entry that maps one string's flake to another's.
mapping :: ByteString -> ByteString -> Either Text RegistryEntry
mapping from to = registryEntry <$> referenceTo from <*> referenceTo to

-- | The registry file of the entries, or no bytes where one is refused.
written :: [Either Text RegistryEntry] -> ByteString
written entries = fromRight "" (renderRegistry =<< sequenceA entries)

-- | An entry that maps one input alone.
exactly :: RegistryEntry -> RegistryEntry
exactly entry = entry {reExact = True}

-- | Entries of a few inputs, so that many share one, mapped to references of
-- several schemes.
genEntry :: QC.Gen RegistryEntry
genEntry = do
  from <- QC.elements ["nixpkgs", "nixpkgs/unstable", "home", "path:/from", "github:o/r"]
  to <-
    QC.oneof
      [ ("github:owner/" <>) <$> genName,
        (\name dir -> "path:/" <> name <> "?dir=" <> dir) <$> genName <*> genName,
        (\name count -> "path:/" <> name <> "?revCount=" <> BC.pack (show (count :: Word))) <$> genName <*> QC.arbitrary,
        (\name -> "git+https://example.org/" <> name <> "?ref=main&shallow=1") <$> genName,
        pure "path:/a%20%C3%A9%22%5C"
      ]
  exact <- QC.arbitrary
  case mapping from to of
    Right entry -> pure entry {reExact = exact}
    Left _ -> QC.discard
  where
    genName = BC.pack <$> QC.listOf1 (QC.elements ['a' .. 'z'])

-- ---------------------------------------------------------------------------
-- Entries
-- ---------------------------------------------------------------------------

-- | Entries added and removed, and the bytes they are written as.
testRegistryEdit :: IO [Bool]
testRegistryEdit = do
  putStrLn "flake/registry-edit"
  readBack <- quickCheckPasses . QC.forAll (QC.listOf genEntry) $ \entries ->
    fmap (readRegistry flakesOn "r") (renderRegistry entries) QC.=== Right (entries, [])
  removesAdded <- quickCheckPasses . QC.forAll ((,) <$> genEntry <*> QC.listOf genEntry) $ \(entry, entries) ->
    removeEntry (reFrom entry) (addEntry entry entries) QC.=== removeEntry (reFrom entry) entries
  addsOnce <- quickCheckPasses . QC.forAll ((,) <$> genEntry <*> QC.listOf genEntry) $ \(entry, entries) ->
    addEntry entry (addEntry entry entries) QC.=== addEntry entry entries
  sequence
    [ runTest "a registry that is written reads back to its entries" readBack,
      runTest "removing an added entry leaves the others as they were, in their order" removesAdded,
      runTest "adding an entry twice is adding it once" addsOnce,
      runTest "an entry added goes last, in place of each one for the same input, and one for the input at a branch stays" $
        assertEqual
          "entries"
          (sequenceA [mapping "nixpkgs/unstable" "path:/b", mapping "home" "path:/c", mapping "nixpkgs" "path:/new"])
          (addEntry <$> mapping "nixpkgs" "path:/new" <*> sequenceA [mapping "nixpkgs" "path:/a", mapping "nixpkgs/unstable" "path:/b", exactly <$> mapping "nixpkgs" "path:/z", mapping "home" "path:/c"]),
      runTest "a file has its members in byte order, an entry's directory among its target's attributes, exact where it is, and no final line break" $
        assertEqual
          "bytes"
          (Right (BC.intercalate "\n" registryLines))
          (renderRegistry =<< sequenceA [exactly <$> mapping "other" "path:/other", mapping "nixpkgs" "github:NixOS/nixpkgs/nixos-20.03?dir=lib"]),
      runTest "a file of no entries has null for them" $
        assertEqual "bytes" (Right "{\n  \"flakes\": null,\n  \"version\": 2\n}") (renderRegistry []),
      runTest "an entry with a string that is not UTF-8 is refused in upstream's words" $
        assertEqual "refusal" (Left "[json.exception.type_error.316] invalid UTF-8 byte at index 2: 0xFF") (renderRegistry =<< sequenceA [mapping "x" "path:/a%FF"])
          `andThen` assertEqual "cut short" (Left "[json.exception.type_error.316] incomplete UTF-8 string; last byte: 0xC3") (renderRegistry =<< sequenceA [mapping "x" "path:/a%C3"])
    ]
  where
    registryLines =
      [ "{",
        "  \"flakes\": [",
        "    {",
        "      \"exact\": true,",
        "      \"from\": {",
        "        \"id\": \"other\",",
        "        \"type\": \"indirect\"",
        "      },",
        "      \"to\": {",
        "        \"path\": \"/other\",",
        "        \"type\": \"path\"",
        "      }",
        "    },",
        "    {",
        "      \"from\": {",
        "        \"id\": \"nixpkgs\",",
        "        \"type\": \"indirect\"",
        "      },",
        "      \"to\": {",
        "        \"dir\": \"lib\",",
        "        \"owner\": \"NixOS\",",
        "        \"ref\": \"nixos-20.03\",",
        "        \"repo\": \"nixpkgs\",",
        "        \"type\": \"github\"",
        "      }",
        "    }",
        "  ],",
        "  \"version\": 2",
        "}"
      ]

-- ---------------------------------------------------------------------------
-- Files
-- ---------------------------------------------------------------------------

-- | A registry file changed where it is.
testRegistryFile :: IO [Bool]
testRegistryFile = do
  putStrLn "flake/registry-file"
  base <- Dir.getTemporaryDirectory >>= Dir.canonicalizePath
  links <- symlinksAvailable
  let root = base </> "nova-nix-test-registry-file"
      file = root </> "made" </> "for it" </> "registry.json"
      shown = canonPathValue . T.pack
      editing edit path = OP.encodeFS path >>= runExceptT . editRegistryFile flakesOn edit
      adding from to path = either (pure . Left) (\entry -> editing (addEntry entry) path) (mapping from to)
      place path bytes = Dir.createDirectoryIfMissing True (takeDirectory path) *> BS.writeFile path bytes
      refusesOver label bytes reason =
        runTestM label $ do
          let broken = root </> "broken.json"
          place broken bytes
          outcome <- adding "new" "path:/new" broken
          kept <- BS.readFile broken
          pure $
            assertEqual "refusal" (Left ("not writing over a flake registry that was not read whole: " <> reason (shown broken))) outcome
              `andThen` assertEqual "bytes" bytes kept
  bracket_ (forceRemoveIfExists root *> Dir.createDirectoryIfMissing True root) (forceRemoveIfExists root) $
    sequence
      [ runTestM "a registry that is not there is made, with the directories above it, and nothing is left beside it" $ do
          outcome <- adding "a" "path:/a" file
          bytes <- BS.readFile file
          beside <- Dir.listDirectory (takeDirectory file)
          pure (assertEqual "outcome" (Right ()) outcome `andThen` assertEqual "bytes" (written [mapping "a" "path:/a"]) bytes `andThen` assertEqual "beside" ["registry.json"] beside),
        runTestM "the entries a registry holds stay when one is added" $ do
          outcome <- adding "b" "path:/b" file
          bytes <- BS.readFile file
          pure (assertEqual "outcome" (Right ()) outcome `andThen` assertEqual "bytes" (written [mapping "a" "path:/a", mapping "b" "path:/b"]) bytes),
        refusesOver "a file that is no JSON is not written over" "{\"version\": 2, \"flakes\": [" $ \path ->
          "cannot parse flake registry '" <> path <> "': [json.exception.parse_error.101] parse error at line 1, column 27: syntax error while parsing value - unexpected end of input; expected '[', '{', or a literal",
        refusesOver "a registry of another version is not written over" "{\"version\": 3, \"flakes\": []}" $ \path ->
          "cannot read flake registry '" <> path <> "': error: flake registry '" <> path <> "' has unsupported version 3",
        refusesOver "a registry with an entry that cannot be read after one that can is not written over" "{\"version\":2,\"flakes\":[{\"from\":{\"type\":\"indirect\",\"id\":\"a\"},\"to\":{\"type\":\"path\",\"path\":\"/a\"}},{\"from\":{\"id\":\"b\"},\"to\":{\"type\":\"path\",\"path\":\"/b\"}}]}" $ \path ->
          "cannot read flake registry '" <> path <> "': error: 'type' attribute to specify input scheme is required but not provided",
        refusesOver "a file with other members and no flakes is not written over as an empty registry" "{\"version\": 2, \"flake\": [{\"from\": 1}], \"x\": 1}" $ \path ->
          "cannot read flake registry '" <> path <> "': it has no 'flakes', but other members",
        runTestM "a file of a version alone is an empty registry" $ do
          let bare = root </> "bare.json"
          place bare "{\"version\": 2}"
          outcome <- adding "a" "path:/a" bare
          bytes <- BS.readFile bare
          pure (assertEqual "outcome" (Right ()) outcome `andThen` assertEqual "bytes" (written [mapping "a" "path:/a"]) bytes),
        runTestM "the entries of a file stay, and what else it holds does not" $ do
          let more = root </> "more.json"
          place more "{\"comment\": \"mine\", \"flakes\": [{\"exact\": true, \"from\": {\"type\": \"indirect\", \"id\": \"a\"}, \"note\": 1, \"to\": {\"type\": \"path\", \"path\": \"/a\"}}], \"version\": 2}"
          outcome <- adding "b" "path:/b" more
          bytes <- BS.readFile more
          pure (assertEqual "outcome" (Right ()) outcome `andThen` assertEqual "bytes" (written [exactly <$> mapping "a" "path:/a", mapping "b" "path:/b"]) bytes),
        runTestM "on Windows a file on a share is the one the system finds, by its path as it was given" $ do
          let onShare = ["\\\\server\\share\\registry.json", "//server/share/registry.json"]
          given <- traverse OP.encodeFS onShare
          found <- traverse (runExceptT . resolveHostPath ParentOfName) given
          pure (if SI.os == "mingw32" then assertEqual "found" [Right (hostPathText path, Just path) | path <- given] found else Pass),
        runTestM "a directory is no registry to write over" $ do
          outcome <- adding "a" "path:/a" root
          pure (assertEqual "refusal" (Left ("not writing over a flake registry that was not read whole: cannot read flake registry '" <> shown root <> "': error: file '" <> shown root <> "' is not a regular file")) outcome),
        runTestM "entries that cannot be written leave the file as it is" $ do
          before <- BS.readFile file
          outcome <- adding "c" "path:/c%FF" file
          after <- BS.readFile file
          pure (assertEqual "refused" True (isLeft outcome) `andThen` assertEqual "bytes" before after),
        if links
          then runTestM "a link's file is changed, and the link stays" $ do
            let target = root </> "dotfiles" </> "registry.json"
                link = root </> "linked.json"
            place target (written [mapping "a" "path:/a"])
            Dir.createFileLink target link
            outcome <- adding "b" "path:/b" link
            stays <- Dir.pathIsSymbolicLink link
            bytes <- BS.readFile target
            pure (assertEqual "outcome" (Right ()) outcome `andThen` assertEqual "a link" True stays `andThen` assertEqual "bytes" (written [mapping "a" "path:/a", mapping "b" "path:/b"]) bytes)
          else runTest "a link's file is changed, and the link stays (skipped: no symlinks here)" Pass,
        runTestM "a file that may not be written to is left as it is" $ do
          let kept = root </> "read-only.json"
          place kept (written [])
          permissions <- Dir.getPermissions kept
          Dir.setPermissions kept (Dir.setOwnerWritable False permissions)
          -- Root writes to it all the same.
          writable <- try (withBinaryFile kept AppendMode (const (pure ())))
          outcome <- adding "a" "path:/a" kept
          bytes <- BS.readFile kept
          pure $ case writable of
            Right () -> Pass
            Left (_ :: IOException) -> assertEqual "refused" (Left True) (first (("opening file \"" <> shown kept <> "\": ") `T.isPrefixOf`) outcome) `andThen` assertEqual "bytes" (written []) bytes
      ]
