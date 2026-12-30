-- | What the commands on a flake's trees work out without fetching or running
-- anything: what is cloned, what Git is told, what changed in a work tree,
-- and the store path of a locked input.
module Test.FlakeTrees (testFlakeTrees) where

import Control.Exception (AsyncException (..), throwIO, try)
import Control.Monad.Except (runExceptT)
import Control.Monad.Trans (lift)
import Control.Monad.Writer.Strict (Writer, runWriter, tell)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Eval.Policy (ForgeArchives (..), PathRules (..))
import Nix.Eval.Types (InputStream (..), ProgramResult (..))
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Fetch.Input (InputContext (..), TreeRequirement (..))
import Nix.Fetch.Url (Checked, runChecked)
import Nix.Fetch.WorkTree (EntryState (..), IndexEntry (..), TreeEntry (..), changedPaths)
import Nix.Flake.Archive (inputsWithTrees, lockedStorePath)
import Nix.Flake.Clone (CloneSource (..), checkCopied, cloneArguments, cloneSource)
import Nix.Flake.Lock (nodeKeyText, readLockFile)
import Nix.Flake.Ref (FlakeRef (..), parseFlakeRef)
import Nix.Flake.Template (Found (..), Looking (..))
import Nix.Flake.Template.Host (hostLooking, newFileWith)
import Nix.Flake.WorkTree (GitRunner, trackFiles)
import Nix.Host (Host (..), currentHost)
import Nix.Store (CaseSensitivity (..))
import Nix.Store.EntryName (NameRules (..))
import Nix.Store.Path (defaultStoreDir, storePathToText)
import NovaCache.NAR (NarEntry (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory)
import System.FilePath ((</>))
import System.IO.Error (ioeGetErrorString)
import qualified System.OsPath as OP
import Test.Harness (andThen, assertEqual, forceRemoveIfExists, runTest, runTestM)

-- | A context with flakes on, under POSIX paths.
flakesOn :: InputContext
flakesOn = InputContext (parseFeatures "flakes") PosixPaths TrustForgeArchives

-- | What a step makes of a reference.
ofReference :: (FlakeRef -> Checked a) -> ByteString -> Either Text a
ofReference step url = fst (runChecked (parseFlakeRef flakesOn RequireTree url >>= step))

commit :: ByteString
commit = "da67096a3b9bf56a91d16901293e51ba5b49a27e"

-- | A lock file whose root has an input in its own tree, which has one of its
-- own.
relativeLock :: ByteString
relativeLock =
  "{\"nodes\":{\"leaf\":{\"locked\":{\"narHash\":\"sha256-VbP1mHisstLlv8Pc9lIyruZXn2XJioN3K82TBa+JtDo=\",\"path\":\"/leaf\",\"type\":\"path\"},\"original\":{\"path\":\"/leaf\",\"type\":\"path\"}},\
  \\"root\":{\"inputs\":{\"sub\":\"sub\"}},\
  \\"sub\":{\"inputs\":{\"leaf\":\"leaf\"},\"locked\":{\"path\":\"./sub\",\"type\":\"path\"},\"original\":{\"path\":\"./sub\",\"type\":\"path\"},\"parent\":[]}},\"root\":\"root\",\"version\":7}"

testFlakeTrees :: IO [Bool]
testFlakeTrees = do
  putStrLn "a flake's trees"
  sequence
    [ runTest "a forge's repository is cloned over HTTPS, at the branch or tag that is named" $
        assertEqual
          "sources"
          [ Right (ClonedRepository "https://github.com/o/r.git" Nothing),
            Right (ClonedRepository "https://git.example.org/o/r.git" (Just "v1")),
            Right (ClonedRepository "https://git.sr.ht/~o/r" Nothing),
            Right (ClonedRepository "ssh://git@h/r" (Just "main"))
          ]
          (map cloned ["github:o/r", "gitlab:o/r/v1?host=git.example.org", "sourcehut:~o/r", "git+ssh://git@h/r?ref=main"]),
      runTest "nothing else is cloned, but copied" $
        assertEqual "sources" [Right CopiedTree, Right CopiedTree] (map cloned ["path:/x", "https://h/x.tar.gz"]),
      runTest "a revision is not cloned" $
        assertEqual
          "refusals"
          [ Left ("Git input 'git+https://github.com/o/r.git?rev=" <> hash <> "' has a commit hash but no branch/tag name"),
            Left "cloning a specific revision is not implemented",
            Left "cloning a specific revision is not implemented"
          ]
          (map cloned ["github:o/r/" <> commit, "git+https://h/r?rev=" <> commit, "git+https://h/r?ref=main&rev=" <> commit]),
      runTest "a tree is not copied where two of its names would be one file" $
        assertEqual
          "checked"
          [Left "the tree's 'd/make\\u001bfile' and 'd/MAKE\\u001bfile' would be one file here", Right ()]
          [checkCopied sensitivity (NarDirectory [("d", NarDirectory [("make\ESCfile", NarRegular False ""), ("MAKE\ESCfile", NarRegular False "")])]) | sensitivity <- [CaseInsensitive, CaseSensitive]],
      runTest "neither the repository nor the directory is an option of Git's" $
        assertEqual "arguments" [["clone", "--", "-r", "-d"], ["clone", "--branch", "b", "--", "r", "d"]] [cloneArguments "-r" Nothing "-d", cloneArguments "r" (Just "b") "d"],
      runTest "Git is asked whether it takes the files the index has not, and told of those that are there in the end, by its input" $
        assertEqual
          "runs"
          ( Right (),
            [ (["ls-files", "-z"], ""),
              (["add", "--intent-to-add", "--dry-run", "--ignore-missing", "--force", "--pathspec-from-file=-", "--pathspec-file-nul"], named ["*", ":/x", "-f\255"]),
              (["written"], ""),
              (["add", "--intent-to-add", "--force", "--pathspec-from-file=-", "--pathspec-file-nul"], named ["*", "-f\255"])
            ]
          )
          (tracking (const 0) ["*", "known", ":/x", "-f\255", "in\nconflict"] ["*", "known", "-f\255"]),
      runTest "it is not told of files it knows, nor of any where it refuses one" $
        assertEqual "known" (Right (), [["ls-files", "-z"], ["written"]]) (map fst <$> tracking (const 0) ["known"] ["known"])
          `andThen` assertEqual "refused" (Left "program \"git\" failed with exit code 128", ["ls-files", "add"]) (concatMap (take 1 . fst) <$> tracking (\arguments -> if "--dry-run" `elem` arguments then 128 else 0) ["x"] ["x"]),
      runTest "on macOS a name that is not ASCII is an argument, and is asked for by itself where the index may have it under another spelling" $
        assertEqual
          "runs"
          ( Right (),
            [ (["ls-files", "-z"], ""),
              (["ls-files", "-z", "--", ":(literal)e\x301", ":(literal)held\x301"], ""),
              (["ls-files", "-z", "--", ":(literal)e\x301"], ""),
              (["ls-files", "-z", "--", ":(literal)held\x301"], ""),
              (["add", "--intent-to-add", "--dry-run", "--ignore-missing", "--force", "--pathspec-from-file=-", "--pathspec-file-nul"], named ["a", "\255"]),
              (["add", "--intent-to-add", "--dry-run", "--ignore-missing", "--force", "--", ":(literal)e\x301"], ""),
              (["written"], ""),
              (["add", "--intent-to-add", "--force", "--", ":(literal)e\x301"], "")
            ]
          )
          (trackingOn DarwinNames (const 0) ["a", "known", "\255", "e\204\129", "held\204\129"] ["e\204\129", "held\204\129"]),
      runTestM "a path that cannot be looked at is named with its control characters escaped" $ do
        base <- getTemporaryDirectory
        path <- OP.encodeFS (base </> ("a\ESC[2J" <> replicate 300 'b'))
        looked <- try (lookAt hostLooking path)
        pure . assertEqual "looked" True $ case looked of
          Left failure -> let why = T.pack (ioeGetErrorString failure) in "cannot look at '" `T.isPrefixOf` why && "a\\u001b[2Jbbb" `T.isInfixOf` why && not ("\ESC" `T.isInfixOf` why)
          -- Windows has no such name, so nothing is there.
          Right found -> currentHost == WindowsHost && found == FoundNothing,
      runTestM "a file that is not filled to its end is removed, and its failure is a write's" $ do
        base <- (</> "nova-nix-test-new-file") <$> getTemporaryDirectory
        forceRemoveIfExists base
        createDirectoryIfMissing True base
        let at name = OP.encodeFS (base </> name)
            making name fill = at name >>= \path -> newFileWith path (\handle -> BS.hPut handle "part" *> fill)
            there name = doesFileExist (base </> name)
            within = T.replace "\\" "/" . T.replace (T.pack base) "BASE"
        failed <- making "failed" (ioError (userError "full"))
        interrupted <- try (making "interrupted" (throwIO UserInterrupt))
        whole <- making "whole" (pure ())
        taken <- making "whole" (ioError (userError "not asked"))
        nowhere <- making ("a\ESC[2J" </> "b") (pure ())
        left <- traverse there ["failed", "interrupted", "whole"]
        kept <- BS.readFile (base </> "whole")
        forceRemoveIfExists base
        pure $
          assertEqual "failed" (Left "writing file \"BASE/failed\": full") (first within failed)
            `andThen` assertEqual "interrupted" (Left UserInterrupt) (interrupted :: Either AsyncException (Either Text ()))
            `andThen` assertEqual "whole" (Right (), True) (whole, isLeft taken)
            `andThen` assertEqual "opening" True (either (\why -> "opening file \"" `T.isPrefixOf` why && "a\\u001b[2J" `T.isInfixOf` why) (const False) nowhere)
            `andThen` assertEqual "left" [False, False, True] left
            `andThen` assertEqual "contents" "part" kept,
      runTest "the files that changed in a work tree are those that differ from the commit, and the deleted ones those that are gone from it" $
        assertEqual
          "paths"
          (Set.fromList [["added"], ["changed"], ["staged"]], Set.fromList [["gone"], ["removed"]])
          ( changedPaths
              (Just [TreeEntry 0o100644 object [name] | (name, object) <- [("changed", "1"), ("gone", "1"), ("removed", "1"), ("same", "1"), ("staged", "1")]])
              entries
              [(entry, state) | entry <- entries, let state = case iePath entry of ["changed"] -> Changed; ["gone"] -> Gone; ["module"] -> Changed; _ -> Unchanged]
          ),
      runTest "with no commit every file of the index is added" $
        assertEqual "paths" (Set.fromList [["added"], ["changed"], ["gone"], ["same"], ["staged"]], Set.empty) (changedPaths Nothing entries [(entry, Unchanged) | entry <- entries]),
      runTest "a locked input's store path follows from its NAR hash, and one with none has none" $
        assertEqual
          "paths"
          [ Right "/nix/store/amljg55r7k2il8zz0bc2wqn9r7w6jcaq-source",
            Left "cannot compute store path for unlocked input 'path:/x'"
          ]
          (map (fmap (storePathToText defaultStoreDir) . ofReference (lockedStorePath flakesOn)) ["path:/x?narHash=sha256-VbP1mHisstLlv8Pc9lIyruZXn2XJioN3K82TBa%2BJtDo%3D", "path:/x"]),
      runTest "an input in the tree of the flake that has it has no tree of its own, but its own inputs have" $
        assertEqual "keys" (Right ["leaf"]) (map nodeKeyText . Map.keys . inputsWithTrees flakesOn <$> fst (runChecked (readLockFile flakesOn "flake.lock" relativeLock)))
    ]
  where
    named = foldMap (\file -> ":(literal)" <> file <> "\0")
    -- What Git is run with as files are made known to it, given the status of
    -- each run, the files that are to be written and those that are.
    tracking :: ([Text] -> Int) -> [ByteString] -> [ByteString] -> (Either Text (), [([Text], ByteString)])
    tracking = trackingOn PosixNames
    trackingOn :: NameRules -> ([Text] -> Int) -> [ByteString] -> [ByteString] -> (Either Text (), [([Text], ByteString)])
    trackingOn rules status files written = runWriter . runExceptT $ do
      track <- trackFiles rules (git status) files
      lift (tell [(["written"], "")])
      track written
    git :: ([Text] -> Int) -> GitRunner (Writer [([Text], ByteString)])
    git status arguments input = Right (ProgramResult (status arguments) (indexed arguments) "") <$ tell [(arguments, given input)]
    -- What the index has, all of it or of the files that are named.
    indexed arguments
      | null (drop 2 arguments) = "known\0in\nconflict\0in\nconflict\0"
      | any ("held" `T.isInfixOf`) arguments = "h\0"
      | otherwise = ""
    given input = case input of
      WrittenInput bytes -> bytes
      InheritedInput -> "this process's own"
    cloned = ofReference (cloneSource flakesOn . flakeInput)
    hash = TE.decodeUtf8Lenient commit
    entries = [IndexEntry mode object 0 False False [name] | (name, mode, object) <- [("added", 0o100644, "1"), ("changed", 0o100644, "1"), ("gone", 0o100644, "1"), ("module", 0o160000, "1"), ("same", 0o100644, "1"), ("staged", 0o100644, "2")]]
