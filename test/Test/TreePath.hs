{-# LANGUAGE LambdaCase #-}

-- | Paths in a source tree: that none leads out of it, whatever it is made
-- of and whatever links the tree has, and that what a walk finds is what is
-- read there.
module Test.TreePath
  ( testTreePaths,
    testTreeFilesIO,
  )
where

import Control.Exception (IOException, try)
import Control.Monad (void, when)
import Control.Monad.State.Strict (State, modify', runState)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import Data.Either (fromRight)
import Data.Foldable (for_)
import Data.Functor.Identity (Identity (..))
import Data.List (inits, intercalate, isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Void (Void)
import Nix.Eval (MonadEval (..), NixValue (..), unrestrictedPolicy)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.IO (newEvalStateWith, runEvalIO)
import Nix.Eval.Policy (ExprPath (..), LinkRead (..), PathRules (..), SymlinkResolution (..), bytesComponents, followExprLinks, isDriveBytes, walkHostPath, walkPath)
import Nix.Eval.TreeFile (foundFile, treeImport)
import Nix.Eval.TreePath (PathRefusal (..), SourceTree (..), TreeLinks (..), TreePath, TreeWalk (..), importName, readTreeTarget, shownTreePath, treeDirectory, treePathFrom, treePathNames, treePathOf, treePathText, treePathValue, treeRoot, walkTree)
import Nix.Store.Path (StoreDir (..))
import System.Directory (createDirectoryIfMissing, createDirectoryLink, createFileLink, getTemporaryDirectory)
import System.FilePath (dropDrive, takeDirectory, (</>))
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, quickCheckPassesOver, runTest, runTestM, symlinksAvailable, testLogger, testSessionStore)
import qualified Test.QuickCheck as QC

-- | The links of a file system by the names that lead to each from its root.
type Links = Map [ByteString] ByteString

-- | The root of the tree the tests walk.
root :: [ByteString]
root = ["store", "tree"]

-- | Walk to a path of the tree, and say which paths of it were asked about.
walked :: PathRules -> TreeLinks -> Links -> TreePath -> (TreeWalk, [TreePath])
walked rules following links path = reverse <$> runState (walkTree rules following (lookAt rules links) root path) []

-- | What an import calls the file at a path of the tree, and which paths of it
-- were asked about.
named :: PathRules -> Links -> TreePath -> (TreeWalk, [TreePath])
named rules links path = reverse <$> runState (importName rules (lookAt rules links) root path) []

-- | The link at a path of the tree, the path noted.
lookAt :: PathRules -> Links -> TreePath -> State [TreePath] LinkRead
lookAt rules links at = do
  modify' (at :)
  pure (maybe NoLink (readTreeTarget rules . Just) (Map.lookup (located at) links))

-- | The names of a path of the tree from the root of the file system.
located :: TreePath -> [ByteString]
located path = root ++ map TE.encodeUtf8 (treePathNames path)

slashed :: [ByteString] -> ByteString
slashed names = "/" <> BC.intercalate "/" names

-- | The path the host's own reading of a path of the tree comes to, unless
-- it gives up, and the links it follows on the way.
hostReads :: Links -> TreePath -> (Maybe [ByteString], [[ByteString]])
hostReads links path = runState (fmap bytesComponents <$> walkHostPath PosixPaths look (slashed (located path))) []
  where
    look :: ByteString -> State [[ByteString]] (Maybe ByteString)
    look at = do
      let names = bytesComponents at
          target = Map.lookup names links
      target <$ when (isJust target) (modify' (names :))

-- | What an import of a path of the tree that knows of no tree calls its
-- file, unless it gives up: it takes a @..@ of a link at the path itself from
-- the directory's name and not from where the directory is.
imported :: Links -> TreePath -> Maybe [ByteString]
imported links path =
  followExprLinks PosixPaths inPlace (Just . link) (slashed (located path))
    >>= either (const Nothing) (Just . bytesComponents . exprPathNamed)
  where
    link = (`Map.lookup` links) . bytesComponents
    inPlace at = either (const Nothing) Just (runIdentity (walkPath PosixPaths ResolveAncestors neverRefused (Identity . link) at))
    neverRefused :: [ByteString] -> ByteString -> Either Void ()
    neverRefused _ _ = Right ()

genName :: QC.Gen ByteString
genName = QC.elements ["a", "b", "c"]

genNames :: Int -> Int -> QC.Gen [ByteString]
genNames least most = QC.choose (least, most) >>= (`QC.vectorOf` genName)

-- | Links in the tree and beside it, to anywhere, with links to directories
-- and links below those among them.
genLinks :: QC.Gen Links
genLinks = do
  anywhere <- QC.listOf ((,) <$> place <*> target)
  deep <- QC.listOf $ do
    door <- genNames 1 2
    room <- genNames 2 4
    name <- genName
    climb <- replicate <$> QC.choose (0, 8) <*> pure ".."
    below <- genNames 1 3
    pure [(root ++ door, slashed (root ++ room)), (root ++ room ++ [name], BC.intercalate "/" (climb ++ below))]
  pure (Map.fromList (concat deep ++ anywhere))
  where
    place = QC.frequency [(5, (root ++) <$> genNames 1 4), (1, genNames 1 2)]
    target = BC.intercalate "/" <$> QC.oneof [steps, ("" :) <$> steps, (("" : root) ++) <$> steps]
    steps = QC.choose (1, 5) >>= (`QC.vectorOf` QC.frequency [(3, genName), (2, pure ".."), (1, pure ".")])

-- | Links in the tree that lead to places in it, by relative paths.
genInnerLinks :: QC.Gen Links
genInnerLinks = Map.fromList <$> QC.listOf link
  where
    link = do
      place <- genNames 1 3
      ups <- QC.choose (0, length place - 1)
      to <- genNames 1 3
      pure (root ++ place, BC.intercalate "/" (replicate ups ".." ++ to))

genTreePath :: QC.Gen TreePath
genTreePath = treeAt <$> genNames 0 4

-- | A path of the tree by its names.
treeAt :: [ByteString] -> TreePath
treeAt = pathUnder PosixPaths . TE.decodeUtf8 . BC.intercalate "/"

pathUnder :: PathRules -> Text -> TreePath
pathUnder rules = fromRight treeRoot . treeDirectory rules

-- | Text of the pieces paths and drives are written with.
genWritten :: QC.Gen Text
genWritten = T.concat <$> QC.listOf (QC.elements ["a", "b", "..", ".", "/", "\\", ":", "C:", " ", "\0", "nul", "/../"])

-- | Link targets as Windows reports them, among them the kinds that name
-- places no path value does.
genWindowsTarget :: QC.Gen ByteString
genWindowsTarget = BC.concat <$> ((:) <$> QC.elements ["", "\\", "/", "C:\\", "C:", "\\\\host\\", "UNC\\", "Volume{0}\\", "\\\\?\\", "\\C:\\"] <*> QC.listOf (QC.elements ["a", "b", "..", "nul", "\\", "/", ":", " ", "\255"]))

testTreePaths :: IO [Bool]
testTreePaths = do
  putStrLn "eval/tree-path"
  contained <- quickCheckPassesOver 2000 $ QC.forAll ((,) <$> genLinks <*> genTreePath) $ \(links, path) ->
    case fst (walked PosixPaths FollowLinks links path) of
      LeadsTo found ->
        let throughLinks = not (null (snd (hostReads links path)))
         in QC.classify throughLinks "through links"
              $ QC.counterexample (show (found, hostReads links found, imported links found))
              $ hostReads links found == (Just (located found), []) && imported links found == Just (located found)
      _ -> QC.classify True "refused" (QC.property True)
  asked <- quickCheckPassesOver 2000 $ QC.forAll ((,) <$> genLinks <*> genTreePath) $ \(links, path) ->
    let paths = map located (snd (walked PosixPaths FollowLinks links path) ++ snd (named PosixPaths links path))
        -- In the tree, with no link among the directories above.
        insideAndReached there = root `isPrefixOf` there && ".." `notElem` there && not (any (`Map.member` links) [above | above <- inits there, root `isPrefixOf` above, above /= there])
     in QC.counterexample (show paths) $
          all insideAndReached paths
  followed <- quickCheckPassesOver 2000 $ QC.forAll ((,) <$> genInnerLinks <*> genTreePath) $ \(links, path) ->
    let end = fst (hostReads links path)
     in QC.classify (isJust end) "inside" $
          fst (walked PosixPaths FollowLinks links path) == maybe EndlessLinks (LeadsTo . treeAt . drop (length root)) end
  called <- quickCheckPassesOver 2000 $ QC.forAll ((,) <$> genInnerLinks <*> genTreePath) $ \(links, path) ->
    -- A name that climbs out stops at the root of the tree alone.
    let there = imported links path
        inside = maybe True (root `isPrefixOf`) there
     in QC.classify (inside && there /= Just (located path)) "by another name"
          $ QC.counterexample (show there)
          $ not inside || fst (named PosixPaths links path) == maybe EndlessLinks (LeadsTo . treeAt . drop (length root)) there
  oneName <- quickCheckPassesOver 2000 $ QC.forAll genWritten $ \text ->
    let namesOf = either (const []) treePathNames
     in all windowsName (namesOf (treeDirectory WindowsPaths text) ++ namesOf (treePathFrom WindowsPaths treeRoot text))
  windowsLinks <- quickCheckPassesOver 2000 $ QC.forAll ((,) <$> genTreePath <*> (Map.fromList <$> QC.listOf ((,) . (root ++) <$> genNames 1 3 <*> genWindowsTarget))) $ \(path, links) ->
    let (outcome, paths) = walked WindowsPaths FollowLinks links path
        found = case outcome of
          LeadsTo end -> [end]
          _ -> []
     in QC.classify (not (null found)) "found"
          $ QC.counterexample (show (outcome, paths))
          $ all (all windowsName . treePathNames) (found ++ paths)
  let from rules directory path = either (const Nothing) (Just . treePathText) (treeDirectory rules directory >>= \start -> treePathFrom rules start path)
      directoryOf rules = either (const Nothing) (Just . treePathText) . treeDirectory rules
      over rules links = fst . walked rules FollowLinks (linksAt links) . posix
      namedOver links = fst . named PosixPaths (linksAt links) . posix
      linksAt links = Map.fromList [(root ++ bytesComponents place, target) | (place, target) <- links]
      posix = pathUnder PosixPaths
  sequence
    [ runTestM "a path a walk ends at is read there, by a file system and by an import, whatever links there are" (pure contained),
      runTestM "a walk asks about no path outside the tree, nor about one below a link" (pure asked),
      runTestM "links that lead to places in a tree lead a walk there" (pure followed),
      runTestM "an import calls a file of a tree as any import does, where that is in the tree" (pure called),
      runTestM "on Windows no name of a path is a drive, a stream, a device or more than one name" (pure oneName),
      runTestM "on Windows no link leads a walk to such a name" (pure windowsLinks),
      runTest "the directory a reference gives stops at the root of its tree" $
        assertEqual "directories" [Just "sub", Just "sub", Just "", Just "a/c", Just ""] (map (directoryOf PosixPaths) ["../sub", "../../../x/../sub", "..", "./a//b/../c/", ""]),
      runTest "a relative path starts at its flake's directory, and one that leaves the tree is none" $
        assertEqual "paths" [Just "up", Just "", Just "a/sub", Nothing, Nothing] [from PosixPaths "a" "../up", from PosixPaths "a/b" "../..", from PosixPaths "a" "./sub", from PosixPaths "a" "../../up", from PosixPaths "" ".."],
      runTest "a path value is in a tree from its root down" $
        let tree = SourceTree "/store/tree" "<tree>"
         in assertEqual "paths" [Right (posix "a/b"), Right treeRoot, Left ClimbsOut, Left ClimbsOut] (map (treePathOf PosixPaths tree) ["/store/tree/a/b", "/store/tree", "/store/tree-2/a", "/store"])
              `andThen` assertEqual "shown" "<tree>/a\\u001b" (shownTreePath tree (posix "a\ESC")),
      runTest "a name that Windows reads as a path, or gives no file, is refused there alone" $
        assertEqual "windows" (replicate 6 Nothing) (map (directoryOf WindowsPaths) names)
          `andThen` assertEqual "posix" (map Just names) (map (directoryOf PosixPaths) names),
      runTest "a link leads from the root of the tree as from that of a file system" $
        assertEqual
          "walks"
          (map (LeadsTo . posix) ["etc/passwd", "x", "b", "x/flake.nix", "b/c", "c", "c"])
          [ over PosixPaths [("a", "/etc/passwd")] "a",
            over PosixPaths [("a", "../x")] "a",
            over PosixPaths [("a", "/store/tree/../b")] "a",
            over PosixPaths [("door", "/x")] "door/flake.nix",
            over PosixPaths [("a", "/store/tree/b/c")] "a",
            over PosixPaths [("a/link", "../b"), ("b", "c")] "a/link",
            over PosixPaths [("door", "a/b"), ("a/b/link", "../../c")] "door/link"
          ],
      runTest "an import calls a file by the links at its path, and by those to its directory only as they are named" $
        assertEqual
          "names"
          (map (LeadsTo . posix) ["current/flake.nix", "x", "x/flake.nix", "b", "b"] ++ [EndlessLinks, LeadsNowhere])
          [ namedOver [("flake.nix", "current/flake.nix"), ("current", "versions/3")] "flake.nix",
            namedOver [("door", "a/b"), ("a/b/link", "../x")] "door/link",
            namedOver [("flake.nix", "/x/flake.nix"), ("x", "/y")] "flake.nix",
            namedOver [("a", "../../b")] "a",
            namedOver [("a", "/store/tree/b")] "a",
            namedOver [("a", "b"), ("b", "a")] "a",
            namedOver [("a", "b\255")] "a"
          ],
      runTest "a link of Windows to a volume, a share or a device leads nowhere, and one to a drive from the root" $
        assertEqual
          "walks"
          [LeadsNowhere, LeadsNowhere, LeadsNowhere, LeadsNowhere, LeadsNowhere, LeadsTo (posix "x"), LeadsTo (posix "x"), LeadsTo (posix "b/c"), LeadsTo (posix "b")]
          (map (\target -> over WindowsPaths [("a", target)] "a") ["Volume{0b1b2c3d-0000-0000-0000-100000000000}\\", "\\\\host\\share", "\\D:\\x", "D:x", "sub\\nul", "D:\\x", "..\\..\\x", ".\\b\\c", "C:\\store\\tree\\b"]),
      runTest "a link whose target is no text leads nowhere" $
        assertEqual "walk" LeadsNowhere (over PosixPaths [("a", "b\255")] "a"),
      runTest "a walk that follows no link ends at the first, and a tree that is a link is none" $
        assertEqual
          "walks"
          [MeetsLink (posix "a"), MeetsLink (posix "a/b"), LeadsTo (posix "a/b"), MeetsLink treeRoot]
          [fst (walked PosixPaths StopAtLinks (Map.fromList links) (posix "a/b")) | links <- [[(root ++ ["a"], "c")], [(root ++ ["a", "b"], "c")], [], [(root, "/x")]]],
      runTest "links that lead to each other end the walk" $
        assertEqual "walk" EndlessLinks (over PosixPaths [("a", "b"), ("b", "a")] "a")
    ]
  where
    names = ["a\\b", "C:", "a:stream", "nul", "x.", "x "]
    windowsName name = name `notElem` ["", ".", "..", "nul"] && not (isDriveBytes (TE.encodeUtf8 name)) && not (T.any (`elem` ("/\\:\0" :: String)) name)

-- | A tree on disk: its files, and its links, some of which lead to files
-- outside by every way there is.
data OnDisk = OnDisk
  { odFiles :: ![[FilePath]],
    odLinks :: ![([FilePath], FilePath)]
  }
  deriving (Show)

-- | Given the path of a directory outside, whose files say so.
genOnDisk :: FilePath -> QC.Gen OnDisk
genOnDisk outside = OnDisk <$> QC.listOf1 (names 1 4) <*> QC.listOf1 ((,) <$> names 1 4 <*> target)
  where
    names least most = QC.choose (least, most) >>= (`QC.vectorOf` name)
    name = QC.frequency [(2, pure "default.nix"), (3, QC.elements ["a", "b", "c"])]
    -- The way down from a root is without the drive, which is no name there.
    target = QC.oneof [(++) <$> climb <*> (dropDrive <$> out), out, (++) <$> climb <*> (intercalate "/" <$> names 1 3)]
    out = (outside ++) <$> QC.elements ["", "/a", "/default.nix", "/b/default.nix"]
    climb = concat . (`replicate` "../") <$> QC.choose (0, 9)

-- | Files of trees on disk, found and then imported.
testTreeFilesIO :: IO [Bool]
testTreeFilesIO = do
  putStrLn "eval/tree-files"
  canLink <- symlinksAvailable
  if not canLink
    then [] <$ putStrLn "  skipped: this account cannot create symlinks"
    else do
      tmpBase <- getTemporaryDirectory
      let base = tmpBase </> "nova-nix-test-tree-files"
          store = StoreDir (base </> "store")
          outside = base </> "outside"
          name = replicate 32 'a' ++ "-source"
          tree = (\path -> SourceTree path path) ("/nix/store/" <> T.pack name)
          write file contents = createDirectoryIfMissing True (takeDirectory file) >> BC.writeFile file contents
          quietly action = void (try action :: IO (Either IOException ()))
      result <- quickCheckPassesOver 300 $ QC.forAll ((,) <$> genOnDisk (T.unpack (canonPathValue (T.pack outside))) <*> genNames 1 3) $ \(made, path) -> QC.ioProperty $ do
        forceRemoveIfExists base
        for_ ["a", "default.nix", "b/default.nix", "c/a/default.nix"] $ \file -> write (outside </> file) "\"outside\""
        let place = foldl (</>) (unStoreDir store </> name)
        createDirectoryIfMissing True (place [])
        for_ (odLinks made) $ \(link, to) -> quietly (createDirectoryIfMissing True (takeDirectory (place link)) >> createFileLink to (place link))
        for_ (odFiles made) $ \file -> quietly (write (place file) "\"inside\"")
        st <- newEvalStateWith testLogger unrestrictedPolicy [] (testSessionStore store) store base
        found <- runEvalIO st (treeImport tree (treeAt path))
        imports <- either (pure . Left) (runEvalIO st . importFound . foundFile tree) found
        pure . QC.classify (either (const False) (const True) imports) "read" . QC.counterexample (show (fmap (foundFile tree) found, either id (T.pack . show) imports)) $ case imports of
          Right (VStr said _) -> said == "inside"
          Right _ -> False
          Left _ -> True
      forceRemoveIfExists base
      let place = foldl (</>) (unStoreDir store </> name)
      write (place ["common.nix"]) "\"the tree's\""
      write (place ["versions", "common.nix"]) "\"the versions'\""
      write (place ["versions", "3", "file.nix"]) "import ../common.nix + toString ./."
      createDirectoryLink ("versions" </> "3") (place ["current"])
      createFileLink ("current" </> "file.nix") (place ["file.nix"])
      createDirectoryIfMissing True (place ["directory"])
      createFileLink (".." </> "versions" </> "3" </> "file.nix") (place ["directory", "default.nix"])
      let imports path = do
            st <- newEvalStateWith testLogger unrestrictedPolicy [] (testSessionStore store) store base
            found <- runEvalIO st (treeImport tree (treeAt path) >>= importFound . foundFile tree)
            other <- runEvalIO st (importFile (treePathValue tree (treeAt path)))
            pure (map (either (const Nothing) spoken) [found, other])
          spoken = \case
            VStr text _ -> Just text
            _ -> Nothing
          -- What the import of a file that was found says, and any other's.
          starting directory = \case
            [Just text, other] | Just text == other, Just at <- BC.stripPrefix "the tree's" text, ("-source/" <> directory) `BC.isSuffixOf` at -> Pass
            said -> Fail (T.pack (show said))
      linked <- imports ["file.nix"]
      inDirectory <- imports ["directory"]
      forceRemoveIfExists base
      sequence
        [ runTestM "an import of a file found in a tree reads a file of the tree, whatever its links and directories" (pure result),
          runTest "a file of a tree starts its relative paths at the directory an import calls it in" $
            starting "current" linked `andThen` starting "directory" inDirectory
        ]
