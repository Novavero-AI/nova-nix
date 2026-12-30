{-# LANGUAGE TupleSections #-}

-- | Tests of a flake named as a command names one: its reference read
-- against a directory on a file system held in memory.
module Test.FlakeTarget
  ( testFlakeDirectories,
  )
where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (intToDigit)
import Data.Functor.Identity (Identity (..))
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Nix.Eval.Policy (PathRules (..))
import Nix.ExperimentalFeature (noFeatures, parseFeatures)
import Nix.Fetch.Input (InputContext (..), TreeRequirement (..))
import Nix.Fetch.Url (bytesToTextLossy, runChecked)
import Nix.Flake.Directory (FlakeSearch (..), LookAt, PathKind (..), PathLook (..), PathNode (..), Remark (..), parseFlakeRefIn)
import Nix.Flake.Ref (FlakeRef, flakeRefToString, parseFlakeRef)
import Test.Harness (andThen, assertEqual, quickly, runTest)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- References against a directory
-- ---------------------------------------------------------------------------

-- | A file system: what a look at each path that has an answer comes to.
type Files = Map ByteString PathLook

-- | A look at a file system in memory, where a path without an answer is
-- absent.
lookIn :: Files -> LookAt Identity
lookIn files path = Identity (Map.findWithDefault (PathAbsent noSuchFile) path files)

noSuchFile :: Text
noSuchFile = "No such file or directory"

-- | Directories, files and links, all on one device.
directories, plainFiles :: [ByteString] -> Files
directories paths = Map.fromList [(path, there 1 DirectoryPath) | path <- paths]
plainFiles paths = Map.fromList [(path, there 1 OtherPath) | path <- paths]

links :: [(ByteString, ByteString)] -> Files
links = Map.fromList . map (fmap (there 1 . LinkPath))

there :: Integer -> PathKind -> PathLook
there device kind = PathThere (PathNode kind device)

-- | A home with a flake at the top of a Git work tree and another below
-- it, a flake outside any repository, and links to the first.
home :: Files
home =
  Map.unions
    [ directories ["/", "/h", "/h/proj", "/h/proj/.git", "/h/proj/docs", "/h/proj/nested", "/h/proj/nested/lib", "/h/proj/nested/lib/src", "/h/plain", "/h/plain/deep", "/h/plain/deep/er"],
      plainFiles ["/h/proj/flake.nix", "/h/proj/nested/lib/flake.nix", "/h/plain/flake.nix", "/h/plain/notes"],
      links [("/h/link", "proj/docs"), ("/h/absolute", "/h/plain"), ("/h/around", "around"), ("/h/file.nix", "plain/flake.nix")]
    ]

flakesOn :: PathRules -> InputContext
flakesOn = InputContext (parseFeatures "flakes")

-- | A reference read against a directory on a file system: its string and
-- its fragment, and what was remarked.
readWith :: InputContext -> Files -> FlakeSearch -> ByteString -> ByteString -> (Either Text (ByteString, ByteString), [Remark])
readWith ctx files search directory ref = first (>>= shown) (runIdentity (parseFlakeRefIn ctx (lookIn files) search directory ref))
  where
    shown (flakeRef, fragment) = (,fragment) <$> fst (runChecked (flakeRefToString ctx flakeRef))

-- | A command's reference, read under POSIX paths.
readIn :: Files -> ByteString -> ByteString -> (Either Text (ByteString, ByteString), [Remark])
readIn files = readWith (flakesOn PosixPaths) files SearchUp

-- | The strings references read as against a directory, or their refusals,
-- the remarks left out.
stringsIn :: Files -> ByteString -> [ByteString] -> [Either Text ByteString]
stringsIn files directory = map (fmap fst . fst . readIn files directory)

testFlakeDirectories :: IO [Bool]
testFlakeDirectories = do
  putStrLn "flake-target/directories"
  model <- quickly (QC.forAll genChain chainReadsAsModel)
  readsBack <- quickly (QC.forAll genChain chainReadsBack)
  sequence
    [ runTest "a path is read from the directory, in its work tree" $
        assertEqual
          "read"
          (replicate 6 (Right ("git+file:///h/proj", ""), []))
          (map (readIn home "/h/proj") [".", "", "./.", "../proj", "/h/proj", "docs/.."]),
      runTest "a fragment alone names an attribute of the directory's flake" $
        assertEqual
          "read"
          [(Right ("git+file:///h/proj", "hello"), []), (Right ("git+file:///h/proj", "a\"b.c\""), []), (Right ("git+file:///h/proj?ref=main", "x"), [])]
          (map (readIn home "/h/proj") ["#hello", ".#a\"b.c\"", "?ref=main#x"]),
      runTest "a flake below the top of a work tree is a subdirectory of it" $
        assertEqual "strings" [Right "git+file:///h/proj?dir=nested/lib", Right "git+file:///h/proj?dir=nested/lib"] (stringsIn home "/h/proj" ["./nested/lib", "./nested/lib/"]),
      runTest "a flake in no work tree is a path" $
        assertEqual "strings" [Right "path:/h/plain", Right "path:/h/plain?dir=sub"] (stringsIn home "/h" ["./plain", "./plain?dir=sub"]),
      runTest "a directory with no flake.nix leads to the one above it that has one, and says so" $
        assertEqual
          "read"
          [(Right ("path:/h/plain", "x"), [searching "/h/plain/deep/er"]), (Right ("git+file:///h/proj?dir=nested/lib", ""), [searching "/h/proj/nested/lib/src"])]
          [readIn home "/h/plain/deep/er" "#x", readIn home "/h/proj" "./nested/lib/src"],
      runTest "the search does not leave the work tree" $
        assertEqual
          "read"
          ( Left "path \"/h/plain/deep\" is not part of a flake (neither it nor its parent directories contain a 'flake.nix' file)",
            [searching "/h/plain/deep/er"]
          )
          (readIn (home <> directories ["/h/plain/deep/.hg"]) "/h/plain/deep/er" "."),
      runTest "the search ends at a mount point, unless the directory past it is the flake's" $
        assertEqual
          "stopped"
          (Left "unable to find a flake before encountering filesystem boundary at \"/h\"")
          (fst (readIn (mounted <> home) "/h/mnt/deep" "."))
          `andThen` assertEqual "found" (Right "path:/h") (fst <$> fst (readIn (mounted <> home <> plainFiles ["/h/flake.nix"]) "/h/mnt/deep" ".")),
      runTest "no flake up to the root is refused" $
        assertEqual
          "refused"
          (replicate 2 (Left "could not find a flake.nix file"))
          (stringsIn home "/" [".", "./h"]),
      runTest "the root's own flake is found from the root alone" $
        assertEqual
          "strings"
          [Right "path:/", Left "could not find a flake.nix file"]
          (stringsIn (home <> plainFiles ["/flake.nix"]) "/" [".", "./h"]),
      runTest "a flake.nix stands for its directory, with a warning" $
        assertEqual
          "read"
          ( Right ("path:/h/plain", "x"),
            [RemarkWarning "Path \"/h/plain/flake.nix\" should point at the directory containing the 'flake.nix' file, not the file itself. Pretending that you meant \"/h/plain\""]
          )
          (readIn home "/h" "./file.nix#x"),
      runTest "a path that is no directory, or is not there, is refused" $
        assertEqual
          "refused"
          [ Left "path \"/h/plain/notes\" is not a flake (because it's not a directory)",
            Left "getting status of \"/h/none\": No such file or directory",
            Left "getting status of \"/h/plain/notes/x\": Not a directory",
            Left "getting status of \"/h/secret\": Permission denied"
          ]
          (stringsIn (refusing <> home) "/h" ["./plain/notes", "./none", "./plain/notes/x", "./secret/x"]),
      runTest "a flake.nix or a repository that cannot be looked at is refused, and not passed over" $
        assertEqual "flake.nix" [Left "getting status of \"/h/plain/flake.nix\": Permission denied"] (stringsIn (unread "/h/plain/flake.nix" <> home) "/h" ["./plain"])
          `andThen` assertEqual "repository" [Left "getting status of \"/h/plain/.git\": Permission denied"] (stringsIn (unread "/h/plain/.git" <> home) "/h" ["./plain"]),
      runTest "a percent sign in a path is part of its name" $
        assertEqual "strings" [Right "path:/h/x%2541", Right "path:/h/xA"] (stringsIn (directories ["/h/x%41"] <> plainFiles ["/h/x%41/flake.nix"] <> home) "/h" ["./x%41", "path:./x%41"]),
      runTest "a link at the store directory or above it is followed as any other" $
        assertEqual
          "strings"
          (replicate 2 (Right "path:/data/nix/store/p"))
          (stringsIn storeElsewhere "/" ["/nix/store/p", "/run/p"])
          `andThen` assertEqual "on Windows, on the link's drive" [Right "path:/C:/nix/store/p"] (windowsStrings (windowsStore <> windowsFiles) ["..\\store"]),
      runTest "symlinks are followed before a parent is taken" $
        assertEqual
          "strings"
          [Right "git+file:///h/proj", Right "git+file:///h/proj", Right "path:/h/plain", Left "infinite symlink recursion in path '/h/./around'"]
          (stringsIn home "/h" ["./link", "./link/..", "./absolute", "./around"]),
      runTest "a work tree of its own and a shallow clone are Git's, and a shallow one says so over the query" $
        assertEqual "linked" [Right "git+file:///h/plain"] (stringsIn (plainFiles ["/h/plain/.git"] <> home) "/h" ["./plain"])
          `andThen` assertEqual "shallow" [Right "git+file:///h/proj?shallow=1", Right "git+file:///h/proj?shallow=1"] (stringsIn (plainFiles ["/h/proj/.git/shallow"] <> home) "/h" ["./proj", "./proj?shallow=0"]),
      runTest "a Mercurial work tree is one where there is no Git's" $
        assertEqual "strings" [Right "hg+file:///h/plain", Right "git+file:///h/proj"] (stringsIn (directories ["/h/plain/.hg", "/h/proj/.hg"] <> home) "/h" ["./plain", "./proj"]),
      runTest "a dir parameter is refused beside a subdirectory, and kept at the top" $
        assertEqual
          "strings"
          [ Left "flake URL './nested/lib?dir=x#y' has an inconsistent 'dir' parameter",
            Left "flake URL './nested/lib?dir=' has an inconsistent 'dir' parameter",
            Right "git+file:///h/proj?dir=x"
          ]
          (stringsIn home "/h/proj" ["./nested/lib?dir=x#y", "./nested/lib?dir=", ".?dir=x"]),
      runTest "a relative path in a path or a Git file URL is made absolute, and nothing is looked at" $
        assertEqual
          "strings"
          [Right "path:/h/sub", Right "path:/other", Right "git+file:/h/proj?ref=main", Right "path:/h/link", Right "path:/abs"]
          (stringsIn Map.empty "/h" ["path:./sub", "path:../../other/.", "git+file:proj?ref=main", "path:link", "path:/abs"]),
      runTest "a flake ID and any other URL read as they do with no directory, a directory of that name or not" $
        assertEqual
          "strings"
          [Right "flake:plain", Right "flake:plain/deep", Right "github:o/r", Right "git+https://example.org/r"]
          (stringsIn home "/h" ["plain", "plain/deep#x", "github:o/r#x", "git+https://example.org/r"]),
      runTest "a path that is no flake's is taken as it is where none is sought" $
        assertEqual
          "read"
          [(Right ("path:/h/plain/deep", ""), []), (Right ("git+file:///h/proj?dir=docs", ""), []), (Left "path \"/h/plain/notes\" is not a flake (because it's not a directory)", [])]
          (map (readWith (flakesOn PosixPaths) home TakeAsGiven "/h") ["./plain/deep", "./link", "./plain/notes"]),
      runTest "a path outside a repository needs the flakes feature, once it is found" $
        assertEqual
          "read"
          [Left "experimental Nix feature 'flakes' is disabled; add '--extra-experimental-features flakes' to enable it", Left "path \"/h/plain/notes\" is not a flake (because it's not a directory)"]
          (map (fmap fst . fst . readWith (InputContext noFeatures PosixPaths) home SearchUp "/h") ["./plain", "./plain/notes"]),
      runTest "what a reading remarks comes before what refuses it, in order" $
        assertEqual
          "read"
          ( Left "could not find a flake.nix file",
            [RemarkWarning "dubious URI query 'x' is missing equal sign '=', ignoring", searching "/h"]
          )
          (readIn home "/h" ".?x"),
      runTest "Windows paths are read from the directory's drive" $
        assertEqual
          "strings"
          (Right <$> ["path:/C:/w/plain", "path:/C:/w/plain", "path:/C:/w/plain", "git+file:///C:/w/proj?dir=sub"])
          (windowsStrings windowsFiles ["..\\plain", "\\w\\plain", "C:\\w\\plain", ".\\sub"])
          `andThen` assertEqual
            "no further than the drive"
            [Right "path:/C:/", Left "could not find a flake.nix file"]
            (windowsStrings (windowsFiles <> plainFiles ["C:/flake.nix"]) ["C:\\", "..\\..\\w"]),
      runTest "a reference that starts with a drive is a path on Windows, however it is written" $
        assertEqual
          "read"
          [Right ("path:/C:/w/plain" <> query, fragment) | _ <- plainSpellings, (_, query, fragment) <- endings]
          [fst (windowsRead windowsFiles (spelled <> ending)) | spelled <- plainSpellings, (ending, _, _) <- endings]
          `andThen` assertEqual
            "in a work tree"
            [Right ("git+file:///C:/w/proj?dir=sub", ""), Right ("git+file:///C:/w/proj?dir=sub", "x"), Right ("git+file:///C:/w/proj", "x"), Left "flake URL 'C:sub?dir=d#x' has an inconsistent 'dir' parameter"]
            (map (fst . windowsRead (windowsFiles <> plainFiles ["C:/w/proj/flake.nix"])) ["C:sub", "C:sub#x", "C:#x", "C:sub?dir=d#x"])
          `andThen` assertEqual
            "with no directory to read it from"
            [Right "path:/C:/w/plain?dir=d", Right "path:/C:/w/plain", Left "flake reference 'C:sub' is not an absolute path"]
            [fst (runChecked (parseFlakeRef (flakesOn WindowsPaths) RequireTree ref >>= flakeRefToString (flakesOn WindowsPaths))) | ref <- ["C:/w/plain?dir=d", "C:\\w\\plain", "C:sub"]],
      runTest "a letter and a colon start a URL on POSIX" $
        assertEqual "strings" [Left "input 'C:/w/plain' is unsupported"] (stringsIn home "/h" ["C:/w/plain#x"]),
      runTest "a network share is refused on Windows, as a path, in a URL and as the directory" $
        assertEqual
          "read"
          [Left ("\"" <> bytesToTextLossy path <> "\" names a network share or a device, and a flake's path must be on a drive") | (_, path) <- shares]
          (map (fmap fst . fst . windowsRead shareOnDrive . fst) shares)
          `andThen` assertEqual
            "from the directory"
            (replicate 4 (Left "\"\\\\wsl$\\Ubuntu\\home\\me\\proj\" names a network share or a device, and a flake's path must be on a drive") ++ [Right "path:/C:/w/plain", Right "github:o/r"])
            (map (fmap fst . fst . readWith (flakesOn WindowsPaths) windowsFiles SearchUp "\\\\wsl$\\Ubuntu\\home\\me\\proj") [".", "#x", "\\w\\plain", "path:./sub", "C:\\w\\plain", "github:o/r"])
          `andThen` assertEqual "no share on POSIX" [Right "path:/h/plain"] (stringsIn home "/" ["//h/plain"]),
      runTest "a Windows path relative to a drive is read where that is the directory's, and refused where it is not" $
        assertEqual
          "strings"
          [ Right "git+file:///C:/w/proj?dir=sub",
            Right "path:/C:/w/plain",
            Left "path \"D:sub\\x\" is relative to drive D:, which \"C:\\w\\proj\" is not on"
          ]
          (windowsStrings windowsFiles ["C:.\\sub", "c:..\\plain", "D:sub\\x"]),
      runTest "a relative path in a URL is read under Windows' rules too, and nothing is looked at" $
        assertEqual
          "strings"
          [ Right "path:/C:/w/proj/sub",
            Right "path:/C:/other",
            Right "path:/C:/w/proj/sub",
            Right "path:/D:/x",
            Right "git+file:/C:/w/plain",
            Left "path \"D:sub\" is relative to drive D:, which \"C:\\w\\proj\" is not on"
          ]
          (windowsStrings Map.empty ["path:./sub", "path:/other", "path:C:sub", "path:/D:/x", "git+file:../plain", "path:D:sub"]),
      runTest "the flake is the nearest above the path, in the nearest work tree" model,
      runTest "a reference that was read against a directory reads back without one" readsBack
    ]
  where
    searching path = RemarkNotice ("path \"" <> path <> "\" does not contain a 'flake.nix', searching up")
    mounted = Map.fromList [("/h/mnt", there 2 DirectoryPath), ("/h/mnt/deep", there 2 DirectoryPath)]
    refusing = Map.fromList [("/h/plain/notes/x", PathAbsent "Not a directory"), ("/h/secret", PathUnread "Permission denied")]
    unread path = Map.singleton path (PathUnread "Permission denied")
    storeElsewhere =
      directories ["/", "/data", "/data/nix", "/data/nix/store", "/data/nix/store/p", "/run"]
        <> plainFiles ["/data/nix/store/p/flake.nix"]
        <> links [("/nix", "/data/nix"), ("/run/p", "/nix/store/p")]
    windowsStore =
      directories ["C:/nix", "C:/nix/store", "C:/nix/store/p"]
        <> plainFiles ["C:/nix/store/p/flake.nix"]
        <> links [("C:/w/store", "\\nix\\store\\p")]
    windowsStrings files = map (fmap fst . fst . windowsRead files)
    windowsRead files = readWith (flakesOn WindowsPaths) files SearchUp "C:\\w\\proj"
    plainSpellings = ["C:/w/plain", "C:\\w\\plain", "C:../plain", "c:..\\plain"]
    -- What a reference ends with, and what its string and its fragment have
    -- of that.
    endings = [("", "", ""), ("#x", "", "x"), ("?dir=d", "?dir=d", ""), ("?dir=d#x", "?dir=d", "x")]
    -- Each reference to a share or a device, and what is refused of it.
    shares =
      [ ("\\\\server\\share\\proj#x", "\\\\server\\share\\proj#x"),
        ("//server/share/proj", "//server/share/proj"),
        ("\\\\?\\C:\\w\\plain", "\\\\?\\C:\\w\\plain"),
        ("path:////server/share/proj", "//server/share/proj"),
        ("git+file:////server/share/proj#x", "//server/share/proj")
      ]
    shareOnDrive = directories ["C:/", "C:/server", "C:/server/share", "C:/server/share/proj"] <> plainFiles ["C:/server/share/proj/flake.nix"]
    windowsFiles =
      directories ["C:/", "C:/w", "C:/w/plain", "C:/w/proj", "C:/w/proj/.git", "C:/w/proj/sub"]
        <> plainFiles ["C:/w/plain/flake.nix", "C:/w/proj/sub/flake.nix"]

-- | A chain of directories, each in the one before it: its name, and
-- whether it holds a flake and is the top of a work tree.
data Level = Level
  { levelName :: !ByteString,
    levelFlake :: !Bool,
    levelRepository :: !Bool
  }
  deriving (Eq, Show)

genChain :: QC.Gen [Level]
genChain = QC.resize 6 (QC.listOf (Level <$> genName <*> QC.arbitrary <*> QC.frequency [(3, pure False), (1, pure True)]))
  where
    genName = QC.elements ["a", "b c", "x%41", "q?", "h#", "\195\188", "e&=+", "f:@", "\255"]

-- | The names from the root down to each directory of a chain, the last
-- first, with the directory's level.
chainUp :: [Level] -> [([ByteString], Level)]
chainUp levels = reverse (zip (drop 1 (scanl (\above level -> above ++ [levelName level]) [] levels)) levels)

chainFiles :: [Level] -> Files
chainFiles levels = directories ("/" : [pathOf names | (names, _) <- up]) <> plainFiles (concatMap held up)
  where
    up = chainUp levels
    held (names, level) = [pathOf (names ++ ["flake.nix"]) | levelFlake level] ++ [pathOf (names ++ [".git"]) | levelRepository level]

pathOf :: [ByteString] -> ByteString
pathOf names = "/" <> BS.intercalate "/" names

-- | The bottom of a chain read as a command reads @.@ there.
readChain :: [Level] -> Either Text (FlakeRef, ByteString)
readChain levels = fst (runIdentity (parseFlakeRefIn (flakesOn PosixPaths) (lookIn (chainFiles levels)) SearchUp (maybe "/" (pathOf . fst) (listToMaybe (chainUp levels))) "."))

-- | The nearest directory with a flake is found where no work tree has its
-- top below it, and is read as the subdirectory it is of the nearest work
-- tree, or as a path.
chainReadsAsModel :: [Level] -> Bool
chainReadsAsModel levels = either (const Nothing) Just (readChain levels) == expected
  where
    up = chainUp levels
    expected = case break (levelFlake . snd) up of
      (below, (flake, level) : above)
        | not (any (levelRepository . snd) below) -> do
            let top = fst <$> find (levelRepository . snd) ((flake, level) : above)
                attrs = maybe ("path", pathOf flake, []) (\names -> ("git+file", pathOf names, drop (length names) flake)) top
            either (const Nothing) (\ref -> Just (ref, "")) (referenceTo attrs)
      _ -> Nothing
    referenceTo (scheme, path, subdir) =
      fst (runChecked (parseFlakeRef (flakesOn PosixPaths) RequireTree (scheme <> "://" <> escaped path <> (if null subdir then "" else "?dir=" <> escaped (BS.intercalate "/" subdir)))))

-- | A path with every byte that is no letter and no slash escaped.
escaped :: ByteString -> ByteString
escaped = BC.concatMap (\c -> if c == '/' || c `elem` ['a' .. 'z'] then BC.singleton c else BC.pack ('%' : hexByte (fromEnum c)))
  where
    hexByte n = map intToDigit [n `div` 16, n `mod` 16]

chainReadsBack :: [Level] -> Bool
chainReadsBack levels = case readChain levels of
  Left _ -> True
  Right (flakeRef, _) -> fst (runChecked (flakeRefToString ctx flakeRef >>= parseFlakeRef ctx RequireTree)) == Right flakeRef
  where
    ctx = flakesOn PosixPaths
