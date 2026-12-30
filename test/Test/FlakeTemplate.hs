-- | Templates: what is written where, held to what upstream says as it copies
-- the same one, and that nothing is ever written outside the directory a
-- template is for.
module Test.FlakeTemplate
  ( testFlakeTemplates,
    testTemplateSafety,
  )
where

import Control.Monad.State.Strict (State, get, modify', runState)
import Control.Monad.Writer.Strict (Writer, runWriter, tell)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (toUpper)
import Data.Either (isRight)
import Data.Functor.Identity (Identity (..))
import Data.List (isPrefixOf, isSubsequenceOf, unsnoc)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Flake.Template (Action (..), Found (..), Looking (..), Step (..), Template, Writing (..), carryOut, checkTemplate, conflictRefusal, planTemplate, stepLine, welcomeLines, writtenPaths)
import Nix.HostPath (hostPathBytes, hostPathFromBytes, hostPathText)
import Nix.Logger (Level (..))
import Nix.Store (CaseSensitivity (..))
import Nix.Store.EntryName (NameRules (..), hostNameRules)
import Nix.Store.Symlink (LinkKind (..))
import NovaCache.NAR (NarEntry (..))
import qualified System.FilePath.Posix as Posix
import qualified System.FilePath.Windows as Windows
import System.OsPath (OsPath, (</>))
import Test.Harness (TestResult (..), andThen, assertEqual, quickCheckPasses, runTest, runTestM)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- A disk
-- ---------------------------------------------------------------------------

-- | A disk that is nowhere but here: each node by the names that lead to it
-- from the root, which are the names as the disk tells them apart.
type Disk = Map [ByteString] Thing

data Thing = Dir | Plain !ByteString | LinkTo !ByteString
  deriving (Eq, Show)

-- | How a host reads paths, and its disk names.
data Host = Host !NameRules !CaseSensitivity
  deriving (Show)

-- | A name as a disk tells it from others.  One that takes no notice of case
-- takes more names for one than any check here knows, sharp s in its two
-- cases for one, as APFS does.
--
-- A volume of macOS's older file system passes over a character that joins
-- two others, and Windows knows a repository by its short name too.
diskName :: Host -> ByteString -> ByteString
diskName (Host rules sensitivity) name = case sensitivity of
  CaseSensitive -> shorter name
  CaseInsensitive -> TE.encodeUtf8 (T.map (\c -> if c == '\7838' then '\223' else toUpper c) (TE.decodeUtf8Lenient (shorter name)))
  where
    shorter given = case rules of
      DarwinNames -> TE.encodeUtf8 (T.filter (/= '\x200D') (TE.decodeUtf8Lenient given))
      WindowsNames | BC.map toUpper given == "GIT~1" -> ".git"
      _ -> given

-- | The names a path goes through, and whether it starts at the root.
pathNames :: Host -> ByteString -> (Bool, [ByteString])
pathNames (Host rules _) path = case rules of
  WindowsNames -> (any (`BS.isPrefixOf` path) ["/", "\\"], concatMap reading (BC.splitWith (`elem` ("/\\" :: String)) path))
  _ -> ("/" `BS.isPrefixOf` path, BC.split '/' path)
  where
    -- A drive, a stream and a device are all somewhere else, and dots and
    -- spaces at the end are none of a name's.
    reading name
      | name `elem` ["", ".", ".."] = [name]
      | BC.elem ':' name || BC.map toUpper (BC.takeWhile (/= '.') name) `elem` ["AUX", "NUL"] = ["..", "..", "..", "..", "elsewhere", BC.filter (/= ':') name]
      | otherwise = [BC.dropWhileEnd (`elem` (". " :: String)) name]

-- | Whether a link at the end of a path is followed.
data LastLink = AsItself | Followed
  deriving (Eq)

-- | Where the node of a path is, every link on the way to it followed, or
-- nowhere.
located :: LastLink -> Host -> Disk -> ByteString -> Maybe [ByteString]
located lastLink host disk path = go (20 :: Int) [] (snd (pathNames host path))
  where
    go fuel at names = case names of
      [] -> Just at
      name : rest
        | name `elem` ["", "."] -> go fuel at rest
        | name == ".." -> go fuel (maybe [] fst (unsnoc at)) rest
        | all (`elem` ["", "."]) rest && not (lastLink == Followed && isLink here) -> Just here
        | otherwise -> case Map.lookup here disk of
            Just Dir -> go fuel here rest
            Just (LinkTo target)
              | fuel > 0, (fromRoot, through) <- pathNames host target -> go (fuel - 1) (if fromRoot then [] else at) (through ++ rest)
            _ -> Nothing
        where
          here = at ++ [diskName host name]
    isLink at = case Map.lookup at disk of
      Just (LinkTo _) -> True
      _ -> False

-- | How a plan sees a disk.
looksAt :: Host -> Disk -> Looking Identity
looksAt host disk =
  Looking
    { lookAt = \path -> pure $ case nodeAt AsItself path of
        Nothing -> FoundNothing
        Just Dir -> FoundDirectory
        Just (Plain contents) -> FoundFile contents
        Just (LinkTo target) -> FoundLink (hostPath target),
      readThrough = \path -> pure $ case nodeAt Followed path of
        Just (Plain contents) -> Just contents
        _ -> Nothing
    }
  where
    nodeAt lastLink path = located lastLink host disk (bytesOf path) >>= (`Map.lookup` disk)

-- | How the steps are taken on a disk.
writingTo :: Host -> Writing (State Disk)
writingTo host =
  Writing
    { makeDirectory = (`new` Dir),
      writeNewFile = \path -> new path . Plain,
      makeLink = \_ path -> new path . LinkTo . bytesOf,
      say = \_ _ -> pure ()
    }
  where
    new :: OsPath -> Thing -> State Disk (Either Text ())
    new path thing = do
      disk <- get
      case located AsItself host disk (bytesOf path) of
        Just at
          | Map.member at disk -> pure (Left ("exists: " <> hostPathText path))
          | Just (above, _) <- unsnoc at, Map.lookup above disk == Just Dir -> Right <$> modify' (Map.insert at thing)
        _ -> pure (Left ("no such directory: " <> hostPathText path))

-- | A template on its way into the directory @\/n@: its steps, whether all
-- could be taken, and the disk after them.
placed :: Host -> Disk -> Template -> ([Step], Either Text (), Disk)
placed host disk template = (steps, outcome, after)
  where
    steps = planned host disk template
    (outcome, after) = first ended (runState (carryOut (writingTo host) steps) disk)

-- | How the carrying out of steps ended.
ended :: ([Step], Maybe Text) -> Either Text ()
ended = maybe (Right ()) Left . snd

planned :: Host -> Disk -> Template -> [Step]
planned host disk = runIdentity . planTemplate (looksAt host disk) (hostPath "/n") "/t"

bytesOf :: OsPath -> ByteString
bytesOf = fromMaybe "" . hostPathBytes

hostPath :: ByteString -> OsPath
hostPath = fromMaybe mempty . hostPathFromBytes

-- ---------------------------------------------------------------------------
-- What upstream says
-- ---------------------------------------------------------------------------

-- | The template upstream's answers are of.
startTemplate :: [(ByteString, NarEntry)]
startTemplate =
  [ ("flake.nix", NarRegular False "{ outputs = { self }: { }; }\n"),
    ("run", NarSymlink "src/run.sh"),
    ("src", NarDirectory [("run.sh", NarRegular True "#!/bin/sh\n")])
  ]

-- | What is said of a template in a directory that holds some things already,
-- by their paths, and what is left there.
saidOver :: [(OsPath, Found)] -> [(ByteString, NarEntry)] -> Either Text ([Step], [Text])
saidOver = saidThrough []

-- | 'saidOver', given what the links there lead to files of.
saidThrough :: [(OsPath, ByteString)] -> [(OsPath, Found)] -> [(ByteString, NarEntry)] -> Either Text ([Step], [Text])
saidThrough linked there entries = do
  template <- checkTemplate hostNameRules CaseSensitive entries
  let steps = runIdentity (planTemplate looking (hostPath "/private/tmp/flake-cases/work") "/nix/store/cwyk21dv0wbgd68b16830vb3pplm7zar-source/start" template)
  pure (steps, map snd (mapMaybe stepLine steps))
  where
    looking = Looking {lookAt = \path -> pure (Map.findWithDefault FoundNothing path (Map.fromList there)), readThrough = \path -> pure (Map.lookup path (Map.fromList linked))}

-- | A path in that directory.
inWork :: ByteString -> OsPath
inWork name = hostPath "/private/tmp/flake-cases/work" </> hostPath name

testFlakeTemplates :: IO [Bool]
testFlakeTemplates = do
  putStrLn "flake templates"
  sequence
    [ runTest "a template is written into an empty directory, a directory said after what it holds" $
        (snd <$> saidOver [] startTemplate)
          `is` Right ["wrote: " <> shownIn "flake.nix", "wrote: " <> shownIn "run", "wrote: " <> quoted runScript, "wrote: " <> shownIn "src"],
      runTest "the files that are there already are left, and their directory is said to be written" $
        (snd <$> saidOver allThere startTemplate)
          `is` Right
            [ "skipping identical file: /nix/store/cwyk21dv0wbgd68b16830vb3pplm7zar-source/start/flake.nix",
              "skipping identical file: /nix/store/cwyk21dv0wbgd68b16830vb3pplm7zar-source/start/run",
              "skipping identical file: /nix/store/cwyk21dv0wbgd68b16830vb3pplm7zar-source/start/src/run.sh",
              "wrote: " <> shownIn "src"
            ],
      runTest "a file with other contents is in the way, and the rest is written" $
        (snd <$> saidOver begun startTemplate)
          `is` Right
            [ "refusing to overwrite existing file " <> shownIn "flake.nix" <> "\n please merge it manually with '/nix/store/cwyk21dv0wbgd68b16830vb3pplm7zar-source/start/flake.nix'",
              "wrote: " <> shownIn "run",
              "wrote: " <> quoted runScript,
              "wrote: " <> shownIn "src"
            ],
      runTest "what was in the way is counted once the rest is written" $
        (conflictRefusal . fst <$> saidOver begun startTemplate) `is` Right (Just "encountered 1 conflicts - see above"),
      runTest "a template that meets nothing in its way has no refusal" $
        (conflictRefusal . fst <$> saidOver allThere startTemplate) `is` Right Nothing,
      runTest "what is in the way is told as an error and the rest as notices" $
        (map fst . mapMaybe stepLine . fst <$> saidOver [(inWork "flake.nix", FoundOther), (inWork "run", FoundLink (hostPath "src/run.sh"))] startTemplate)
          `is` Right [LevelError, LevelNotice, LevelNotice, LevelNotice],
      runTest "each directory is made before what it holds" $
        (map (\step -> (stepPath step, stepAction step)) . fst <$> saidOver [] startTemplate)
          `is` Right
            [ (inWork "flake.nix", WriteFile "{ outputs = { self }: { }; }\n"),
              (inWork "run", WriteLink FileLink (hostPath "src/run.sh")),
              (inWork "src", MakeDirectory),
              (runScript, WriteFile "#!/bin/sh\n"),
              (inWork "src", FinishDirectory)
            ],
      runTest "Git is told of the files and links that are written, and of no directory" $
        (writtenPaths . fst <$> saidOver ((inWork "src", FoundDirectory) : begun) startTemplate)
          `is` Right ["run", "src/run.sh"],
      runTest "a link in the place of a directory is in the way, and nothing is done below it" $
        (map stepAction . fst <$> saidOver [(inWork "src", FoundLink (hostPath "/etc")), (runScript, FoundNothing)] startTemplate)
          `is` Right [WriteFile "{ outputs = { self }: { }; }\n", WriteLink FileLink (hostPath "src/run.sh"), KeepOther],
      runTest "a link to a file with the same contents is the same file, and one to another target is not the same link" $
        (map stepAction . fst <$> saidThrough [(inWork "flake.nix", "{ outputs = { self }: { }; }\n"), (inWork "run", "#!/bin/sh\n")] [(inWork "flake.nix", FoundLink (hostPath "x")), (inWork "run", FoundLink (hostPath "x")), (inWork "src", FoundFile "")] startTemplate)
          `is` Right [KeepSame, KeepOther, KeepOther],
      runTest "an empty directory of a template is made" $
        (map stepAction . fst <$> saidOver [] [("empty", NarDirectory [])]) `is` Right [MakeDirectory, FinishDirectory],
      runTest "a file goes in byte order of the names, whatever order the template lists them in" $
        (map stepPath . fst <$> saidOver [] [(name, NarRegular False "") | name <- ["b", "a", "B"]]) `is` Right (map inWork ["B", "a", "b"]),
      runTest "a control character in a name is escaped" $
        assertEqual "lines" ["wrote: \"/n/\\u001b[2J\"", "skipping identical file: /t/a\\u000ab"] (mapMaybe (fmap snd . stepLine) [Step (hostPath "/n/\ESC[2J") [] "/t/x" (WriteFile ""), Step (hostPath "/n/x") [] "/t/a\nb" KeepSame]),
      runTest "so is what would show a name in another order than it has" $
        assertEqual "lines" ["skipping identical file: /t/\\u202etxt.exe"] (mapMaybe (fmap snd . stepLine) [Step (hostPath "/n/x") [] "/t/\x202Etxt.exe" KeepSame]),
      runTest "a repository's own directory is left out with all that is below it, wherever it is and whatever it is" $
        (map (\step -> (stepNames step, stepAction step)) . fst <$> saidOver [] [(".git", NarDirectory [("config", NarRegular False ""), ("..", NarRegular False "")]), ("sub", NarDirectory [(".GIT", NarSymlink "x"), ("git~1", NarRegular False ""), (".gitignore", NarRegular False "x")])])
          `is` Right [([".git"], LeaveOut), (["sub"], MakeDirectory), (["sub", ".GIT"], LeaveOut), (["sub", ".gitignore"], WriteFile "x"), (["sub", "git~1"], LeaveOut), (["sub"], FinishDirectory)],
      runTest "that is warned of in a line" $
        (mapMaybe stepLine . fst <$> saidOver [] [(".git", NarDirectory [])])
          `is` Right [(LevelWarn, "leaving out '/nix/store/cwyk21dv0wbgd68b16830vb3pplm7zar-source/start/.git' and all that is below it, which would be a Git repository's own")],
      runTest "a name that macOS reads as a repository's own is left out there" $
        assertEqual "steps" [[LeaveOut], [WriteFile ""]] [either (const []) (map stepAction . planned (Host rules CaseSensitive) Map.empty) (checkTemplate rules CaseSensitive [(TE.encodeUtf8 ".g\x200Dit", NarRegular False "")]) | rules <- [DarwinNames, PosixNames]],
      runTest "the links are made last, and the lines come after that in the order of the steps" $
        assertEqual
          "events"
          ( Right (),
            ["directory z", "file z/f", "link a", "link b", "link z/up", "wrote: a", "wrote: b", "wrote: z/f", "wrote: z/up", "wrote: z"]
          )
          (logged (const True) [("a", NarSymlink "b"), ("b", NarSymlink "z"), ("z", NarDirectory [("f", NarRegular False ""), ("up", NarSymlink "..")])]),
      runTest "a link to a directory of the template is one of that kind, whatever comes first, and no other is" $
        assertEqual
          "kinds"
          (Right (replicate 6 DirectoryLink ++ replicate 6 FileLink))
          ( do
              let targets = ["z", "./z/", "to-z", "z/deep/..", "z/..", ".", "z/f", "absent", "..", "round", "/etc", "z/up/../../x"]
                  names = [BC.pack ("a" ++ show number) | number <- [10 .. 9 + length targets]]
              template <- checkTemplate hostNameRules CaseSensitive (("to-z", NarSymlink "z") : ("round", NarSymlink "round") : ("z", NarDirectory [("f", NarRegular False ""), ("deep", NarDirectory []), ("up", NarSymlink "..")]) : zip names (map NarSymlink targets))
              pure [kind | step <- planned (Host hostNameRules CaseSensitive) Map.empty template, stepNames step `elem` map pure names, WriteLink kind _ <- [stepAction step]]
          ),
      runTest "the first step that fails is the last, and what was done before it is said" $
        assertEqual
          "events"
          [(Left "b", ["file a", "wrote: a"]), (Left "l", ["file a", "file b", "wrote: a", "wrote: b"])]
          [logged (/= failing) [("a", NarRegular False ""), ("b", NarRegular False ""), ("l", NarSymlink "a")] | failing <- ["b", "l"]]
          `andThen` assertEqual
            "taken"
            (Right ["a", "d"])
            ( do
                template <- checkTemplate hostNameRules CaseSensitive [("a", NarRegular False ""), ("d", NarDirectory [("b", NarRegular False "")])]
                pure . map (BS.intercalate "/" . stepNames) . fst . fst . runWriter $ carryOut (logging (/= "d/b")) (planned (Host hostNameRules CaseSensitive) Map.empty template)
            ),
      runTest "a welcome's lines may end as Windows ends them" $
        assertEqual "lines" ["", "", "a", "", "b\\u000dc", ""] (welcomeLines "a\r\n\r\nb\rc\r\n"),
      runTest "a welcome has blank lines around it, and no control character but tabs" $
        assertEqual "lines" ["", "", "# Welcome", "\tRead `flake.nix`.\\u001b[2J", ""] (welcomeLines "# Welcome\n\tRead `flake.nix`.\ESC[2J\n")
    ]
  where
    is :: (Eq a, Show a) => Either Text a -> Either Text a -> TestResult
    is told expected = assertEqual "told" expected told
    runScript = inWork "src" </> hostPath "run.sh"
    quoted path = "\"" <> hostPathText path <> "\""
    shownIn = quoted . inWork
    begun = [(inWork "flake.nix", FoundFile "mine\n")]
    -- What is done and said as a template is carried out, where a step works
    -- on the paths that pass, each path from the directory.
    logged :: (Text -> Bool) -> [(ByteString, NarEntry)] -> (Either Text (), [Text])
    logged passes entries = case checkTemplate hostNameRules CaseSensitive entries of
      Left why -> (Left why, [])
      Right template -> first ended (runWriter (carryOut (logging passes) (planned (Host hostNameRules CaseSensitive) Map.empty template)))
    logging :: (Text -> Bool) -> Writing (Writer [Text])
    logging passes =
      Writing
        { makeDirectory = doing passes "directory ",
          writeNewFile = \path _ -> doing passes "file " path,
          makeLink = \_ path _ -> doing passes "link " path,
          say = \_ line -> tell [T.replace "/n/" "" (T.replace "\\" "/" (T.replace "\"" "" line))]
        }
    doing :: (Text -> Bool) -> Text -> OsPath -> Writer [Text] (Either Text ())
    doing passes what path
      | passes name = Right () <$ tell [what <> name]
      | otherwise = pure (Left name)
      where
        name = T.drop 3 (T.replace "\\" "/" (hostPathText path))
    allThere =
      [ (inWork "flake.nix", FoundFile "{ outputs = { self }: { }; }\n"),
        (inWork "run", FoundLink (hostPath "src/run.sh")),
        (inWork "src", FoundDirectory),
        (runScript, FoundFile "#!/bin/sh\n")
      ]

-- ---------------------------------------------------------------------------
-- Where it is written
-- ---------------------------------------------------------------------------

-- | A template and the disk it is to go to.
data Case = Case !Host ![(ByteString, NarEntry)] !Disk
  deriving (Show)

-- | Hosts whose rules this one can follow: on Windows a path is not read as
-- another host reads it.
genHost :: QC.Gen Host
genHost = Host <$> QC.elements rules <*> QC.elements [CaseSensitive, CaseInsensitive]
  where
    rules = if hostNameRules == WindowsNames then [WindowsNames] else [PosixNames, DarwinNames, WindowsNames]

instance QC.Arbitrary Case where
  arbitrary = do
    host <- genHost
    entries <- genEntries (2 :: Int)
    Case host entries . diskWith host <$> genEntries (2 :: Int)
    where
      genEntries depth = QC.choose (0, 4) >>= \count -> Map.toList . Map.fromList <$> QC.vectorOf count ((,) <$> genName <*> genNode depth)
      genNode depth =
        QC.frequency
          [ (3, NarRegular False <$> QC.elements ["1", "2"]),
            (3, NarSymlink <$> QC.elements ["/etc", "../etc", "..", "a", "b", "/n/b", "\\etc", "gone"]),
            (if depth > 0 then 4 else 0, NarDirectory <$> genEntries (depth - 1))
          ]
      genName =
        QC.frequency
          [ (30, QC.elements ["a", "b", "c"]),
            (4, pure "A"),
            (10, QC.elements ["\195\159", "\225\186\158"]),
            (6, QC.elements [".git", ".GIT", "git~1", ".git.", ".g\226\128\141it"]),
            (2, QC.elements ["", ".", "..", "a/b", "../etc/x", "..\\etc\\x", "C:x", "aux", "NUL.txt", "a.", "b ", "a:b", "\255"])
          ]
  shrink (Case host entries disk) = [Case host fewer disk | fewer <- QC.shrinkList shrinkEntry entries]
    where
      shrinkEntry (name, node) = case node of
        NarDirectory inner -> [(name, NarDirectory fewer) | fewer <- QC.shrinkList shrinkEntry inner]
        _ -> []

-- | A disk with a file in @\/etc@, and in @\/n@ the entries given that have a
-- plain name.
diskWith :: Host -> [(ByteString, NarEntry)] -> Disk
diskWith host there = Map.fromList (outside ++ below [at "n"] there)
  where
    at = diskName host
    outside = [([], Dir), ([at "etc"], Dir), ([at "etc", at "a"], Plain "1"), ([at "elsewhere"], Dir), ([at "n"], Dir)]
    below above entries = concat [node (above ++ [name]) entry | (name, entry) <- Map.toList (Map.fromList [(at name, entry) | (name, entry) <- entries, name `elem` [".git", "a", "b", "c"]])]
    node here entry = case entry of
      NarRegular _ contents -> [(here, Plain contents)]
      NarSymlink target -> [(here, LinkTo target)]
      NarDirectory inner -> (here, Dir) : below here inner

testTemplateSafety :: IO [Bool]
testTemplateSafety = do
  putStrLn "where a flake's template is written"
  sequence
    [ runTestM "whatever a template holds and whatever is in its way, all it writes is new, in its directory and in no repository's own" . quickCheckPasses . QC.checkCoverage $
        \(Case host@(Host rules sensitivity) entries disk) ->
          case checkTemplate rules sensitivity entries of
            Left _ -> QC.cover 5 True "refused" (QC.property True)
            Right template ->
              let (steps, outcome, after) = placed host disk template
                  isIn at = [diskName host "n"] `isPrefixOf` at && diskName host ".git" `notElem` at
               in QC.cover 30 (not (null (writtenPaths steps)) && isRight outcome) "written"
                    . QC.cover 5 (any ((== KeepOther) . stepAction) steps) "in the way"
                    . QC.cover 10 (any ((== LeaveOut) . stepAction) steps) "with a repository's own"
                    . QC.cover 1 (outcome /= Right ()) "stopped by the disk"
                    . QC.counterexample (show (steps, outcome, after))
                    $ Map.isSubmapOf disk after && all isIn (Map.keys (Map.difference after disk)),
      runTestM "a template that was written is there: written again, it writes nothing" . quickCheckPasses . QC.checkCoverage $
        \(Case host@(Host rules sensitivity) entries disk) ->
          case checkTemplate rules sensitivity entries of
            Right template
              | (steps, Right (), after) <- placed host disk template ->
                  let again = planned host after template
                      inTheWay plan = [stepPath step | step <- plan, stepAction step == KeepOther]
                   in QC.counterexample (show (steps, again)) $
                        all ((`elem` [KeepSame, KeepOther, FinishDirectory, LeaveOut]) . stepAction) again && inTheWay again `isSubsequenceOf` inTheWay steps
            _ -> QC.property True,
      runTestM "a name a template may have is one name to its host" . quickCheckPasses . QC.checkCoverage . QC.forAll genOddName $ \name ->
        QC.cover 10 (taken WindowsNames name) "a name to Windows" . QC.cover 20 (not (taken WindowsNames name)) "none to Windows" $
          (not (taken WindowsNames name) || Windows.isValid (BC.unpack name) && Windows.splitDirectories ("C:\\n" Windows.</> BC.unpack name) == ["C:\\", "n", BC.unpack name])
            && (not (taken PosixNames name) || name `notElem` [".", ".."] && Posix.splitDirectories ("/n" Posix.</> BC.unpack name) == ["/", "n", BC.unpack name]),
      runTest "a name that leads elsewhere is refused by every host, and one that does on Windows there" $
        let refusedBy rules = [name | name <- ["", ".", "..", "a/b", "/etc", "a\0b", "..\\x", "C:", "C:x", "a:b", "aux", "AUX.txt", "com1", "lpt\194\185", "a.", "a ", "\ESC", "a?", "ok"], not (taken rules name)]
         in assertEqual "refused" (take 6 (refusedBy WindowsNames)) (refusedBy PosixNames)
              `andThen` assertEqual "refused on Windows" ["", ".", "..", "a/b", "/etc", "a\0b", "..\\x", "C:", "C:x", "a:b", "aux", "AUX.txt", "com1", "lpt\194\185", "a.", "a ", "\ESC", "a?"] (refusedBy WindowsNames),
      runTest "two names that are one file are refused where case makes no difference, at any depth" $
        assertEqual "refused" (Left "the template's 'd/a' and 'd/A' would be one file here") (checkTemplate PosixNames CaseInsensitive [("d", twoCases)])
          `andThen` assertEqual "taken" True (isRight (checkTemplate PosixNames CaseSensitive [("d", twoCases)])),
      runTest "a refusal names the entry, its control characters escaped" $
        assertEqual
          "refused"
          (Left "cannot write the template's 'd/a\\u001b?': NAR directory entry name 'a\\u001b?' holds a character Windows does not allow in a name")
          (checkTemplate WindowsNames CaseInsensitive [("d", NarDirectory [("a\ESC?", NarRegular False "")])])
    ]
  where
    taken rules name = isRight (checkTemplate rules CaseSensitive [(name, NarRegular False "")])
    twoCases = NarDirectory [("a", NarSymlink "/etc"), ("A", NarDirectory [("passwd", NarRegular False "")])]
    genOddName = QC.frequency [(3, BC.pack <$> QC.resize 3 (QC.listOf (QC.elements "aAcomn1.: /\\*~\0\ESC"))), (1, QC.elements ["con", "prn.x", "com1", "lpt9.txt", "nul ", "..", ".", "a.b", "~a", ".git"])]
