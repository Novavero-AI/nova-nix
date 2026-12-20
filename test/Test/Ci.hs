{-# LANGUAGE ScopedTypeVariables #-}

-- | Tests of nova-nix's own CI: that the workflows spell each value they
-- share one way, and that the gate of @ci.yml@ judges every job that is
-- required.  The checks read the workflows and scripts under @.github@ from
-- the repository root.
module Test.Ci
  ( testWorkflowSpellings,
    testCiGate,
  )
where

import Control.Exception (IOException, displayException, try)
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (nub, sort)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified System.Directory as Dir
import System.FilePath (takeFileName, (</>))
import Test.Harness (TestResult (..), bytesText, runTest)

-- ---------------------------------------------------------------------------
-- Tests: spellings shared across workflows
-- ---------------------------------------------------------------------------

-- | The workflows' directory, from the repository root.
workflowsDir :: FilePath
workflowsDir = ".github" </> "workflows"

-- | The values the lines of a workflow give a key as literals: @KEY: VALUE@,
-- the value bare or quoted.  An expression or an empty value is none.
literalValues :: Text -> [Text] -> [Text]
literalValues key = mapMaybe value
  where
    prefix = key <> ":"
    value line = T.stripPrefix prefix (T.stripStart line) >>= literal . T.dropAround (`elem` ("\"'" :: String)) . T.strip
    literal text
      | T.null text || "${{" `T.isPrefixOf` text = Nothing
      | otherwise = Just text

-- | The versions a line names as an @ormolu-VERSION@ package id: the digits
-- and dots after each @ormolu-@ that a digit follows.
ormoluVersions :: Text -> [Text]
ormoluVersions line =
  [ version
  | (_, after) <- T.breakOnAll ormoluPrefix line,
    let version = T.takeWhile (\c -> isDigit c || c == '.') (T.drop (T.length ormoluPrefix) after),
    maybe False (isDigit . fst) (T.uncons version)
  ]
  where
    ormoluPrefix = "ormolu-"

-- | The values that workflows spell in more than one place, and that have
-- to agree.  GHC's version is in every haskell-actions/setup step, and
-- ormolu's in CI's Ormolu job and in caches.yml: caches.yml saves the
-- caches the other workflows restore under keys that name these versions,
-- so a bump that missed it would leave every one of them unsaved.  The
-- public cache's address and signing key are read from the CACHE_URL and
-- CACHE_PUBLIC_KEY keys of the workflows: ci.yml gives each a literal, which
-- its jobs that run the package set's scripts pass to them, and a workflow
-- that gave either key another literal would fail.  The copies inside a
-- command line, which publish.yml's build-action spells, are not read.
-- The third-party notices are saved under a key that names the plan
-- @cabal install@ writes, so the install that caches.yml plans takes the
-- arguments of the one @stage.sh@ runs, besides those that only install: a
-- plan made under other arguments would never match the key CI looks for.
-- Each value has one spelling, and the workflows known to name it are among
-- those found naming it, so a reading that finds nothing fails.
testWorkflowSpellings :: IO [Bool]
testWorkflowSpellings = do
  putStrLn "ci/spellings"
  outcome <- try $ do
    names <- Dir.listDirectory workflowsDir
    let workflows = sort [name | name <- names, ".yml" `T.isSuffixOf` T.pack name]
    (,)
      <$> traverse (\name -> (,) name . T.lines . bytesText <$> BS.readFile (workflowsDir </> name)) workflows
      <*> (T.lines . bytesText <$> BS.readFile stageScriptPath)
  case outcome of
    Left (err :: IOException) -> sequence [runTest "the workflows read" (Fail (T.pack (workflowsDir <> ": " <> displayException err)))]
    Right (workflows, stage) ->
      let code = [(name, line) | (name, ls) <- workflows, line <- ls, not ("#" `T.isPrefixOf` T.stripStart line)]
          ghc = [(name, version) | (name, line) <- code, version <- literalValues "ghc-version" [line]]
          ormolu =
            [(name, version) | (name, line) <- code, version <- ormoluVersions line]
              ++ [(name, version) | (name, line) <- code, version <- literalValues "ORMOLU_VERSION" [line]]
          cacheUrl = [(name, url) | (name, line) <- code, url <- literalValues "CACHE_URL" [line]]
          cacheKey = [(name, key) | (name, line) <- code, key <- literalValues "CACHE_PUBLIC_KEY" [line]]
          installPlan =
            [(name, arguments) | (name, line) <- code, name == "caches.yml", dryRunFlag `T.isInfixOf` line, Just arguments <- [installArguments line]]
              ++ [(takeFileName stageScriptPath, arguments) | line <- stage, not ("#" `T.isPrefixOf` T.stripStart line), Just arguments <- [installArguments line]]
       in sequence
            [ runTest "every workflow names one GHC version, ci.yml and caches.yml among them" $
                oneSpelling "GHC's version" ["caches.yml", "ci.yml"] ghc,
              runTest "every workflow names one ormolu version, ci.yml and caches.yml among them" $
                oneSpelling "ormolu's version" ["caches.yml", "ci.yml"] ormolu,
              runTest "every workflow names one public cache address, ci.yml among them" $
                oneSpelling "the public cache's address" cacheWorkflows cacheUrl,
              runTest "every workflow names one public cache key, ci.yml among them" $
                oneSpelling "the public cache's key" cacheWorkflows cacheKey,
              runTest "caches.yml plans the install that stage.sh runs" $
                oneSpelling "the install's arguments, besides those that only install," ["caches.yml", takeFileName stageScriptPath] installPlan
            ]
  where
    cacheWorkflows :: [FilePath]
    cacheWorkflows = ["ci.yml"]
    oneSpelling :: Text -> [FilePath] -> [(FilePath, Text)] -> TestResult
    oneSpelling value known found = case ([name | name <- known, name `notElem` map fst found], nub (map snd found)) of
      ([], [_]) -> Pass
      ([], _) -> Fail (value <> " is spelled more than one way: " <> T.pack (show found))
      (missing, _) -> Fail (value <> " is named in none of " <> T.pack (show missing))

-- | The script that stages the executables, whose @cabal install@ writes
-- the plan the third-party notices are made from.
stageScriptPath :: FilePath
stageScriptPath = ".github" </> "executables" </> "stage.sh"

-- | The flag that makes @cabal install@ plan and stop.
dryRunFlag :: Text
dryRunFlag = "--dry-run"

-- | The flags of @cabal install@ that act only once the plan is made, and
-- so leave the plan as it is.
installOnlyFlags :: [Text]
installOnlyFlags = [dryRunFlag, "--install-method", "--installdir", "--overwrite-policy"]

-- | The arguments a line gives @cabal install@ that shape its plan: the
-- words after it, without the flags that only install.  A line without
-- @cabal install@ gives none.
installArguments :: Text -> Maybe Text
installArguments line = case T.breakOn marker line of
  (_, rest)
    | T.null rest -> Nothing
    | otherwise -> Just (T.unwords [word | word <- T.words (T.drop (T.length marker) rest), not (any (`T.isPrefixOf` word) installOnlyFlags)])
  where
    marker = "cabal install "

-- ---------------------------------------------------------------------------
-- Tests: the gate of ci.yml
-- ---------------------------------------------------------------------------

-- | The workflow whose jobs the gate judges.
ciWorkflowPath :: FilePath
ciWorkflowPath = workflowsDir </> "ci.yml"

-- | The script that gives the gate's verdict and names the jobs a light pull
-- request may skip.
gateScriptPath :: FilePath
gateScriptPath = ".github" </> "tier" </> "gate.sh"

-- | The id of the job in @ci.yml@ that the gate is, the one check branch
-- protection requires of the workflow.
gateJob :: Text
gateJob = "ci-passed"

-- | The id of the job in @ci.yml@ that classifies a pull request as light or
-- full, and that the jobs it gates read to skip themselves on a light one.
tierJob :: Text
tierJob = "tier"

-- | The jobs of @ci.yml@ that the gate does not need, because no check
-- requires them: the sandboxed builds, the merge queue's verdict, and the
-- gate itself.
notRequiredJobs :: [Text]
notRequiredJobs = ["sandboxed-build", "merge-queue-verdict", gateJob]

-- | The status functions that let a job's own condition replace GitHub's
-- default one, which skips a job when any job before it in its chain was
-- skipped or failed.
statusFunctions :: [Text]
statusFunctions = ["always()", "!cancelled()"]

-- | What the condition of a job that the tier job gates holds, so that a
-- light pull request skips it.
skipsOnLight :: Text
skipsOnLight = "needs." <> tierJob <> ".outputs.tier != 'light'"

-- | What a workflow reads to tell a draft pull request: the gate's job
-- condition must not name it, and a step that fails the job on a draft
-- must.
draftCondition :: Text
draftCondition = "github.event.pull_request.draft"

-- | The start of the line of @gate.sh@ that lists the jobs a light pull
-- request skips, and the end of it.
lightSkipsOpen, lightSkipsClose :: Text
lightSkipsOpen = "readonly LIGHT_SKIPS=\""
lightSkipsClose = "\""

-- | A line of a workflow at the indent of a job's key: two spaces, then
-- something other than a space or a comment.
atJobIndent :: Text -> Bool
atJobIndent line = case T.uncons <$> T.stripPrefix "  " line of
  Just (Just (c, _)) -> c /= ' ' && c /= '#'
  _ -> False

-- | The job a line of a workflow opens: a key two spaces in, with nothing
-- after its colon.
jobIdOf :: Text -> Maybe Text
jobIdOf line = do
  rest <- T.stripPrefix "  " line
  name <- T.stripSuffix ":" rest
  if not (T.null name) && T.all isJobIdChar name then Just name else Nothing
  where
    isJobIdChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '-' || c == '_'

-- | The jobs of a workflow, each with the lines under its key, in the order
-- the workflow has them.  A line at a job key's indent that is not a plain
-- key fails the reading, so a job whose key carries a comment cannot fold its
-- lines into the job before it.
workflowJobs :: [Text] -> Either Text [(Text, [Text])]
workflowJobs = go . drop 1 . dropWhile (/= "jobs:")
  where
    go [] = Right []
    go (line : rest)
      | not (atJobIndent line) = go rest
      | otherwise = case jobIdOf line of
          Nothing -> Left (T.pack ciWorkflowPath <> " has a line where a job's key goes that is no plain name and colon, so this test cannot tell which job follows: " <> line)
          Just name -> let (body, others) = break atJobIndent rest in ((name, body) :) <$> go others

-- | The jobs a job's @needs@ names: none when it has no @needs@, and a
-- failure naming the job when they are not a list on one line.
jobNeeds :: Text -> [Text] -> Either Text [Text]
jobNeeds name body = case [line | line <- body, "    needs:" `T.isPrefixOf` line] of
  [] -> Right []
  [line] -> case T.stripPrefix "    needs: [" line >>= T.stripSuffix "]" of
    Just inner -> Right (filter (not . T.null) (map T.strip (T.splitOn "," inner)))
    Nothing -> Left (unreadable line)
  line : _ -> Left (unreadable line)
  where
    unreadable line = T.pack ciWorkflowPath <> " gives the needs of job " <> name <> " in a form this test cannot read, so write them as a list on one line: " <> T.strip line

-- | A job's own condition, when its @if@ is on one line.
jobCondition :: [Text] -> Maybe Text
jobCondition body = listToMaybe [rest | line <- body, Just rest <- [T.stripPrefix "    if: " line]]

-- | The jobs that need a job, directly or through the jobs that need it,
-- given each job's direct needs.
transitiveDependents :: [(Text, [Text])] -> Text -> Set.Set Text
transitiveDependents needsOf root = grow Set.empty
  where
    grow found
      | next == found = found
      | otherwise = grow next
      where
        next = Set.fromList [job | (job, needs) <- needsOf, any (\need -> need == root || need `Set.member` found) needs]

-- | The jobs @gate.sh@ lists as the ones a light pull request skips.
lightSkips :: [Text] -> Maybe [Text]
lightSkips gateLines =
  listToMaybe
    [ T.words inner
    | line <- gateLines,
      Just rest <- [T.stripPrefix lightSkipsOpen line],
      Just inner <- [T.stripSuffix lightSkipsClose rest]
    ]

-- | What @ci.yml@ must hold of the gate, against what @gate.sh@ lists, each
-- check with its name.  The gate reads the result of each job it needs, and
-- only of those, so a job that it leaves out can fail and merge.  The tier
-- job is skipped on every event but a pull request, and GitHub skips a job
-- whose ancestor was skipped, so every job after it must state a status
-- function of its own, and the gate must list each of those it needs as one
-- a light pull request skips, or it fails a light pull request that skipped
-- one.  A job that names the tier job in its needs must skip itself on a
-- light tier: the gate accepts the skip of every job after the tier job, so
-- a job that needs it only to read it would have a skip accepted that
-- nothing intends.  The gate fails on a draft rather than skipping, since
-- a skipped required check counts as passed.
ciGateChecks :: [Text] -> [Text] -> Either Text [(Text, TestResult)]
ciGateChecks ciLines gateLines = do
  jobs <- workflowJobs ciLines
  needsOf <- traverse (\(name, body) -> (,) name <$> jobNeeds name body) jobs
  let ids = map fst jobs
      gateNeeds = fromMaybe [] (lookup gateJob needsOf)
      following = transitiveDependents needsOf tierJob
      conditionHolds holds job = maybe False holds (lookup job jobs >>= jobCondition)
      stated = conditionHolds (\condition -> any (`T.isInfixOf` condition) statusFunctions)
      ciFile = T.pack ciWorkflowPath
      gateFile = T.pack gateScriptPath
  pure
    [ ( "ci.yml has the gate and the tier job",
        namesNone ("jobs " <> ciFile <> " lacks") [job | job <- [gateJob, tierJob], job `notElem` ids]
      ),
      ( "every job of ci.yml is a need of the gate or is named as not required",
        namesNone ("jobs of " <> ciFile <> " that the gate does not need and nothing exempts") [job | job <- ids, job `notElem` gateNeeds, job `notElem` notRequiredJobs]
      ),
      ( "the gate's needs and the jobs named as not required are jobs of ci.yml",
        namesNone ("names that are no job of " <> ciFile) [name | name <- gateNeeds ++ notRequiredJobs, name `notElem` ids]
      ),
      ( "the gate runs whatever the jobs it needs did",
        if conditionHolds (T.isInfixOf "always()") gateJob
          then Pass
          else Fail ("the " <> gateJob <> " job of " <> ciFile <> " has no always() in its if, so GitHub skips it, and a skipped gate counts as passed, whenever a job it needs failed or was skipped")
      ),
      ( "every job after the tier job states a status function of its own",
        namesNone ("jobs of " <> ciFile <> " that need the tier job, directly or through another job, and have no always() or !cancelled() in an if on one line, so GitHub skips them whenever the tier job is skipped") [job | job <- ids, job `Set.member` following, not (stated job)]
      ),
      ( "every job that needs the tier job skips on a light tier",
        namesNone ("jobs of " <> ciFile <> " that need the tier job and have no " <> skipsOnLight <> " in an if on one line, so the gate, which accepts the skip of every job after the tier job on a light pull request, would accept a skip of them that nothing intends") [job | (job, needs) <- needsOf, job /= gateJob, tierJob `elem` needs, not (conditionHolds (T.isInfixOf skipsOnLight) job)]
      ),
      ( "the gate fails on a draft rather than skipping",
        case lookup gateJob jobs of
          Nothing -> Fail ("the " <> gateJob <> " job of " <> ciFile <> " is missing")
          Just body
            | conditionHolds (T.isInfixOf draftCondition) gateJob ->
                Fail ("the " <> gateJob <> " job of " <> ciFile <> " skips a draft in its if, and a skipped gate counts as passed, so a draft marked ready for review could be queued before its new run reports")
            | not (any (T.isInfixOf ("if: ${{ " <> draftCondition <> " }}")) body) ->
                Fail ("the " <> gateJob <> " job of " <> ciFile <> " has no step that fails it on a draft")
            | otherwise -> Pass
      ),
      ( "the gate lists as skipped on a light pull request the jobs it needs that follow the tier job",
        case lightSkips gateLines of
          Nothing -> Fail (gateFile <> " has no line " <> lightSkipsOpen <> "JOB JOB ..." <> lightSkipsClose <> " listing the jobs a light pull request skips")
          Just listed ->
            let expected = Set.intersection following (Set.fromList gateNeeds)
                found = Set.fromList listed
             in if expected == found
                  then Pass
                  else
                    Fail
                      ( gateFile
                          <> " lists the jobs a light pull request skips differently from the jobs that follow the tier job in "
                          <> ciFile
                          <> " and that the gate needs"
                          <> "; missing: "
                          <> renderNames (Set.toList (Set.difference expected found))
                          <> "; no such job after the tier job: "
                          <> renderNames (Set.toList (Set.difference found expected))
                      )
      )
    ]
  where
    namesNone :: Text -> [Text] -> TestResult
    namesNone what found = if null found then Pass else Fail (what <> ": " <> T.intercalate ", " found)
    renderNames :: [Text] -> Text
    renderNames names = if null names then "none" else T.intercalate ", " names

-- | The lines of a file, or what is wrong with reading it.
readLinesOf :: FilePath -> IO (Either Text [Text])
readLinesOf path = do
  outcome <- try (BS.readFile path)
  pure $ case outcome of
    Left (err :: IOException) -> Left (T.pack path <> " cannot be read: " <> T.pack (displayException err))
    Right bytes -> Right (T.lines (bytesText bytes))

-- | The workflow holds the gate to account for every job, and the script
-- agrees with it on which jobs a light pull request skips.
testCiGate :: IO [Bool]
testCiGate = do
  putStrLn "ci/gate"
  ci <- readLinesOf ciWorkflowPath
  gate <- readLinesOf gateScriptPath
  case (,) <$> ci <*> gate >>= uncurry ciGateChecks of
    Left err -> sequence [runTest "ci.yml and gate.sh can be read for the gate's checks" (Fail err)]
    Right checks -> traverse (uncurry runTest) checks
