{-# LANGUAGE LambdaCase #-}

-- | What the commands on a profile share: the profile a command works on, the
-- packages it is told to take, and how a profile's failure is reported.
module Command.Profile
  ( chosenProfile,
    packageSelector,
    failProfile,
    generationText,
  )
where

import Command.Session (argumentText, commandLineBytes, failError, failWith, profileLinkPlace, userHome)
import Control.Applicative ((<|>))
import Data.Char (isDigit)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Word (Word64)
import Nix.Cli.Args (PackageMatcher (..), PackageSelection (..), ProfileSelection (..))
import Nix.Config (NixConfig)
import Nix.ErrorText (errorReport)
import Nix.HostPath (absolutePath, hostPathFromBytes, hostPathText)
import Nix.Profile.Generation (GenerationNumber (..), ProfileFailure (..), readProfileEnvironment, resolveDefaultProfile)
import Nix.Profile.Manifest (Conflict (..), ConflictSide (..), Matcher (..), Selector (..), manifestErrorText, regexMatcher)
import Nix.Profile.Tree (buildEnvFailureText)
import Nix.Store.Path (StoreDir (..), defaultStoreDir, parseStorePath)
import Nix.Store.Refusal (StoreRefusal (..))
import qualified System.Directory.OsPath as OsDir
import System.OsPath (OsPath)
import Text.Read (readMaybe)

-- | The profile a profile command works on.  The default profile is
-- resolved first, its directory and its link made when they are missing,
-- whether or not @--profile@ names another, as upstream's
-- @MixDefaultProfile@ resolves it (command.cc); a profile @--profile@ names
-- is made absolute without reading a link (@MixProfile::updateProfile@ in
-- command.cc).
chosenProfile :: NixConfig -> ProfileSelection -> IO OsPath
chosenProfile config selection = do
  env <- readProfileEnvironment userHome >>= either failError pure
  defaulted <- resolveDefaultProfile (profileLinkPlace config) env >>= either failError pure
  case selection of
    DefaultProfile -> pure defaulted
    ProfileAt raw -> do
      bytes <- commandLineBytes "--profile" raw
      path <- maybe (failError "--profile is not valid UTF-8, so it names no Windows path") pure (hostPathFromBytes bytes)
      cwd <- OsDir.getCurrentDirectory
      pure (absolutePath cwd path)

-- | What the packages a command line selects are matched by ('packageMatcher').
packageSelector :: StoreDir -> PackageSelection -> IO Selector
packageSelector storeDir = \case
  AllPackages -> pure SelectAll
  SomePackages matchers -> SelectSome <$> traverse (packageMatcher storeDir) matchers

-- | What one selector matches (the @MixProfileElementMatchers@ constructor in
-- profile.cc): a number is refused, as upstream refuses an index, in words of
-- nova-nix's own, since upstream's say it no longer takes one, which describes
-- upstream's history and not nova-nix's; a store path, in the canonical
-- spelling or the store's own, selects the elements holding it; any other
-- word, the element of that name.  A pattern that does not compile is refused
-- before the profile is read.
packageMatcher :: StoreDir -> PackageMatcher -> IO Matcher
packageMatcher storeDir = \case
  PackagesMatching raw -> do
    regex <- argumentText "--regex" raw
    maybe (failError ("invalid regular expression '" <> regex <> "'")) pure (regexMatcher regex)
  PackageNamed raw -> do
    named <- argumentText "NAME" raw
    case indexNumber raw of
      Just index -> failError ("'nova-nix profile' does not support indices ('" <> T.pack (show index) <> "')")
      Nothing -> pure (maybe (MatchName named) MatchStorePath (parseStorePath storeDir named <|> parseStorePath defaultStoreDir named))
  where
    -- Upstream's string2Int<size_t>: digits after an optional '+', within
    -- 64 bits (util.cc).
    indexNumber arg = do
      value <- case arg of
        '+' : digits -> decimal digits
        digits -> decimal digits
      if value <= toInteger (maxBound :: Word64) then Just value else Nothing
    decimal :: String -> Maybe Integer
    decimal digits
      | not (null digits), all isDigit digits = readMaybe digits
      | otherwise = Nothing

-- | A generation's number, as a message shows it.
generationText :: GenerationNumber -> T.Text
generationText (GenerationNumber n) = T.pack (show n)

-- | A profile's failure in words.  A conflict is upstream's, with
-- nova-nix's commands in its hints (the @BuildEnvFileConflictError@ handler
-- of @CmdProfileAdd::run@ in profile.cc).
profileFailureText :: StoreDir -> ProfileFailure -> T.Text
profileFailureText storeDir failure = case failure of
  ProfileIOFailed reason -> reason
  ManifestFailed path manifestError -> manifestErrorText path manifestError
  NixEnvProfile profile -> "profile " <> quotedPath profile <> " was made by nix-env, whose manifest.nix nova-nix does not read"
  ForeignGeneration profile current ->
    "profile "
      <> quotedPath profile
      <> " is in another store: its current generation, "
      <> quotedPath current
      <> ", is not in the store \""
      <> T.pack (unStoreDir storeDir)
      <> "\"; name that store with --store, or another profile with --profile"
  TreeFailed treeFailure -> buildEnvFailureText treeFailure
  TreeConflict _ (Conflict (ConflictSide existingFile existingName _) (ConflictSide newFile _ newPaths) priority) ->
    T.concat
      [ "An existing package already provides the following file:\n\n  ",
        quotedPath existingFile,
        "\n\nThis is the conflicting file from the new package:\n\n  ",
        quotedPath newFile,
        "\n\nTo remove the existing package:\n\n  nova-nix profile remove ",
        existingName,
        "\n\nThe new package can also be added next to the existing one by assigning a different priority.\nThe conflicting packages have a priority of ",
        T.pack (show priority),
        ".\nTo prioritise the new package:\n\n  nova-nix profile add ",
        T.unwords (Set.toAscList newPaths),
        " --priority ",
        T.pack (show (priority - 1)),
        "\n\nTo prioritise the existing package:\n\n  nova-nix profile add ",
        T.unwords (Set.toAscList newPaths),
        " --priority ",
        T.pack (show (priority + 1)),
        "\n"
      ]
  StoreRefused refusal -> srMessage refusal
  NoSuchGeneration number -> "profile version " <> generationText number <> " does not exist"
  NoOlderGeneration current -> "no profile version older than the current (" <> generationText (fromMaybe (GenerationNumber 0) current) <> ") exists"
  where
    quotedPath path = "\"" <> hostPathText path <> "\""

-- | Fail with a profile's failure as upstream prints an error, under the
-- lines of context it carries ('profileFailureContext').
failProfile :: StoreDir -> ProfileFailure -> IO a
failProfile storeDir failure = failWith (errorReport (profileFailureContext failure) (profileFailureText storeDir failure))

-- | The lines of context a profile's failure is reported under: those a
-- store gave its refusal, and none for any other failure.
profileFailureContext :: ProfileFailure -> [T.Text]
profileFailureContext = \case
  ProfileIOFailed _ -> []
  ManifestFailed _ _ -> []
  NixEnvProfile _ -> []
  ForeignGeneration _ _ -> []
  TreeFailed _ -> []
  TreeConflict _ _ -> []
  StoreRefused refusal -> srTraces refusal
  NoSuchGeneration _ -> []
  NoOlderGeneration _ -> []
