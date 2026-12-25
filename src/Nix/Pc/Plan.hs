{-# LANGUAGE DeriveTraversable #-}

-- | What a PC is to have, as plain data: the files, environment variables,
-- @PATH@ entries and registry values of the signed-in user, and the packages
-- whose programs the user's @PATH@ finds.  The package set makes a plan of a
-- user's own file, and 'readPlan' reads it.  All of a plan is read before any
-- of it is used, and what this nova-nix does not know of is refused by name,
-- since a part that is passed over is a setting the user asked for and did
-- not get.
module Nix.Pc.Plan
  ( -- * Plans
    Plan (..),
    Setting (..),
    FileSource (..),
    About (..),
    noAbout,
    readPlan,

    -- * Packages
    Package (..),
    planPackages,
    programsName,
    programsEntry,
    entryPackage,

    -- * What a plan is about
    Item (..),
    settingItem,
    itemText,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (foldM_, unless)
import Data.Bits (toIntegralSized)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Foldable (for_)
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Json (Json (..), jsonTypeName)
import Nix.Pc.PathList (PathEntry, entryText, pathEntry)
import Nix.Pc.ProfilePath (ProfilePath, foldersAbove, pathText, profilePath)
import Nix.Pc.Registry (RegistryPlace, RegistryValue, dwordValue, expandingValue, placeText, qwordValue, registryPlace, textValue, textsValue, variableName, variablePlace)
import Nix.Store.Path (StoreDir (..), StorePath (spName), defaultStoreDir, parseStorePath, parseStorePathBaseName, storePathBasename)

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

-- | The settings a PC is to have, in the order the plan gives them, each for
-- an item of its own, but that two of its files may both ask for an entry of
-- the @PATH@.  The parameter is what a file's contents are known by.
newtype Plan file = Plan {planSettings :: [Setting file]}
  deriving (Eq, Show, Functor, Foldable, Traversable)

-- | One thing a PC is to have.
data Setting file
  = -- | A file in the profile folder.
    FileSetting !ProfilePath !file
  | -- | A value in the registry, an environment variable among them.
    ValueSetting !RegistryPlace !RegistryValue !About
  | -- | An entry in the user's @PATH@.
    EntrySetting !PathEntry
  | -- | A package whose programs the user's @PATH@ finds.
    PackageSetting !Package
  deriving (Eq, Show, Functor, Foldable, Traversable)

-- | Where the contents of a plan's file come from.
data FileSource
  = -- | A file, by its full path.
    SourcePath !Text
  | -- | The plan itself.
    SourceText !Text
  deriving (Eq, Show)

-- | What the package set knows of a value it gives a name to.
data About = About
  { -- | The name of the option that sets it.
    aboutOption :: !(Maybe Text),
    -- | The word that tells running programs which settings changed.
    aboutArea :: !(Maybe Text)
  }
  deriving (Eq, Show)

-- | What is known of a value that no option names.
noAbout :: About
noAbout = About Nothing Nothing

-- ---------------------------------------------------------------------------
-- Packages
-- ---------------------------------------------------------------------------

-- | A package of a store whose programs a PC is to have.
data Package = Package
  { -- | The derivation that makes it.
    packageDerivation :: !StorePath,
    -- | The output of the derivation that has the programs.
    packageOutput :: !Text,
    -- | Where that output is.
    packagePath :: !StorePath,
    -- | The entry of the @PATH@ that names the folder of the programs.
    packageEntry :: !PathEntry
  }
  deriving (Eq, Show)

-- | The packages of a plan, each once.
planPackages :: Plan file -> [Package]
planPackages plan = nubOrdOn packagePath [package | PackageSetting package <- planSettings plan]

-- | The folder of a package's programs, by its name in the package.
programsName :: Text
programsName = "bin"

-- | What stands between the names of a Windows path.
pathSeparator :: Text
pathSeparator = "\\"

-- | The entry of the @PATH@ that names the folder of the programs of a store
-- path, in a store directory.
programsEntry :: StoreDir -> StorePath -> Either Text PathEntry
programsEntry (StoreDir dir) path =
  pathEntry (T.intercalate pathSeparator [T.replace "/" pathSeparator (T.pack dir), storePathBasename path, programsName])

-- | The store path whose programs an entry of the @PATH@ finds, if it is such
-- an entry.
entryPackage :: PathEntry -> Maybe StorePath
entryPackage entry = case reverse (T.splitOn pathSeparator (entryText entry)) of
  folder : name : _ | folder == programsName -> parseStorePathBaseName name
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- What a plan is about
-- ---------------------------------------------------------------------------

-- | A thing on a PC that a plan can set.
data Item
  = FileItem !ProfilePath
  | ValueItem !RegistryPlace
  | EntryItem !PathEntry
  deriving (Eq, Ord, Show)

-- | The item a setting is for.
settingItem :: Setting file -> Item
settingItem setting = case setting of
  FileSetting path _ -> FileItem path
  ValueSetting place _ _ -> ValueItem place
  EntrySetting entry -> EntryItem entry
  PackageSetting package -> EntryItem (packageEntry package)

-- | An item as a message names it.
itemText :: Item -> Text
itemText item = case item of
  FileItem path -> "the file " <> pathText path
  ValueItem place -> maybe ("the registry value " <> placeText place) ("the variable " <>) (variableName place)
  EntryItem entry -> "the PATH entry " <> entryText entry

-- ---------------------------------------------------------------------------
-- Reading a plan
-- ---------------------------------------------------------------------------

-- | The form of the plans this nova-nix reads.  A change that a nova-nix of
-- today would misread gets another name.
planForm :: Text
planForm = "pc-1"

-- | The plan that a JSON value holds, for packages in a store directory, or
-- the first reason it is none.
readPlan :: StoreDir -> Json -> Either Text (Plan FileSource)
readPlan storeDir value = do
  fields <- objectOf "the plan" value
  form <- maybe (Left "this is no plan for a PC, which pkgs.pc { ... } of nova-pkgs makes") (textOf "the plan's form") (Map.lookup "form" fields)
  unless (form == planForm) $
    Left ("the plan is of the form '" <> form <> "', and this nova-nix reads '" <> planForm <> "'; another version of nova-nix reads it")
  onlyFields "the plan" ["form", "changes"] fields
  settings <- traverse (readSetting storeDir) =<< listOf "the plan's changes" =<< field "the plan" "changes" fields
  foldM_ distinct Map.empty [setting | setting <- settings, not (repeats (settingItem setting))]
  noFileInFile [path | FileSetting path _ <- settings]
  pure (Plan settings)

-- | Whether an item set twice is the same as set once: an entry of the @PATH@
-- has no value for two settings of it to differ in.
repeats :: Item -> Bool
repeats item = case item of
  EntryItem _ -> True
  FileItem _ -> False
  ValueItem _ -> False

-- | Add a setting to those the plan has so far, or refuse a second one for the
-- same item.  Where each of two files comes from is said, since a folder of
-- the user's own makes a file of the plan of each file in it.
distinct :: Map Item (Setting FileSource) -> Setting FileSource -> Either Text (Map Item (Setting FileSource))
distinct seen setting = case Map.lookup item seen of
  Just earlier -> Left ("the plan sets " <> itemText item <> " twice" <> bothSources earlier setting)
  Nothing -> Right (Map.insert item setting seen)
  where
    item = settingItem setting
    bothSources earlier later = case (earlier, later) of
      (FileSetting _ one, FileSetting _ other) -> ", to " <> sourceText one <> " and to " <> sourceText other
      _ -> T.empty
    sourceText source = case source of
      SourcePath path -> "what is in " <> path
      SourceText _ -> "a text"

-- | Refuse a file where another one of the plan has a folder.
noFileInFile :: [ProfilePath] -> Either Text ()
noFileInFile paths = for_ paths $ \path ->
  for_ (find (`Set.member` files) (foldersAbove path)) $ \above ->
    Left ("the plan has a file " <> pathText above <> ", and " <> pathText path <> " inside it")
  where
    files = Set.fromList paths

readSetting :: StoreDir -> Json -> Either Text (Setting FileSource)
readSetting storeDir value = do
  fields <- objectOf "a change of the plan" value
  kind <- textField "a change of the plan" "kind" fields
  case kind of
    "file" -> do
      path <- profilePath =<< textField "a file" "path" fields
      let named = itemText (FileItem path)
      onlyFields named ["kind", "path", "source", "text"] fields
      FileSetting path <$> readSource named fields
    "variable" -> do
      name <- textField "a variable" "name" fields
      place <- variablePlace name
      let named = itemText (ValueItem place)
      onlyFields named ["kind", "name", "value", "expand"] fields
      text <- textField named "value" fields
      expands <- flagField named "expand" fields
      pure (ValueSetting place (if expands then expandingValue text else textValue text) noAbout)
    "pathEntry" -> do
      entry <- pathEntry =<< textField "a PATH entry" "entry" fields
      onlyFields (itemText (EntryItem entry)) ["kind", "entry"] fields
      pure (EntrySetting entry)
    "registry" -> do
      key <- textField "a registry value" "key" fields
      place <- registryPlace key =<< textField ("a value of " <> key) "name" fields
      let named = itemText (ValueItem place)
      onlyFields named ["kind", "key", "name", "type", "value", "option", "area"] fields
      given <- field named "value" fields
      registryValue <- readValue named given =<< textField named "type" fields
      ValueSetting place registryValue <$> readAbout named fields
    "package" -> do
      path <- storePathField "a package" "path" fields
      let named = "the package " <> spName path
      onlyFields named ["kind", "path", "drvPath", "output"] fields
      derivation <- storePathField named "drvPath" fields
      output <- textField named "output" fields
      PackageSetting . Package derivation output path <$> programsEntry storeDir path
    _ -> Left ("the plan has a change of the kind '" <> kind <> "', which this nova-nix does not know; a newer one may")
  where
    storePathField named name fields = do
      text <- textField named name fields
      maybe (Left (named <> "'s " <> name <> " is '" <> text <> "', which is no path of the store")) Right $
        parseStorePath defaultStoreDir text <|> parseStorePath storeDir text

-- | Where a file's contents come from: its @source@ or its @text@, of which
-- it has one.
readSource :: Text -> Map Text Json -> Either Text FileSource
readSource named fields = case (Map.lookup "source" fields, Map.lookup "text" fields) of
  (Just source, Nothing) -> SourcePath <$> textOf (named <> "'s source") source
  (Nothing, Just text) -> SourceText <$> textOf (named <> "'s text") text
  _ -> Left (named <> " needs either a source or a text")

-- | A registry value of the type a plan names.
readValue :: Text -> Json -> Text -> Either Text RegistryValue
readValue named given kind = case kind of
  "string" -> textValue <$> text
  "expandString" -> expandingValue <$> text
  "multiString" -> do
    texts <- traverse (textOf (named <> "'s value")) =<< listOf (named <> "'s value") given
    if any T.null texts
      then Left (named <> " has an empty text in its list, where the registry ends one")
      else Right (textsValue texts)
  "dword" -> dwordValue <$> number "32"
  "qword" -> qwordValue <$> number "64"
  _ -> Left (named <> " is of the type '" <> kind <> "', and this nova-nix knows string, expandString, multiString, dword and qword")
  where
    text = textOf (named <> "'s value") given
    number bits = case given of
      JsonInt n -> maybe (Left (named <> "'s value is not a number of " <> bits <> " bits, from 0 up")) Right (toIntegralSized n)
      other -> Left (named <> "'s value is " <> jsonTypeName other <> ", not a whole number")

readAbout :: Text -> Map Text Json -> Either Text About
readAbout named fields = About <$> given "option" <*> given "area"
  where
    given name = traverse (textOf (named <> "'s " <> name)) (Map.lookup name fields)

-- ---------------------------------------------------------------------------
-- The parts of a JSON value
-- ---------------------------------------------------------------------------

-- | Refuse a field that is not one of these.
onlyFields :: Text -> [Text] -> Map Text Json -> Either Text ()
onlyFields named known fields = for_ (find (`notElem` known) (Map.keys fields)) $ \unknown ->
  Left (named <> " has a field '" <> unknown <> "', which this nova-nix does not know; a newer one may")

field :: Text -> Text -> Map Text Json -> Either Text Json
field named name = maybe (Left (named <> " has no field '" <> name <> "'")) Right . Map.lookup name

textField :: Text -> Text -> Map Text Json -> Either Text Text
textField named name fields = textOf (named <> "'s " <> name) =<< field named name fields

-- | A field that is false where it is not given.
flagField :: Text -> Text -> Map Text Json -> Either Text Bool
flagField named name fields = case Map.lookup name fields of
  Nothing -> Right False
  Just (JsonBool flag) -> Right flag
  Just other -> Left (named <> "'s " <> name <> " is " <> jsonTypeName other <> ", not true or false")

objectOf :: Text -> Json -> Either Text (Map Text Json)
objectOf named value = case value of
  JsonObject fields -> Right fields
  other -> Left (named <> " is " <> jsonTypeName other <> ", not a set")

listOf :: Text -> Json -> Either Text [Json]
listOf named value = case value of
  JsonArray items -> Right items
  other -> Left (named <> " is " <> jsonTypeName other <> ", not a list")

textOf :: Text -> Json -> Either Text Text
textOf named value = case value of
  JsonString text -> Right text
  other -> Left (named <> " is " <> jsonTypeName other <> ", not a string")
