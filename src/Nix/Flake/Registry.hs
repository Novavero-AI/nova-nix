-- | Flake registries as upstream reads and consults them (registry.cc at
-- 2.36.0): where they are, what a registry file holds, and the input a
-- flake reference names once every registry has been consulted.
module Nix.Flake.Registry
  ( -- * Registries
    RegistrySource (..),
    globalRegistrySource,
    RegistryEntry (..),
    readRegistry,

    -- * Lookup
    lookupInRegistries,
    showInput,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Int (Int32)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Eval.Policy (PathRules (..))
import Nix.Fetch.Attrs (AttrValue (..), Attrs, maybeStrAttr)
import Nix.Fetch.Input (Input (..), InputContext, Scheme (..), inputFromAttrs, inputToUrlString)
import Nix.Fetch.Url (bytesToTextLossy, isAbsoluteHostPath, runChecked)
import Nix.HostPath (hostPathFromBytes)
import Nix.Json (Json (..), jsonTypeName, parseJsonBytes, refusalText)
import System.OsPath (OsPath)

-- | Where a flake registry is read from.  Upstream consults the user's,
-- then the system's, then the global one the @flake-registry@ setting
-- names (@getRegistries@ in registry.cc), and a caller lists them in that
-- order.
data RegistrySource
  = -- | A registry file: the user's, the system's, or a global one the
    -- setting names by an absolute path.  One that is not there holds
    -- no entry.
    RegistryFile !OsPath
  | -- | The global registry at a URL, which upstream downloads whenever it
    -- consults the registries; its download failing fails the lookup.
    RegistryUrl !Text
  deriving (Eq, Show)

-- | The global registry the @flake-registry@ setting names under the
-- rules, as upstream's @getGlobalRegistry@ reads it: none when the
-- setting is empty, the file at an absolute path (@isAbsolute@, a leading
-- @\/@ on POSIX), and anything else a URL it downloads.  On Windows a
-- path with a drive and a separator is absolute, and one rooted at a
-- separator with no drive, which names the current drive's root, is read
-- as a file too: nova-nix's path values take it so, and no URL begins
-- with a separator, so a download of it could only fail.
globalRegistrySource :: PathRules -> ByteString -> Maybe RegistrySource
globalRegistrySource rules setting
  | BS.null setting = Nothing
  | namesFile, Just path <- hostPathFromBytes setting = Just (RegistryFile path)
  | otherwise = Just (RegistryUrl (bytesToTextLossy setting))
  where
    namesFile = isAbsoluteHostPath rules setting || (rules == WindowsPaths && rootedAtSeparator)
    rootedAtSeparator = maybe False ((`elem` ("/\\" :: String)) . fst) (BC.uncons setting)

-- | One registry entry: the input it maps, the one it maps it to, the
-- attributes set aside from that one (its @dir@), and whether it maps
-- that input alone or also one that adds a @ref@ or a @rev@ to it.
data RegistryEntry = RegistryEntry
  { reFrom :: !Input,
    reTo :: !Input,
    reExtraAttrs :: !Attrs,
    reExact :: !Bool
  }
  deriving (Eq, Show)

-- | A registry's entries from its file's bytes, with the warnings reading
-- them gave, as upstream's @Registry::read@ reads them through nlohmann's
-- JSON (registry.cc): the document's @version@ (@json.value("version", 0)@,
-- a number or a Boolean converted to a C @int@ as nlohmann converts one,
-- an integer wrapped to 32 bits) must be 2; its @flakes@, an array, an
-- object's members, a missing or null one none, or any other value read
-- as one entry, each map the input @from@'s attributes name
-- (@jsonToAttrs@) to the one @to@'s do, the @dir@ of @to@ set aside, and
-- @exact@ is a Boolean.  The entries read before a refusal are kept, as
-- upstream keeps them; nlohmann's refusals are warned of as
-- @cannot parse@ and upstream's own as @cannot read@.  The registry is
-- named in a warning as the caller gives it.
readRegistry :: InputContext -> Text -> ByteString -> ([RegistryEntry], [Text])
readRegistry ctx shown bytes = case parseJsonBytes bytes of
  Left refusal -> ([], [cannotParse (refusalText refusal)])
  Right document -> case registryVersion document of
    Left typeError -> ([], [cannotParse typeError])
    Right 2 -> readEntries [] (entriesOf (member "flakes" document))
    Right version -> ([], [cannotRead ("flake registry '" <> shown <> "' has unsupported version " <> T.pack (show version))])
  where
    cannotParse reason = "cannot parse flake registry '" <> shown <> "': " <> reason
    cannotRead reason = "cannot read flake registry '" <> shown <> "': error: " <> reason
    readEntries done [] = (reverse done, [])
    readEntries done (flake : rest) = case readEntry flake of
      Right entry -> readEntries (entry : done) rest
      Left warning -> (reverse done, [warning])
    -- In upstream's order: to's attributes, then from's input, to's input,
    -- and exact last.
    readEntry flake = do
      fields <- either (Left . cannotParse) Right (indexable flake)
      toAttrs <- jsonToAttrs (Map.findWithDefault JsonNull "to" fields)
      fromAttrs <- jsonToAttrs (Map.findWithDefault JsonNull "from" fields)
      from <- asInput fromAttrs
      to <- asInput (Map.delete "dir" toAttrs)
      exact <- case Map.lookup "exact" fields of
        Nothing -> Right False
        Just (JsonBool b) -> Right b
        Just other -> Left (cannotParse (typeError302 "boolean" other))
      pure (RegistryEntry from to (Map.filterWithKey (\name _ -> name == "dir") toAttrs) exact)
    jsonToAttrs value = traverse attrValue (Map.fromList (items value))
    attrValue (JsonInt n) = Right (AttrInt (fromInteger n))
    attrValue (JsonFloat d) = Right (AttrInt (fromInteger (truncate d)))
    attrValue (JsonString s) = Right (AttrString (TE.encodeUtf8 s))
    attrValue (JsonBool b) = Right (AttrBool b)
    attrValue _ = Left (cannotRead "unsupported input attribute type in lock file")
    asInput attrs = either (Left . cannotRead) Right (fst (runChecked (inputFromAttrs ctx attrs)))

-- | @json.value("version", 0)@: an object's @version@ as a C @int@, 0 when
-- it has none, as nlohmann converts a value to one with @static_cast@: an
-- integer wrapped to 32 bits, two's complement, so 4294967298 is 2; a
-- fraction truncated toward zero, then wrapped the same way, where C++
-- leaves one past an @int@'s range undefined; and a Boolean 0 or 1.  Any
-- other value, or a document that is no object, is nlohmann's
-- @type_error@.
registryVersion :: Json -> Either Text Int32
registryVersion (JsonObject fields) = case Map.lookup "version" fields of
  Nothing -> Right 0
  Just (JsonInt n) -> Right (fromInteger n)
  Just (JsonFloat d) -> Right (fromInteger (truncate d))
  Just (JsonBool b) -> Right (if b then 1 else 0)
  Just other -> Left (typeError302 "number" other)
registryVersion document = Left ("[json.exception.type_error.306] cannot use value() with " <> jsonTypeName document)

-- | nlohmann's refusal of a value read as another type.
typeError302 :: Text -> Json -> Text
typeError302 expected value = "[json.exception.type_error.302] type must be " <> expected <> ", but is " <> jsonTypeName value

-- | An object's member by name, null when it has none, as nlohmann's
-- @operator[]@ on an object gives it.
member :: Text -> Json -> Json
member name (JsonObject fields) = Map.findWithDefault JsonNull name fields
member _ _ = JsonNull

-- | The values a range-for over a JSON value visits: an array's elements,
-- an object's members' values, none for null, and any other value itself.
entriesOf :: Json -> [Json]
entriesOf value = case value of
  JsonNull -> []
  JsonArray elements -> elements
  JsonObject fields -> Map.elems fields
  other -> [other]

-- | An entry's members, as nlohmann's @operator[]@ with a name reads
-- them: an object's, none for null, which it makes an object, and any
-- other value refused.
indexable :: Json -> Either Text (Map.Map Text Json)
indexable (JsonObject fields) = Right fields
indexable JsonNull = Right Map.empty
indexable other = Left ("[json.exception.type_error.305] cannot use operator[] with a string argument with " <> jsonTypeName other)

-- | What @items()@ visits: an object's members, an array's elements under
-- their indices, none for null, and any other value once under an empty
-- name.
items :: Json -> [(Text, Json)]
items value = case value of
  JsonNull -> []
  JsonObject fields -> Map.toList fields
  JsonArray elements -> zip (map (T.pack . show) [0 :: Int ..]) elements
  other -> [("", other)]

-- | The input a flake reference's input names once every registry has
-- been consulted, as upstream's @lookupInRegistries@ consults them
-- (registry.cc): the first entry, in registry order, that maps the input
-- replaces it, and the consulting starts again; an entry not marked exact
-- also maps the input with a @ref@ or @rev@ its @from@ lacks, which the
-- replacement then takes, as its scheme takes them.  An input still
-- indirect once no entry maps it is refused, as one replaced more than a
-- hundred times is.  Registries apply to a direct input too.  The @dir@
-- the last replacing entry set aside must be a string, as
-- @FlakeRef::resolve@ reads it; a search path entry uses no @dir@.
lookupInRegistries :: PathRules -> [[RegistryEntry]] -> Input -> Either Text Input
lookupInRegistries rules registries = go (1 :: Int) Map.empty
  where
    go pass extra input
      | pass > 100 = shown input >>= \text -> Left ("cycle detected in flake registry for '" <> text <> "'")
      | otherwise = case firstMatch input (concat registries) of
          Just (mapped, extra') -> mapped >>= go (pass + 1) extra'
          Nothing
            | inputScheme input == Just SchemeIndirect -> shown input >>= \text -> Left ("cannot find flake '" <> text <> "' in the flake registries")
            | otherwise -> input <$ fst (runChecked (maybeStrAttr "dir" extra))
    firstMatch _ [] = Nothing
    firstMatch input (entry : rest)
      | reExact entry = if reFrom entry == input then Just (Right (reTo entry), reExtraAttrs entry) else firstMatch input rest
      | contains (reFrom entry) input =
          Just (applyOverrides rules (override "ref" (reFrom entry) input) (override "rev" (reFrom entry) input) (reTo entry), reExtraAttrs entry)
      | otherwise = firstMatch input rest
    -- An input's attribute for the replacement to take, when the entry's
    -- input has none of its own.
    override name from input
      | isJust (attr name from) = Nothing
      | otherwise = attr name input
    attr name input = case Map.lookup name (inputAttrs input) of
      Just (AttrString value) -> Just value
      _ -> Nothing
    -- Upstream's Input::contains: the same input, or the same once the
    -- other's ref and rev are dropped.
    contains from input = from == input || from == input {inputAttrs = Map.delete "ref" (Map.delete "rev" (inputAttrs input))}
    shown = showInput rules

-- | An input with a @ref@ and a @rev@ set, as upstream's schemes set them
-- (@applyOverrides@): an indirect or Mercurial input takes both; a Git
-- input takes both, and is refused with a commit hash and no branch or
-- tag name; a GitHub, GitLab or SourceHut input takes either, dropping
-- the other it had, and is refused given both; a path, tarball or file
-- input, and one of a scheme nova-nix does not know, is refused given
-- either, the @ref@ first.
applyOverrides :: PathRules -> Maybe ByteString -> Maybe ByteString -> Input -> Either Text Input
applyOverrides rules ref rev input = case inputScheme input of
  Just scheme
    | scheme `elem` [SchemeIndirect, SchemeMercurial] -> Right overridden
    | scheme == SchemeGit -> case (attr "ref" overridden, attr "rev" overridden) of
        (Nothing, Just _) -> showInput rules overridden >>= \text -> Left ("Git input '" <> text <> "' has a commit hash but no branch/tag name")
        _ -> Right overridden
    | scheme `elem` [SchemeGitHub, SchemeGitLab, SchemeSourceHut] -> case (ref, rev) of
        (Just r, Just h) -> showInput rules input >>= \text -> Left ("cannot apply both a commit hash (" <> bytesToTextLossy h <> ") and a branch/tag name ('" <> bytesToTextLossy r <> "') to input '" <> text <> "'")
        (Just r, Nothing) -> Right (replacing "ref" r "rev")
        (Nothing, Just h) -> Right (replacing "rev" h "ref")
        (Nothing, Nothing) -> Right input
  _
    | Just value <- ref -> showInput rules input >>= \text -> Left ("don't know how to set branch/tag name of input '" <> text <> "' to '" <> bytesToTextLossy value <> "'")
    | Just value <- rev -> showInput rules input >>= \text -> Left ("don't know how to set revision of input '" <> text <> "' to '" <> bytesToTextLossy value <> "'")
    | otherwise -> Right input
  where
    overridden = input {inputAttrs = set "ref" ref (set "rev" rev (inputAttrs input))}
    replacing name value dropped = input {inputAttrs = Map.insert name (AttrString value) (Map.delete dropped (inputAttrs input))}
    set name = maybe id (Map.insert name . AttrString)
    attr name i = case Map.lookup name (inputAttrs i) of
      Just (AttrString value) -> Just value
      _ -> Nothing

-- | An input as upstream's @Input::to_string@ shows it: its URL, or, for
-- an input of a scheme nova-nix does not know, upstream's refusal to show
-- it.
showInput :: PathRules -> Input -> Either Text Text
showInput rules input = bytesToTextLossy <$> fst (runChecked (inputToUrlString rules [] input))
