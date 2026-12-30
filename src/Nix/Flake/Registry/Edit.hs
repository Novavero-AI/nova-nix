-- | A flake registry's entries read to be changed, changed, and written as a
-- registry file.
--
-- An entry still maps what it did after a change of others.  Whatever else a
-- file holds is not kept, as upstream keeps nothing else.
module Nix.Flake.Registry.Edit
  ( entriesToChange,
    addEntry,
    removeEntry,
    renderRegistry,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Nix.Fetch.Attrs (AttrValue (..), Attrs)
import Nix.Fetch.Input (Input (..), InputContext)
import Nix.Flake.Registry (RegistryEntry (..), flakesMember, readRegistry, registryFileVersion)
import Nix.Json (Json (..), parseJsonBytes, renderIndentedJson, utf8Text, versionMember)

-- | The entries of a registry file that is to be changed, from its bytes, or
-- why it cannot be: writing the entries back would lose something of it that a
-- user may have meant as one.  That is so of a file that a lookup warns of
-- ('readRegistry'), and of one with members of other names and no @flakes@,
-- which a lookup takes for a registry with no entry.  The file is named as the
-- caller gives it.
entriesToChange :: InputContext -> Text -> ByteString -> Either Text [RegistryEntry]
entriesToChange ctx shown bytes = case readRegistry ctx shown bytes of
  (_, warning : _) -> Left warning
  (entries, [])
    | holdsOtherMembers -> Left ("cannot read flake registry '" <> shown <> "': it has no '" <> flakesMember <> "', but other members")
    | otherwise -> Right entries
  where
    holdsOtherMembers = case parseJsonBytes bytes of
      Right (JsonObject members) -> Map.notMember flakesMember members && not (Map.null (Map.delete versionMember members))
      _ -> False

-- | The entries with one more, last, in place of those that map the same
-- input.
addEntry :: RegistryEntry -> [RegistryEntry] -> [RegistryEntry]
addEntry entry entries = removeEntry (reFrom entry) entries ++ [entry]

-- | The entries but those that map the input.  Another input is another
-- entry's even where that entry would map it too: @nixpkgs\/unstable@ stays
-- when @nixpkgs@ goes.
removeEntry :: Input -> [RegistryEntry] -> [RegistryEntry]
removeEntry input = filter ((/= input) . reFrom)

-- | A registry file that holds the entries, byte for byte as upstream writes
-- one: with no final line break, and with null for no entries.  An entry that
-- holds a string that is not UTF-8 is refused, as JSON has no way to write
-- it; none read from a file does.
renderRegistry :: [RegistryEntry] -> Either Text ByteString
renderRegistry entries = document <$> traverse entryJson entries
  where
    document written =
      BC.dropWhileEnd (== '\n') . renderIndentedJson . JsonObject $
        Map.fromList
          [ (flakesMember, if null written then JsonNull else JsonArray written),
            (versionMember, JsonInt (toInteger registryFileVersion))
          ]

-- | An entry's part of the file.
entryJson :: RegistryEntry -> Either Text Json
entryJson entry = do
  from <- attrsJson (inputAttrs (reFrom entry))
  to <- attrsJson (Map.union (reExtraAttrs entry) (inputAttrs (reTo entry)))
  pure . JsonObject $ Map.fromList ([("from", from), ("to", to)] ++ [("exact", JsonBool True) | reExact entry])

-- | An input's attributes as JSON.
attrsJson :: Attrs -> Either Text Json
attrsJson = fmap JsonObject . traverse attrJson
  where
    attrJson value = case value of
      AttrString s -> JsonString <$> utf8Text s
      AttrInt n -> Right (JsonInt (toInteger n))
      AttrBool b -> Right (JsonBool b)
