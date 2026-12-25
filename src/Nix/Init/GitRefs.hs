-- | The branches and tags of a git repository, as its server lists them.
-- They are read from what Git's smart HTTP protocol answers, which takes no
-- clone and counts against no limit of a hosting service's API.
module Nix.Init.GitRefs
  ( refsUrl,
    Refs,
    readRefs,
    branchCommit,
    tagCommit,
    isDefaultBranch,
    isWholeCommit,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isHexDigit)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Numeric (readHex)

-- | Where the server of the repository at a URL lists its refs.
refsUrl :: Text -> Text
refsUrl repository = repository <> "/info/refs?service=git-upload-pack"

-- | The refs of a repository.
data Refs = Refs
  { -- | The commit or the tag object of each ref, by the ref's whole name.
    refObjects :: !(Map ByteString Text),
    -- | The branch that a clone checks out.
    refHead :: !(Maybe ByteString)
  }

-- | The refs of a listing, or nothing where a server answers with something
-- else.  A listing is packets, each a length of four hex digits, which counts
-- itself, and that many bytes, and the first names the service.  A ref's
-- packet is its object, a space and its name, which a newline ends, or in the
-- first of them a NUL and what the server can do.
readRefs :: ByteString -> Maybe Refs
readRefs listing
  | take 1 listed == ["# service=git-upload-pack"] =
      Just
        Refs
          { refObjects = Map.fromListWith (\_ earlier -> earlier) (mapMaybe ref listed),
            refHead = listToMaybe (concatMap headBranches listed)
          }
  | otherwise = Nothing
  where
    listed = map (BC.takeWhile (/= '\n')) (packets listing)
    ref packet
      | BS.length object `elem` objectLengths && BC.all isHexDigit object = Just (name, TE.decodeLatin1 object)
      | otherwise = Nothing
      where
        (object, rest) = BC.break (== ' ') packet
        name = BC.takeWhile (/= '\0') (BS.drop 1 rest)
    headBranches = mapMaybe (BS.stripPrefix ("symref=HEAD:" <> branches)) . BC.words . BS.drop 1 . BC.dropWhile (/= '\0')
    -- SHA-1's and SHA-256's, in hex.
    objectLengths = [40, 64]

-- | The contents of the packets.
packets :: ByteString -> [ByteString]
packets bytes
  | BS.length bytes < lengthDigits = []
  | otherwise = case readHex (BC.unpack (BS.take lengthDigits bytes)) of
      [(size, "")]
        -- A length too short to count itself marks the end of a section and
        -- holds nothing.
        | size < lengthDigits -> packets (BS.drop lengthDigits bytes)
        | otherwise -> BS.take (size - lengthDigits) (BS.drop lengthDigits bytes) : packets (BS.drop size bytes)
      _ -> []
  where
    lengthDigits = 4

branches, tags :: ByteString
branches = "refs/heads/"
tags = "refs/tags/"

-- | The commit that a branch is at.
branchCommit :: Refs -> Text -> Maybe Text
branchCommit refs name = Map.lookup (branches <> TE.encodeUtf8 name) (refObjects refs)

-- | The commit that a tag names.  A tag with a message is an object of its
-- own, and the server lists the commit behind it as another ref.
tagCommit :: Refs -> Text -> Maybe Text
tagCommit refs name = listToMaybe (mapMaybe (`Map.lookup` refObjects refs) [tag <> "^{}", tag])
  where
    tag = tags <> TE.encodeUtf8 name

-- | Whether a clone checks this branch out.
isDefaultBranch :: Refs -> Text -> Bool
isDefaultBranch refs name = refHead refs == Just (TE.encodeUtf8 name)

-- | Whether a name is the whole of a commit's: a SHA-1 in hex.
isWholeCommit :: Text -> Bool
isWholeCommit name = T.length name == sha1Digits && T.all isHexDigit name
  where
    sha1Digits = 40
