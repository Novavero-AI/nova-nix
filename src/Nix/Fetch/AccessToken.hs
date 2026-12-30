-- | The access tokens the user has with the servers inputs are fetched from
-- (@access-tokens@), and which of them a repository is asked for with.
--
-- A token is a secret.  Nothing here puts one into a message, and showing a
-- value of either type hides it.
module Nix.Fetch.AccessToken
  ( AccessToken,
    tokenBytes,
    AccessTokens,
    parseAccessTokens,
    accessTokenFor,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Foldable (asum)
import Data.List (inits)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

-- | An access token, which is not empty.
newtype AccessToken = AccessToken ByteString
  deriving (Eq)

instance Show AccessToken where
  showsPrec _ _ = showString "<access token>"

-- | A token's bytes, which go into the header a server reads it from and
-- nowhere else.
tokenBytes :: AccessToken -> ByteString
tokenBytes (AccessToken token) = token

-- | Access tokens, each by the place it is for: a host, and the segments of
-- the path below it, none for the whole host, an owner's or one repository's.
-- Of two tokens for one place the first stands, within a value and where a
-- value adds to another, as upstream has it.
newtype AccessTokens = AccessTokens (Map (ByteString, [ByteString]) AccessToken)
  deriving (Eq)

-- | The places are hidden as well: a word written the wrong way round has
-- its token where the place belongs.
instance Show AccessTokens where
  showsPrec _ _ = showString "<access tokens>"

instance Semigroup AccessTokens where
  AccessTokens earlier <> AccessTokens later = AccessTokens (Map.union earlier later)

instance Monoid AccessTokens where
  mempty = AccessTokens Map.empty

-- | The tokens the words of a value give, each a place, an equals sign and
-- the token.  A word with no equals sign gives none, as upstream passes over
-- one.  Neither does one with nothing after its first, where upstream has a
-- token with nothing in it, which no server takes.
parseAccessTokens :: [ByteString] -> AccessTokens
parseAccessTokens = foldMap given
  where
    given word = case BS.uncons <$> BC.break (== '=') word of
      (place, Just (_, token)) | not (BS.null token) -> AccessTokens (Map.singleton (hostAndPath place) (AccessToken token))
      _ -> mempty
    hostAndPath place =
      let (host, below) = BC.break (== '/') place
       in (host, maybe [] (pathSegments . snd) (BS.uncons below))

-- | The token for what a host has below it, by the parts of its path: the
-- one whose place is that host and the longest that begins the path and ends
-- where a segment of it does.  The host is compared as it is, so nothing in
-- it is taken for a path.
accessTokenFor :: AccessTokens -> ByteString -> [ByteString] -> Maybe AccessToken
accessTokenFor (AccessTokens tokens) host path =
  asum [Map.lookup (host, place) tokens | place <- reverse (inits (concatMap pathSegments path))]

-- | The segments of a path below a host.  A slash may be spelled @%2F@, as
-- the owner of a GitLab repository below a group's subgroup may be, so the
-- owner has the same tokens however it and their places are spelled.
pathSegments :: ByteString -> [ByteString]
pathSegments path = foldr (concatMap . splitOn) [path] ["/", "%2F", "%2f"]

-- | The parts of some bytes around each separator.
splitOn :: ByteString -> ByteString -> [ByteString]
splitOn separator bytes = case BS.breakSubstring separator bytes of
  (part, rest)
    | BS.null rest -> [part]
    | otherwise -> part : splitOn separator (BS.drop (BS.length separator) rest)
