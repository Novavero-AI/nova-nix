-- | The submodules of a commit, as upstream's git scheme finds them: what
-- the commit's @.gitmodules@ says of each path its tree records as another
-- repository's commit, and the URL each is fetched from.  Everything here
-- is read from what git lists of the commit; git itself is not asked to
-- update a submodule, so what else @.gitmodules@ may say of one counts for
-- nothing.
module Nix.Fetch.Submodule
  ( Submodule (..),
    commitSubmodules,
    isRelativeUrl,
    submoduleUrl,
    submoduleAttrs,
  )
where

import Control.Monad (foldM, guard)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAsciiLower, isAsciiUpper)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Nix.Fetch.Attrs (AttrValue (..), Attrs)
import Nix.Fetch.WorkTree (TreeEntry (..), configEntries, isGitlink)

-- | A submodule of a commit.
data Submodule = Submodule
  { -- | Its path below the tree's root, by its components.
    smPath :: ![ByteString],
    -- | Its URL as @.gitmodules@ spells it, empty where it gives none.
    smUrl :: !ByteString,
    -- | The branch @.gitmodules@ names, empty where it names none.
    smBranch :: !ByteString,
    -- | The commit the tree records, in the hex git writes it in.
    smRevision :: !ByteString
  }
  deriving (Eq, Show)

-- | A commit's submodules, from what @git config -z --list@ writes of its
-- @.gitmodules@ and the entries of its tree: one for each path a submodule
-- is given that the tree records a commit at, in the order of the
-- submodules' names.  A key of any other section counts for nothing.  A
-- path the tree holds anything else at, or nothing, is no submodule, and a
-- commit no path names is left as the empty directory it is.  The first
-- value a key is given counts, and of the submodules given one path, the
-- last.
commitSubmodules :: ByteString -> [TreeEntry] -> [Submodule]
commitSubmodules listed entries =
  [submodule | (place, submodule) <- given, Map.lookup (smPath submodule) lastGiven == Just place]
  where
    given = zip [0 :: Int ..] (mapMaybe named (Map.toAscList settings))
    lastGiven = Map.fromList [(smPath submodule, place) | (place, submodule) <- given]
    settings = Map.fromListWith (\_ first -> first) [(key, fromMaybe BS.empty value) | (key, value) <- configEntries listed]
    commits :: Map [ByteString] ByteString
    commits = Map.fromList [(tePath entry, teObject entry) | entry <- entries, isGitlink (teMode entry)]
    named (key, value) = do
      name <- BS.stripSuffix ".path" key
      guard ("submodule." `BS.isPrefixOf` name)
      let path = canonicalComponents value
          setting suffix = Map.findWithDefault BS.empty (name <> suffix) settings
      Submodule path (setting ".url") (setting ".branch") <$> Map.lookup path commits

-- | A path's components from a tree's root, which a @..@ never leaves.
canonicalComponents :: ByteString -> [ByteString]
canonicalComponents = reverse . foldl' component [] . BS8.split '/'
  where
    component above name
      | name `elem` ["", "."] = above
      | name == ".." = drop 1 above
      | otherwise = name : above

-- | Whether a submodule's URL is relative to its repository's own: one that
-- begins with @.\/@ or @..\/@, a backslash counting as a slash.
isRelativeUrl :: ByteString -> Bool
isRelativeUrl spelled = any (`BS.isPrefixOf` forwardSlashes spelled) ["./", "../"]

-- | The URL a submodule is fetched from, given the one its repository's
-- relative URLs start from, where there is one, as upstream's git library
-- resolves it: a relative one ('isRelativeUrl') is followed from there, and
-- an absolute path or anything with a colon stands as it is.  Any other has
-- no form the library reads, and so none.  A backslash counts as a slash.
submoduleUrl :: Maybe ByteString -> ByteString -> Maybe ByteString
submoduleUrl repositoryUrl spelled
  | isRelativeUrl spelled = repositoryUrl >>= \base -> followed (withSlash base <> url)
  | "/" `BS.isPrefixOf` url || BS8.elem ':' url = Just url
  | otherwise = Nothing
  where
    url = forwardSlashes spelled
    withSlash base
      | BS.null base || "/" `BS.isSuffixOf` base = base
      | otherwise = base <> "/"

-- | A path with each backslash a slash.
forwardSlashes :: ByteString -> ByteString
forwardSlashes = BS8.map (\c -> if c == '\\' then '/' else c)

-- | The attributes of the git input a submodule is fetched as, given its
-- URL and the ref its repository is fetched at, which the branch @.@
-- stands for: its commit, with every ref its repository has, and its own
-- submodules.  The ref only names what a failure speaks of.
submoduleAttrs :: ByteString -> ByteString -> Submodule -> Attrs
submoduleAttrs url repositoryRef submodule =
  Map.fromList $
    [ ("type", AttrString "git"),
      ("url", AttrString url),
      ("rev", AttrString (smRevision submodule)),
      ("submodules", AttrBool True),
      ("allRefs", AttrBool True)
    ]
      ++ case smBranch submodule of
        "" -> []
        "." -> [("ref", AttrString repositoryRef)]
        branch -> [("ref", AttrString branch)]

-- | A path or a URL with its @.@ and @..@ segments followed.  Nothing
-- backs over a root ('splitRoot'), which has no such reading; one with no
-- root keeps each @..@ it cannot follow.
followed :: ByteString -> Maybe ByteString
followed whole = (root <>) . BS.concat . reverse <$> foldM follow [] (segments rest)
  where
    (root, rest) = splitRoot whole
    follow kept segment = case (segmentName segment, kept) of
      (".", _) -> Just kept
      ("..", above : others) | segmentName above /= ".." -> Just others
      ("..", _) | not (BS.null root) -> Nothing
      _ -> Just (segment : kept)
    segmentName = BS8.takeWhile (/= '/')

-- | A path's segments, each with the slash that ends it, runs of slashes
-- counting as one.
segments :: ByteString -> [ByteString]
segments path
  | BS.null path = []
  | otherwise = (if BS.null slashes then name else name <> "/") : segments rest
  where
    (name, onward) = BS8.break (== '/') path
    (slashes, rest) = BS8.span (== '/') onward

-- | The part of a path or a URL that no @..@ backs over, and the rest: the
-- slash an absolute path begins with, after a drive's letter or a network
-- path's server where it has one, or a URL's scheme and its two slashes,
-- with the slash its path begins with where the URL has no host.
splitRoot :: ByteString -> (ByteString, ByteString)
splitRoot path
  | Just server <- BS.stripPrefix "//" path = slashAfter (2 + BS.length (BS8.takeWhile (/= '/') server))
  | "/" `BS.isPrefixOf` path = slashAfter 0
  | BS.length scheme == 1, ":/" `BS.isPrefixOf` afterScheme = slashAfter 2
  | Just address <- BS.stripPrefix "://" afterScheme = BS.splitAt (BS.length scheme + 3 + (if "/" `BS.isPrefixOf` address then 1 else 0)) path
  | otherwise = (BS.empty, path)
  where
    (scheme, afterScheme) = BS8.span (\c -> isAsciiLower c || isAsciiUpper c) path
    slashAfter = (`BS.splitAt` path) . (+ 1)
