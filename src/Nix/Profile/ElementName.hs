-- | The name a profile gives an element a flake made: a short one, read
-- off the element's flake URL, that @profile remove@ takes.
--
-- The rules are upstream's, in its order.  A flake's directory in its tree
-- is a name as it is, slashes and all.  Of the rest of the URL only
-- letters, digits, @_@ and @-@ make a name, so a repository called
-- @tool.nix@ gives none, and a branch that follows it in the URL gives its
-- own, as the last part of the path.
module Nix.Profile.ElementName
  ( flakeElementName,
  )
where

import Control.Monad (guard, mfilter)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Foldable (asum)
import Data.List (unsnoc)
import qualified Data.Map.Strict as Map
import qualified Data.Text.Encoding as TE
import Nix.Fetch.Input (Scheme (..), schemeName)
import Nix.Fetch.Url (ParsedUrl (..))

-- | The name of the element a flake URL installs, the URL's fragment being
-- the attribute the element was taken from and the outputs it was asked
-- for: the flake's directory in its tree, else the attribute's own name,
-- else the forge's repository, else the last part of the URL's path.
-- 'Nothing' where none of them gives a name.
flakeElementName :: ParsedUrl -> Maybe ByteString
flakeElementName url =
  asum
    [ -- An empty directory is the tree's root, and upstream takes it out of
      -- a flake's URL before it reads a name off one.
      mfilter (not . BS.null) (Map.lookup "dir" (urlQuery url)),
      attributeName (urlFragment url),
      guard (urlScheme url `elem` forgeSchemes) *> repositoryName path,
      lastPartName path
    ]
  where
    -- A slash a segment holds encoded parts it here, as it does upstream.
    path = BC.split '/' (BS.intercalate "/" (urlPath url))

-- | The last part of an attribute path, whatever outputs follow it after a
-- @^@.  A default package's attribute says nothing of what it is, so
-- @packages.SYSTEM.default@ and @defaultPackage.SYSTEM@ give none.
attributeName :: ByteString -> Maybe ByteString
attributeName fragment = do
  let parts = BC.split '.' (BC.takeWhile (/= '^') fragment)
  (set, name) <- unsnoc parts
  guard (all isName parts && name /= "default" && set /= ["defaultPackage"])
  pure name

-- | The repository a forge's URL names after its owner.
repositoryName :: [ByteString] -> Maybe ByteString
repositoryName path = case path of
  owner : repository : _ | isName owner && isName repository -> Just repository
  _ -> Nothing

-- | The last part of a path of more than one.
lastPartName :: [ByteString] -> Maybe ByteString
lastPartName path = case unsnoc path of
  Just (_ : _, name) | isName name -> Just name
  _ -> Nothing

-- | The schemes whose URLs begin with an owner and a repository.
forgeSchemes :: [ByteString]
forgeSchemes = map (TE.encodeUtf8 . schemeName) [SchemeGitHub, SchemeGitLab, SchemeSourceHut]

-- | Whether a part of a URL can be a name.
isName :: ByteString -> Bool
isName part = not (BS.null part) && BC.all nameChar part
  where
    nameChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-'
