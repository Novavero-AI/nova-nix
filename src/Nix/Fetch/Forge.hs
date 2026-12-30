-- | The forges an input may name a repository of by its owner and its name:
-- GitHub, GitLab and SourceHut.  Such an input is fetched as the archive
-- the forge makes of a commit, over HTTP and with no git, and one that
-- names a ref, or nothing, has its commit asked of the forge first.  This
-- module says which pages are read, what each means and what the forge is
-- shown to serve a private repository, and is given how a page is read.
module Nix.Fetch.Forge
  ( Forge (..),
    ForgeRepository (..),
    forgeRepository,
    forgeCredential,
    Commit,
    commitFromDigest,
    commitRevision,
    archiveUrl,
    refCommit,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.Trans (lift)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.Fetch.AccessToken (AccessTokens, accessTokenFor, tokenBytes)
import Nix.Fetch.Attrs (AttrValue (..))
import Nix.Fetch.Input (Input (..), Scheme (..))
import Nix.Fetch.Url (percentEncode)
import Nix.Hash (bytesToHexText, hexToBytes)
import Nix.Http.Credential (Credential, credentialHeader)
import Nix.Json (Json (..), jsonText, parseJsonBytes)

-- ---------------------------------------------------------------------------
-- Repositories
-- ---------------------------------------------------------------------------

-- | A forge, by how it serves a repository.
data Forge = GitHub | GitLab | SourceHut
  deriving (Eq, Show)

-- | A repository of a forge.
data ForgeRepository = ForgeRepository
  { frForge :: !Forge,
    -- | The host that serves it, the forge's own unless the input names
    -- another.
    frHost :: !ByteString,
    frOwner :: !ByteString,
    frName :: !ByteString
  }
  deriving (Eq, Show)

-- | The repository an input names, where the input is a forge's.  An input
-- read from a URL or from attributes has an owner and a name.
forgeRepository :: Input -> Maybe ForgeRepository
forgeRepository input = do
  forge <- case inputScheme input of
    Just SchemeGitHub -> Just GitHub
    Just SchemeGitLab -> Just GitLab
    Just SchemeSourceHut -> Just SourceHut
    _ -> Nothing
  ForgeRepository forge (fromMaybe (ownHost forge) (text "host")) <$> text "owner" <*> text "repo"
  where
    text name = case Map.lookup name (inputAttrs input) of
      Just (AttrString value) -> Just value
      _ -> Nothing

-- | The host a forge's inputs mean when they name none.
ownHost :: Forge -> ByteString
ownHost forge = case forge of
  GitHub -> "github.com"
  GitLab -> "gitlab.com"
  SourceHut -> "git.sr.ht"

-- ---------------------------------------------------------------------------
-- Private repositories
-- ---------------------------------------------------------------------------

-- | What a forge is shown to serve a repository, where the user has an
-- access token for it ('accessTokenFor'), and what to warn the user of.
--
-- GitHub's and SourceHut's tokens are of one kind.  GitLab has several, each
-- with a header of its own, so a token for it says its kind before a colon:
-- @OAuth2@, @PAT@ for a personal access token, or the name of the header
-- itself, as @JOB-TOKEN@ is.  That last is warned of, as upstream warns of
-- it, since it can be a kind spelled wrong.
--
-- A warning names the host alone.  Upstream's shows what stands before the
-- colon, which is the whole of a token whose kind was left out.
forgeCredential :: AccessTokens -> ForgeRepository -> ([Text], Maybe Credential)
forgeCredential tokens repository =
  maybe ([], Nothing) (shown . tokenBytes) (accessTokenFor tokens (frHost repository) [frOwner repository, frName repository])
  where
    shown token = case frForge repository of
      GitHub -> recognized [] (authorization "token" token)
      SourceHut -> recognized [] (authorization "Bearer" token)
      GitLab -> case BS.uncons <$> BC.break (== ':') token of
        (kind, Just (_, secret)) | not (BS.null secret) -> case kind of
          "OAuth2" -> recognized [] (authorization "Bearer" secret)
          "PAT" -> recognized [] (credentialHeader "Private-Token" secret)
          _ -> recognized ["Unrecognized GitLab token type for host '" <> host <> "'"] (credentialHeader kind secret)
        _ -> unrecognized
    authorization scheme secret = credentialHeader "Authorization" (scheme <> " " <> secret)
    recognized warnings = maybe unrecognized (\credential -> (warnings, Just credential))
    unrecognized = (["Unrecognized access token for host '" <> host <> "'"], Nothing)
    host = TE.decodeUtf8Lenient (frHost repository)

-- ---------------------------------------------------------------------------
-- Commits and their archives
-- ---------------------------------------------------------------------------

-- | A commit, by its SHA-1 in lower-case hex, which is all of it that goes
-- into a URL.
newtype Commit = Commit ByteString
  deriving (Eq, Show)

-- | The commit of a digest, where it is as long as a SHA-1.
commitFromDigest :: ByteString -> Maybe Commit
commitFromDigest digest
  | BS.length digest == sha1Bytes = Just (Commit (TE.encodeUtf8 (bytesToHexText digest)))
  | otherwise = Nothing
  where
    sha1Bytes = 20

-- | A commit as a revision is written: its SHA-1 in lower-case hex.
commitRevision :: Commit -> ByteString
commitRevision (Commit hex) = hex

-- | The commit a forge's answer spells in hex.
commitFromHex :: Text -> Maybe Commit
commitFromHex hex = hexToBytes hex >>= commitFromDigest

-- | The URL of the archive a forge makes of a commit, given what the forge
-- is shown.  A GitHub at a host of its own is asked for it through its API,
-- and a GitLab always is.  GitHub itself is asked through its API only where
-- it is shown a credential, which its page for everyone does not read: the
-- API answers few requests an hour without one.
archiveUrl :: Maybe Credential -> ForgeRepository -> Commit -> ByteString
archiveUrl credential repository (Commit commit) = case frForge repository of
  GitHub
    | frHost repository == ownHost GitHub, isNothing credential -> archivePage
    | otherwise -> gitHubApi repository ["tarball", commit]
  GitLab -> pageOf (frHost repository) (gitLabApi repository ++ ["archive.tar.gz"]) <> "?sha=" <> commit
  SourceHut -> archivePage
  where
    archivePage = repositoryPage repository ["archive", commit <> ".tar.gz"]

-- ---------------------------------------------------------------------------
-- Pages
-- ---------------------------------------------------------------------------

-- | The URL of a page of a host, by its path's segments.
pageOf :: ByteString -> [ByteString] -> ByteString
pageOf host segments = "https://" <> BC.intercalate "/" (host : segments)

-- | The URL of a page below a repository's own.
repositoryPage :: ForgeRepository -> [ByteString] -> ByteString
repositoryPage repository segments = pageOf (frHost repository) (repositoryPath repository ++ segments)

-- | The path of a repository, its owner and its name each escaped to one
-- segment.
repositoryPath :: ForgeRepository -> [ByteString]
repositoryPath repository = map (percentEncode BS.empty) [frOwner repository, frName repository]

-- | The URL of a page of a repository's part of GitHub's API, which has a
-- host of its own at GitHub itself and is below the host's path elsewhere.
gitHubApi :: ForgeRepository -> [ByteString] -> ByteString
gitHubApi repository segments
  | frHost repository == ownHost GitHub = pageOf ("api." <> frHost repository) ("repos" : path)
  | otherwise = pageOf (frHost repository) (["api", "v3", "repos"] ++ path)
  where
    path = repositoryPath repository ++ segments

-- | The path of a repository's part of GitLab's API, which takes the owner
-- and the name as one segment.  An owner that is a group and the groups
-- below it may have a slash or @%2F@ between them, so a percent sign of the
-- owner's is kept as it is.
gitLabApi :: ForgeRepository -> [ByteString]
gitLabApi repository = ["api", "v4", "projects", percentEncode "%" (frOwner repository) <> "%2F" <> percentEncode BS.empty (frName repository), "repository"]

-- ---------------------------------------------------------------------------
-- The commit of a ref
-- ---------------------------------------------------------------------------

-- | The commit a ref names, asked of a forge, the ref @HEAD@ that of the
-- repository's default branch, or why the forge names none.  Given how a
-- page is read and the input as an error names it.
--
-- GitHub and GitLab are asked for one page of their APIs, and SourceHut for
-- the list of refs git reads over HTTP, after the page that says what
-- @HEAD@ is.  A ref is escaped in a page's URL but for its slashes, so a
-- @#@ or a @?@ in one is part of its name.
refCommit :: (Monad m) => (ByteString -> m ByteString) -> Text -> ForgeRepository -> ByteString -> m (Either Text Commit)
refCommit readPage shown repository ref = case frForge repository of
  GitHub -> gitHubCommit <$> readPage (gitHubApi repository ["commits", escaped])
  GitLab -> gitLabCommit <$> readPage (pageOf (frHost repository) (gitLabApi repository ++ ["commits"]) <> "?ref_name=" <> escaped)
  SourceHut -> runExceptT $ do
    names <- case ref of
      "HEAD" -> pure <$> (repositoryFile ["HEAD"] >>= orRefuse "resolve HEAD ref" . headTarget)
      _ -> pure ["refs/heads/" <> ref, "refs/tags/" <> ref]
    repositoryFile ["info", "refs"] >>= orRefuse "find ref" . listedCommit names
  where
    escaped = percentEncode "/" ref
    repositoryFile = lift . readPage . repositoryPage repository
    orRefuse what = ExceptT . pure . maybe (Left ("in '" <> shown <> "', couldn't " <> what <> " '" <> TE.decodeUtf8Lenient ref <> "'")) Right

-- | The commit GitHub's API describes.
gitHubCommit :: ByteString -> Either Text Commit
gitHubCommit page = case parseJsonBytes page of
  Right (JsonObject commit) | Just found <- memberCommit "sha" commit -> Right found
  _ -> Left (unexpectedFrom "GitHub")

-- | The first commit GitLab's API lists, the ref's own.
gitLabCommit :: ByteString -> Either Text Commit
gitLabCommit page = case parseJsonBytes page of
  Right (JsonArray (JsonObject commit : _)) | Just found <- memberCommit "id" commit -> Right found
  Right (JsonArray []) -> Left "No commits returned by GitLab API -- does the git ref really exist?"
  Right other -> Left (unexpectedFrom "GitLab" <> ": " <> jsonText other)
  Left _ -> Left (unexpectedFrom "GitLab")

-- | The commit a member of a JSON object spells.
memberCommit :: Text -> Map Text Json -> Maybe Commit
memberCommit name members = case Map.lookup name members of
  Just (JsonString hex) -> commitFromHex hex
  _ -> Nothing

-- | The refusal of an answer that is not what a forge's API gives.
unexpectedFrom :: Text -> Text
unexpectedFrom forge = "Unexpected response received from " <> forge

-- | The ref a repository's @HEAD@ file names, on its first line.
headTarget :: ByteString -> Maybe ByteString
headTarget contents = case BC.lines contents of
  line : _ -> named =<< BC.stripPrefix "ref:" line
  [] -> Nothing
  where
    named rest = case BC.takeWhile (not . isBlank) (BC.dropWhile isBlank rest) of
      "" -> Nothing
      ref -> Just ref
    -- A name may hold any byte past ASCII, a no-break space's among them.
    isBlank = (`elem` (" \t\r" :: String))

-- | The commit of the first ref listed that has one of the names.
listedCommit :: [ByteString] -> ByteString -> Maybe Commit
listedCommit names listing = find ((`elem` names) . snd) (mapMaybe listedRef (BC.lines listing)) >>= commitFromHex . TE.decodeUtf8Lenient . fst

-- | A commit and the ref that names it, from a line of the list of refs.
listedRef :: ByteString -> Maybe (ByteString, ByteString)
listedRef line = case BC.split '\t' line of
  [commit, name] -> Just (commit, name)
  _ -> Nothing
