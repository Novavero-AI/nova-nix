-- | What a request shows a server to be served: one header, which goes to
-- the server it is for and to no other.
--
-- A transfer follows the redirects it is answered with, and http-client
-- carries a request's headers along to wherever one leads, unless it is told
-- to drop one.  A forge redirects a request for an archive to another host,
-- which has no business with the header, and one for a repository that was
-- renamed to another page of its own, which needs it.  http-client drops a
-- header either on every redirect or where the name of the host is another
-- alone, and with that rule a redirect from https to http would show it to
-- the whole network.  So the header is none of the request's own: the
-- manager holds it ('presenting'), is asked about each request as it goes
-- out, a redirected one included, and puts it on those to the origin of the
-- first one alone.
module Nix.Http.Credential
  ( Credential,
    credentialHeader,
    presenting,
    presentedTo,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower)
import qualified Data.Set as Set
import Data.String (fromString)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.Internal as HTTP (Manager (mModifyRequest))
import Network.HTTP.Types.Header (Header)

-- | A header that holds a secret.
newtype Credential = Credential Header
  deriving (Eq)

-- | The name is hidden as the value is, since a header's name can come from
-- the user, who can put the secret there by mistake.
instance Show Credential where
  showsPrec _ _ = showString "<credential>"

-- | The credential a name and a value make, where they make one header: a
-- name of the characters HTTP names a header with, and a value that is not
-- empty and holds no control character, such as the line break that would
-- begin another header.
credentialHeader :: ByteString -> ByteString -> Maybe Credential
credentialHeader name value
  | BS.null name || BS.null value = Nothing
  | BC.all namesHeader name && not (BC.any isControl value) = Just (Credential (fromString (BC.unpack name), value))
  | otherwise = Nothing
  where
    namesHeader char = isAsciiUpper char || isAsciiLower char || isDigit char || char `BC.elem` "!#$%&'*+-.^_`|~"
    isControl char = char < ' ' || char == '\DEL'

-- | The manager, showing a credential with each request it makes to the
-- origin of the first one, which is given.  It shares its connections with
-- the manager it is made from, which shows nothing.
presenting :: Credential -> HTTP.Request -> HTTP.Manager -> HTTP.Manager
presenting credential firstRequest manager =
  manager {HTTP.mModifyRequest = fmap (presentedTo firstRequest credential) . HTTP.mModifyRequest manager}

-- | A request as it goes out: with the credential where it goes to the
-- origin of the first one, which is given, and otherwise without the header
-- the redirected request took over.  The header is hidden wherever the
-- request is shown.
presentedTo :: HTTP.Request -> Credential -> HTTP.Request -> HTTP.Request
presentedTo firstRequest (Credential header@(name, _)) request =
  request
    { HTTP.requestHeaders = [header | origin request == origin firstRequest] ++ filter ((/= name) . fst) (HTTP.requestHeaders request),
      HTTP.redactHeaders = Set.insert name (HTTP.redactHeaders request)
    }

-- | The server a request goes to: whether it is reached over TLS, its host
-- and its port.
origin :: HTTP.Request -> (Bool, ByteString, Int)
origin request = (HTTP.secure request, BC.map toLower (HTTP.host request), HTTP.port request)
