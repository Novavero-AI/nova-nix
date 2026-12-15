-- | The family of system nova-nix runs on, for the defaults and conventions
-- that differ between Unix and Windows.
--
-- The defaults that differ between the two, the cache and its key and the
-- users trusted ('Nix.Config.defaultNixConfigFor'), and the parser's reading
-- of a source's line endings ('Nix.Parser.parseNix') take a 'Host' as an
-- argument, so that both systems' values can be computed, and tested, on
-- any system; 'currentHost' names the system this binary runs on.  Code
-- that acts on the system it runs on reads @System.Info.os@ itself.
module Nix.Host
  ( Host (..),
    currentHost,
  )
where

import qualified System.Info

-- | The two families of host whose conventions differ: Windows, and every
-- other system, which nova-nix takes to be POSIX.
data Host = PosixHost | WindowsHost
  deriving (Eq, Show, Enum, Bounded)

-- | The host this binary was built for.
currentHost :: Host
currentHost = case System.Info.os of
  "mingw32" -> WindowsHost
  _ -> PosixHost
