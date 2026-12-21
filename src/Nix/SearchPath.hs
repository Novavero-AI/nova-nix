-- | The lookup path: the entries @\<name\>@ is resolved in, and
-- @builtins.nixPath@ lists.
--
-- It is built as upstream Nix builds it, with one default entry more on
-- Windows.  Under @pure-eval@ it is empty.  Otherwise it holds, in this
-- order:
--
-- 1. the @-I@ entries ('lpIncludes'), each as it is given;
--
-- 2. the entries of the @nix-path@ setting.  @nix.conf@ and @NIX_CONFIG@
--    give it entries ('lpConfigured'); a set @NIX_PATH@, an empty one
--    included, replaces them ('lpVariable'), the configuration's
--    @nix-path@ and @extra-nix-path@ both giving way to it; then the
--    command line's @--nix-path@, which replaces the setting, and
--    @--extra-nix-path@, which adds to it, each as it is given
--    ('lpFlags');
--
-- 3. unless @restrict-eval@ is on, the default entries: the user's
--    channels, @nixpkgs=@ root's @nixpkgs@ channel and root's channels
--    directory, each only where it exists ('lpDefaults',
--    'defaultEntries'); then the entries the host adds
--    ('hostDefaultEntries'), which on Windows name the nova-pkgs package
--    set.
--
-- The entries are bytes, as upstream's are: a setting's value is cut
-- into entries at whitespace ('Nix.Config.configTokens'), and @NIX_PATH@
-- at its colons and, on POSIX, at whitespace ('Nix.Builtins.splitNixPath').
-- 'lookupPathEntries' assembles them from their sources and the
-- evaluation's policy and does nothing else; reading the sources is the
-- caller's.
module Nix.SearchPath
  ( -- * The lookup path
    LookupPathSources (..),
    lookupPathEntries,
    usesDefaultEntries,

    -- * The nix-path setting
    NixPathFlag (..),
    nixPathSetting,

    -- * The default entries
    DefaultEntry (..),
    defaultEntries,
    existingDefaultEntries,
    rootChannelsDirectory,
    readDefaultNixPath,
    hostDefaultEntries,
  )
where

import Control.Monad (filterM)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Nix.Builtins (splitNixPath)
import Nix.Config (configTokens)
import Nix.Eval.Policy (EvalPolicy (..))
import Nix.Host (Host (..))
import Nix.HostPath (asciiPath, hostPathBytes)
import Nix.Profile.Generation (ProfileLinkPlace, readDefaultExpressionDirectory)
import Nix.StateDir (readSystemStateDirectory)
import qualified System.Directory.OsPath as OsDir
import System.OsPath (OsPath, (</>))

-- ---------------------------------------------------------------------------
-- The lookup path
-- ---------------------------------------------------------------------------

-- | Where each part of the lookup path comes from, each as its bytes.
data LookupPathSources = LookupPathSources
  { -- | The @-I@ values, in the order given.
    lpIncludes :: ![ByteString],
    -- | The entries of @nix-path@ that @nix.conf@ and @NIX_CONFIG@ gave
    -- ('Nix.Config.ncNixPath').
    lpConfigured :: ![ByteString],
    -- | @NIX_PATH@, none when it is unset.  An empty value is a value.
    lpVariable :: !(Maybe ByteString),
    -- | The flags that set @nix-path@, in the order given.
    lpFlags :: ![NixPathFlag ByteString],
    -- | The default entries that exist ('readDefaultNixPath').
    lpDefaults :: ![ByteString]
  }
  deriving (Eq, Show)

-- | The lookup path an evaluation on the host under the policy has: none
-- when it is pure, otherwise the @-I@ entries, then those of the setting
-- ('nixPathSetting'), then the defaults where the policy has them
-- ('usesDefaultEntries'): those that exist ('lpDefaults'), then the
-- host's ('hostDefaultEntries').  The host's come last of all, and
-- neither @NIX_PATH@ nor @--nix-path@ removes them.
lookupPathEntries :: Host -> EvalPolicy -> LookupPathSources -> [ByteString]
lookupPathEntries host policy sources
  | epPureEval policy = []
  | usesDefaultEntries policy = given ++ lpDefaults sources ++ hostDefaultEntries host
  | otherwise = given
  where
    given = lpIncludes sources ++ nixPathSetting host (lpConfigured sources) (lpVariable sources) (lpFlags sources)

-- | Whether an evaluation under the policy has the default entries:
-- neither a pure one, whose lookup path is empty, nor a restricted one,
-- which has no defaults, does.
usesDefaultEntries :: EvalPolicy -> Bool
usesDefaultEntries policy = not (epPureEval policy || epRestrictEval policy)

-- ---------------------------------------------------------------------------
-- The nix-path setting
-- ---------------------------------------------------------------------------

-- | A command-line flag for the @nix-path@ setting, which every setting
-- has, and a list setting has an @extra-@ form of.  The value is the
-- flag's argument: as the command line spells it, or as bytes.
data NixPathFlag value
  = -- | @--nix-path@: the setting is the value's entries, whatever it was.
    SetNixPath !value
  | -- | @--extra-nix-path@: the value's entries follow the setting's.
    ExtendNixPath !value
  deriving (Eq, Show)

-- | The entries of @nix-path@ on a host: what the configuration gave it,
-- replaced by those of @NIX_PATH@, cut as the host cuts it
-- ('splitNixPath'), when that is set, and then changed by each flag in
-- turn.
nixPathSetting :: Host -> [ByteString] -> Maybe ByteString -> [NixPathFlag ByteString] -> [ByteString]
nixPathSetting host configured variable = foldl' applyFlag (maybe configured (splitNixPath host) variable)
  where
    applyFlag entries flag = case flag of
      SetNixPath value -> configTokens value
      ExtendNixPath value -> entries ++ configTokens value

-- ---------------------------------------------------------------------------
-- The default entries
-- ---------------------------------------------------------------------------

-- | A default entry before it is known to exist: the prefix it carries,
-- none for a bare path, and the path.
data DefaultEntry = DefaultEntry
  { deName :: !(Maybe ByteString),
    dePath :: !OsPath
  }
  deriving (Eq, Show)

-- | The default entries, in upstream's order: the user's channels, in the
-- directory of their default expression ('readDefaultExpressionDirectory');
-- then, in root's channels directory ('rootChannelsDirectory'), the
-- @nixpkgs@ channel and the directory itself.
defaultEntries :: OsPath -> OsPath -> [DefaultEntry]
defaultEntries defexprDirectory rootChannels =
  [ DefaultEntry Nothing (defexprDirectory </> asciiPath channelsName),
    DefaultEntry (Just (BS8.pack nixpkgsChannelName)) (rootChannels </> asciiPath nixpkgsChannelName),
    DefaultEntry Nothing rootChannels
  ]

-- | The entries among those given whose path exists, as entries: a prefix,
-- an @=@ and the path, or the path alone.  A path with no UTF-8 reading
-- cannot be an entry, which is bytes, and is left out.
existingDefaultEntries :: (Monad m) => (OsPath -> m Bool) -> [DefaultEntry] -> m [ByteString]
existingDefaultEntries exists = fmap (mapMaybe spelled) . filterM (exists . dePath)
  where
    spelled entry = (\path -> maybe path (\name -> name <> "=" <> path) (deName entry)) <$> hostPathBytes (dePath entry)

-- | The default entries this machine has under the policy, or why they
-- cannot be looked for: none when the policy has no defaults
-- ('usesDefaultEntries').  A path exists as @stat@ answers, so a link that
-- leads nowhere is no entry, and a path that cannot be examined is none;
-- older releases of upstream ask as @lstat@ does and count such a link.
-- Root's channels are looked for in the system state directory
-- ("Nix.StateDir").  The user's home is the action that finds it, asked
-- for only when a default entry needs it.
readDefaultNixPath :: EvalPolicy -> ProfileLinkPlace -> IO (Either Text OsPath) -> IO (Either Text [ByteString])
readDefaultNixPath policy place home
  | usesDefaultEntries policy = runExceptT $ do
      defexpr <- ExceptT (readDefaultExpressionDirectory place home)
      stateDir <- ExceptT readSystemStateDirectory
      liftIO (existingDefaultEntries OsDir.doesPathExist (defaultEntries defexpr (rootChannelsDirectory stateDir)))
  | otherwise = pure (Right [])

-- | Root's channels directory below a system state directory.
rootChannelsDirectory :: OsPath -> OsPath
rootChannelsDirectory stateDir = stateDir </> asciiPath "profiles" </> asciiPath "per-user" </> asciiPath "root" </> asciiPath channelsName

-- | The default entries a host has beyond the channels that exist: none on
-- a Posix host, which has upstream's defaults only, and on Windows the
-- nova-pkgs package set, so that @\<nova-pkgs\>@ names it with no flag, as
-- @\<nixpkgs\>@ names nixpkgs through a fresh upstream installation's root
-- channel.  The entry is a URL, downloaded when a lookup reaches it, so
-- unlike the channels it is not looked for on the file system
-- ('existingDefaultEntries').
hostDefaultEntries :: Host -> [ByteString]
hostDefaultEntries PosixHost = []
hostDefaultEntries WindowsHost = [novaPkgsName <> "=" <> novaPkgsArchiveUrl]

-- | The prefix of the Windows default entry: the name the nova-pkgs
-- package set is looked up by.
novaPkgsName :: ByteString
novaPkgsName = "nova-pkgs"

-- | The archive the Windows default entry names: the @nova-pkgs-unstable@
-- branch of the nova-pkgs repository, which that project's CI moves to
-- each commit whose toolchain the public cache serves, so a build from it
-- substitutes its compilers instead of building them.
novaPkgsArchiveUrl :: ByteString
novaPkgsArchiveUrl = "https://github.com/Novavero-AI/nova-pkgs/archive/nova-pkgs-unstable.tar.gz"

-- | The name of a directory that holds channels.
channelsName :: String
channelsName = "channels"

-- | The name of the channel that provides nixpkgs, which is also the
-- prefix of its default entry.
nixpkgsChannelName :: String
nixpkgsChannelName = "nixpkgs"
