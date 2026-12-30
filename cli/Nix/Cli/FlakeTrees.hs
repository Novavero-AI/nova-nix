-- | The flags of the commands that tell of a flake's trees, beside those that
-- every command on a flake takes.
module Nix.Cli.FlakeTrees
  ( -- * Printing JSON
    JsonFlags (..),
    defaultJsonFlags,
    jsonFlag,
  )
where

import Nix.Cli.FlakeOutputs (ShownAs (..))
import Nix.Cli.JsonLayout (JsonLayout (..), layoutFlag)

-- | What a command has to say is told in JSON or as it is for a reader, who
-- may be told nothing.
data JsonFlags = JsonFlags
  { jfShownAs :: !ShownAs,
    -- | How JSON is laid out, whether it is asked for or not.
    jfLayout :: !JsonLayout
  }
  deriving (Eq, Show)

-- | What a command does with none of these flags.
defaultJsonFlags :: JsonFlags
defaultJsonFlags = JsonFlags ShownAsLines IndentedOnTerminal

-- | What a flag makes of the flags before it, if it is one of these.
jsonFlag :: String -> Maybe (JsonFlags -> JsonFlags)
jsonFlag flag = case flag of
  "--json" -> Just (\flags -> flags {jfShownAs = ShownAsJson})
  _ -> (\layout flags -> flags {jfLayout = layout}) <$> layoutFlag flag
