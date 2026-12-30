{-# LANGUAGE LambdaCase #-}

-- | How a command lays out the JSON it prints.
module Nix.Cli.JsonLayout
  ( JsonLayout (..),
    layoutFlag,
  )
where

-- | How a command lays out its JSON, as upstream chooses it: @--pretty@ and
-- @--no-pretty@ set it, the last one given winning.
data JsonLayout
  = -- | Indented when stdout is a terminal, on one line otherwise:
    -- upstream's default.
    IndentedOnTerminal
  | -- | @--pretty@: indented.
    Indented
  | -- | @--no-pretty@: on one line.
    Compact
  deriving (Eq, Show)

-- | The layout a flag sets, if it is one that sets it.
layoutFlag :: String -> Maybe JsonLayout
layoutFlag = \case
  "--pretty" -> Just Indented
  "--no-pretty" -> Just Compact
  _ -> Nothing
