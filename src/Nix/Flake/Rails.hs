{-# LANGUAGE LambdaCase #-}

-- | The branches a command draws before the names of a tree, as
-- @flake metadata@ does of a flake's inputs and @flake show@ of its outputs.
module Nix.Flake.Rails
  ( Rail (..),
    withRails,
    renderRails,
  )
where

import Data.Text (Text)

-- | Whether more names follow a name in its set.
data Rail = Continues | Ends
  deriving (Eq, Show)

-- | Each item with its rail: the last ends its set.
withRails :: [a] -> [(Rail, a)]
withRails items = zip (map (const Continues) (drop 1 items) <> [Ends]) items

-- | What is drawn before a name, given its rail and those of the names it is
-- below, the innermost first.
renderRails :: [Rail] -> Text
renderRails = \case
  [] -> ""
  rail : outer -> foldMap passing (reverse outer) <> joining rail
  where
    passing Continues = "\x2502   "
    passing Ends = "    "
    joining Continues = "\x251C\x2500\x2500\x2500"
    joining Ends = "\x2514\x2500\x2500\x2500"
