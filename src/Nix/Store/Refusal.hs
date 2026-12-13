-- | Why a store refuses what it is asked to add.
--
-- A refusal is a message under the lines of context its failure gathered
-- on the way out of the store, as an error of upstream's carries its
-- traces: a derivation that fails the check a store makes of one it
-- registers is refused under a line that names it
-- ('Nix.Store.Import.checkDerivationOutputs').  A daemon sends the lines
-- to its client as its error's traces ("Nix.Daemon.LocalStore"), a
-- client takes them from the error a daemon sent
-- ("Nix.Daemon.ClientStore"), and a command prints them above the
-- message ('refusalReport').
module Nix.Store.Refusal
  ( StoreRefusal (..),
    untracedRefusal,
    refusedWhile,
    refusalReport,
  )
where

import Data.Text (Text)
import Nix.ErrorText (errorReport)

-- | A store's refusal: its message, and the lines of context it carries.
data StoreRefusal = StoreRefusal
  { -- | What was being done when it was refused, outermost first.
    srTraces :: ![Text],
    -- | Why it was refused.
    srMessage :: !Text
  }
  deriving (Eq, Show)

-- | A refusal that carries no line of context.
untracedRefusal :: Text -> StoreRefusal
untracedRefusal = StoreRefusal []

-- | A refusal under one more line of context, outside those it carries,
-- as upstream's @addTrace@ puts a line in front of an error's traces.
refusedWhile :: Text -> StoreRefusal -> StoreRefusal
refusedWhile line refusal = refusal {srTraces = line : srTraces refusal}

-- | A refusal as upstream prints an error ('errorReport').
refusalReport :: StoreRefusal -> Text
refusalReport (StoreRefusal traces message) = errorReport traces message
