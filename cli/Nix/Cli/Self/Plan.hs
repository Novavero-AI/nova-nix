{-# LANGUAGE LambdaCase #-}

-- | What the plans of the @nova-nix self@ commands share: the question before
-- a plan is carried out, the look for an install for every user, and the
-- words of a refusal and of a run that stopped.
module Nix.Cli.Self.Plan
  ( -- * The question
    Confirmation (..),
    Consent (..),
    questionPrompt,
    agreed,

    -- * An install for every user
    EveryUser (..),
    everyUserOf,
    scriptUninstall,

    -- * The words
    refusedWith,
    stoppedWith,
  )
where

import Data.List.NonEmpty (NonEmpty, toList)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Cli.Self.Run (Ended (..))

-- | Whether the plan is shown and agreed to before it is carried out.
data Confirmation = AskFirst | AssumeYes
  deriving (Eq, Show)

-- | What answer to the question carries a plan out.
data Consent
  = -- | A yes alone, for a plan that takes something away.
    OnlyOnYes
  | -- | Enter too, for a plan that takes nothing away.
    UnlessNo
  deriving (Eq, Show)

-- | The question after a plan, with the answer Enter gives in capitals.
questionPrompt :: Consent -> Text
questionPrompt = \case
  OnlyOnYes -> "Continue? [y/N] "
  UnlessNo -> "Continue? [Y/n] "

-- | Whether a line given to 'questionPrompt' is yes.
agreed :: Consent -> Text -> Bool
agreed consent answer = case consent of
  OnlyOnYes -> said `elem` yes
  UnlessNo -> said `elem` "" : yes
  where
    said = T.toLower (T.strip answer)
    yes = ["y", "yes"]

-- | Whether the machine has any mark of an install for every user: its
-- service, its folder, its entry in Installed apps, or a store handed to the
-- service.
data EveryUser = NoEveryUser | HasEveryUser
  deriving (Eq, Show)

-- | Whether there is an install for every user, given a look for each mark of
-- one.  The looks are taken in order, up to the first that finds its mark.
everyUserOf :: (Monad m) => [m Bool] -> m EveryUser
everyUserOf = foldr (\look rest -> look >>= \marked -> if marked then pure HasEveryUser else rest) (pure NoEveryUser)

-- | The install script's uninstall, for what this program does not do.
scriptUninstall :: Text
scriptUninstall = "install.ps1 of https://github.com/Novavero-AI/install-nova-nix with -Uninstall"

-- | What a refused command says, every reason on a line of its own.
refusedWith :: (refusal -> Text) -> NonEmpty refusal -> Text
refusedWith reason refusals = T.intercalate "\n" ("nothing was changed:" : map (("  " <>) . reason) (toList refusals))

-- | What a run that stopped says, given how a step is described and the
-- command that carries on, if one can be named.
stoppedWith :: (step -> Text) -> Maybe Text -> Ended step -> [Text]
stoppedWith describe again = \case
  Finished -> []
  Stopped done failed why left ->
    ["could not " <> describe failed <> ": " <> why]
      <> listed "Done:" done
      <> listed "Not done:" (failed : left)
      <> ["To carry on, run: " <> command | Just command <- [again]]
  where
    listed _ [] = []
    listed title steps = title : map (("  " <>) . describe) steps
