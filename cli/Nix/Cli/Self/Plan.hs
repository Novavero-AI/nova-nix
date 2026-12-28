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

    -- * The window of a run that failed
    Input (..),
    Console (..),
    waitsForEnter,

    -- * The words
    refusedWith,
    stoppedWith,
    carryOnText,
    windowsAsksText,
    noRightsText,
    stillInstalledText,
    givenBackText,
  )
where

import Data.List.NonEmpty (NonEmpty, toList)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Cli.Self.Run (Ended (..))
import System.Exit (ExitCode (..))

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

-- | What a run that stopped says, given how a step is described.
stoppedWith :: (step -> Text) -> Ended step -> [Text]
stoppedWith describe = \case
  Finished -> []
  Stopped done failed why left ->
    ["could not " <> describe failed <> ": " <> why]
      <> listed "Done:" done
      <> listed "Not done:" (failed : left)
  where
    listed _ [] = []
    listed title steps = title : map (("  " <>) . describe) steps

-- | What is added where a run can be carried on.  What was typed does that,
-- whichever way the program was started.
carryOnText :: Text
carryOnText = "To carry on, run this again."

-- | What is said before Windows' prompt comes.
windowsAsksText :: Text
windowsAsksText = "Windows will ask for an administrator's rights."

-- | What a run that got no rights says, given the steps it had done before it
-- asked, and why where it was not the user who said no.  The only steps done
-- before are those that give the user's settings back.
noRightsText :: [step] -> Maybe Text -> Text
noRightsText done = \case
  Nothing -> state
  Just why -> "error: Windows did not give administrator rights: " <> why <> "\n" <> state <> "; run this from a terminal started as an administrator"
  where
    state
      | null done = "nothing was changed"
      | otherwise = stillInstalledText

-- | What is true once the user's settings are given back and nothing else is
-- done.
stillInstalledText :: Text
stillInstalledText = "your settings are given back, and nova-nix is still installed"

-- | What a run without rights adds where the run with them failed, given the
-- steps it had done before: what that run says of the machine leaves them
-- out.
givenBackText :: [step] -> ExitCode -> Maybe Text
givenBackText done status
  | null done || status == ExitSuccess = Nothing
  | otherwise = Just "Before that, your settings were given back."

-- | What a command reads its answers from.
data Input = TerminalInput | OtherInput
  deriving (Eq, Show)

-- | Whether the program is alone in its console, whose window then closes as
-- the program ends.
data Console = OwnConsole | SharedConsole
  deriving (Eq, Show)

-- | Whether a command that failed waits for Enter before it ends, so that the
-- reason can be read.  A run told not to ask never waits, since nobody may be
-- there to press it.
waitsForEnter :: Confirmation -> Input -> Console -> Bool
waitsForEnter confirmation input console =
  confirmation == AskFirst && input == TerminalInput && console == OwnConsole
