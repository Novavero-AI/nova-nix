{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE LambdaCase #-}

-- | What the plans of the @nova-nix self@ commands share: what is asked of
-- them, the question before a plan is carried out, the look for an install
-- for every user, and the words of a refusal and of a run that stopped.
module Nix.Cli.Self.Plan
  ( -- * What is asked
    Audience (..),
    StoreFate (..),
    Scope (..),
    Asked (..),

    -- * The part that is root's on macOS
    StorePart (..),
    EncryptAsked (..),
    DaemonPart (..),
    storePartArguments,
    storePartFailed,

    -- * Whether a system is served
    systemRefusal,
    underSudo,
    sudoRefusal,

    -- * What a command says of its plan
    SelfPlan (..),
    Escalation (..),
    Prepared (..),

    -- * Where an install goes
    Place (..),

    -- * The question
    Confirmation (..),
    Consent (..),
    questionPrompt,
    agreed,

    -- * An install for every user
    EveryUser (..),
    everyUserOf,
    scriptUninstall,
    posixScriptUninstall,
    posixEveryUserText,
    homeOfAnotherText,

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
import Data.Word (Word32)
import Nix.Cli.Self.Run (Ended (..), Machine, Rights)
import System.Exit (ExitCode (..))

-- | Whose install is removed.
data Audience
  = -- | The one of the user who runs the command.
    OneUser
  | -- | The one for every user of the machine, which has a service.
    EveryUser
  deriving (Eq, Show)

-- | What becomes of the store and of what nova-nix keeps for the user.
data StoreFate = KeepStore | RemoveStore
  deriving (Eq, Show)

-- | How much is installed.
data Scope
  = -- | The store's root alone, of one user.
    StoreOnly
  | -- | The release the program is part of, with its store, for this audience.
    WholeInstall !Audience
  deriving (Eq, Show)

-- | When the store's volume on macOS is encrypted.
data EncryptAsked
  = -- | Where FileVault is on.
    WhereFileVault
  | -- | With FileVault off too.
    EncryptAnyway
  deriving (Eq, Show)

-- | What of the store's volume on macOS is done as root, for one user.
data StorePart = SetUpStore !EncryptAsked | TakeDownStore
  deriving (Eq, Show)

-- | What root does of an install for every user on Linux and macOS.
data DaemonPart = InstallDaemon !EncryptAsked | UninstallDaemon !StoreFate
  deriving (Eq, Show)

-- | The arguments that have the program do root's part alone, for the user
-- with this id, without asking.
storePartArguments :: StorePart -> Word32 -> [String]
storePartArguments part user =
  ["self"] <> command <> ["--owner", show user, "--yes"]
  where
    command = case part of
      SetUpStore asked -> ["install", "--store-only"] <> ["--encrypt" | asked == EncryptAnyway]
      TakeDownStore -> ["uninstall", "--remove-store"]

-- | The status root's part ends with where it was refused or failed, having
-- said why.  It tells that from a failure of @sudo@, which ends with 1.
storePartFailed :: Int
storePartFailed = 3

-- | What a command that installs or removes is asked for.
data Asked
  = ToInstall !Scope
  | ToUninstall !Audience
  deriving (Eq, Show)

-- | Why a command does not run on a POSIX system, by the name
-- @System.Info.os@ gives it.
systemRefusal :: String -> Asked -> Maybe Text
systemRefusal system asked = case asked of
  _ | system `elem` ["linux", "darwin"] -> Nothing
  ToInstall (WholeInstall EveryUser) -> instead "install does not install for every user" (posixScript <> " with --daemon")
  ToUninstall EveryUser -> instead "uninstall does not remove the install for every user" (posixScriptUninstall <> " --daemon")
  ToInstall StoreOnly -> instead installsHere (posixScript <> " with --store-only")
  ToInstall (WholeInstall OneUser) -> instead installsHere posixScript
  ToUninstall OneUser -> instead "uninstall does not remove an install on this system" posixScriptUninstall
  where
    installsHere = "install does not install on this system"
    instead what script = Just ("nova-nix self " <> what <> " yet; run " <> script)

-- | Whether a user other than root started this process with @sudo@, given
-- @SUDO_UID@, which it sets to the id of who ran it.
underSudo :: Maybe String -> Bool
underSudo = maybe False (/= "0")

-- | Why root's own run of a command for every user does not go on, given
-- @SUDO_UID@: the store would be taken for root's.
sudoRefusal :: Maybe String -> Maybe Text
sudoRefusal sudoUser
  | underSudo sudoUser = Just "under sudo, run this without sudo, which it asks for itself; or name whose store it is with --owner UID"
  | otherwise = Nothing

-- | What is where an install goes.
data Place
  = NoFolder
  | -- | A folder with nothing in it.
    EmptyFolder
  | -- | A folder that holds the program, or the script that installed it, or
    -- what a first install that was cut short leaves.
    HoldsInstall
  | -- | Anything else: a file, a link, or a folder of something else.
    HoldsSomethingElse
  deriving (Eq, Show)

-- | What is to happen where a @self@ command runs: the machine it looks at and
-- changes, what is asked of it, and the plan of what is found on it, or why
-- that is refused.
data Prepared again
  = forall asked found step.
    (Eq step) =>
    Prepared !(Machine asked found step) !asked !(found -> Either Text (SelfPlan step again))

-- | What a @self@ command that shows its plan and asks says of a plan, and
-- the steps it has.
data SelfPlan step again = SelfPlan
  { -- | The command after @self@.
    selfVerb :: !Text,
    selfSteps :: ![step],
    selfDescribe :: !(step -> Text),
    -- | What a dry run says below a step's line.
    selfChanges :: !(step -> [Text]),
    -- | What is said where there is no step.
    selfNothing :: ![Text],
    -- | What a dry run says after the steps.
    selfNotes :: ![Text],
    selfConsent :: !Consent,
    selfQuestion :: ![Text],
    selfFinished :: ![Text],
    -- | What is done after the last line of a run that changed nothing or did
    -- every step.
    selfAfter :: !(IO ()),
    -- | How the rights the steps take are got, where the process lacks them.
    selfEscalation :: !(Maybe (Escalation step again))
  }

-- | How a run that lacks the rights for its steps goes on.
data Escalation step again = Escalation
  { escalationRights :: !Rights,
    -- | Whether a step is one that is done without rights before they are
    -- asked for.
    escalationOwn :: !(step -> Bool),
    -- | The command that does the rest with them.
    escalationAgain :: !again
  }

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

-- | The install script's uninstall of Linux and macOS.
posixScriptUninstall :: Text
posixScriptUninstall = posixScript <> " with --uninstall"

posixScript :: Text
posixScript = "install.sh of https://github.com/Novavero-AI/install-nova-nix"

-- | Why the store of a POSIX machine is not one user's where there is an
-- install for every user.
posixEveryUserText :: Text
posixEveryUserText = "nova-nix is installed for every user of this machine, and the store is that install's; nova-nix self uninstall --daemon removes it"

-- | Why nothing is done for a home folder that is not the user's, given which
-- account to run as.
homeOfAnotherText :: Text -> FilePath -> Text
homeOfAnotherText whom home = "the home folder " <> T.pack home <> " is another account's, as under sudo; run this as " <> whom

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
