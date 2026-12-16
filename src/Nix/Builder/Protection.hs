{-# LANGUAGE CPP #-}

-- | What every Linux builder is held to, in a sandbox or out of one, as
-- upstream's are: no privileges gained through an exec, a filter on system
-- calls, no way to the abstract Unix sockets of processes outside the
-- build, and the personality of the derivation's system, with addresses not
-- randomised.
--
-- This module says which of them a build has.  They are put on the process
-- that becomes the builder, between its fork and its exec, by
-- @cbits\/nn_protect.c@, which the sandbox helper ("Nix.Builder.Sandbox")
-- and the start of an unsandboxed builder ("Nix.Builder.BuildUser") share.
-- On every other system they are nothing, as upstream's are.
module Nix.Builder.Protection
  ( -- * A build's protections
    Protections (..),
    SyscallFilter (..),
    NewPrivileges (..),

    -- * The personality
    Personality (..),
    personalityFor,
    hostPersonalityFor,
    adoptPersonality,

    -- * What can fail
    ProtectionStep (..),
  )
where

import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (..))
import Nix.Derivation (Platform (..))
#if defined(linux_HOST_OS)
import qualified Data.Text as T
import Nix.Derivation (currentPlatform)
import System.Posix.Unistd (getSystemID, machine)
#endif
import Data.Text (Text)

-- | The protections of one build that depend on its settings or its
-- derivation.  The rest every Linux build has.
data Protections = Protections
  { prSyscallFilter :: !SyscallFilter,
    prNewPrivileges :: !NewPrivileges,
    prPersonality :: !Personality
  }
  deriving (Eq, Show)

-- | Upstream's @filter-syscalls@: whether a builder is refused the calls
-- that make a file setuid or setgid, those that read or set extended
-- attributes, ACLs among them, and those that reach the kernel's keyrings,
-- which upstream's filter allows.
data SyscallFilter
  = -- | It is, upstream's default.
    SyscallsFiltered
  | -- | It may make any call.
    SyscallsUnfiltered
  deriving (Eq, Show)

-- | Upstream's @allow-new-privileges@: whether a builder may gain
-- privileges by running a setuid program or one with file capabilities.
data NewPrivileges
  = -- | It may not, upstream's default.
    NewPrivilegesRefused
  | -- | It may.
    NewPrivilegesAllowed
  deriving (Eq, Show)

-- | The kernel interface a process asks for: what @uname@ calls the
-- machine, among others.
data Personality
  = -- | The one nova-nix runs with.
    OwnPersonality
  | -- | Linux's 32-bit one, under which an x86_64 machine is an @i686@.
    Linux32Personality
  deriving (Eq, Show)

-- | The personality a program for a system expects, given the system
-- nova-nix is built for and what the kernel calls the machine, by
-- upstream's rule.
personalityFor :: Platform -> Text -> Platform -> Personality
personalityFor built kernelMachine system = case system of
  I686_Linux | built == X86_64_Linux || kernelMachine == x86_64Machine -> Linux32Personality
  OtherPlatform name | name `elem` arm32Systems -> Linux32Personality
  _ -> OwnPersonality
  where
    x86_64Machine = "x86_64"
    arm32Systems = ["armv7l-linux", "armv6l-linux", "armv5tel-linux"]

-- | 'personalityFor' on this machine.
hostPersonalityFor :: Platform -> IO Personality
#if defined(linux_HOST_OS)
hostPersonalityFor system = personalityOn . T.pack . machine <$> getSystemID
  where
    personalityOn kernelMachine = personalityFor currentPlatform kernelMachine system
#else
hostPersonalityFor _ = pure OwnPersonality
#endif

-- | Give the calling OS thread a personality, which a program it then
-- executes keeps, so the exec has to follow on the same bound thread.  A
-- kernel without the 32-bit one fails with an 'IOError'.
adoptPersonality :: Personality -> IO ()
adoptPersonality personality = case personality of
  OwnPersonality -> pure ()
  Linux32Personality -> throwErrnoIfMinus1_ "personality" c_nn_set_32_bit_personality

-- | A protection that could not be put on a builder, one for each failure
-- @enum nn_protect_step@ in @cbits\/nn_protect.h@ names.
data ProtectionStep
  = NoNewPrivilegesStep
  | -- | nova-nix has no filter for this architecture.
    NoFilterStep
  | FilterStep
  | RulesetStep
  | LandlockStep
  | PersonalityStep
  deriving (Eq, Show, Enum, Bounded)

foreign import ccall unsafe "nn_protect.h nn_set_32_bit_personality"
  c_nn_set_32_bit_personality :: IO CInt
