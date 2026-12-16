-- | Tests of the system call filter a Linux builder is held to
-- (@cbits\/nn_filter.h@): the program for every architecture's kernel, run
-- over every call number, whichever architecture the suite runs on, since
-- CI runs on x86_64 Linux alone.  What each call is to be answered is written
-- here from the kernel's own tables, and not taken from the filter's.
module Test.SyscallFilter
  ( testSyscallFilter,
  )
where

import Data.Bits ((.&.), (.|.))
import Data.Int (Int32, Int64)
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import Data.Word (Word32, Word64)
import Foreign.C.Types (CInt (..))
import qualified System.Info
import Test.Harness (TestResult, assertEqual, runTest)

-- | A kernel's filter, in the order @test\/cbits\/filter_check.c@ lists them.
data Kernel = KernelX86_64 | KernelI386 | KernelArm | KernelAarch64 | KernelRiscv64
  deriving (Eq, Show, Enum, Bounded)

-- | The architecture a call is made for, which says what its number means.
data Caller = CallerX86_64 | CallerX32 | CallerI386 | CallerArm | CallerAarch64 | CallerRiscv64
  deriving (Eq, Show, Enum, Bounded)

-- | The callers each kernel runs.
callersOf :: Kernel -> [Caller]
callersOf kernel = case kernel of
  KernelX86_64 -> [CallerX86_64, CallerX32, CallerI386]
  KernelI386 -> [CallerI386]
  KernelArm -> [CallerArm]
  KernelAarch64 -> [CallerAarch64, CallerArm]
  KernelRiscv64 -> [CallerRiscv64]

-- | The kernel's @AUDIT_ARCH_@ value for a caller, the same for x32 as for
-- x86_64.
auditArchitecture :: Caller -> Word32
auditArchitecture caller = case caller of
  CallerX86_64 -> 0xC000003E
  CallerX32 -> 0xC000003E
  CallerI386 -> 0x40000003
  CallerArm -> 0x40000028
  CallerAarch64 -> 0xC00000B7
  CallerRiscv64 -> 0xC00000F3

-- | The bit that marks an x32 call's number.
callBit :: Caller -> Int32
callBit caller = case caller of
  CallerX32 -> 0x40000000
  _ -> 0

-- | A caller's numbers for the calls the filter knows.
data CallNumbers = CallNumbers
  { -- | The calls whose second argument is a mode: chmod and fchmod.
    modeSecond :: ![Int32],
    -- | Those whose third is: fchmodat and fchmodat2.
    modeThird :: ![Int32],
    -- | The set, get and list calls for extended attributes, each with its l
    -- and f forms.
    attributeCalls :: ![Int32],
    -- | add_key, request_key and keyctl.
    keyCalls :: ![Int32]
  }

callNumbers :: Caller -> CallNumbers
callNumbers caller = case caller of
  CallerX86_64 -> CallNumbers [90, 91] [268, 452] [188, 189, 190, 191, 192, 193, 194, 195, 196] [248, 249, 250]
  CallerX32 -> callNumbers CallerX86_64
  CallerI386 -> CallNumbers [15, 94] [306, 452] [226, 227, 228, 229, 230, 231, 232, 233, 234] [286, 287, 288]
  CallerArm -> CallNumbers [15, 94] [333, 452] [226, 227, 228, 229, 230, 231, 232, 233, 234] [309, 310, 311]
  CallerAarch64 -> generic
  CallerRiscv64 -> generic
  where
    generic = CallNumbers [52] [53, 452] [5, 6, 7, 8, 9, 10, 11, 12, 13] [217, 218, 219]

-- | The action the kernel is to take on a call, given its second and third
-- arguments.
expectedAction :: Caller -> Int32 -> Word64 -> Word64 -> Int64
expectedAction caller number second third
  | number `elem` modeSecond numbers = modeAction second
  | number `elem` modeThird numbers = modeAction third
  | number `elem` attributeCalls numbers = refusedWith notSupported
  | number `elem` keyCalls numbers = refusedWith notImplemented
  | otherwise = allowed
  where
    numbers = callNumbers caller
    modeAction mode
      | mode .&. setIdBits /= 0 = refusedWith notPermitted
      | otherwise = allowed
    setIdBits = 0o6000
    notPermitted = 1
    notSupported = 95
    notImplemented = 38

-- | @SECCOMP_RET_ALLOW@, and @SECCOMP_RET_ERRNO@ with an errno.
allowed :: Int64
allowed = 0x7FFF0000

refusedWith :: Int64 -> Int64
refusedWith errno = 0x00050000 .|. errno

-- | @SECCOMP_RET_KILL@, which ends the thread.
killed :: Int64
killed = 0

-- | The filter's programs, on Linux, whose headers they are written with.
testSyscallFilter :: IO [Bool]
testSyscallFilter = do
  putStrLn "builder/syscall-filter"
  if System.Info.os == "linux"
    then sequence (map answersAsExpected [minBound .. maxBound] ++ [endsUnknownCallers])
    else [] <$ putStrLn "  SKIP  the filter is Linux's"

answersAsExpected :: Kernel -> IO Bool
answersAsExpected kernel =
  runTest ("the filter for " <> kernelName kernel <> " answers every call number, from each caller that kernel runs, as it should") $
    firstMismatch
      [ ((caller, number, second, third), expectedAction caller number second third, action kernel (auditArchitecture caller) (number .|. callBit caller) second third)
      | caller <- callersOf kernel,
        number <- [0 .. highestNumber],
        (second, third) <- arguments
      ]
  where
    -- Past every number a call has.
    highestNumber = 1023
    arguments = [(second, third) | second <- modes, third <- modes]
    -- The bits that count, alone and among others, and above the mode, where
    -- the kernel reads none.
    modes = [0, 0o755, 0o1777, 0o2755, 0o4755, 0o6000, 0xFFFFFFFF00000000]

-- | A caller no kernel of the filter's runs is ended, whatever it calls.
endsUnknownCallers :: IO Bool
endsUnknownCallers =
  runTest "each filter ends a thread that calls for an architecture its kernel does not run" $
    firstMismatch
      [ ((kernel, caller, number), killed, action kernel (auditArchitecture caller) number 0 0)
      | kernel <- [minBound .. maxBound],
        caller <- [minBound .. maxBound],
        auditArchitecture caller `notElem` map auditArchitecture (callersOf kernel),
        number <- [0, 90, 452]
      ]

-- | The first case whose answer is not the expected one, as a failure.
firstMismatch :: (Eq call, Show call) => [(call, Int64, Int64)] -> TestResult
firstMismatch cases = assertEqual "first mismatch: call, expected, answered" Nothing (listToMaybe [found | found@(_, expected, answered) <- cases, expected /= answered])

kernelName :: Kernel -> T.Text
kernelName kernel = case kernel of
  KernelX86_64 -> "x86_64"
  KernelI386 -> "i386"
  KernelArm -> "32-bit ARM"
  KernelAarch64 -> "aarch64"
  KernelRiscv64 -> "riscv64"

action :: Kernel -> Word32 -> Int32 -> Word64 -> Word64 -> Int64
action = c_nova_test_filter_action . fromIntegral . fromEnum

foreign import ccall unsafe "nova_test_filter_action"
  c_nova_test_filter_action :: CInt -> Word32 -> Int32 -> Word64 -> Word64 -> Int64
