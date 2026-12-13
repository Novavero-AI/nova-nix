-- | C-backed thunk memoization cells via FFI.
--
-- Wraps @cbits/nn_thunk.c@ - an arena-allocated mutable cell that
-- holds either pending work (a bytecode index and the C env it runs in,
-- or a deferred application's cells) or a computed value (an inline
-- scalar or builtin index, or a pointer to a C object).  Each cell is a 16-byte C struct in an arena, invisible to
-- GHC's GC.
--
-- Includes blackhole detection: a code thunk being forced is marked
-- BLACKHOLE; if forced again before completion, infinite recursion
-- is detected (matching C++ Nix behavior).  A deferred application is
-- not marked, as upstream's app value is not.  A cell for a value that holds
-- it is made BLACKHOLE with nothing to run until a setter fills it
-- ('cthunkNewBlackhole').  A thunk whose force failed is FAILED, keeping
-- the failure ("Nix.Eval.CFailure"), which every later force raises
-- again ('cthunkMarkFailed').
--
-- In an evaluation session ('Nix.Eval.IO.withEvalSession'):
--
-- @
-- ptr <- cthunkNewBc bcIdx envPtr
-- cthunkState ptr  -- 0 (PENDING)
-- cthunkMarkBlackhole ptr  -- True (was PENDING)
-- cthunkSetComputedInt ptr 42  -- True (was not yet COMPUTED)
-- cthunkState ptr  -- 1 (COMPUTED)
-- @
module Nix.Eval.CThunk
  ( -- * Opaque handle
    NnThunk,
    CThunkPtr,

    -- * Allocation
    cthunkNewBc,
    cthunkNewApply1,
    cthunkNewApply2,
    cthunkNewBlackhole,
    cthunkNewComputedInt,
    cthunkNewComputedFloat,
    cthunkNewComputedStr,
    cthunkNewComputedPath,
    cthunkNewComputedList,
    cthunkNewComputedAttrs,
    cthunkNewComputedCtxStr,
    cthunkNewComputedLambda,
    cthunkNewComputedPrimop,
    cthunkNewComputedPrimopApp,

    -- * Shared constants
    cthunkNull,
    cthunkBool,
    cthunkEmptyList,
    cthunkPrimop,

    -- * State queries
    cthunkState,
    cthunkPayload,
    cthunkValueTag,
    cthunkGetBcIdx,
    noCode,
    cthunkPendingForm,
    cthunkApplyCell,
    cthunkGetInt,
    cthunkGetFloat,
    cthunkGetBool,
    cthunkGetPrimop,

    -- * State transitions
    cthunkMarkBlackhole,
    cthunkMarkPending,
    cthunkMarkFailed,
    cthunkMarkReentered,
    cthunkReentered,
    cthunkSetReentered,
    cthunkSetInnerApplied,
    cthunkInnerAppliedCells,
    cthunkSetComputedInt,
    cthunkSetComputedFloat,
    cthunkSetComputedBool,
    cthunkSetComputedNull,
    cthunkSetComputedStr,
    cthunkSetComputedPath,
    cthunkSetComputedList,
    cthunkSetComputedAttrs,
    cthunkSetComputedCtxStr,
    cthunkSetComputedLambda,
    cthunkSetComputedPrimop,
    cthunkSetComputedPrimopApp,
    cthunkReplaceComputed,
    cthunkReplaceFailed,
    cthunkRestoreApplication,
  )
where

import Data.Int (Int64)
import Data.Word (Word32, Word8)
import Foreign.C.Types (CDouble (..), CInt (..))
import Foreign.Ptr (Ptr, nullPtr)
import Nix.Eval.CData (MonadCData, cdataIO)
import Nix.Eval.CFailure (CFailurePtr)
import Nix.Eval.CStatus (cInvariantViolated, cStatusFailure, checkedCPtr)
import Nix.Eval.CStr (CStrPtr)

-- | Phantom type for C-side @nn_thunk_t@.
data NnThunk

-- | Pointer to a C-allocated thunk (lives in arena).
type CThunkPtr = Ptr NnThunk

-- ---------------------------------------------------------------------------
-- FFI imports (all unsafe - no callbacks, fast data access)
-- ---------------------------------------------------------------------------

foreign import ccall unsafe "nn_thunk_new_bc"
  c_nn_thunk_new_bc :: Word32 -> Ptr () -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_apply1"
  c_nn_thunk_new_apply1 :: CThunkPtr -> CThunkPtr -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_apply2"
  c_nn_thunk_new_apply2 :: CThunkPtr -> CThunkPtr -> CThunkPtr -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_blackhole"
  c_nn_thunk_new_blackhole :: IO CThunkPtr

foreign import ccall unsafe "nn_thunk_get_bc_idx"
  c_nn_thunk_get_bc_idx :: CThunkPtr -> IO Word32

foreign import ccall unsafe "nn_thunk_pending_form"
  c_nn_thunk_pending_form :: CThunkPtr -> IO Word8

foreign import ccall unsafe "nn_thunk_apply_cell"
  c_nn_thunk_apply_cell :: CThunkPtr -> Word32 -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_computed_int"
  c_nn_thunk_new_computed_int :: Int64 -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_computed_float"
  c_nn_thunk_new_computed_float :: CDouble -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_computed_str"
  c_nn_thunk_new_computed_str :: CStrPtr -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_computed_path"
  c_nn_thunk_new_computed_path :: CStrPtr -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_computed_list"
  c_nn_thunk_new_computed_list :: Ptr () -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_computed_attrs"
  c_nn_thunk_new_computed_attrs :: Ptr () -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_computed_ctxstr"
  c_nn_thunk_new_computed_ctxstr :: Ptr () -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_computed_lambda"
  c_nn_thunk_new_computed_lambda :: Ptr () -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_computed_primop"
  c_nn_thunk_new_computed_primop :: Word32 -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_new_computed_primop_app"
  c_nn_thunk_new_computed_primop_app :: Ptr () -> IO CThunkPtr

-- The shared cells are C statics, one address for the life of the
-- process, so these imports are pure: no arena window, nor its absence,
-- changes what they return.

-- | The shared COMPUTED @null@ thunk.
foreign import ccall unsafe "nn_thunk_null"
  cthunkNull :: CThunkPtr

-- | The shared COMPUTED empty list thunk.
foreign import ccall unsafe "nn_thunk_empty_list"
  cthunkEmptyList :: CThunkPtr

foreign import ccall unsafe "nn_thunk_bool"
  c_nn_thunk_bool :: Word8 -> CThunkPtr

-- Fills the static cell the first time it is asked for, so an action.
foreign import ccall unsafe "nn_thunk_primop"
  c_nn_thunk_primop :: Word32 -> IO CThunkPtr

foreign import ccall unsafe "nn_thunk_state"
  c_nn_thunk_state :: CThunkPtr -> IO Word8

foreign import ccall unsafe "nn_thunk_payload"
  c_nn_thunk_payload :: CThunkPtr -> IO (Ptr ())

foreign import ccall unsafe "nn_thunk_value_tag"
  c_nn_thunk_value_tag :: CThunkPtr -> IO Word8

foreign import ccall unsafe "nn_thunk_get_int"
  c_nn_thunk_get_int :: CThunkPtr -> IO Int64

foreign import ccall unsafe "nn_thunk_get_float"
  c_nn_thunk_get_float :: CThunkPtr -> IO CDouble

foreign import ccall unsafe "nn_thunk_get_bool"
  c_nn_thunk_get_bool :: CThunkPtr -> IO Word8

foreign import ccall unsafe "nn_thunk_get_primop"
  c_nn_thunk_get_primop :: CThunkPtr -> IO Word32

foreign import ccall unsafe "nn_thunk_set_inner_applied"
  c_nn_thunk_set_inner_applied :: CThunkPtr -> CThunkPtr -> IO CInt

foreign import ccall unsafe "nn_thunk_inner_applied_cells"
  c_nn_thunk_inner_applied_cells :: Word8 -> Ptr () -> CThunkPtr -> IO (Ptr ())

foreign import ccall unsafe "nn_thunk_mark_blackhole"
  c_nn_thunk_mark_blackhole :: CThunkPtr -> IO CInt

foreign import ccall unsafe "nn_thunk_mark_pending"
  c_nn_thunk_mark_pending :: CThunkPtr -> IO CInt

foreign import ccall unsafe "nn_thunk_mark_failed"
  c_nn_thunk_mark_failed :: CThunkPtr -> CFailurePtr -> IO CInt

foreign import ccall unsafe "nn_thunk_mark_reentered"
  c_nn_thunk_mark_reentered :: CThunkPtr -> CFailurePtr -> IO CInt

foreign import ccall unsafe "nn_failure_reentered"
  c_nn_failure_reentered :: CFailurePtr -> IO CThunkPtr

foreign import ccall unsafe "nn_failure_set_reentered"
  c_nn_failure_set_reentered :: CFailurePtr -> CThunkPtr -> IO ()

foreign import ccall unsafe "nn_thunk_set_computed_int"
  c_nn_thunk_set_computed_int :: CThunkPtr -> Int64 -> IO CInt

foreign import ccall unsafe "nn_thunk_set_computed_float"
  c_nn_thunk_set_computed_float :: CThunkPtr -> CDouble -> IO CInt

foreign import ccall unsafe "nn_thunk_set_computed_bool"
  c_nn_thunk_set_computed_bool :: CThunkPtr -> Word8 -> IO CInt

foreign import ccall unsafe "nn_thunk_set_computed_null"
  c_nn_thunk_set_computed_null :: CThunkPtr -> IO CInt

foreign import ccall unsafe "nn_thunk_set_computed_str"
  c_nn_thunk_set_computed_str :: CThunkPtr -> CStrPtr -> IO CInt

foreign import ccall unsafe "nn_thunk_set_computed_path"
  c_nn_thunk_set_computed_path :: CThunkPtr -> CStrPtr -> IO CInt

foreign import ccall unsafe "nn_thunk_set_computed_list"
  c_nn_thunk_set_computed_list :: CThunkPtr -> Ptr () -> IO CInt

foreign import ccall unsafe "nn_thunk_set_computed_attrs"
  c_nn_thunk_set_computed_attrs :: CThunkPtr -> Ptr () -> IO CInt

foreign import ccall unsafe "nn_thunk_set_computed_ctxstr"
  c_nn_thunk_set_computed_ctxstr :: CThunkPtr -> Ptr () -> IO CInt

foreign import ccall unsafe "nn_thunk_set_computed_lambda"
  c_nn_thunk_set_computed_lambda :: CThunkPtr -> Ptr () -> IO CInt

foreign import ccall unsafe "nn_thunk_set_computed_primop"
  c_nn_thunk_set_computed_primop :: CThunkPtr -> Word32 -> IO CInt

foreign import ccall unsafe "nn_thunk_set_computed_primop_app"
  c_nn_thunk_set_computed_primop_app :: CThunkPtr -> Ptr () -> IO CInt

foreign import ccall unsafe "nn_thunk_replace_computed"
  c_nn_thunk_replace_computed :: CThunkPtr -> CThunkPtr -> IO CInt

foreign import ccall unsafe "nn_thunk_replace_failed"
  c_nn_thunk_replace_failed :: CThunkPtr -> CFailurePtr -> IO CInt

foreign import ccall unsafe "nn_thunk_restore_application"
  c_nn_thunk_restore_application :: CThunkPtr -> Word8 -> Ptr () -> IO CInt

-- ---------------------------------------------------------------------------
-- Allocation
-- ---------------------------------------------------------------------------

-- Every allocator below rejects the C side's NULL through 'checkedCPtr':
-- outside the arena's init .. destroy window that is the only
-- answer the arena gives, and a NULL that flowed on would fault at the
-- next state read instead of raising 'Nix.Eval.CStatus.ArenaNotInitialized'.

-- | Allocate a new PENDING thunk with a bytecode index + C env pointer.
-- The index is never 'noCode', which the C side asserts.
-- No Haskell heap references - zero GC pressure for pending thunks.
-- The pointer is an @nn_env_t *@, untyped here because "Nix.Eval.CEnv"
-- imports this module for the slots it stores.
cthunkNewBc :: (MonadCData m) => Word32 -> Ptr () -> m CThunkPtr
cthunkNewBc bcIdx envPtr = cdataIO (checkedCPtr "nn_thunk_new_bc" =<< c_nn_thunk_new_bc bcIdx envPtr)

-- | Allocate a new PENDING thunk deferring the application of the
-- function in one cell to the argument in another, as upstream's app
-- value holds a function and its argument.  Its cells live in the env
-- pages, beside no env.  Neither cell is 'Foreign.Ptr.nullPtr', which
-- the C side asserts.
cthunkNewApply1 :: (MonadCData m) => CThunkPtr -> CThunkPtr -> m CThunkPtr
cthunkNewApply1 fn arg = cdataIO (checkedCPtr "nn_thunk_new_apply1" =<< c_nn_thunk_new_apply1 fn arg)

-- | 'cthunkNewApply1' applying the function to a first argument, and the
-- result to a second, as upstream's @mapAttrs@ nests two app values.
cthunkNewApply2 :: (MonadCData m) => CThunkPtr -> CThunkPtr -> CThunkPtr -> m CThunkPtr
cthunkNewApply2 fn first second = cdataIO (checkedCPtr "nn_thunk_new_apply2" =<< c_nn_thunk_new_apply2 fn first second)

-- | Allocate a BLACKHOLE thunk with nothing to run, for a value that
-- holds its own cell, as the builtins set holds itself: the cell exists
-- before the value, a setter fills it once the value does, and a force
-- before then reports infinite recursion, which reading a value while it
-- is being made is.  'cthunkMarkPending' refuses it.
cthunkNewBlackhole :: (MonadCData m) => m CThunkPtr
cthunkNewBlackhole = cdataIO (checkedCPtr "nn_thunk_new_blackhole" =<< c_nn_thunk_new_blackhole)

-- | Read the bytecode index of a PENDING or BLACKHOLE code thunk, or
-- 'noCode' for any other form: an application, or a cell with nothing to
-- run ('cthunkNewBlackhole').
cthunkGetBcIdx :: (MonadCData m) => CThunkPtr -> m Word32
cthunkGetBcIdx = cdataIO . c_nn_thunk_get_bc_idx

-- | @NN_THUNK_NO_CODE@ of @cbits/nn_thunk.h@: the index of no
-- instruction, which 'cthunkGetBcIdx' answers for a thunk that runs
-- none.
noCode :: Word32
noCode = maxBound

-- | Read the form of a PENDING or BLACKHOLE thunk: @NN_PENDING_CODE@,
-- @NN_PENDING_APPLY1@ or @NN_PENDING_APPLY2@ of @cbits/nn_thunk.h@, or
-- @NN_PENDING_NONE@ for a cell made BLACKHOLE ('cthunkNewBlackhole').
cthunkPendingForm :: (MonadCData m) => CThunkPtr -> m Word8
cthunkPendingForm = cdataIO . c_nn_thunk_pending_form

-- | Cell @i@ of a PENDING application, the function's at 0.  The caller
-- reads the form first ('cthunkPendingForm'); a thunk of another state or
-- form, or an index past its cells, aborts in C.
cthunkApplyCell :: (MonadCData m) => CThunkPtr -> Word32 -> m CThunkPtr
cthunkApplyCell ptr i = cdataIO (c_nn_thunk_apply_cell ptr i)

-- | Allocate a pre-COMPUTED thunk with an inline int64.
cthunkNewComputedInt :: (MonadCData m) => Int64 -> m CThunkPtr
cthunkNewComputedInt n = cdataIO (checkedCPtr "nn_thunk_new_computed_int" =<< c_nn_thunk_new_computed_int n)

-- | Allocate a pre-COMPUTED thunk with an inline double.
cthunkNewComputedFloat :: (MonadCData m) => Double -> m CThunkPtr
cthunkNewComputedFloat d = cdataIO (checkedCPtr "nn_thunk_new_computed_float" =<< c_nn_thunk_new_computed_float (CDouble d))

-- | Allocate a pre-COMPUTED thunk pointing at a string's bytes.  For
-- context-free strings only (tag 4).
cthunkNewComputedStr :: (MonadCData m) => CStrPtr -> m CThunkPtr
cthunkNewComputedStr str = cdataIO (checkedCPtr "nn_thunk_new_computed_str" =<< c_nn_thunk_new_computed_str str)

-- | Allocate a pre-COMPUTED thunk pointing at a path's bytes.
cthunkNewComputedPath :: (MonadCData m) => CStrPtr -> m CThunkPtr
cthunkNewComputedPath str = cdataIO (checkedCPtr "nn_thunk_new_computed_path" =<< c_nn_thunk_new_computed_path str)

-- | Allocate a pre-COMPUTED thunk with a CList pointer.
cthunkNewComputedList :: (MonadCData m) => Ptr () -> m CThunkPtr
cthunkNewComputedList list = cdataIO (checkedCPtr "nn_thunk_new_computed_list" =<< c_nn_thunk_new_computed_list list)

-- | Allocate a pre-COMPUTED thunk with a CAttrSet pointer.
cthunkNewComputedAttrs :: (MonadCData m) => Ptr () -> m CThunkPtr
cthunkNewComputedAttrs attrs = cdataIO (checkedCPtr "nn_thunk_new_computed_attrs" =<< c_nn_thunk_new_computed_attrs attrs)

-- | Allocate a pre-COMPUTED thunk with a CCtxStr pointer.  For strings
-- with non-empty context (tag 8).
cthunkNewComputedCtxStr :: (MonadCData m) => Ptr () -> m CThunkPtr
cthunkNewComputedCtxStr ctxstr = cdataIO (checkedCPtr "nn_thunk_new_computed_ctxstr" =<< c_nn_thunk_new_computed_ctxstr ctxstr)

-- | Allocate a pre-COMPUTED thunk with a CLambda pointer.  For lambda
-- closures (tag 9).
cthunkNewComputedLambda :: (MonadCData m) => Ptr () -> m CThunkPtr
cthunkNewComputedLambda lambda = cdataIO (checkedCPtr "nn_thunk_new_computed_lambda" =<< c_nn_thunk_new_computed_lambda lambda)

-- | Allocate a pre-COMPUTED thunk holding a builtin's index inline, for a
-- builtin with no argument taken (tag 10).
cthunkNewComputedPrimop :: (MonadCData m) => Word32 -> m CThunkPtr
cthunkNewComputedPrimop primop = cdataIO (checkedCPtr "nn_thunk_new_computed_primop" =<< c_nn_thunk_new_computed_primop primop)

-- | Allocate a pre-COMPUTED thunk with a CPrimopApp pointer, for a
-- builtin's partial application (tag 11).
cthunkNewComputedPrimopApp :: (MonadCData m) => Ptr () -> m CThunkPtr
cthunkNewComputedPrimopApp app = cdataIO (checkedCPtr "nn_thunk_new_computed_primop_app" =<< c_nn_thunk_new_computed_primop_app app)

-- ---------------------------------------------------------------------------
-- Shared constants
-- ---------------------------------------------------------------------------

-- | The shared COMPUTED @true@ or @false@ thunk.
cthunkBool :: Bool -> CThunkPtr
cthunkBool b = if b then trueCell else falseCell

trueCell, falseCell :: CThunkPtr
trueCell = c_nn_thunk_bool 1
falseCell = c_nn_thunk_bool 0

-- | The shared COMPUTED cell of the builtin at an index: a C static, one
-- per builtin, the same in every arena window and outside all of them.
-- An index from @NN_PRIMOP_CELLS@ on has no cell, which only a builtin
-- table grown past that bound would ask for.
cthunkPrimop :: (MonadCData m) => Word32 -> m CThunkPtr
cthunkPrimop primop = cdataIO $ do
  cell <- c_nn_thunk_primop primop
  if cell == nullPtr
    then cInvariantViolated "nn_thunk_primop" ("builtin index " ++ show primop ++ " is past the static cells (NN_PRIMOP_CELLS)")
    else pure cell

-- ---------------------------------------------------------------------------
-- State queries
-- ---------------------------------------------------------------------------

-- | Read the current state: 0 = PENDING, 1 = COMPUTED, 2 = BLACKHOLE,
-- 3 = FAILED.
cthunkState :: (MonadCData m) => CThunkPtr -> m Word8
cthunkState = cdataIO . c_nn_thunk_state

-- | Read the payload pointer.  For a COMPUTED thunk of a C object (value
-- tags 4 to 9 and 11) it is that object, cast at the use to the type its
-- tag names (a t'CStrPtr' for a string or a path); for a PENDING or
-- BLACKHOLE one, its env or its application's cells, or
-- 'Foreign.Ptr.nullPtr' for a cell with nothing to run
-- ('cthunkNewBlackhole'); for a FAILED one, its failure (a
-- t'CFailurePtr').
cthunkPayload :: (MonadCData m) => CThunkPtr -> m (Ptr ())
cthunkPayload = cdataIO . c_nn_thunk_payload

-- | Read the value tag (valid when state == COMPUTED): the
-- @NN_VALUE_*@ constants of @cbits\/nn_thunk.h@.
cthunkValueTag :: (MonadCData m) => CThunkPtr -> m Word8
cthunkValueTag = cdataIO . c_nn_thunk_value_tag

-- | Read an inline int64 from a COMPUTED thunk (val_tag == 0).
cthunkGetInt :: (MonadCData m) => CThunkPtr -> m Int64
cthunkGetInt = cdataIO . c_nn_thunk_get_int

-- | Read an inline double from a COMPUTED thunk (val_tag == 1).
cthunkGetFloat :: (MonadCData m) => CThunkPtr -> m Double
cthunkGetFloat ptr = cdataIO $ do
  CDouble d <- c_nn_thunk_get_float ptr
  pure d

-- | Read an inline bool from a COMPUTED thunk (val_tag == 2).
cthunkGetBool :: (MonadCData m) => CThunkPtr -> m Word8
cthunkGetBool = cdataIO . c_nn_thunk_get_bool

-- | Read a builtin's index from a COMPUTED thunk (val_tag == 10).
cthunkGetPrimop :: (MonadCData m) => CThunkPtr -> m Word32
cthunkGetPrimop = cdataIO . c_nn_thunk_get_primop

-- ---------------------------------------------------------------------------
-- State transitions
-- ---------------------------------------------------------------------------

-- | Mark a PENDING code thunk as BLACKHOLE (its code is being run).
-- Returns 'True' on success, 'False' if it is not PENDING or is a deferred
-- application, which is never marked, as upstream marks no app value.
cthunkMarkBlackhole :: (MonadCData m) => CThunkPtr -> m Bool
cthunkMarkBlackhole ptr = cdataIO (accepted <$> c_nn_thunk_mark_blackhole ptr)

-- | Restore a BLACKHOLE thunk to PENDING after its force was interrupted,
-- or ended in what is no failure of the evaluation, so a later force
-- re-evaluates instead of misreporting infinite recursion, as upstream
-- puts a thunk back when its force is interrupted
-- (@handleEvalExceptionForThunk@ in eval.cc from 2.34.0).  A thunk a
-- re-entry left FAILED while its force ran ('cthunkMarkReentered') takes
-- back what it ran from its failure.
-- Returns 'True' on success, 'False' if the thunk was neither, or was
-- made BLACKHOLE with nothing to run ('cthunkNewBlackhole').
cthunkMarkPending :: (MonadCData m) => CThunkPtr -> m Bool
cthunkMarkPending ptr = cdataIO (accepted <$> c_nn_thunk_mark_pending ptr)

-- | Mark a thunk FAILED after its force failed, keeping the failure,
-- which every later force raises again, as upstream's failed value holds
-- its exception (@Value::mkFailed@ in value.hh from 2.34.0): a BLACKHOLE
-- thunk, as its force made it, a PENDING one, as a force that marks
-- nothing leaves it, or a FAILED one, whose failure this replaces.  What
-- the thunk ran is dropped.  Returns 'True' on success, 'False' if the
-- thunk is COMPUTED or was made BLACKHOLE with nothing to run
-- ('cthunkNewBlackhole').  A null failure aborts in C.
cthunkMarkFailed :: (MonadCData m) => CThunkPtr -> CFailurePtr -> m Bool
cthunkMarkFailed ptr failure = cdataIO (accepted <$> c_nn_thunk_mark_failed ptr failure)

-- | Mark FAILED a BLACKHOLE thunk a force found forcing again while the
-- thunk's own force runs, keeping the failure, the infinite recursion
-- that force raises, as upstream's force of a black hole makes the value
-- failed (@handleEvalExceptionForThunk@ with no env, in eval.cc from
-- 2.34.0): a later force while the thunk's own force runs raises the
-- failure again.  The failure names the thunk and holds what it ran until
-- the thunk's own force ends, which takes it back ('cthunkMarkPending')
-- or drops it ('cthunkMarkFailed', the setters).  Returns 'True' on
-- success, 'False' with neither changed if the thunk is not BLACKHOLE or
-- was made BLACKHOLE with nothing to run ('cthunkNewBlackhole').  A null
-- failure, or one that names a cell already, aborts in C.
cthunkMarkReentered :: (MonadCData m) => CThunkPtr -> CFailurePtr -> m Bool
cthunkMarkReentered ptr failure = cdataIO (accepted <$> c_nn_thunk_mark_reentered ptr failure)

-- | The cell a failure names as the one it was found forcing again: the
-- thunk 'cthunkMarkReentered' left FAILED with it, or the cell
-- 'cthunkSetReentered' named, and 'Nothing' for a failure that is no
-- infinite recursion.  The failure holds the cell, so the cell lives as
-- long as the failure does.
cthunkReentered :: (MonadCData m) => CFailurePtr -> m (Maybe CThunkPtr)
cthunkReentered failure = cdataIO $ do
  cell <- c_nn_failure_reentered failure
  pure (if cell == nullPtr then Nothing else Just cell)

-- | Name the cell a failure made of infinite recursion raised again was
-- found forcing again, as the recursion names it, as upstream's copy of an
-- error names the value the error named.  The failure holds the cell.  A
-- failure that names a cell already aborts in C.
cthunkSetReentered :: (MonadCData m) => CFailurePtr -> CThunkPtr -> m ()
cthunkSetReentered failure cell = cdataIO (c_nn_failure_set_reentered failure cell)

-- | Make a PENDING application of a function to two arguments in turn
-- apply the cell holding the value the function gave for the first to the
-- second, as upstream's outer app value applies its inner one once that
-- holds a value: its cells become a new pair, the inner value's cell and
-- the second argument's.  One a force that re-entered it made so already
-- takes the new inner cell in place of its own.  Returns 'True', or
-- 'False' with the thunk unchanged if it is no PENDING application; raises
-- 'Nix.Eval.CStatus.CAllocationFailed' when the pair cannot be allocated.
cthunkSetInnerApplied :: (MonadCData m) => CThunkPtr -> CThunkPtr -> m Bool
cthunkSetInnerApplied ptr inner = cdataIO $ do
  status <- c_nn_thunk_set_inner_applied ptr inner
  if status < 0
    then cStatusFailure "nn_thunk_set_inner_applied" "the cells of the application could not be allocated"
    else pure (accepted status)

-- | The cells of the application of the cell holding the value the
-- function gave for the first argument to the second, a new pair in the
-- env pages, given the form and cells of an application of two arguments
-- in turn ('cthunkPendingForm', 'cthunkPayload'), as
-- 'cthunkSetInnerApplied' makes them: what the force of the application
-- puts back when it is interrupted after a force that re-entered it left
-- its cell failed or computed ('cthunkRestoreApplication').  Raises
-- 'Nix.Eval.CStatus.CAllocationFailed' when the pair cannot be allocated.
-- A form that is no application's, or null cells, abort in C.
cthunkInnerAppliedCells :: (MonadCData m) => Word8 -> Ptr () -> CThunkPtr -> m (Ptr ())
cthunkInnerAppliedCells form cells inner = cdataIO $ do
  held <- c_nn_thunk_inner_applied_cells form cells inner
  if held == nullPtr
    then cStatusFailure "nn_thunk_inner_applied_cells" "the cells of the application could not be allocated"
    else pure held

-- The setters below store a value in a thunk that is not yet COMPUTED, a
-- cell made BLACKHOLE to be filled among them, and answer 'True', or
-- leave a COMPUTED thunk as it was and answer 'False'.
-- The payload they overwrite is an env or an application's cells, which
-- the env pages own, or a failure, which its tracker owns, so nothing is
-- handed back.

-- | Store an inline int64.
cthunkSetComputedInt :: (MonadCData m) => CThunkPtr -> Int64 -> m Bool
cthunkSetComputedInt ptr n = cdataIO (accepted <$> c_nn_thunk_set_computed_int ptr n)

-- | Store an inline double.
cthunkSetComputedFloat :: (MonadCData m) => CThunkPtr -> Double -> m Bool
cthunkSetComputedFloat ptr d = cdataIO (accepted <$> c_nn_thunk_set_computed_float ptr (CDouble d))

-- | Store an inline bool.
cthunkSetComputedBool :: (MonadCData m) => CThunkPtr -> Word8 -> m Bool
cthunkSetComputedBool ptr b = cdataIO (accepted <$> c_nn_thunk_set_computed_bool ptr b)

-- | Store null.
cthunkSetComputedNull :: (MonadCData m) => CThunkPtr -> m Bool
cthunkSetComputedNull ptr = cdataIO (accepted <$> c_nn_thunk_set_computed_null ptr)

-- | Store a pointer to a string's bytes.
cthunkSetComputedStr :: (MonadCData m) => CThunkPtr -> CStrPtr -> m Bool
cthunkSetComputedStr ptr str = cdataIO (accepted <$> c_nn_thunk_set_computed_str ptr str)

-- | Store a pointer to a path's bytes.
cthunkSetComputedPath :: (MonadCData m) => CThunkPtr -> CStrPtr -> m Bool
cthunkSetComputedPath ptr str = cdataIO (accepted <$> c_nn_thunk_set_computed_path ptr str)

-- | Store a CList pointer.
cthunkSetComputedList :: (MonadCData m) => CThunkPtr -> Ptr () -> m Bool
cthunkSetComputedList ptr list = cdataIO (accepted <$> c_nn_thunk_set_computed_list ptr list)

-- | Store a CAttrSet pointer.
cthunkSetComputedAttrs :: (MonadCData m) => CThunkPtr -> Ptr () -> m Bool
cthunkSetComputedAttrs ptr attrs = cdataIO (accepted <$> c_nn_thunk_set_computed_attrs ptr attrs)

-- | Store a CCtxStr pointer.
cthunkSetComputedCtxStr :: (MonadCData m) => CThunkPtr -> Ptr () -> m Bool
cthunkSetComputedCtxStr ptr ctxstr = cdataIO (accepted <$> c_nn_thunk_set_computed_ctxstr ptr ctxstr)

-- | Store a CLambda pointer.
cthunkSetComputedLambda :: (MonadCData m) => CThunkPtr -> Ptr () -> m Bool
cthunkSetComputedLambda ptr lambda = cdataIO (accepted <$> c_nn_thunk_set_computed_lambda ptr lambda)

-- | Store a builtin's index inline.
cthunkSetComputedPrimop :: (MonadCData m) => CThunkPtr -> Word32 -> m Bool
cthunkSetComputedPrimop ptr primop = cdataIO (accepted <$> c_nn_thunk_set_computed_primop ptr primop)

-- | Store a CPrimopApp pointer.
cthunkSetComputedPrimopApp :: (MonadCData m) => CThunkPtr -> Ptr () -> m Bool
cthunkSetComputedPrimopApp ptr app = cdataIO (accepted <$> c_nn_thunk_set_computed_primop_app ptr app)

-- | Replace the value of a COMPUTED cell with the value another COMPUTED
-- cell holds: a deferred application's store over the value a force that
-- re-entered it stored first, as upstream's @callFunction@ writes an app
-- value's result over whatever it holds by then.  'False', with the cell
-- unchanged, if it is not COMPUTED, is a static cell, or the other cell is
-- not COMPUTED.
cthunkReplaceComputed :: (MonadCData m) => CThunkPtr -> CThunkPtr -> m Bool
cthunkReplaceComputed ptr value = cdataIO (accepted <$> c_nn_thunk_replace_computed ptr value)

-- | Replace the value of a COMPUTED cell with a failure, leaving it
-- FAILED: a deferred application's failure over the value a force that
-- re-entered it stored first, as upstream's @handleEvalExceptionForApp@
-- (eval.cc from 2.34.0) makes the app value failed whatever it holds by
-- then.  'False', with the cell unchanged, if it is not COMPUTED or is a
-- static cell.  A null failure aborts in C.
cthunkReplaceFailed :: (MonadCData m) => CThunkPtr -> CFailurePtr -> m Bool
cthunkReplaceFailed ptr failure = cdataIO (accepted <$> c_nn_thunk_replace_failed ptr failure)

-- | Put a deferred application back to work, PENDING with a form and
-- cells: those its force found it holding ('cthunkPendingForm',
-- 'cthunkPayload'), or the pair it made as it kept the value its function
-- gave for the first of two arguments ('cthunkInnerAppliedCells'), over
-- whatever is in the cell, what a force that re-entered it left among
-- them: the force of an application that is interrupted, or ends in what
-- is no failure of the evaluation, as upstream's force of an app value
-- makes the app it saved the value's recovery (@handleEvalExceptionForApp@
-- in eval.cc from 2.34.0).  'False', with the cell unchanged, if it is
-- BLACKHOLE, which no application is, or a static cell.  A form that is no
-- application's, or null cells, abort in C.
cthunkRestoreApplication :: (MonadCData m) => CThunkPtr -> Word8 -> Ptr () -> m Bool
cthunkRestoreApplication ptr form cells = cdataIO (accepted <$> c_nn_thunk_restore_application ptr form cells)

-- | A transition's C answer: 1 when it ran, 0 when the thunk's state
-- refused it.
accepted :: CInt -> Bool
accepted = (/= 0)
