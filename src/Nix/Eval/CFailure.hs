{-# LANGUAGE LambdaCase #-}

-- | The failure a value keeps (@cbits\/nn_failure.h@), via FFI.
--
-- A thunk whose force failed keeps the failure, and a later force raises
-- it again without evaluating, as upstream's failed value holds the
-- exception its force threw (@Value::Failed@ in value.hh, and
-- @handleEvalExceptionForThunk@ in eval.cc, from 2.34.0).  A failure is
-- its kind, the status the command exits with, its message and its lines
-- of context.  Every value the failure unwinds through holds the one
-- failure, which takes each line as the evaluator adds it, as upstream's
-- values hold the one exception object every frame adds its line to.
--
-- The evaluator's exception names its failure by serial
-- ('cfailureSerial'), which no other failure of the process has, so an
-- exception that outlives its failure finds nothing ('cfailureFind').
-- Failures are tracked and freed in bulk at arena teardown, or one by one
-- by the region collector ("Nix.Eval.CRegion") once no value holds them,
-- so a failure, like every value, lives in C and holds nothing in GHC's
-- heap.
module Nix.Eval.CFailure
  ( -- * Opaque handle
    NnFailure,
    CFailurePtr,

    -- * Kinds
    FailureKind (..),

    -- * Lifecycle
    cfailureNew,
    cfailureAddLine,
    cfailureFind,

    -- * Accessors
    cfailureSerial,
    cfailureKind,
    cfailureStatus,
    cfailureMessage,
    cfailureLines,
  )
where

import Control.Monad (unless)
import qualified Data.ByteString.Unsafe as BSU
import Data.Foldable (traverse_)
import Data.Int (Int32)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Foreign as TF
import Data.Word (Word32, Word64, Word8)
import Foreign.C.String (CString)
import Foreign.C.Types (CChar, CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Nix.Eval.CData (MonadCData, cdataIO)
import Nix.Eval.CStatus (cInvariantViolated, cStatusFailure, checkedCPtr)

-- | Phantom type for C-side @nn_failure_t@.
data NnFailure

-- | Pointer to a C-allocated failure.
type CFailurePtr = Ptr NnFailure

-- ---------------------------------------------------------------------------
-- FFI imports (all unsafe - no callbacks, fast data access)
-- ---------------------------------------------------------------------------

foreign import ccall unsafe "nn_failure_new"
  c_nn_failure_new :: Word8 -> Int32 -> CString -> CSize -> IO CFailurePtr

foreign import ccall unsafe "nn_failure_add_line"
  c_nn_failure_add_line :: CFailurePtr -> CString -> CSize -> IO CInt

foreign import ccall unsafe "nn_failure_find"
  c_nn_failure_find :: Word64 -> IO CFailurePtr

foreign import ccall unsafe "nn_failure_serial"
  c_nn_failure_serial :: CFailurePtr -> IO Word64

foreign import ccall unsafe "nn_failure_kind"
  c_nn_failure_kind :: CFailurePtr -> IO Word8

foreign import ccall unsafe "nn_failure_status"
  c_nn_failure_status :: CFailurePtr -> IO Int32

foreign import ccall unsafe "nn_failure_message"
  c_nn_failure_message :: CFailurePtr -> Ptr Word32 -> IO (Ptr CChar)

foreign import ccall unsafe "nn_failure_line_count"
  c_nn_failure_line_count :: CFailurePtr -> IO Word32

foreign import ccall unsafe "nn_failure_line"
  c_nn_failure_line :: CFailurePtr -> Word32 -> Ptr Word32 -> IO (Ptr CChar)

-- ---------------------------------------------------------------------------
-- Kinds
-- ---------------------------------------------------------------------------

-- | The kind of a failure, which decides how it is raised again.  In C it
-- is a byte, the @NN_FAILURE_*@ macros of @cbits\/nn_failure.h@, which
-- 'kindByte' and 'cfailureKind' translate and which stay in lockstep with
-- them.
data FailureKind
  = -- | What @builtins.tryEval@ catches: @builtins.throw@ and a failed
    -- @assert@.
    FailureThrown
  | -- | Any other error of the expression's own.
    FailureError
  | -- | @builtins.abort@ and infinite recursion.
    FailureAbort
  | -- | An error that is not the expression's, such as a file it reads that
    -- is not there.
    FailureOutside
  | -- | The refusal of an import from derivation.
    FailureImport
  deriving (Eq, Show)

-- | A kind as C numbers it.
kindByte :: FailureKind -> Word8
kindByte FailureThrown = 0
kindByte FailureError = 1
kindByte FailureAbort = 2
kindByte FailureOutside = 3
kindByte FailureImport = 4

-- ---------------------------------------------------------------------------
-- Lifecycle
-- ---------------------------------------------------------------------------

-- | A new failure of a kind, exiting with a status, with a message and
-- lines of context, outermost first.  The NULL @nn_failure_new@ answers when it
-- refuses (@cbits\/nn_failure.h@ says when), and a line it cannot add,
-- are raised as 'Nix.Eval.CStatus.CStatusError'.
cfailureNew :: (MonadCData m) => FailureKind -> Int -> Text -> [Text] -> m CFailurePtr
cfailureNew kind status message trace = do
  failure <-
    cdataIO . TF.withCStringLen message $ \(bytes, len) ->
      checkedCPtr "nn_failure_new" =<< c_nn_failure_new (kindByte kind) (fromIntegral status) bytes (fromIntegral len)
  traverse_ (cfailureAddLine failure) (reverse trace)
  pure failure

-- | Add a line of context outside the ones the failure holds.  A line it
-- cannot hold is raised as 'Nix.Eval.CStatus.CStatusError'.
cfailureAddLine :: (MonadCData m) => CFailurePtr -> Text -> m ()
cfailureAddLine failure line =
  cdataIO . TF.withCStringLen line $ \(bytes, len) -> do
    status <- c_nn_failure_add_line failure bytes (fromIntegral len)
    unless (status == 0) $
      cStatusFailure "nn_failure_add_line" "the line cannot be held (allocation failure, or longer than 4 GiB)"

-- | The failure with a serial, or 'Nothing' once it is freed.
cfailureFind :: (MonadCData m) => Word64 -> m (Maybe CFailurePtr)
cfailureFind serial = cdataIO $ do
  failure <- c_nn_failure_find serial
  pure (if failure == nullPtr then Nothing else Just failure)

-- ---------------------------------------------------------------------------
-- Accessors
-- ---------------------------------------------------------------------------

-- | The serial, which no other failure of the process has had or will
-- have, and which is never 0.
cfailureSerial :: (MonadCData m) => CFailurePtr -> m Word64
cfailureSerial = cdataIO . c_nn_failure_serial

-- | The kind.  A byte that numbers no kind is a failure no constructor
-- made, raised as 'Nix.Eval.CStatus.CInvariantViolated'.
cfailureKind :: (MonadCData m) => CFailurePtr -> m FailureKind
cfailureKind failure =
  cdataIO $
    c_nn_failure_kind failure >>= \case
      0 -> pure FailureThrown
      1 -> pure FailureError
      2 -> pure FailureAbort
      3 -> pure FailureOutside
      4 -> pure FailureImport
      other -> cInvariantViolated "nn_failure_kind" ("no failure has kind " ++ show other)

-- | The status the command exits with.
cfailureStatus :: (MonadCData m) => CFailurePtr -> m Int
cfailureStatus failure = cdataIO (fromIntegral <$> c_nn_failure_status failure)

-- | The message.
cfailureMessage :: (MonadCData m) => CFailurePtr -> m Text
cfailureMessage failure = cdataIO (textAt "nn_failure_message" (c_nn_failure_message failure))

-- | The lines of context, outermost first.
cfailureLines :: (MonadCData m) => CFailurePtr -> m [Text]
cfailureLines failure = cdataIO $ do
  count <- c_nn_failure_line_count failure
  mapM (textAt "nn_failure_line" . c_nn_failure_line failure) (reverse (take (fromIntegral count) [0 ..]))

-- | The text whose bytes a reader at @site@ answers, with their count in
-- the length it is handed.  The bytes were copied from text, so bytes
-- that are not UTF-8 are a failure no text made.
textAt :: String -> (Ptr Word32 -> IO (Ptr CChar)) -> IO Text
textAt site reader = alloca $ \lenPtr -> do
  bytes <- reader lenPtr
  len <- peek lenPtr
  view <- BSU.unsafePackCStringLen (bytes, fromIntegral len)
  case TE.decodeUtf8' view of
    Right text -> pure text
    Left _ -> cInvariantViolated site "a failure's text holds bytes that are not UTF-8"
