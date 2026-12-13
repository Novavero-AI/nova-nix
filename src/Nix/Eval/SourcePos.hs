-- | Source positions as the evaluator keeps them: a t'PosIdx' stored beside
-- an attribute, read back as a file, line and column on demand, and
-- written as upstream's messages write one.
--
-- A position is recorded when the construct it belongs to is compiled, as
-- three words in the bytecode data buffer: the file it is in, two past the
-- index of its path among the code's strings ('fileWordBias'; 'noFile'
-- and 'stdinFile' for text with no file behind it), its line and its
-- column.  The path is a string and not a symbol, as upstream keeps a file
-- in a position's origin and not in its symbol table (@PosTable::Origin@
-- in pos-table.hh).  Its index is one past the record's offset, so 0 is
-- free to mean no position, the bias upstream's @PosIdx@ carries for the
-- same reason (@noPos@ in pos-idx.hh, @PosTable::add@ in pos-table.hh, at
-- 2.24.9).  The record lives as long as the bytecode that refers to it,
-- and is never written again.
module Nix.Eval.SourcePos
  ( -- * Indices
    PosIdx (..),
    noPos,

    -- * Recording
    PosRecorder,
    newPosRecorder,
    recordPos,

    -- * Reading back
    RecordedPos (..),
    lookupPos,
    printPos,
    stringOrigin,

    -- * The source of derivation
    derivationWrapperOrigin,
    inDerivationWrapper,
  )
where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Word (Word32)
import Nix.Eval.CBytecode (cbcData, cbcEmitData, cbcEmitText, cbcStringText)
import Nix.Eval.CData (MonadCData)
import Nix.Expr.Print (positionText, stringOrigin)
import Nix.Expr.Types (SourceOrigin (..), SrcPos (..), stdinName)

-- | Where something was defined: 'noPos', or the index of a recorded
-- position.
newtype PosIdx = PosIdx {unPosIdx :: Word32}
  deriving (Eq, Show)

-- | Defined nowhere in source: a builtin's attribute, or one a builtin
-- made.
noPos :: PosIdx
noPos = PosIdx 0

-- | The file words of a position in text with no file behind it: an
-- @--expr@ string's ('noFile') and standard input's ('stdinFile').  A
-- file's word is 'fileWordBias' past its path's string index, so it
-- cannot be mistaken for either.
noFile, stdinFile :: Word32
noFile = 0
stdinFile = 1

-- | How far a file's word is past its path's string index.
fileWordBias :: Word32
fileWordBias = 2

-- | Records the positions of one compilation.  It remembers the last
-- origin it recorded and that origin's file word, because the positions
-- of one parse share their origin, and storing the path again for each
-- one would copy it as many times.
newtype PosRecorder = PosRecorder (IORef (Maybe SeenOrigin))

-- | An origin and its file word.
data SeenOrigin = SeenOrigin !SourceOrigin !Word32

-- | A recorder that has seen no origin yet.
newPosRecorder :: IO PosRecorder
newPosRecorder = PosRecorder <$> newIORef Nothing

-- | Record a position for the evaluator to read back.  A line or column
-- past 32 bits records 'noPos', as upstream's position table cannot
-- address one either.
recordPos :: PosRecorder -> SrcPos -> IO PosIdx
recordPos (PosRecorder seen) (SrcPos origin line column) = case (toWord32 line, toWord32 column) of
  (Just lineWord, Just columnWord) -> do
    file <- fileWord
    offset <- cbcEmitData file
    _ <- cbcEmitData lineWord
    _ <- cbcEmitData columnWord
    pure (PosIdx (offset + 1))
  _ -> pure noPos
  where
    fileWord = do
      remembered <- readIORef seen
      case remembered of
        Just (SeenOrigin known word) | known == origin -> pure word
        _ -> do
          word <- storedFile origin
          writeIORef seen (Just (SeenOrigin origin word))
          pure word
    storedFile (SourceFile path) = (+ fileWordBias) <$> cbcEmitText path
    storedFile (SourceText _) = pure noFile
    storedFile SourceStdin = pure stdinFile
    toWord32 n
      | n >= 0 && toInteger n <= toInteger (maxBound :: Word32) = Just (fromIntegral n)
      | otherwise = Nothing

-- | A recorded position, read back.
data RecordedPos
  = -- | A line and column in the file at this path.
    PosInFile !Text !Int !Int
  | -- | A line and column in text with no file behind it, such as an
    -- @--expr@ string.
    PosInText !Int !Int
  | -- | A line and column in what was read from standard input.
    PosInStdin !Int !Int
  deriving (Eq, Show)

-- | Read a position back, or 'Nothing' for 'noPos'.
lookupPos :: (MonadCData m) => PosIdx -> m (Maybe RecordedPos)
lookupPos (PosIdx 0) = pure Nothing
lookupPos (PosIdx idx) = do
  let offset = idx - 1
  file <- cbcData offset
  line <- fromIntegral <$> cbcData (offset + 1)
  column <- fromIntegral <$> cbcData (offset + 2)
  Just <$> recorded file line column
  where
    recorded file line column
      | file == noFile = pure (PosInText line column)
      | file == stdinFile = pure (PosInStdin line column)
      | otherwise = (\path -> PosInFile path line column) <$> cbcStringText (file - fileWordBias)

-- | A position as upstream's messages write one, @Pos::print@ with its
-- origin (position.cc): its origin, then a colon and its line, then a
-- colon and its column unless that is 0.  The origin of a position in a
-- file is the file's path, as upstream shows a file it reads from the
-- filesystem, of one in what was read from standard input 'stdinName',
-- upstream's @Pos::Stdin@, and of one in other text with no file behind
-- it, such as an @--expr@ string, @string@ in guillemets, upstream's
-- @Pos::String@.  'noPos' is upstream's empty @Pos@, at line 0 of @none@
-- in guillemets.
printPos :: (MonadCData m) => PosIdx -> m Text
printPos idx = written <$> lookupPos idx
  where
    written (Just (PosInFile path line column)) = positionText path line column
    written (Just (PosInText line column)) = positionText stringOrigin line column
    written (Just (PosInStdin line column)) = positionText stdinName line column
    written Nothing = positionText noOrigin 0 0

-- | The origin upstream writes for a position with none (@Pos::print@ in
-- position.cc), escaped as 'stringOrigin' is.
noOrigin :: Text
noOrigin = "\x00ABnone\x00BB"

-- | Where the source of @derivation@ is ("Nix.Builtins"): upstream
-- evaluates its wrapper as the file @derivation-internal.nix@ of an
-- in-memory accessor (@derivationInternal@, eval.cc at 2.24.9), and a
-- position in this one reports the same file, as its path there.
derivationWrapperOrigin :: SourceOrigin
derivationWrapperOrigin = SourceFile "/derivation-internal.nix"

-- | Whether a position is in the source of @derivation@, as upstream asks
-- whether a position's origin is its @derivationInternal@.
inDerivationWrapper :: RecordedPos -> Bool
inDerivationWrapper (PosInFile path _ _) = SourceFile path == derivationWrapperOrigin
inDerivationWrapper (PosInText _ _) = False
inDerivationWrapper (PosInStdin _ _) = False
