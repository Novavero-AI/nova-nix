{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | What a line a builder writes is to the build log.
--
-- A Linux or macOS builder is told, through @NIX_LOG_FD@, to write
-- messages for its logger to its standard error, and nixpkgs' stdenv
-- does: a line that begins @\@nix @ and goes on as a JSON object.  Upstream
-- reads each line of a builder's output for one before it logs the line.
-- A line it takes as a message is not a build-log line: it is not
-- printed as one and is not in the tail a failed build reports.  A line
-- that begins as a message and is not one upstream takes is reported, and
-- then logged as any other line is.
--
-- This module is the pure reading ('classifyBuilderLine'); "Nix.Builder.Log"
-- hands what it finds to the logger.  What upstream's command-line logger
-- does with the messages a builder may send is kept: a @msg@ is shown at
-- its level, the start of a file transfer shows its text, and the other
-- actions are read for what they must hold and then ignored, as that
-- logger ignores them.  Two things differ.  No activity is remembered, so
-- a @result@ for a file transfer a builder started shows nothing, where
-- that logger would print the build-log line one carries.  And upstream's
-- daemon forwards a builder's activity starts and results to its client,
-- a change of phase among them, where here only the messages shown reach
-- a daemon's client.
module Nix.Builder.LogMessage
  ( BuilderLine (..),
    classifyBuilderLine,
  )
where

import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Json (Json (..), expectJson, jsonText, jsonTypeName, parseJsonBytes, refusalText)
import Nix.Logger (Level (..))

-- | What a line a builder wrote is.
data BuilderLine
  = -- | Output of the build, for the build log: a line that does not
    -- begin as a JSON log message.
    OutputLine
  | -- | A line that begins as a JSON log message and is not one upstream
    -- takes.  The fields are the message that says why, at its level, to
    -- report first; the line is then output of the build as well.
    RefusedMessage !Level !BS.ByteString
  | -- | A JSON log message upstream takes, which is no output of the
    -- build, and the message it shows, if it shows one.
    HandledMessage !(Maybe (Level, BS.ByteString))
  deriving (Eq, Show)

-- | Read a line a builder wrote, as upstream's build log reads it.
classifyBuilderLine :: BS.ByteString -> BuilderLine
classifyBuilderLine line = case BS.stripPrefix messagePrefix line of
  Nothing -> OutputLine
  Just body -> case parseJsonBytes body of
    Left refusal -> RefusedMessage LevelError (TE.encodeUtf8 ("bad JSON log message from " <> messageSource <> ": " <> refusalText refusal))
    Right json -> case handleMessage json of
      Left reason -> RefusedMessage LevelWarn (TE.encodeUtf8 ("warning: unable to handle a JSON message from " <> messageSource <> ": " <> reason))
      Right shown -> HandledMessage shown

-- | What begins a line that is a JSON log message.
messagePrefix :: BS.ByteString
messagePrefix = "@nix "

-- | How the messages that refuse a line name the one that wrote it.
messageSource :: Text
messageSource = "the derivation builder"

-- ---------------------------------------------------------------------------
-- The actions
-- ---------------------------------------------------------------------------

-- | Handle a parsed message as upstream does for a builder, which is not
-- trusted: the message it shows, or the reason it takes the message to be
-- malformed.  Each action's members are read in upstream's order, so the
-- first one wrong is the one reported.
handleMessage :: Json -> Either Text (Maybe (Level, BS.ByteString))
handleMessage json = do
  members <- expectJson "object" (\case JsonObject found -> Just found; _ -> Nothing) json
  action <- required "action" members >>= stringOf
  case action of
    "start" -> startMessage members
    "stop" -> Nothing <$ (required "id" members >>= unsigned)
    "result" -> Nothing <$ resultMessage members
    "setPhase" -> Nothing <$ (required "phase" members >>= stringOf)
    "msg" -> do
      verbosity <- required "level" members >>= unsigned
      message <- required "msg" members >>= stringOf
      pure (shownAt verbosity (TE.encodeUtf8 message))
    _ -> Right Nothing

-- | The start of an activity.  Upstream registers only a file transfer
-- from a builder, and its logger prints the text of one with an ellipsis
-- after it, where it has any.
startMessage :: Map Text Json -> Either Text (Maybe (Level, BS.ByteString))
startMessage members = do
  kind <- required "type" members >>= unsigned
  when (kind /= unknownActivity && (kind < firstActivityType || kind > lastActivityType)) $
    Left ("unknown activity type " <> showText kind)
  if kind /= fileTransferActivity
    then Right Nothing
    else do
      verbosity <- required "level" members >>= unsigned
      _ <- required "id" members >>= unsigned
      checkFields members
      description <- required "text" members >>= stringOf
      pure (if T.null description then Nothing else shownAt verbosity (TE.encodeUtf8 description <> "..."))

-- | The result of an activity: its type must be one upstream has, and
-- its fields must be well formed.
resultMessage :: Map Text Json -> Either Text ()
resultMessage members = do
  _ <- required "id" members >>= unsigned
  kind <- required "type" members >>= unsigned
  when (kind < firstResultType || kind > lastResultType) $
    Left ("unknown result type " <> showText kind)
  checkFields members

-- | Upstream's check of an activity's or a result's @fields@, which may be
-- left out: an array of unsigned numbers and strings.
checkFields :: Map Text Json -> Either Text ()
checkFields members = traverse_ fields (Map.lookup "fields" members)
  where
    fields value = expectJson "array" (\case JsonArray elements -> Just elements; _ -> Nothing) value >>= traverse_ field
    field = \case
      JsonString _ -> Right ()
      JsonInt number | number >= 0 -> Right ()
      other -> Left ("unsupported JSON type " <> showText (valueTypeNumber other))

-- | The number nlohmann gives the type of a value, which a field of a type
-- upstream does not take is named by.
valueTypeNumber :: Json -> Integer
valueTypeNumber = \case
  JsonNull -> 0
  JsonObject _ -> 1
  JsonArray _ -> 2
  JsonString _ -> 3
  JsonBool _ -> 4
  JsonInt number
    | number < 0 -> 5
    | otherwise -> 6
  JsonFloat _ -> 7

-- | A message at the verbosity a builder gave it, as upstream's logger
-- shows it at the default verbosity: levels up to info, and nothing
-- above them.
shownAt :: Integer -> BS.ByteString -> Maybe (Level, BS.ByteString)
shownAt verbosity message = (,message) <$> lookup verbosity levels
  where
    levels = [(0, LevelError), (1, LevelWarn), (2, LevelNotice), (3, LevelInfo)]

-- ---------------------------------------------------------------------------
-- Members, as upstream's accessors refuse them
-- ---------------------------------------------------------------------------

-- | A member of an object, or upstream's refusal of an object without it.
required :: Text -> Map Text Json -> Either Text Json
required key members =
  maybe (Left ("Expected JSON object to contain key '" <> key <> "' but it doesn't: " <> jsonText (JsonObject members))) Right (Map.lookup key members)

-- | A string, or upstream's refusal of a value of another type.
stringOf :: Json -> Either Text Text
stringOf = expectJson "string" (\case JsonString text -> Just text; _ -> Nothing)

-- | An unsigned integer, or upstream's refusal of a value of another type,
-- which names a negative integer and a float as nlohmann does.
unsigned :: Json -> Either Text Integer
unsigned = \case
  JsonInt number | number >= 0 -> Right number
  other -> Left ("Expected JSON value to be an unsigned integral number but it is of type '" <> typeNamed other <> "': " <> jsonText other)
  where
    typeNamed = \case
      JsonInt _ -> "signed integral number"
      JsonFloat _ -> "floating point number"
      other -> jsonTypeName other

-- | A number as the text a message holds it as.
showText :: Integer -> Text
showText = T.pack . show

-- ---------------------------------------------------------------------------
-- Upstream's numbering
-- ---------------------------------------------------------------------------

-- | The activity type upstream keeps no activity for.
unknownActivity :: Integer
unknownActivity = 0

-- | The first and last of the activity types a message may name.
firstActivityType, lastActivityType :: Integer
firstActivityType = 100
lastActivityType = 113

-- | The one activity type a builder may start: a file transfer.
fileTransferActivity :: Integer
fileTransferActivity = 101

-- | The first and last of the result types a message may name.
firstResultType, lastResultType :: Integer
firstResultType = 100
lastResultType = 109
