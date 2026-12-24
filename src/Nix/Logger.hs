-- | Where the library reports what it is doing while it does it.
--
-- An operation with something to say as it runs (a wait on a lock, a
-- step of a collection, a warning, a line its builder wrote) says it to
-- the t'Logger' it was given and never writes to standard error itself,
-- so the program running it decides where each report goes.  A message
-- has a level, and a build, a substitution or a copy is an activity
-- ('withActivity'), so a daemon can pass each on to its client as
-- upstream's daemon passes on its logger's calls.  'handleLogger'
-- writes them to a handle, a message, a build line or the line a build, a
-- check or a copy starts with filtered for the terminal as upstream's
-- default logger filters one ('filterLogLine').
-- A message upstream's logger lays out under a lead, as an error is, is
-- laid out here the same way ('indentedUnder').
module Nix.Logger
  ( -- * Loggers
    Logger (..),
    BuildLogDisplay (..),
    Level (..),
    logTextAt,
    logMessage,
    logWarning,
    logWarningBytes,
    logWarningInfo,
    logError,
    plainLogger,
    handleLogger,

    -- * Activities
    ActivityStart (..),
    Started (..),
    withActivity,
    withBuildActivity,
    startLine,
    activityText,
    checkingVerb,
    localStoreUrl,

    -- * Terminal filter
    EscapeFilter (..),
    filterLogLine,
    escapeFilterFor,

    -- * Colours
    ansiBold,
    ansiRed,
    ansiGreen,
    ansiMagenta,
    ansiNormal,

    -- * Message layout
    indentedUnder,
  )
where

import Control.Concurrent.MVar (modifyMVarMasked_, newMVar, readMVar)
import Control.Exception (IOException, bracket, catch)
import Control.Monad ((>=>))
import Data.Bits (shiftL, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (traverse_)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Nix.Environment (EnvLookup (..), lookupEnvBytes)
import Nix.ErrorText (errorPrefix)
import Nix.Logger.CharacterWidth (codePointColumns)
import Nix.Store.Path (StoreDir, StorePath, defaultStoreDir, storePathToText)
import System.IO (Handle, hIsTerminalDevice)

-- ---------------------------------------------------------------------------
-- Loggers
-- ---------------------------------------------------------------------------

-- | What an operation reports through.  Several threads may report through
-- one at once, and it takes each thing it is told whole.
data Logger = Logger
  { -- | A message for the user at a level, one line without its line
    -- feed: a wait on a lock, a step of a collection, a warning
    -- ('logMessage', 'logWarning').  A message is bytes, as upstream's is,
    -- since it may hold what a builder wrote.
    logAt :: !(Level -> BS.ByteString -> IO ()),
    -- | An error or a warning as upstream's logger reports one, at its
    -- level, which it hands the bytes laid out under the level's lead
    -- ('logError', 'logWarningInfo') and no line feed after them: a logger
    -- that writes lines ends them with one, as it ends any message, and a
    -- daemon sends them to its client as they are.
    logErrorInfo :: !(Level -> BS.ByteString -> IO ()),
    -- | Whether this logger prints a builder's lines as they complete.
    logBuildDisplay :: !BuildLogDisplay,
    -- | A line a builder wrote, as the line completed: its bytes,
    -- unfiltered, without the line feed ("Nix.Builder.Log"), for the
    -- activity this logger reports for.  A logger drops a line it cannot
    -- deliver rather than throw, since a build is not to fail over its
    -- log.
    logBuildLine :: !(BS.ByteString -> IO ()),
    -- | That the builder this logger's lines are of runs, once its process
    -- has started and its sandbox, if it has one, is set up: what the
    -- activity of a build waits for ('withBuildActivity').  It is told
    -- before any of the builder's lines, and may be told more than once.
    logBuilderRuns :: !(IO ()),
    -- | Start an activity ('withActivity'): what is reported within it
    -- goes as the t'Started' it gives says.
    logActivity :: !(ActivityStart -> IO Started)
  }

-- | An activity that has started.
data Started = Started
  { -- | Where a line its builder wrote goes.
    startedLine :: !(BS.ByteString -> IO ()),
    -- | Start an activity that is part of this one, as upstream's activity
    -- is the parent of those started while it is the current one.
    startedActivity :: !(ActivityStart -> IO Started),
    -- | Stop it.
    startedStop :: !(IO ())
  }

-- | Whether a logger prints the lines a builder writes.  A failed
-- builder's report adds the last of those lines, and the command that
-- shows them all, only where the logger does not print them.
data BuildLogDisplay
  = -- | It prints each line as it completes, as the command line does.
    PrintsBuildLog
  | -- | It does not print them itself: a daemon's sends each to its client
    -- as a result, which the client may or may not show.
    OmitsBuildLog
  deriving (Eq, Show)

-- | How much a message matters, as upstream's levels rank it.
data Level
  = -- | Upstream's @lvlError@, which every reader is shown.
    LevelError
  | -- | Upstream's @lvlWarn@.
    LevelWarn
  | -- | Upstream's @lvlNotice@, which its command line shows by default.
    LevelNotice
  | -- | Upstream's @lvlInfo@, which its command line shows by default.
    LevelInfo
  deriving (Eq, Show)

-- | Report a message that is text at a level, as its UTF-8 bytes.
logTextAt :: Logger -> Level -> Text -> IO ()
logTextAt logger level = logAt logger level . TE.encodeUtf8

-- | Report a message at upstream's info level, which its command line
-- shows by default.
logMessage :: Logger -> Text -> IO ()
logMessage logger = logTextAt logger LevelInfo

-- | Report a warning: the message after upstream's @warning: @ prefix, at
-- its warning level.
logWarning :: Logger -> Text -> IO ()
logWarning logger = logWarningBytes logger . TE.encodeUtf8

-- | 'logWarning' of a message that is bytes, as one quoting source is.
logWarningBytes :: Logger -> BS.ByteString -> IO ()
logWarningBytes logger = logAt logger LevelWarn . (warningLead <>)

-- | Report an error: the message laid out under upstream's @error: @ lead,
-- as its logger prints one ('indentedUnder').
logError :: Logger -> BS.ByteString -> IO ()
logError logger = logErrorInfo logger LevelError . indentedUnder (TE.encodeUtf8 errorPrefix)

-- | Report a warning as upstream's logger reports one it is handed as an
-- error's record, at its warning level: the message laid out under the
-- @warning: @ lead, as 'logError' lays out an error.  'logWarning' is
-- upstream's other warning, a line of text with the lead before it.
logWarningInfo :: Logger -> BS.ByteString -> IO ()
logWarningInfo logger = logErrorInfo logger LevelWarn . indentedUnder warningLead

-- | The lead upstream's logger puts before a warning.
warningLead :: BS.ByteString
warningLead = "warning: "

-- | A logger over a message sink and a build-line sink, whose activities,
-- and those that are part of them, send their builders' lines to that
-- sink and start and stop with nothing to say.
plainLogger :: (Level -> BS.ByteString -> IO ()) -> (BS.ByteString -> IO ()) -> Logger
plainLogger message line =
  Logger
    { logAt = message,
      logErrorInfo = message,
      logBuildDisplay = PrintsBuildLog,
      logBuildLine = line,
      logBuilderRuns = pure (),
      logActivity = activity
    }
  where
    activity _ = pure Started {startedLine = line, startedActivity = activity, startedStop = pure ()}

-- | A logger writing each message and each build line to a handle, on a
-- line of its own.  Each is filtered ('filterLogLine') and goes out in one
-- write, as upstream's default logger writes a message or a line to
-- standard error, and one the handle fails to take is dropped, as
-- upstream's logger ignores a failing write, so a reader that went away
-- does not fail the build.  An activity's start writes the line
-- 'startLine' gives it, if any, as upstream's default logger writes an
-- activity's text as it starts, and its stop writes nothing.  The command
-- line passes standard error, with the filter 'escapeFilterFor' finds for
-- it.
handleLogger :: EscapeFilter -> Handle -> Logger
handleLogger escapes handle = (plainLogger (const write) write) {logActivity = activity}
  where
    activity start = Started {startedLine = write, startedActivity = activity, startedStop = pure ()} <$ traverse_ write (startLine start)
    write bytes = BS.hPut handle (BS8.snoc (filterLogLine escapes bytes) '\n') `catch` dropWrite
    dropWrite :: IOException -> IO ()
    dropWrite _ = pure ()

-- ---------------------------------------------------------------------------
-- Activities
-- ---------------------------------------------------------------------------

-- | What an activity is.
data ActivityStart
  = -- | A derivation's build, and the machine a daemon said it is on, where
    -- it is on another.
    Building !StorePath !(Maybe Text)
  | -- | A derivation built again, its outputs compared with those the
    -- store holds.
    Checking !StorePath
  | -- | A path substituted from the cache at a URL.
    Substituting !StorePath !Text
  | -- | A path copied from the store at one URL into the store at
    -- another, as a substitution copies one from its cache into this
    -- store ('localStoreUrl'), said as 'activityText' says it.
    Copying !StorePath !Text !Text
  deriving (Eq, Show)

-- | Run an action as an activity: it reports through the logger given,
-- which takes its builder's lines as the activity's and starts its
-- activities as parts of this one, as the activity's t'Started' says, and
-- the activity stops as the action ends, however it ends.
withActivity :: Logger -> ActivityStart -> (Logger -> IO a) -> IO a
withActivity logger start action =
  bracket (logActivity logger start) startedStop $ \started ->
    action logger {logBuildLine = startedLine started, logActivity = startedActivity started}

-- | 'withActivity' for a build, whose activity starts only once its builder
-- runs ('logBuilderRuns'), however often that is told of, and never does
-- where the build ends first.  What is reported before then is reported
-- through the logger given.
withBuildActivity :: Logger -> ActivityStart -> (Logger -> IO a) -> IO a
withBuildActivity logger start action =
  bracket (newMVar Nothing) (readMVar >=> traverse_ startedStop) $ \begun -> do
    let reporting before running = readMVar begun >>= maybe before running
    action
      logger
        { logBuilderRuns = modifyMVarMasked_ begun (maybe (Just <$> logActivity logger start) (pure . Just)),
          logBuildLine = \line -> reporting (logBuildLine logger line) (`startedLine` line),
          logActivity = \part -> reporting (logActivity logger part) (`startedActivity` part)
        }

-- | The line the command line writes as an activity starts, as upstream's
-- default logger does: the activity's text ('activityText') with an
-- ellipsis after it, its paths spelled under the logical store directory.
startLine :: ActivityStart -> Maybe BS.ByteString
startLine = fmap (<> activityEllipsis) . activityText defaultStoreDir

-- | What an activity says it is, as upstream words it, its paths spelled
-- under the store directory given.  A substitution says nothing, as the
-- copy it makes says where the path comes from.
activityText :: StoreDir -> ActivityStart -> Maybe BS.ByteString
activityText storeDir start = case start of
  Building drv machine -> Just (naming buildingVerb drv <> maybe BS.empty (\name -> " on '" <> TE.encodeUtf8 name <> "'") machine)
  Checking drv -> Just (naming checkingVerb drv)
  Substituting _ _ -> Nothing
  Copying path from to -> Just (copyingText storeDir path from to)
  where
    naming verb drv = verb <> TE.encodeUtf8 (storePathToText storeDir drv) <> "'"

-- | What a build's text says before the derivation it names.
buildingVerb :: BS.ByteString
buildingVerb = "building '"

-- | What a check's text says before the derivation it names, which tells one
-- from a build, an activity of the same type.
checkingVerb :: BS.ByteString
checkingVerb = "checking outputs of '"

-- | What upstream's logger writes after an activity's text as it starts.
activityEllipsis :: BS.ByteString
activityEllipsis = "..."

-- | What a copy of a path from the store at one URL into the store at
-- another says, as upstream words it: the store it goes to alone where
-- the one it comes from is a local store or a daemon named by its scheme
-- alone, else the store it comes from alone where the one it goes to is,
-- else both, the path spelled under the store directory given.
copyingText :: StoreDir -> StorePath -> Text -> Text -> BS.ByteString
copyingText storeDir path from to = TE.encodeUtf8 ("copying path '" <> storePathToText storeDir path <> "' " <> places)
  where
    places
      | from `elem` schemeOnlyStoreUrls = "to '" <> to <> "'"
      | to `elem` schemeOnlyStoreUrls = "from '" <> from <> "'"
      | otherwise = "from '" <> from <> "' to '" <> to <> "'"

-- | The URLs upstream names a store by when the store is a local store or
-- a daemon given by its scheme alone, with no authority: @local@ and
-- @daemon@, which it keeps for those two opened with no settings of their
-- own, and @local:\/\/@ and @unix:\/\/@ for them opened with some.
schemeOnlyStoreUrls :: [Text]
schemeOnlyStoreUrls = [localStoreUrl, "daemon", "local://", "unix://"]

-- | The URL upstream names its local store by when it is opened with no
-- settings of its own: the store a substitution copies a path into.
localStoreUrl :: Text
localStoreUrl = "local"

-- ---------------------------------------------------------------------------
-- Terminal filter
-- ---------------------------------------------------------------------------

-- | Which escape sequences a build-log line keeps on its way to the user.
data EscapeFilter
  = -- | Keep colour (an SGR sequence, CSI ending in @m@) and drop the rest,
    -- for a terminal that renders it.
    KeepColour
  | -- | Drop every escape sequence.
    DropEscapes
  deriving (Eq, Show)

-- | A build-log line, or a message of several lines, as upstream's default
-- logger writes it to standard error (@filterANSIEscapes@ in terminal.cc
-- at 2.36.0, at the unlimited width its logger passes): an escape
-- sequence is dropped unless the filter keeps it, an operating system
-- command, such as a terminal's hyperlink, with all it holds; a tab
-- becomes spaces up to the next multiple of eight columns; a bell or
-- carriage return is dropped; and every other byte is kept.  The columns
-- are those of the characters kept, each as many as upstream gives its
-- code point ('codePointColumns'), counted on through the lines of a
-- message, a line feed taking none as no control character does.
filterLogLine :: EscapeFilter -> BS.ByteString -> BS.ByteString
filterLogLine escapes = BL.toStrict . BB.toLazyByteString . go 0
  where
    go :: Int -> BS.ByteString -> BB.Builder
    go !column bytes =
      let (printable, rest) = BS.span (within printableAscii) bytes
       in BB.byteString printable <> special (column + BS.length printable) rest
    special column bytes = case BS.uncons bytes of
      Nothing -> mempty
      Just (byte, rest)
        | byte == escapeByte ->
            let (escape, after) = escapeSequence rest
                escapeBytes = BS.cons byte (BS.take (BS.length rest - BS.length after) rest)
             in kept escape escapeBytes <> go column after
        | byte == tabByte ->
            let width = tabStop - column `mod` tabStop
             in BB.byteString (BS.replicate width spaceByte) <> go (column + width) rest
        | byte == bellByte || byte == carriageReturnByte -> go column rest
        | otherwise ->
            let character = characterAt byte rest
                (taken, after) = BS.splitAt (characterBytes character) bytes
             in BB.byteString taken <> go (column + characterColumns character) after
    kept escape escapeBytes
      | escapes == KeepColour && escape == ColourEscape = BB.byteString escapeBytes
      | otherwise = mempty

-- | What an escape sequence does, as far as the filter cares.
data EscapeKind = ColourEscape | OtherEscape
  deriving (Eq)

-- | The kind of escape the bytes after an ESC begin, and the bytes after
-- its sequence, as upstream's filter reads one (@eatEscape@ in
-- terminal.cc at 2.36.0).  After @[@ it is a control sequence: its
-- parameter bytes, its intermediate bytes and its final byte, where one
-- follows them.  After @]@ it is an operating system command, a
-- terminal's hyperlink or window title: every byte up to the ESC or the
-- bell that ends it, that byte, and the backslash after such an ESC, or
-- every byte left where nothing ends it.  Else it is the one byte a
-- two-byte escape takes, or nothing.
escapeSequence :: BS.ByteString -> (EscapeKind, BS.ByteString)
escapeSequence bytes = case BS.uncons bytes of
  Just (byte, afterIntroducer)
    | byte == csiByte ->
        let afterParameters = BS.dropWhile (within csiParameterBytes) afterIntroducer
            afterIntermediates = BS.dropWhile (within csiIntermediateBytes) afterParameters
         in case BS.uncons afterIntermediates of
              Just (final, after)
                | within csiFinalBytes final -> (if final == sgrFinalByte then ColourEscape else OtherEscape, after)
              _ -> (OtherEscape, afterIntermediates)
    | byte == oscByte -> (OtherEscape, afterCommandEnd (BS.dropWhile (not . endsCommand) afterIntroducer))
    | within escapeFinalBytes byte -> (OtherEscape, afterIntroducer)
  _ -> (OtherEscape, bytes)
  where
    endsCommand byte = byte == escapeByte || byte == bellByte
    afterCommandEnd ended = case BS.uncons ended of
      Just (end, after)
        | end == escapeByte, Just (next, afterBackslash) <- BS.uncons after, next == backslashByte -> afterBackslash
        | otherwise -> after
      Nothing -> ended

-- | A character at the start of some bytes.
data Character = Character
  { -- | How many of the bytes it takes.
    characterBytes :: !Int,
    -- | How many columns it takes.
    characterColumns :: !Int
  }

-- | The character a byte starts, given the bytes after it, as upstream's
-- filter reads one (@charWidthUTF8Helper@ in terminal.cc at 2.36.0).  A
-- UTF-8 lead byte takes the continuation bytes it announces, and the
-- columns of the code point they spell ('codePointColumns'), an overlong
-- spelling included, or as many columns as bytes where they spell one
-- past U+10FFFF.  A lead byte followed by fewer continuation bytes than
-- it announces takes those it has, and as many columns as bytes.  Any
-- other byte stands alone: an ASCII one takes its code point's columns,
-- and one that starts no character takes one.
characterAt :: Word8 -> BS.ByteString -> Character
characterAt lead rest
  | lead < asciiLimit = Character {characterBytes = 1, characterColumns = codePointColumns (fromIntegral lead)}
  | lead .&. 0xE0 == 0xC0 = continued 1 (lead .&. 0x1F)
  | lead .&. 0xF0 == 0xE0 = continued 2 (lead .&. 0x0F)
  | lead .&. 0xF8 == 0xF0 = continued 3 (lead .&. 0x07)
  | otherwise = Character {characterBytes = 1, characterColumns = 1}
  where
    continued announced leadBits =
      let continuation = BS.takeWhile isContinuation (BS.take announced rest)
          size = 1 + BS.length continuation
          codePoint = BS.foldl' (\high byte -> high `shiftL` 6 .|. fromIntegral (byte .&. 0x3F)) (fromIntegral leadBits) continuation
       in Character
            { characterBytes = size,
              characterColumns = if BS.length continuation == announced && codePoint <= lastCodePoint then codePointColumns codePoint else size
            }

-- | Whether a byte continues a UTF-8 character.
isContinuation :: Word8 -> Bool
isContinuation byte = byte .&. 0xC0 == 0x80

-- | Whether a byte lies in an inclusive range.
within :: (Word8, Word8) -> Word8 -> Bool
within (low, high) byte = low <= byte && byte <= high

-- | The control bytes the filter treats specially, and the space a tab
-- expands to.
escapeByte, tabByte, bellByte, carriageReturnByte, spaceByte :: Word8
escapeByte = 0x1B
tabByte = 0x09
bellByte = 0x07
carriageReturnByte = 0x0D
spaceByte = 0x20

-- | The byte opening a control sequence after an ESC (@[@), the final
-- byte of a colour one (@m@), the byte opening an operating system
-- command (@]@), and the backslash that ends one after an ESC.
csiByte, sgrFinalByte, oscByte, backslashByte :: Word8
csiByte = 0x5B
sgrFinalByte = 0x6D
oscByte = 0x5D
backslashByte = 0x5C

-- | The ECMA-48 byte ranges upstream's filter reads a sequence by.
csiParameterBytes, csiIntermediateBytes, csiFinalBytes, escapeFinalBytes :: (Word8, Word8)
csiParameterBytes = (0x30, 0x3F)
csiIntermediateBytes = (0x20, 0x2F)
csiFinalBytes = (0x40, 0x7E)
escapeFinalBytes = (0x40, 0x5F)

-- | The ASCII bytes that print, each in one column.
printableAscii :: (Word8, Word8)
printableAscii = (0x20, 0x7E)

-- | The first byte that is not ASCII.
asciiLimit :: Word8
asciiLimit = 0x80

-- | The last code point there is.
lastCodePoint :: Int
lastCodePoint = 0x10FFFF

-- | The columns between tab stops.
tabStop :: Int
tabStop = 8

-- | The filter upstream's default logger applies to what it writes on a
-- stream, as @shouldANSI@ decides it (terminal.cc at 2.36.0): colour
-- never survives while @NO_COLOR@ or @NOCOLOR@ is set, always while
-- @CLICOLOR_FORCE@ or @FORCE_COLOR@ is, and otherwise on a terminal with
-- @TERM@ set to something other than @dumb@.  A variable counts as set
-- whatever its value, an empty one included.  Upstream's logger asks
-- about its standard error; this asks about the handle given.
escapeFilterFor :: Handle -> IO EscapeFilter
escapeFilterFor handle = do
  noColour <- anySet noColourVars
  forced <- anySet forceColourVars
  terminal <- hIsTerminalDevice handle
  term <- lookupEnvBytes termVar
  pure $
    if not noColour && (forced || terminal && rendersColour term)
      then KeepColour
      else DropEscapes
  where
    anySet = fmap (any (/= EnvUnset)) . traverse lookupEnvBytes
    rendersColour term = case term of
      EnvUnset -> False
      EnvValue value -> value /= dumbTerm
      EnvUnpairedSurrogate -> True

-- | The variable naming the terminal type, and the type upstream reads
-- as rendering no colour.
termVar, dumbTerm :: BS.ByteString
termVar = "TERM"
dumbTerm = "dumb"

-- | The variables whose presence, whatever their value, turns colour off.
noColourVars :: [BS.ByteString]
noColourVars = ["NO_COLOR", "NOCOLOR"]

-- | The variables whose presence, whatever their value, keeps colour
-- where the stream is no terminal, unless one of 'noColourVars' is set.
forceColourVars :: [BS.ByteString]
forceColourVars = ["CLICOLOR_FORCE", "FORCE_COLOR"]

-- ---------------------------------------------------------------------------
-- Colours
-- ---------------------------------------------------------------------------

-- | The escapes upstream sets text in bold, red, green or magenta, and
-- back to plain with ('ansiNormal'): an error's lead is red, and an
-- argument of its message magenta.
ansiBold, ansiRed, ansiGreen, ansiMagenta, ansiNormal :: Text
ansiBold = "\ESC[1m"
ansiRed = "\ESC[31;1m"
ansiGreen = "\ESC[32;1m"
ansiMagenta = "\ESC[35;1m"
ansiNormal = "\ESC[0m"

-- ---------------------------------------------------------------------------
-- Message layout
-- ---------------------------------------------------------------------------

-- | A message laid out as upstream's logger lays out an error or a warning
-- under its lead (@error: @, @warning: @): the lead starts the first line,
-- each line after it is indented as wide as the lead shows, and every
-- line, however short, is without the whitespace that ends it.  The text
-- is cut of its own trailing whitespace first, and an empty one has no
-- line, not even the lead.  The lead may hold colour escapes, which take
-- no width.
indentedUnder :: BS.ByteString -> BS.ByteString -> BS.ByteString
indentedUnder lead message = BS.intercalate "\n" (zipWith under (lead : repeat indent) (BS8.split '\n' (chomp message)))
  where
    indent = BS8.replicate (BS.length (filterLogLine DropEscapes lead)) ' '
    under start line = chomp (start <> line)

-- | The whitespace upstream trims off the end of a message: a space, a
-- line feed, a carriage return and a tab.
trailingWhitespace :: [Char]
trailingWhitespace = " \n\r\t"

-- | Bytes without the whitespace that ends them ('trailingWhitespace').
chomp :: BS.ByteString -> BS.ByteString
chomp = BS8.dropWhileEnd (`elem` trailingWhitespace)
