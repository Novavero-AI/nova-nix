{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}

-- | The value printers upstream writes values with.
--
-- @printValue@ (print.cc at Nix 2.24.9) quotes a value in a message.
-- @builtins.trace@ prints a value that is not a string through it, and a
-- type error that shows the offending value prints it after the type, as
-- in @expected a set but found an integer: 1@.
--
-- Upstream prints with one of two option sets: its defaults, which print
-- the whole value, and @errorPrintOptions@ (print-options.hh), which cut
-- an oversized value short so it cannot flood an error message.
--
-- Neither of these prints forces anything, so in 'printValue' an element or
-- attribute not yet evaluated prints as upstream's thunk marker, and which
-- ones do follows nova-nix's thunk allocation.  That is upstream's for a
-- literal written in the list or set itself, for a function's argument,
-- and for anything already forced.  It is not where upstream hands over a
-- value without a thunk and nova-nix makes one (an indented string, a
-- @~\/@ path).
--
-- 'printForced' prints the whole value too, and evaluates it as it goes, as
-- @nix eval@ prints what it evaluated: a part that fails is printed as its
-- error, and a derivation as its path.
--
-- Upstream's @printAmbiguous@ (print-ambiguous.cc) writes what
-- @nix-instantiate --eval@ prints, and 'printAmbiguous' writes what
-- @nova-nix eval@ prints.  It renders to bytes: a string's payload is
-- bytes that need not be UTF-8, and upstream writes them as they are.
--
-- Both printers, like upstream's, print a set or list they reach a second
-- time as a repeated marker, so a value that holds itself, as every
-- derivation does through its @all@ and output attributes, prints to an
-- end.  The same means the same set or list, not an equal one: two sets
-- made apart with the same attributes both print in full.
--
-- 'Forcing' and 'XmlLocations' are what the JSON and XML a result is written
-- as depend on besides the value: whether the writer forces what it reaches,
-- and whether an XML document carries source positions.
module Nix.Eval.Print
  ( PrintOptions (..),
    Forcing (..),
    XmlLocations (..),
    printValue,
    printValueFrom,
    printCell,
    ForcedCells (..),
    printForced,
    printAmbiguous,
    printSymbol,
    formatXmlFloat,
  )
where

import Control.Monad.State.Strict (StateT, evalStateT, gets, lift, mapStateT, modify')
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import Data.List (partition)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Eval.Builtin (builtinName)
import Nix.Eval.CData (MonadCData)
import Nix.Eval.CLambda (LambdaCode)
import Nix.Eval.CList (CListPtr)
import Nix.Eval.CThunk (CThunkPtr)
import Nix.Eval.Compile (lambdaCodeName, lambdaCodePos)
import Nix.Eval.EvalFormals (LambdaName (..))
import Nix.Eval.SourcePos (printPos)
import Nix.Eval.Symbol (symbolText)
import Nix.Eval.Types (AttrSet (..), CAttrSet, CList (..), NixValue (..), Thunk (..), attrSetNull, attrSetToAscList, clistLen, clistThunks, readThunkValue, thunkUnderEvaluation)
import Nix.Expr.Print (builderText, formatXmlFloat, printIdentifier, printSymbol, quotedBytes)
import Nix.Logger (EscapeFilter (..), filterLogLine)

-- | Which of upstream's option sets a print follows.
data PrintOptions
  = -- | Upstream's defaults: the whole value, as @builtins.trace@ prints it.
    PrintInFull
  | -- | @errorPrintOptions@: nesting, attributes, list items and string
    -- bytes past its limits are cut, and what was cut is counted instead.
    PrintForError

-- | What a JSON or XML writer does with the value in a cell it reaches.
data Forcing
  = -- | Force it, as @builtins.toJSON@, @builtins.toXML@ and a result
    -- written under @--strict@ do.
    ForceValues
  | -- | Write only what evaluation has already forced, as a result is
    -- written without @--strict@: a cell never forced is refused by the
    -- JSON writer and written as @\<unevaluated \/\>@ by the XML writer.
    ReadForced
  deriving (Eq, Show)

-- | Whether an XML document gives the position of each attribute and
-- function in it.
data XmlLocations
  = -- | As a result is written by default: each has its @path@, @line@
    -- and @column@, where it has them.
    XmlWithLocations
  | -- | As @builtins.toXML@ and @--no-location@ write it: no position.
    XmlWithoutLocations
  deriving (Eq, Show)

-- | A bound one of the option sets puts on a print.
data Limit = Unlimited | AtMost !Int

-- | Whether a count is still inside a bound.
within :: Int -> Limit -> Bool
within _ Unlimited = True
within count (AtMost bound) = count < bound

-- | @errorPrintOptions@ (print-options.hh at 2.24.9): how deep a print
-- goes, and how many attributes, list items and string bytes it shows.
errorMaxDepth, errorMaxAttrs, errorMaxListItems, errorMaxStringLength :: Int
errorMaxDepth = 10
errorMaxAttrs = 10
errorMaxListItems = 10
errorMaxStringLength = 1024

depthLimit, attrLimit, itemLimit, stringLimit :: PrintOptions -> Limit
depthLimit = limitedTo errorMaxDepth
attrLimit = limitedTo errorMaxAttrs
itemLimit = limitedTo errorMaxListItems
stringLimit = limitedTo errorMaxStringLength

-- | The defaults bound nothing; @errorPrintOptions@ bounds at its value.
limitedTo :: Int -> PrintOptions -> Limit
limitedTo _ PrintInFull = Unlimited
limitedTo bound PrintForError = AtMost bound

-- | What one print has done so far: how many attributes and list items it
-- has shown, and which sets and lists it has entered.  Upstream counts
-- toward its bounds, and remembers what it has entered, over the whole
-- print, not per set or list.  'printAmbiguous' bounds nothing, so only
-- what it has entered changes there.
data Shown = Shown
  { shownAttrs :: !Int,
    shownItems :: !Int,
    shownEntered :: !(Set Entered)
  }

-- | A print in progress, reading the C data layer as it goes.
type Printer m = StateT Shown m

-- | How a print comes by what it prints.
data Printing m = Printing
  { prOptions :: !PrintOptions,
    -- | What the cell of an element or an attribute holds, or what is
    -- printed in its place.
    prCell :: Thunk -> m (Either BB.Builder NixValue),
    -- | What is printed in place of a set, if anything is.
    prSet :: AttrSet -> m (Maybe BB.Builder),
    -- | The print of a value that is in another.
    prInside :: forall a. m a -> m a
  }

-- | A print that evaluates nothing: a cell with no value yet prints as
-- upstream's marker for a thunk, or for one whose force is still running.
reading :: (MonadCData m) => PrintOptions -> Printing m
reading options = Printing options cell (const (pure Nothing)) id
  where
    cell thunk =
      readThunkValue thunk >>= \case
        Just val -> pure (Right val)
        Nothing -> do
          underEvaluation <- thunkUnderEvaluation thunk
          pure (Left (marker (if underEvaluation then "potential infinite recursion" else "thunk")))

-- | A print that has shown and entered nothing yet.
nothingShown :: Shown
nothingShown = Shown 0 0 Set.empty

-- | Render a value as upstream's @printValue@ renders it under the given
-- options.
printValue :: (MonadCData m) => PrintOptions -> NixValue -> m Text
printValue options = printValueFrom options Nothing

-- | 'printValue' for a value read from the cell given, which a list at the
-- top is entered by, as upstream enters the @Value@ its caller hands over:
-- @builtins.trace@'s argument (@prim_trace@ in primops.cc).
printValueFrom :: (MonadCData m) => PrintOptions -> Maybe Thunk -> NixValue -> m Text
printValueFrom options cell val = builderText <$> evalStateT (printAt (reading options) 0 cell val) nothingShown

-- | What a cell holds, read without forcing it, as upstream prints a
-- @Value@ that may be a thunk still: 'printValueFrom' of its value and
-- the cell once it has one, and otherwise upstream's marker for a thunk,
-- or for a thunk whose force is still running.
printCell :: (MonadCData m) => PrintOptions -> Thunk -> m Text
printCell options cell = builderText <$> evalStateT (printThunk (reading options) 0 cell) nothingShown

-- | How 'printForced' evaluates what it comes to.
data ForcedCells m = ForcedCells
  { -- | A cell's value, or the message of the failure to evaluate it.
    fcValue :: Thunk -> m (Either Text NixValue),
    -- | The path of the derivation that a set is, if it is one: none for a
    -- derivation that has no path.  Or the message of the failure to tell.
    fcDerivation :: AttrSet -> m (Either Text (Maybe (Maybe Text))),
    -- | Runs what prints a value that is in another, which a value with no
    -- end has to be refused by.
    fcInside :: forall a. m a -> m a
  }

-- | Render an evaluated value in full, evaluating each part of it as it is
-- come to.  A part that fails prints as its error, and a derivation as its
-- path and not as the set it is.  A string prints as its own bytes, as in
-- 'printAmbiguous'.
printForced :: (MonadCData m) => ForcedCells m -> NixValue -> m BB.Builder
printForced cells val = evalStateT (printAt printing 0 Nothing val) nothingShown
  where
    printing = Printing PrintInFull (fmap (first failed) . fcValue cells) (fmap (either (Just . failed) (fmap derivation)) . fcDerivation cells) (fcInside cells)
    derivation path = marker ("derivation" <> foldMap (" " <>) path)
    failed message = bytesMarker ("error: " <> BB.byteString (filterLogLine DropEscapes (TE.encodeUtf8 message)))

-- | A value at a nesting depth, the top-level value being at 0, with the
-- cell it was read from, which the top-level value has only when
-- 'printValueFrom' is given one.
printAt :: (MonadCData m) => Printing m -> Int -> Maybe Thunk -> NixValue -> Printer m BB.Builder
printAt printing depth cell val = case val of
  VInt n -> pure (BB.int64Dec n)
  VFloat f -> pure (TE.encodeUtf8Builder (formatXmlFloat f))
  VBool True -> pure "true"
  VBool False -> pure "false"
  VNull -> pure "null"
  VStr bytes _ -> pure (printString (prOptions printing) bytes)
  VPath p -> pure (TE.encodeUtf8Builder p)
  VList cl -> do
    key <- lift (printedList cell cl)
    entering repeatedMarker key (printList printing depth cl)
  VAttrs attrs -> entering repeatedMarker (Just (printedSet attrs)) (lift (prSet printing attrs) >>= maybe (printAttrs printing depth attrs) pure)
  VLambda _ _ code -> lift (printLambda code)
  VBuiltin builtin [] -> pure (marker ("primop " <> builtinName builtin))
  VBuiltin builtin _ -> pure (marker ("partially applied primop " <> builtinName builtin))

-- | Upstream's @printFunction@ for a lambda (print.cc): the name its code
-- holds, if a binding gave it one ('lambdaCodeName'), as a symbol prints,
-- then where it is written, filtered for the terminal as upstream filters
-- it there, colour kept (@filterANSIEscapes@, 'filterLogLine'): an escape
-- sequence other than a colour one, a carriage return and a bell are
-- dropped, and a tab becomes spaces up to a multiple of eight columns of
-- the position's own text.
printLambda :: (MonadCData m) => LambdaCode -> m BB.Builder
printLambda code = do
  name <- lambdaCodeName code
  written <- lambdaCodePos code >>= printPos
  pure (bytesMarker ("lambda" <> namePart name <> " @ " <> filtered written))
  where
    namePart AnonymousLambda = ""
    namePart (NamedLambda sym) = " " <> printIdentifier (TE.encodeUtf8 (symbolText sym))
    filtered = BB.byteString . filterLogLine KeepColour . TE.encodeUtf8

-- | Upstream's @printAttrs@.  A set's attributes count toward the bound
-- after the attributes of any set inside them, as upstream counts one
-- only once its value has printed.
printAttrs :: (MonadCData m) => Printing m -> Int -> AttrSet -> Printer m BB.Builder
printAttrs printing depth attrs
  | within depth (depthLimit options) = do
      ordered <- lift (orderedAttrs options attrs)
      bracketed "{" "}" <$> printBounded (attrLimit options) shownAttrs countAttr elidedAttrs (map printAttr ordered)
  | otherwise = pure "{ ... }"
  where
    printAttr (name, thunk) = do
      shown <- printThunk printing (depth + 1) thunk
      pure (printIdentifier (TE.encodeUtf8 name) <> " = " <> shown <> ";")
    options = prOptions printing
    countAttr counts = counts {shownAttrs = shownAttrs counts + 1}
    elidedAttrs left = elided left "attribute" "attributes"

-- | Upstream's @printList@.  The elements are read only inside the depth
-- bound, so a list past it prints as @[ ... ]@ without reading any.
printList :: (MonadCData m) => Printing m -> Int -> CList -> Printer m BB.Builder
printList printing depth cl
  | within depth (depthLimit options) = do
      thunks <- lift (clistThunks cl)
      bracketed "[" "]" <$> printBounded (itemLimit options) shownItems countItem elidedItems (map (printThunk printing (depth + 1) . Thunk) thunks)
  | otherwise = pure "[ ... ]"
  where
    options = prOptions printing
    countItem counts = counts {shownItems = shownItems counts + 1}
    elidedItems left = elided left "item" "items"

-- | Print the entries of one set or list while the print's running count
-- is inside the bound, then, in place of the rest, how many were left.
printBounded :: (Monad m) => Limit -> (Shown -> Int) -> (Shown -> Shown) -> (Int -> BB.Builder) -> [Printer m BB.Builder] -> Printer m [BB.Builder]
printBounded _ _ _ _ [] = pure []
printBounded bound counted count elision entries@(entry : rest) = do
  sofar <- gets counted
  if within sofar bound
    then do
      shown <- entry
      modify' count
      (shown :) <$> printBounded bound counted count elision rest
    else pure [elision (length entries)]

-- | A set's attributes in upstream's order: by name, with @_type@ and
-- @type@ ahead of the rest wherever attributes are bounded (print.cc sorts
-- by its @ImportantFirstAttrNameCmp@ then).
orderedAttrs :: (MonadCData m) => PrintOptions -> AttrSet -> m [(Text, Thunk)]
orderedAttrs options attrs = inOrder <$> attrSetToAscList attrs
  where
    inOrder byName = case attrLimit options of
      Unlimited -> byName
      AtMost _ -> uncurry (<>) (partition ((`elem` importantAttrNames) . fst) byName)

-- | Upstream's @isImportantAttrName@.
importantAttrNames :: [Text]
importantAttrNames = ["_type", "type"]

-- | An element or attribute value: what its cell holds, or what is printed
-- in its place.
printThunk :: (MonadCData m) => Printing m -> Int -> Thunk -> Printer m BB.Builder
printThunk printing depth thunk =
  mapStateT (prInside printing) $
    lift (prCell printing thunk) >>= either pure (printAt printing depth (Just thunk))

-- | Upstream's @printLiteralString@: quoted and escaped so the lexer reads
-- the same string back.  The cut and the count of what it left out are in
-- bytes, as upstream's are.  A message is 'Text', so there a multi-byte
-- character the cut splits decodes to U+FFFD where upstream writes the
-- partial bytes raw.
printString :: PrintOptions -> ByteString -> BB.Builder
printString options bytes = quotedBytes shown bytes <> elision
  where
    total = BS.length bytes
    shown = case stringLimit options of
      Unlimited -> total
      AtMost bound -> min bound total
    elision
      | total == shown = ""
      | otherwise = " " <> elided (total - shown) "byte" "bytes"

-- | Upstream's @printElided@, with its @pluralize@: how many of a thing a
-- bound left out.
elided :: Int -> Text -> Text -> BB.Builder
elided 1 single _ = marker ("1 " <> single <> " elided")
elided count _ plural = marker (T.pack (show count) <> " " <> plural <> " elided")

-- | Upstream brackets its markers in guillemets (U+00AB, U+00BB), written
-- as escapes to keep the source ASCII.
marker :: Text -> BB.Builder
marker = bytesMarker . TE.encodeUtf8Builder

-- | A marker around bytes, which need not be UTF-8.
bytesMarker :: BB.Builder -> BB.Builder
bytesMarker inner = TE.encodeUtf8Builder "\x00AB" <> inner <> TE.encodeUtf8Builder "\x00BB"

-- ---------------------------------------------------------------------------
-- Repeated sets and lists
-- ---------------------------------------------------------------------------

-- | A set or list a print has entered, by the identity upstream's printers
-- remember one by.  Each is a C pointer, reached from the value the print
-- was handed, which is older than every force the print runs, so no close
-- of one frees it ("Nix.Eval.CRegion"), and a pointer names one set, list
-- or cell for the whole print.
data Entered
  = -- | A set, by its C set, as upstream remembers a set by its
    -- @Bindings@: every empty set upstream shares is the one
    -- 'Nix.Eval.Types.emptyAttrSet' here, and an update with an empty
    -- operand is the other operand's set, as upstream's is.
    EnteredSet !CAttrSet
  | -- | A list, by the cell it was read from, as upstream remembers a list
    -- by its @Value@.
    EnteredCell !CThunkPtr
  | -- | A list, by its C list, which every cell holding the list shares.
    EnteredList !CListPtr
  deriving (Eq, Ord)

-- | Print a set or list the first time a print enters it, and the given
-- marker each time after.  One with no identity prints in full each time.
entering :: (Monad m) => a -> Maybe Entered -> Printer m a -> Printer m a
entering _ Nothing body = body
entering repeated (Just key) body = gets (Set.member key . shownEntered) >>= enterUnlessSeen
  where
    enterUnlessSeen True = pure repeated
    enterUnlessSeen False = modify' (\shown -> shown {shownEntered = Set.insert key (shownEntered shown)}) >> body

-- | Upstream's @printRepeated@.
repeatedMarker :: BB.Builder
repeatedMarker = marker "repeated"

-- | What 'printValue' enters a set by (@printAttrs@ in print.cc): its
-- bindings, an empty set's included.
printedSet :: AttrSet -> Entered
printedSet = EnteredSet . unAttrSet

-- | What 'printValue' enters a list with elements by (@printList@ in
-- print.cc): the cell holding it.  Upstream's top-level @Value@ is the one
-- its caller hands over: a temporary for a coercion
-- (@ExprConcatStrings::eval@ in eval.cc), which nothing else holds, so a
-- list there is entered by nothing, and for @builtins.trace@ the argument
-- itself (@prim_trace@ in primops.cc), whose cell 'printValueFrom' is
-- given.
printedList :: (MonadCData m) => Maybe Thunk -> CList -> m (Maybe Entered)
printedList cell cl = do
  len <- clistLen cl
  pure (if len == 0 then Nothing else EnteredCell . unThunk <$> cell)

-- | What 'printAmbiguous' enters a set with attributes by
-- (print-ambiguous.cc): its bindings.  An empty set is entered by nothing and
-- always prints in full.
resultSet :: (MonadCData m) => AttrSet -> m (Maybe Entered)
resultSet attrs = do
  empty <- attrSetNull attrs
  pure (if empty then Nothing else Just (EnteredSet (unAttrSet attrs)))

-- | What 'printAmbiguous' enters a list with elements by
-- (print-ambiguous.cc at 2.24.9): where its elements are.  Upstream keeps a
-- short list's elements inside its @Value@ and a longer one's in an array
-- every copy of that @Value@ shares (@Value::listElems@ in value.hh), so a
-- short list is entered by the cell holding it and a longer one by its C
-- list.  The top-level value has no cell, and upstream's is
-- nix-instantiate's own copy (@processExpr@ in nix-instantiate.cc), which
-- nothing else holds, so a short list there is entered by nothing.
resultList :: (MonadCData m) => Maybe Thunk -> CList -> m (Maybe Entered)
resultList cell cl = enteredBy <$> clistLen cl
  where
    enteredBy len
      | len == 0 = Nothing
      | len <= inlineListElements = EnteredCell . unThunk <$> cell
      | otherwise = Just (EnteredList (unCList cl))

-- | The most elements upstream keeps inside a list's @Value@
-- (@smallList@ in value.hh).
inlineListElements :: Int
inlineListElements = 2

-- ---------------------------------------------------------------------------
-- The eval result
-- ---------------------------------------------------------------------------

-- | Render a value as @nix-instantiate --eval@ prints its result, through
-- upstream's @printAmbiguous@ (print-ambiguous.cc at 2.24.9), without the
-- newline the command writes after it.  A string prints as its own bytes,
-- escaped as 'printValue' escapes it and never cut, and a float in a
-- default ostream's six-digit form, as 'formatXmlFloat' writes it.
printAmbiguous :: (MonadCData m) => NixValue -> m BB.Builder
printAmbiguous val = evalStateT (printAmbiguousAt Nothing val) nothingShown
-- The executable prints its result in IO, and a result can be the whole
-- of a large value: left to the library's flags, that print ran on the
-- dictionary-passing code.
{-# SPECIALIZE printAmbiguous :: NixValue -> IO BB.Builder #-}

-- | A value with the cell it was read from, as 'printAt' takes one.
printAmbiguousAt :: (MonadCData m) => Maybe Thunk -> NixValue -> Printer m BB.Builder
printAmbiguousAt cell val = case val of
  VInt n -> pure (BB.int64Dec n)
  VFloat f -> pure (TE.encodeUtf8Builder (formatXmlFloat f))
  VBool True -> pure "true"
  VBool False -> pure "false"
  VNull -> pure "null"
  VStr bytes _ -> pure (quotedBytes (BS.length bytes) bytes)
  VPath p -> pure (TE.encodeUtf8Builder p)
  VList cl -> do
    key <- lift (resultList cell cl)
    entering repeatedMarker key (lift (clistThunks cl) >>= fmap (bracketed "[" "]") . traverse (printElement . Thunk))
  VAttrs attrs -> do
    key <- lift (resultSet attrs)
    entering repeatedMarker key (lift (attrSetToAscList attrs) >>= fmap (bracketed "{" "}") . traverse printAttribute)
  VLambda {} -> pure "<LAMBDA>"
  VBuiltin _ [] -> pure "<PRIMOP>"
  VBuiltin _ _ -> pure "<PRIMOP-APP>"
  where
    printAttribute (name, thunk) = do
      shown <- printElement thunk
      pure (printIdentifier (TE.encodeUtf8 name) <> " = " <> shown <> ";")

-- | Upstream follows the opening bracket and every item with a space, so
-- an empty list is @[ ]@.  Both printers bracket this way.
bracketed :: BB.Builder -> BB.Builder -> [BB.Builder] -> BB.Builder
bracketed open close items = open <> " " <> foldMap (<> " ") items <> close

-- | A list element or attribute value: its value when it has one, and
-- upstream's marker for a thunk when it was never forced.
printElement :: (MonadCData m) => Thunk -> Printer m BB.Builder
printElement thunk = lift (readThunkValue thunk) >>= maybe (pure "<CODE>") (printAmbiguousAt (Just thunk))
