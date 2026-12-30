{-# LANGUAGE LambdaCase #-}

-- | The derivations a value holds, found as upstream's derivation search
-- finds them, which @nix-build@ and the installables of the other commands
-- read a target's value with.
--
-- A derivation is a set whose @type@ is the string @derivation@.  A value
-- that is none is searched: a set gives every attribute whose name is an
-- identifier, in name order, that is a derivation or is a set whose
-- @recurseForDerivations@ is true, and a list gives every element.  A
-- function with a set pattern is called with the command line's arguments,
-- and only where the search calls one: at the value itself, at an element
-- of a list, at a set it searches because that set says so, and at each
-- attribute of a set that has @_combineChannels@.  An attribute that is a
-- function is not called otherwise.  A set found twice, as
-- @rec { x = derivation {...}; y = x; }@ gives, is found once.  A value
-- that is not a derivation, a set or a list, such as a string, is refused;
-- an empty set or list holds no derivation and is not.
--
-- What each derivation tells is read when asked, so a derivation whose
-- @drvPath@ cannot be computed is found without failing, and fails when
-- the command asks for its path.
module Nix.Eval.GetDrvs
  ( PackageInfo,
    packageAttrs,
    getDerivations,
    getDerivation,
    isDerivation,
    queryDrvPath,
    requireDrvPath,
    queryOutputName,
  )
where

import Control.Monad (foldM, unless, void)
import Data.ByteString (ByteString)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Foreign.Ptr (WordPtr, ptrToWordPtr)
import Nix.Derivation (drvExtension)
import Nix.Eval (MonadEval (..), NixValue (..), Thunk (..), attrSetLookup, attrSetMember, attrSetToAscList, coerceToStorePath, decodedText, force, forceBool, forceStringNoCtx)
import Nix.Eval.AutoCall (AutoArgs, autoCallFunction)
import Nix.Eval.CList (clistThunks)
import Nix.Eval.Types (AttrSet (..))
import Nix.Store.Path (StorePath (spName), storePathBasename)

-- | A derivation found: its set.  The set is valid while the evaluation
-- that holds it is.
newtype PackageInfo = PackageInfo AttrSet

-- | The set a derivation found is.
packageAttrs :: PackageInfo -> AttrSet
packageAttrs (PackageInfo attrs) = attrs

-- ---------------------------------------------------------------------------
-- Finding
-- ---------------------------------------------------------------------------

-- | Which set a set is: its address, which every name that reaches one set
-- shares, and which no other set held by the evaluation has.
newtype SetIdentity = SetIdentity WordPtr
  deriving (Eq, Ord)

-- | The identity of a set.
identityOf :: AttrSet -> SetIdentity
identityOf = SetIdentity . ptrToWordPtr . unAttrSet

-- | What a search has found: the sets seen, which are not found again,
-- and the derivations, latest first.
data Found = Found
  { foundSeen :: !(Set SetIdentity),
    foundDerivations :: ![PackageInfo]
  }

-- | Whether a value that is not a derivation is searched.
data Search = SearchInside | SearchedAlready

-- | The derivations a value holds, in the order they are found, with the
-- function it may be called with the arguments given.
getDerivations :: (MonadEval m) => AutoArgs -> NixValue -> m [PackageInfo]
getDerivations args root = reverse . foundDerivations <$> descend args (Found Set.empty []) root

-- | One value of the search: called when it is a function, recorded when
-- it is a derivation, and otherwise searched as a set or a list.  One level
-- of the search is one call, as upstream's is.
descend :: (MonadEval m) => AutoArgs -> Found -> NixValue -> m Found
descend args found input = withCallFrame $ do
  value <- autoCallFunction args input
  (recorded, search) <- record found value
  case search of
    SearchedAlready -> pure recorded
    SearchInside -> case value of
      VAttrs attrs -> searchAttributes args recorded attrs
      VList list -> clistThunks list >>= foldM (searchElement args) recorded . map Thunk
      _ -> throwEvalError "expression does not evaluate to a derivation (or a set or list of those)"

-- | The derivation a value is, with its name read, or 'Nothing' for a value
-- that is none.
getDerivation :: (MonadEval m) => NixValue -> m (Maybe PackageInfo)
getDerivation value =
  derivationSet value >>= traverse (\attrs -> let package = PackageInfo attrs in package <$ queryName package)

-- | A value that is a derivation is recorded, once, with its name read,
-- and is not searched.
record :: (MonadEval m) => Found -> NixValue -> m (Found, Search)
record found value =
  derivationSet value >>= \case
    Nothing -> pure (found, SearchInside)
    Just attrs
      | Set.member (identityOf attrs) (foundSeen found) -> pure (found, SearchedAlready)
      | otherwise -> do
          let package = PackageInfo attrs
          queryName package
          pure (Found (Set.insert (identityOf attrs) (foundSeen found)) (package : foundDerivations found), SearchedAlready)

-- | The set a value is when it is a derivation.
derivationSet :: (MonadEval m) => NixValue -> m (Maybe AttrSet)
derivationSet = \case
  VAttrs attrs -> (\found -> if found then Just attrs else Nothing) <$> isDerivation attrs
  _ -> pure Nothing

-- | Whether a set is a derivation: whether its @type@ is the string
-- @derivation@.
isDerivation :: (MonadEval m) => AttrSet -> m Bool
isDerivation attrs =
  attrSetLookup typeAttr attrs >>= traverse force >>= \case
    Just (VStr kind _) -> pure (kind == derivationType)
    _ -> pure False

-- | The attributes of a set, in name order, each that is an identifier
-- searched as a derivation or, when it is a set that asks for it, inside.
-- A set with @_combineChannels@ is searched inside at each attribute,
-- calling each that is a function.  What fails is given the line for the
-- attribute it is in.
searchAttributes :: (MonadEval m) => AutoArgs -> Found -> AttrSet -> m Found
searchAttributes args found attrs = do
  combine <- attrSetMember combineChannelsAttr attrs
  entries <- attrSetToAscList attrs
  foldM (attribute combine) found [(name, thunk) | (name, thunk) <- entries, isAttrPathComponent name]
  where
    attribute combine acc (name, thunk) =
      addErrorTrace ("while evaluating the attribute '" <> name <> "'") $ do
        value <- force thunk
        if combine
          then descend args acc value
          else do
            (recorded, search) <- record acc value
            case (search, value) of
              (SearchInside, VAttrs inner) -> do
                recurse <- attrSetLookup recurseAttr inner >>= traverse (addErrorTrace recurseTrace . forceBool)
                if recurse == Just True then descend args recorded value else pure recorded
              _ -> pure recorded

-- | An element of a list, searched when it is no derivation.
searchElement :: (MonadEval m) => AutoArgs -> Found -> Thunk -> m Found
searchElement args found thunk = do
  value <- force thunk
  (recorded, search) <- record found value
  case search of
    SearchInside -> descend args recorded value
    SearchedAlready -> pure recorded

-- | Whether an attribute name is one the search reads: a letter or an
-- underscore, then letters, digits, @-@, @_@ and @+@.
isAttrPathComponent :: Text -> Bool
isAttrPathComponent name = case T.uncons name of
  Just (first, rest) -> (isAsciiLower first || isAsciiUpper first || first == '_') && T.all continues rest
  Nothing -> False
  where
    continues c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '-' || c == '_' || c == '+'

-- ---------------------------------------------------------------------------
-- Reading
-- ---------------------------------------------------------------------------

-- | A derivation found is asked for its name as it is found: the @name@
-- attribute must be there and a string with no context.
queryName :: (MonadEval m) => PackageInfo -> m ()
queryName (PackageInfo attrs) =
  attrSetLookup nameAttr attrs >>= \case
    Nothing -> throwEvalError "derivation name missing"
    Just thunk -> addErrorTrace "while evaluating the 'name' attribute of a derivation" (void (forceStringNoCtx thunk))

-- | The @.drv@ path of a derivation found, none when it has no @drvPath@.
-- The attribute is read as a store path, and it is that of a derivation.
queryDrvPath :: (MonadEval m) => PackageInfo -> m (Maybe StorePath)
queryDrvPath (PackageInfo attrs) =
  attrSetLookup drvPathAttr attrs >>= traverse (addErrorTrace "while evaluating the 'drvPath' attribute of a derivation" . readDrvPath)
  where
    readDrvPath thunk = do
      path <- coerceToStorePath (force thunk)
      unless (drvExtension `T.isSuffixOf` spName path) $
        throwEvalError ("store path '" <> storePathBasename path <> "' is not a valid derivation path")
      pure path

-- | The @.drv@ path of a derivation found, which it must have.
requireDrvPath :: (MonadEval m) => PackageInfo -> m StorePath
requireDrvPath package =
  queryDrvPath package >>= maybe (throwEvalError "derivation does not contain a 'drvPath' attribute") pure

-- | The output a derivation found stands for, empty when it has no
-- @outputName@.
queryOutputName :: (MonadEval m) => PackageInfo -> m Text
queryOutputName (PackageInfo attrs) =
  attrSetLookup outputNameAttr attrs >>= \case
    Nothing -> pure T.empty
    Just thunk -> addErrorTrace "while evaluating the output name of a derivation" (forceStringNoCtx thunk >>= decodedText "the output name of a derivation")

-- ---------------------------------------------------------------------------
-- Names
-- ---------------------------------------------------------------------------

-- | The attributes a derivation is read through, and the set that
-- combines channels.
typeAttr, nameAttr, drvPathAttr, outputNameAttr, recurseAttr, combineChannelsAttr :: Text
typeAttr = "type"
nameAttr = "name"
drvPathAttr = "drvPath"
outputNameAttr = "outputName"
recurseAttr = "recurseForDerivations"
combineChannelsAttr = "_combineChannels"

-- | What @type@ holds in a derivation.
derivationType :: ByteString
derivationType = "derivation"

-- | The line a failing @recurseForDerivations@ is given.
recurseTrace :: Text
recurseTrace = "while evaluating the attribute `recurseForDerivations`"
