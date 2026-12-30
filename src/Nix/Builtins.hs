{-# LANGUAGE LambdaCase #-}

-- | Built-in function environment for the Nix evaluator.
--
-- Every Nix expression has access to a @builtins@ attribute set containing
-- ~100 functions.  This module assembles the initial t'Env' from the
-- builtins "Nix.Eval" defines ('Nix.Eval.listedBuiltins') and adds
-- standard constants
-- (@true@, @false@, @null@, @storeDir@, @currentTime@,
-- @currentSystem@, etc.), among them @derivation@: a Nix lambda over the
-- @derivationStrict@ primop, evaluated from its source.
-- The impure constants follow the evaluation policy: under @pure-eval@
-- upstream installs neither @currentTime@ nor @currentSystem@
-- (@addConstant@ skips an @impureOnly@ constant), so neither exists here
-- then.
--
-- The environment is allocated in the C data layer, so 'builtinEnv' runs
-- in an evaluation session ('Nix.Eval.IO.withEvalSession'); outside one
-- it raises 'Nix.Eval.CStatus.ArenaNotInitialized'.
module Nix.Builtins
  ( -- * Builtin registration
    builtinFunction,
    builtinEnv,
    builtinEnvWithScope,
    rootScopeNames,
    importedDrvToDerivation,

    -- * NIX_PATH parsing
    parseNixPath,
    parseSearchPathEntry,
    splitNixPath,
    searchPathRoots,
    isNixPathDownload,
    nixPathFlakeRef,
  )
where

import Control.Monad (unless)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign.Ptr (castPtr)
import Nix.Eval (Env (..), NixValue (..), Thunk (..), attrSetFromMap, attrSetLookup, currentSystemStr, evaluated, listedBuiltins, readThunkValue, sessionNames)
import Nix.Eval.AllocSite (EnvSite (EnvRoot), SetSite (SetRoot))
import Nix.Eval.Builtin (Builtin, builtinIndex, builtinName, builtinNamed)
import qualified Nix.Eval.Builtin as Builtin
import Nix.Eval.CData (MonadCData, cdataIO)
import Nix.Eval.CStatus (cInvariantViolated)
import Nix.Eval.CThunk (cthunkNewBlackhole, cthunkPrimop, cthunkSetComputedAttrs)
import Nix.Eval.CanonPath (isDriveOn)
import Nix.Eval.SourcePos (derivationWrapperOrigin)
import Nix.Eval.Types (AttrSet (..), EvalPolicy (..), cheapThunk, clistFromThunks, mkStr, mkStrBytes, newScopeEnv)
import Nix.ExperimentalFeature (featureEnabled, fetchTreeFeature)
import Nix.Expr.Resolve (fetchTreeGlobalName, impureOnlyGlobalNames, staticGlobalNames)
import Nix.Host (Host (..), currentHost)
import Nix.Parser (Parse (..), SourceOrigin (..), parseNixWithScope, parsedExpr)
import Nix.Store.Path (defaultStoreDirText)
import Nix.Tokens (tokens, trimSeparators)

-- | The initial environment: every name upstream's base environment binds
-- under the policy ('rootScopeNames'), each holding the value @builtins@
-- holds under that name less a @__@ prefix, as upstream's @addPrimOp@ and
-- @addConstant@ install one value under both (eval.cc at 2.24.9).  So
-- @__typeOf@ is @builtins.typeOf@, and @map@ is @builtins.map@.
--
-- An evaluation session builds it once ('Nix.Eval.IO.withEvalSession') and
-- evaluates every file it imports in it, as upstream's @createBaseEnv@
-- builds one base environment per @EvalState@; the @derivation@ wrapper
-- in it is the session's one.
--
-- @fetchMercurial@ is the one name upstream binds by default that nova-nix
-- does not implement: it is bound as a builtin of that name, so binding
-- accepts it and a call fails with the evaluator's unknown-builtin error.
-- @builtins@ does not list it, so feature tests still see it is missing.
--
-- @currentTime@ is an integer constant (seconds since epoch),
-- passed in at startup.  In tests, pass @0@.
--
-- @searchPaths@ populates @builtins.nixPath@: the entries of the lookup
-- path, each made as 'parseSearchPathEntry' makes one, or as
-- 'parseNixPath' makes them from a @NIX_PATH@.  In tests, pass @[]@.
--
-- The policy decides which constants exist: see 'standardEntries'.
builtinEnv :: (MonadCData m) => EvalPolicy -> Int64 -> [Thunk] -> m Env
builtinEnv policy timestamp searchPaths = do
  builtinsSet <- builtinsAttrSet policy timestamp searchPaths
  let bind name = do
        let unprefixed = fromMaybe name (T.stripPrefix "__" name)
        attrSetLookup unprefixed builtinsSet >>= maybe (unlisted unprefixed) pure
      unlisted unprefixed = case builtinNamed unprefixed of
        Just builtin -> builtinFunction builtin
        Nothing -> cdataIO (cInvariantViolated "builtinEnv" ("the root name " ++ show unprefixed ++ " is neither in builtins nor a builtin"))
  scope <- sequenceA (Map.fromSet bind (rootScopeNames policy)) >>= attrSetFromMap SetRoot
  newScopeEnv EnvRoot Nothing scope

-- | The names the root environment binds under a policy: upstream's base
-- environment, which leaves out its @impureOnly@ constants under
-- @pure-eval@, and holds @fetchTree@ only while its feature is on.  Source
-- evaluated in 'builtinEnv' is bound against these.
rootScopeNames :: EvalPolicy -> Set Text
rootScopeNames policy = featured (if epPureEval policy then staticGlobalNames `Set.difference` impureOnlyGlobalNames else staticGlobalNames)
  where
    featured
      | featureEnabled fetchTreeFeature (epExperimentalFeatures policy) = Set.insert fetchTreeGlobalName
      | otherwise = id

-- | The value of a builtin function bound under its own name: the
-- builtin's shared cell, so every environment 'builtinEnv' builds binds
-- the same one, as upstream binds one value per primop in its base
-- environment (@EvalState::addPrimOp@, eval.cc at 2.24.9).  A builtin
-- read in one file is then the same value as the same builtin read in
-- another, which @==@ shows of sets copied out of @builtins@ in two
-- files.  The cell is a C static ('Nix.Eval.CThunk.cthunkPrimop'), so it
-- is the same in every arena window.
builtinFunction :: (MonadCData m) => Builtin -> m Thunk
builtinFunction = fmap Thunk . cthunkPrimop . builtinIndex

-- | A base environment with a set's names bound over it, each to its
-- value in the set, as @scopedImport@ binds its scope.  The set is the
-- environment's name table, as upstream binds the scope's own values in
-- the environment it evaluates the file in (@import@ in primops.cc at
-- 2.24.9, @scopedImport@ there at 2.36.0).
builtinEnvWithScope :: (MonadCData m) => Env -> AttrSet -> m Env
builtinEnvWithScope base = newScopeEnv EnvRoot (Just base)

-- | The @builtins@ attribute set: every builtin it lists, the constants,
-- and itself under @builtins@, as upstream's @addConstant@ installs the
-- set it is building there too (eval.cc), so @builtins.builtins@ is the
-- set.  Its cell is made BLACKHOLE, as the set it holds is being made,
-- and filled with the set once the set is built, before anything can
-- read it.
builtinsAttrSet :: (MonadCData m) => EvalPolicy -> Int64 -> [Thunk] -> m AttrSet
builtinsAttrSet policy timestamp searchPaths = do
  standard <- standardEntries policy timestamp searchPaths
  functions <- sequenceA (Map.fromList [(builtinName builtin, builtinFunction builtin) | builtin <- listedBuiltins (epExperimentalFeatures policy)])
  itself <- cthunkNewBlackhole
  set <- attrSetFromMap SetRoot (Map.insert "builtins" (Thunk itself) (Map.union functions standard))
  filled <- cthunkSetComputedAttrs itself (castPtr (unAttrSet set))
  unless filled $
    cdataIO (cInvariantViolated "builtinsAttrSet" "the builtins set's own cell was computed before the set was built")
  pure set

-- | The constants beside the builtin functions.  @currentTime@ and @currentSystem@
-- are upstream's @impureOnly@ constants and are absent under @pure-eval@
-- (@builtins ? currentTime@ is @false@ there, observed from
-- nix-instantiate 2.33.2); @nixPath@ stays, holding whatever search path
-- the caller passed, which under @pure-eval@ is what upstream leaves of
-- it.
standardEntries :: (MonadCData m) => EvalPolicy -> Int64 -> [Thunk] -> m (Map.Map Text Thunk)
standardEntries policy timestamp searchPaths =
  fmap Map.fromList . traverse sequenceA $
    [ ("true", evaluated (VBool True)),
      ("false", evaluated (VBool False)),
      ("null", evaluated VNull),
      -- Canonical, not platform: eval-visible store paths carry the
      -- /nix/store spelling on every platform, and storeDir must agree
      -- with them (upstream returns the store dir its paths are under).
      ("storeDir", evaluated (mkStr defaultStoreDirText)),
      ("nixVersion", evaluated (mkStr targetNixVersion)),
      ("langVersion", evaluated (VInt 6)),
      ("nixPath", clistFromThunks (map unThunk searchPaths) >>= evaluated . VList),
      ("derivation", derivationWrapper)
    ]
      ++ [("currentTime", evaluated (VInt timestamp)) | not (epPureEval policy)]
      ++ [("currentSystem", evaluated (mkStr currentSystemStr)) | not (epPureEval policy)]

-- | The Nix release whose behaviour the evaluator matches, reported as
-- @builtins.nixVersion@.  Upstream reports its own build's version
-- (@nixVersion@, globals.cc at 2.24.9), so an expression that branches on
-- the value takes the branch it takes on that release.
targetNixVersion :: Text
targetNixVersion = "2.24.9"

-- ---------------------------------------------------------------------------
-- The derivation constant
-- ---------------------------------------------------------------------------

-- | The source of @derivation@, a lambda over the @derivationStrict@ primop.
-- Its value is the set for the first output: the arguments, then one
-- attribute per output holding that output's set, then @all@ (the output
-- sets in the order @outputs@ lists them) and @drvAttrs@ (the arguments),
-- then the output's own @type@, @outputName@, @drvPath@ and @outPath@, a
-- later layer's attribute replacing an earlier one's of the same name.
-- @derivationStrict@ runs only when a @drvPath@ or @outPath@ is forced, so
-- forcing a derivation to WHNF forces the argument set and @outputs@ with
-- each name in it, and none of the other attributes.
--
-- The text is upstream Nix's wrapper byte for byte, comments and blank
-- lines included, as NOTICE credits, because what a program can observe of
-- the wrapper is what that text does: the formals, which @functionArgs@
-- shows, and the name the @\@@ binds, which @toXML@ shows too; @outputs@
-- forced by @map@, then @head@, then @listToAttrs@ over every name, which
-- decides the error a malformed list raises; the arguments' own values in
-- the result, which @==@ shows for a function: it forces both sides, then
-- takes one value as equal to itself; and the position of the function and
-- of each attribute it defines, which @unsafeGetAttrPos@ and @--xml@ show.
-- An output's set is one value in @all@, under its name and as the result,
-- and each output has a @drvPath@ of its own.  Its identifiers (@strict@,
-- @commonAttrs@, @outputsList@, @outputToAttrListElement@ and @x@) are
-- interned as the evaluator starts ("Nix.Eval.StartupSymbols"), so
-- compiling it interns no name, wherever in an evaluation it compiles.
derivationWrapperSource :: ByteString
derivationWrapperSource =
  BC.unlines
    [ "# This is the implementation of the `derivation` builtin function.",
      "# It's actually a wrapper around the `derivationStrict` primop.",
      "# Note that the following comment will be shown in :doc in the repl, but not in the manual.",
      "",
      "/**",
      "  Create a derivation.",
      "",
      "  # Inputs",
      "",
      "  The single argument is an attribute set that describes what to build and how to build it.",
      "  See https://nix.dev/manual/nix/2.23/language/derivations",
      "",
      "  # Output",
      "",
      "  The result is an attribute set that describes the derivation.",
      "  Notably it contains the outputs, which in the context of the Nix language are special strings that refer to the output paths, which may not yet exist.",
      "  The realisation of these outputs only occurs when needed; for example",
      "",
      "    * When `nix-build` or a similar command is run, it realises the outputs that were requested on its command line.",
      "      See https://nix.dev/manual/nix/2.23/command-ref/nix-build",
      "",
      "    * When `import`, `readFile`, `readDir` or some other functions are called, they have to realise the outputs they depend on.",
      "      This is referred to as \"import from derivation\".",
      "      See https://nix.dev/manual/nix/2.23/language/import-from-derivation",
      "",
      "  Note that `derivation` is very bare-bones, and provides almost no commands during the build.",
      "  Most likely, you'll want to use functions like `stdenv.mkDerivation` in Nixpkgs to set up a basic environment.",
      "*/",
      "drvAttrs@{",
      "  outputs ? [ \"out\" ],",
      "  ...",
      "}:",
      "",
      "let",
      "",
      "  strict = derivationStrict drvAttrs;",
      "",
      "  commonAttrs =",
      "    drvAttrs",
      "    // (builtins.listToAttrs outputsList)",
      "    // {",
      "      all = map (x: x.value) outputsList;",
      "      inherit drvAttrs;",
      "    };",
      "",
      "  outputToAttrListElement = outputName: {",
      "    name = outputName;",
      "    value = commonAttrs // {",
      "      outPath = strict.${outputName};",
      "      drvPath = strict.drvPath;",
      "      type = \"derivation\";",
      "      inherit outputName;",
      "    };",
      "  };",
      "",
      "  outputsList = map outputToAttrListElement outputs;",
      "",
      "in",
      "(builtins.head outputsList).value"
    ]

-- | The bindings the free variables of the wrapper and of
-- 'importedDrvToDerivation' resolve to.  Upstream evaluates both in its base
-- environment; this is the slice of that environment they read, so neither
-- needs a knot through 'builtinEnv'.
-- The wrapper is bound against these names too, so it cannot read one the
-- slice lacks.
derivationWrapperScope :: (MonadCData m) => m (Map Text Thunk)
derivationWrapperScope = do
  builtinsUsed <- sequenceA (Map.fromList [(builtinName builtin, builtinFunction builtin) | builtin <- [Builtin.GetAttr, Builtin.Head, Builtin.ListToAttrs]])
  builtinsSet <- attrSetFromMap SetRoot builtinsUsed
  sequenceA $
    Map.fromList
      [ ("derivationStrict", builtinFunction Builtin.DerivationStrict),
        ("map", builtinFunction Builtin.Map),
        ("builtins", evaluated (VAttrs builtinsSet))
      ]

-- | The @derivation@ constant: the wrapper lambda closed over
-- 'derivationWrapperScope'.  One value bound in both the root scope and
-- @builtins@ of the base environment it is made for, as upstream binds it.
-- The source is a constant, so it warns of nothing and a parse failure is a
-- defect in this module, raised as one while the environment is assembled.
derivationWrapper :: (MonadCData m) => m Thunk
derivationWrapper = do
  scope <- derivationWrapperScope
  env <- attrSetFromMap SetRoot scope >>= newScopeEnv EnvRoot Nothing
  interned <- sessionNames
  case parseResult (parseNixWithScope currentHost interned (Map.keysSet scope) "/" derivationWrapperOrigin derivationWrapperSource) of
    Right parsed -> cheapThunk env (parsedExpr parsed)
    Left err -> cdataIO (cInvariantViolated "derivationWrapper" ("the derivation wrapper does not parse: " ++ show err))

-- | The function @import@ applies to the set it makes of a store
-- derivation, to give the derivation's first output's set, as @derivation@
-- gives it.  The text is upstream Nix's, byte for byte, as NOTICE credits.
importedDrvSource :: ByteString
importedDrvSource =
  BC.unlines
    [ "attrs@{",
      "  drvPath,",
      "  outputs,",
      "  name,",
      "  ...",
      "}:",
      "",
      "let",
      "",
      "  commonAttrs = (builtins.listToAttrs outputsList) // {",
      "    all = map (x: x.value) outputsList;",
      "    inherit drvPath name;",
      "    type = \"derivation\";",
      "  };",
      "",
      "  outputToAttrListElement = outputName: {",
      "    name = outputName;",
      "    value = commonAttrs // {",
      "      outPath = builtins.getAttr outputName attrs;",
      "      inherit outputName;",
      "    };",
      "  };",
      "",
      "  outputsList = map outputToAttrListElement outputs;",
      "",
      "in",
      "(builtins.head outputsList).value"
    ]

-- | Where that source is: upstream Nix evaluates the expression as a file
-- of this name, and a position in it reports that name as its path, so a
-- position in it here does too, as one in a file of that name at the root
-- of the file system.
importedDrvOrigin :: SourceOrigin
importedDrvOrigin = SourceFile "/imported-drv-to-derivation.nix"

-- | That function, closed over 'derivationWrapperScope', which binds the
-- names it reads.  Made at each import of a store derivation, where
-- upstream evaluates its file at the first and keeps the function, which
-- nothing an evaluation does can tell apart.  The source is a constant, so
-- it warns of nothing and a parse failure is a defect in this module,
-- raised as one when the function is made.
importedDrvToDerivation :: (MonadCData m) => m Thunk
importedDrvToDerivation = do
  scope <- derivationWrapperScope
  env <- attrSetFromMap SetRoot scope >>= newScopeEnv EnvRoot Nothing
  interned <- sessionNames
  case parseResult (parseNixWithScope currentHost interned (Map.keysSet scope) "/" importedDrvOrigin importedDrvSource) of
    Right parsed -> cheapThunk env (parsedExpr parsed)
    Left err -> cdataIO (cInvariantViolated "importedDrvToDerivation" ("imported-drv-to-derivation.nix does not parse: " ++ show err))

-- ---------------------------------------------------------------------------
-- NIX_PATH parsing
-- ---------------------------------------------------------------------------

-- | Parse a @NIX_PATH@-formatted string into a list of search path entry
-- thunks.  Each entry becomes a @{ prefix, path }@ attrset.
--
-- Format: colon-separated entries, cut as the host this binary runs on
-- cuts them ('splitNixPath'), each either @name=path@ or plain @path@,
-- split at the first @=@.  A plain path gets an empty prefix (matching
-- real Nix behaviour).  The prefix and path keep the entry's bytes, as
-- upstream Nix keeps them.
--
-- @parseNixPath "nixpkgs=\/home\/user\/nixpkgs:custom=\/opt\/custom"@ gives
-- two evaluated thunks, @{ prefix = "nixpkgs"; path =
-- "\/home\/user\/nixpkgs"; }@ and @{ prefix = "custom"; path =
-- "\/opt\/custom"; }@.
parseNixPath :: (MonadCData m) => ByteString -> m [Thunk]
parseNixPath raw
  | BS.null raw = pure []
  | otherwise = mapM parseSearchPathEntry (splitNixPath currentHost raw)

-- | One search path entry, @{ prefix, path }@, from its spelling, as
-- upstream's @LookupPath::Elem::parse@ reads one (search-path.cc): the
-- prefix up to the first @=@, empty when there is none, and the rest the
-- path, whole.  An @-I@ value is one entry so, where @NIX_PATH@ is first
-- split into entries ('parseNixPath').
parseSearchPathEntry :: (MonadCData m) => ByteString -> m Thunk
parseSearchPathEntry entry = do
  let (prefix, path) = case BC.break (== '=') entry of
        (before, after)
          | BS.null after -> ("", before)
          | otherwise -> (before, BS.drop 1 after)
  prefixThunk <- evaluated (mkStrBytes prefix)
  pathThunk <- evaluated (mkStrBytes path)
  attrs <- attrSetFromMap SetRoot (Map.fromList [("prefix", prefixThunk), ("path", pathThunk)])
  evaluated (VAttrs attrs)

-- | The @path@ of every search path entry 'parseNixPath' produced, for the
-- restricted-mode allow list: upstream allows every lookup path root
-- (@resolveLookupPathPath@ with @initAccessControl@), so the roots are
-- read back from the very list the evaluator will search.  A root is the
-- bytes the entry holds.  An entry that is not an attribute set with a
-- string or path @path@ contributes nothing.
searchPathRoots :: (MonadCData m) => [Thunk] -> m [ByteString]
searchPathRoots = fmap catMaybes . mapM entryRoot
  where
    entryRoot thunk =
      readThunkValue thunk >>= \case
        Just (VAttrs attrs) ->
          attrSetLookup "path" attrs >>= \case
            Just pathThunk -> (>>= rootBytes) <$> readThunkValue pathThunk
            Nothing -> pure Nothing
        _ -> pure Nothing
    rootBytes (VStr bytes _) = Just bytes
    rootBytes (VPath p) = Just (TE.encodeUtf8 p)
    rootBytes _ = Nothing

-- | URL schemes that keep a @NIX_PATH@ entry whole when @://@ follows
-- them: the allowlist in @EvalSettings::isPseudoUrl@,
-- src/libexpr/eval-settings.cc at Nix 2.24.9.
nixPathUrlSchemes :: [ByteString]
nixPathUrlSchemes = ["http", "https", "file", "channel", "git", "s3", "ssh"]

-- | Schemes that keep a @NIX_PATH@ entry whole whatever follows their
-- colon: @isPseudoUrl@'s @channel:@ test and @parseNixPath@'s @flake:@
-- test, both in src/libexpr/eval-settings.cc at Nix 2.24.9.
nixPathBareSchemes :: [ByteString]
nixPathBareSchemes = ["channel", "flake"]

-- | The flake reference a search path entry's path names after @flake:@,
-- which upstream's lookup path hook for the scheme resolves in place of
-- a path (@resolveLookupPathPath@ in src/libexpr/eval.cc at Nix 2.36.0).
nixPathFlakeRef :: ByteString -> Maybe ByteString
nixPathFlakeRef = BS.stripPrefix "flake:"

-- | Whether upstream downloads a search path entry's path before it looks
-- for it on this filesystem: @EvalSettings::isPseudoUrl@ (a @channel:@
-- prefix, or one of 'nixPathUrlSchemes' before @://@,
-- src/libexpr/eval-settings.cc at Nix 2.24.9), from the URL
-- 'Nix.Fetch.Url.resolvePseudoUrl' makes of it.
isNixPathDownload :: ByteString -> Bool
isNixPathDownload path =
  "channel:" `BS.isPrefixOf` path
    || (not (BS.null afterScheme) && scheme `elem` nixPathUrlSchemes)
  where
    (scheme, afterScheme) = BS.breakSubstring "://" path

-- | Split a @NIX_PATH@ string into entries as upstream does, on a host.
-- An entry runs to the first colon.  That colon stays in the entry,
-- which then extends through exactly one more colon-free run, when the
-- text between the last @=@ before the colon (or the entry's start) and
-- the colon is:
--
-- * one of 'nixPathBareSchemes', whatever follows the colon, so
--   @channel:nixos-24.11@ and @nixpkgs=channel:nixos-24.11@ stay whole;
-- * one of 'nixPathUrlSchemes' with @//@ after the colon, so
--   @nixpkgs=https://example.com/nixpkgs.tar.gz@ stays whole while an
--   unlisted @foo://x@ splits into @foo@ and @//x@, as it does upstream;
-- * on Windows, a drive ('isDriveOn') with @/@ or @\\@ after the colon,
--   so @C:\\x@, @C:/x@ and @nixpkgs=C:\\x@ stay whole.  Upstream has no
--   such rule and splits every drive path at its letter, as POSIX, where
--   nothing is a drive, does here: @C:\\a@ is the entries @C@ and @\\a@.
--   On Windows the rule also keeps a one-letter scheme such as @C://x@
--   whole, which upstream splits into @C@ and @//x@.
--
-- Only one further run is absorbed, so @https://example.com:8080/x@
-- splits after the host exactly as it does upstream.  Every other colon
-- separates: @/foo:/bar@ is two entries.
--
-- Upstream then joins the entries with spaces and cuts that at
-- whitespace to fill the @nix-path@ setting, so no entry it takes from
-- @NIX_PATH@ is empty or holds whitespace.  On POSIX each entry
-- is cut so here ('tokens'): @a::b@ is @a@ and @b@, @::x@ is @x@,
-- @a:@ is @a@, @a=\/x @ is @a=\/x@, a @NIX_PATH@ of one space gives no
-- entry, and @a=\/x y@ is @a=\/x@ and @y@.  On Windows an entry is only
-- trimmed of the whitespace around it, and dropped when nothing is left,
-- because a Windows path may contain a space, the same reason the drive
-- rule above diverges: @C:\\Program Files\\x@ is one entry.
--
-- The split works on bytes, as upstream's does.  Every delimiter is
-- ASCII, and no byte of a multibyte UTF-8 sequence is, so a UTF-8 entry
-- splits exactly where its text would and any other byte passes through
-- unchanged.
splitNixPath :: Host -> ByteString -> [ByteString]
splitNixPath host = cut . go
  where
    cut = case host of
      PosixHost -> concatMap tokens
      WindowsHost -> filter (not . BS.null) . map trimSeparators
    go remaining
      | BS.null remaining = []
      | otherwise =
          let (segment, rest) = BC.break (== ':') remaining
           in case BC.uncons rest of
                Nothing -> [segment]
                Just (_, afterColon)
                  | keepsColon (BC.takeWhileEnd (/= '=') segment) afterColon ->
                      let (absorbed, afterEntry) = BC.break (== ':') afterColon
                       in BS.concat [segment, ":", absorbed] : go (BS.drop 1 afterEntry)
                  | otherwise -> segment : go afterColon
    -- A drive is ASCII, so the host's rule is asked of the scheme's bytes
    -- read one character each: a byte past ASCII reads as a character no
    -- drive holds.
    keepsColon scheme afterColon
      | scheme `elem` nixPathBareSchemes = True
      | scheme `elem` nixPathUrlSchemes = BS.isPrefixOf "//" afterColon
      | otherwise = startsWithPathSep afterColon && isDriveOn host (TE.decodeLatin1 scheme <> ":")
    startsWithPathSep t = case BC.uncons t of
      Just (c, _) -> c == '/' || c == '\\'
      Nothing -> False
