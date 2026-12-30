{-# LANGUAGE TupleSections #-}

-- | Nix derivation representation and serialization.
--
-- == What is a derivation?
--
-- A derivation (.drv file) is a BUILD RECIPE.  It is the output of
-- evaluating a Nix expression.  When you write:
--
-- @
-- stdenv.mkDerivation {
--   pname = "hello";
--   version = "2.12.1";
--   src = fetchurl { ... };
--   buildInputs = [ zlib ];
-- }
-- @
--
-- The evaluator reduces this to a @.drv@ file that says:
--
-- @
-- Derive(
--   [("out", "\/nix\/store\/abc...-hello-2.12.1", "", "")],
--   [("\/nix\/store\/def...-zlib-1.3.1.drv", ["out"]),
--    ("\/nix\/store\/ghi...-bash-5.2.drv", ["out"])],
--   ["\/nix\/store\/jkl...-hello-2.12.1.tar.gz"],
--   "x86_64-linux",
--   "\/nix\/store\/mno...-bash-5.2\/bin\/bash",
--   ["\/nix\/store\/pqr...-stdenv\/setup"],
--   [("buildInputs", "\/nix\/store\/def...-zlib-1.3.1"),
--    ("builder", "\/nix\/store\/mno...-bash-5.2\/bin\/bash"),
--    ("name", "hello-2.12.1"),
--    ("out", "\/nix\/store\/abc...-hello-2.12.1"),
--    ("src", "\/nix\/store\/jkl...-hello-2.12.1.tar.gz"),
--    ("system", "x86_64-linux")]
-- )
-- @
--
-- That's ATerm format.  Every derivation is:
--
-- 1. __Outputs__: what store paths will be produced (usually just "out")
-- 2. __Input derivations__: other .drv files this depends on (and which
--    of their outputs we need)
-- 3. __Input sources__: non-derivation store paths (source tarballs, patches)
-- 4. __Platform__: what system to build on ("x86_64-linux", "x86_64-windows")
-- 5. __Builder__: the executable to run (usually bash)
-- 6. __Args__: command-line arguments to the builder
-- 7. __Environment__: environment variables for the build
--
-- An input-addressed output's store path comes from a hash of this
-- derivation's ATerm with every output's path, hash fields and variable
-- empty and each input derivation replaced by that same hash of its own
-- ('inputAddressed'); the hash of the .drv file itself names the .drv
-- ('drvFile').  Change any input and you get a different hash and a
-- different output path.  This is how Nix achieves reproducibility.
module Nix.Derivation
  ( -- * Derivation type
    Derivation (..),
    DerivationOutput (..),
    DerivationType (..),
    derivationType,
    absentOutputMessage,
    fixedOutput,
    impureOutputHash,

    -- * ATerm serialization
    toATerm,
    toATermForHash,
    fromATerm,
    readStoredDerivation,

    -- * The .drv file
    drvExtension,
    fixedOutputModulo,
    inputAddressedModulo,
    DrvFile,
    drvFileDerivation,
    drvFileATerm,
    drvFilePath,
    drvFile,
    inputAddressed,

    -- * Platform
    Platform (..),
    currentPlatform,
    Machine (..),
    X86_64Level (..),
    plainMachine,
    extraPlatforms,
    platformToText,
    textToPlatform,
  )
where

import Control.Monad (foldM, unless, when)
import qualified Data.Bifunctor as Bifunctor
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LBS
import Data.Foldable (asum, for_)
import Data.Function (on)
import Data.List (sort, sortBy, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Nix.Derivation.StructuredAttrs (readStructuredAttrs, structuredAttrsKey)
import Nix.ExperimentalFeature (FeatureSet, caDerivationsFeature, dynamicDerivationsFeature, gitHashingFeature, impureDerivationsFeature, noFeatures)
import Nix.Hash (FileIngestionMethod (FlatIngestion, NarIngestion), bytesToHexText, digestByLength, fileIngestionPrefix, makeFixedOutputPath, makeOutputPath, makeTextPath, outputPathName, parseHashAlgo, sha256Digest)
import Nix.Refusal (Refusal (..), refusalText)
import Nix.Store.Path (StorePath)
import qualified Nix.Store.Path as SP
import qualified System.Info as SI

-- | Target platform for a derivation.
data Platform
  = X86_64_Linux
  | X86_64_Darwin
  | Aarch64_Darwin
  | X86_64_Windows
  | Aarch64_Linux
  | I686_Linux
  | I686_Windows
  | Aarch64_Windows
  | OtherPlatform !Text
  deriving (Eq, Ord, Show)

-- | Detect the current platform using 'System.Info'.
-- GHC bakes @os@ and @arch@ into the compiled binary at compile time,
-- so this is equivalent to CPP ifdefs but ormolu-compatible.
currentPlatform :: Platform
currentPlatform = case (SI.arch, SI.os) of
  ("x86_64", "mingw32") -> X86_64_Windows
  ("x86_64", "darwin") -> X86_64_Darwin
  ("aarch64", "darwin") -> Aarch64_Darwin
  ("aarch64", "linux") -> Aarch64_Linux
  ("x86_64", "linux") -> X86_64_Linux
  ("i386", "linux") -> I686_Linux
  ("i386", "mingw32") -> I686_Windows
  ("aarch64", "mingw32") -> Aarch64_Windows
  (arch, os) -> OtherPlatform (packPlatform arch os)

-- | What upstream's default @extra-platforms@ reads of the machine a
-- program runs on (@Settings::getDefaultExtraPlatforms@, globals.cc at
-- 2.36.0).
data Machine = Machine
  { -- | The machine's own system: the program's, but on ARM64 Windows,
    -- which runs the x86_64 program under emulation.
    machineSystem :: !Platform,
    -- | Whether it is Linux under WSL1, which runs no i686 program.
    machineWsl1 :: !Bool,
    -- | Its x86-64 microarchitecture level, as libcpuid finds it, which
    -- upstream asks on x86_64 Linux.
    machineX86_64Level :: !X86_64Level,
    -- | Whether Rosetta 2 is installed, which runs x86_64 macOS programs on
    -- Apple silicon.
    machineRosetta :: !Bool
  }
  deriving (Eq, Show)

-- | An x86-64 microarchitecture level a processor reaches, or none: the
-- levels libcpuid's @feature_level@ gives, each running the programs of
-- the ones before it.
data X86_64Level
  = NoX86_64Level
  | X86_64V1
  | X86_64V2
  | X86_64V3
  | X86_64V4
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A machine that runs the program given natively and has nothing else
-- upstream asks of it.
plainMachine :: Platform -> Machine
plainMachine system = Machine {machineSystem = system, machineWsl1 = False, machineX86_64Level = NoX86_64Level, machineRosetta = False}

-- | The systems a machine executes besides the one this program is built
-- for, as upstream's default @extra-platforms@ lists them
-- (@Settings::getDefaultExtraPlatforms@, globals.cc at 2.34.9 and
-- 2.36.0): on @x86_64-linux@, @i686-linux@ outside WSL1, and each x86-64
-- level up to the one libcpuid's @feature_level@ gives the processor, as
-- @x86_64-v2-linux@; on @aarch64-darwin@, @x86_64-darwin@ where Rosetta's
-- runtime file is installed.  2.24.9 has the @i686-linux@ rule, but
-- checks every feature of each level, and asks @arch@ whether it runs an
-- x86_64 program.  64-bit Windows runs i686 programs through WoW64, so
-- @x86_64-windows@ lists @i686-windows@, the same rule for the system
-- upstream has no entry for, and a machine that runs this program under
-- emulation runs its own programs too, as ARM64 Windows does.
extraPlatforms :: Platform -> Machine -> [Platform]
extraPlatforms built machine =
  [I686_Linux | built == X86_64_Linux, not (machineWsl1 machine)]
    -- A level's number is its place among the levels, none being 0.
    ++ [OtherPlatform ("x86_64-v" <> T.pack (show (fromEnum level)) <> "-linux") | built == X86_64_Linux, level <- [X86_64V1 .. machineX86_64Level machine]]
    ++ [X86_64_Darwin | built == Aarch64_Darwin, machineRosetta machine]
    ++ [I686_Windows | built == X86_64_Windows]
    ++ [machineSystem machine | machineSystem machine /= built]

-- | Format an arch-os pair as a Nix platform string.
packPlatform :: String -> String -> Text
packPlatform arch os =
  let archText = case arch of
        "x86_64" -> "x86_64"
        "aarch64" -> "aarch64"
        other -> other
      osText = case os of
        "mingw32" -> "windows"
        "darwin" -> "darwin"
        "linux" -> "linux"
        other -> other
   in mconcat [T.pack archText, "-", T.pack osText]

-- | Convert a 'Platform' to its Nix text representation.
platformToText :: Platform -> Text
platformToText X86_64_Linux = "x86_64-linux"
platformToText X86_64_Darwin = "x86_64-darwin"
platformToText Aarch64_Darwin = "aarch64-darwin"
platformToText X86_64_Windows = "x86_64-windows"
platformToText Aarch64_Linux = "aarch64-linux"
platformToText I686_Linux = "i686-linux"
platformToText I686_Windows = "i686-windows"
platformToText Aarch64_Windows = "aarch64-windows"
platformToText (OtherPlatform t) = t

-- | Parse a Nix platform string into a 'Platform'.
textToPlatform :: Text -> Platform
textToPlatform t = case t of
  "x86_64-linux" -> X86_64_Linux
  "x86_64-darwin" -> X86_64_Darwin
  "aarch64-darwin" -> Aarch64_Darwin
  "x86_64-windows" -> X86_64_Windows
  "aarch64-linux" -> Aarch64_Linux
  "i686-linux" -> I686_Linux
  "i686-windows" -> I686_Windows
  "aarch64-windows" -> Aarch64_Windows
  other -> OtherPlatform other

-- | A single output of a derivation.
data DerivationOutput = DerivationOutput
  { -- | Output name (usually "out", sometimes "dev", "lib", "doc").
    doName :: !Text,
    -- | The store path this output will be placed at.
    doPath :: !StorePath,
    -- | The content-addressing method and hash algorithm, such as
    -- @sha256@ or @r:sha256@: empty for an input-addressed output.
    doHashAlgo :: !Text,
    -- | The hash that fixes the output: empty for an input-addressed or
    -- a floating content-addressed output, and upstream's @impure@
    -- marker for an impure one.  A fixed output read from text holds its
    -- hash in lowercase base 16, whichever spelling the text used
    -- ('outputOf').
    doHash :: !Text
  }
  deriving (Eq, Show)

-- | A complete derivation - everything needed to build a package.
--
-- The builder, args, and env VALUES are byte strings: they are coerced
-- Nix strings, which carry arbitrary bytes, and they flow byte-exact
-- into the ATerm (and therefore the @.drv@ hash and every output path).
-- Env KEYS are attr names, which nova-nix constrains to valid UTF-8
-- 'Text'; for valid UTF-8, Text ordering equals byte ordering, so the
-- sorted env section matches upstream's bytewise @std::map@ order.
data Derivation = Derivation
  { -- | What this derivation produces.
    drvOutputs :: ![DerivationOutput],
    -- | Other derivations this depends on, and which outputs we need.
    drvInputDrvs :: !(Map StorePath [Text]),
    -- | Non-derivation store paths used as inputs (sources, patches).
    drvInputSrcs :: ![StorePath],
    -- | Target platform: "x86_64-linux", "x86_64-windows", etc.
    drvPlatform :: !Platform,
    -- | The builder executable (store path to bash, or other).
    drvBuilder :: !ByteString,
    -- | Arguments to the builder.
    drvArgs :: ![ByteString],
    -- | Environment variables for the build.
    drvEnv :: !(Map Text ByteString)
  }
  deriving (Eq, Show)

-- | The kind of a derivation, which its outputs make it: upstream's
-- derivation type (@derivation::Type@ in derivations.hh at 2.36.0), as
-- 'derivationType' finds it.  Upstream also has input-addressed outputs
-- whose paths are deferred until they can be known, which no derivation
-- here has: an output with no path is not read ('outputOf').
data DerivationType
  = -- | Each output's path is made from the derivation and its inputs.
    InputAddressed
  | -- | Its one output, @out@, which is fixed by a hash given beforehand
    -- ('fixedOutput').
    FixedOutput !DerivationOutput
  | -- | Its outputs are content-addressed with no hash given beforehand.
    FloatingContentAddressed
  | -- | Its outputs are impure.
    Impure
  deriving (Eq, Show)

-- | The kind of derivation an output makes, as its fields say: with no
-- algorithm an input-addressed one, and with one an impure one for the
-- @impure@ marker, a floating one for no hash and a fixed one, of this
-- output, for a hash.
outputType :: DerivationOutput -> DerivationType
outputType out
  | T.null (doHashAlgo out) = InputAddressed
  | doHash out == impureOutputHash = Impure
  | T.null (doHash out) = FloatingContentAddressed
  | otherwise = FixedOutput out

-- | The kind of derivation a derivation's outputs make, or why they make
-- none, in upstream's words (@derivation::type@ in derivations.cc at
-- 2.36.0).  The outputs are taken in name order, as upstream's map holds
-- them, and the first one that breaks a rule is refused: each must be of
-- the kind of the one before it, a fixed one must be the only one and be
-- named @out@, and floating ones must hash with one algorithm, whatever
-- their methods.  A derivation with no output is refused.  2.24.9 refuses
-- more than one fixed output before it reads a name, and mixed kinds last,
-- so it words some of these refusals otherwise.
derivationType :: Derivation -> Either Text DerivationType
derivationType drv = foldM decide (Nothing, Nothing) (sortOn doName (drvOutputs drv)) >>= maybe (Left "must have at least one output") Right . fst
  where
    -- The kind of the outputs so far, and the algorithm of the first
    -- floating one.
    decide (!before, !floatingAlgo) out = do
      let !kind = outputType out
      for_ before $ \known -> case (known, kind) of
        (FixedOutput _, FixedOutput _) -> Left "only one fixed output is allowed for now"
        _ -> when (known /= kind) (Left "can't mix derivation output types")
      case kind of
        FixedOutput _ | doName out /= fixedOutputName -> Left "single fixed output must be named \"out\""
        _ -> pure ()
      !algo <- case kind of
        FloatingContentAddressed -> Just <$> sameAlgorithm floatingAlgo (outputHashAlgo (doHashAlgo out))
        _ -> pure floatingAlgo
      pure (Just kind, algo)
    sameAlgorithm Nothing algo = Right algo
    sameAlgorithm (Just first) algo
      | first == algo = Right first
      | otherwise = Left "all floating outputs must use the same hash algorithm"

-- | The hash algorithm an output's algorithm field names, less the prefix
-- that names its method, as upstream takes it off
-- (@ContentAddressMethod::parsePrefix@ in content-address.cc).
outputHashAlgo :: Text -> Text
outputHashAlgo algoField = fromMaybe algoField (asum [T.stripPrefix prefix algoField | prefix <- [fileIngestionPrefix NarIngestion, gitMethodPrefix, textMethodPrefix]])

-- | The output of a fixed-output derivation: its one output, @out@, with
-- the hash that fixes it, which 'derivationType' finds.  Any other
-- derivation has none, as does one whose outputs make no kind of
-- derivation, such as a fixed output beside others.
fixedOutput :: Derivation -> Maybe DerivationOutput
fixedOutput drv = case derivationType drv of
  Right (FixedOutput out) -> Just out
  _ -> Nothing

-- | The name of the one output a fixed-output derivation has.
fixedOutputName :: Text
fixedOutputName = "out"

-- | What the hash field of an impure derivation's output holds in a @.drv@:
-- the output has no hash fixed beforehand, and says so with this word.
impureOutputHash :: Text
impureOutputHash = "impure"

-- | Serialize a derivation to ATerm format (the .drv file format).
-- This serialization is what gets hashed to compute the store path,
-- so the result is BYTES: env values, args, and the builder land in it
-- exactly as coerced, with no encoding step in between.
--
-- Format: @Derive([outputs],[inputDrvs],[inputSrcs],platform,builder,[args],[env])@
toATerm :: Derivation -> ByteString
toATerm = toATermForHash False Nothing

-- | Serialize a derivation for HASHING, with the two knobs the Nix
-- derivation-hash algorithm needs:
--
--   * @maskOutputs@: render every output path as the empty string.  Used
--     when computing a derivation's own output paths (not yet known) via
--     @hashDerivationModulo@.
--   * @inputSubst@: when @Just subs@, render the input-derivations section
--     from @subs@ - pairs of @(moduloHashHex, outputNames)@ - instead of
--     from 'drvInputDrvs'.  Each input derivation's store path is replaced
--     by its own modulo hash, so two derivations differing only in an
--     input's path spelling (not its content) hash identically.
--
-- @toATermForHash False Nothing@ is exactly 'toATerm'.
toATermForHash :: Bool -> Maybe [(Text, [Text])] -> Derivation -> ByteString
toATermForHash maskOutputs inputSubst drv =
  LBS.toStrict
    $ B.toLazyByteString
    $ "Derive("
      <> atermOutputsWith maskOutputs (drvOutputs drv)
      <> ","
      <> inputDrvsSection
      <> ","
      <> atermInputSrcs (drvInputSrcs drv)
      <> ","
      <> atermUnquotedText (platformToText (drvPlatform drv))
      <> ","
      <> atermString (drvBuilder drv)
      <> ","
      <> atermList (map atermString (drvArgs drv))
      <> ","
      <> atermEnv (drvEnv drv)
      <> ")"
  where
    inputDrvsSection = case inputSubst of
      Nothing -> atermInputDrvs (drvInputDrvs drv)
      Just subs -> atermInputDrvsSubst subs

-- | Serialize outputs: @[(name,path,hashAlgo,hash)]@, sorted by output name.
-- When @maskOutputs@ is set, every path is rendered as @\"\"@ (used by the
-- masked modulo hash, where output paths aren't known yet).
atermOutputsWith :: Bool -> [DerivationOutput] -> B.Builder
atermOutputsWith maskOutputs outs =
  let sorted = sortBy (compare `on` doName) outs
   in atermList (map render sorted)
  where
    render out =
      "("
        <> atermUnquotedText (doName out)
        <> ","
        <> atermStorePathText (if maskOutputs then "" else SP.storePathToText SP.defaultStoreDir (doPath out))
        <> ","
        <> atermUnquotedText (doHashAlgo out)
        <> ","
        <> atermUnquotedText (doHash out)
        <> ")"

-- | Input-derivations serializer for the modulo substitution: keys are the
-- modulo-hash hex strings.  Entries that share a key are merged, unioning
-- their output-name sets, so the section carries one entry per distinct modulo
-- hash: two inputs that collapse to the same modulo hash (e.g. two fetches
-- differing only in URL) become a single entry.  'Set.union' makes the merge
-- order-independent; 'Map.toAscList' and 'Set.toAscList' fix the ascending
-- hex-key and output-name order (hex is lowercase, so this is the bytewise
-- order).
atermInputDrvsSubst :: [(Text, [Text])] -> B.Builder
atermInputDrvsSubst subs =
  let merged = Map.fromListWith Set.union [(key, Set.fromList outs) | (key, outs) <- subs]
   in atermList (map render (Map.toAscList merged))
  where
    render (key, outs) = "(" <> atermUnquotedText key <> "," <> atermList (map atermUnquotedText (Set.toAscList outs)) <> ")"

-- | Sort and deduplicate output names, in ascending order.
sortNubText :: [Text] -> [Text]
sortNubText = Set.toAscList . Set.fromList

-- | Serialize input derivations: @[(drvPath,[outName1,outName2])]@
-- Sorted by store path for determinism.
atermInputDrvs :: Map StorePath [Text] -> B.Builder
atermInputDrvs drvs =
  let sorted = Map.toAscList drvs
   in atermList (map atermInputDrv sorted)

atermInputDrv :: (StorePath, [Text]) -> B.Builder
atermInputDrv (sp, outs) =
  "("
    <> atermStorePathText (SP.storePathToText SP.defaultStoreDir sp)
    <> ","
    <> atermList (map atermUnquotedText (sortNubText outs))
    <> ")"

-- | Serialize input sources: @[path1,path2,...]@
-- Sorted for deterministic ATerm hashing.
atermInputSrcs :: [StorePath] -> B.Builder
atermInputSrcs srcs =
  let sorted = sortBy (compare `on` SP.storePathToText SP.defaultStoreDir) srcs
   in atermList (map (atermStorePathText . SP.storePathToText SP.defaultStoreDir) sorted)

-- | Bracketed, comma-separated section.
atermList :: [B.Builder] -> B.Builder
atermList items = "[" <> mconcat (intersperseComma items) <> "]"
  where
    intersperseComma [] = []
    intersperseComma [only] = [only]
    intersperseComma (item : rest) = item : "," : intersperseComma rest

-- | Serialize environment: @[(key,value)]@ sorted by key.  Keys are
-- valid-UTF-8 Text, so 'Map.toAscList' order equals upstream's bytewise
-- order; values are raw bytes.
atermEnv :: Map Text ByteString -> B.Builder
atermEnv env =
  let sorted = Map.toAscList env
   in atermList (map atermEnvPair sorted)

atermEnvPair :: (Text, ByteString) -> B.Builder
atermEnvPair (key, val) =
  "(" <> atermStringT key <> "," <> atermString val <> ")"

-- | ATerm string: double-quoted with standard escaping, byte-level.
-- Every escapable is a single ASCII byte, so escaping the byte stream is
-- exactly upstream's per-char escaping over its byte strings.
atermString :: ByteString -> B.Builder
atermString s = "\"" <> escapeATermBytes s <> "\""

-- | ATerm string from Text, an environment variable's name or a store
-- path where the store directory is spelled with backslashes
-- ('StorePathSpelling'): UTF-8 bytes, then the shared byte-level escaping.
atermStringT :: Text -> B.Builder
atermStringT = atermString . TE.encodeUtf8

-- | A string of a field written with no escape: the names of outputs and
-- of the outputs taken of an input derivation, the platform, the hash
-- algorithm and hash, and a store path except where the store directory is
-- spelled with backslashes ('atermStorePathText').  Its bytes are written
-- as they are.  The reader takes the platform, the names and a store path
-- with no escape too, so a line break or a tab in the platform or in the
-- name of an output taken of an input derivation is read back as written,
-- while a quote or a backslash in either makes a file that is not read
-- back, as the reader ends the string at the quote and refuses the
-- backslash.  The hash fields are read as escaped strings, so a backslash
-- in one is read as an escape.
atermUnquotedText :: Text -> B.Builder
atermUnquotedText text = "\"" <> B.byteString (TE.encodeUtf8 text) <> "\""

-- | A store path as the format writes it ('StorePathSpelling').
atermStorePathText :: Text -> B.Builder
atermStorePathText = case storePathSpelling of
  EscapedStorePaths -> atermStringT
  RawStorePaths -> atermUnquotedText

-- | How a derivation holds a store path: a store directory spelled with a
-- backslash, as on Windows, makes the path an escaped string like any
-- other, and everywhere else it is a string with no escape in it.
data StorePathSpelling = RawStorePaths | EscapedStorePaths

-- | The spelling this platform's store directory needs.
storePathSpelling :: StorePathSpelling
storePathSpelling = case SI.os of
  "mingw32" -> EscapedStorePaths
  _ -> RawStorePaths

-- | Escape the five ATerm specials; all other bytes pass through verbatim.
-- Scans for the next special with 'BC.break' so clean spans copy in bulk.
escapeATermBytes :: ByteString -> B.Builder
escapeATermBytes s =
  let (plain, rest) = BC.break atermSpecial s
   in case BC.uncons rest of
        Nothing -> B.byteString plain
        Just (c, remaining) ->
          B.byteString plain <> escapeOne c <> escapeATermBytes remaining
  where
    escapeOne '\\' = "\\\\"
    escapeOne '"' = "\\\""
    escapeOne '\n' = "\\n"
    escapeOne '\r' = "\\r"
    escapeOne '\t' = "\\t"
    -- Unreachable: 'BC.break atermSpecial' only stops at the five specials.
    escapeOne c = B.charUtf8 c

-- | Whether a character is written as an escape: the five the format
-- escapes, which a string holds in no other form.
atermSpecial :: Char -> Bool
atermSpecial c = c == '\\' || c == '"' || c == '\n' || c == '\r' || c == '\t'

-- ---------------------------------------------------------------------------
-- The .drv file
-- ---------------------------------------------------------------------------

-- | A derivation and the @.drv@ file it is written as: its ATerm, and the
-- text path that ATerm, its inputs and its name give it.  The constructor
-- is not exported, so the bytes are always the derivation's rendering and
-- the path always theirs.
data DrvFile = DrvFile !Derivation !ByteString !StorePath
  deriving (Eq, Show)

-- | The derivation the file holds.
drvFileDerivation :: DrvFile -> Derivation
drvFileDerivation (DrvFile drv _ _) = drv

-- | The file's contents: the derivation's 'toATerm'.
drvFileATerm :: DrvFile -> ByteString
drvFileATerm (DrvFile _ aterm _) = aterm

-- | The file's store path, the derivation's @drvPath@.
drvFilePath :: DrvFile -> StorePath
drvFilePath (DrvFile _ _ path) = path

-- | The @.drv@ file of a derivation named @name@: the text path named
-- @name.drv@ for its ATerm, referring to its input sources and input
-- derivations and not to its outputs.  'Left' when @name.drv@ breaks the
-- store-path name rules, as 'makeTextPath' refuses it.
drvFile :: Text -> Derivation -> Either SP.BadStorePath DrvFile
drvFile name drv =
  DrvFile drv aterm <$> makeTextPath (name <> drvExtension) (sha256Digest aterm) references
  where
    aterm = toATerm drv
    references = drvInputSrcs drv <> Map.keys (drvInputDrvs drv)

-- | The refusal of an output, by its name, that the derivation at a path does
-- not have.
absentOutputMessage :: StorePath -> Text -> Text
absentOutputMessage drvPath name = "derivation '" <> SP.storePathToText SP.defaultStoreDir drvPath <> "' does not have wanted outputs '" <> name <> "'"

-- | What a derivation's file name ends in, after the derivation's name.
drvExtension :: Text
drvExtension = ".drv"

-- | The modulo hash of a fixed-output derivation, as upstream hashes one
-- for what depends on it: the SHA-256 of
-- @fixed:out:\<algo\>:\<hash\>:\<path\>@, which leaves the rest of the
-- derivation out, so what depends on a fixed output does not change when
-- the way it is fetched does.  The hash and the path are the output's own,
-- which a derivation read from a store path holds as upstream hashes them:
-- the hash in base 16 and the path the content address makes
-- ('readStoredDerivation').  'Nothing' for an input-addressed derivation,
-- which its inputs hash ('inputAddressedModulo'), and only for that kind.
-- A derivation whose outputs make no kind of derivation is refused
-- ('derivationType'), as upstream refuses one it is asked to hash, and so
-- is one whose outputs are floating content-addressed or impure, whose
-- hash upstream defers until the derivation is built, which nova-nix does
-- not work out.
fixedOutputModulo :: Derivation -> Either Text (Maybe ByteString)
fixedOutputModulo drv = derivationType drv >>= hashed
  where
    hashed (FixedOutput out) = Right (Just (fixedHash out))
    hashed InputAddressed = Right Nothing
    hashed FloatingContentAddressed = Left unhashedKindRefusal
    hashed Impure = Left unhashedKindRefusal
    fixedHash out =
      sha256Digest (TE.encodeUtf8 ("fixed:out:" <> doHashAlgo out <> ":" <> doHash out <> ":" <> SP.storePathToText SP.defaultStoreDir (doPath out)))

-- | Why a derivation whose outputs are floating content-addressed or
-- impure has no modulo hash: it is not known until the derivation is
-- built.
unhashedKindRefusal :: Text
unhashedKindRefusal = "the hash of a derivation whose outputs are content-addressed with no hash fixed beforehand, or impure, is not known until it is built, which nova-nix does not work out"

-- | The modulo hash of any other derivation, as upstream hashes it, given
-- the modulo hash (hex) of each input
-- derivation with the outputs taken from it: the SHA-256 of its rendering
-- with those hashes in place of the input derivations ('toATermForHash').
inputAddressedModulo :: [(Text, [Text])] -> Derivation -> ByteString
inputAddressedModulo inputHashes drv = sha256Digest (toATermForHash False (Just inputHashes) drv)

-- | The @.drv@ file of a derivation named @name@ with every output
-- input-addressed.  Its outputs are deferred with their variables empty, as
-- the derivation primitive defers them and as @nix develop@ defers those of
-- a fixed or input-addressed target, then filled in, and the result is
-- written as a derivation.
--
-- @inputHashes@ pairs the modulo hash (hex) of each input derivation with
-- the outputs taken from it, as 'toATermForHash' substitutes them.  Each
-- output keeps its name and gets the path @makeOutputPath@ gives for the
-- masked modulo hash: the hash of the rendering with every output's path,
-- hash fields and variable empty and the input hashes in place of the input
-- derivations.  The variable of each output's name then holds its path.
-- Whatever the outputs and their variables held before counts for nothing,
-- and the rest of the derivation is kept.
--
-- 'Left' on a name the store-path rules refuse: an output's composed name
-- first, in name order, then @name.drv@, as upstream refuses them.
inputAddressed :: Text -> [(Text, [Text])] -> Derivation -> Either SP.BadStorePath DrvFile
inputAddressed name inputHashes drv = do
  outputs <- traverse filledIn (sort (map doName (drvOutputs drv)))
  drvFile name drv {drvOutputs = outputs, drvEnv = foldr withPath (drvEnv drv) outputs}
  where
    masked =
      drv
        { drvOutputs = [output {doHashAlgo = "", doHash = ""} | output <- drvOutputs drv],
          drvEnv = foldr (\output -> Map.insert (doName output) "") (drvEnv drv) (drvOutputs drv)
        }
    moduloHash = sha256Digest (toATermForHash True (Just inputHashes) masked)
    filledIn outputName = do
      path <- makeOutputPath outputName moduloHash name
      pure (DerivationOutput outputName path "" "")
    withPath output = Map.insert (doName output) (TE.encodeUtf8 (SP.storePathToText SP.defaultStoreDir (doPath output)))

-- ---------------------------------------------------------------------------
-- ATerm parser (hand-rolled recursive descent)
-- ---------------------------------------------------------------------------

-- | Parser state: remaining input bytes.  The @.drv@ on disk is a byte
-- string; only Text-shaped fields (names, paths, keys) decode, and only
-- after unescaping.
newtype Parser a = Parser {runParser :: ByteString -> Either ParseFailure (a, ByteString)}

-- | Why a parse stopped.  Reading a derivation from a store path puts the
-- path before a failure of the first kind and leaves a failure of the
-- second as it is ('readStoredDerivation'), as upstream does.
data ParseFailure
  = -- | The bytes are not a derivation's ATerm, or break a rule of its
    -- format, in the words that say where.
    FormatFailure !Text
  | -- | The bytes are a derivation upstream refuses for another reason,
    -- or one nova-nix does not read, and why.
    Refused !Refusal

instance Functor Parser where
  fmap f (Parser p) = Parser $ \input -> case p input of
    Left err -> Left err
    Right (val, rest) -> Right (f val, rest)

instance Applicative Parser where
  pure val = Parser $ \input -> Right (val, input)
  Parser pf <*> Parser pa = Parser $ \input -> case pf input of
    Left err -> Left err
    Right (f, rest) -> case pa rest of
      Left err -> Left err
      Right (a, rest2) -> Right (f a, rest2)

instance Monad Parser where
  Parser pa >>= f = Parser $ \input -> case pa input of
    Left err -> Left err
    Right (a, rest) -> runParser (f a) rest

parserFail :: Text -> Parser a
parserFail = parserFailWith . malformed

-- | A failure of the ATerm's format, in nova-nix's words.
malformed :: Text -> ParseFailure
malformed = FormatFailure . ("ATerm parse error: " <>)

-- | Stop the parse for the reason given.
parserFailWith :: ParseFailure -> Parser a
parserFailWith failure = Parser $ \_ -> Left failure

-- | Lossy decode for parse-error snippets only.
snippet :: ByteString -> Text
snippet = TE.decodeUtf8With lenientDecode

-- | Consume a specific character.
pChar :: Char -> Parser ()
pChar expected = Parser $ \input ->
  case BC.uncons input of
    Just (c, rest) | c == expected -> Right ((), rest)
    Just (c, _) -> Left (malformed ("expected '" <> T.singleton expected <> "' but got '" <> T.singleton c <> "'"))
    Nothing -> Left (malformed ("expected '" <> T.singleton expected <> "' but got end of input"))

-- | Consume a specific string prefix.
pString :: ByteString -> Parser ()
pString prefix = Parser $ \input ->
  case BS.stripPrefix prefix input of
    Just rest -> Right ((), rest)
    Nothing -> Left (malformed ("expected \"" <> snippet prefix <> "\" at: " <> snippet (BS.take 20 input)))

-- | Parse a quoted ATerm string with escape handling; the content is the
-- raw unescaped bytes.  The fields whose contents are arbitrary use this:
-- the builder, its arguments, the environment, and an output's algorithm
-- and hash.
pQuotedString :: Parser ByteString
pQuotedString = do
  pChar '"'
  content <- pStringContent
  pChar '"'
  pure content

-- | A string the format holds with no escape in it, for the fields of
-- restricted alphabets: output names, store paths, the platform and the
-- output names an input derivation takes.  An escape in one is a second
-- encoding of one value, so it is refused.
pUnquotedString :: Parser ByteString
pUnquotedString = pChar '"' *> Parser unquoted
  where
    unquoted input = case BC.break (== '"') input of
      (_, rest) | BS.null rest -> Left unterminatedString
      (content, rest)
        | BC.elem '\\' content -> Left (FormatFailure "unexpected escape sequence in unquoted string")
        | otherwise -> Right (content, BS.drop 1 rest)

-- | Like 'pQuotedString' for Text-shaped fields (names, env keys,
-- algorithm and hash): strict UTF-8 decode after unescaping, so invalid
-- bytes in a field nova-nix represents as Text are a parse error, never
-- mojibake.
pQuotedText :: Parser Text
pQuotedText = pQuotedString >>= decodedField

-- | Like 'pUnquotedString' for Text-shaped fields, decoded as 'pQuotedText'
-- decodes.
pUnquotedText :: Parser Text
pUnquotedText = pUnquotedString >>= decodedField

-- | A field's bytes as Text.
decodedField :: ByteString -> Parser Text
decodedField content = case TE.decodeUtf8' content of
  Right t -> pure t
  Left _ -> parserFail ("invalid UTF-8 in ATerm string: " <> snippet (BS.take 40 content))

-- | The text of a store path field, as the platform's store directory is
-- spelled ('StorePathSpelling').
pStorePathText :: Parser Text
pStorePathText = case storePathSpelling of
  EscapedStorePaths -> pQuotedText
  RawStorePaths -> pUnquotedText

-- | A store path as a derivation names it, in its canonical form, or
-- refused in the words 'canonicalStorePath' gives.
pStorePath :: Parser StorePath
pStorePath = pStorePathText >>= either (parserFailWith . Refused . Stated) pure . canonicalStorePath

-- | Parse the contents of a quoted string (up to unescaped quote).  Scans
-- to the next character the format escapes with 'BC.break' so clean spans
-- are copied in bulk, accumulating reversed chunks (O(n) total).  A quote
-- ends the string, a backslash starts one of the escapes ('unescape'), and
-- any other character that is escaped, a line break or a tab, is refused
-- as it stands.
pStringContent :: Parser ByteString
pStringContent = Parser $ \input -> go input []
  where
    go remaining acc =
      let (plain, rest) = BC.break atermSpecial remaining
       in case BC.uncons rest of
            Nothing -> Left unterminatedString
            Just ('"', _) -> Right (BS.concat (reverse (plain : acc)), rest)
            Just ('\\', afterSlash) -> case BC.uncons afterSlash of
              Nothing -> Left unterminatedString
              Just (letter, rest2) -> case unescape letter of
                Just character -> go rest2 (BC.singleton character : plain : acc)
                Nothing -> Left (FormatFailure ("unknown escape '\\" <> snippet (BC.singleton letter) <> "'"))
            Just _ -> Left (FormatFailure "invalid character in string")

-- | The character an escape's letter stands for: the inverse of what
-- 'escapeATermBytes' writes.
unescape :: Char -> Maybe Char
unescape letter = case letter of
  'n' -> Just '\n'
  'r' -> Just '\r'
  't' -> Just '\t'
  '\\' -> Just '\\'
  '"' -> Just '"'
  _ -> Nothing

-- | A string that does not end.
unterminatedString :: ParseFailure
unterminatedString = FormatFailure "unterminated string in derivation"

-- | Parse a comma-separated list enclosed in brackets: @[item,item,...]@.
-- An item that does not parse ends the parse with its own failure.
pList :: Parser a -> Parser [a]
pList pItem = pFoldList () (\() -> (,()) <$> pItem)

-- | 'pList' whose item parser is given what the items before it left, and
-- gives what the items after it are to see.
pFoldList :: s -> (s -> Parser (a, s)) -> Parser [a]
pFoldList start pItem = pChar '[' *> items <* pChar ']'
  where
    items = Parser $ \input -> case BC.uncons input of
      Just (']', _) -> Right ([], input)
      _ -> more start input []
    more state input acc = do
      ((item, next), rest) <- runParser (pItem state) input
      case BC.uncons rest of
        Just (',', afterSep) -> more next afterSep (item : acc)
        _ -> Right (reverse (item : acc), rest)

-- | A list of entries @(key,value)@ whose keys ascend, as a derivation
-- writes one: the format has one encoding of a map, so a key twice, or
-- after a greater one, is refused, naming the key as the second argument
-- does.  The check follows the entry's value, before its closing
-- parenthesis.
pOrderedMap :: (Ord k) => (k -> Text) -> Parser k -> (k -> Parser v) -> Parser [(k, v)]
pOrderedMap describe pKey pValue = pFoldList Nothing $ \previous -> do
  pChar '('
  key <- pKey
  pChar ','
  value <- pValue key
  checkAscending describe previous key
  pChar ')'
  pure ((key, value), Just key)

-- | A list of items that ascend, as 'pOrderedMap' holds its keys to.  The
-- check follows the item.
pOrderedSet :: (Ord k) => (k -> Text) -> Parser k -> Parser [k]
pOrderedSet describe pItem = pFoldList Nothing $ \previous -> do
  key <- pItem
  checkAscending describe previous key
  pure (key, Just key)

-- | Refuse a key that does not come after the one before it.
checkAscending :: (Ord k) => (k -> Text) -> Maybe k -> k -> Parser ()
checkAscending describe previous key = case (`compare` key) <$> previous of
  Just EQ -> parserFailWith (FormatFailure ("duplicate " <> describe key))
  Just GT -> parserFailWith (FormatFailure (describe key <> " does not appear in a sorted order"))
  _ -> pure ()

-- | Parse the fields of an output after its name: @path, hashAlgo, hash@.
-- The output name is validated with the store-name rules at this parse
-- boundary: it later becomes a filesystem component under the build
-- dir and an environment variable name, and a @.drv@ from disk is input,
-- not trusted state.  The rest of the tuple is read as upstream reads an
-- output ('outputOf'), given the derivation's name when it is known.
pOutput :: Maybe Text -> Text -> Parser DerivationOutput
pOutput derivationName name = do
  pathStr <- pStorePathText
  pChar ','
  hashAlgo <- pQuotedText
  pChar ','
  hashVal <- pQuotedText
  case SP.checkStorePathName name of
    Left err -> parserFail ("invalid output name: " <> SP.storePathNameErrorText err)
    Right () -> either parserFailWith pure (outputOf derivationName name pathStr hashAlgo hashVal)

-- | An output from the name of the derivation it is read from, when that
-- is known, and its four fields, with upstream's checks in upstream's
-- order.  An algorithm field names a method by a prefix, @r:@ for a NAR
-- hash, and @git:@ and @text:@ for methods that need an experimental
-- feature; a name that is no algorithm is refused.  With an algorithm, a
-- hash of @impure@ marks an impure output and no hash a floating
-- content-addressed one, which need features too, and any other hash
-- fixes the output: its path must be a store path and its hash a digest of
-- the algorithm's size in one of the spellings a hash takes without a
-- prefix, each refused in the words upstream refuses it with.  The output
-- holds the digest in base 16, as upstream hashes and writes it.  When the
-- derivation's name is known, its path must also be the one its content
-- address makes, or the output fails the format.  With no algorithm, a hash
-- is a format error, and the output is input-addressed.
-- nova-nix implements none of these features, so each is refused as
-- upstream refuses it with the feature off, and as not implemented when it
-- is on.  One thing upstream reads is not: an output with no path, which
-- is one whose path is yet to be known, is refused as such.
outputOf :: Maybe Text -> Text -> Text -> Text -> Text -> Either ParseFailure DerivationOutput
outputOf derivationName name pathStr algoField hashVal
  | T.null algoField = case (hashVal, T.null pathStr) of
      ("", True) -> Left (Refused (Stated ("output '" <> name <> "' is deferred, which is to say it has no path until it is built, and nova-nix does not read a derivation with one")))
      ("", False) -> (\sp -> DerivationOutput name sp "" "") <$> storePath
      _ -> Left (FormatFailure "hash specified without hash algorithm")
  | T.isPrefixOf gitMethodPrefix algoField = Left (Refused (NeedsFeature gitHashingFeature Nothing))
  | T.isPrefixOf textMethodPrefix algoField = Left (Refused (NeedsFeature dynamicDerivationsFeature (Just "text-hashed derivation output")))
  | Left err <- parseHashAlgo algo = Left (Refused err)
  | hashVal == impureOutputHash = Left (Refused (NeedsFeature impureDerivationsFeature Nothing))
  | T.null hashVal = Left (Refused (NeedsFeature caDerivationsFeature Nothing))
  | otherwise = do
      sp <- storePath
      digest <- Bifunctor.first Refused (digestByLength algo hashVal)
      for_ derivationName (agreesWithContentAddress sp digest)
      pure (DerivationOutput name sp algoField (bytesToHexText digest))
  where
    algo = outputHashAlgo algoField
    storePath = Bifunctor.first (Refused . Stated) (canonicalStorePath pathStr)
    agreesWithContentAddress sp digest drvName = do
      made <- Bifunctor.first (Refused . Stated . SP.badStorePathText) (makeFixedOutputPath (outputPathName drvName name) algo (ingestionMethod algoField) digest)
      when (made /= sp) (Left (FormatFailure ("derivation output '" <> name <> "' has path '" <> pathStr <> "', which does not match its content address")))

-- | The method an algorithm field names: @r:@ for a NAR hash, and a flat
-- file otherwise.  A field naming another method is refused before this
-- is asked.
ingestionMethod :: Text -> FileIngestionMethod
ingestionMethod algoField
  | fileIngestionPrefix NarIngestion `T.isPrefixOf` algoField = NarIngestion
  | otherwise = FlatIngestion

-- | The prefixes of the algorithm field that name the Git and the text
-- methods of hashing an output.
gitMethodPrefix, textMethodPrefix :: Text
gitMethodPrefix = "git:"
textMethodPrefix = "text:"

-- | The store directories a derivation's paths are written under: the
-- default one, and the Windows one.
aTermStoreDirs :: [Text]
aTermStoreDirs = [SP.defaultStoreDirText, "C:\\nix\\store"]

-- | A store path as a derivation names it, or the words upstream refuses
-- it with: a path that is not under a store directory is not in the Nix
-- store, and what follows the directory is a base name, refused as
-- 'SP.storePathFromBaseName' refuses one.  Either separator may follow the
-- directory, as 'SP.parseStorePath' accepts them.
canonicalStorePath :: Text -> Either Text StorePath
canonicalStorePath pathStr =
  case [base | dir <- aTermStoreDirs, sep <- ["/", "\\"], Just base <- [T.stripPrefix (dir <> sep) pathStr]] of
    base : _ -> SP.storePathFromBaseName base
    [] -> Left ("path '" <> pathStr <> "' is not in the Nix store")

-- | Parse an input derivation's output names: a set of names written
-- without escapes, in order.  An entry that names none cannot be told from
-- no entry, so it is refused.
pInputDrvOutputs :: StorePath -> Parser [Text]
pInputDrvOutputs drvPath = do
  outs <- pOrderedSet (\name -> "set item '" <> name <> "'") pUnquotedText
  when (null outs) (parserFailWith (FormatFailure ("inputDrvs entry for '" <> SP.storePathToText SP.defaultStoreDir drvPath <> "' specifies no outputs")))
  pure outs

-- | Parse an input derivation's path, which names a derivation.
pInputDrvPath :: Parser StorePath
pInputDrvPath = do
  sp <- pStorePath
  unless (drvExtension `T.isSuffixOf` SP.spName sp) (parserFailWith (FormatFailure ("store path '" <> SP.storePathBasename sp <> "' is not a valid derivation path")))
  pure sp

-- | Parse a full derivation from its ATerm bytes.
-- Format: @Derive([outputs],[inputDrvs],[inputSrcs],platform,builder,[args],[env])@
--
-- Total function: returns @Left@ on any malformed input.  What needs an
-- experimental feature is refused as with every feature off, which is what
-- a reader that holds no configuration says ('readStoredDerivation' reads
-- under one).  A fixed output's path is not compared with the one its
-- content address makes, since that path is made with the derivation's
-- name, which the bytes do not give.
fromATerm :: ByteString -> Either Text Derivation
fromATerm = Bifunctor.first (failureText noFeatures) . parseATerm Nothing

-- | The derivation in the file of a store path, as upstream reads it: a
-- failure of the ATerm's format is reported with the path before it, an
-- empty file as that and a hint at the disk, and a derivation refused for
-- any other reason in the words it is refused with, as 'fromATerm' reports
-- it.  The name of the derivation is the path's, and a fixed output must be
-- at the path its content address makes for that name ('outputOf').
readStoredDerivation :: FeatureSet -> StorePath -> ByteString -> Either Text Derivation
readStoredDerivation features sp bytes
  | BS.null bytes = Left (atPath "file is empty (possible filesystem corruption)")
  | otherwise = Bifunctor.first storedFailureText (parseATerm (Just derivationName) bytes)
  where
    derivationName = fromMaybe (SP.spName sp) (T.stripSuffix drvExtension (SP.spName sp))
    storedFailureText (FormatFailure err) = atPath err
    storedFailureText refusal = failureText features refusal
    atPath err = "error parsing derivation '" <> SP.storePathToText SP.defaultStoreDir sp <> "': " <> err

-- | The words of a failure, with no path.
failureText :: FeatureSet -> ParseFailure -> Text
failureText _ (FormatFailure err) = err
failureText features (Refused refusal) = refusalText features refusal

-- | The parse of a derivation's ATerm, with why it failed.  The derivation's
-- name is the one the caller knows, if it does.
parseATerm :: Maybe Text -> ByteString -> Either ParseFailure Derivation
parseATerm derivationName input = case runParser (pDerivation derivationName) input of
  Left failure -> Left failure
  Right (drv, remaining)
    | BS.null remaining -> Right drv
    | otherwise -> Left (malformed ("unexpected trailing: " <> snippet (BS.take 40 remaining)))

-- | What follows the @D@ that opens the ATerm of a derivation in the
-- traditional format, and in the format that names a version.
traditionalRest, versionedRest :: ByteString
traditionalRest = "erive("
versionedRest = "rvWithVersion("

-- | The one version the format that names a version has.
dynamicVersion :: ByteString
dynamicVersion = "xp-dyn-drv"

-- | The start of a derivation's ATerm.  The traditional format opens with
-- @Derive(@.  The other names a version of the format: the dynamic
-- derivations one, which needs a feature nova-nix does not implement, or
-- one that is not known.  The reason the feature is needed names the
-- derivation when its name is known.  A @D@ followed by neither an @e@
-- nor an @r@ is no derivation at all, which is refused in words that name
-- no path, as a failure of the format is not.
pATermStart :: Maybe Text -> Parser ()
pATermStart derivationName = do
  pChar 'D'
  Parser $ \afterD -> case BC.uncons afterD of
    Just ('e', _) -> runParser (pString traditionalRest) afterD
    Just ('r', _) -> runParser (pString versionedRest *> (pQuotedString >>= refuseVersion)) afterD
    _ -> Left (Refused (Stated "derivation does not start with 'Derive' or 'DrvWithVersion'"))
  where
    refuseVersion version
      | version == dynamicVersion = parserFailWith (Refused (NeedsFeature dynamicDerivationsFeature (Just reason)))
      | otherwise = parserFailWith (FormatFailure ("unknown derivation ATerm format version '" <> snippet version <> "'"))
    reason = maybe "" (\known -> "derivation '" <> known <> "', ") derivationName <> "ATerm format version '" <> snippet dynamicVersion <> "'"

pDerivation :: Maybe Text -> Parser Derivation
pDerivation derivationName = do
  pATermStart derivationName
  outputs <- pOrderedMap (\name -> "output name '" <> name <> "'") pUnquotedText (pOutput derivationName)
  pChar ','
  inputDrvs <- pOrderedMap (\sp -> "input derivation '" <> printed sp <> "'") pInputDrvPath pInputDrvOutputs
  pChar ','
  inputSrcs <- pOrderedSet (\sp -> "store path '" <> printed sp <> "'") pStorePath
  pChar ','
  platformStr <- pUnquotedText
  pChar ','
  builder <- pQuotedString
  pChar ','
  args <- pList pQuotedString
  pChar ','
  envPairs <- pOrderedMap (\key -> "environment variable '" <> key <> "'") pQuotedText (const pQuotedString)
  let env = Map.fromList envPairs
  for_ (Map.lookup structuredAttrsKey env) $ \encoded ->
    either (parserFailWith . Refused . Stated) (const (pure ())) (readStructuredAttrs encoded)
  pChar ')'
  pure
    Derivation
      { drvOutputs = map snd outputs,
        drvInputDrvs = Map.fromList inputDrvs,
        drvInputSrcs = inputSrcs,
        drvPlatform = textToPlatform platformStr,
        drvBuilder = builder,
        drvArgs = args,
        drvEnv = env
      }
  where
    printed = SP.storePathToText SP.defaultStoreDir
