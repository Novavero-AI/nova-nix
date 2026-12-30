{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | What a command's target is: reading the one the command line names,
-- evaluating it, and what its value holds for a command to build, show or
-- install.
module Command.Target
  ( -- * Reading a target
    ReadTarget (..),
    SourceTarget (..),
    readTarget,
    targetName,
    targetDirectory,
    settleTarget,

    -- * A target in the store
    StoredTarget (..),
    storedTargetNamed,
    targetPath,
    storePathLedTo,

    -- * Evaluating a target
    attributeAt,
    FlakeOutput (..),
    withFlakeOutput,
    HeldDerivation (..),
    evalTargetDerivations,
    evalTargetInstallable,

    -- * The derivations a target stands for
    DeriverUse (..),
    installableDrvPaths,
    installedTargets,
    targetDrvPaths,
    singleDerivation,
    derivationOfPath,

    -- * What a target names to build
    installedBuilds,
    Origin (..),
    installedOrigin,
    Buildable (..),
    evalBuildable,
    namedOutputPath,
  )
where

import Command.NamedFlake (NamedFlake (..), openNamedFlake, readNamedFlake, registriesFor, settleFlake)
import Command.Session (CommandStore, argumentText, commandLineBytes, evalOrExit, failError, failWith, pureEvalFor, sessionObjects, withCliSession, withSource)
import Control.Exception (IOException, try)
import Control.Monad (when, (>=>))
import Data.Containers.ListUtils (nubOrd)
import Data.Int (Int32)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Cli.Args (Attribute (..), CliOpts, Source (..), Target (..))
import Nix.Config (NixConfig)
import Nix.Daemon.Protocol (OutputsSpec)
import Nix.Derivation (Derivation (..), DerivationOutput (..))
import Nix.Eval (MonadEval (..), NixValue (..), Thunk (..), attrSetElems, attrSetLookup, currentSystemStr, derivationAt, evalParsed, force, inputStep, typeName)
import Nix.Eval.AttrPath (selectAttrPath)
import Nix.Eval.AutoCall (AutoArgs, autoCallFunction)
import Nix.Eval.CRegion (Regions (..))
import Nix.Eval.DerivedPath (DerivedTarget (..), singleDerivedTarget)
import Nix.Eval.GetDrvs (PackageInfo, getDerivations, packageAttrs, queryDrvPath, queryOutputName, requireDrvPath)
import Nix.Eval.IO (EvalIO, EvalState, SessionStore (..), evalBaseEnv)
import Nix.Eval.Types (clistThunks)
import Nix.Flake.Attribute (Wanted, attributeCandidates, findAttribute, splitOutputs)
import Nix.Flake.Callable (CallableFlake (..), FlakeStanding (..), LockTerms (..), callableValue, lockedFlake)
import Nix.Flake.Directory (FlakeSearch (..))
import Nix.Flake.Installable (Installable (..), Package (..), flakeInstallable, lookUpOutput, spelledAttributePath, wantedOutputs)
import Nix.Flake.Lock (LockFile, lockFileDiff)
import Nix.Flake.Lock.Walk (LockRequest (..), UnlockedInputs (..), UpdatedInputs (..))
import Nix.Flake.Open (OpenFlake (..), flakeLock, lockedReference)
import Nix.Flake.Ref (flakeRefToString)
import Nix.Flake.Registry (RegistryUse (..))
import Nix.HostPath (absolutePath, hostPathFromBytes)
import Nix.Profile.Manifest (FlakeSource (..))
import Nix.Push (isDerivationPath)
import Nix.Store.Ops (Derivers (..), EvalObjects, StoreOps)
import Nix.Store.Path (StoreDir, StorePath, defaultStoreDir, parseStorePathPrefix, storePathToFilePath, storePathToText)
import Nix.Substituter (OpeningScope)
import System.Directory (getCurrentDirectory)
import qualified System.Directory.OsPath as OsDir
import System.FilePath (dropTrailingPathSeparator)
import qualified System.OsPath as OP

-- ---------------------------------------------------------------------------
-- Reading a target
-- ---------------------------------------------------------------------------

-- | A target whose arguments have been read.
data ReadTarget
  = ReadSource !SourceTarget
  | ReadFlake !FlakeTarget

-- | A source to evaluate, or what is at an attribute path in it.
data SourceTarget = SourceTarget
  { -- | What is evaluated.
    stSource :: !Source,
    -- | The attribute path that is selected in it, if one is.
    stAttrPath :: !(Maybe T.Text),
    -- | The outputs that were asked for, of each derivation found there.
    stOutputs :: !(Maybe OutputsSpec),
    -- | The path that is the whole of the target, when it is one: it may be a
    -- store path, or a link to one, for a command that takes one as it is.
    -- The file that @--file@ names is none, since it is to be evaluated.
    stPath :: !(Maybe FilePath)
  }

-- | An output of a flake, as the command line names one.
data FlakeTarget = FlakeTarget
  { ftFlake :: !NamedFlake,
    -- | What messages call the target.
    ftName :: !T.Text,
    -- | The attribute paths it may be at, in the order they are looked for.
    ftCandidates :: !(NonEmpty T.Text),
    -- | The outputs that were asked for.
    ftOutputs :: !(Maybe OutputsSpec)
  }

-- | Read a command's target, given what the command wants of a flake.  An
-- attribute path is read as text ('argumentText'), as an attribute name is
-- text here.  What @--file@ names is refused where evaluation is pure
-- ('pureEvalFor'), whether the flag or the configuration says so, as upstream
-- refuses it.
readTarget :: NixConfig -> CliOpts -> Wanted -> Target -> IO ReadTarget
readTarget config opts wanted = \case
  FromSource source attribute -> ReadSource <$> selected source (wholePath source attribute) attribute
  FromFile source attribute
    | pureEvalFor opts config -> failError "'--file' is not compatible with '--pure-eval'"
    | otherwise -> ReadSource <$> selected source Nothing attribute
  FromFlake given -> ReadFlake <$> readFlakeTarget config wanted given
  where
    selected source path attribute = (\(attrPath, outputs) -> SourceTarget source attrPath outputs path) <$> maybe (pure (Nothing, Nothing)) readAttribute attribute
    wholePath source attribute = case (source, attribute) of
      (TargetFile path, Nothing) -> Just path
      _ -> Nothing

-- | Read an attribute path, none for the whole value, and the outputs that
-- are asked for after it.
readAttribute :: Attribute -> IO (Maybe T.Text, Maybe OutputsSpec)
readAttribute = \case
  AttributeFlag path -> (,Nothing) . Just <$> argumentText what path
  AttributeArgument argument -> do
    (spelled, outputs) <- commandLineBytes what argument >>= either failError pure . splitOutputs
    path <- either (const (failError (what <> " is not valid UTF-8"))) pure (TE.decodeUtf8' spelled)
    pure (if path == "." then Nothing else Just path, outputs)
  where
    what = "the attribute path"

-- | Read an argument that names an output of a flake: the outputs after its
-- @^@, then its reference, then the attribute after its @#@.
readFlakeTarget :: NixConfig -> Wanted -> String -> IO FlakeTarget
readFlakeTarget config wanted given = do
  (spelled, outputs) <- commandLineBytes "the flake reference" given >>= either failError pure . splitOutputs
  (flake, fragment) <- readNamedFlake config SearchUp spelled
  attribute <- either (const (failError "the attribute after the '#' is not valid UTF-8")) pure (TE.decodeUtf8' fragment)
  let candidates = attributeCandidates wanted currentSystemStr attribute
  pure (FlakeTarget flake (nfShown flake <> "#" <> if T.null attribute then NE.head candidates else attribute) candidates outputs)

-- | What messages call a target: a source's attribute path, and nothing for
-- the whole of it, and a flake's reference and attribute.
targetName :: ReadTarget -> T.Text
targetName = \case
  ReadSource target -> fromMaybe "" (stAttrPath target)
  ReadFlake target -> ftName target

-- | The directory on this machine that a flake target's tree is read from,
-- when it is one.
targetDirectory :: ReadTarget -> Maybe T.Text
targetDirectory = \case
  ReadSource _ -> Nothing
  ReadFlake target -> nfDirectory (ftFlake target)

-- | The configuration and the store a command goes on with, and its target,
-- once a flake that the target is of has been read ('settleFlake').
settleTarget :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> ReadTarget -> IO (NixConfig, CommandStore, ReadTarget)
settleTarget config opts store openings dataDir = \case
  source@(ReadSource _) -> pure (config, store, source)
  ReadFlake target -> do
    (settled, told, flake) <- settleFlake config opts store openings dataDir (ftFlake target)
    pure (settled, told, ReadFlake target {ftFlake = flake})

-- ---------------------------------------------------------------------------
-- A target in the store
-- ---------------------------------------------------------------------------

-- | What a target names in the store.
data StoredTarget
  = -- | Nothing in it: a file or directory of Nix to evaluate.
    NotInStore
  | -- | A store path, which a derivation's is a recipe to read and not a
    -- file to evaluate, and any other stands for the derivation that made
    -- it.
    StoredPath !StorePath

-- | What a target is in the store when it is a store path itself, or a
-- link to one ('spellingLedTo'): a path inside a store path is a file to
-- evaluate, as any other.
storedTargetNamed :: StoreDir -> ReadTarget -> IO StoredTarget
storedTargetNamed storeDir target =
  traverse (spellingLedTo storeDir) (targetPath target) >>= \case
    Just (Just (sp, spelled))
      | dropTrailingPathSeparator spelled == storePathToFilePath storeDir sp -> pure (StoredPath sp)
    _ -> pure NotInStore

-- | The path that is the whole of a target ('stPath').
targetPath :: ReadTarget -> Maybe FilePath
targetPath = \case
  ReadSource target -> stPath target
  ReadFlake _ -> Nothing

-- | How many links 'storePathLedTo' follows before it gives up, as
-- upstream's @followLinksToStore@ does (store-api.cc, from 2.34.9).
maxLinkFollows :: Int
maxLinkFollows = 1024

-- | The store path a path argument is in, made absolute against the
-- working directory without reading a link and then followed through
-- links until it is in the store, by the store's own spelling; 'Nothing'
-- when it reaches something in no store.
storePathLedTo :: StoreDir -> FilePath -> IO (Maybe StorePath)
storePathLedTo storeDir raw = fmap fst <$> spellingLedTo storeDir raw

-- | 'storePathLedTo' with the spelling that is in the store, which
-- continues past the store path when the argument is inside one.
spellingLedTo :: StoreDir -> FilePath -> IO (Maybe (StorePath, FilePath))
spellingLedTo storeDir raw = do
  bytes <- commandLineBytes "PATH" raw
  start <- maybe (failError "PATH is not valid UTF-8, so it names no Windows path") pure (hostPathFromBytes bytes)
  cwd <- OsDir.getCurrentDirectory
  follow maxLinkFollows (absolutePath cwd start)
  where
    follow remaining path = do
      spelled <- OP.decodeFS path
      case parseStorePathPrefix storeDir (T.pack spelled) of
        Just sp -> pure (Just (sp, spelled))
        Nothing -> do
          probed <- try (OsDir.pathIsSymbolicLink path)
          case probed of
            Right True
              | remaining <= 0 -> failError ("too many symbolic links encountered while resolving '" <> T.pack raw <> "'")
              | otherwise -> OsDir.getSymbolicLinkTarget path >>= follow (remaining - 1) . absolutePath (OP.takeDirectory path)
            Right False -> pure Nothing
            Left (_ :: IOException) -> pure Nothing

-- ---------------------------------------------------------------------------
-- Evaluating a target
-- ---------------------------------------------------------------------------

-- | An output of a flake that was found.
data FlakeOutput = FlakeOutput
  { foFlake :: !CallableFlake,
    -- | The attribute path it is at, from the flake's outputs.
    foPath :: ![T.Text],
    foValue :: !Thunk
  }

-- | Run an action in the evaluation session of one command, with the output
-- a flake target names.  The session's base is the working directory, and no
-- source is read in it.  A failure is reported and exits.
withFlakeOutput :: NixConfig -> CliOpts -> StoreDir -> SessionStore -> FilePath -> Regions -> FlakeTarget -> (EvalState -> FlakeOutput -> IO a) -> IO a
withFlakeOutput config opts storeDir store dataDir regions target action = do
  cwd <- getCurrentDirectory
  withCliSession opts config storeDir store dataDir cwd regions $ \st ->
    evalOrExit st (flakeOutput target) >>= action st

-- | The output a flake target names: the flake is called with what its lock
-- file locks, and the first of the target's attribute paths that its outputs
-- have is the one.
flakeOutput :: FlakeTarget -> EvalIO FlakeOutput
flakeOutput target = do
  registries <- registriesFor FlagsAndGlobal <$> evalPolicy
  callable <- openNamedFlake (ftFlake target) >>= lockedFlake (LockTerms registries (LockRequest Map.empty (TheseInputs Set.empty) LockUnlocked) flakeLock (refuseChangedLock shown)) shown
  outputs <- callableValue callable >>= outputsOf
  (path, value) <- findAttribute (lookUpOutput outputs) shown (ftCandidates target) >>= either throwEvalError pure
  pure (FlakeOutput callable path value)
  where
    shown = nfShown (ftFlake target)
    outputsOf = \case
      VAttrs whole -> attrSetLookup "outputs" whole >>= maybe noOutputs pure
      _ -> noOutputs
    noOutputs = throwEvalError ("flake '" <> shown <> "' has no outputs")

-- | Refuse a flake, given as messages call it, whose lock file does not lock
-- what its @flake.nix@ says of its inputs, naming what would change and the
-- command that writes it.
refuseChangedLock :: T.Text -> LockFile -> LockFile -> EvalIO FlakeStanding
refuseChangedLock shown held lock
  | lock == held = pure AsFetched
  | otherwise = do
      changes <- inputStep (\ctx -> lockFileDiff ctx held lock)
      throwEvalError ("the lock file of flake '" <> shown <> "' has to change, which 'nova-nix flake lock' does:\n" <> T.stripEnd changes)

-- | A derivation that a target holds.  What it tells is read when it is
-- asked for, so that one that does not evaluate fails only then.
data HeldDerivation = HeldDerivation
  { -- | Its @.drv@ path.
    hdPath :: !(EvalIO StorePath),
    -- | That path and the output it stands for.
    hdOutput :: !(EvalIO (StorePath, T.Text))
  }

-- | Evaluate a target command's target, and run an action in the session
-- with the state the evaluation recorded and the derivations the target
-- holds.  In a source they are those that the value at the attribute path
-- holds ('getDerivations'): the value itself when it is one, and otherwise
-- those of the set or the list it is, found as @nix-build@ finds them.  A
-- function is called with the command line's arguments before each
-- component of the path is selected from it, and where the search calls
-- one ('getDerivations').  An output of a flake is one derivation, and is
-- not searched.  The action reads what the command needs out of them, as the
-- session's end frees them.  A failure is reported and exits.
evalTargetDerivations :: NixConfig -> CliOpts -> StoreDir -> SessionStore -> FilePath -> ReadTarget -> (EvalState -> [HeldDerivation] -> IO a) -> IO a
evalTargetDerivations config opts storeDir store dataDir target action = case target of
  ReadSource source -> evalSourceFound (\autoArgs -> fmap (map heldPackage) . getDerivations autoArgs) config opts storeDir store dataDir source action
  ReadFlake flake -> withFlakeOutput config opts storeDir store dataDir RegionsCollect flake $ \st output ->
    evalOrExit st (outputInstallable flake output) >>= \case
      NamedPath (OpaqueTarget path) -> do
        drvSP <- derivationOfPath NoDeriver (ftName flake) path
        action st [heldOutput (drvSP, unnamedOutput)]
      NamedPath (BuiltTarget drvSP name) -> action st [heldOutput (drvSP, name)]
      NamedPackage package -> action st [heldOutput (pkDerivation package, unnamedOutput)]
  where
    heldPackage package = HeldDerivation (requireDrvPath package) (builtOutput package)
    heldOutput found = HeldDerivation (pure (fst found)) (pure found)
    -- The output a derivation stands for where none is said.
    unnamedOutput = "out"

-- | What a target evaluates to that a command reading it as upstream's
-- installables do takes ('evalTargetInstallable').
data Installed
  = -- | A path or a string of one store path or output ('singleDerivedTarget').
    InstalledPath !DerivedTarget
  | -- | The derivations a source's value holds ('getDerivations'), and the
    -- outputs that were asked for of each.
    InstalledPackages !(Maybe OutputsSpec) ![PackageInfo]
  | -- | The derivation an output of a flake is.
    InstalledPackage !Package !FlakeTarget !FlakeOutput

-- | 'evalTargetDerivations' for the commands that read a target as
-- upstream's installables do: a value that is a path or a string names a
-- store path or an output as it is ('singleDerivedTarget'), and any other
-- is searched for derivations in a source, and in a flake is a derivation.
evalTargetInstallable :: NixConfig -> CliOpts -> StoreDir -> SessionStore -> FilePath -> ReadTarget -> (EvalState -> Installed -> IO a) -> IO a
evalTargetInstallable config opts storeDir store dataDir target action = case target of
  ReadSource source -> evalSourceFound (installable source) config opts storeDir store dataDir source action
  ReadFlake flake -> withFlakeOutput config opts storeDir store dataDir RegionsCollect flake $ \st output ->
    evalOrExit st (installed flake output <$> outputInstallable flake output) >>= action st
  where
    installed flake output = \case
      NamedPath path -> InstalledPath path
      NamedPackage package -> InstalledPackage package flake output
    installable source autoArgs value =
      singleDerivedTarget ("while evaluating the attribute '" <> fromMaybe "" (stAttrPath source) <> "'") value
        >>= maybe (InstalledPackages (stOutputs source) <$> getDerivations autoArgs value) (pure . InstalledPath)

-- | What an output of a flake is to a command that builds, installs or shows
-- it.
outputInstallable :: FlakeTarget -> FlakeOutput -> EvalIO Installable
outputInstallable target output = flakeInstallable (ftOutputs target) (foPath output) (foValue output)

-- | The evaluation of a source that 'evalTargetDerivations' and
-- 'evalTargetInstallable' share: the source evaluated, the attribute path
-- selected, and what the given function finds in the selected value, which
-- the selection does not call when the path ends, as upstream's does not:
-- the search calls it where it needs to.
evalSourceFound :: (AutoArgs -> NixValue -> EvalIO r) -> NixConfig -> CliOpts -> StoreDir -> SessionStore -> FilePath -> SourceTarget -> (EvalState -> r -> IO a) -> IO a
evalSourceFound findIn config opts storeDir store dataDir target action =
  withSource config opts storeDir store dataDir RegionsCollect (stSource target) $ \st autoArgs parsed ->
    evalOrExit st (evalParsed (pure (evalBaseEnv st)) parsed >>= attributeAt target autoArgs >>= findIn autoArgs) >>= action st

-- | What is at a target's attribute path in the value of its source, the
-- value itself with no path.  Each value on the way is called with the
-- command line's arguments, and the one that is found is not.
attributeAt :: SourceTarget -> AutoArgs -> NixValue -> EvalIO NixValue
attributeAt target autoArgs value =
  maybe (pure value) (\path -> selectAttrPath (autoCallFunction autoArgs) path value >>= either throwEvalError pure) (stAttrPath target)

-- ---------------------------------------------------------------------------
-- The derivations a target stands for
-- ---------------------------------------------------------------------------

-- | The @.drv@ paths of the derivations found, as upstream's installables
-- give them: each derivation's @drvPath@, which a derivation with none is
-- refused for, after the outputs it installs are chosen, and the paths of
-- derivations found more than once counted once, in path order.  An
-- output of a derivation stands for its derivation, and a store path that
-- is not a derivation's is read as 'derivationOfPath' says.  The target is
-- given by its name ('targetName').  The two steps are 'installedTargets',
-- which evaluates, and 'targetDrvPaths', which asks the store.
installableDrvPaths :: EvalState -> DeriverUse -> T.Text -> Installed -> IO (Set.Set StorePath)
installableDrvPaths st deriverUse name installed = installedTargets st name installed >>= targetDrvPaths deriverUse name

-- | The store paths an installable names: the @.drv@ path of each
-- derivation, whose evaluation chooses the outputs it installs too
-- ('packageOutputs'), and a path or a string's store path, or for an output
-- its derivation's.  The target is given by its name ('targetName').
installedTargets :: EvalState -> T.Text -> Installed -> IO [StorePath]
installedTargets st name = \case
  InstalledPackages Nothing packages -> Map.keys <$> packageOutputs st name Nothing packages
  -- The derivation is wanted whatever outputs were asked for.
  InstalledPackages (Just _) packages -> Set.toAscList . Set.fromList <$> evalOrExit st (traverse (packagePath name) packages)
  InstalledPackage package _ _ -> pure [pkDerivation package]
  InstalledPath (BuiltTarget drvSP _) -> pure [drvSP]
  InstalledPath (OpaqueTarget path) -> pure [path]

-- | The @.drv@ path each store path stands for ('derivationOfPath'), those
-- of one derivation counted once, in path order, as upstream's
-- @toDerivations@ reads them.  It asks the store.  The target is given by
-- its name ('targetName').
targetDrvPaths :: DeriverUse -> T.Text -> [StorePath] -> IO (Set.Set StorePath)
targetDrvPaths deriverUse name = fmap Set.fromList . traverse (derivationOfPath deriverUse name)

-- | The outputs each derivation found installs, grouped by its @.drv@
-- path, those of a derivation found more than once together, as upstream's
-- installables group them.  A derivation with no @drvPath@ is refused.  The
-- target is given by its name ('targetName').
packageOutputs :: EvalState -> T.Text -> Maybe OutputsSpec -> [PackageInfo] -> IO (Map.Map StorePath (Set.Set T.Text))
packageOutputs st name asked packages = evalOrExit st (Map.fromListWith Set.union <$> traverse outputsOf packages)
  where
    outputsOf package = do
      drvSP <- packagePath name package
      (,) drvSP <$> maybe (installedOutputs (VAttrs (packageAttrs package))) (askedOf drvSP) asked
    askedOf drvSP spec = do
      drv <- derivationAt drvSP
      either throwEvalError (pure . Set.fromList . map doName) (wantedOutputs drvSP drv spec)

-- | The @.drv@ path of a derivation found, which one with none is refused
-- for.  The target is given by its name ('targetName').
packagePath :: T.Text -> PackageInfo -> EvalIO StorePath
packagePath name package = queryDrvPath package >>= maybe (throwEvalError ("'" <> name <> "' is not a derivation")) pure

-- | The one derivation a command that works on a single derivation is
-- given, as @nix develop@ requires.  The target is given by its name
-- ('targetName').
singleDerivation :: T.Text -> Set.Set StorePath -> IO StorePath
singleDerivation name drvPaths = case Set.toList drvPaths of
  [drvSP] -> pure drvSP
  found ->
    failWith
      ( "error: '"
          <> name
          <> "' needs to evaluate to a single derivation, but it evaluated to "
          <> T.pack (show (length found))
          <> " derivations"
      )

-- | What a command does with a store path that is not a derivation's.
data DeriverUse
  = -- | Refuse it.
    NoDeriver
  | -- | Take the derivation that made it, given the store's valid
    -- derivers of a path.
    FindDeriver !(StorePath -> IO (Either T.Text Derivers))

-- | The derivation a store path stands for, as upstream's installables
-- read an opaque path: a derivation's own path, else the first valid
-- deriver the store knows of it, in path order, which is refused as having
-- none when there is none ('FindDeriver'), or else refused ('NoDeriver').
-- A store whose records nova-nix does not read cannot say, which is
-- refused as such.  The path is named as the command's target names it.
derivationOfPath :: DeriverUse -> T.Text -> StorePath -> IO StorePath
derivationOfPath deriverUse what path
  | isDerivationPath path = pure path
  | otherwise = case deriverUse of
      NoDeriver -> failWith ("error: argument '" <> what <> "' did not evaluate to a derivation")
      FindDeriver derivers ->
        derivers path >>= either (failWith . ("error: " <>)) pure >>= \case
          Derivers found -> maybe (failWith ("error: '" <> what <> "' does not have a known deriver")) pure (Set.lookupMin found)
          DeriversUnknown -> failWith ("error: '" <> what <> "' is a store path that is not a derivation's, and nova-nix does not read the records of a store that upstream Nix's database also manages, which say which derivation made it; give --store daemon to ask upstream's daemon")

-- ---------------------------------------------------------------------------
-- What a target names to build
-- ---------------------------------------------------------------------------

-- | What an installable names to build: the store paths a path or a
-- string names as they are, and the derivations to build, each with its
-- recipe and the outputs it installs, in the order of their @.drv@ paths.
installedBuilds :: EvalState -> T.Text -> Installed -> IO (Set.Set StorePath, [(StorePath, Derivation, Set.Set T.Text)])
installedBuilds st name = \case
  InstalledPath (OpaqueTarget path) -> pure (Set.singleton path, [])
  InstalledPath (BuiltTarget drvSP output) -> (,) Set.empty <$> recipes (Map.singleton drvSP (Set.singleton output))
  InstalledPackages asked packages -> (,) Set.empty <$> (packageOutputs st name asked packages >>= recipes)
  InstalledPackage package _ _ -> do
    (drv, outputs) <- wantedOf st package
    pure (Set.empty, [(pkDerivation package, drv, Set.fromList (map doName outputs))])
  where
    recipes grouped = traverse (\(drvSP, outputs) -> (drvSP,,outputs) <$> evalOrExit st (derivationAt drvSP)) (Map.toAscList grouped)

-- | Where a package that a flake names is from, as a profile records it, and
-- the priority it asks for.
data Origin = Origin
  { ogSource :: !FlakeSource,
    ogPriority :: !(Maybe Int)
  }

-- | The origin of what an installable names, when it is a flake's package:
-- the reference as it was given, the one that names the tree it was fetched
-- as, its whole attribute path, and the outputs that were asked for.
installedOrigin :: Installed -> EvalIO (Maybe Origin)
installedOrigin = \case
  InstalledPackage package target output -> do
    locked <- traverse (\ref -> TE.decodeUtf8Lenient <$> inputStep (`flakeRefToString` ref)) (lockedReference (ofLocation (cfFlake (foFlake output))))
    let shown = nfShown (ftFlake target)
        source = FlakeSource shown (fromMaybe shown locked) (spelledAttributePath (foPath output)) (ftOutputs target)
    pure (Just (Origin source (narrowed <$> pkPriority package)))
  InstalledPackages _ _ -> pure Nothing
  InstalledPath _ -> pure Nothing
  where
    -- A manifest's priority has 32 bits, and upstream keeps those of a number
    -- that has more.
    narrowed priority = fromIntegral (fromIntegral priority :: Int32)

-- | The recipe of a flake's package, and the outputs that are wanted of it,
-- in the order of their names, the command failing for one it has not.
wantedOf :: EvalState -> Package -> IO (Derivation, [DerivationOutput])
wantedOf st package = do
  drv <- evalOrExit st (derivationAt (pkDerivation package))
  (,) drv <$> either failError pure (wantedOutputs (pkDerivation package) drv (pkOutputs package))

-- | The outputs a derivation found as an installable stands for, chosen as
-- upstream chooses them: the output @outputName@ names when
-- @outputSpecified@ is true; else those @meta.outputsToInstall@ names, when
-- 'checkMeta' accepts it; else every output @outputs@ lists, or @out@ when
-- there is no @outputs@; and @out@ when that chooses none.  @profile add@
-- installs them; @derivation show@ and @develop@ make the choice for the
-- derivation they use, which refuses a derivation whose choice fails.
installedOutputs :: NixValue -> EvalIO (Set.Set T.Text)
installedOutputs val = case val of
  VAttrs attrs -> do
    outputs <- attrSetLookup "outputs" attrs >>= maybe (pure (Set.singleton outName)) (force >=> outputNames)
    specified <- attrSetLookup "outputSpecified" attrs >>= maybe (pure False) (force >=> boolean "the 'outputSpecified' attribute of a derivation")
    chosen <-
      if specified
        then do
          selected <- attrSetLookup "outputName" attrs >>= maybe (pure "") (force >=> text "the output name of a derivation")
          if Set.member selected outputs
            then pure (Set.singleton selected)
            else throwEvalError ("derivation does not have output '" <> selected <> "'")
        else toInstall attrs outputs
    pure (if Set.null chosen then Set.singleton outName else chosen)
  _ -> pure (Set.singleton outName)
  where
    outName = "out"
    outputNames value = case value of
      VList items -> clistThunks items >>= fmap Set.fromList . traverse (force . Thunk >=> text "the name of an output of a derivation")
      other -> throwEvalError ("expected a list but found " <> typeName other <> " while evaluating the 'outputs' attribute of a derivation")
    toInstall attrs outputs =
      attrSetLookup "meta" attrs >>= \case
        Nothing -> pure outputs
        Just metaThunk ->
          force metaThunk >>= \case
            VAttrs meta ->
              attrSetLookup "outputsToInstall" meta >>= \case
                Nothing -> pure outputs
                Just listed -> do
                  value <- force listed
                  usable <- checkMeta value
                  if not usable then pure outputs else namedIn outputs value
            other -> throwEvalError ("expected a set but found " <> typeName other <> " while evaluating the 'meta' attribute of a derivation")
    namedIn outputs value = case value of
      VList items -> clistThunks items >>= fmap Set.fromList . traverse (force . Thunk >=> installed outputs)
      _ -> badOutputsToInstall
    installed outputs value = case value of
      VStr bytes _
        | Right name <- TE.decodeUtf8' bytes, Set.member name outputs -> pure name
      _ -> badOutputsToInstall
    badOutputsToInstall = throwEvalError "this derivation has bad 'meta.outputsToInstall'"
    boolean what value = case value of
      VBool b -> pure b
      other -> throwEvalError ("expected a Boolean but found " <> typeName other <> " while evaluating " <> what)
    text what value = case value of
      VStr bytes _ | Right decoded <- TE.decodeUtf8' bytes -> pure decoded
      other -> throwEvalError ("expected a string but found " <> typeName other <> " while evaluating " <> what)

-- | Whether a @meta@ value is one upstream reads (@checkMeta@ in
-- get-drvs.cc): an int, a Boolean, a string or a float, or a list of such
-- values, or a set of them that is not a derivation, which has an @outPath@.
checkMeta :: NixValue -> EvalIO Bool
checkMeta value = case value of
  VList items -> clistThunks items >>= allChecked . map Thunk
  VAttrs attrs ->
    attrSetLookup "outPath" attrs >>= \case
      Just _ -> pure False
      Nothing -> attrSetElems attrs >>= allChecked
  VInt _ -> pure True
  VBool _ -> pure True
  VStr _ _ -> pure True
  VFloat _ -> pure True
  _ -> pure False
  where
    allChecked thunks = case thunks of
      [] -> pure True
      thunk : rest -> force thunk >>= checkMeta >>= \ok -> if ok then allChecked rest else pure False

-- | What a target holds for a command to build.
data Buildable = Buildable
  { -- | Each derivation with the output it stands for, in the order found.
    buildableOutputs :: ![(StorePath, T.Text)],
    -- | The path of each of those outputs.
    buildablePaths :: ![StorePath],
    -- | A store path that is asked for as it is, which an output of a flake
    -- may be.
    buildableStored :: !(Maybe StorePath),
    -- | What the evaluation made, which a build reads.
    buildableObjects :: !EvalObjects
  }

-- | Evaluate a target to what it holds to build.
--
-- The session ends here, before a build starts, freeing the evaluation's
-- memory: the build needs only what is read out of it.  The full @.drv@
-- closure (root + every transitive input) recorded during evaluation is
-- written to the store before building, and the root's own recipe is read
-- from the same record, or from the store when the target is a derivation it
-- holds, so what is built is what its path hashes.
evalBuildable :: NixConfig -> CliOpts -> StoreDir -> StoreOps IO -> FilePath -> ReadTarget -> IO Buildable
evalBuildable config opts storeDir ops dataDir target = case target of
  ReadSource source -> evalTargetDerivations config opts storeDir session dataDir target $ \st held -> case stOutputs source of
    Nothing -> evalOrExit st (traverse hdOutput held) >>= outputsNamed st
    Just asked -> evalOrExit st (traverse hdPath held) >>= packagesNamed st . map (\drvSP -> Package drvSP asked Nothing) . nubOrd
  ReadFlake flake -> withFlakeOutput config opts storeDir session dataDir RegionsCollect flake $ \st output ->
    evalOrExit st (outputInstallable flake output) >>= \case
      NamedPackage package -> packagesNamed st [package]
      NamedPath (BuiltTarget drvSP name) -> outputsNamed st [(drvSP, name)]
      NamedPath (OpaqueTarget path) -> Buildable [] [] (Just path) <$> sessionObjects st
  where
    session = ReadWriteSession ops
    packagesNamed st packages = do
      wanted <- traverse (\package -> (,) (pkDerivation package) . snd <$> wantedOf st package) packages
      Buildable [(drvSP, doName output) | (drvSP, outputs) <- wanted, output <- outputs] [doPath output | (_, outputs) <- wanted, output <- outputs] Nothing <$> sessionObjects st
    outputsNamed st wanted = do
      -- Resolved before the build, as nix-build resolves the outputs it
      -- realizes before building anything.
      outputPaths <- traverse (\(drvSP, outputName) -> evalOrExit st (derivationAt drvSP) >>= (`namedOutputPath` outputName)) wanted
      Buildable wanted outputPaths Nothing <$> sessionObjects st

-- | The derivation a package found is built for and the output it stands
-- for, read as @nix-build@ reads them: the @.drv@ path, then the
-- @outputName@, which a derivation must have.
builtOutput :: (MonadEval m) => PackageInfo -> m (StorePath, T.Text)
builtOutput package = do
  drvSP <- requireDrvPath package
  outputName <- queryOutputName package
  when (T.null outputName) $
    throwEvalError ("derivation '" <> storePathToText defaultStoreDir drvSP <> "' lacks an 'outputName' attribute")
  pure (drvSP, outputName)

-- | The path of a named output.  A @.drv@ lists its outputs by name, so
-- the default output is found here by name, never by position.
namedOutputPath :: Derivation -> T.Text -> IO StorePath
namedOutputPath drv outputName =
  case find ((== outputName) . doName) (drvOutputs drv) of
    Just out -> pure (doPath out)
    Nothing -> failWith ("error: derivation has no output named '" <> outputName <> "'")
