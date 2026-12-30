{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | What a command's target is: reading the one the command line names,
-- evaluating it, and what its value holds for a command to build, show or
-- install.
module Command.Target
  ( -- * Reading a target
    ReadTarget (..),
    readTarget,
    targetName,

    -- * A target in the store
    StoredTarget (..),
    storedTargetNamed,
    storePathLedTo,

    -- * Evaluating a target
    attributeAt,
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
    Buildable (..),
    evalBuildable,
    builtOutput,
    namedOutputPath,
  )
where

import Command.Session (argumentText, commandLineBytes, evalOrExit, failError, failWith, pureEvalFor, sessionObjects, withSource)
import Control.Exception (IOException, try)
import Control.Monad (when, (>=>))
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Cli.Args (CliOpts, Source (..), Target (..))
import Nix.Config (NixConfig)
import Nix.Derivation (Derivation (..), DerivationOutput (..))
import Nix.Eval (MonadEval (..), NixValue (..), Thunk (..), attrSetElems, attrSetLookup, derivationAt, evalParsed, force, typeName)
import Nix.Eval.AttrPath (selectAttrPath)
import Nix.Eval.AutoCall (AutoArgs, autoCallFunction)
import Nix.Eval.CRegion (Regions (..))
import Nix.Eval.DerivedPath (DerivedTarget (..), singleDerivedTarget)
import Nix.Eval.GetDrvs (PackageInfo, getDerivations, packageAttrs, queryDrvPath, queryOutputName, requireDrvPath)
import Nix.Eval.IO (EvalIO, EvalState, SessionStore (..), evalBaseEnv)
import Nix.Eval.Types (clistThunks)
import Nix.HostPath (absolutePath, hostPathFromBytes)
import Nix.Push (isDerivationPath)
import Nix.Store.Ops (Derivers (..), EvalObjects, StoreOps)
import Nix.Store.Path (StoreDir, StorePath, defaultStoreDir, parseStorePathPrefix, storePathToFilePath, storePathToText)
import qualified System.Directory.OsPath as OsDir
import System.FilePath (dropTrailingPathSeparator)
import qualified System.OsPath as OP

-- ---------------------------------------------------------------------------
-- Reading a target
-- ---------------------------------------------------------------------------

-- | A target that has been read.
data ReadTarget = ReadTarget
  { -- | What is evaluated.
    rtSource :: !Source,
    -- | The attribute path that is selected in it, if one is.
    rtAttrPath :: !(Maybe T.Text),
    -- | The path that is the whole of the target, when it is one: it may be a
    -- store path, or a link to one, for a command that takes one as it is.
    -- The file that @--file@ names is none, since it is to be evaluated.
    rtPath :: !(Maybe FilePath)
  }

-- | Read a command's target.  An attribute path is read as text
-- ('argumentText'), as an attribute name is text here.  What @--file@ names
-- is refused where evaluation is pure ('pureEvalFor'), whether the flag or
-- the configuration says so, as upstream refuses it.
readTarget :: NixConfig -> CliOpts -> Target -> IO ReadTarget
readTarget config opts = \case
  FromSource source attrPath -> (\selected -> ReadTarget source selected (wholePath source selected)) <$> traverse attributePath attrPath
  FromFile source attrPath
    | pureEvalFor opts config -> failError "'--file' is not compatible with '--pure-eval'"
    | otherwise -> (\selected -> ReadTarget source selected Nothing) <$> traverse attributePath attrPath
  where
    attributePath = argumentText "the attribute path"
    wholePath source attrPath = case (source, attrPath) of
      (TargetFile path, Nothing) -> Just path
      _ -> Nothing

-- | What messages call a target: its attribute path, and nothing for the
-- whole of its source.
targetName :: ReadTarget -> T.Text
targetName = fromMaybe "" . rtAttrPath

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
  traverse (spellingLedTo storeDir) (rtPath target) >>= \case
    Just (Just (sp, spelled))
      | dropTrailingPathSeparator spelled == storePathToFilePath storeDir sp -> pure (StoredPath sp)
    _ -> pure NotInStore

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

-- | Evaluate a target command's target, select the attribute path, when
-- one is given, and run an action in the session with the state the
-- evaluation recorded and the derivations the selected value holds
-- ('getDerivations'): the value itself when it is one, and otherwise
-- those of the set or the list it is, found as @nix-build@ finds them.  A
-- function is called with the command line's arguments before each
-- component of the path is selected from it, and where the search calls
-- one ('getDerivations').  The action reads what the command needs out of
-- them, as the session's end frees them.  A failure is reported and exits.
evalTargetDerivations :: NixConfig -> CliOpts -> StoreDir -> SessionStore -> FilePath -> ReadTarget -> (EvalState -> [PackageInfo] -> IO a) -> IO a
evalTargetDerivations = evalTargetFound (const getDerivations)

-- | What a target evaluates to that a command reading it as upstream's
-- installables do takes ('evalTargetInstallable').
data Installed
  = -- | A path or a string of one store path or output ('singleDerivedTarget').
    InstalledPath !DerivedTarget
  | -- | The derivations the value holds ('getDerivations').
    InstalledPackages ![PackageInfo]

-- | 'evalTargetDerivations' for the commands that read a target as
-- upstream's installables do: a value that is a path or a string names a
-- store path or an output as it is ('singleDerivedTarget'), and any other
-- is searched for derivations.
evalTargetInstallable :: NixConfig -> CliOpts -> StoreDir -> SessionStore -> FilePath -> ReadTarget -> (EvalState -> Installed -> IO a) -> IO a
evalTargetInstallable = evalTargetFound installable
  where
    installable attrPath autoArgs value = singleDerivedTarget ("while evaluating the attribute '" <> fromMaybe "" attrPath <> "'") value >>= maybe (InstalledPackages <$> getDerivations autoArgs value) (pure . InstalledPath)

-- | The evaluation 'evalTargetDerivations' and 'evalTargetInstallable'
-- share: the target evaluated, the attribute path selected, and what the
-- given function finds in the selected value, which the selection does not
-- call when the path ends, as upstream's does not: the search calls it
-- where it needs to.
evalTargetFound :: (Maybe T.Text -> AutoArgs -> NixValue -> EvalIO r) -> NixConfig -> CliOpts -> StoreDir -> SessionStore -> FilePath -> ReadTarget -> (EvalState -> r -> IO a) -> IO a
evalTargetFound findIn config opts storeDir store dataDir target action =
  withSource config opts storeDir store dataDir RegionsCollect (rtSource target) $ \st autoArgs parsed ->
    evalOrExit st (evalParsed (pure (evalBaseEnv st)) parsed >>= attributeAt target autoArgs >>= findIn (rtAttrPath target) autoArgs) >>= action st

-- | What is at a target's attribute path in the value of its source, the
-- value itself with no path.  Each value on the way is called with the
-- command line's arguments, and the one that is found is not.
attributeAt :: ReadTarget -> AutoArgs -> NixValue -> EvalIO NixValue
attributeAt target autoArgs value =
  maybe (pure value) (\path -> selectAttrPath (autoCallFunction autoArgs) path value >>= either throwEvalError pure) (rtAttrPath target)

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

-- | What an installable names, as upstream's @toDerivedPaths@ gives it:
-- each output a derivation found installs ('packageOutputs'), which
-- evaluates its @drvPath@, and the store path or output a path or a string
-- names.  The target is given by its name ('targetName').
installedTargets :: EvalState -> T.Text -> Installed -> IO [DerivedTarget]
installedTargets st name = \case
  InstalledPackages packages -> builtTargets <$> packageOutputs st name packages
  InstalledPath derived -> pure [derived]
  where
    builtTargets grouped = [BuiltTarget drvSP output | (drvSP, outputs) <- Map.toAscList grouped, output <- Set.toAscList outputs]

-- | The @.drv@ path each target stands for, those of one derivation
-- counted once, in path order, as upstream's @toDerivations@ reads them:
-- an output stands for its derivation, and a store path for the one
-- 'derivationOfPath' finds, which asks the store.  The target is given by
-- its name ('targetName').
targetDrvPaths :: DeriverUse -> T.Text -> [DerivedTarget] -> IO (Set.Set StorePath)
targetDrvPaths deriverUse name = fmap Set.fromList . traverse drvPathOf
  where
    drvPathOf = \case
      BuiltTarget drvSP _ -> pure drvSP
      OpaqueTarget path -> derivationOfPath deriverUse name path

-- | The outputs each derivation found installs, grouped by its @.drv@
-- path, those of a derivation found more than once together, as upstream's
-- installables group them.  A derivation with no @drvPath@ is refused.  The
-- target is given by its name ('targetName').
packageOutputs :: EvalState -> T.Text -> [PackageInfo] -> IO (Map.Map StorePath (Set.Set T.Text))
packageOutputs st name packages = evalOrExit st (Map.fromListWith Set.union <$> traverse outputsOf packages)
  where
    outputsOf package = do
      drvSP <- queryDrvPath package >>= maybe (throwEvalError ("'" <> name <> "' is not a derivation")) pure
      (,) drvSP <$> installedOutputs (VAttrs (packageAttrs package))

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
  InstalledPackages packages -> (,) Set.empty <$> (packageOutputs st name packages >>= recipes)
  where
    recipes grouped = traverse (\(drvSP, outputs) -> (drvSP,,outputs) <$> evalOrExit st (derivationAt drvSP)) (Map.toAscList grouped)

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
evalBuildable config opts storeDir ops dataDir target =
  evalTargetDerivations config opts storeDir (ReadWriteSession ops) dataDir target $ \st packages -> do
    wanted <- evalOrExit st (traverse builtOutput packages)
    -- Resolved before the build, as nix-build resolves the outputs it
    -- realizes before building anything.
    outputPaths <- traverse (\(drvSP, outputName) -> evalOrExit st (derivationAt drvSP) >>= (`namedOutputPath` outputName)) wanted
    Buildable wanted outputPaths <$> sessionObjects st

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
