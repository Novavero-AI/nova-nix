{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE CPP #-}

-- | The rule that keeps the build accounts that run builds that are not
-- fixed-output off the network on Windows.  Upstream Nix gives a build that
-- is not fixed-output a private network of its own, and only a fixed-output
-- derivation the host's.  A Windows build runs as a build account, whose
-- network is the machine's, so the install makes the difference with the
-- account: the accounts of the group @nixbld@ run the builds that are not
-- fixed-output, and the filtering platform is told to block the sockets of a
-- token that holds that group, and the accounts of the group @nixfod@,
-- which run the fixed-output builds, are left as every account is.
--
-- == What the rule is
--
-- A provider and a sub-layer of nova-nix's own, both persistent, and in the
-- sub-layer two persistent filters at each of six layers where the engine
-- authorises the use of a socket ('NetworkLayer'): a connection made, a
-- connection or datagram accepted, and a local address bound (which an
-- implicit bind by a connect or a send goes through as well), each for IPv4
-- and for IPv6.  The filters match the account behind a socket by an access
-- check of its token against a security descriptor, which is what the
-- engine offers, and a token that holds the group is matched whatever form
-- the group takes in it: a group a process disabled in a restricted token is
-- still in the token, as a group that can only deny.  So the filters are a
-- pair:
--
-- * The permit ('PermitOthers'), which has the higher weight, matches a
--   descriptor that first denies the group and then allows the principals
--   that may open the socket driver.  A token that holds the group, in any
--   form, fails the check, and any other token that can make a socket
--   passes it and is permitted.  The permit decides only within the rule's
--   sub-layer: a block of any other sub-layer still stands against it.
-- * The block ('BlockGroup') matches a descriptor that allows those
--   principals and then the group, so the token that failed the permit's
--   check passes this one and is blocked.
--
-- Neither descriptor carries a mandatory label: the engine refuses a filter
-- whose condition's descriptor has a system access list, of any level.  The
-- check then treats the descriptor as one of Medium integrity, and the
-- tests that run builds as a slot, whose token is of Low integrity, assert
-- that the block still holds for it.
--
-- A token that could not open the socket driver could not make a socket, so
-- the principals its access list allows are all that a socket's account can
-- be.  An install reads them from the driver ('afdPrincipals') and writes
-- the same list into every descriptor, and replaces a filter whose list
-- differs from what the driver allows now ('staleFilters').  No address or
-- port is named, so the filters block the loopback interface too: the
-- sockets of a build that is not fixed-output cannot reach a server on the
-- machine, or serve one of their own, as upstream's builds can inside their
-- private network.
--
-- The token of an anonymous logon holds Everyone only where the machine's
-- setting @EveryoneIncludesAnonymous@ puts it there.  A token that holds
-- Everyone and not the group is one the permit filters match, so with the
-- setting on a build that impersonates an anonymous logon would not be
-- blocked, and the service refuses a build that is not fixed-output for as
-- long as it is on ('anonymousGap').
--
-- The filters are persistent: the engine keeps them across restarts and
-- applies them whether or not the service runs, so a service that crashes
-- leaves the rule in place.  The provider names the service
-- ('Nix.Daemon.Service.serviceName'): the engine disables the filters of a
-- provider at startup unless the service it names starts automatically, so
-- a survey reports a disabled provider ('FaultDisabled'), and a provider
-- that names another service, or a sub-layer of another weight, provider or
-- persistence, as a fault of the container.  Every object has a fixed key,
-- and the rule is found, checked and removed by those keys alone, so an
-- object another party made is never touched, and a filter under one of the
-- rule's keys that is not what an install adds is not taken for the rule
-- ('FilterChanged').
--
-- == What it does not do
--
-- The rule blocks the sockets of a token that holds the group: they cannot
-- bind, connect, accept or receive.  It does not block what other accounts
-- do for a build, and a service that a build can ask acts as its own
-- account:
--
-- * The DNS Client service answers a build's lookup for any name and any
--   type of record, and carries data out in the names it asks for and in
--   from the answers.
-- * The WebClient service reaches a server for WebDAV, where it runs, and
--   the WinHTTP proxy auto-discovery service fetches a script for a build
--   that asks.  A read over SMB from the loopback address is refused to a
--   build of either pool, which a check asserts; the rule is not what
--   refuses it, and a read from another machine is not tried.
-- * WMI, the Background Intelligent Transfer Service and the Task Scheduler
--   are reached through COM, which Windows' own limits refuse a build in a
--   container; a build in none is shown refused WMI and the Task Scheduler
--   by its Low integrity level, and BITS is not tried, so what BITS could
--   carry for it is not known.
--
-- Nor does the rule separate a build from another: a fixed-output build
-- that runs at the same time as one that is not can carry data for it,
-- through a named pipe or a Unix domain socket, neither of which the
-- filtering platform sees.
--
-- == Who changes it
--
-- The install adds the rule and the uninstall removes it, as steps of
-- "Nix.Daemon.BuildAccounts", each in one transaction of the engine that is
-- all or nothing.  A rule whose provider is disabled keeps nothing off the
-- network, so the install first removes it, in a transaction of its own.  The
-- service only looks ('networkRuleRefusal'): it
-- refuses to run a build that is not fixed-output as a build account unless
-- the rule is in place for the group of the account and current for what
-- the socket driver allows, so a rule that was removed, or changed, or that
-- the engine lost, stops those builds with a message and does not let them
-- reach the network.
--
-- The engine's default security gives an account that is not an
-- administrator no more than the right to open it, and the service reads
-- the filters one by one, so every object the install makes carries an
-- access list that gives the service's account the right to read it and
-- nothing else of its own: administrators and SYSTEM have every right, the
-- service the right to read.  An install checks the list of each object
-- against that, and an object whose list differs is one that was changed.
module Nix.Daemon.NetworkRule
  ( -- * The filters
    NetworkLayer (..),
    allLayers,
    layerName,
    FilterRole (..),
    RuleFilter (..),
    allFilters,
    filterName,
    FilterState (..),
    RuleContainer (..),
    ContainerFault (..),
    RuleSurvey (..),
    emptyRule,
    completeRule,
    RuleParts (..),
    noParts,
    isNoParts,
    allParts,
    RuleAddition (..),

    -- * What an install and an uninstall do
    missingParts,
    presentParts,
    staleFilters,
    ruleAddition,
    isNoAddition,
    ruleRefusals,
    ruleGap,
    anonymousGap,

    -- * On the machine
    afdPrincipals,
    surveyRule,
    addRule,
    removeRule,
    networkRuleRefusal,
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Daemon.Service (serviceName)
import Nix.Store.Access (Sid, sidText)
#if defined(mingw32_HOST_OS)
import Control.Applicative ((<|>))
import Control.Exception (bracket)
import Control.Monad (forM, void, when)
import Data.Bifunctor (first)
import Data.Bits ((.&.))
import Data.Maybe (fromMaybe)
import Data.Word (Word32)
import Foreign.C.String (CString, CWString, peekCString, peekCWString, withCWString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (advancePtr, allocaArray, peekArray, withArray)
import Foreign.Marshal.Utils (maybePeek)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek, peekElemOff)
import Nix.Store.Access (sidFromText)
import Numeric (showHex)
import System.Win32.Types (ErrCode, failWith, getErrorMessage, localFree)
#endif

-- | A layer of the filtering engine where the rule has filters: where the
-- use of a socket is authorised.
data NetworkLayer
  = -- | Connections the account makes, over IPv4.
    ConnectV4
  | -- | Connections the account makes, over IPv6.
    ConnectV6
  | -- | Connections the account is asked to accept, and datagrams it
    -- receives, over IPv4.
    AcceptV4
  | -- | Connections the account is asked to accept, and datagrams it
    -- receives, over IPv6.
    AcceptV6
  | -- | Local addresses assigned to the account's sockets, over IPv4: a
    -- bind, and the bind a connect or a send makes of a socket that has
    -- none.
    BindV4
  | -- | Local addresses assigned to the account's sockets, over IPv6.
    BindV6
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every layer.
allLayers :: [NetworkLayer]
allLayers = [minBound .. maxBound]

-- | What a layer is, in a message.
layerName :: NetworkLayer -> Text
layerName layer = case layer of
  ConnectV4 -> "outgoing IPv4 connections"
  ConnectV6 -> "outgoing IPv6 connections"
  AcceptV4 -> "incoming IPv4 connections"
  AcceptV6 -> "incoming IPv6 connections"
  BindV4 -> "local IPv4 addresses bound"
  BindV6 -> "local IPv6 addresses bound"

-- | Which of the two filters of a layer a filter is.
data FilterRole
  = -- | The filter of the higher weight, which permits every token that does
    -- not hold the group.
    PermitOthers
  | -- | The filter of the lower weight, which blocks the token that was not
    -- permitted.
    BlockGroup
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A filter of the rule: the one of a role at a layer.
data RuleFilter = RuleFilter
  { -- | Where the filter is.
    rfLayer :: !NetworkLayer,
    -- | Which of the two the filter is.
    rfRole :: !FilterRole
  }
  deriving (Eq, Ord, Show)

-- | Every filter of the rule, the permits first.
allFilters :: [RuleFilter]
allFilters = [RuleFilter layer role | role <- [minBound .. maxBound], layer <- allLayers]

-- | What a filter is, in a message.
filterName :: RuleFilter -> Text
filterName (RuleFilter layer role) = "the " <> roleName <> " filter for " <> layerName layer
  where
    roleName = case role of
      PermitOthers -> "permit"
      BlockGroup -> "block"

-- | How the filter under the rule's key for a filter stands.
data FilterState
  = -- | There is none.
    FilterAbsent
  | -- | There is one that is what an install adds for its role.  A permit's
    -- descriptor denies the group with this SID first, and then allows
    -- these principals.  A block's allows these principals and then the
    -- group.
    FilterStands !Sid ![Sid]
  | -- | There is one that is not: another action, layer, sub-layer, weight
    -- or condition, a descriptor that differs in its owner, has a system
    -- access list or differs in its entries, an access list on the object
    -- that differs from the one an install writes, a flag that makes it
    -- other than what it was made as, or one that is disabled though the
    -- provider is not.  Nothing takes it for the rule.
    FilterChanged
  deriving (Eq, Show)

-- | The group a filter that stands names, and the principals it allows
-- besides.
filterNames :: FilterState -> Maybe (Sid, [Sid])
filterNames state = case state of
  FilterStands group principals -> Just (group, principals)
  _ -> Nothing

-- | One of the two objects the filters are in.
data RuleContainer
  = -- | The rule's provider.
    RuleProvider
  | -- | The rule's sub-layer.
    RuleSublayer
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | What can be wrong with a container that is there.
data ContainerFault
  = -- | The engine disabled the provider, which it does at startup for one
    -- whose service does not start automatically.
    FaultDisabled
  | -- | The container is not persistent, so a restart loses it.
    FaultNotPersistent
  | -- | The provider names a service other than nova-nix's.
    FaultService
  | -- | The sub-layer has another weight than the highest, which keeps a hard
    -- permit of another sub-layer from deciding before the rule's block.
    FaultWeight
  | -- | The sub-layer belongs to another provider.
    FaultProvider
  | -- | The access list of the object differs from the one an install
    -- writes.
    FaultSecurity
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | What a fault is, in a message.
faultText :: RuleContainer -> ContainerFault -> Text
faultText container fault = containerName container <> " " <> what
  where
    what = case fault of
      FaultDisabled -> "is disabled, which the filtering platform does at startup to a provider whose service does not start automatically"
      FaultNotPersistent -> "is not persistent"
      FaultService -> "does not name the service " <> serviceName
      FaultWeight -> "does not have the highest weight"
      FaultProvider -> "does not belong to the rule's provider"
      FaultSecurity -> "has an access list other than the one an install writes"

-- | What a container is, in a message.
containerName :: RuleContainer -> Text
containerName container = case container of
  RuleProvider -> "the provider"
  RuleSublayer -> "the sub-layer"

-- | What the engine holds of the rule.
data RuleSurvey = RuleSurvey
  { -- | Whether the rule's provider is there.
    rsProvider :: !Bool,
    -- | Whether the rule's sub-layer is there.
    rsSublayer :: !Bool,
    -- | What is wrong with a container that is there.
    rsFaults :: !(Set (RuleContainer, ContainerFault)),
    -- | How each filter stands; one not named has none.
    rsFilters :: !(Map RuleFilter FilterState)
  }
  deriving (Eq, Show)

-- | An engine that holds nothing of the rule.
emptyRule :: RuleSurvey
emptyRule = RuleSurvey False False Set.empty Map.empty

-- | An engine that holds the rule whole, denying the group with this SID
-- and allowing these principals.
completeRule :: Sid -> [Sid] -> RuleSurvey
completeRule group principals = RuleSurvey True True Set.empty (Map.fromList [(filt, FilterStands group principals) | filt <- allFilters])

-- | Some of the rule's objects, which is what an install makes and an
-- undo or an uninstall removes: the provider, the sub-layer, and these
-- filters.
data RuleParts = RuleParts
  { -- | The provider.
    partProvider :: !Bool,
    -- | The sub-layer.
    partSublayer :: !Bool,
    -- | The filters.
    partFilters :: !(Set RuleFilter)
  }
  deriving (Eq, Show)

-- | No part of the rule.
noParts :: RuleParts
noParts = RuleParts False False Set.empty

-- | Whether there is no part of the rule in the parts.
isNoParts :: RuleParts -> Bool
isNoParts = (== noParts)

-- | Every part of the rule.
allParts :: RuleParts
allParts = RuleParts True True (Set.fromList allFilters)

-- | What an install adds to the engine.
data RuleAddition = RuleAddition
  { -- | The parts the install makes: those the engine has none of, or every
    -- part where the provider is disabled, which it removes first.
    raMissing :: !RuleParts,
    -- | The filters that stand but allow other principals than the socket
    -- driver does now, which the install replaces in the same transaction.
    raStale :: !(Set RuleFilter),
    -- | The principals the filters it makes name, as the socket driver
    -- allows them.
    raPrincipals :: ![Sid]
  }
  deriving (Eq, Show)

-- | How a filter stands in a survey.
filterOf :: RuleFilter -> RuleSurvey -> FilterState
filterOf filt = Map.findWithDefault FilterAbsent filt . rsFilters

-- | What an install has to add: the provider and the sub-layer where they
-- are not there, and each filter that has none under the rule's key.  A
-- filter that is there is left as it is, and one that was changed is refused
-- first ('ruleRefusals').
missingParts :: RuleSurvey -> RuleParts
missingParts survey =
  RuleParts
    (not (rsProvider survey))
    (not (rsSublayer survey))
    (Set.fromList [filt | filt <- allFilters, filterOf filt survey == FilterAbsent])

-- | What an uninstall removes: every part there is under the rule's keys,
-- whatever its state, so that a filter that was changed goes too.
presentParts :: RuleSurvey -> RuleParts
presentParts survey =
  RuleParts
    (rsProvider survey)
    (rsSublayer survey)
    (Set.fromList [filt | filt <- allFilters, filterOf filt survey /= FilterAbsent])

-- | The principals as the lowercase text of their SIDs, so that two lists
-- are the same where they name the same SIDs.
principalKey :: [Sid] -> Set Text
principalKey = Set.fromList . map (T.toLower . sidText)

-- | The filters that stand and allow other principals than these, which
-- are what the socket driver allows now: the list an install wrote
-- has gone stale, so that a token the driver admits since is a token the
-- filters do not know to match.
staleFilters :: [Sid] -> RuleSurvey -> Set RuleFilter
staleFilters fresh survey = Set.fromList [filt | (filt, state) <- Map.toList (rsFilters survey), Just (_, stored) <- [filterNames state], principalKey stored /= principalKey fresh]

-- | What an install adds, given the principals the socket driver allows.
ruleAddition :: [Sid] -> RuleSurvey -> RuleAddition
ruleAddition fresh survey
  | renewedFault `Set.member` rsFaults survey = RuleAddition allParts Set.empty fresh
  | otherwise = RuleAddition (missingParts survey) (staleFilters fresh survey) fresh

-- | The fault that an install makes the rule anew for: the engine disabled the
-- provider, as it does where it starts while an upgrade, an install or an
-- uninstall that was cut short has left the service disabled.
renewedFault :: (RuleContainer, ContainerFault)
renewedFault = (RuleProvider, FaultDisabled)

-- | Whether an addition adds nothing.
isNoAddition :: RuleAddition -> Bool
isNoAddition addition = isNoParts (raMissing addition) && Set.null (raStale addition)

-- | Why an install is refused for what the engine holds of the rule, given
-- the SID of the group @nixbld@ where there is one: a filter under the rule's
-- key that was changed, one that names another group than the one the
-- install is for, which an uninstall removes, and a container that has a
-- fault.  A rule that is whole for the group, one that is only partly there
-- and one whose filters allow principals that are stale or whose provider is
-- disabled, which an install replaces, are not refused.
ruleRefusals :: Maybe Sid -> RuleSurvey -> [Text]
ruleRefusals group survey = [faultText container fault <> " of nova-nix's network rule; 'nova-nix daemon uninstall' removes it" | (container, fault) <- Set.toAscList (Set.delete renewedFault (rsFaults survey))] <> mapMaybe refusal allFilters
  where
    refusal filt = case filterOf filt survey of
      FilterChanged -> Just (filterName filt <> " of nova-nix's network rule is not the one an install adds; 'nova-nix daemon uninstall' removes it")
      state | Just (sid, _) <- filterNames state, Just sid /= group -> Just (filterName filt <> " of nova-nix's network rule names the group with the SID " <> sidText sid <> ", which is not the build accounts' group; 'nova-nix daemon uninstall' removes it")
      _ -> Nothing

-- | What is wrong with the rule for the group with this SID, given the
-- principals the socket driver allows now, or 'Nothing' where it is whole:
-- the provider and the sub-layer there and without a fault, each filter
-- there and naming that group, and none of them allowing principals other
-- than the driver does.
ruleGap :: Sid -> [Sid] -> RuleSurvey -> Maybe Text
ruleGap group fresh survey = case problems of
  [] -> Nothing
  _ -> Just (T.intercalate ", " problems)
  where
    problems =
      ["the provider is missing" | not (rsProvider survey)]
        <> ["the sub-layer is missing" | not (rsSublayer survey)]
        <> [faultText container fault | (container, fault) <- Set.toAscList (rsFaults survey)]
        <> mapMaybe filterProblem allFilters
    filterProblem filt = case filterOf filt survey of
      FilterAbsent -> Just (filterName filt <> " is missing")
      FilterChanged -> Just (filterName filt <> " was changed")
      state
        | Just (named, stored) <- filterNames state ->
            if named /= group
              then Just (filterName filt <> " names the group with the SID " <> sidText named)
              else
                if principalKey stored /= principalKey fresh
                  then Just (filterName filt <> " allows other principals than the socket driver does now")
                  else Nothing
        | otherwise -> Just (filterName filt <> " was changed")

-- | Why the machine's setting that puts Everyone in the token of an
-- anonymous logon refuses a build as a build account, given whether it is
-- on, or 'Nothing' where it is off.
anonymousGap :: Bool -> Maybe Text
anonymousGap includesEveryone
  | includesEveryone = Just "the machine's setting EveryoneIncludesAnonymous, under HKLM\\SYSTEM\\CurrentControlSet\\Control\\Lsa, puts Everyone in the token of an anonymous logon, which the filters that keep the build accounts off the network take for no build account's, so a build could reach the network by impersonating one; set it to 0 and run the build again"
  | otherwise = Nothing

-- | Who may open the socket driver, which every token that makes a socket
-- must be able to do: the principals its access list allows, as the
-- install writes them into the filters, or why they could not be read.  An
-- access list that is absent, one that has an allow entry of a kind other
-- than the plain one, and one that allows no one are not read.  POSIX has no
-- filtering platform, and says so.
afdPrincipals :: IO (Either Text [Sid])

-- | Look at the rule as the engine holds it, or say why the engine could
-- not be asked: the Base Filtering Engine service is stopped or disabled,
-- or the caller may not open it or read the rule.  Where a reader is given,
-- the access list of each object is checked against the one an install
-- writes for that reader, which takes the rights of an administrator to
-- read.  Nothing is changed.  POSIX has no filtering platform, and says so.
surveyRule :: Maybe Sid -> IO (Either Text RuleSurvey)

-- | Add what the rule lacks to the engine, in one transaction, for the group
-- with the SID, and replace the filters the addition names as stale, with
-- an access list on each object it makes that gives the reader, an account,
-- the right to read it, and say what was made: the parts that were there
-- are left as they are, and a replaced filter is not one that was made,
-- since an undo of the addition cannot bring back the filter it replaced.
-- A failure leaves the engine as it was, and is thrown as the error it is.
-- Windows only: POSIX throws.
addRule :: Sid -> RuleAddition -> Sid -> IO RuleParts

-- | Remove these parts of the rule from the engine, in one transaction, the
-- filters first and the provider last; a part that is not there is no
-- failure.  A failure leaves the engine as it was, and is thrown as the
-- error it is.  Windows only: POSIX throws.
removeRule :: RuleParts -> IO ()

-- | Why the rule does not hold for the group with this SID, or 'Nothing'
-- where it does: the engine holds the rule whole, it names that group, it
-- allows the principals the socket driver allows now, and the machine's
-- setting does not put Everyone in the token of an anonymous logon
-- ('anonymousGap').  The engine, the driver and the setting are asked each
-- time, as the caller, and one that cannot be asked is a refusal that says
-- so, saying access denied where that is what the engine answered.  POSIX
-- has no rule and refuses nothing.
networkRuleRefusal :: Sid -> IO (Maybe Text)

#if defined(mingw32_HOST_OS)

afdPrincipals = allocaArray listChars $ \listOut -> alloca $ \failedOut -> do
  code <- c_principals listOut failedOut
  if code /= 0
    then Left . principalsFailure <$> engineFailure failedOut code
    else do
      text <- peekCWString listOut
      pure (maybe (Left "the access list of the socket driver names a SID that is not one") Right (traverse sidFromText (T.splitOn ";" (T.pack text))))

surveyRule reader = first cannotAsk <$> surveyEngine reader

addRule group addition reader =
  withCWString (sidString group) $ \cGroup -> withCWString (T.unpack (T.intercalate ";" (map sidText (raPrincipals addition)))) $ \cPrincipals -> withCWString (sidString reader) $ \cReader -> withCWString (T.unpack serviceName) $ \cService -> withArray (filterFlags (raStale addition)) $ \replace -> alloca $ \providerOut -> alloca $ \sublayerOut -> allocaArray filterCount $ \filtersOut -> alloca $ \failedOut -> do
    code <- c_add cGroup cPrincipals cReader cService replace providerOut sublayerOut filtersOut failedOut
    when (code /= 0) (failure failedOut code)
    provider <- peek providerOut
    sublayer <- peek sublayerOut
    flags <- forM allFilters $ \filt -> (,) filt <$> peekElemOff filtersOut (filterCode filt)
    pure (RuleParts (provider /= 0) (sublayer /= 0) (Set.fromList [filt | (filt, wasMade) <- flags, wasMade /= 0]))

removeRule parts =
  withArray (filterFlags (partFilters parts)) $ \filters -> alloca $ \failedOut -> do
    code <- c_remove (flag (partProvider parts)) (flag (partSublayer parts)) filters failedOut
    when (code /= 0) (failure failedOut code)

networkRuleRefusal group = do
  asked <- surveyEngine Nothing
  allowed <- afdPrincipals
  everyone <- anonymousIncludesEveryone
  pure $ case (asked, allowed, everyone) of
    (Left problem, _, _) -> Just (cannotAsk problem)
    (_, Left problem, _) -> Just ("the filters that keep the build accounts off the network cannot be compared with who may open the socket driver: " <> problem)
    (_, _, Left problem) -> Just ("the machine's setting that puts Everyone in the token of an anonymous logon cannot be read: " <> engineFailureText problem)
    (Right survey, Right principals, Right included) -> ((\gap -> "the filters that keep the build accounts off the network are not in place: " <> gap <> "; 'nova-nix daemon install' adds them") <$> ruleGap group principals survey) <|> anonymousGap included

-- | Whether the machine puts Everyone in the token of an anonymous logon, or
-- which call could not say.
anonymousIncludesEveryone :: IO (Either EngineFailure Bool)
anonymousIncludesEveryone = alloca $ \includedOut -> alloca $ \failedOut -> do
  code <- c_anonymous includedOut failedOut
  if code /= 0
    then Left <$> engineFailure failedOut code
    else Right . (/= 0) <$> peek includedOut

-- | A call to the engine that failed: the call, the error and the system's
-- message for it, which the filtering platform's own errors have none of.
data EngineFailure = EngineFailure !Text !Word32 !Text

-- | Look at the engine, or say which call failed.
surveyEngine :: Maybe Sid -> IO (Either EngineFailure RuleSurvey)
surveyEngine reader =
  maybeSid reader $ \cReader -> withCWString (T.unpack serviceName) $ \cService -> alloca $ \providerOut -> alloca $ \sublayerOut -> allocaArray containerCount $ \defectsOut -> allocaArray filterCount $ \statesOut -> allocaArray (filterCount * sidChars) $ \groupsOut -> allocaArray (filterCount * listChars) $ \listsOut -> alloca $ \failedOut -> do
    code <- c_survey cReader cService providerOut sublayerOut defectsOut statesOut groupsOut listsOut failedOut
    if code /= 0
      then Left <$> engineFailure failedOut code
      else do
        provider <- peek providerOut
        sublayer <- peek sublayerOut
        defects <- peekArray containerCount defectsOut
        filters <- forM allFilters $ \filt -> do
          let number = filterCode filt
          state <- peekElemOff statesOut number
          group <- peekCWString (advancePtr groupsOut (number * sidChars))
          list <- peekCWString (advancePtr listsOut (number * listChars))
          (,) filt <$> filterState state group list
        pure (Right (RuleSurvey (provider /= 0) (sublayer /= 0) (faultsOf defects) (Map.fromList filters)))
  where
    maybeSid Nothing inner = inner nullPtr
    maybeSid (Just sid) inner = withCWString (sidString sid) inner

-- | The faults of the two containers, given the defects @nn_net_survey@
-- gave for each, in the order of @NN_NET_CONTAINER_*@.
faultsOf :: [CInt] -> Set (RuleContainer, ContainerFault)
faultsOf defects = Set.fromList [(container, fault) | (container, bits) <- zip containers defects, (fault, bit) <- faultBits, bits .&. bit /= 0]
  where
    containers = [RuleProvider, RuleSublayer]

-- | The bit @nn_net_survey@ sets for each fault (@NN_NET_DEFECT_*@).
faultBits :: [(ContainerFault, CInt)]
faultBits =
  [ (FaultDisabled, c_NN_NET_DEFECT_DISABLED),
    (FaultNotPersistent, c_NN_NET_DEFECT_NOT_PERSISTENT),
    (FaultService, c_NN_NET_DEFECT_SERVICE),
    (FaultWeight, c_NN_NET_DEFECT_WEIGHT),
    (FaultProvider, c_NN_NET_DEFECT_PROVIDER),
    (FaultSecurity, c_NN_NET_DEFECT_SECURITY)
  ]

-- | The state a filter has, given the status @nn_net_survey@ gave
-- (@NN_NET_FILTER_*@), the SID of the group it names and the SIDs it
-- allows besides, in their string form.  The survey judges a filter against
-- the role of its key, so a status that stands is a permit under a permit's
-- key and a block under a block's.
filterState :: CInt -> String -> String -> IO FilterState
filterState state group list
  | state == filterAbsent = pure FilterAbsent
  | state == filterChanged = pure FilterChanged
  | state == filterStands = FilterStands <$> sidOf (T.pack group) <*> sidsOf (T.pack list)
  | otherwise = ioError (userError ("nn_net_survey answered a state it does not have: " <> show state))
  where
    sidsOf = traverse sidOf . T.splitOn ";"
    sidOf text = maybe (ioError (userError ("nn_net_survey gave a SID that is not one: " <> show text))) pure (sidFromText text)

-- | Why the engine could not be looked at, as a refusal says it: access
-- denied where the engine denied the account that asked, since that is the
-- reader's to be given and no engine is stopped, and the engine's being
-- unavailable otherwise.
cannotAsk :: EngineFailure -> Text
cannotAsk failed@(EngineFailure _ code _)
  | code `elem` accessDeniedCodes = "the Windows Filtering Platform denied the account that asked access to nova-nix's network rule, which the build accounts need, and only an account the rule's access lists name may read it: " <> engineFailureText failed <> "; 'nova-nix daemon install' gives the service the right to read it"
  | otherwise = "the Windows Filtering Platform cannot be asked about nova-nix's network rule, which the build accounts need, and the Base Filtering Engine service is what answers it: " <> engineFailureText failed

-- | Why the principals of the socket driver could not be read.
principalsFailure :: EngineFailure -> Text
principalsFailure failed = "who may open the socket driver cannot be read, and the rule's filters name them: " <> engineFailureText failed

-- | What a failed call is, in a message.
engineFailureText :: EngineFailure -> Text
engineFailureText (EngineFailure call code message) = call <> " failed (error 0x" <> T.pack (showHex code "") <> (if T.null message then ")" else "): " <> message)

-- | The errors that say an account was denied access: the Win32 one and the
-- HRESULT of it.
accessDeniedCodes :: [Word32]
accessDeniedCodes = [5, 0x80070005]

-- | The call that failed and its error, as a value.
engineFailure :: Ptr CString -> ErrCode -> IO EngineFailure
engineFailure failedOut code = do
  call <- maybePeek peekCString =<< peek failedOut
  described <- bracket (getErrorMessage code) (void . localFree) $ \message ->
    if message == nullPtr then pure "" else peekCWString message
  pure (EngineFailure (maybe "a call of the filtering platform" T.pack call) code (T.strip (T.pack described)))

-- | A SID as the string the C side takes.
sidString :: Sid -> String
sidString = T.unpack . sidText

-- | The flag the C side takes for a Boolean.
flag :: Bool -> CInt
flag present = if present then 1 else 0

-- | Throw the failure of a call that answered the error code, naming the call
-- it says failed and the code in hexadecimal, as the filtering platform
-- writes its codes, which the system has no message for where the filtering
-- platform made it.
failure :: Ptr CString -> ErrCode -> IO a
failure failedOut code = do
  call <- maybePeek peekCString =<< peek failedOut
  failWith (fromMaybe "nn_network_rule" call <> " (error 0x" <> showHex code ")") code

-- | The flags the C side takes for the filters, in the order of their
-- numbers: those this set names.
filterFlags :: Set RuleFilter -> [CInt]
filterFlags filters = [flag (number `Set.member` wanted) | number <- [0 .. filterCount - 1]]
  where
    wanted = Set.map filterCode filters

-- | The number of a filter in the arrays the C side takes
-- (@NN_NET_ROLE_*@ times @NN_NET_LAYER_COUNT@ plus @NN_NET_LAYER_*@).
filterCode :: RuleFilter -> Int
filterCode (RuleFilter layer role) = roleCode role * layerCount + layerCode layer

-- | The number of a role (@NN_NET_ROLE_*@).
roleCode :: FilterRole -> Int
roleCode role = fromIntegral $ case role of
  PermitOthers -> c_NN_NET_ROLE_PERMIT
  BlockGroup -> c_NN_NET_ROLE_BLOCK

-- | The number of a layer (@NN_NET_LAYER_*@).
layerCode :: NetworkLayer -> Int
layerCode layer = fromIntegral $ case layer of
  ConnectV4 -> c_NN_NET_LAYER_CONNECT_V4
  ConnectV6 -> c_NN_NET_LAYER_CONNECT_V6
  AcceptV4 -> c_NN_NET_LAYER_ACCEPT_V4
  AcceptV6 -> c_NN_NET_LAYER_ACCEPT_V6
  BindV4 -> c_NN_NET_LAYER_BIND_V4
  BindV6 -> c_NN_NET_LAYER_BIND_V6

-- | How many layers, filters and containers the C side has, and the room one
-- SID and one list of SIDs take in the buffers it writes, in wide
-- characters.
layerCount, filterCount, containerCount, sidChars, listChars :: Int
layerCount = fromIntegral c_NN_NET_LAYER_COUNT
filterCount = fromIntegral c_NN_NET_FILTER_COUNT
containerCount = fromIntegral c_NN_NET_CONTAINER_COUNT
sidChars = fromIntegral c_NN_NET_SID_CHARS
listChars = fromIntegral c_NN_NET_LIST_CHARS

-- | The states of a filter @nn_net_survey@ gives (@NN_NET_FILTER_ABSENT@,
-- @NN_NET_FILTER_STANDS@ and @NN_NET_FILTER_CHANGED@).
filterAbsent, filterStands, filterChanged :: CInt
filterAbsent = c_NN_NET_FILTER_ABSENT
filterStands = c_NN_NET_FILTER_STANDS
filterChanged = c_NN_NET_FILTER_CHANGED

-- The calls reach the filtering engine through RPC and may wait on it, so
-- they are safe, and block only the thread that makes them.

foreign import ccall safe "nn_network_rule.h nn_net_principals"
  c_principals :: CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_network_rule.h nn_net_survey"
  c_survey :: CWString -> CWString -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> CWString -> CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_network_rule.h nn_net_add"
  c_add :: CWString -> CWString -> CWString -> CWString -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_network_rule.h nn_net_remove"
  c_remove :: CInt -> CInt -> Ptr CInt -> Ptr CString -> IO ErrCode

-- One read of a registry value of the machine, which returns promptly.
foreign import ccall unsafe "nn_network_rule.h nn_net_anonymous_includes_everyone"
  c_anonymous :: Ptr CInt -> Ptr CString -> IO ErrCode

foreign import capi unsafe "nn_network_rule.h value NN_NET_LAYER_CONNECT_V4"
  c_NN_NET_LAYER_CONNECT_V4 :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_LAYER_CONNECT_V6"
  c_NN_NET_LAYER_CONNECT_V6 :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_LAYER_ACCEPT_V4"
  c_NN_NET_LAYER_ACCEPT_V4 :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_LAYER_ACCEPT_V6"
  c_NN_NET_LAYER_ACCEPT_V6 :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_LAYER_BIND_V4"
  c_NN_NET_LAYER_BIND_V4 :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_LAYER_BIND_V6"
  c_NN_NET_LAYER_BIND_V6 :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_LAYER_COUNT"
  c_NN_NET_LAYER_COUNT :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_ROLE_PERMIT"
  c_NN_NET_ROLE_PERMIT :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_ROLE_BLOCK"
  c_NN_NET_ROLE_BLOCK :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_FILTER_COUNT"
  c_NN_NET_FILTER_COUNT :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_CONTAINER_COUNT"
  c_NN_NET_CONTAINER_COUNT :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_DEFECT_DISABLED"
  c_NN_NET_DEFECT_DISABLED :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_DEFECT_NOT_PERSISTENT"
  c_NN_NET_DEFECT_NOT_PERSISTENT :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_DEFECT_SERVICE"
  c_NN_NET_DEFECT_SERVICE :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_DEFECT_WEIGHT"
  c_NN_NET_DEFECT_WEIGHT :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_DEFECT_PROVIDER"
  c_NN_NET_DEFECT_PROVIDER :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_DEFECT_SECURITY"
  c_NN_NET_DEFECT_SECURITY :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_FILTER_ABSENT"
  c_NN_NET_FILTER_ABSENT :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_FILTER_STANDS"
  c_NN_NET_FILTER_STANDS :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_FILTER_CHANGED"
  c_NN_NET_FILTER_CHANGED :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_SID_CHARS"
  c_NN_NET_SID_CHARS :: CInt

foreign import capi unsafe "nn_network_rule.h value NN_NET_LIST_CHARS"
  c_NN_NET_LIST_CHARS :: CInt

#else

afdPrincipals = pure (Left notWindows)

surveyRule _ = pure (Left notWindows)

addRule _ _ _ = ioError (userError (T.unpack notWindows))

removeRule _ = ioError (userError (T.unpack notWindows))

networkRuleRefusal _ = pure Nothing

-- | Why a system with no Windows Filtering Platform refuses.
notWindows :: Text
notWindows = "the network rule is added on Windows only"

#endif
