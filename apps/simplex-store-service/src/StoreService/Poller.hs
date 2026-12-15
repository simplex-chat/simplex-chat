{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module StoreService.Poller
  ( PollerEnv (..),
    ReadHints,
    newReadHints,
    queueReadHint,
    hintQueueSize,
    newPollerEnv,
    runOnePass,
    drainHints,
    passDue,
    runPoller,
    runScreening,
    screenPass,
    runBitcoinPayerChecks,
    bitcoinPayersPass,
    passDelay,
    SkipOwner (..),
    skipOwner,
    dueToWarn,
    expiryGrace,
    cancelGiveUpDelay,
    readGiveUpDelay,
    ReadFailure (..),
    readsPerPass,
    skipWarnInterval,
    maxSkipReasons,
    cleanupInterval,
    cleanupReadsPerPass,
    unpaidRetention,
    cleanupUnpaid,
    creditPass,
    forgetRates,
  )
where

import StoreService.Config (PollConfig (..))
import StoreService.Names.LateCredits (CreditOutcome (..), LateMoney (..), creditLateInvoice)
import StoreService.Names.Phases (Phases, RegistrationId (..))
import StoreService.Names.Store (CleanupKept (..), CreditAmount (..), LateAlert (..), LateCredit (..), LateCreditState (..), LateFigures (..), LatePending (..), LateSupport (..), claimLateAlert, creditCents, deleteUnpaidRegistration, lateAlertDue, latePending, uncreditedLateInvoices, unpaidCleanupCandidates)
import StoreService.Orders (Release (..), cancelNameInvoices, decide, expireOverdue, finishScreening, publishRegistration, settleOrderAs, signalReceived)
import StoreService.Providers (CryptoReceived (..), ListPass (..), PaymentSignal (..), Provider (..), ProviderError (..), Rate (..), Received (..), Uncreditable (..), expiresItself, isTimeout, providerErrorText, providerNamed, settleWindow, unitName)
import StoreService.Sanctions (ListedAddress (..), Sanctions, Screening (..), listedText, screenHashes)
import StoreService.Store.Invoices (InvoiceKind (..), InvoicePayment (..), InvoiceProduct (..), InvoiceRow (..), OverdueInvoice (..), byKind, currentSecond, getInvoice, getInvoiceByProviderRef, overdueInvoices, payersDueInvoices, paymentHolds, productKind, recordPayersRead, screeningInvoices, setExtraReceived, unpaidRefs)
import StoreService.Waiters (Waiters, publishPayment, waitingCount, waitingCountSTM)
import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Logger.Simple (logError, logNote, logWarn)
import Control.Monad (filterM, foldM, forM_, forever, unless, void, when)
import Data.Containers.ListUtils (nubOrd)
import Data.List (partition, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Numeric.Natural (Natural)
import Simplex.Chat.PaymentService.Types (CryptoCurrency (..), InvoiceId (..), InvoiceStatus (..), PaymentProvider (..), ServicePaymentDestination (..))
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import Simplex.Messaging.Encoding.String (textEncode)
import Simplex.Messaging.TMap (TMap)
import qualified Simplex.Messaging.TMap as TM
import Simplex.Messaging.Util (catchOwn', stateTVar', tshow)

-- | Allows for our clock running ahead of the provider's; an expired invoice can still be marked paid.
expiryGrace :: NominalDiffTime
expiryGrace = 600

-- | How often unpaid name orders are cleaned up; a provider that does not answer keeps an order until the next run.
cleanupInterval :: NominalDiffTime
cleanupInterval = 24 * 3600

-- | The provider reads one pass's cleanup makes, so settlement reads are not held up; the rest wait for the next pass.
cleanupReadsPerPass :: Int
cleanupReadsPerPass = 25

-- | How long an unpaid name order is kept after its invoice expired.
unpaidRetention :: NominalDiffTime
unpaidRetention = 30 * 24 * 3600

-- | Give up on a failing cancel only after an hour, not on the first failure.
cancelGiveUpDelay :: NominalDiffTime
cancelGiveUpDelay = 3600

readGiveUpDelay :: NominalDiffTime
readGiveUpDelay = 24 * 3600

skipWarnInterval :: NominalDiffTime
skipWarnInterval = 3600

maxSkipReasons :: Int
maxSkipReasons = 4096

-- | Webhooks queue reads here, so all settling happens on the poller thread.
-- An order already waiting in the queue is not added again, so repeated webhooks don't pile up reads.
data ReadHints = ReadHints (TBQueue Text) (TVar (Set Text))

hintQueueSize :: Natural
hintQueueSize = 256

newReadHints :: IO ReadHints
newReadHints = ReadHints <$> newTBQueueIO hintQueueSize <*> newTVarIO S.empty

queueReadHint :: ReadHints -> Text -> IO Bool
queueReadHint (ReadHints q queued) ref = atomically $ do
  already <- S.member ref <$> readTVar queued
  full <- isFullTBQueue q
  if
    | already -> pure True
    | full -> pure False
    | otherwise -> do
        writeTBQueue q ref
        modifyTVar' queued (S.insert ref)
        pure True

minCadenceSeconds :: Int
minCadenceSeconds = 1

data PollerEnv = PollerEnv
  { peStore :: DBStore,
    peWaiters :: Waiters,
    -- | Nothing when the service sells no names.
    pePhases :: Maybe Phases,
    peHints :: ReadHints,
    peProviders :: [Provider],
    peNameProviders :: [Provider],
    pePoll :: PollConfig,
    peSkipped :: TVar (Map Text UTCTime),
    peListedAt :: TVar (Maybe UTCTime),
    -- | When each provider's list last succeeded.
    peListedOk :: TMap (InvoiceKind, PaymentProvider) UTCTime,
    peStrayEvery :: NominalDiffTime,
    -- When the cancel first failed, for orders older than 72 hours.
    peCancelFailed :: TVar (Map Text UTCTime),
    peReadFailed :: TMap Text ReadFailure,
    peCleanedAt :: TVar (Maybe UTCTime),
    -- | The orders of the day's cleanup not read yet.
    peCleanupLeft :: TVar [(RegistrationId, InvoiceId, Text)],
    peCreditedAt :: TVar (Maybe UTCTime),
    peCreditPassAt :: TVar UTCTime,
    -- | The rates read in this pass or hinted read, by provider and coin.
    peRates :: TMap (PaymentProvider, CryptoCurrency) (Either ProviderError Rate),
    peSanctions :: Maybe Sanctions,
    peReport :: Text -> IO (),
    peScreenAlerted :: TVar (Set Text),
    pePayersFailed :: TMap Text (UTCTime, NominalDiffTime, Text)
  }

newPollerEnv :: DBStore -> Waiters -> Maybe Phases -> ReadHints -> [Provider] -> [Provider] -> PollConfig -> IO PollerEnv
newPollerEnv peStore peWaiters pePhases peHints peProviders peNameProviders pePoll = do
  peSkipped <- newTVarIO M.empty
  peListedAt <- newTVarIO Nothing
  peListedOk <- TM.emptyIO
  peCancelFailed <- newTVarIO M.empty
  peReadFailed <- TM.emptyIO
  peCleanedAt <- newTVarIO Nothing
  peCleanupLeft <- newTVarIO []
  peCreditedAt <- newTVarIO Nothing
  peCreditPassAt <- newTVarIO =<< currentSecond
  peRates <- TM.emptyIO
  peScreenAlerted <- newTVarIO S.empty
  pePayersFailed <- TM.emptyIO
  pure PollerEnv {peStore, peWaiters, pePhases, peHints, peProviders, peNameProviders, pePoll, peSkipped, peListedAt, peListedOk, peStrayEvery = strayListInterval, peCancelFailed, peReadFailed, peCleanedAt, peCleanupLeft, peCreditedAt, peCreditPassAt, peRates, peSanctions = Nothing, peReport = \_ -> pure (), peScreenAlerted, pePayersFailed}

-- | Read providers before the sweep, and leave out of the sweep every invoice whose read or settlement failed,
-- so an invoice with money in it is never expired. After a list that cannot account for every invoice, only overdue
-- invoices read one by one are swept, so a flood of orders past the list's cap cannot stop the sweep.
runOnePass :: PollerEnv -> IO ()
runOnePass env@PollerEnv {peProviders, peNameProviders} = do
  providers <- mapM passProvider peProviders
  nameProviders <- mapM passProvider peNameProviders
  runPass env {peProviders = providers, peNameProviders = nameProviders}

kindProviders :: PollerEnv -> InvoiceKind -> [Provider]
kindProviders PollerEnv {peProviders, peNameProviders} = byKind peProviders peNameProviders

accountProvider :: PollerEnv -> (InvoiceKind, PaymentProvider) -> Maybe Provider
accountProvider env (kind, provider) = providerNamed (kindProviders env kind) provider

accounts :: PollerEnv -> [(InvoiceKind, Provider)]
accounts env = [(kind, p) | kind <- [IKBadge, IKName], p <- kindProviders env kind]

accountText :: (InvoiceKind, PaymentProvider) -> Text
accountText (kind, provider) = textEncode kind <> " " <> textEncode provider

runPass :: PollerEnv -> IO ()
runPass env@PollerEnv {peStore} = do
  now <- currentSecond
  forgetRates env
  (unknown, rows) <- unpaidRefs peStore (addUTCTime (negate settleWindow) now)
  mapM_ (uncurry $ warnNoProvider env now) unknown
  let bulk = length rows > readsPerPass
  listNow <- listDue env now bulk
  missed <-
    if bulk
      then do
        uncovered <- S.fromList . map snd <$> filterM (fmap not . rowIsCovered env now) rows
        fmap (S.unions . (uncovered :)) . sequence <$> mapM (listPass env now) (accounts env)
      else do
        missed <- readRows env now rows
        when listNow $ mapM_ (listPass env now) (accounts env)
        pure (Just missed)
  pruneSkipLog env now
  -- the cleanup runs whatever the sweep met
  unless (null (accounts env)) $
    ( case missed of
        Nothing -> sweepRead env now
        Just m -> sweepPastWindow env now (readsBy rows m) m
    )
      `catchOwn'` \e -> logError ("badge poller: the sweep failed; the next pass will run: " <> tshow e)
  creditPass env now `catchOwn'` \e -> logError ("names: the late credit pass failed; the next pass will run: " <> tshow e)
  cleanupUnpaid env now

passProvider :: Provider -> IO Provider
passProvider p@Provider {pProvider, pReadInvoice, pCancelInvoice, pListOpen, pCurrentRate} = do
  timedOut <- newTVarIO False
  let unlessTimedOut :: IO (Either ProviderError a) -> IO (Either ProviderError a)
      unlessTimedOut call =
        readTVarIO timedOut >>= \case
          True -> pure $ Left $ ProviderError $ tshow pProvider <> " is not asked again in this pass, as a call to it timed out"
          False -> call
      skipping :: IO (Either ProviderError a) -> IO (Either ProviderError a)
      skipping call = unlessTimedOut $ do
        r <- call
        r <$ when (either isTimeout (const False) r) (atomically $ writeTVar timedOut True)
  pure p {pReadInvoice = skipping . pReadInvoice, pCancelInvoice = skipping . pCancelInvoice, pListOpen = unlessTimedOut pListOpen, pCurrentRate = (skipping .) <$> pCurrentRate}

-- | The cases the stray list catches are rare and not urgent, so minutes, not the pass cadence.
strayListInterval :: NominalDiffTime
strayListInterval = 60

listDue :: PollerEnv -> UTCTime -> Bool -> IO Bool
listDue PollerEnv {peListedAt, peStrayEvery} now forced = atomically $ do
  last' <- readTVar peListedAt
  let due = forced || maybe True (\at -> diffUTCTime now at >= peStrayEvery) last'
  when due $ writeTVar peListedAt (Just now)
  pure due

-- | Past this many open invoices one list is fewer bytes and requests than reading each.
readsPerPass :: Int
readsPerPass = 25

coveringProvider :: PollerEnv -> UTCTime -> ((InvoiceKind, PaymentProvider), Text) -> IO (Maybe Provider)
coveringProvider env now (account, ref) =
  case accountProvider env account of
    Just p -> pure (Just p)
    Nothing -> Nothing <$ warnNoProvider env now (accountText account) ref

warnNoProvider :: PollerEnv -> UTCTime -> Text -> Text -> IO ()
warnNoProvider env now provider ref = do
  due <- dueToWarn env now ("no provider for " <> provider)
  when due $ logError ("badge poller: invoice " <> ref <> " names provider " <> provider <> ", which this build has none of")

rowIsCovered :: PollerEnv -> UTCTime -> ((InvoiceKind, PaymentProvider), Text) -> IO Bool
rowIsCovered env now row = isJust <$> coveringProvider env now row

readRows :: PollerEnv -> UTCTime -> [((InvoiceKind, PaymentProvider), Text)] -> IO (Set Text)
readRows env now rows =
  S.fromList . map snd <$> filterM (\r -> not <$> (readRow r `catchOwn'` \e -> False <$ logError (readWhat r <> " failed; it waits for the next pass: " <> tshow e))) rows
  where
    readWhat (account, ref) = "badge poller: reading " <> accountText account <> " invoice " <> ref
    readRow row@(account, ref) = coveringProvider env now row >>= maybe (pure False) (\p -> readOne account p ref)
    readOne account p ref =
      pReadInvoice p ref >>= \case
        Left e -> do
          due <- dueToWarn env now ("read failed: " <> accountText account <> " invoice " <> ref)
          when due $ logWarn ("badge poller: reading " <> accountText account <> " invoice " <> ref <> " failed; it waits for the next pass: " <> providerErrorText e)
          pure False
        Right Nothing -> pure True
        Right (Just signal) -> True <$ settleMoved env account now (ref, signal)

-- | The refs of ours the list did not account for, so the sweep does not expire one over money it missed;
-- Nothing when it cannot name them all.
listPass :: PollerEnv -> UTCTime -> (InvoiceKind, Provider) -> IO (Maybe (Set Text))
listPass env@PollerEnv {peListedOk} now (kind, p) =
  pListOpen p >>= \case
    Left e -> do
      due <- dueToWarn env now ("list failed: " <> accountText account)
      when due $ logWarn ("badge poller: " <> accountText account <> " list failed; every invoice waits for the next pass: " <> providerErrorText e)
      pure Nothing
    Right ListPass {lpMoved, lpSkipped} -> do
      atomically $ TM.insert account now peListedOk
      owners <- mapM (\s -> reportSkip env account now s `catchOwn'` \e -> SkipUnaccounted <$ logError (skipWhat s <> " failed; it waits for the next pass: " <> tshow e)) lpSkipped
      reportStrangers env account now [reason | (SkipStranger, (_, reason)) <- zip owners lpSkipped]
      unsettled <- filterM (\m -> (False <$ settleMoved env account now m) `catchOwn'` \e -> True <$ logError (settleWhat m <> " failed; it waits for the next pass: " <> tshow e)) lpMoved
      let skippedOurs = [ref | (SkipOurs, (ref, _)) <- zip owners lpSkipped]
      pure $
        if SkipUnaccounted `elem` owners
          then Nothing
          else Just $ S.fromList $ map fst unsettled <> catMaybes skippedOurs
  where
    account = (kind, pProvider p)
    settleWhat (ref, _) = "badge poller: settling " <> accountText account <> " invoice " <> ref
    skipWhat (ref, _) = "badge poller: reading the skipped " <> accountText account <> " invoice " <> fromMaybe "the provider did not name" ref

-- | Money a paid name invoice receives later is written nowhere, so only this alert tells support to refund it.
moneyAfterPaid :: PollerEnv -> UTCTime -> InvoiceRow -> PaymentSignal -> IO ()
moneyAfterPaid env@PollerEnv {peStore} now InvoiceRow {irInvoiceId, irProviderRef, irProduct, irPayment, irDestination} signal
  | Just stored <- ipUnits =<< irPayment,
    RCrypto CryptoReceived {crUnits = Just units, crPaid} <- signalReceived signal,
    units > stored = do
      case irDestination of
        SPDCrypto CCBtc _ _ -> withTransaction peStore $ \db -> setExtraReceived db irInvoiceId now
        _ -> pure ()
      case irProduct of
        IPName _ -> do
          let alert = "names: invoice " <> irProviderRef <> " was paid, and its provider now reads " <> fromMaybe "" crPaid <> " received, more than recorded; the extra is credited nowhere; refund by hand only a transaction confirmed on chain"
          due <- dueToWarn env now alert
          when due $ logError alert
        _ -> pure ()
  | otherwise = pure ()

-- | provider_ref is unique table-wide, not per provider, so check the product and the provider too.
-- A name invoice's late money is credited after the settlement that recorded it commits.
settleMoved :: PollerEnv -> (InvoiceKind, PaymentProvider) -> UTCTime -> (Text, PaymentSignal) -> IO ()
settleMoved env@PollerEnv {peStore, peWaiters, pePhases, peNameProviders, peSanctions} account now (ref, signal) =
  getInvoiceByProviderRef peStore ref >>= \case
    Just row@InvoiceRow {irInvoiceId, irStatus, irProvider, irProduct, irDestination} | (productKind irProduct, irProvider) == account -> do
      when (irStatus == ISPaid) $ moneyAfterPaid env now row signal
      let screens = case irDestination of
            SPDCrypto CCBtc _ _ -> isJust peSanctions && isJust (pPayers =<< accountProvider env account)
            _ -> False
      when (isJust (decide irStatus signal)) $
        settleOrderAs (if screens then Screen else Release) peStore peWaiters pePhases irInvoiceId signal now >>= \status -> do
          reportSettled irProduct irStatus status
          case irProduct of
            IPName rid | status == ISPaid && irStatus /= ISPaid -> cancelNameInvoices peStore peWaiters pePhases peNameProviders rid
            _ -> pure ()
          case (irProduct, accountProvider env account) of
            (IPName _, Just p) ->
              creditLate env p now irInvoiceId ref >>= \case
                CONothingDue -> pendingLate env irInvoiceId ref
                _ -> pure ()
            _ -> pure ()
    _ -> pure ()
  where
    reportSettled sold before after
      -- checked before the no-change case, so a refund still alerts when money lands after expiry;
      -- a name order's late payment is credited to its balance instead
      | IPBadge {} <- sold, after == ISExpired, SigClosed (RCrypto CryptoReceived {crPaid = Just paid}) _ <- signal = do
          let alert = "badge poller: order " <> ref <> " expired holding " <> paid <> ", which needs a refund"
          due <- dueToWarn env now alert
          when due $ logError alert
      | before == after = pure ()
      | otherwise = logNote ("badge poller: order " <> ref <> " " <> tshow before <> " -> " <> tshow after)

runScreening :: PollerEnv -> IO ()
runScreening env = forever $ do
  (currentSecond >>= screenPass env) `catchOwn'` \e -> logError ("payments: the payer screening pass failed; the next pass will run: " <> tshow e)
  threadDelay screeningInterval

screeningInterval :: Int
screeningInterval = 5 * 1000000

unconfirmedAlertAfter :: NominalDiffTime
unconfirmedAlertAfter = 3600

screenPass :: PollerEnv -> UTCTime -> IO ()
screenPass env@PollerEnv {peStore, pePhases, peSanctions, peReport, peScreenAlerted} now = do
  waiting <- screeningInvoices peStore
  unread <- catMaybes <$> mapM (\i -> screenOne i `catchOwn'` \e -> pure (Just (waitsFor i "its screening failed", tshow e))) waiting
  new <- atomically $ do
    seen <- readTVar peScreenAlerted
    writeTVar peScreenAlerted $ S.fromList $ map fst unread
    pure $ filter ((`S.notMember` seen) . fst) unread
  forM_ new $ \(msg, detail) -> logError (if T.null detail then msg else msg <> "; " <> detail) >> peReport msg
  where
    waitsFor (_, _, _, ref, _, _) reason = "payments: invoice " <> ref <> " waits for payer screening, as " <> reason
    unreadOf i reason = waitsFor i $ "its payers cannot be read: " <> reason
    screenOne i@(invId, kind, provider, ref, createdAt, since) = case pPayers =<< accountProvider env (kind, provider) of
      Nothing -> pure $ Just (unreadOf i "its provider reads no payers", "")
      Just payers ->
        payers ref createdAt >>= \case
          Left e -> pure $ Just (unreadOf i $ alertReason e, providerErrorText e)
          Right Nothing
            | diffUTCTime now since > unconfirmedAlertAfter -> pure $ Just (waitsFor i "it spends an output not yet confirmed, for over an hour", "")
            | otherwise -> pure Nothing
          Right (Just hashes) -> do
            (listsAt, screening) <- screenHashes peSanctions hashes
            finishScreening peStore pePhases invId listsAt screening now >>= mapM_ (reported ref screening)
            pure Nothing
    reported ref screening outcome = case screening of
      Listed listed -> do
        let msg = "payments: invoice " <> ref <> " was paid from a listed address, so " <> outcome <> ": " <> T.intercalate "; " (nubOrd [laAddress <> ": " <> laEntries | ListedAddress {laAddress, laEntries} <- listed])
        logError msg
        peReport msg
      Screened _ -> logNote ("payments: the payers of invoice " <> ref <> " are not listed, so " <> outcome)
    alertReason e
      | T.null after = full
      | otherwise = before <> T.take (T.length httpFailed + 3) after
      where
        full = providerErrorText e
        (before, after) = T.breakOn httpFailed full
        httpFailed = " failed: HTTP "

runBitcoinPayerChecks :: PollerEnv -> IO ()
runBitcoinPayerChecks env = forever $ do
  (currentSecond >>= bitcoinPayersPass env) `catchOwn'` \e -> logError ("payments: the Bitcoin payer check failed; the next pass will run: " <> tshow e)
  threadDelay bitcoinChecksInterval

bitcoinChecksInterval :: Int
bitcoinChecksInterval = 300 * 1000000

payersRetryFirst, payersRetryMax :: NominalDiffTime
payersRetryFirst = 300
payersRetryMax = 86400

bitcoinPayersPass :: PollerEnv -> UTCTime -> IO ()
bitcoinPayersPass env@PollerEnv {peStore, peSanctions, peReport, pePayersFailed} now = do
  failed <- readTVarIO pePayersFailed
  due <- payersDueInvoices peStore
  let waits (_, _, _, ref, _, _) = maybe False (\(retryAt, _, _) -> retryAt > now) $ M.lookup ref failed
      (waiting, reading) = partition waits due
      accounts' = M.fromListWith (flip (<>)) [((kind, provider), [i]) | i@(_, kind, provider, _, _, _) <- reading]
  failures <- concat <$> mapM checkAccount (M.toList accounts')
  let retried ref reason = (addUTCTime delay now, delay, reason)
        where
          delay = maybe payersRetryFirst (\(_, d, _) -> min payersRetryMax (2 * d)) $ M.lookup ref failed
      kept = S.fromList [ref | (_, _, _, ref, _, _) <- waiting]
  atomically $ writeTVar pePayersFailed $ M.union (M.fromList [(ref, retried ref reason) | (ref, _, reason) <- failures]) (M.restrictKeys failed kept)
  forM_ [(ref, kind, reason) | (ref, kind, reason) <- failures, maybe True (\(_, _, r) -> r /= reason) $ M.lookup ref failed] $ \(ref, kind, reason) ->
    tell $ "sanctions: the payers of " <> textEncode kind <> " invoice " <> ref <> " could not be read: " <> reason
  where
    checkAccount (account, invoices) = case pPayersOf =<< accountProvider env account of
      Nothing -> pure []
      Just payersOf -> do
        read' <- payersOf [(ref, createdAt) | (_, _, _, ref, createdAt, _) <- invoices]
        catMaybes <$> mapM checked (zip invoices read')
    checked ((invId, kind, _, ref, _, alerted), read') = case read' of
      Left e -> pure $ Just (ref, kind, providerErrorText e)
      Right Nothing -> pure Nothing
      Right (Just hashes) -> do
        listed <- listedOf . snd <$> screenHashes peSanctions hashes
        withTransaction peStore $ \db -> recordPayersRead db invId now listed
        forM_ listed $ \text -> when (listed /= alerted) $ tell $ "sanctions: " <> textEncode kind <> " invoice " <> ref <> " was paid from a listed address: " <> text
        pure Nothing
    listedOf = \case
      Listed listed -> Just $ listedText listed
      Screened _ -> Nothing
    tell msg = logError msg >> peReport msg

serveHint :: PollerEnv -> Text -> IO ()
serveHint env ref = do
  now <- currentSecond
  forgetRates env
  hintSafely env now ref

readHint :: PollerEnv -> UTCTime -> Text -> IO ()
readHint env@PollerEnv {peStore} now ref =
  getInvoiceByProviderRef peStore ref >>= \case
    Nothing -> pure ()
    Just InvoiceRow {irProvider, irProduct} -> do
      let account = (productKind irProduct, irProvider)
      case accountProvider env account of
        Nothing -> pure ()
        Just p ->
          pReadInvoice p ref >>= \case
            Left e ->
              logWarn ("badge poller: the hinted read of " <> ref <> " failed; the next pass will run: " <> providerErrorText e)
            Right Nothing -> pure ()
            Right (Just signal) -> settleMoved env account now (ref, signal)

sweepExpired :: PollerEnv -> UTCTime -> Set Text -> IO [InvoiceId]
sweepExpired env@PollerEnv {peStore, peWaiters, pePhases, peCancelFailed} now missed = do
  let cutoff = addUTCTime (negate expiryGrace) now
  (selfExpiring, payable) <- partition (expiresItself . oiProvider) . filter ((`S.notMember` missed) . oiProviderRef) <$> overdueInvoices peStore cutoff
  atomically $ modifyTVar' peCancelFailed (`M.restrictKeys` S.fromList (map oiProviderRef payable))
  -- Cancel only a few orders per pass, so a long list does not block other work.
  cancelled <- filterM (closedAtProvider env now) (take readsPerPass payable)
  expired <- expireOverdue peStore peWaiters pePhases now cutoff (selfExpiring <> cancelled)
  unless (null expired) $ logNote ("badge poller: expired " <> tshow (length expired) <> " invoice(s) past their window")
  pure expired

sweepRead :: PollerEnv -> UTCTime -> IO ()
sweepRead env@PollerEnv {peStore} now = do
  (reading, rest) <- splitAt readsPerPass <$> overdueInvoices peStore (addUTCTime (negate expiryGrace) now)
  failed <- readRows env now [((oiKind, oiProvider), oiProviderRef) | OverdueInvoice {oiKind, oiProvider, oiProviderRef} <- reading]
  void $ sweepExpired env now $ failed <> S.fromList (map oiProviderRef rest)

data ProviderReads = ProviderReads {prDown :: Set (InvoiceKind, PaymentProvider), prUp :: Set (InvoiceKind, PaymentProvider)}

readsBy :: [((InvoiceKind, PaymentProvider), Text)] -> Set Text -> ProviderReads
readsBy rows missed = ProviderReads {prDown = providers failed S.\\ up, prUp = up}
  where
    (failed, read') = partition ((`S.member` missed) . snd) rows
    up = providers read'
    providers = S.fromList . map fst

data ReadFailure = ReadFailure
  { rfLast :: UTCTime,
    rfAnswered :: Maybe UTCTime
  }

sweepPastWindow :: PollerEnv -> UTCTime -> ProviderReads -> Set Text -> IO ()
sweepPastWindow env@PollerEnv {peStore, peReadFailed} now providerReads missed = do
  readFailures <- readTVarIO peReadFailed
  pastWindow <- filter isPastWindow <$> overdueInvoices peStore (addUTCTime (negate expiryGrace) now)
  let (reading, rest) = splitAt readsPerPass $ sortOn (fmap rfLast . (`M.lookup` readFailures) . oiProviderRef) pastWindow
  (ProviderReads {prUp}, failed, skipped) <- foldM readPastWindow (providerReads, [], []) reading
  let (givenUp, failing) = partition (gaveUp readFailures prUp) failed
      kept = failing <> skipped <> rest
      failure answered = ReadFailure {rfLast = now, rfAnswered = if answered then Just now else Nothing}
      recordFailure new old = old {rfLast = rfLast new, rfAnswered = rfAnswered old <|> rfAnswered new}
  atomically $ modifyTVar' peReadFailed $ \m ->
    M.restrictKeys (M.unionWith recordFailure (M.fromList [(oiProviderRef oi, failure $ answeredBy prUp oi) | oi <- failing]) m) (refs (givenUp <> kept))
  expired <- sweepExpired env now $ missed <> refs kept
  forM_ (filter ((`elem` expired) . oiInvoiceId) givenUp) $ \OverdueInvoice {oiProvider, oiProviderRef} ->
    logError ("badge poller: overdue " <> tshow oiProvider <> " invoice " <> oiProviderRef <> " could not be read for " <> tshow readGiveUpHours <> " hours while its provider answered, so it was expired here only; check it in the provider's dashboard")
  where
    isPastWindow oi@OverdueInvoice {oiProvider, oiProviderRef, oiCreatedAt} =
      expiresItself oiProvider && isJust (accountProvider env (accountOf oi)) && diffUTCTime now oiCreatedAt > settleWindow && S.notMember oiProviderRef missed
    readPastWindow (seen@ProviderReads {prDown, prUp}, failed, skipped) oi@OverdueInvoice {oiProviderRef}
      | accountOf oi `S.member` prDown = pure (seen, failed, oi : skipped)
      | otherwise =
          readRows env now [(accountOf oi, oiProviderRef)] >>= \unread ->
            pure $
              if S.null unread
                then (seen {prUp = S.insert (accountOf oi) prUp}, failed, skipped)
                else (seen {prDown = if accountOf oi `S.member` prUp then prDown else S.insert (accountOf oi) prDown}, oi : failed, skipped)
    answeredBy up oi = accountOf oi `S.member` up
    accountOf OverdueInvoice {oiKind, oiProvider} = (oiKind, oiProvider)
    gaveUp readFailures up oi@OverdueInvoice {oiProviderRef} =
      answeredBy up oi && maybe False (\at -> diffUTCTime now at >= readGiveUpDelay) (rfAnswered =<< M.lookup oiProviderRef readFailures)
    refs = S.fromList . map oiProviderRef
    readGiveUpHours = round (readGiveUpDelay / 3600) :: Int

cleanupDue :: PollerEnv -> UTCTime -> IO Bool
cleanupDue PollerEnv {peCleanedAt} now = maybe True (\at -> diffUTCTime now at >= cleanupInterval) <$> readTVarIO peCleanedAt

-- | The poller reads an invoice only within settleWindow of its creation, so each order's invoice is read once more
-- before the order goes: a payment whose webhook was lost is recorded then, and the order is kept with its balance.
-- Each pass reads at most cleanupReadsPerPass of the day's orders. The day's alerts on late money go with it.
cleanupUnpaid :: PollerEnv -> UTCTime -> IO ()
cleanupUnpaid env@PollerEnv {peStore, pePhases, peCleanedAt, peCleanupLeft} now = do
  due <- cleanupDue env now
  when due $ do
    listed <-
      (True <$ (withTransaction peStore (`unpaidCleanupCandidates` addUTCTime (negate unpaidRetention) now) >>= atomically . writeTVar peCleanupLeft))
        `catchOwn'` \e -> False <$ logError ("names cleanup: the unpaid orders read failed; the next pass will run: " <> tshow e)
    -- stamped only after a successful read, so a failed one runs again at the next pass
    when listed $ do
      atomically $ writeTVar peCleanedAt (Just now)
      alertLatePayments env now `catchOwn'` \e -> logError ("names: the late payment alerts failed; the next cleanup runs them: " <> tshow e)
  candidates <- atomically $ stateTVar' peCleanupLeft (splitAt cleanupReadsPerPass)
  deleted <- filterM (\c@(_, _, ref) -> cleanOne c `catchOwn'` \e -> False <$ logError ("names cleanup: invoice " <> ref <> " failed; the next cleanup reads it again: " <> tshow e)) candidates
  unless (null deleted) $ logNote ("names cleanup: deleted " <> tshow (length deleted) <> " unpaid order(s)")
  where
    cleanOne (rid, invId, ref) =
      getInvoice peStore invId >>= \case
        Nothing -> pure False
        Just InvoiceRow {irProvider, irProviderRef} -> case providerNamed (peNameProviders env) irProvider of
          Nothing -> keep ("no " <> tshow irProvider <> " provider is configured to read its invoice")
          Just p ->
            pReadInvoice p irProviderRef >>= \case
              Left e -> keep ("reading its invoice failed: " <> providerErrorText e)
              Right signal_ -> do
                mapM_ (\signal -> settleMoved env (IKName, irProvider) now (irProviderRef, signal)) signal_
                withTransaction peStore (`deleteUnpaidRegistration` rid) >>= \case
                  Right () -> True <$ atomically (publishRegistration pePhases (rid, maxBound))
                  Left CKPaid -> False <$ logNote ("names cleanup: the unpaid order of invoice " <> ref <> " is kept with its balance, because the invoice received a payment")
                  Left CKGone -> False <$ logNote ("names cleanup: the unpaid order of invoice " <> ref <> " was deleted meanwhile")
      where
        keep why = False <$ logWarn ("names cleanup: the unpaid order of invoice " <> ref <> " is kept until the next run, " <> why)

-- | At the idle cadence, so a failing rate read costs one read per coin per pass while browsers wait.
creditDue :: PollerEnv -> UTCTime -> IO Bool
creditDue PollerEnv {peCreditedAt, pePoll = PollConfig {pIdleSeconds}} now = atomically $ do
  due <- maybe True (\at -> diffUTCTime now at >= fromIntegral pIdleSeconds) <$> readTVar peCreditedAt
  when due $ writeTVar peCreditedAt (Just now)
  pure due

-- | Credits every closed order's confirmed money, and every overpaid invoice's confirmed extra, not all credited, so a crash or a failed
-- rate read after a settlement loses nothing.
creditPass :: PollerEnv -> UTCTime -> IO ()
creditPass env@PollerEnv {peStore, peNameProviders, peCreditPassAt} now = do
  due <- creditDue env now
  when due $ do
    invoices <- withTransaction peStore uncreditedLateInvoices
    forM_ invoices $ \(invId@(InvoiceId invText), ref) ->
      (`catchOwn'` \e -> logError ("names: crediting invoice " <> ref <> " failed; the next credit pass tries it again: " <> tshow e)) $
        getInvoice peStore invId >>= \case
          Just InvoiceRow {irProvider} | Just p <- providerNamed peNameProviders irProvider -> void $ creditLate env p now invId ref
          _ -> do
            due' <- dueToWarn env now ("no rate provider: " <> invText)
            when due' $ logWarn ("names: invoice " <> ref <> " has late money to credit, but no provider is configured to read its rate")
    atomically $ writeTVar peCreditPassAt now

-- | The pass's rate of a coin at a provider, read at most once.
cachedRate :: PollerEnv -> Provider -> CryptoCurrency -> IO (Either ProviderError Rate)
cachedRate PollerEnv {peRates} Provider {pProvider, pCurrentRate} coin =
  TM.lookupIO key peRates >>= \case
    Just rate -> pure rate
    Nothing -> do
      rate <- maybe (pure $ Left $ ProviderError $ textEncode pProvider <> " offers no rates") ($ coin) pCurrentRate
      rate <$ atomically (TM.insert key rate peRates)
  where
    key = (pProvider, coin)

-- | Each pass and hinted read reads the rates again.
forgetRates :: PollerEnv -> IO ()
forgetRates PollerEnv {peRates} = atomically $ TM.clear peRates

creditLate :: PollerEnv -> Provider -> UTCTime -> InvoiceId -> Text -> IO CreditOutcome
creditLate env@PollerEnv {peStore, peWaiters, pePhases} p now invId@(InvoiceId invText) ref = do
  outcome <- creditLateInvoice peStore (cachedRate env p) invId now
  case outcome of
    CONothingDue -> pure ()
    COCredited money LateCredit {lcRegistration, lcAmount} version -> do
      atomically $ publishPayment peWaiters invId >> publishRegistration pePhases (lcRegistration, version)
      logNote $
        "names: invoice " <> ref <> credited money <> tshow (toInteger (creditCents lcAmount)) <> " cents" <> extra money <> " to its order's balance"
          <> case lcAmount of
            CACard _ -> ""
            CACrypto {caUnits, caInvoiceRate, caCurrentRate, caRateUsed} ->
              " for " <> tshow caUnits <> " units at " <> rateText caRateUsed <> " (invoice " <> rateText caInvoiceRate <> ", current " <> rateText caCurrentRate <> ")"
    CONoInvoiceFigures -> do
      due <- dueToWarn env now ("no invoice figures: " <> invText)
      when due $ logError ("names: invoice " <> ref <> " has confirmed late money, but no invoice rate or invoiced units were recorded to credit it at; check it at the provider")
    CORateFailed e -> do
      due <- dueToWarn env now ("rate read failed: " <> tshow (pProvider p))
      when due $ logWarn ("names: late credits wait, as the current rate cannot be read; each pass tries again: " <> providerErrorText e)
    CORateFloor invoiceRate currentRate -> do
      due <- dueToWarn env now ("rate floor: " <> invText)
      when due $ logError ("names: invoice " <> ref <> " is not credited: the current rate " <> rateText currentRate <> " is below half its rate " <> rateText invoiceRate <> "; it is never credited by itself, and support refunds it by hand")
  pure outcome
  where
    credited = \case
      LMLate -> " credited "
      LMOverpaid -> " was overpaid; credited "
    extra = \case
      LMLate -> ""
      LMOverpaid -> " of the extra"

-- | Money not yet confirmed waits for the settlement that confirms it.
pendingLate :: PollerEnv -> InvoiceId -> Text -> IO ()
pendingLate PollerEnv {peStore} invId ref =
  withTransaction peStore (`latePending` invId) >>= \case
    Just pending | pending `elem` [LPConfirming, LPUnconfirmed] -> logNote ("names: invoice " <> ref <> " holds money of its closed order not yet confirmed; it is credited once confirmed")
    _ -> pure ()

-- | Late money still not all credited when its payment row is older than the read window, once per invoice and again when more arrives;
-- the claim keeps it to one instance.
alertLatePayments :: PollerEnv -> UTCTime -> IO ()
alertLatePayments env@PollerEnv {peStore} now = do
  due <- withTransaction peStore (`lateAlertDue` addUTCTime (negate settleWindow) now)
  forM_ due $ \alert@LateAlert {laProviderRef} ->
    (`catchOwn'` \e -> logError ("names: the alert on invoice " <> laProviderRef <> " failed; the next cleanup tries it again: " <> tshow e)) $ do
      (reason, support) <- lateReason env alert
      claimed <- withTransaction peStore $ \db -> claimLateAlert db alert support now
      when claimed $ logError (lateAlertText alert reason)

-- | Confirmed money waiting comes before a stored reason, as in pendingCase, so its alert never asks for a refund by hand.
lateReason :: PollerEnv -> LateAlert -> IO (Text, Maybe LateSupport)
lateReason env@PollerEnv {peStore, peNameProviders} LateAlert {laPending, laState = LateCreditState {lsInvoice, lsFigures, lsSupport}} = case laPending of
  LPUncounted -> pure (uncounted, Nothing)
  LPUncredited -> case lsFigures of
    LFCard {} -> pure (cardWaits, Nothing)
    LFCrypto {lfCoin, lfInvoiceRate}
      | lsSupport == Just LSRateFloor ->
          getInvoice peStore lsInvoice >>= \case
            Just InvoiceRow {irProvider} | Just p <- providerNamed peNameProviders irProvider -> (\r -> (rateFloor lfInvoiceRate (either (const "unread") rateText r), Nothing)) <$> cachedRate env p lfCoin
            _ -> pure (rateFloor lfInvoiceRate "unread", Nothing)
      | otherwise -> pure (rateRead, Nothing)
  _ | lsSupport == Just (LSUncreditable UCHighSpeed) -> pure (highSpeed, Nothing)
  _ | lsSupport == Just (LSUncreditable UCNoConfirmationShown) -> pure (noConfirmation, Nothing)
  _ -> pure (unconfirmed, Just LSUnconfirmed)
  where
    unconfirmed = "refund by hand only a transaction confirmed on chain that BTCPay no longer monitors; one still Processing there waits"
    highSpeed = "the invoice was made under HighSpeed, so its money is never credited by itself; refund by hand only a transaction confirmed on chain"
    noConfirmation = "the Monero plugin shows no confirmation of this money, so it is never credited by itself; refund by hand only a transaction confirmed on chain"
    rateRead = "confirmed, the credit waits on the rate read; do not refund; fix the rate read"
    cardWaits = "confirmed, the credit waits on the poller's credit pass; do not refund; check the service log"
    rateFloor invoiceRate current = "confirmed; the coin's price fell by more than half since the invoice (" <> maybe "?" rateText invoiceRate <> ", " <> current <> "); it is never credited by itself; refund by hand only a transaction confirmed on chain"
    uncounted = "an amount BTCPay reported with more decimals than its unit; check it at the provider"

lateAlertText :: LateAlert -> Text -> Text
lateAlertText LateAlert {laProviderRef, laState = s@LateCreditState {lsReceivedCents, lsCreditedCents, lsFigures}} reason =
  "names: invoice " <> laProviderRef <> overpaid <> ": " <> figures <> "; " <> reason
  where
    (overpaid, figures) = case lsFigures of
      LFCard {lfConfirmedCents} -> ("", amounts "cents" (toInteger lsReceivedCents) (toInteger lfConfirmedCents) (toInteger lsCreditedCents))
      LFCrypto {lfCoin, lfReceivedUnits, lfConfirmedUnits, lfInvoicedUnits, lfCreditedUnits} ->
        let (label, invoiced) = case (lsMoney s, lfInvoicedUnits) of
              (LMOverpaid, Just units) -> (", overpaid", tshow units <> " " <> unitName lfCoin <> " invoiced, ")
              _ -> ("", "")
         in ( label,
              case lfReceivedUnits of
                Just received -> invoiced <> amounts (unitName lfCoin) (toInteger received) (maybe 0 toInteger lfConfirmedUnits) (toInteger lfCreditedUnits)
                Nothing -> tshow (toInteger lsReceivedCents) <> " cents received at the invoice's rate, not counted in units"
            )
    amounts unit received confirmed credited =
      tshow received <> " " <> unit <> " received, " <> tshow confirmed <> " " <> unit <> " confirmed, " <> tshow credited <> " " <> unit <> " credited"

-- | Cancel the order at the provider first, so the buyer can no longer pay it.
closedAtProvider :: PollerEnv -> UTCTime -> OverdueInvoice -> IO Bool
closedAtProvider env@PollerEnv {peStore} now oi@OverdueInvoice {oiInvoiceId, oiKind, oiProvider, oiProviderRef = ref} =
  (`catchOwn'` \e -> False <$ logError ("badge poller: cancelling " <> tshow oiProvider <> " invoice " <> ref <> " failed; the next pass tries it again: " <> tshow e)) $
    case accountProvider env (oiKind, oiProvider) of
      Nothing -> uncancelled env now oi "no provider is configured for it"
      Just p ->
        getInvoice peStore oiInvoiceId >>= \case
          Just InvoiceRow {irStatus = ISOpen, irPayment}
            | not (any paymentHolds irPayment) ->
                pCancelInvoice p ref >>= \case
                  Right () -> pure True
                  -- The provider won't cancel an order that is already paid or closed. Reading it shows which.
                  Left cancelError ->
                    pReadInvoice p ref >>= \case
                      Right (Just signal) -> False <$ settleMoved env (oiKind, oiProvider) now (ref, signal)
                      Right Nothing -> uncancelled env now oi (providerErrorText cancelError)
                      Left readError -> uncancelled env now oi (providerErrorText cancelError <> "; reading it failed too: " <> providerErrorText readError)
          _ -> pure False

-- | After 72 hours the poller only reads an order when a webhook asks. If an older order still
-- can't be cancelled after an hour of trying, mark it expired here and log an error.
uncancelled :: PollerEnv -> UTCTime -> OverdueInvoice -> Text -> IO Bool
uncancelled env@PollerEnv {peCancelFailed} now OverdueInvoice {oiProvider, oiProviderRef = ref, oiCreatedAt} e
  | diffUTCTime now oiCreatedAt <= settleWindow = keepOpen "it stays open until a cancel succeeds or it settles"
  | otherwise = do
      firstFailed <- atomically $ stateTVar' peCancelFailed $ \failed -> (M.lookup ref failed, M.insertWith (\_ first -> first) ref now failed)
      case firstFailed of
        Just at | diffUTCTime now at >= cancelGiveUpDelay -> do
          logError ("badge poller: overdue " <> tshow oiProvider <> " invoice " <> ref <> " could not be cancelled at the provider, so it was expired here only; check it in the provider's dashboard: " <> e)
          pure True
        _ -> keepOpen "it is expired here if the cancel still fails an hour after its first failure"
  where
    keepOpen outcome = do
      due <- dueToWarn env now ("cancel failed: " <> tshow oiProvider <> " invoice " <> ref)
      when due $ logWarn ("badge poller: cancelling overdue " <> tshow oiProvider <> " invoice " <> ref <> " failed; " <> outcome <> ": " <> e)
      pure False

data SkipOwner
  = SkipOurs
  | SkipStranger
  | -- | The provider named no invoice, so this skip could be any of ours.
    SkipUnaccounted
  deriving (Eq, Show)

skipOwner :: PollerEnv -> (InvoiceKind, PaymentProvider) -> Maybe Text -> IO SkipOwner
skipOwner PollerEnv {peStore} account = \case
  Nothing -> pure SkipUnaccounted
  Just ref ->
    getInvoiceByProviderRef peStore ref >>= \case
      Just InvoiceRow {irProvider, irProduct} | (productKind irProduct, irProvider) == account -> pure SkipOurs
      _ -> pure SkipStranger

reportSkip :: PollerEnv -> (InvoiceKind, PaymentProvider) -> UTCTime -> (Maybe Text, Text) -> IO SkipOwner
reportSkip env account now (ref, reason) = do
  owner <- skipOwner env account ref
  let raise msg = dueToWarn env now reason >>= (`when` logError (msg <> reason))
  case owner of
    SkipOurs -> raise "badge poller: an invoice this service sold was not read, so its payment cannot be detected: "
    SkipUnaccounted -> raise "badge poller: part of the window was not read, so a payment to any invoice in it cannot be detected: "
    SkipStranger -> pure ()
  pure owner

-- | One limiter key per provider, so a store full of invoices sold elsewhere costs one line an hour, not one per invoice.
reportStrangers :: PollerEnv -> (InvoiceKind, PaymentProvider) -> UTCTime -> [Text] -> IO ()
reportStrangers env account@(_, provider) now = \case
  [] -> pure ()
  reasons@(example : _) -> do
    due <- dueToWarn env now ("stranger skips: " <> accountText account)
    when due $ logWarn ("badge poller: " <> tshow (length reasons) <> " unreadable invoice(s) not created by this service; use a dedicated " <> home <> "; first: " <> example)
  where
    home = case provider of
      PPCrypto -> "BTCPay store"
      PPStripe -> "Stripe account"
      other -> textEncode other <> " account"

dueToWarn :: PollerEnv -> UTCTime -> Text -> IO Bool
dueToWarn PollerEnv {peSkipped} now reason = atomically $ do
  seen <- readTVar peSkipped
  let due = case M.lookup reason seen of
        Nothing -> True
        Just at -> diffUTCTime now at >= skipWarnInterval
  when due $ writeTVar peSkipped (M.insert reason now seen)
  pure due

pruneSkipLog :: PollerEnv -> UTCTime -> IO ()
pruneSkipLog PollerEnv {peSkipped} now = atomically $ modifyTVar' peSkipped prune
  where
    prune seen
      | M.size seen <= maxSkipReasons = seen
      | M.size fresh <= maxSkipReasons = fresh
      | otherwise = M.fromList (drop (M.size fresh - maxSkipReasons) (sortOn snd (M.toList fresh)))
      where
        fresh = M.filter (\at -> diffUTCTime now at < skipWarnInterval) seen

passDelay :: PollConfig -> Int -> Int
passDelay PollConfig {pWaitingSeconds, pIdleSeconds} waiting =
  1000000 * max minCadenceSeconds (if waiting > 0 then pWaitingSeconds else pIdleSeconds)

waitingDelay :: PollConfig -> Int
waitingDelay cfg = passDelay cfg 1

-- | Both timers start now, not when a browser arrives, so browsers cannot make us poll faster than the short cadence.
passDue :: PollerEnv -> IO (STM ())
passDue PollerEnv {peWaiters, pePoll} = do
  waiting <- waitingCount peWaiters
  soonest <- registerDelay (waitingDelay pePoll)
  full <- registerDelay (passDelay pePoll waiting)
  pure $
    (readTVar full >>= check)
      `orElse` ( do
                   readTVar soonest >>= check
                   waitingCountSTM peWaiters >>= \n -> check (n > 0)
               )

runPoller :: PollerEnv -> IO ()
runPoller env = forever $ do
  passSafely env
  passDue env >>= serveHints env

-- | The deadline is checked per hint, not per batch, so a redelivery backlog cannot block the pass for the sum of their timeouts.
serveHints :: PollerEnv -> STM () -> IO ()
serveHints env@PollerEnv {peHints = ReadHints q queued} due = do
  next <- atomically ((Nothing <$ due) `orElse` (Just <$> takeHint))
  case next of
    Nothing -> pure ()
    Just ref -> serveHint env ref >> serveHints env due
  where
    takeHint = do
      ref <- readTBQueue q
      modifyTVar' queued (S.delete ref)
      pure ref

drainHints :: PollerEnv -> IO ()
drainHints env@PollerEnv {peHints = ReadHints q _} = serveHints env (isEmptyTBQueue q >>= check)

passSafely :: PollerEnv -> IO ()
passSafely env = runOnePass env `catchOwn'` \e -> logError ("badge poller: the pass failed; the next pass will run: " <> tshow e)

hintSafely :: PollerEnv -> UTCTime -> Text -> IO ()
hintSafely env now ref = readHint env now ref `catchOwn'` \e -> logError ("badge poller: the hinted read of " <> ref <> " failed: " <> tshow e)
