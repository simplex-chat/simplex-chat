{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module StoreService.Metrics
  ( MetricsEnv (..),
    ChainRead (..),
    ProviderTimes (..),
    PassTimes (..),
    RegisteredNamesRead (..),
    noChainRead,
    noRegisteredNamesRead,
    readChain,
    runChainReads,
    readRegisteredNames,
    serviceText,
    salesText,
    refundsText,
    namesText,
    registeredNamesText,
    metricsApp,
    runMetrics,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Logger.Simple (logError, logWarn)
import Control.Monad (forever, unless)
import qualified Data.ByteString.Lazy as LB
import Data.Either (isRight)
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Calendar (Day, addDays, addGregorianMonthsClip, fromGregorian, showGregorian, toGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime, getCurrentTime)
import Data.Time.Clock.System (systemSeconds, utcToSystemTime)
import Data.Word (Word64)
import Network.HTTP.Types (hContentType, status200)
import Network.Wai (Application, pathInfo, responseLBS)
import qualified Network.Wai.Handler.Warp as Warp
import Simplex.Chat.Badges.Code (maxNameLength)
import Simplex.Chat.Badges.Types (BadgePurchaseStatus (..), SubscriptionState (..))
import Simplex.Chat.PaymentService.Types (PaymentProvider)
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import Simplex.Messaging.Encoding.String (textEncode)
import Simplex.Messaging.SystemTime (RoundedSystemTime (..))
import Simplex.Messaging.TMap (TMap)
import Simplex.Messaging.Util (catchOwn', raceAny_, tshow)
import StoreService.Config (ListenerConfig, mainnetChainId)
import StoreService.Names.Census (NameEntry (..), RegisteredNames (..), recordsLabel, registeredNames)
import StoreService.Names.Chain (Block (..), ChainClient (..), ChainConfig (..), latestBlock)
import StoreService.Names.Contracts (Contracts (..), RegistrarFunds (..), SponsorFunds (..), ethPriceCents, registrarFunds, termsHeld)
import StoreService.Names.Store (FailReason, NamePhase (..), NamesCounts (..), namesCounts)
import StoreService.Poller (expiryGrace)
import StoreService.Store (BadgeCounts (..), Booking (..), RefundKind (..), SaleKind (..), badgeCounts, refunds, sales)
import StoreService.Store.Invoices (InvoiceKind, openInvoiceCounts)
import StoreService.Web.Http (notFound, only)
import StoreService.Web.Server (webSettings)

data MetricsEnv = MetricsEnv
  { meStore :: DBStore,
    meProviders :: [(InvoiceKind, PaymentProvider)],
    meListedOk :: TMap (InvoiceKind, PaymentProvider) UTCTime,
    meWebhookAt :: TMap (InvoiceKind, PaymentProvider) UTCTime,
    -- | @Nothing@ when the ini has no @[names]@ section.
    meNames :: Maybe Contracts,
    meMonthPassAt :: TVar UTCTime,
    meCreditPassAt :: TVar UTCTime,
    meEndedPassAt :: TVar UTCTime,
    meReport :: Text -> IO ()
  }

-- | Each part keeps its last value while its read fails.
data ChainRead = ChainRead
  { crFunds :: Maybe RegistrarFunds,
    crEthPrice :: Maybe Integer,
    crHead :: Maybe Block,
    crTerms :: [(Text, Bool)],
    -- | the last read in which every part succeeded
    crReadAt :: Maybe UTCTime,
    crOk :: Bool
  }

noChainRead :: ChainRead
noChainRead = ChainRead {crFunds = Nothing, crEthPrice = Nothing, crHead = Nothing, crTerms = [], crReadAt = Nothing, crOk = False}

data ProviderTimes = ProviderTimes {ptListedOk :: Map (InvoiceKind, PaymentProvider) UTCTime, ptWebhookAt :: Map (InvoiceKind, PaymentProvider) UTCTime}

data PassTimes = PassTimes {ptMonthPass :: UTCTime, ptCreditPass :: UTCTime, ptEndedPass :: UTCTime}

chainReadInterval :: Int
chainReadInterval = 60 * 1000000

metricsHost :: String
metricsHost = "127.0.0.1"

readChain :: Contracts -> TVar ChainRead -> IO ()
readChain ct v = do
  funds <- registrarFunds ct
  price <- if cChainId (ccConfig $ ctChain ct) == mainnetChainId then fmap Just <$> ethPriceCents ct else pure $ Right Nothing
  head' <- latestBlock $ ctChain ct
  terms <- termsHeld ct
  now <- getCurrentTime
  let ok = isRight funds && isRight price && isRight head' && isRight terms
  atomically $ modifyTVar' v $ \ChainRead {crFunds, crEthPrice, crHead, crTerms, crReadAt} ->
    ChainRead
      { crFunds = either (const crFunds) Just funds,
        crEthPrice = either (const crEthPrice) id price,
        crHead = either (const crHead) Just head',
        crTerms = either (const crTerms) id terms,
        crReadAt = if ok then Just now else crReadAt,
        crOk = ok
      }
  warnIfFailed "the registrar's funds" funds
  warnIfFailed "the ETH price" price
  warnIfFailed "the latest block" head'
  warnIfFailed "the terms links" terms
  where
    warnIfFailed :: Show e => Text -> Either e a -> IO ()
    warnIfFailed what = either (\e -> logWarn $ "store metrics: " <> what <> " could not be read: " <> tshow e) (const $ pure ())

runChainReads :: Contracts -> TVar ChainRead -> IO ()
runChainReads ct v = forever $ do
  done <- (True <$ readChain ct v) `catchOwn'` \e -> False <$ logError ("store metrics: the chain read failed; the next pass will run: " <> tshow e)
  unless done $ atomically $ modifyTVar' v $ \cr -> cr {crOk = False}
  threadDelay chainReadInterval

-- | A failed read of the registered names keeps the last one and is counted.
data RegisteredNamesRead = RegisteredNamesRead {rrNames :: Maybe (RegisteredNames, UTCTime), rrFailures :: Int}

noRegisteredNamesRead :: RegisteredNamesRead
noRegisteredNamesRead = RegisteredNamesRead {rrNames = Nothing, rrFailures = 0}

registeredNamesInterval :: Int
registeredNamesInterval = 3600 * 1000000

readRegisteredNames :: Contracts -> TVar RegisteredNamesRead -> IO ()
readRegisteredNames ct v = do
  counted <- registeredNames ct
  case counted of
    Right registered -> do
      now <- getCurrentTime
      atomically $ modifyTVar' v $ \rr -> rr {rrNames = Just (registered, now)}
    Left e -> do
      atomically $ modifyTVar' v $ \rr -> rr {rrFailures = rrFailures rr + 1}
      logWarn $ "store metrics: the registered names read failed: " <> tshow e

runRegisteredNames :: Contracts -> TVar RegisteredNamesRead -> IO ()
runRegisteredNames ct v = forever $ do
  done <- (True <$ readRegisteredNames ct v) `catchOwn'` \e -> False <$ logError ("store metrics: the registered names read failed; the next pass will run: " <> tshow e)
  unless done $ atomically $ modifyTVar' v $ \rr -> rr {rrFailures = rrFailures rr + 1}
  threadDelay registeredNamesInterval

-- | Open invoices come as (product, provider, open, overdue).
serviceText :: [(InvoiceKind, PaymentProvider)] -> [(InvoiceKind, PaymentProvider, Int, Int)] -> BadgeCounts -> ProviderTimes -> Text
serviceText providers invoices BadgeCounts {bcPurchases, bcSubscriptions, bcOpenCodes} ProviderTimes {ptListedOk, ptWebhookAt} =
  T.concat
    [ gauge "simplex_store_invoices_open" "Open invoices by product and provider" [accountLabels p (value n) | (p, (n, _)) <- invoiceCounts],
      gauge "simplex_store_invoices_overdue" "Open invoices past their expiry and its grace with no money received, which the poller expires once the provider answers" [accountLabels p (value n) | (p, (_, n)) <- invoiceCounts],
      gauge "simplex_store_provider_list_ok_timestamp_seconds" "When the poller last listed the provider's open invoices successfully" [accountLabels p (timestamp t) | (p, t) <- M.toList ptListedOk],
      gauge "simplex_store_provider_webhook_timestamp_seconds" "When the provider last delivered a webhook that verified" [accountLabels p (timestamp t) | (p, t) <- M.toList ptWebhookAt],
      gauge "simplex_store_badges_purchases" "Badge purchases by status" [labelled "status" s (value n) | (s, n) <- withZeros purchaseStatuses bcPurchases],
      gauge "simplex_store_badges_subscriptions" "App store subscriptions paying for badges, by state" [labelled "state" s (value n) | (s, n) <- withZeros subscriptionStates bcSubscriptions],
      gauge "simplex_store_badges_codes_open" "Badge codes paid or free, not revoked or expired, with redemptions left" (Just $ value bcOpenCodes)
    ]
  where
    invoiceCounts = M.toList $ M.union (M.fromList [((kind, p), (n, overdue)) | (kind, p, n, overdue) <- invoices]) (M.fromList [(p, (0, 0)) | p <- providers])
    accountLabels (kind, p) = withLabels [("product", textEncode kind), ("provider", textEncode p)]

withZeros :: [Text] -> [(Text, Int)] -> [(Text, Int)]
withZeros known counts = M.toList $ M.union (M.fromList counts) (M.fromList [(k, 0) | k <- known])

purchaseStatuses :: [Text]
purchaseStatuses = map textEncode [PSAcquiring, PSIssued, PSSuperseded, PSFailed]

subscriptionStates :: [Text]
subscriptionStates = map textEncode [SSRenewing, SSCancelled, SSBillingRetry, SSEnded]

shownDays :: Integer
shownDays = 30

salesText :: UTCTime -> [Booking SaleKind] -> Text
salesText = periodText "sales" "Sales" $ \case
  SKNew -> "new"
  SKRenewal -> "renewal"

refundsText :: UTCTime -> [Booking RefundKind] -> Text
refundsText = periodText "refunds" "Refunds" $ \case
  RKRefund -> "refund"
  RKDispute -> "dispute"

periodText :: Text -> Text -> (k -> Text) -> UTCTime -> [Booking k] -> Text
periodText metric noun kindLabel now bookings =
  T.concat
    [ gauge (name "daily") (noun <> " by UTC day " <> lastDays <> ", by product, provider and kind") dailyCounts,
      gauge (name "daily_amount") (noun <> " amounts in the currency's minor units by UTC day " <> lastDays <> ", by product, provider, kind and currency") dailyAmounts,
      gauge (name "monthly") (noun <> " by UTC calendar month since the first one, by product, provider and kind") monthlyCounts,
      gauge (name "monthly_amount") (noun <> " amounts in the currency's minor units by UTC calendar month since the first one, by product, provider, kind and currency") monthlyAmounts
    ]
  where
    name period = "simplex_store_" <> metric <> "_" <> period
    lastDays = "for the last " <> tshow shownDays <> " days"
    today = utctDay now
    days = [addDays (1 - shownDays) today .. today]
    months = case map (utctDay . bookedAt) bookings of
      [] -> []
      ds -> takeWhile (<= monthStart today) $ iterate (addGregorianMonthsClip 1) (monthStart $ minimum ds)
    (dailyCounts, dailyAmounts) = byPeriod "day" (map dayText days) (dayText . utctDay . bookedAt)
    (monthlyCounts, monthlyAmounts) = byPeriod "month" (map monthText months) (monthText . utctDay . bookedAt)
    byPeriod label periods periodOf = (filled counts, filled amounts)
      where
        shown = S.fromList periods
        dated = [(p, b) | b <- bookings, let p = periodOf b, p `S.member` shown]
        counts = M.fromListWith (+) [((labelsOf b, p), 1 :: Int) | (p, b) <- dated]
        amounts = M.fromListWith (+) [((labelsOf b <> [("currency", c)], p), a) | (p, b@Booking {bookedAmount = Just (a, c)}) <- dated]
        filled :: (Num n, Show n) => Map ([(Text, Text)], Text) n -> [(Text, Text)]
        filled m = [withLabels ((label, p) : ls) (value $ M.findWithDefault 0 (ls, p) m) | ls <- S.toList $ S.map fst $ M.keysSet m, p <- periods]
    labelsOf Booking {bookedProduct, bookedProvider, bookedKind} = [("product", textEncode bookedProduct), ("provider", textEncode bookedProvider), ("kind", kindLabel bookedKind)]

monthStart :: Day -> Day
monthStart d = let (y, m, _) = toGregorian d in fromGregorian y m 1

dayText :: Day -> Text
dayText = T.pack . showGregorian

monthText :: Day -> Text
monthText = T.take 7 . dayText

namesText :: Word64 -> NamesCounts -> ChainRead -> PassTimes -> Text
namesText maxFeePerGas NamesCounts {ncPhases, ncQueueOldestChange, ncPendingTransactions, ncOldestPending, ncOpenInvoices, ncPendingEdits, ncOldestEdit, ncOldestUnregisteredSelected} ChainRead {crFunds, crEthPrice, crHead, crTerms, crReadAt, crOk} PassTimes {ptMonthPass, ptCreditPass, ptEndedPass} =
  T.concat
    [ gauge "simplex_store_names_orders" "Name orders by phase, and failed orders by reason" $
        [labelled "phase" (textEncode p) (value $ sum [n | (p', _, n) <- ncPhases, p' == p]) | p <- [minBound .. maxBound], p /= PFailed]
          <> [withLabels [("phase", textEncode PFailed), ("reason", textEncode r)] (value $ sum [n | (PFailed, Just r', n) <- ncPhases, r' == r]) | r <- [minBound .. maxBound :: FailReason]],
      gauge "simplex_store_names_queue_oldest_change_timestamp_seconds" "Last change of the order longest unmoved among those the service moves on: queued, committing, registering, or committed with its reveal" (timestamp <$> ncQueueOldestChange),
      gauge "simplex_store_names_unregistered_oldest_selected_timestamp_seconds" "The oldest selection of a name among the live orders queued, committing, committed, registering or failed" (timestamp <$> ncOldestUnregisteredSelected),
      gauge "simplex_store_names_transactions_pending" "Registrar transactions sent and not settled, one per nonce" (Just $ value ncPendingTransactions),
      gauge "simplex_store_names_transactions_oldest_pending_timestamp_seconds" "When the oldest pending registrar transaction was first signed" (timestamp <$> ncOldestPending),
      gauge "simplex_store_names_invoices_open" "Open invoices of name orders" (Just $ value ncOpenInvoices),
      gauge "simplex_store_names_record_edits_pending" "Record edits relayed and not settled" (Just $ value ncPendingEdits),
      gauge "simplex_store_names_record_edits_oldest_pending_timestamp_seconds" "When the oldest pending record edit was made" (timestamp <$> ncOldestEdit),
      gauge "simplex_store_names_registrar_balance_wei" "The registrar key's ETH balance, as last read" (value . rfBalanceWei <$> crFunds),
      gauge "simplex_store_names_sponsor_credits" "The registrar key's credits left on the sponsor, one per name-year, as last read" [value credits | Just RegistrarFunds {rfSponsor = SponsorCredits credits} <- [crFunds]],
      gauge "simplex_store_names_sponsor_allowance_cents" "The registrar key's allowance left on the sponsor, as last read" [value cents | Just RegistrarFunds {rfSponsor = SponsorAllowanceCents cents} <- [crFunds]],
      gauge "simplex_store_names_eth_price_cents" "The ETH price in cents of Chainlink's ETH / USD feed on mainnet, as last read" (value <$> crEthPrice),
      gauge "simplex_store_names_chain_head_block" "The node's latest block number, as last read" (value . blockNumber <$> crHead),
      gauge "simplex_store_names_chain_head_timestamp_seconds" "The node's latest block time, as last read" (value . roundedSeconds . blockTimestamp <$> crHead),
      gauge "simplex_store_names_chain_base_fee_wei" "The node's latest block base fee per gas, as last read" (value . blockBaseFee <$> crHead),
      gauge "simplex_store_names_max_fee_per_gas_wei" "The fee cap, [chain] max_fee_per_gas" (Just $ value maxFeePerGas),
      gauge "simplex_store_names_terms_held" "1 when the service holds the text of the terms the name policy links, by kind, as last read" [labelled "kind" k (value $ fromEnum held) | (k, held) <- crTerms],
      gauge "simplex_store_names_chain_read_timestamp_seconds" "When every part of the chain read last succeeded" (timestamp <$> crReadAt),
      gauge "simplex_store_names_chain_read_ok" "1 when the last chain read succeeded in every part, 0 when a part failed or none was made" (Just $ value $ fromEnum crOk),
      gauge "simplex_store_names_month_pass_timestamp_seconds" "When the last month pass that completed started, or the service started before the first one completed" (Just $ timestamp ptMonthPass),
      gauge "simplex_store_names_credit_pass_timestamp_seconds" "When the last late credit pass that completed started, or the service started before the first one completed" (Just $ timestamp ptCreditPass),
      gauge "simplex_store_names_ended_pass_timestamp_seconds" "When the last ended sweep that completed started, or the service started before the first one completed" (Just $ timestamp ptEndedPass)
    ]

value :: Show a => a -> (Text, Text)
value n = ("", tshow n)

timestamp :: UTCTime -> (Text, Text)
timestamp t = value (systemSeconds $ utcToSystemTime t)

labelled :: Text -> Text -> (Text, Text) -> (Text, Text)
labelled name v = withLabels [(name, v)]

withLabels :: [(Text, Text)] -> (Text, Text) -> (Text, Text)
withLabels ls (_, sample) = (labelSet ls, sample)

labelSet :: [(Text, Text)] -> Text
labelSet ls = "{" <> T.intercalate "," [name <> "=\"" <> escape v <> "\"" | (name, v) <- ls] <> "}"
  where
    escape = T.replace "\n" "\\n" . T.replace "\"" "\\\"" . T.replace "\\" "\\\\"

gauge :: Foldable f => Text -> Text -> f (Text, Text) -> Text
gauge = family "gauge"

family :: Foldable f => Text -> Text -> Text -> f (Text, Text) -> Text
family kind name help samples
  | null samples = ""
  | otherwise = "# HELP " <> name <> " " <> help <> "\n# TYPE " <> name <> " " <> kind <> "\n" <> foldMap sample samples <> "\n"
  where
    sample (labels, v) = name <> labels <> " " <> v <> "\n"

-- | The registered names of #8114's exporter, under its metric names: names and subnames by level and records set, and
-- their label lengths. Before the first read only the failures are answered.
registeredNamesText :: RegisteredNamesRead -> Text
registeredNamesText RegisteredNamesRead {rrNames, rrFailures} =
  family "counter" "simplex_names_refresh_failures_total" "Refreshes that failed" (Just $ value rrFailures)
    <> foldMap counted rrNames
  where
    counted (RegisteredNames {rgBlock, rgNames}, refreshedAt) =
      T.concat
        [ gauge "simplex_names" "Registered names by level, and by simplex.contact and simplex.channel set" [withLabels [("level", tshow l), ("records", recordsLabel r)] (value $ count l r) | l <- levelsSeen, r <- [minBound .. maxBound]],
          lengthHistogram,
          gauge "simplex_names_block" "Block the names were read at" (Just $ value rgBlock),
          gauge "simplex_names_refresh_timestamp_seconds" "Time of the last refresh" (Just $ timestamp refreshedAt)
        ]
      where
        levelsSeen = sort $ nub $ 2 : map enLevel rgNames
        count l r = length [() | NameEntry {enLevel, enRecords} <- rgNames, enLevel == l, enRecords == r]
        lengthHistogram =
          "# HELP simplex_name_length Label lengths in characters, by level\n# TYPE simplex_name_length histogram\n"
            <> foldMap lengthsAt levelsSeen
            <> "\n"
        lengthsAt l =
          let lengths = [enLength | NameEntry {enLevel, enLength} <- rgNames, enLevel == l]
              level = [("level", tshow l)]
              line suffix ls n = "simplex_name_length" <> suffix <> labelSet ls <> " " <> tshow n <> "\n"
           in foldMap (\b -> line "_bucket" (level <> [("le", tshow b <> ".0")]) (length $ filter (<= b) lengths)) [1 .. maxNameLength]
                <> line "_bucket" (level <> [("le", "+Inf")]) (length lengths)
                <> line "_sum" level (sum lengths)
                <> line "_count" level (length lengths)

metricsApp :: MetricsEnv -> TVar ChainRead -> TVar RegisteredNamesRead -> Application
metricsApp MetricsEnv {meStore, meProviders, meListedOk, meWebhookAt, meNames, meMonthPassAt, meCreditPassAt, meEndedPassAt} v registered req respond = case pathInfo req of
  ["metrics"] -> only "GET" req respond $ do
    now <- getCurrentTime
    (invoices, badges, (sold, refunded), names) <- withTransaction meStore $ \db ->
      (,,,) <$> openInvoiceCounts db (addUTCTime (negate expiryGrace) now) <*> badgeCounts db now <*> ((,) <$> sales db <*> refunds db) <*> mapM (\ct -> (feeCapOf ct,) <$> namesCounts db) meNames
    times <- ProviderTimes <$> readTVarIO meListedOk <*> readTVarIO meWebhookAt
    passes <- PassTimes <$> readTVarIO meMonthPassAt <*> readTVarIO meCreditPassAt <*> readTVarIO meEndedPassAt
    chain <- readTVarIO v
    counted <- readTVarIO registered
    let text = serviceText meProviders invoices badges times <> salesText now sold <> refundsText now refunded <> foldMap (\(cap, n) -> namesText cap n chain passes <> registeredNamesText counted) names
    respond $ responseLBS status200 [(hContentType, "text/plain; version=0.0.4; charset=utf-8")] $ LB.fromStrict $ encodeUtf8 text
  _ -> respond notFound

feeCapOf :: Contracts -> Word64
feeCapOf = cMaxFeePerGas . ccConfig . ctChain

runMetrics :: ListenerConfig -> Int -> MetricsEnv -> IO ()
runMetrics lc port env@MetricsEnv {meNames, meReport} = do
  v <- newTVarIO noChainRead
  registered <- newTVarIO noRegisteredNamesRead
  let serve = Warp.runSettings (Warp.setPort port . Warp.setHost (fromString metricsHost) $ webSettings lc) (metricsApp env v registered)
      failed e = do
        let message = "store metrics: the listener on port " <> tshow port <> " failed, and the service runs on without it: " <> tshow e
        logError message
        meReport message
  raceAny_ $ ((serve `catchOwn'` failed) >> forever (threadDelay maxBound)) : concat [[runChainReads ns v, runRegisteredNames ns registered] | Just ns <- [meNames]]
