{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}

module StoreService.Providers.BTCPay
  ( btcpayProvider,
    btcMethodId,
    xmrMethodId,
    minorToDecimal,
    BTCPayStatus (..),
    BTCPayPaymentStatus (..),
    AdditionalStatus (..),
    paymentMethodsSignal,
    listSignals,
    verifyBTCPaySig,
    listPageSize,
    maxListPages,
  )
where

import StoreService.Catalog (catalogCurrency)
import StoreService.Config (BTCPayConfig (..), NodeConfig, SpeedPolicy (..))
import StoreService.Providers.BitcoinNode (payerHashes)
import StoreService.Sanctions (ListedHash)
import StoreService.Providers
  ( Confirmation (..),
    CryptoReceived (..),
    ListPass (..),
    OrderDraft (..),
    PaymentSignal (..),
    Provider (..),
    ProviderError (..),
    ProviderInvoice (..),
    Funded (..),
    Rate (..),
    Received (..),
    Uncreditable (..),
    decodeAnswer,
    minorDecimal,
    objectId,
    providerCall,
    providerErrorText,
    settleWindow,
    unitDecimals,
    WebhookError (..),
    WebhookEvent (..),
  )
import Control.Logger.Simple (logError, logNote, logWarn)
import Control.Monad (unless, when, (<=<))
import Crypto.Hash (Digest, SHA256)
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import qualified Data.Aeson as J
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.TH as JQ
import qualified Data.Aeson.Types as JT
import Data.ByteArray (constEq)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as LB
import Data.Char (toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.List (find)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Scientific (FPFormat (Fixed), Scientific, base10Exponent, formatScientific, scientific, toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Clock.System (systemSeconds, utcToSystemTime)
import Data.Word (Word32)
import Network.HTTP.Client (Manager, Request (..), RequestBody (..))
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (Header, HeaderName, Method, Query, methodGet, methodPost, renderQuery, urlEncode)
import Simplex.Chat.PaymentService.Types
  ( CryptoCurrency (..),
    CurrencyAmount (..),
    PaymentProvider (..),
    ServicePaymentDestination (..),
    ServicePaymentMethod (..),
  )
import Simplex.Messaging.Encoding.String (TextEncoding (..))
import Simplex.Messaging.Parsers (defaultJSON)
import Simplex.Messaging.Util (safeDecodeUtf8, tshow)

data BTCPayStatus = BSNew | BSProcessing | BSSettled | BSExpired | BSInvalid | BSUnknown Text
  deriving (Eq, Show)

data BTCPayPaymentStatus = BPInvalid | BPProcessing | BPSettled | BPUnknown Text
  deriving (Eq, Show)

data AdditionalStatus = ASNone | ASPaidLate | ASPaidPartial | ASPaidOver | ASMarked | ASInvalid | ASUnknown Text
  deriving (Eq, Show)

$(JQ.deriveFromJSON (defaultJSON {J.sumEncoding = J.UntaggedValue, J.constructorTagModifier = drop 2}) ''BTCPayStatus)

$(JQ.deriveFromJSON (defaultJSON {J.sumEncoding = J.UntaggedValue, J.constructorTagModifier = drop 2}) ''BTCPayPaymentStatus)

$(JQ.deriveFromJSON (defaultJSON {J.sumEncoding = J.UntaggedValue, J.constructorTagModifier = drop 2}) ''AdditionalStatus)

-- Shapes cited from BTCPay Server v2.4.5 (https://github.com/btcpayserver/btcpayserver/tree/v2.4.5):
-- - payment methods, GET stores/{storeId}/invoices/{invoiceId}/payment-methods: BTCPayServer.Client/Models/InvoicePaymentMethodDataModel.cs,
--   each method's rate, paymentMethodPaid, due, amount, paymentMethodFee and payments, each payment's id, receivedDate, value, fee and
--   status (Invalid, Processing or Settled), the decimals as strings;
-- - an invoice's checkout.speedPolicy, GET stores/{storeId}/invoices/{invoiceId} and the list: BTCPayServer.Client/Models/InvoiceData.cs,
--   nullable; HighSpeed settles at 0 confirmations, MediumSpeed at 1, LowMediumSpeed at 2, LowSpeed at 6
--   (wwwroot/swagger/v1/swagger.template.json, SpeedPolicy). The Monero plugin (btcpay-monero/btcpayserver-monero-plugin v1.4.0,
--   Plugins/Monero/Services/MoneroListener.cs, ConfirmationsRequired) maps the policies the same way, unless the store sets its own
--   InvoiceSettledConfirmationThreshold, which settles a payment at that many confirmations. Greenfield's payment model
--   (Controllers/GreenField/GreenfieldInvoiceController.cs, ToPaymentModel) carries no payment's confirmations; the method's
--   additionalData (Payments/MoneroLikeOnChainPaymentMethodDetails.cs, camel-cased by Data/BlobSerializer.cs) carries the invoice's
--   invoiceSettledConfirmationThreshold, so a Settled XMR payment shows a confirmation only when it is at least 1;
-- - the store's rates, GET stores/{storeId}/rates?currencyPair=BTC_USD: Controllers/GreenField/GreenfieldStoreRatesController.cs and
--   Models/StoreRateResult.cs, a list of {currencyPair, errors, rate}, rate null when errors is not empty; it needs canviewstoresettings.
btcMethodId, xmrMethodId :: Text
btcMethodId = "BTC-CHAIN"
xmrMethodId = "XMR-CHAIN"

methodCurrencies :: [(Text, CryptoCurrency)]
methodCurrencies = [(btcMethodId, CCBtc), (xmrMethodId, CCXmr)]

knownMethodIds :: [Text]
knownMethodIds = map fst methodCurrencies

-- | The policies that settle a payment only after at least one confirmation.
confirmingPolicies :: [SpeedPolicy]
confirmingPolicies = [MediumSpeed, LowMediumSpeed, LowSpeed]

closedInFullStatuses :: [AdditionalStatus]
closedInFullStatuses = [ASPaidLate, ASPaidOver]

-- The last two are the only events a payment into a closed invoice sends.
actedOnEventTypes :: [Text]
actedOnEventTypes = ["InvoiceProcessing", "InvoiceSettled", "InvoiceExpired", "InvoiceInvalid", "InvoiceReceivedPayment", "InvoicePaymentSettled"]

listPageSize :: Int
listPageSize = 100

-- Caps a server that ignores @take@, so the poller still reaches its expiry sweep.
maxListPages :: Int
maxListPages = 50

pageCapReason :: Text
pageCapReason =
  "btcpay: the list stopped at "
    <> tshow maxListPages
    <> " pages, so any open invoice past the first "
    <> tshow (maxListPages * listPageSize)
    <> " was not read — and will not be read by a later pass either"

minorToDecimal :: CurrencyAmount -> Text
minorToDecimal (CurrencyAmount a) = minorDecimal a

cryptoTarget :: ServicePaymentMethod -> Either ProviderError (Text, CryptoCurrency)
cryptoTarget = \case
  SPMCrypto CCBtc -> Right (btcMethodId, CCBtc)
  SPMCrypto CCXmr -> Right (xmrMethodId, CCXmr)
  SPMCard _ -> Left (ProviderError "btcpay offers no card payment method")

-- BTCPay sends numbers as JSON strings; keep the exact text as sent, plus a decimal to compute with.
data WireNum = WireNum {wnText :: Text, wnValue :: Scientific}
  deriving (Eq, Show)

instance J.FromJSON WireNum where
  parseJSON = \case
    J.String t -> case J.decodeStrict (TE.encodeUtf8 t) of
      Just v | inRange v -> pure WireNum {wnText = t, wnValue = v}
      Just v -> outOfRange v
      Nothing -> fail ("not a decimal number: " <> show t)
    J.Number v
      | inRange v -> pure WireNum {wnText = T.pack (formatScientific Fixed (Just (wireDecimals v)) v), wnValue = v}
      | otherwise -> outOfRange v
    v -> JT.typeMismatch "numeric string" v
    where
      -- Check the exponent before formatting: 1e1000000000 parses but then demands a billion digits.
      inRange v = base10Exponent v >= minExponent && base10Exponent v <= maxExponent
      outOfRange v = fail ("decimal exponent out of range: " <> show (base10Exponent v))

-- Bounds the magnitude only, so no number demands more digits than a machine can hold.
minExponent, maxExponent :: Int
minExponent = -64
maxExponent = 64

wireDecimals :: Scientific -> Int
wireDecimals = max 0 . negate . base10Exponent

additionalStatusText :: AdditionalStatus -> Text
additionalStatusText = \case
  ASNone -> "None"
  ASPaidLate -> "PaidLate"
  ASPaidPartial -> "PaidPartial"
  ASPaidOver -> "PaidOver"
  ASMarked -> "Marked"
  ASInvalid -> "Invalid"
  ASUnknown t -> t

data GInvoice = GInvoice
  { giId :: Text,
    giStatus :: BTCPayStatus,
    giAdditionalStatus :: Maybe AdditionalStatus,
    giSpeedPolicy :: Maybe SpeedPolicy,
    giPaymentMethods :: Maybe [GPaymentMethod]
  }
  deriving (Show)

instance J.FromJSON GInvoice where
  parseJSON = J.withObject "invoice" $ \o ->
    GInvoice
      <$> o J..: "id"
      <*> o J..: "status"
      <*> o J..:? "additionalStatus"
      <*> ((>>= textDecode) <$> (maybe (pure Nothing) (J..:? "speedPolicy") =<< o J..:? "checkout"))
      <*> o J..:? "paymentMethods"

-- totalPaid is not decoded because it counts every method's payment in this currency, so it is non-zero
-- even when this method got nothing.
data GPaymentMethod = GPaymentMethod
  { gpmId :: Text,
    gpmDestination :: Maybe Text,
    gpmAmount :: Maybe WireNum,
    gpmRate :: Maybe WireNum,
    gpmPaid :: Maybe WireNum,
    gpmDue :: Maybe WireNum,
    gpmPayments :: [GPayment],
    gpmSettledThreshold :: Maybe Int
  }
  deriving (Show)

instance J.FromJSON GPaymentMethod where
  parseJSON = J.withObject "payment method" $ \o ->
    GPaymentMethod
      <$> o J..: "paymentMethodId"
      <*> o J..:? "destination"
      <*> o J..:? "amount"
      <*> o J..:? "rate"
      <*> o J..:? "paymentMethodPaid"
      <*> o J..:? "due"
      <*> (fromMaybe [] <$> o J..:? "payments")
      <*> (settledThreshold <$> o J..:? "additionalData")
    where
      -- read leniently: another plugin's additionalData must not fail the read
      settledThreshold = \case
        Just (J.Object d) | Just (J.Number n) <- KM.lookup "invoiceSettledConfirmationThreshold" d -> toBoundedInteger n
        _ -> Nothing

-- | A payment without a value is read, and only its units cannot be counted.
data GPayment = GPayment
  { gpStatus :: BTCPayPaymentStatus,
    gpReceivedDate :: WireNum,
    gpValue :: Maybe WireNum,
    gpId :: Maybe Text
  }
  deriving (Show)

instance J.FromJSON GPayment where
  parseJSON = J.withObject "payment" $ \o ->
    GPayment <$> o J..: "status" <*> o J..: "receivedDate" <*> o J..:? "value" <*> o J..:? "id"

data GRate = GRate
  { grPair :: Text,
    grErrors :: [Text],
    grRate :: Maybe WireNum
  }

instance J.FromJSON GRate where
  parseJSON = J.withObject "store rate" $ \o ->
    GRate <$> o J..: "currencyPair" <*> (fromMaybe [] <$> o J..:? "errors") <*> o J..:? "rate"

newtype GCreated = GCreated {gcId :: Text}
  deriving (Show)

instance J.FromJSON GCreated where
  parseJSON = J.withObject "created invoice" $ \o -> GCreated <$> o J..: "id"

data GStoreMethod = GStoreMethod {gsmId :: Text, gsmEnabled :: Bool}
  deriving (Show)

instance J.FromJSON GStoreMethod where
  parseJSON = J.withObject "store payment method" $ \o -> GStoreMethod <$> o J..: "paymentMethodId" <*> o J..:? "enabled" J..!= True

newtype GServerInfo = GServerInfo {gsiSyncStatus :: [GSyncStatus]}

data GSyncStatus = GSyncStatus {gssMethodId :: Text, gssAvailable :: Bool, gssSynced :: Maybe Bool}

instance J.FromJSON GServerInfo where
  parseJSON = J.withObject "server info" $ \o -> GServerInfo . mapMaybe (JT.parseMaybe syncStatus) . fromMaybe [] <$> o J..:? "syncStatus"
    where
      syncStatus = J.withObject "sync status" $ \s -> do
        gssMethodId <- s J..: "paymentMethodId"
        gssAvailable <- s J..: "available"
        gssSynced <- maybe (pure Nothing) (J.withObject "summary" (J..:? "synced")) =<< s J..:? "summary"
        pure GSyncStatus {gssMethodId, gssAvailable, gssSynced}

data GEvent = GEvent {geType :: Text, geInvoiceId :: Text}
  deriving (Show)

instance J.FromJSON GEvent where
  parseJSON = J.withObject "webhook event" $ \o -> GEvent <$> o J..: "type" <*> o J..: "invoiceId"

data BTCPayEnv = BTCPayEnv {beCfg :: BTCPayConfig, beManager :: Manager, beMethodFacts :: IORef [Text]}

btcpayProvider :: BTCPayConfig -> IO Provider
btcpayProvider cfg = do
  beManager <- newTlsManager
  beMethodFacts <- newIORef []
  let env = BTCPayEnv {beCfg = cfg, beManager, beMethodFacts}
  logStoreMethods env
  pure
    Provider
      { pProvider = PPCrypto,
        pCreateInvoice = createInvoice env,
        pReadInvoice = readInvoice env,
        pCancelInvoice = cancelInvoice env,
        pListOpen = listOpen env,
        pCurrentRate = Just (currentRate env),
        pVerifyWebhook = \_ hdrs body -> fmap WEPayment <$> verifyBTCPaySig (bWebhookSecret cfg) hdrs body,
        pPayers = invoicePayers env <$> bNode cfg,
        pMethodsNow = methodsNow env
      }

invoicePayers :: BTCPayEnv -> NodeConfig -> Text -> UTCTime -> IO (Either ProviderError (Maybe [ListedHash]))
invoicePayers env@BTCPayEnv {beCfg, beManager} node ref since =
  greenfield env what methodGet ["invoices", ref, "payment-methods"] [] Nothing >>= \case
    Left e -> pure (Left e)
    Right body -> case findMethod what ref btcMethodId body of
      Left e -> pure (Left e)
      Right GPaymentMethod {gpmPayments} -> case mapM gpId gpmPayments of
        Just ids@(_ : _) -> payerHashes beManager (bTimeoutMicros beCfg) node since [fst (T.breakOn "-" i) | i <- ids]
        Just [] -> pure $ Left $ ProviderError $ what <> " " <> ref <> ": BTCPay lists no payment"
        Nothing -> pure $ Left $ ProviderError $ what <> " " <> ref <> ": BTCPay lists a payment without an id"
  where
    what = "read the payers of invoice"

-- onlyEnabled returns only enabled methods, so the boot log shows what the store can actually use.
logStoreMethods :: BTCPayEnv -> IO ()
logStoreMethods env@BTCPayEnv {beCfg} =
  enabledMethods env >>= \case
    Left e -> do
      logWarn ("btcpay: could not read the payment methods of store " <> bStoreId beCfg <> ": " <> providerErrorText e)
      logNote ("btcpay: this build offers " <> T.intercalate ", " knownMethodIds)
    Right enabled -> do
      let missing = filter (`notElem` enabled) knownMethodIds
      logNote ("btcpay: store " <> bStoreId beCfg <> " has enabled " <> T.intercalate ", " enabled)
      unless (null missing) $
        logError $
          "btcpay: this build offers "
            <> T.intercalate ", " missing
            <> ", which the store has not enabled; every checkout on those will be refused"

enabledMethods :: BTCPayEnv -> IO (Either ProviderError [Text])
enabledMethods env = fmap (map gsmId . filter gsmEnabled) <$> storeMethods env

storeMethods :: BTCPayEnv -> IO (Either ProviderError [GStoreMethod])
storeMethods env = (>>= decodeAnswer what) <$> greenfield env what methodGet ["payment-methods"] [("onlyEnabled", Just "true")] Nothing
  where
    what = "read store payment methods"

methodsNow :: BTCPayEnv -> IO (Either ProviderError [ServicePaymentMethod])
methodsNow env@BTCPayEnv {beMethodFacts} = do
  stored <- storeMethods env
  synced <- (>>= decodeAnswer what) <$> greenfieldAt env what methodGet ["server", "info"] [] Nothing
  case (,) <$> stored <*> synced of
    Left e -> pure $ Left e
    Right (methods, GServerInfo {gsiSyncStatus}) -> do
      let checked = [(methodId, cc, gsmEnabled <$> find ((== methodId) . gsmId) methods, find ((== methodId) . gssMethodId) gsiSyncStatus) | (methodId, cc) <- methodCurrencies]
          listed (_, _, enabled, status) = enabled == Just True && all (\GSyncStatus {gssAvailable, gssSynced} -> gssAvailable && gssSynced /= Just False) status
          facts = [methodId <> ": enabled " <> fact enabled <> ", available " <> fact (gssAvailable <$> status) <> ", synced " <> fact (gssSynced =<< status) <> if listed c then ", listed" else ", unlisted" | c@(methodId, _, enabled, status) <- checked]
      changed <- atomicModifyIORef' beMethodFacts $ \was -> (facts, was /= facts)
      when changed $ logNote ("btcpay: the method check reads " <> T.intercalate "; " facts)
      pure $ Right [SPMCrypto cc | c@(_, cc, _, _) <- checked, listed c]
  where
    what = "read server info"
    fact = maybe "absent" (T.toLower . tshow)

createInvoice :: BTCPayEnv -> ServicePaymentMethod -> OrderDraft -> IO (Either ProviderError ProviderInvoice)
createInvoice env@BTCPayEnv {beCfg} spm OrderDraft {odAmount, odCurrency, odReference} =
  case cryptoTarget spm of
    Left e -> pure (Left e)
    Right (methodId, cc) -> do
      created <- greenfield checkout what methodPost ["invoices"] [] (Just (body methodId))
      case created >>= decodeAnswer what of
        Left e -> do
          logWarn ("btcpay: the failed request was " <> safeDecodeUtf8 (LB.toStrict (J.encode (body methodId))) <> " -- " <> providerErrorText e)
          pure (Left e)
        Right GCreated {gcId} -> do
          ms <- greenfield checkout what methodGet ["invoices", gcId, "payment-methods"] [] Nothing
          either (cancelCreated gcId) (pure . Right) (ms >>= destination methodId cc gcId)
  where
    what = "create invoice"
    checkout = env {beCfg = beCfg {bTimeoutMicros = bCheckoutTimeoutMicros beCfg}}
    cancelCreated ref e = do
      cancelled <- cancelInvoice env ref
      pure $ Left $ ProviderError $ providerErrorText e <> "; invoice " <> ref <> either (\c -> " is left open, as its cancel failed: " <> providerErrorText c) (const " is cancelled") cancelled
    body methodId =
      J.object
        [ "amount" J..= minorToDecimal odAmount,
          "currency" J..= T.toUpper odCurrency,
          "metadata" J..= J.object ["orderId" J..= odReference],
          "checkout"
            J..= J.object
              [ -- the listener derives the row's expires_at from this same key
                "expirationMinutes" J..= bExpiryMinutes beCfg,
                "speedPolicy" J..= textEncode (bSpeedPolicy beCfg),
                "paymentTolerance" J..= bPaymentTolerance beCfg,
                "paymentMethods" J..= [methodId]
              ]
        ]
    destination methodId cc ref ms = do
      m <- findMethod what ref methodId ms
      addr <- required "destination" (gpmDestination m)
      payable <- required "amount" (gpmAmount m)
      pure
        ProviderInvoice
          { piProviderRef = ref,
            piDestination = SPDCrypto cc addr (wnText payable)
          }
      where
        required field =
          maybe (Left (ProviderError (what <> ": " <> methodId <> " on invoice " <> ref <> " has no " <> field))) Right

-- | Needs the API key's canmodifyinvoices permission, which the read and create calls do not.
cancelInvoice :: BTCPayEnv -> Text -> IO (Either ProviderError ())
cancelInvoice env ref =
  fmap (fmap (const ())) $ greenfield env what methodPost ["invoices", ref, "status"] [] (Just body)
  where
    what = "cancel invoice"
    -- Invalid, not Archive: archiving only hides the invoice, and BTCPay keeps crediting
    -- payments to it
    body = J.object ["status" J..= ("Invalid" :: Text)]

readInvoice :: BTCPayEnv -> Text -> IO (Either ProviderError (Maybe PaymentSignal))
readInvoice env ref = do
  inv <- greenfield env what methodGet ["invoices", ref] [] Nothing
  case inv >>= decodeAnswer what of
    Left e -> pure (Left e)
    Right GInvoice {giStatus, giAdditionalStatus, giSpeedPolicy} -> do
      logAdditionalStatus ref giAdditionalStatus
      ms <- greenfield env what methodGet ["invoices", ref, "payment-methods"] [] Nothing
      now <- getCurrentTime
      pure (ms >>= paymentMethodsSignal now ref giStatus giAdditionalStatus giSpeedPolicy)
  where
    what = "read invoice"

listOpen :: BTCPayEnv -> IO (Either ProviderError ListPass)
listOpen env@BTCPayEnv {beCfg} = do
  now <- getCurrentTime
  let oldest = addUTCTime (negate (settleWindow + fromIntegral (60 * bExpiryMinutes beCfg))) now
  fetch now (B8.pack (show (systemSeconds $ utcToSystemTime oldest))) 0 maxListPages (ListPass {lpMoved = [], lpSkipped = []})
  where
    query startDate skip =
      [ ("includePaymentMethods", Just "true"),
        ("startDate", Just startDate),
        ("take", Just (B8.pack (show listPageSize))),
        ("skip", Just (B8.pack (show skip)))
      ]
    fetch :: UTCTime -> B.ByteString -> Int -> Int -> ListPass -> IO (Either ProviderError ListPass)
    fetch now startDate skip pagesLeft acc
      | pagesLeft <= 0 = pure (Right acc {lpSkipped = lpSkipped acc <> [(Nothing, pageCapReason)]})
      | otherwise = do
          listed <- greenfield env listWhat methodGet ["invoices"] (query startDate skip) Nothing
          case listed >>= decodeAnswer listWhat of
            Left e -> pure (Left e)
            Right invs -> case invoicesPass now invs of
              Left e -> pure (Left e)
              Right pass
                | length invs < listPageSize -> pure (Right (merge acc pass))
                | otherwise -> fetch now startDate (skip + listPageSize) (pagesLeft - 1) (merge acc pass)
    merge a b = ListPass {lpMoved = lpMoved a <> lpMoved b, lpSkipped = lpSkipped a <> lpSkipped b}

listWhat :: Text
listWhat = "list invoices"

listSignals :: UTCTime -> LB.ByteString -> Either ProviderError ListPass
listSignals now body = decodeAnswer listWhat body >>= invoicesPass now

-- When paymentMethods is absent or null the pass fails, because that means includePaymentMethods was ignored, and a
-- skip would report a healthy empty pass. Every other unreadable invoice is skipped, not failed.
invoicesPass :: UTCTime -> [J.Value] -> Either ProviderError ListPass
invoicesPass now invs = foldr add (Right ListPass {lpMoved = [], lpSkipped = []}) invs
  where
    add _ (Left e) = Left e
    add v (Right pass) = case J.fromJSON v of
      J.Error e -> Right pass {lpSkipped = (objectId v, T.pack e) : lpSkipped pass}
      J.Success gi -> addInvoice gi pass
    addInvoice GInvoice {giId, giStatus, giAdditionalStatus, giSpeedPolicy, giPaymentMethods} pass = case giPaymentMethods of
      Nothing ->
        Left . ProviderError $
          listWhat <> ": invoice " <> giId <> " carries no paymentMethods, so includePaymentMethods was not honoured"
      Just ms -> case invoiceSignal now giId giStatus giAdditionalStatus giSpeedPolicy ms of
        Left e -> Right pass {lpSkipped = (Just giId, providerErrorText e) : lpSkipped pass}
        Right Nothing -> Right pass
        Right (Just sig) -> Right pass {lpMoved = (giId, sig) : lpMoved pass}

logAdditionalStatus :: Text -> Maybe AdditionalStatus -> IO ()
logAdditionalStatus ref = \case
  Just s | s /= ASNone -> logNote ("btcpay: invoice " <> ref <> " additionalStatus " <> additionalStatusText s)
  _ -> pure ()

paymentMethodsSignal :: UTCTime -> Text -> BTCPayStatus -> Maybe AdditionalStatus -> Maybe SpeedPolicy -> LB.ByteString -> Either ProviderError (Maybe PaymentSignal)
paymentMethodsSignal now ref status additional policy body =
  decodeAnswer "read invoice" body >>= invoiceSignal now ref status additional policy

-- Complete is the old API's status name and never matches, so it has no case here.
invoiceSignal :: UTCTime -> Text -> BTCPayStatus -> Maybe AdditionalStatus -> Maybe SpeedPolicy -> [GPaymentMethod] -> Either ProviderError (Maybe PaymentSignal)
invoiceSignal now ref status additional policy ms = do
  (m@GPaymentMethod {gpmAmount, gpmRate, gpmPaid, gpmDue, gpmPayments, gpmSettledThreshold}, cc) <- chooseMethod ref ms
  rate <- positive =<< priced "rate" gpmRate
  paid <- priced "paymentMethodPaid" gpmPaid
  let decimals = unitDecimals cc
      confirming = maybe False (`elem` confirmingPolicies) policy
      shown = cc /= CCXmr || maybe False (>= 1) gpmSettledThreshold
      crypto = receivedOf decimals confirming shown (status == BSSettled) rate paid gpmAmount gpmDue gpmPayments
      received = RCrypto crypto
      -- BTCPay never settles an invoice it has closed, so only its additional status tells that the whole amount reached it.
      -- Its paid amount counts unconfirmed payments too, so a due at 0 or less does not.
      closedFunded = if maybe False (`elem` closedInFullStatuses) additional then PaidInFull else PaidInPart
  case status of
    BSSettled -> Right (Just (SigSettled received (fromMaybe now (latestSettledAt m))))
    BSProcessing -> Right (Just (SigFunded received PaidInFull))
    BSExpired -> Right (Just (SigClosed received closedFunded))
    BSInvalid -> Right (Just (SigClosed received closedFunded))
    BSNew -> Right (SigFunded received PaidInPart <$ crPaid crypto)
    BSUnknown other -> Left (ProviderError ("btcpay invoice " <> ref <> ": unknown status " <> other))
  where
    priced field =
      maybe (Left (ProviderError ("btcpay invoice " <> ref <> ": its payment method carries no " <> field))) Right
    positive WireNum {wnText, wnValue}
      | wnValue > 0 = Right Rate {rateText = wnText, rateValue = wnValue}
      | otherwise = Left (ProviderError ("btcpay invoice " <> ref <> ": its rate " <> wnText <> " is not above 0"))

chooseMethod :: Text -> [GPaymentMethod] -> Either ProviderError (GPaymentMethod, CryptoCurrency)
chooseMethod ref ms = case [(m, cc) | m <- ms, Just cc <- [lookup (gpmId m) methodCurrencies]] of
  known : _ -> Right known
  [] ->
    Left . ProviderError $
      "btcpay invoice "
        <> ref
        <> ": no known payment method in ["
        <> T.intercalate ", " (map gpmId ms)
        <> "]; this build knows "
        <> T.intercalate ", " knownMethodIds

findMethod :: Text -> Text -> Text -> LB.ByteString -> Either ProviderError GPaymentMethod
findMethod what ref methodId body = do
  ms <- decodeAnswer what body
  case find ((methodId ==) . gpmId) ms of
    Just m -> Right m
    Nothing ->
      Left . ProviderError $
        what
          <> ": invoice "
          <> ref
          <> " offers no "
          <> methodId
          <> ", only ["
          <> T.intercalate ", " (map gpmId ms)
          <> "]"

-- | The confirmed crypto shares paymentMethodPaid's basis, whatever it nets out: all of it once every payment is Settled, or the
-- invoice is with none Processing, else the Settled payments' value capped at it. A Settled invoice can still hold a Processing extra.
-- An amount with a non-zero digit past its unit leaves every figure in units out.
-- The invoiced units are the method's amount, with the network fee BTCPay adds to it.
receivedOf :: Int -> Bool -> Bool -> Bool -> Rate -> WireNum -> Maybe WireNum -> Maybe WireNum -> [GPayment] -> CryptoReceived
receivedOf decimals confirming shown invoiceSettled rate paid invoiced due payments =
  CryptoReceived
    { crAmount = toMinorUnits (wnValue paid * rateValue rate),
      crPaid = if wnValue paid > 0 then Just (wnText paid) else Nothing,
      crDue = nonNegative <$> due,
      crUnits = fst <$> counted,
      crInvoicedUnits = toUnits . wnValue =<< invoiced,
      crRate = rate,
      crConfirmation = case counted of
        Nothing -> Uncreditable UCUncounted
        Just (_, confirmed)
          | not confirming -> Uncreditable UCHighSpeed
          | not shown -> Uncreditable UCNoConfirmationShown
          | otherwise -> CryptoConfirmed confirmed (toMinorUnits (scientific (toInteger confirmed) (negate decimals) * rateValue rate))
    }
  where
    -- an overpaid invoice's due is below 0, and nothing is owed on it
    nonNegative WireNum {wnText, wnValue} = if wnValue < 0 then "0" else wnText
    settled = filter ((== BPSettled) . gpStatus) payments
    allSettled = (invoiceSettled && not (any ((== BPProcessing) . gpStatus) payments)) || (not (null payments) && length settled == length payments)
    counted = do
      paidUnits <- toUnits (wnValue paid)
      settledUnits <- mapM (toUnits . wnValue <=< gpValue) settled
      pure (paidUnits, if allSettled then paidUnits else fromInteger (min (toInteger paidUnits) (sum (map toInteger settledUnits))))
    toUnits v
      | v < 0 = Nothing
      | otherwise = toBoundedInteger (v * scientific 1 decimals) :: Maybe Int64

-- | Of the coin against the catalog's currency, as the invoices are priced, so it compares with an invoice's rate.
currentRate :: BTCPayEnv -> CryptoCurrency -> IO (Either ProviderError Rate)
currentRate env cc = (>>= rateOf) <$> greenfield env what methodGet ["rates"] [("currencyPair", Just (TE.encodeUtf8 pair))] Nothing
  where
    what = "read rate " <> pair
    pair = coinCode <> "_" <> T.toUpper catalogCurrency
    coinCode = case cc of
      CCBtc -> "BTC"
      CCXmr -> "XMR"
    rateOf body = do
      rates :: [GRate] <- decodeAnswer what body
      GRate {grErrors, grRate} <- maybe (failed "the answer has no such pair") Right (find ((== pair) . grPair) rates)
      unless (null grErrors) $ failed (T.intercalate "; " grErrors)
      WireNum {wnText, wnValue} <- maybe (failed "no rate") Right grRate
      if wnValue > 0 then Right Rate {rateText = wnText, rateValue = wnValue} else failed ("the rate " <> wnText <> " is not above 0")
    failed e = Left (ProviderError (what <> ": " <> e))

-- Clamp stops a wildly wrong figure wrapping Word32 and coming out small.
toMinorUnits :: Scientific -> CurrencyAmount
toMinorUnits s = CurrencyAmount (fromInteger (max 0 (min largestAmount (round (s * 100)))))
  where
    largestAmount = toInteger (maxBound :: Word32)

latestSettledAt :: GPaymentMethod -> Maybe UTCTime
latestSettledAt GPaymentMethod {gpmPayments} = case mapMaybe settledAt gpmPayments of
  [] -> Nothing
  ts -> Just (posixSecondsToUTCTime (maximum ts))
  where
    settledAt GPayment {gpStatus, gpReceivedDate}
      | gpStatus == BPSettled = Just (fromRational (toRational (wnValue gpReceivedDate)))
      | otherwise = Nothing

sigHeaderName :: HeaderName
sigHeaderName = "BTCPay-Sig"

sigPrefix :: B.ByteString
sigPrefix = "sha256="

-- Constant-time, over the bytes as they arrived: BTCPay indents its payload, so re-encoding would not match.
verifyBTCPaySig :: Text -> [Header] -> B.ByteString -> Either WebhookError (Maybe Text)
verifyBTCPaySig secret hdrs body = do
  provided <- note "missing BTCPay-Sig header" (lookup sigHeaderName hdrs)
  hex <- note "BTCPay-Sig is not sha256=<hex>" (B.stripPrefix sigPrefix provided)
  given <- case convertFromBase Base16 (B8.map toLower hex) of
    Right (bs :: B.ByteString) -> Right bs
    Left (_ :: String) -> Left (WebhookError "BTCPay-Sig is not hex")
  if constEq expected given
    then Right actedOn
    else Left (WebhookError "BTCPay-Sig does not verify")
  where
    expected :: Digest SHA256
    expected = hmacGetDigest (hmac (TE.encodeUtf8 secret) body :: HMAC SHA256)
    note e = maybe (Left (WebhookError e)) Right
    actedOn = do
      GEvent {geType, geInvoiceId} <- J.decodeStrict' body
      if geType `elem` actedOnEventTypes then Just geInvoiceId else Nothing

greenfield :: BTCPayEnv -> Text -> Method -> [Text] -> Query -> Maybe J.Value -> IO (Either ProviderError LB.ByteString)
greenfield env what verb segments = greenfieldAt env what verb ("stores" : bStoreId (beCfg env) : segments)

greenfieldAt :: BTCPayEnv -> Text -> Method -> [Text] -> Query -> Maybe J.Value -> IO (Either ProviderError LB.ByteString)
greenfieldAt BTCPayEnv {beCfg, beManager} what verb segments query body =
  snd <$> providerCall beManager (bTimeoutMicros beCfg) what url asked
  where
    asked req =
      req
        { method = verb,
          requestHeaders =
            [ ("Authorization", "token " <> TE.encodeUtf8 (bApiKey beCfg)),
              ("Accept", "application/json"),
              ("Content-Type", "application/json")
            ],
          requestBody = RequestBodyLBS (maybe LB.empty J.encode body)
        }
    url =
      T.dropWhileEnd (== '/') (bHost beCfg)
        <> "/api/v1/"
        <> T.intercalate "/" (map escape segments)
        <> TE.decodeUtf8 (renderQuery True query)
    escape = TE.decodeUtf8 . urlEncode False . TE.encodeUtf8
