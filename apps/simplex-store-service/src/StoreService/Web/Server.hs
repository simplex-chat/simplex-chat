{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module StoreService.Web.Server
  ( WebEnv (..),
    newWebEnv,
    maxWebhookBytes,
    refusalLogLimit,
    webApp,
    webListeners,
    webSettings,
    runWebListeners,
    warnIfNamesSiteIsExposed,
    checkSiteDirs,
  )
where

import StoreService.Catalog (PricedOffer (..), priceOffer)
import StoreService.Config (ChainConfig (..), ListenerConfig (..), NamesConfig (..), SaleConfig (..), ServiceConfig (..), StripeConfig (..), isLoopbackHost)
import StoreService.Names.Balances (reverseOrder, warnOfFraud)
import StoreService.Names.Env (NamesEnv)
import StoreService.Names.Orders (OrdersEnv (..), noteRead, ordersEnv, sentFields)
import StoreService.Names.Phases (RegistrationId, awaitChange)
import StoreService.Names.Registration (tldLabel)
import StoreService.Names.Sale (SaleState (..), presaleStart, saleOpen)
import StoreService.Names.Store (NamePhase (..), NameRegistrationOrder (..), getSaleOn, namePhase, phaseCount)
import StoreService.Names.View (NameRefusal (..), lapseMoment, registrationVersion)
import StoreService.Orders (RegistrationChanged (..), cancelOpenInvoice)
import StoreService.Poller (ReadHints, queueReadHint)
import StoreService.Providers (OrderDraft (..), Provider (..), ProviderInvoice (..), WebhookError (..), WebhookEvent (..), providerErrorText, providerNamed)
import StoreService.Store.Invoices (CreateError (..), InvoiceKind (..), InvoicePayment (..), InvoiceProduct (..), InvoiceRow (..), NewInvoice (..), byKind, codeHashExists, createInvoiceRows, currentSecond, getInvoice, getInvoiceByProviderRef, newInvoiceId, paymentHolds, productKind, readCatalogRows, truncateToSecond)
import StoreService.Waiters (Seen, Waiters, awaitStatus)
import StoreService.Web.Http
import StoreService.Web.Names (NameCommand (..), nameCheckApp, nameRequest, namesApp, namesRoutes, sessionHandler)
import StoreService.Web.Names.Orders (Requester (..), codeOrderHandler, legacyNameInvoiceHandler, nameInvoiceHandler, nameInvoiceView, ownedRegistration, refusalAnswer, refusalResponse, refused, sendAnswer)
import StoreService.Web.Names.Owner (findHandler, selectNameHandler)
import StoreService.Web.Names.Registration (cancelWaitingHandler, heldFor, registrationChanged, registrationHandler, retryHandler, revealHandler, versionParam)
import Control.Concurrent.Async (race)
import Control.Concurrent.STM (atomically, readTVarIO)
import qualified Control.Exception as E
import Control.Logger.Simple (logError, logNote, logWarn)
import Control.Monad (filterM, void, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.TH as JQ
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LB
import Data.Char (toLower)
import Data.Functor ((<&>))
import Data.Int (Int64)
import Data.List (isPrefixOf)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8')
import Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Clock.System (systemSeconds, utcToSystemTime)
import Data.Word (Word64, Word8)
import Network.HTTP.Types (Header, Status, hCacheControl, hContentType, status200, status400, status409, status413, status500)
import Network.Wai
import qualified Network.Wai.Handler.Warp as Warp
import Simplex.Chat.Badges (BadgeType)
import Simplex.Chat.Badges.Types (BadgeOfferId (..), BadgePriceId (..))
import Simplex.Chat.PaymentService.Types (CardProvider (..), CryptoCurrency (..), InvoiceId (..), InvoiceStatus (..), PaymentProvider (..), ServicePaymentDestination (..), ServicePaymentMethod (..))
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import Simplex.Messaging.Encoding.String (textDecode, textEncode)
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Parsers (defaultJSON)
import Simplex.Messaging.SystemTime (RoundedSystemTime (..), SystemSeconds, roundedToUTCTime)
import Simplex.Messaging.TMap (TMap)
import qualified Simplex.Messaging.TMap as TM
import Simplex.Messaging.Util (catchOwn', raceAny_, tshow, ($>>=))
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist)
import System.FilePath (pathSeparator, takeExtension, (</>))

data SiteConfig = SiteConfig
  { stripePublishableKey :: Maybe Text,
    names :: Maybe NamesSite
  }

data NamesSite = NamesSite
  { codesOnly :: Bool,
    chainId :: Word64,
    resolver :: Address,
    sponsor :: Address,
    tld :: Text,
    termStart :: SystemSeconds,
    sale :: Maybe SaleView,
    stripePublishableKey :: Maybe Text,
    methods :: [ServicePaymentMethod]
  }

data SaleView = SaleView
  { presaleAt :: SystemSeconds,
    opensAt :: SystemSeconds,
    open :: Bool,
    waiting :: Int
  }

$(JQ.deriveToJSON defaultJSON ''SaleView)

$(JQ.deriveToJSON defaultJSON ''NamesSite)

$(JQ.deriveToJSON J.defaultOptions ''SiteConfig)

data WebEnv = WebEnv
  { weStore :: DBStore,
    weConfig :: ServiceConfig,
    weWaiters :: Waiters,
    weProviders :: [Provider],
    weNameProviders :: [Provider],
    weHoldMicros :: Int,
    weHints :: ReadHints,
    weHttp :: HttpEnv,
    -- | @Nothing@ when the ini has no @[names]@ section.
    weNames :: Maybe NamesEnv,
    -- | The name orders' part of weNames, which tests set without a chat controller.
    weOrders :: Maybe OrdersEnv,
    -- | When each provider last delivered a webhook that verified.
    weWebhookAt :: TMap (InvoiceKind, PaymentProvider) UTCTime
  }

newWebEnv :: DBStore -> ServiceConfig -> Waiters -> ReadHints -> [Provider] -> [Provider] -> Maybe NamesEnv -> IO WebEnv
newWebEnv weStore weConfig weWaiters weHints weProviders weNameProviders weNames = do
  weHttp <- newHttpEnv lc
  weWebhookAt <- TM.emptyIO
  pure WebEnv {weStore, weConfig, weWaiters, weProviders, weNameProviders, weHoldMicros = holdMicros, weHints, weHttp, weNames, weOrders = ordersEnv <$> weNames, weWebhookAt}
  where
    lc = listener weConfig

listenerConfig :: WebEnv -> ListenerConfig
listenerConfig WebEnv {weConfig} = listener weConfig

kindProviders :: WebEnv -> InvoiceKind -> [Provider]
kindProviders WebEnv {weProviders, weNameProviders} = byKind weProviders weNameProviders

maxWebhookBytes :: Int
maxWebhookBytes = 64 * 1024

catalogChanged :: Response
catalogChanged = jsonError status400 "catalog_changed"

webhookOk, webhookRefused, webhookTooLarge, webhookFailed :: Response
webhookOk = webhookResponse status200
webhookRefused = webhookResponse status400
webhookTooLarge = webhookResponse status413
webhookFailed = webhookResponse status500

webhookResponse :: Status -> Response
webhookResponse st = responseLBS st [(hCacheControl, "no-store")] ""

-- | The badges port's app.
webApp :: WebEnv -> Application
webApp env = siteApp env (BadgesFiles <$> lBadgesSite (listenerConfig env))

data SiteFiles = BadgesFiles FilePath | NamesFiles FilePath

-- | Every port answers the API and the webhooks, and serves its own site's files.
siteApp :: WebEnv -> Maybe SiteFiles -> Application
siteApp env@WebEnv {weHttp} served req respond = case pathInfo req of
  path | Just site <- served, sitePath path -> only "GET" req respond $ serveSite site path respond
  ["api", "config"] -> only "GET" req respond $ limited weHttp configLimit req respond $ respond . jsonResponse status200 =<< siteConfig (weStore env) (weOrders env) (weConfig env)
  ["api", "invoice"] -> only "POST" req respond $ limited weHttp createLimit req respond $ createInvoiceHandler env req respond
  ["api", "invoice", iid] -> only "GET" req respond $ limited weHttp readLimit req respond $ readInvoiceHandler env RUnsigned (InvoiceId iid) (invoiceSeen req) respond
  ["api", "invoice", iid, "cancel"] -> only "POST" req respond $ limited weHttp createLimit req respond $ cancelInvoiceHandler env RUnsigned (InvoiceId iid) respond
  ["api", "name", "check"] | Just orders <- weOrders env -> nameCheckApp weHttp orders req respond
  ["api", "session"] | isJust (weOrders env) -> only "POST" req respond $ limited weHttp sessionLimit req respond $ sessionHandler weHttp req respond
  ["api", "names"] | Just orders <- weOrders env -> only "POST" req respond $ limited weHttp namesLimit req respond $ namesHandler env orders req respond
  ["webhooks", "btcpay"] -> only "POST" req respond $ webhookHandler env IKBadge PPCrypto "POST /webhooks/btcpay" req respond
  ["webhooks", "stripe"] -> only "POST" req respond $ webhookHandler env IKBadge PPStripe "POST /webhooks/stripe" req respond
  ["webhooks", "names", "btcpay"] -> only "POST" req respond $ webhookHandler env IKName PPCrypto "POST /webhooks/names/btcpay" req respond
  ["webhooks", "names", "stripe"] -> only "POST" req respond $ webhookHandler env IKName PPStripe "POST /webhooks/names/stripe" req respond
  _ -> fromMaybe (respond notFound) names
  where
    names = weNames env >>= \n -> namesApp weHttp (namesRoutes weHttp n) req respond

-- | The names build keeps files at its root, so every path outside the API and the webhooks is the site's.
sitePath :: [Text] -> Bool
sitePath = \case
  "api" : _ -> False
  "webhooks" : _ -> False
  _ -> True

-- | A @".."@ check would miss separators WAI has already decoded, an absolute path, and a symlink out of the tree.
serveSite :: SiteFiles -> [Text] -> Respond -> IO ResponseReceived
serveSite site path respond =
  resolved >>= \case
    Nothing -> respond notFound
    Just (root, file) -> respond (responseFile status200 (staticHeaders root file) file Nothing)
  where
    resolved = case site of
      BadgesFiles siteDir -> resolveInside siteDir requested
      NamesFiles siteDir -> resolveInside siteDir requested >>= maybe (pageFile siteDir) (pure . Just)
    requested = if null path then ["index.html"] else path
    pageFile siteDir = case path of
      [page] | not (T.any (== '.') page) -> resolveInside siteDir [page <> ".html"]
      _ -> pure Nothing

-- | What the pages read at load: the Stripe publishable key, and what the names page needs of the deployment, which the badges site ignores.
siteConfig :: DBStore -> Maybe OrdersEnv -> ServiceConfig -> IO SiteConfig
siteConfig st orders_ ServiceConfig {names, stripe} = do
  names' <- mapM namesSite names
  pure SiteConfig {stripePublishableKey = sPublishableKey <$> stripe, names = names'}
  where
    namesSite NamesConfig {nCodesOnly, nTLD, nTermStart, nSale, nStripe, nBTCPay, nChain = ChainConfig {cChainId, cResolver, cSponsor}} = do
      sale <- mapM saleView nSale
      let methods = [SPMCard CPStripe | isJust nStripe] <> [SPMCrypto c | isJust nBTCPay, c <- [CCBtc, CCXmr]]
      pure NamesSite {codesOnly = nCodesOnly, chainId = cChainId, resolver = cResolver, sponsor = cSponsor, tld = tldLabel nTLD, termStart = seconds nTermStart, sale, stripePublishableKey = sPublishableKey <$> nStripe, methods}
    saleView sc@SaleConfig {scStart} = do
      now <- maybe getCurrentTime oeNow orders_
      kept <- maybe (pure Nothing) (readTVarIO . ssView . oeSale) orders_
      (saleOn, waiting) <- maybe (withTransaction st $ \db -> (,) <$> getSaleOn db <*> phaseCount db PWaiting) pure kept
      pure SaleView {presaleAt = seconds $ presaleStart sc, opensAt = seconds scStart, open = saleOpen sc saleOn now, waiting}
    seconds = RoundedSystemTime . systemSeconds . utcToSystemTime

resolveInside :: FilePath -> [Text] -> IO (Maybe (FilePath, FilePath))
resolveInside dir segments = either ioFailed id <$> E.try attempt
  where
    -- a NUL byte in the path makes the calls below throw
    ioFailed :: E.IOException -> Maybe (FilePath, FilePath)
    ioFailed _ = Nothing
    attempt :: IO (Maybe (FilePath, FilePath))
    attempt = do
      root <- canonicalizePath dir
      file <- canonicalizePath (foldl (\acc s -> acc </> T.unpack s) root segments)
      exists <- doesFileExist file
      pure $ if exists && inside root file then Just (root, file) else Nothing
    inside :: FilePath -> FilePath -> Bool
    inside root file = (root <> [pathSeparator]) `isPrefixOf` file

-- | The page at @\/@ must not be cached, or a browser would keep asking for assets from a build we no longer have.
staticHeaders :: FilePath -> FilePath -> [Header]
staticHeaders root file =
  [ (hContentType, contentTypeFor file),
    (hCacheControl, if hashedAsset then "public, max-age=31536000, immutable" else "no-cache")
  ]
  where
    -- read off the resolved path, not the request: `/assets/<hash>/%2e%2e/%2e%2e/index.html` resolves to the shell
    hashedAsset = (root </> "assets" <> [pathSeparator]) `isPrefixOf` file

contentTypeFor :: FilePath -> ByteString
contentTypeFor file = case map toLower (takeExtension file) of
  ".html" -> "text/html; charset=utf-8"
  ".css" -> "text/css; charset=utf-8"
  ".js" -> "text/javascript; charset=utf-8"
  ".json" -> "application/json"
  ".webmanifest" -> "application/manifest+json"
  ".svg" -> "image/svg+xml"
  ".png" -> "image/png"
  ".ico" -> "image/vnd.microsoft.icon"
  ".woff2" -> "font/woff2"
  ".txt" -> "text/plain; charset=utf-8"
  _ -> "application/octet-stream"

data InvoiceSeen = InvoiceSeen {wait :: Maybe InvoiceStatus, seenVersion :: Maybe Int64, seenPayment :: Maybe (Text, Bool)}

invoiceSeen :: Request -> InvoiceSeen
invoiceSeen req = InvoiceSeen {wait = waitParam req, seenVersion = versionParam req, seenPayment = paidParam req}

readInvoiceHandler :: WebEnv -> Requester -> InvoiceId -> InvoiceSeen -> Respond -> IO ResponseReceived
readInvoiceHandler env@WebEnv {weStore} requester invId seen@InvoiceSeen {wait, seenPayment} respond =
  getInvoice weStore invId >>= \case
    Nothing -> respond notFound
    Just row@InvoiceRow {irProduct = IPName rid} | Just orders <- weOrders env -> readNameInvoice env orders requester row rid seen respond
    Just row | RUnsigned <- requester -> case holdFor row of
      Nothing -> respondInvoice env row respond
      Just held ->
        -- Settlement publishes after it commits, so the row read below is at least as new as whatever woke us.
        withHoldSlot (weHttp env) (awaitStatus (weWaiters env) invId (readSeen env invId (pure id)) held (weHoldMicros env))
          >>= maybe (respond holdsFull) (const $ respondCurrent env invId respond)
    Just _ -> respond notFound
  where
    holdFor :: InvoiceRow -> Maybe Seen
    holdFor row@InvoiceRow {irStatus} = case wait of
      Just w | w == irStatus, w /= ISPaid, samePayment seenPayment row -> Just (seenOf row)
      _ -> Nothing

-- | A name invoice also holds while its registration's version is seenVersion, a paid one on that alone,
-- except one paid after its order closed, which has nothing more to wait for.
readNameInvoice :: WebEnv -> OrdersEnv -> Requester -> InvoiceRow -> RegistrationId -> InvoiceSeen -> Respond -> IO ResponseReceived
readNameInvoice env@WebEnv {weConfig, weWaiters, weHoldMicros, weHttp} orders@OrdersEnv {oeStore, oeNow, oePhases} requester stored@InvoiceRow {irInvoiceId = invId} rid InvoiceSeen {wait, seenVersion, seenPayment} respond =
  readName orders requester stored rid >>= \case
    Nothing -> respond notFound
    Just (now, row, r) -> case wait of
      Just w | holds w row r -> withHoldSlot weHttp (hold now row r) >>= maybe (respond holdsFull) (const $ respondCurrent env invId respond)
      _ -> respond . jsonResponse status200 =<< nameInvoiceView orders (confirmationsFor weConfig IKName) row r
  where
    holds w row@InvoiceRow {irStatus} NameRegistrationOrder {nrPhase, nrVersion} =
      w == irStatus
        && not (irStatus == ISPaid && namePhase nrPhase `elem` [PUnpaid, PClosed])
        && samePayment seenPayment row
        && maybe (irStatus /= ISPaid) (== nrVersion) seenVersion
    hold now row r = do
      let micros = heldFor weHoldMicros now $ catMaybes [expiryMoment row, lapseMoment r]
          onStatus = awaitStatus weWaiters invId (readSeen env invId (invoiceAt <$> oeNow)) (seenOf row) micros
          onVersion v = awaitChange oePhases rid (registrationVersion oeStore rid) v micros
      case (irStatus row, seenVersion) of
        (ISPaid, Just v) -> void $ onVersion v
        (_, Just v) -> void $ race onStatus (onVersion v)
        (_, Nothing) -> void onStatus

-- | The invoice and its registration as a read now shows them.
readName :: OrdersEnv -> Requester -> InvoiceRow -> RegistrationId -> IO (Maybe (UTCTime, InvoiceRow, NameRegistrationOrder))
readName orders@OrdersEnv {oeStore, oeNow} requester row rid = do
  now <- oeNow
  ownedRegistration orders requester rid >>= traverse (\r -> (now, invoiceAt now row, r) <$ noteRead oeStore now r)

-- | The counter a hold watches starts at zero, so a payment recorded before this request arrived cannot wake it.
samePayment :: Maybe (Text, Bool) -> InvoiceRow -> Bool
samePayment seenPayment row = maybe True (== paymentMark row) seenPayment

seenOf :: InvoiceRow -> Seen
seenOf row@InvoiceRow {irStatus} = (irStatus, paymentMark row)

-- | What a hold compares, read as the answer would show it.
readSeen :: WebEnv -> InvoiceId -> IO (InvoiceRow -> InvoiceRow) -> IO Seen
readSeen WebEnv {weStore} invId reading = do
  readAs <- reading
  maybe (ISOpen, ("", False)) (seenOf . readAs) <$> getInvoice weStore invId

respondCurrent :: WebEnv -> InvoiceId -> Respond -> IO ResponseReceived
respondCurrent env@WebEnv {weStore} invId respond = getInvoice weStore invId >>= maybe (respond notFound) (\row -> respondInvoice env row respond)

respondInvoice :: WebEnv -> InvoiceRow -> Respond -> IO ResponseReceived
respondInvoice env row respond = invoiceViewOf env row >>= respond . either id (jsonResponse status200)

-- | Refused webhook deliveries logged per route in a minute.
refusalLogLimit :: Limit
refusalLogLimit = Limit {lmName = "webhook refusal logs", lmPerMinute = 10}

-- | A badge's view, or a name's with its registration.
invoiceViewOf :: WebEnv -> InvoiceRow -> IO (Either Response J.Value)
invoiceViewOf env@WebEnv {weConfig} row@InvoiceRow {irProviderRef, irProduct} = case irProduct of
  IPBadge badgeType months -> pure $ Right $ badgeInvoiceView (confirmationsFor weConfig IKBadge) badgeType months row
  IPName rid -> case weOrders env of
    Nothing -> Left providerUnavailable <$ namesOff irProviderRef
    Just orders ->
      readName orders RUnsigned row rid >>= \case
        Nothing -> pure $ Left notFound
        Just (_, row', r) -> Right <$> nameInvoiceView orders (confirmationsFor weConfig IKName) row' r

namesOff :: Text -> IO ()
namesOff ref = logError ("invoice " <> ref <> " is a name's, and this service sells no names")

-- | Monero reports a payment as confirming while its figures are zero, so the verdict counts as much as the figure.
paymentMark :: InvoiceRow -> (Text, Bool)
paymentMark InvoiceRow {irPayment} =
  (maybe "" (fromMaybe "" . ipCryptoPaid) irPayment, maybe False ipPaidInFull irPayment)

-- | The provider is cancelled first, because cancelling our record first would leave an address the buyer can still pay into with nothing watching it.
cancelInvoiceHandler :: WebEnv -> Requester -> InvoiceId -> Respond -> IO ResponseReceived
cancelInvoiceHandler env@WebEnv {weStore} requester invId respond =
  getInvoice weStore invId $>>= ownedRow >>= \case
    Nothing -> respond notFound
    Just InvoiceRow {irStatus} | irStatus /= ISOpen -> respond (jsonError status409 "not_open")
    Just row | funded row -> respond (jsonError status409 "funded")
    -- refused before the provider's cancel, since the answer could not show the order
    Just InvoiceRow {irProduct = IPName _, irProviderRef} | Nothing <- weOrders env -> namesOff irProviderRef >> respond providerUnavailable
    Just InvoiceRow {irProvider, irProviderRef, irProduct} -> case providerNamed (kindProviders env (productKind irProduct)) irProvider of
      Nothing -> respond providerUnavailable
      Just Provider {pCancelInvoice} ->
        pCancelInvoice irProviderRef >>= \case
          Left e -> do
            logError $ "cancel order " <> irProviderRef <> ": " <> providerErrorText e
            respond providerUnavailable
          Right () -> finish
  where
    ownedRow row@InvoiceRow {irProduct} = case (requester, irProduct, weOrders env) of
      (RBound _, IPName rid, Just orders) -> (row <$) <$> ownedRegistration orders requester rid
      (RBound _, _, _) -> pure Nothing
      _ -> pure $ Just row
    funded InvoiceRow {irPayment} = maybe False paymentHolds irPayment
    finish = do
      now <- currentSecond
      E.try (cancelOpenInvoice weStore (weWaiters env) (oePhases <$> weOrders env) invId now) >>= \case
        Left (RegistrationChanged rid) -> maybe (pure providerUnavailable) (fmap refusalResponse . (`registrationChanged` rid)) (weOrders env) >>= respond
        Right _ -> respondCurrent env invId respond

namesHandler :: WebEnv -> OrdersEnv -> Request -> Respond -> IO ResponseReceived
namesHandler env@WebEnv {weConfig, weNameProviders, weWaiters, weHttp, weHoldMicros} orders@OrdersEnv {oeNow} req respond =
  oeNow >>= \now ->
    nameRequest weHttp now req >>= \case
      Left refusal -> respond $ refusalResponse refusal
      Right (owner, command) -> case command of
        NCOrder {order, method, price, reveal, testingToken, testingOpensAt} ->
          let testing = (,roundedToUTCTime <$> testingOpensAt) <$> testingToken
           in ordered order $ \fields -> nameInvoiceHandler orders weHttp (checkoutClient weHttp req) weConfig weNameProviders weWaiters owner fields method (fromIntegral price) reveal testing
        NCCodeOrder {order, code, reveal} -> ordered order $ \fields -> codeOrderHandler orders weNameProviders weWaiters owner fields code reveal
        NCFind -> findHandler orders owner >>= sendAnswer respond
        NCReadRegistration {registrationId, seenVersion} -> registrationHandler orders weHttp weHoldMicros (RBound owner) registrationId seenVersion respond
        NCReadInvoice {invoiceId, wait, seenVersion, seenPaid, seenFull} ->
          readInvoiceHandler env (RBound owner) invoiceId InvoiceSeen {wait, seenVersion, seenPayment = (,fromMaybe False seenFull) <$> seenPaid} respond
        NCSelectName {registrationId, order, reveal} -> ordered order $ \fields -> selectNameHandler orders weNameProviders weWaiters registrationId owner (pure $ refusalAnswer NRNotFound) fields reveal
        NCReveal {registrationId, reveal} -> revealHandler orders (RBound owner) registrationId reveal respond
        NCRetry {registrationId} -> retryHandler orders (RBound owner) registrationId respond
        NCCancel {invoiceId} -> cancelInvoiceHandler env (RBound owner) invoiceId respond
        NCCancelWaiting {registrationId} -> cancelWaitingHandler orders (RBound owner) registrationId respond
  where
    ordered sent handle = either (refused "POST /api/names") handle (sentFields sent) >>= sendAnswer respond

paidParam :: Request -> Maybe (Text, Bool)
paidParam req = case lookup "seenPaid" (queryString req) of
  Just raw -> (\seen -> (seen, fullParam)) <$> either (const Nothing) Just (decodeUtf8' (fromMaybe "" raw))
  Nothing -> Nothing
  where
    fullParam = lookup "seenFull" (queryString req) == Just (Just "1")

waitParam :: Request -> Maybe InvoiceStatus
waitParam req = case lookup "wait" (queryString req) of
  Just (Just raw) -> either (const Nothing) textDecode (decodeUtf8' raw)
  _ -> Nothing

badgeInvoiceView :: Maybe Int -> BadgeType -> Word8 -> InvoiceRow -> J.Value
badgeInvoiceView confirmations badgeType months row =
  J.object $ ["badgeType" .= (textEncode badgeType :: Text), "months" .= months] <> invoicePairs confirmations row

data CreateRequest = CreateRequest
  { crPriceId :: BadgePriceId,
    crOfferId :: Maybe BadgeOfferId,
    crMethod :: ServicePaymentMethod,
    crCodeHash :: ByteString
  }

-- | A name order carries its kind and a sealed name code, so it alone may use the larger body cap.
createInvoiceHandler :: WebEnv -> Request -> Respond -> IO ResponseReceived
createInvoiceHandler env@WebEnv {weStore, weConfig, weProviders, weNameProviders, weWaiters} req respond =
  readBoundedBody nameBodyBytes req >>= \case
    Nothing -> refuse "body over the size limit" badRequest
    Just body -> case J.decode body of
      Just (J.Object o) -> case KM.lookup "kind" o of
        Nothing
          | LB.length body > fromIntegral maxBodyBytes -> refuse "body over the size limit" badRequest
          | otherwise -> maybe (refuse "malformed body" badRequest) badgeInvoice (parseCreateRequest o)
        Just (J.String "name") | Just orders <- weOrders env -> legacyNameInvoiceHandler orders (weHttp env) client weConfig weNameProviders weWaiters o respond
        Just kind -> refuse ("no order of kind " <> tshow kind) badRequest
      _ -> refuse "malformed body" badRequest
  where
    client = checkoutClient (weHttp env) req
    refuse :: Text -> Response -> IO ResponseReceived
    refuse why response = logNote ("POST /api/invoice refused: " <> why) >> respond response
    badgeInvoice cr@CreateRequest {crPriceId, crOfferId, crMethod, crCodeHash} = do
      (prices, offers) <- readCatalogRows weStore
      case priceOffer prices offers crPriceId crOfferId of
        Left reason -> refuse (tshow reason) catalogChanged
        Right priced ->
          codeHashExists weStore crCodeHash >>= \case
            True -> refuse "code hash already sold" codeConflict
            False -> case providerFor weProviders crMethod of
              Nothing -> refuse ("no provider configured for " <> tshow crMethod) providerUnavailable
              Just provider -> createAtProvider env client provider cr priced respond

-- | Once the provider call succeeds an invoice exists at BTCPay, and any path below that does not write our rows leaves it stranded.
createAtProvider :: WebEnv -> CheckoutClient -> Provider -> CreateRequest -> PricedOffer -> Respond -> IO ResponseReceived
createAtProvider WebEnv {weStore, weConfig, weHttp} client provider CreateRequest {crPriceId, crOfferId, crMethod, crCodeHash} priced respond =
  limitedCheckout weHttp client crMethod (respond . rateLimited) $ do
      invId@(InvoiceId orderId) <- newInvoiceId
      -- truncate once, so the response, the row and the provider get the same value
      now <- truncateToSecond <$> getCurrentTime
      let expiresAt = addUTCTime (invoiceWindow weConfig IKBadge crMethod) now
          draft = OrderDraft {odAmount = poAmount priced, odCurrency = poCurrency priced, odReference = orderId}
      pCreateInvoice provider crMethod draft >>= \case
        Left e -> failed ("at the provider: " <> providerErrorText e) providerUnavailable
        Right ProviderInvoice {piProviderRef, piDestination} -> do
          let atProvider = "providerRef " <> piProviderRef
              ni =
                NewInvoice
                  { niInvoiceId = invId,
                    niProviderRef = piProviderRef,
                    niCodeHash = crCodeHash,
                    niPriceId = crPriceId,
                    niOfferId = crOfferId,
                    niBadgeType = poBadgeType priced,
                    niMonths = poMonths priced,
                    niPrice = poPrice priced,
                    niAmount = poAmount priced,
                    niCurrency = poCurrency priced,
                    niProvider = pProvider provider,
                    niDestination = piDestination,
                    niExpiresAt = expiresAt,
                    niCreatedAt = now
                  }
          createInvoiceRows weStore ni >>= \case
            Left CECodeConflict -> logNote ("POST /api/invoice: code hash lost the race, invoice abandoned at the provider (" <> atProvider <> ")") >> respond codeConflict
            Left e -> failed ("invoice rows not written, invoice abandoned at the provider (" <> atProvider <> "): " <> tshow e) internalError
            Right () -> respond (jsonResponse status200 (createdInvoice invId priced expiresAt piDestination))
  where
    failed :: Text -> Response -> IO ResponseReceived
    failed why response = logError ("POST /api/invoice failed: " <> why) >> respond response

createdInvoice :: InvoiceId -> PricedOffer -> UTCTime -> ServicePaymentDestination -> J.Value
createdInvoice (InvoiceId invId) PricedOffer {poBadgeType, poMonths, poAmount, poCurrency} expiresAt destination =
  J.object $
    [ "invoiceId" .= invId,
      "badgeType" .= (textEncode poBadgeType :: Text),
      "months" .= poMonths,
      "amount" .= amountJSON poAmount,
      "currency" .= poCurrency,
      "expiresAt" .= expiresAt
    ]
      <> destinationPairs Nothing destination

parseCreateRequest :: J.Object -> Maybe CreateRequest
parseCreateRequest o = do
  crPriceId <- BadgePriceId <$> textField "priceId"
  crOfferId <- offerField
  crMethod <- textDecode =<< textField "method"
  crCodeHash <- parseCodeHash =<< textField "codeHash"
  pure CreateRequest {crPriceId, crOfferId, crMethod, crCodeHash}
  where
    textField k = case KM.lookup k o of
      Just (J.String t) | not (T.null t) -> Just t
      _ -> Nothing
    offerField = case KM.lookup "offerId" o of
      Nothing -> Just Nothing
      Just J.Null -> Just Nothing
      Just (J.String t) | not (T.null t) -> Just (Just (BadgeOfferId t))
      _ -> Nothing

-- | A provider retries a delivery it sees fail, so anything thrown below is caught and answered 200 anyway.
webhookHandler :: WebEnv -> InvoiceKind -> PaymentProvider -> Text -> Request -> Respond -> IO ResponseReceived
webhookHandler env@WebEnv {weStore, weHints} kind provider route req respond =
  deliver `catchOwn'` \e -> do
    logError (route <> ": the delivery could not be handled, so no read was queued: " <> tshow e)
    respond webhookOk
  where
    deliver :: IO ResponseReceived
    deliver = case providerNamed (kindProviders env kind) provider of
      Nothing -> do
        logWarn (route <> ": no " <> tshow provider <> " adapter is configured, so every delivery is refused")
        respond webhookRefused
      Just p ->
        readBoundedBody maxWebhookBytes req >>= \case
          Nothing -> logRefusal logNote (route <> ": body over the " <> tshow maxWebhookBytes <> "-byte cap") >> respond webhookTooLarge
          Just body -> do
            now <- getCurrentTime
            -- a provider signs the exact bytes it sent, so parsing and re-encoding here would fail the signature on every event
            case pVerifyWebhook p now (requestHeaders req) (LB.toStrict body) of
              Left (WebhookError e) -> refuse e
              Left (WebhookStale e) -> logRefusal logWarn (route <> " refused: " <> e) >> respond webhookRefused
              Right event_ -> do
                atomically $ TM.insert (kind, provider) now (weWebhookAt env)
                case event_ of
                  Nothing -> ignore body "nothing this service acts on"
                  Just (WEPayment ref) -> resolve body ref
                  Just WEReversal {weEvent, weProviderRef, weReversal} -> onNameOrder body weProviderRef $ \oe row rid -> reverseOrder oe row rid weEvent weReversal
                  Just WEFraudWarning {weProviderRef, weWarning} -> onNameOrder body weProviderRef $ \oe row rid -> warnOfFraud oe row rid weWarning
    refuse :: Text -> IO ResponseReceived
    refuse why = logRefusal logNote (route <> " refused: " <> why) >> respond webhookRefused
    -- anyone can post here, so the lines a flood would write are capped, not the refusals
    logRefusal logAt line = takeToken (weHttp env) refusalLogLimit route >>= maybe (logAt line) (const $ pure ())
    ignore :: LB.ByteString -> Text -> IO ResponseReceived
    ignore body why = logEvent body why >> respond webhookOk
    logEvent :: LB.ByteString -> Text -> IO ()
    logEvent body what = case eventTypeOf body of
      Just t -> logNote (route <> ": " <> t <> ", " <> what)
      Nothing -> logWarn (route <> ": " <> noEventType <> ", " <> what)
    noEventType :: Text
    noEventType = "a verified payload with no readable \"type\""
    resolve :: LB.ByteString -> Text -> IO ResponseReceived
    resolve body ref =
      getInvoiceByProviderRef weStore ref >>= \case
        Nothing -> ignore body ("no invoice holds provider_ref " <> ref)
        Just InvoiceRow {irProvider, irProduct}
          -- provider_ref is unique table-wide, not per provider, so without this a collision could credit the wrong order
          | irProvider /= provider -> ignore body ("provider_ref " <> ref <> " belongs to " <> tshow irProvider)
          | productKind irProduct /= kind -> ignore body ("provider_ref " <> ref <> " is a " <> textEncode (productKind irProduct) <> " invoice")
          | otherwise -> queue body ref
    onNameOrder :: LB.ByteString -> Text -> (OrdersEnv -> InvoiceRow -> RegistrationId -> IO ()) -> IO ResponseReceived
    onNameOrder body ref act =
      ((Right <$> handled) `catchOwn'` (pure . Left)) >>= \case
        Right (Just ()) -> logEvent body ("handled for " <> ref) >> respond webhookOk
        Right Nothing -> ignore body ("no name order's invoice holds provider_ref " <> ref)
        Left e -> do
          logError (route <> ": " <> fromMaybe noEventType (eventTypeOf body) <> " of " <> ref <> " failed, so the provider delivers it again: " <> tshow e)
          respond webhookFailed
      where
        handled =
          getInvoiceByProviderRef weStore ref >>= \case
            Just row@InvoiceRow {irProvider, irProduct = IPName rid}
              | irProvider == provider, kind == IKName, Just oe <- weOrders env -> Just <$> act oe row rid
            _ -> pure Nothing
    queue :: LB.ByteString -> Text -> IO ResponseReceived
    queue body ref = do
      queued <- queueReadHint weHints ref
      if queued
        then logEvent body ("queued a read of " <> ref)
        else -- not an error, because the next pass finds this invoice anyway
          logWarn (route <> ": " <> fromMaybe noEventType (eventTypeOf body) <> ", the read queue is full, so the read of " <> ref <> " waits for the next pass")
      respond webhookOk

-- | For the log only. A rename of the @type@ field would make every delivery look successful.
eventTypeOf :: LB.ByteString -> Maybe Text
eventTypeOf body = case J.decode body of
  Just (J.Object o) | Just (J.String t) <- KM.lookup "type" o -> Just t
  _ -> Nothing

-- | Without the port, which each listener sets.
webSettings :: ListenerConfig -> Warp.Settings
webSettings ListenerConfig {lHost} =
  Warp.setHost (fromString (T.unpack lHost))
    . Warp.setOnException logRequestException
    . Warp.setOnExceptionResponse (const internalError)
    $ Warp.defaultSettings

-- | Warp's default bypasses the logger and writes the text and its newline apart, so another record can land between them.
logRequestException :: Maybe Request -> E.SomeException -> IO ()
logRequestException _ e = when (Warp.defaultShouldDisplayException e) $ logError ("store service: a web request failed: " <> tshow e)

-- | Each port with its app: the badges site's, and the names site's when it is served.
webListeners :: WebEnv -> [(Int, Application)]
webListeners env = (lBadgesPort, webApp env) : [(port, siteApp env (Just (NamesFiles dir))) | Just (port, dir) <- [lNamesSite]]
  where
    ListenerConfig {lBadgesPort, lNamesSite} = listenerConfig env

runWebListeners :: WebEnv -> IO ()
runWebListeners env = do
  warnIfHeaderTrustIsExposed lc
  warnIfNamesSiteIsExposed lc
  raceAny_ [Warp.runSettings (Warp.setPort port (webSettings lc)) app | (port, app) <- webListeners env]
  where
    lc = listenerConfig env

-- | Each build that is served must be a directory, or the service would serve nothing.
checkSiteDirs :: ListenerConfig -> IO (Either String ())
checkSiteDirs ListenerConfig {lBadgesSite, lNamesSite} =
  filterM (fmap not . doesDirectoryExist . snd) used <&> \case
    (site, dir) : _ -> Left ("listener." <> site <> "_static_dir = " <> dir <> " is not a directory; set it to the " <> site <> " build, since the default is the Docker image's path")
    [] -> Right ()
  where
    used =
      [("badges", dir) | Just dir <- [lBadgesSite]]
        <> [("names", dir) | Just (_, dir) <- [lNamesSite]]

warnIfHeaderTrustIsExposed :: ListenerConfig -> IO ()
warnIfHeaderTrustIsExposed ListenerConfig {lHost, lTrustForwardedFor} =
  when (lTrustForwardedFor && not (isLoopbackHost lHost)) $
    logWarn ("store service: trust_forwarded_for is on and the listener binds " <> lHost <> "; every caller can then choose its own rate limit bucket unless a proxy sets the header")

warnIfNamesSiteIsExposed :: ListenerConfig -> IO ()
warnIfNamesSiteIsExposed ListenerConfig {lHost, lNamesSite} =
  when (isJust lNamesSite && not (isLoopbackHost lHost)) $
    logWarn ("store service: the listener binds " <> lHost <> " and serves the names site without the security headers of the README's Caddy block; serve it only through a proxy that sets them")
