{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module StoreService.Web.Names.Orders
  ( Answer (..),
    Requester (..),
    ownedRegistration,
    answerNow,
    refusalAnswer,
    sendAnswer,
    refusalResponse,
    refused,
    legacyNameInvoiceHandler,
    nameInvoiceHandler,
    Invoicing (..),
    invoiceWaiting,
    legacyCodeOrderHandler,
    codeOrderHandler,
    orderChecked,
    announceHeld,
    nameInvoiceView,
    orderRefusal,
    registrationAnswer,
  )
where

import Control.Concurrent.STM (atomically, modifyTVar', readTVar, readTVarIO, writeTVar)
import qualified Control.Exception as E
import Control.Logger.Simple (logError, logNote, logWarn)
import Control.Monad (filterM, forM_, mfilter, unless)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Aeson ((.:), (.=))
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import qualified Data.ByteString.Char8 as B
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, addUTCTime)
import Data.Word (Word32)
import Network.HTTP.Types (status200, status400, status401, status403, status404, status409, status429, status500, status503, status504)
import Network.Wai (Request, Response, ResponseReceived, responseLBS)
import Simplex.Chat.Badges.Code (parseNameCode)
import Simplex.Chat.PaymentService.Types (CurrencyAmount (..), InvoiceId (..), InvoiceStatus (..), ServicePaymentMethod (..))
import Simplex.Messaging.Agent.Store.Common (withTransaction)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Encoding.String (strEncode)
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Names.Record (USDCents)
import Simplex.Messaging.Parsers (defaultJSON)
import Simplex.Messaging.Util (isAsyncCancellation, safeDecodeUtf8, tshow)
import StoreService.Catalog (catalogCurrency)
import StoreService.Config (NamesConfig (..), ServiceConfig)
import StoreService.Names.Codes (CodeRefusal (..), readPrepaidCode)
import StoreService.Names.Community (termsLink)
import StoreService.Names.Orders
import StoreService.Names.Phases (RegistrationId (..))
import StoreService.Names.Registration (DisputeDays, codeDisputeDays, methodDisputeDays)
import StoreService.Names.Reveal (RevealRequest, orderReveal)
import StoreService.Names.Signatures (OrderFields (..), orderMessage)
import StoreService.Names.Sale (OrderGate (..), SaleState (..), isTestingToken, orderGate, testerOrdersCap, waitingPerAddress, waitingPerNetwork, waitingRetrySeconds)
import StoreService.Names.Store (BrokenInvariant (..), DeclarationVersion, InvoiceClose (..), NamePhase (..), NameRegistrationOrder (..), NameReveal (..), NewRegistration (..), OrderHash, OrderPayment (..), OrderPhase (..), OrderTerms (..), PaidOrder (..), PrepaidCode (..), VersionWrite (..), createPaidRegistration, createWaitingRegistration, getRegistration, getSaleOn, invoiceWaitingRegistration, newRegistrationId, orderHash, paymentInvoice, phaseCount, rechooseWaiting)
import StoreService.Names.Turns (withLabelTurn)
import StoreService.Names.Unavailable (unavailableName)
import StoreService.Names.View (NameRefusal (..), addressText, registrationView)
import StoreService.Orders (cancelNameInvoices, closeWaiting, publishRegistration)
import StoreService.Providers (Methods (..), OrderDraft (..), Provider (..), ProviderInvoice (..), expiresItself, methodFailed, providerErrorText, providerNamed)
import StoreService.Sanctions (ListedAddress (..), Screening (..), screenOwner)
import StoreService.Store.Invoices (InvoiceKind (..), InvoiceRow (..), NewNameInvoice (..), getInvoice, insertNameInvoice, newInvoiceId)
import StoreService.Waiters (Waiters, publish)
import StoreService.Web.Http (CheckoutClient (..), HttpEnv, Respond, apiHeaders, confirmationsFor, invoiceAt, invoicePairs, invoiceWindow, invoicesLimit, jsonResponse, limitedCheckout, limitedOrder, nameBodyBytes, providerFor, readBoundedBody, takeToken)

data InvoiceOrder = InvoiceOrder
  { ioOrder :: SentOrder,
    ioMethod :: ServicePaymentMethod,
    ioPrice :: Word32,
    ioReveal :: RevealRequest,
    ioDeclaration :: DeclarationVersion
  }

data CodeOrder = CodeOrder {order :: SentOrder, code :: Text, reveal :: RevealRequest, declaration :: DeclarationVersion}

$(JQ.deriveFromJSON defaultJSON ''CodeOrder)

instance J.FromJSON InvoiceOrder where
  parseJSON = J.withObject "order" $ \o -> InvoiceOrder <$> o .: "order" <*> o .: "method" <*> o .: "price" <*> o .: "reveal" <*> o .: "declaration"

-- | An order's answer and the work its commit leaves, both done after the name's turn, so a slow client holds no turn.
data Answer = Answer {aResponse :: Either NameRefusal Response, aAfter :: IO ()}

data Requester = RBound Address | RUnsigned

ownedBy :: Requester -> NameRegistrationOrder -> Bool
ownedBy = \case
  RBound owner -> (== owner) . nrOwner
  RUnsigned -> const True

ownedRegistration :: OrdersEnv -> Requester -> RegistrationId -> IO (Maybe NameRegistrationOrder)
ownedRegistration OrdersEnv {oeStore} requester rid = mfilter (ownedBy requester) <$> withTransaction oeStore (`getRegistration` rid)

answerNow :: Response -> Answer
answerNow r = Answer {aResponse = Right r, aAfter = pure ()}
{-# INLINE answerNow #-}

refusalAnswer :: NameRefusal -> Answer
refusalAnswer r = Answer {aResponse = Left r, aAfter = pure ()}
{-# INLINE refusalAnswer #-}

sendAnswer :: Respond -> Answer -> IO ResponseReceived
sendAnswer respond Answer {aResponse, aAfter} = aAfter >> respond (either refusalResponse id aResponse)
{-# INLINE sendAnswer #-}

refusalResponse :: NameRefusal -> Response
refusalResponse r = responseLBS status (retryAfterHeader <> apiHeaders) (J.encode r)
  where
    status = case r of
      NRBadRequest -> status400
      NRInvalidName -> status400
      NRInvalidLink {} -> status400
      NRNotFound -> status404
      NRSessionExpired -> status401
      NRInternal -> status500
      NROrderExists -> status409
      NRNameTaken -> status409
      NRNameCheckUnavailable -> status503
      NRCatalogChanged {} -> status409
      NRTermsChanged {} -> status409
      NRCodesOnly -> status403
      NRCodeInvalid -> status400
      NRCodeUsed -> status409
      NRCodeReserved -> status409
      NRCodeExpired -> status409
      NRCodeNotCovering -> status409
      NRPaymentPending -> status409
      NRRegistrationChanged {} -> status409
      NRStaleNonce -> status409
      NRRecordReverted -> status409
      NREditLimit {} -> status409
      NRRateLimited {} -> status429
      NRProviderUnavailable -> status503
      NRTermsUnavailable {} -> status503
      NREditPending -> status504
      NRAddressRefused -> status403
    retryAfterHeader = case r of
      NRRateLimited {retryAfter} -> [("Retry-After", B.pack $ show retryAfter)]
      NRTermsUnavailable {wait = Just seconds} -> [("Retry-After", B.pack $ show seconds)]
      _ -> []

-- | POST /api/invoice for a name, its body already read and its kind checked.
legacyNameInvoiceHandler :: OrdersEnv -> HttpEnv -> CheckoutClient -> ServiceConfig -> [Provider] -> Waiters -> J.Object -> Respond -> IO ResponseReceived
legacyNameInvoiceHandler env http client cfg providers waiters body respond =
  sendAnswer respond =<< case parseBody "order" (J.Object body) >>= invoiceOrder of
    Left refusal -> refuse refusal
    Right (req@LegacyOrderRequest {orOwner, orFields}, method, price, reveal, declaration) ->
      legacyOrderSigned env req >>= either refuse (\() -> nameInvoiceHandler env http client cfg providers waiters orOwner orFields method price reveal declaration Nothing)
  where
    refuse = refused "POST /api/invoice (name)"
    invoiceOrder InvoiceOrder {ioOrder, ioMethod, ioPrice, ioReveal, ioDeclaration} = (\req -> (req, ioMethod, fromIntegral ioPrice, ioReveal, ioDeclaration)) <$> legacyOrderRequest ioOrder

nameInvoiceHandler :: OrdersEnv -> HttpEnv -> CheckoutClient -> ServiceConfig -> [Provider] -> Waiters -> Address -> OrderFields -> ServicePaymentMethod -> USDCents -> RevealRequest -> DeclarationVersion -> Maybe (Text, Maybe UTCTime) -> IO Answer
nameInvoiceHandler env@OrdersEnv {oeStore, oeConfig, oePhases, oeSale = SaleState {ssWaiting, ssTesterOrders, ssView}} http client cfg providers waiters owner order method price reveal declaration testing
  | nCodesOnly oeConfig = refuse ORCodesOnly
  | otherwise = screenedOwner env what owner $ \listsAt -> answerOrder env what owner order (OTInvoice method price) (resentOrder env cfg) (newOrder listsAt)
  where
    what = "POST /api/invoice (name)"
    refuse = refused what
    rateLimited = pure . refusalAnswer . NRRateLimited
    newOrder listsAt hash now = \case
      Just r -> checked hash now $ rechosen listsAt r
      Nothing -> case nSale oeConfig of
        Nothing -> checked hash now $ invoiced listsAt rateLimited
        Just sale -> do
          saleOn <- withTransaction oeStore getSaleOn
          testerOpens <- maybe (pure Nothing) reserveTester $ fromMaybe now . snd <$> mfilter (isTestingToken sale . fst) testing
          case orderGate sale saleOn now testerOpens of
            OGRefused -> refuse ORCodesOnly
            OGWaits -> checked hash now $ waiting listsAt testerOpens
            OGInvoiceable ->
              withTransaction oeStore (`phaseCount` PWaiting) >>= \case
                0 -> checked hash now $ \h n rv -> invoiced listsAt (\_ -> waiting listsAt testerOpens h n rv) h n rv
                _ -> checked hash now $ waiting listsAt testerOpens
    reserveTester t = atomically $ do
      n <- readTVar ssTesterOrders
      if n < testerOrdersCap then Just t <$ writeTVar ssTesterOrders (n + 1) else pure Nothing
    checked hash now place =
      orderChecked env now owner order (orderYears order $ nYears oeConfig) (Just price) (methodDisputeDays method) Nothing reveal >>= \case
        Left refusal -> refuse refusal
        Right rv -> place hash now rv
    invoiced listsAt onLimited hash now rv = createAtProvider env http client cfg providers waiters what now InvoicedOrder {ivOwner = owner, ivOrder = order, ivReveal = rv, ivOrderHash = hash, ivListsAt = listsAt, ivDeclaration = declaration, ivMethod = method, ivPrice = price, ivInsert = insert, ivLimited = onLimited}
    insert new paid db at =
      createPaidRegistration db new paid at >>= \case
        True -> pure $ Right ()
        False -> pure $ Left OROrderExists
    served = isJust $ providerFor providers method
    unserved = unservedOrder what method
    waiting listsAt testerOpens hash now rv
      | not served = unserved
      | otherwise = do
          rid <- newRegistrationId
          let new = NewRegistration {nrgId = rid, nrgOwner = owner, nrgOrder = order, nrgReveal = rv, nrgYears = nYears oeConfig, nrgOrderHash = hash, nrgListsAt = listsAt, nrgDeclaration = declaration}
              insertWaiting db at =
                createWaitingRegistration db new method price testerOpens at >>= \case
                  True -> pure $ Right ()
                  False -> pure $ Left OROrderExists
          admitted rid >>= \case
            False -> rateLimited waitingRetrySeconds
            True ->
              limitedOrder http client (\seconds -> leave rid >> rateLimited seconds) $
                placeOrder env now owner order insertWaiting >>= \case
                  Left refusal -> leave rid >> refuse refusal
                  Right closed -> do
                    atomically $ modifyTVar' ssView $ fmap (fmap (+ 1))
                    pure Answer {aResponse = Right $ registrationAnswer rid, aAfter = announceClosed env providers waiters closed}
    CheckoutClient {ccAddress, ccNetwork} = client
    keys = [ccAddress, ccNetwork]
    admit rid = do
      byKey <- readTVar ssWaiting
      let ids key = M.findWithDefault [] key byKey
      if length (ids ccAddress) < waitingPerAddress && length (ids ccNetwork) < waitingPerNetwork
        then True <$ writeTVar ssWaiting (foldr (\key -> M.insert key (rid : ids key)) byKey keys)
        else pure False
    admitted rid =
      atomically (admit rid) >>= \case
        True -> pure True
        False -> do
          byKey <- readTVarIO ssWaiting
          gone <- filterM (fmap (not . stillWaiting) . withTransaction oeStore . flip getRegistration) $ nubOrd $ concatMap (\key -> M.findWithDefault [] key byKey) keys
          atomically $ modifyTVar' ssWaiting (\m -> foldr (M.adjust (filter (`notElem` gone))) m keys) >> admit rid
    stillWaiting = maybe False ((== OWaiting) . nrPhase)
    leave rid = atomically $ modifyTVar' ssWaiting (\m -> foldr (M.adjust (filter (/= rid))) m keys)
    rechosen listsAt r hash now rv
      | not served = unserved
      | not (methodChangeOf r rv) = refuse OROrderExists
      | otherwise = do
          let new = NewRegistration {nrgId = nrId r, nrgOwner = owner, nrgOrder = order, nrgReveal = rv, nrgYears = nYears oeConfig, nrgOrderHash = hash, nrgListsAt = listsAt, nrgDeclaration = declaration}
          withTransaction oeStore (\db -> rechooseWaiting db r new method now) >>= \case
            Written v -> pure Answer {aResponse = Right $ registrationAnswer (nrId r), aAfter = atomically $ publishRegistration (Just oePhases) (nrId r, v)}
            _ -> refuse OROrderExists
    methodChangeOf NameRegistrationOrder {nrAgreedTerms, nrPrice, nrReveal} rv =
      (nrAgreedTerms, nrPrice) == (ofAgreedTerms order, price) && (revealed <$> nrReveal) == Just (revealed rv)
    revealed NameReveal {rvLabel, rvSecret, rvContactLink, rvChannelLink} = (rvLabel, rvSecret, rvContactLink, rvChannelLink)

-- | An order paid by invoice: its order hash, the order's price, which its invoice asks, and its insert after the invoice row's.
data InvoicedOrder = InvoicedOrder
  { ivOwner :: Address,
    ivOrder :: OrderFields,
    ivReveal :: NameReveal,
    ivOrderHash :: OrderHash,
    ivListsAt :: Maybe UTCTime,
    ivDeclaration :: DeclarationVersion,
    ivMethod :: ServicePaymentMethod,
    ivPrice :: USDCents,
    ivInsert :: NewRegistration -> PaidOrder -> DB.Connection -> UTCTime -> IO (Either OrderRefusal ()),
    ivLimited :: Int -> IO Answer
  }

-- | The invoice is made at the provider first, then the order is written with its invoice row; an order not written has its invoice cancelled there.
unservedOrder :: Text -> ServicePaymentMethod -> IO Answer
unservedOrder what method = refusalAnswer NRProviderUnavailable <$ logNote (what <> " refused: no provider configured for " <> tshow method)

createAtProvider :: OrdersEnv -> HttpEnv -> CheckoutClient -> ServiceConfig -> [Provider] -> Waiters -> Text -> UTCTime -> InvoicedOrder -> IO Answer
createAtProvider env@OrdersEnv {oeStore, oeConfig, oeMethods} http client cfg providers waiters what now InvoicedOrder {ivOwner = owner, ivOrder = order, ivReveal, ivOrderHash, ivListsAt, ivDeclaration, ivMethod, ivPrice, ivInsert, ivLimited} =
  case providerFor providers ivMethod of
    Nothing -> unservedOrder what ivMethod
    Just provider -> limitedCheckout http client ivMethod ivLimited $ do
      rid <- newRegistrationId
      let registration = NewRegistration {nrgId = rid, nrgOwner = owner, nrgOrder = order, nrgReveal = ivReveal, nrgYears = nYears oeConfig, nrgOrderHash = ivOrderHash, nrgListsAt = ivListsAt, nrgDeclaration = ivDeclaration}
          write invoice@NewNameInvoice {nniInvoiceId} =
            placeOrder env now owner order (\db at -> insertNameInvoice db invoice >> ivInsert registration PaidOrder {poMethod = ivMethod, poPrice = ivPrice, poInvoiceId = nniInvoiceId} db at)
      providerInvoice what cfg oeMethods provider ivMethod ivPrice ivOrderHash now write >>= \case
        Nothing -> pure $ refusalAnswer NRProviderUnavailable
        Just (NewNameInvoice {nniProviderRef}, Left refusal) -> do
          logWarn (what <> ": the order was refused, so invoice " <> nniProviderRef <> " is cancelled at the provider")
          (\a -> a {aAfter = cancelAtProvider provider nniProviderRef}) <$> refused what refusal
        Just (NewNameInvoice {nniInvoiceId, nniProviderRef}, Right closed) -> do
          row_ <- getInvoice oeStore nniInvoiceId
          registration_ <- withTransaction oeStore (`getRegistration` rid)
          response <- case (row_, registration_) of
            (Just row, Just r) -> Right <$> invoiceViewResponse env cfg r row
            _ -> Left NRInternal <$ logError (what <> ": the order of invoice " <> nniProviderRef <> " is not readable after its commit")
          pure Answer {aResponse = response, aAfter = announceClosed env providers waiters closed}

providerInvoice :: Text -> ServiceConfig -> Methods -> Provider -> ServicePaymentMethod -> USDCents -> OrderHash -> UTCTime -> (NewNameInvoice -> IO a) -> IO (Maybe (NewNameInvoice, a))
providerInvoice what cfg methods provider method price hash now write = do
  invId <- newInvoiceId
  let amount = CurrencyAmount $ fromIntegral price
  pCreateInvoice provider method OrderDraft {odAmount = amount, odCurrency = catalogCurrency, odReference = "name:" <> safeDecodeUtf8 (strEncode hash)} >>= \case
    Left e -> do
      logError (what <> " failed at the provider: " <> providerErrorText e)
      Nothing <$ methodFailed methods method
    Right ProviderInvoice {piProviderRef, piDestination} -> do
      let invoice = NewNameInvoice {nniInvoiceId = invId, nniProvider = pProvider provider, nniProviderRef = piProviderRef, nniAmount = amount, nniCurrency = catalogCurrency, nniDestination = piDestination, nniExpiresAt = addUTCTime (invoiceWindow cfg IKName method) now, nniCreatedAt = now}
      Just . (invoice,) <$> write invoice `E.catch` strandedBy piProviderRef
  where
    -- An invoice created at the provider for an order that was not written would stay payable with nothing watching it.
    strandedBy :: Text -> E.SomeException -> IO a
    strandedBy ref e = do
      unless (isAsyncCancellation e) $ do
        logError (what <> ": the order was not written, so invoice " <> ref <> " is cancelled at the provider: " <> tshow e)
        cancelAtProvider provider ref
      E.throwIO e

data Invoicing = INWritten | INClosed | INKept | INLimited Int
  deriving (Eq, Show)

invoiceWaiting :: OrdersEnv -> HttpEnv -> ServiceConfig -> [Provider] -> ServicePaymentMethod -> NameRegistrationOrder -> IO Invoicing
invoiceWaiting OrdersEnv {oeStore, oeContracts, oePhases, oeNow, oeUnavailable, oeMethods} http cfg providers method r@NameRegistrationOrder {nrId = rid@(RegistrationId ridText), nrLabelHash, nrPrice, nrOrderHash, nrReveal} = do
  listed <- readTVarIO $ msAvailable oeMethods
  maybe (pure False) (unavailableName oeUnavailable . rvLabel) nrReveal >>= \case
    True -> close ICUnavailable
    False ->
      checkNameFree oeContracts oeStore nrLabelHash >>= \case
        Left ORNameTaken -> close ICCancelled
        Left _ -> pure INKept
        Right () -> case providerFor providers method of
          Nothing -> INKept <$ logNote (what <> " kept: no provider configured for " <> tshow method)
          Just provider | method `elem` listed ->
            takeToken http (invoicesLimit method) "" >>= \case
              Just seconds -> pure $ INLimited seconds
              Nothing -> do
                now <- oeNow
                providerInvoice what cfg oeMethods provider method nrPrice nrOrderHash now (\invoice -> withTransaction oeStore $ \db -> invoiceWaitingRegistration db r invoice now) >>= \case
                  Nothing -> pure INKept
                  Just (_, Written v) -> INWritten <$ atomically (publishRegistration (Just oePhases) (rid, v))
                  Just (NewNameInvoice {nniProviderRef}, _) -> do
                    logWarn (what <> " changed meanwhile, so invoice " <> nniProviderRef <> " is cancelled at the provider")
                    INKept <$ cancelAtProvider provider nniProviderRef
          Just _ -> pure INKept
  where
    what = "names queue: order " <> ridText
    close reason = do
      now <- oeNow
      withTransaction oeStore (\db -> closeWaiting db reason now r) >>= maybe (pure INKept) (\v -> INClosed <$ atomically (publishRegistration (Just oePhases) (rid, v)))

-- | An exact resend, answered with its order as it reads now: the invoice view, or the id of an order without an invoice.
resentOrder :: OrdersEnv -> ServiceConfig -> UTCTime -> NameRegistrationOrder -> IO Answer
resentOrder env@OrdersEnv {oeStore} cfg now r@NameRegistrationOrder {nrId = RegistrationId ridText, nrPayment} = case nrPayment of
  OPAwaiting _ -> pure $ answerNow $ registrationAnswer $ nrId r
  OPInvoice _ invId -> invoiceAnswer invId
  -- the hash of an invoice order never matches a code order's
  OPCode _ -> E.throwIO $ BrokenInvariant $ "an invoice order's hash matched code order " <> ridText
  where
    invoiceAnswer invId = getInvoice oeStore invId >>= maybe (E.throwIO $ BrokenInvariant $ "the invoice of order " <> ridText <> " is missing") (fmap answerNow . invoiceViewResponse env cfg r . invoiceAt now)

invoiceViewResponse :: OrdersEnv -> ServiceConfig -> NameRegistrationOrder -> InvoiceRow -> IO Response
invoiceViewResponse env cfg r row = jsonResponse status200 <$> nameInvoiceView env (confirmationsFor cfg IKName) row r
{-# INLINE invoiceViewResponse #-}

registrationAnswer :: RegistrationId -> Response
registrationAnswer rid = jsonResponse status200 $ J.object ["registrationId" .= rid]

refused :: Text -> OrderRefusal -> IO Answer
refused what refusal = refusalAnswer (orderRefusal refusal) <$ logNote (what <> " refused: " <> tshow refusal)

notObject :: Text
notObject = "a body that is not a JSON object within its size limit"

legacyOrderSigned :: OrdersEnv -> LegacyOrderRequest -> IO (Either OrderRefusal ())
legacyOrderSigned OrdersEnv {oeNow} LegacyOrderRequest {orOwner, orFields, orTimestamp, orSignature} = do
  now <- oeNow
  runExceptT $ mapM_ ExceptT [checkSigner orOwner (orderMessage orFields orTimestamp) orSignature, pure $ checkTimestamp now orTimestamp]

answerOrder :: OrdersEnv -> Text -> Address -> OrderFields -> OrderTerms -> (UTCTime -> NameRegistrationOrder -> IO Answer) -> (OrderHash -> UTCTime -> Maybe NameRegistrationOrder -> IO Answer) -> IO Answer
answerOrder OrdersEnv {oeStore, oeTurns, oeNow} what owner order@OrderFields {ofLabelHash} terms resent new =
  withLabelTurn oeTurns ofLabelHash $ do
    now <- oeNow
    withTransaction oeStore (\db -> existingOrder db owner order hash now) >>= \case
      EOResent r -> resent now r
      EOMeets -> refused what OROrderExists
      EONew -> new hash now Nothing
      EOWaiting r -> new hash now (Just r)
  where
    hash = orderHash owner order terms

legacyCodeOrderHandler :: OrdersEnv -> [Provider] -> Waiters -> Request -> Respond -> IO ResponseReceived
legacyCodeOrderHandler env providers waiters req respond =
  readBoundedBody nameBodyBytes req >>= ordered >>= sendAnswer respond
  where
    ordered = \case
      Just body | Just v <- J.decode body -> either refuse withCode (parseBody "code order" v >>= \CodeOrder {order, code, reveal, declaration} -> (,code,reveal,declaration) <$> legacyOrderRequest order)
      _ -> refuse $ ORBadRequest notObject
    refuse = refused "POST /api/name/register"
    withCode (order@LegacyOrderRequest {orOwner, orFields}, codeText, reveal, declaration) =
      legacyOrderSigned env order >>= either refuse (\() -> codeOrderHandler env providers waiters orOwner orFields codeText reveal declaration)

-- | POST /api/name/register, an order paid with a prepaid code, in the contract's order of checks.
codeOrderHandler :: OrdersEnv -> [Provider] -> Waiters -> Address -> OrderFields -> Text -> RevealRequest -> DeclarationVersion -> IO Answer
codeOrderHandler env@OrdersEnv {oeStore} providers waiters owner order codeText reveal declaration =
  screenedOwner env what owner $ \listsAt ->
    issuedCode codeText >>= \case
      Nothing -> refuse $ ORCode CRInvalid
      Just code@PrepaidCode {pcCodeHash} ->
        answerOrder env what owner order (OTCode pcCodeHash) (\_ NameRegistrationOrder {nrId} -> pure $ answerNow $ registrationAnswer nrId) $ \hash now -> \case
          Nothing -> newOrder listsAt now hash code
          Just _ -> refuse OROrderExists
  where
    what = "POST /api/name/register"
    refuse = refused what
    issuedCode = maybe (pure Nothing) (readPrepaidCode oeStore) . parseNameCode
    newOrder listsAt now hash code@PrepaidCode {pcYears} =
      orderChecked env now owner order (orderYears order pcYears) Nothing codeDisputeDays Nothing reveal >>= \case
        Left refusal -> refuse refusal
        Right rv -> do
          rid <- newRegistrationId
          placeCodeOrder env owner order rid Nothing code (codeOrderInsert NewRegistration {nrgId = rid, nrgOwner = owner, nrgOrder = order, nrgReveal = rv, nrgYears = pcYears, nrgOrderHash = hash, nrgListsAt = listsAt, nrgDeclaration = declaration}) >>= \case
            Left refusal -> refuse refusal
            Right closed -> pure Answer {aResponse = Right $ registrationAnswer rid, aAfter = announceHeld env providers waiters closed rid}

screenedOwner :: OrdersEnv -> Text -> Address -> (Maybe UTCTime -> IO Answer) -> IO Answer
screenedOwner OrdersEnv {oeSanctions, oeReport} what owner place =
  screenOwner oeSanctions owner >>= \case
    Screened listsAt -> place listsAt
    Listed listed -> do
      let alert = "names: an order is refused, as its owner " <> addressText owner <> " is listed: " <> T.intercalate "; " [laAddress <> " " <> laEntries | ListedAddress {laAddress, laEntries} <- listed]
      logWarn alert
      oeReport alert
      refused what ORAddressListed

orderChecked :: OrdersEnv -> UTCTime -> Address -> OrderFields -> Int -> Maybe USDCents -> DisputeDays -> Maybe NameReveal -> RevealRequest -> IO (Either OrderRefusal NameReveal)
orderChecked OrdersEnv {oeStore, oeConfig, oeContracts, oeUnavailable} now owner fields@OrderFields {ofLabelHash, ofLength, ofDuration} years price days accepted reveal =
  runExceptT $ do
    mapM_ ExceptT $
      [ pure $ checkDuration oeConfig now years ofDuration,
        checkTerms oeConfig oeContracts fields,
        checkNameFree oeContracts oeStore ofLabelHash
      ]
        <> map (checkPrice oeContracts ofLength years) (toList price)
    rv@NameReveal {rvLabel} <- ExceptT $ orderReveal oeConfig oeContracts now owner fields days accepted reveal
    ExceptT $ (\unavailable -> if unavailable then Left ORNameTaken else Right rv) <$> unavailableName oeUnavailable rvLabel

-- | After the commit, the closed orders' invoices and versions are published, and their invoices cancelled at the provider,
-- best effort, as the poller's sweep would cancel them.
announceClosed :: OrdersEnv -> [Provider] -> Waiters -> [ClosedOrder] -> IO ()
announceClosed OrdersEnv {oeStore, oePhases} providers waiters closed = do
  atomically $ forM_ closed $ \ClosedOrder {coRegistration = NameRegistrationOrder {nrId, nrPayment}, coVersion} -> do
    forM_ (paymentInvoice nrPayment) $ \invId -> publish waiters invId ISExpired
    publishRegistration (Just oePhases) (nrId, coVersion)
  forM_ closed $ \ClosedOrder {coRegistration = NameRegistrationOrder {nrPayment}} ->
    forM_ (paymentInvoice nrPayment) $ \invId ->
      getInvoice oeStore invId >>= mapM_ (\InvoiceRow {irProvider, irProviderRef} -> forM_ (providerNamed providers irProvider) $ \p -> unless (expiresItself irProvider) $ cancelAtProvider p irProviderRef)

announceHeld :: OrdersEnv -> [Provider] -> Waiters -> [ClosedOrder] -> RegistrationId -> IO ()
announceHeld env@OrdersEnv {oeStore, oePhases} providers waiters closed rid = do
  announceClosed env providers waiters closed
  cancelNameInvoices oeStore waiters (Just oePhases) providers rid

cancelAtProvider :: Provider -> Text -> IO ()
cancelAtProvider Provider {pCancelInvoice} ref =
  pCancelInvoice ref >>= \case
    Left e -> logWarn ("names: cancelling invoice " <> ref <> " at the provider failed: " <> providerErrorText e)
    Right () -> pure ()

nameInvoiceView :: OrdersEnv -> Maybe Int -> InvoiceRow -> NameRegistrationOrder -> IO J.Value
nameInvoiceView OrdersEnv {oeStore, oeConfig, oeContracts, oeNow} confirmations row@InvoiceRow {irInvoiceId = InvoiceId invId} r = do
  now <- oeNow
  view <- registrationView oeStore oeConfig oeContracts now r
  pure $ J.object $ ["invoiceId" .= invId, "kind" .= ("name" :: Text), "registration" .= view] <> invoicePairs confirmations row

orderRefusal :: OrderRefusal -> NameRefusal
orderRefusal = \case
  ORBadRequest _ -> NRBadRequest
  ORInvalidName -> NRInvalidName
  ORInvalidLink kind -> NRInvalidLink $ Just kind
  OROrderExists -> NROrderExists
  ORNameTaken -> NRNameTaken
  ORNameCheckUnavailable -> NRNameCheckUnavailable
  ORCatalogChanged price -> NRCatalogChanged price
  ORCode refusal -> case refusal of
    CRInvalid -> NRCodeInvalid
    CRUsed -> NRCodeUsed
    CRReserved -> NRCodeReserved
    CRExpired -> NRCodeExpired
    CRPaymentPending -> NRPaymentPending
    CRNotCovering -> NRCodeNotCovering
  ORTermsChanged terms community -> NRTermsChanged (termsLink terms) community
  ORTermsUnavailable wait -> NRTermsUnavailable wait
  ORCodesOnly -> NRCodesOnly
  ORAddressListed -> NRAddressRefused
